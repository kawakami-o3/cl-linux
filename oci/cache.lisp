;;;; Making a file that machines run programs in out of an image, and keeping such files (go-linux's oci/oci.go and cache.go).
(in-package :cl-linux/oci)

(defvar *zstd-decoder* nil
  "What decompresses a layer in zstd's format, for cl-linux/oci-zstd to set: a function of a stream and the number of octets in it, which
   returns a source (map-tar's).")

(defun plain-source (stream size)
  "A source of the archive that stream, with size octets, holds, compressed or not."
  (case (compression (content-head (slot-value stream 'content)))
    (:gzip (stream-source (semz.decompress:make-full-decompression-stream :gzip stream)))
    (:zstd (if *zstd-decoder*
               (funcall *zstd-decoder* stream size)
               (error "it is compressed with zstd: load the system cl-linux/oci-zstd too")))
    (t (stream-source stream))))

(defun lay-layer (files name hex plain-hex lay)
  (with-file (c files name)
    (let* ((stream (content-stream c)) (source (plain-source stream (content-size c))) (rest (make-array 65536 :element-type '(unsigned-byte 8))))
      ;; That of a compressed one is not worked out: its own digest is of the same contents
      (when (and plain-hex (string/= plain-hex hex) (null (compression (content-head c)))) (error "it is not the layer that the configuration has there"))
      (funcall lay source)
      ;; To its end, though the archive may have one before: what is behind it counts for the checksums
      (loop while (plusp (funcall source rest 0 (length rest))))
      (unless (string= (read-digest stream) hex) (error "it is not the content of its digest")))))

(defun seconds (nanoseconds) (and nanoseconds (plusp nanoseconds) (/ nanoseconds 1000000000)))

(defun image-config-of (document)
  "What the configuration of an image says of its programs, as cl-linux has it."
  (let* ((c (field document "config" :object)) (health (field c "Healthcheck" :object)) (test (field health "Test" :strings))
         (stop (field c "StopSignal" :string)) (retries (field health "Retries" :integer)))
    (flet ((text (name) (let ((s (field c name :string))) (and s (string/= s "") s)))
           (names (name) (let ((o (field c name :object))) (and o (sort (loop for k being the hash-keys of o collect k) #'string<))))
           (time-of (name) (seconds (field health name :integer))))
      (when (equal (first test) "NONE") (setf test nil))
      (make-image-config :entrypoint (field c "Entrypoint" :strings) :cmd (field c "Cmd" :strings) :env (field c "Env" :strings)
                         :directory (text "WorkingDir") :user (text "User") :ports (names "ExposedPorts") :volumes (names "Volumes")
                         ;; docker too fails a signal that is none only when it stops the container
                         :stop-signal (and stop (handler-case (parse-signal stop) (error () nil)))
                         :health-test test
                         :health-interval (and test (time-of "Interval")) :health-timeout (and test (time-of "Timeout"))
                         :health-start-period (and test (time-of "StartPeriod")) :health-retries (and test retries (plusp retries) retries)))))

(defun image-uuid (key)
  "What tells the image, and how it was converted, from others: snapshots of machines are held against it."
  (subseq (ironclad:digest-sequence :sha256 (coerce (utf8 (format nil "~a~%~a" *image-magic* key)) 'octets)) 0 16))

(defun convert (files found destination if-exists)
  (write-image-file destination (image-config-of (found-config found)) (image-uuid (found-key found))
                    (lambda (lay)
                      (loop with n = (length (found-layers found))
                            for (name hex plain-hex) in (found-layers found) for i from 1
                            do (saying ("layer ~d of ~d (~a)" i n name) (lay-layer files name hex plain-hex lay))))
                    :if-exists if-exists))

(defun call-with-image (fn source)
  "Call fn with the files of source and the image found in them. Errors say which source it is."
  (saying ("linux: image: ~a" source)
    (call-with-files (lambda (files) (funcall fn files (find-image files))) source)))

(defun convert-image (source destination &key (if-exists :error))
  "Make destination, the file of a container's image, of the image in source: a tar archive that docker save or another tool wrote, or
   the directory of an OCI image layout. Returns it as open-image-file does. cl-linux alone can run machines on it: new-machine's
   :image. if-exists: :error or :supersede."
  (check-type if-exists (member :error :supersede))
  (let* ((native (native-path destination)) (directory (subseq native 0 (1+ (position #\/ native :from-end t)))))
    (call-with-image (lambda (files found)
                       (unless (ignore-errors (sb-posix:stat directory)) (error "there is no directory ~a to write to" directory))
                       (convert files found native if-exists))
                     source)
    (open-image-file native)))

;;; ---- The cache ----

(defun cache-directory (given)
  "The directory for converted images, made if it is missing; for this user alone."
  (let* ((base (sb-ext:posix-getenv "XDG_CACHE_HOME"))
         ;; Not by uiop:xdg-cache-home, which takes a [ in it for a pattern. The variable counts only if it is absolute
         (native (string-right-trim "/" (native-path (or given
                                                         (format nil "~a/cl-linux/images"
                                                                 (if (and base (plusp (length base)) (char= #\/ (char base 0)))
                                                                     (string-right-trim "/" base)
                                                                     (format nil "~a.cache" (sb-ext:native-namestring (user-homedir-pathname))))))))))
    (ensure-directories-exist (sb-ext:parse-native-namestring native nil *default-pathname-defaults* :as-directory t) :mode #o700)
    native))

(defun cached-file (directory key)
  ;; The number that *image-magic* ends with is of the conversion
  (format nil "~a/~a.~a.erofs" directory key (subseq *image-magic* (1+ (position #\Space *image-magic* :from-end t)))))

(defun converted-p (file key)
  "Whether file is there, whole, and the image that key names."
  (handler-case
      (and (image-file-config file)
           (let ((uuid (make-array 16 :element-type '(unsigned-byte 8))))
             (with-descriptor (fd (sb-posix:open file sb-posix:o-rdonly))
               (and (= 16 (read-at fd uuid 0 16 (+ +erofs-super-at+ 48))) (equalp uuid (image-uuid key))))))
    (error () nil)))

(defconstant +left-over+ 86400 "Seconds after which a file that is being written is taken for one whose process has ended")

(defun remove-left-overs (directory)
  "Remove the files that conversions which did not come to an end have left."
  (let ((dir (sb-posix:opendir directory)) (names '()))
    (unwind-protect
         (loop for entry = (sb-posix:readdir dir)
               until (sb-alien:null-alien entry)
               do (let ((name (sb-posix:dirent-name entry))) (when (left-over-name-p name) (push name names))))
      (sb-posix:closedir dir))
    (dolist (name names)
      (ignore-errors
       (let* ((path (format nil "~a/~a" directory name)) (st (sb-posix:lstat path)))
         (when (and (sb-posix:s-isreg (sb-posix:stat-mode st))
                    (> (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0) (sb-posix:stat-mtime st)) +left-over+))
           (sb-posix:unlink path)))))))

(defun left-over-name-p (name)
  "Whether it is one that write-image-file gives a file until it is whole."
  (let ((prefix ".cl-linux-"))
    (and (= (length name) (+ 16 (length prefix))) (string= prefix name :end2 (length prefix))
         (loop for i from (length prefix) below (length name) always (digit-char-p (char name i) 16)))))

(defun load-image (source &key cache-directory)
  "The image in source as a file that new-machine takes as :image, whose programs then run in a container of the image. source is a tar
   archive that docker save, podman save or another tool wrote, or the directory of an OCI image layout. The image is converted once: the
   file is kept in cache-directory (cl-linux/images in the user's cache directory). Of several variants the one for linux/arm64 is
   taken; no-variant if there is none."
  (call-with-image
   (lambda (files found)
     (let* ((directory (cache-directory cache-directory)) (file (cached-file directory (found-key found))))
       (flet ((convert-again ()
                (ignore-errors (remove-left-overs directory))
                (convert files found file :supersede)))
         ;; One that cannot be read is made again
         (unless (converted-p file (found-key found)) (convert-again))
         ;; Someone may have removed it since
         (handler-case (open-image-file file)
           (linux-error () (convert-again) (open-image-file file))))))
   source))
