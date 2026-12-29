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

(defun entries (directory)
  "The names in directory; none if it is not there."
  (let ((dir (handler-case (sb-posix:opendir directory)
               (sb-posix:syscall-error (e) (if (= (sb-posix:syscall-errno e) sb-posix:enoent) (return-from entries '()) (error e))))))
    (unwind-protect (loop for entry = (sb-posix:readdir dir) until (sb-alien:null-alien entry) collect (sb-posix:dirent-name entry))
      (sb-posix:closedir dir))))

(defun unix-to-universal (seconds) (+ seconds (encode-universal-time 0 0 0 1 1 1970 0)))

(defun remove-left-overs (directory)
  "Remove the files that writers which did not come to an end have left."
  (dolist (name (entries directory))
    (when (left-over-name-p name)
      (ignore-errors
       (let* ((path (format nil "~a/~a" directory name)) (st (sb-posix:lstat path)))
         (when (and (sb-posix:s-isreg (sb-posix:stat-mode st)) (> (- (get-universal-time) (unix-to-universal (sb-posix:stat-mtime st))) +left-over+))
           (sb-posix:unlink path)))))))

(defun left-over-name-p (name)
  "Whether it is one that write-image-file gives a file until it is whole."
  (let ((prefix ".cl-linux-"))
    (and (= (length name) (+ 16 (length prefix))) (string= prefix name :end2 (length prefix))
         (loop for i from (length prefix) below (length name) always (digit-char-p (char name i) 16)))))

(defun use-cached (directory key convert)
  "The file of the image key in the cache. convert is called with its path if it is not there, or cannot be read."
  (let ((file (cached-file directory key)))
    (flet ((convert-again ()
             (ignore-errors (remove-left-overs directory))
             (funcall convert file)))
      (unless (converted-p file key) (convert-again))
      ;; Someone may have removed it since
      (handler-case (open-image-file file)
        (linux-error () (convert-again) (open-image-file file))))))

(defun load-image (source &key cache-directory)
  "The image in source as a file that new-machine takes as :image, whose programs then run in a container of the image. source is a tar
   archive that docker save, podman save or another tool wrote, or the directory of an OCI image layout. The image is converted once: the
   file is kept in cache-directory (cl-linux/images in the user's cache directory). Of several variants the one for linux/arm64 is
   taken; no-variant if there is none."
  (call-with-image
   (lambda (files found)
     (use-cached (cache-directory cache-directory) (found-key found) (lambda (file) (convert files found file :supersede))))
   source))

;;; ---- Names, and what the cache has ----
;;; Which image a reference named when it was last pulled is in a file of the directory references, called by the reference's SHA-256.

(define-condition not-cached (linux-error) () (:documentation "The cache has no image of that name."))

(defstruct (named (:constructor make-named (path given image))) path given image) ; path: that of the record. image: a key

(defstruct (cache-entry (:constructor make-cache-entry (id names size converted)))
  "An image of the cache: the hexadecimal digits that name it, the names it was pulled by, the octets of its file, and when that was made (a
   universal time)."
  id names size converted)

(defun hexadecimal-p (text) (every (lambda (c) (find c "0123456789abcdef")) text))
(defun key-p (text) (and (stringp text) (= 64 (length text)) (hexadecimal-p text)))

(defun references-directory (directory) (format nil "~a/references" directory))
(defun record-path (directory reference) (format nil "~a/~a.json" (references-directory directory) (sha-256 (utf8 (reference-full reference)))))

(defun remember (directory reference given key)
  "Record that reference, which was given as given, names the image key."
  (let* ((references (references-directory directory)) (path (record-path directory reference)) (part (format nil "~a/.cl-linux-~a" references (random-hex 8)))
         (record (make-hash-table :test 'equal)))
    (loop for (name value) in `(("reference" ,given) ("full" ,(reference-full reference)) ("image" ,key)) do (setf (gethash name record) value))
    (ensure-directories-exist (sb-ext:parse-native-namestring references nil *default-pathname-defaults* :as-directory t) :mode #o700)
    (ignore-errors (remove-left-overs references))
    ;; Whole or not at all: others may read it
    (unwind-protect
         (progn
           (with-open-file (out (sb-ext:parse-native-namestring part) :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
             (write-sequence (utf8 (com.inuoe.jzon:stringify record)) out))
           (sb-posix:rename part path))
      (ignore-errors (sb-posix:unlink part)))))

(defun read-record (path)
  "The record in the file path, or nil if it is none, or has been removed."
  (handler-case
      (with-descriptor (fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
        (let ((size (sb-posix:stat-size (sb-posix:fstat fd))))
          (when (<= size 65536)
            (let* ((record (parse-document (content-octets (make-content fd 0 size)))) (image (field record "image" :string)))
              (when (key-p image) (make-named path (or (field record "reference" :string) "") image))))))
    (error () nil)))

(defun records (directory)
  (let ((references (references-directory directory)))
    (loop for name in (entries references)
          for record = (and (uiop:string-suffix-p name ".json") (read-record (format nil "~a/~a" references name)))
          when record collect record)))

(defun list-images (&key cache-directory)
  "What the cache has: a list of cache-entry, by their ids."
  (saying ("linux: image: the cache")
    (let* ((directory (cache-directory cache-directory)) (suffix (subseq (cached-file directory "") (1+ (length directory)))) (records (records directory)))
      (sort (loop for name in (entries directory) for id = (and (> (length name) 64) (subseq name 0 64))
                  for st = (and (key-p id) (string= suffix name :start2 64) (ignore-errors (sb-posix:stat (format nil "~a/~a" directory name))))
                  when st collect (make-cache-entry id (sort (loop for r in records when (string= id (named-image r)) collect (named-given r)) #'string<)
                                                    (sb-posix:stat-size st) (unix-to-universal (sb-posix:stat-mtime st))))
            #'string< :key #'cache-entry-id))))

(defun not-cached (name) (error 'not-cached :message (format nil "linux: image: ~a: the cache does not have it" name)))

(defun find-name (directory name shortest)
  "What name is in the cache: the key of an image, and the record if it is a reference and not the start of an id. That has to have shortest digits,
   unless it is written with sha256:."
  (check-type name string)
  (let ((record (let ((reference (handler-case (parse-reference name) (error () nil)))) (and reference (read-record (record-path directory reference)))))
        (start (if (uiop:string-prefix-p "sha256:" name) (subseq name 7) name)))
    (if record
        (values (named-image record) record)
        (let ((ids (and (hexadecimal-p start) (>= (length start) (if (eq start name) shortest 4))
                        (remove-if-not (lambda (id) (uiop:string-prefix-p start id)) (mapcar #'cache-entry-id (list-images :cache-directory directory))))))
          (cond ((null ids) (not-cached name))
                ((rest ids) (lerror "linux: image: ~a: ~d images start with it" name (length ids)))
                (t (values (first ids) nil)))))))

(define-condition damaged (linux-error) ((reference-p :initarg :reference-p :reader damaged-reference-p))
  (:documentation "The file of an image of the cache cannot be used. reference-p: it was asked for by a reference, by which it can be pulled again."))

(defun cached-image (name &key cache-directory)
  "The image that name, a reference, named when it was last pulled, or whose id starts with name (four digits or more). No registry is asked.
   not-cached if the cache does not have it."
  (find-cached name cache-directory 4))

(defun find-cached (name cache-directory shortest)
  (let ((directory (cache-directory cache-directory)))
    (multiple-value-bind (key record) (find-name directory name shortest)
      (let ((file (cached-file directory key)))
        (flet ((there () (handler-case (sb-posix:stat file) (sb-posix:syscall-error () (not-cached name)))))
          (there)
          (unless (converted-p file key)
            (there)
            (error 'damaged :reference-p (and record t)
                            :message (format nil "linux: image: ~a: its file in the cache is damaged: pull or load it again" name)))
          (handler-case (open-image-file file) (linux-error (e) (there) (error e))))))))

(defun remove-image (name &key cache-directory)
  "Remove an image from the cache. By a reference: the image's file goes when no other names it. By its id, or twelve digits or more that it
   starts with (four after sha256:): the file goes, and all references to it. Machines that run on it are not disturbed. not-cached if there is none."
  (let ((directory (cache-directory cache-directory)))
    (flet ((remove-file (path) (handler-case (sb-posix:unlink path)
                                 (sb-posix:syscall-error (e) (unless (= (sb-posix:syscall-errno e) sb-posix:enoent) (error e))))))
      (multiple-value-bind (key record) (find-name directory name 12)
        (saying ("linux: image: ~a" name)
          (let ((all (remove key (records directory) :key #'named-image :test #'string/=)))
            (dolist (r (if record (list record) all))
              ;; Unless it has been pulled again since, as another image
              (let ((now (read-record (named-path r)))) (when (and now (string= key (named-image now))) (remove-file (named-path r)))))
            (when (or (null record) (null (remove (named-path record) all :key #'named-path :test #'string=)))
              (remove-file (cached-file directory key))))))
      t)))
