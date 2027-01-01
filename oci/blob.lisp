;;;; The files of an archive or a directory, and reading them with their SHA-256.
(in-package :cl-linux/oci)

;;; A file, or a part of one: size octets of fd from start on.
(defstruct (content (:constructor make-content (fd start size))) fd start size)

(defun read-at (fd buffer start end at)
  "Fill buffer from start to end with what fd has at the offset at, as far as the file goes. The position it came to."
  (declare (type octets buffer))
  (sb-sys:with-pinned-objects (buffer)
    (loop while (< start end)
          do (let ((n (sys (%pread fd (sb-sys:sap+ (sb-sys:vector-sap buffer) start) (- end start) at))))
               (when (zerop n) (return))
               (incf start n)
               (incf at n))))
  start)

(defclass content-stream (octet-stream)
  ((content :initarg :content)
   (at :initform 0)
   (digest :initform (ironclad:make-digest :sha256)))
  (:documentation "What a content holds, once, from its start. It keeps the SHA-256 of what was read."))

(defmethod octet-source-read ((s content-stream) buffer start end)
  (with-slots (content at digest) s
    (let* ((n (min (- end start) (- (content-size content) at)))
           (to (read-at (content-fd content) buffer start (+ start n) (+ (content-start content) at))))
      (unless (= to (+ start n)) (error "the file has become shorter"))
      (ironclad:update-digest digest buffer :start start :end to)
      (incf at n)
      n)))

(defun content-stream (content) (make-instance 'content-stream :content content :direction :input))

(defun drain (stream)
  "Read all that is left of stream."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop while (plusp (read-sequence buffer stream)))))

(defun hex (octets) (ironclad:byte-array-to-hex-string octets))
(defun sha-256 (octets) (hex (ironclad:digest-sequence :sha256 (coerce octets 'octets))))

(defun read-digest (stream)
  "The SHA-256 of all of the content that stream reads, in hexadecimal. Nothing can be read from it any more."
  (drain stream)
  (hex (ironclad:produce-digest (slot-value stream 'digest))))

(defun content-octets (content)
  (let* ((n (content-size content)) (v (make-array n :element-type '(unsigned-byte 8))))
    (unless (= n (read-at (content-fd content) v 0 n (content-start content))) (error "the file has become shorter"))
    v))

(defun parse-digest (text)
  "The hexadecimal digits of the digest that text is: what it names becomes a file's name."
  (let ((prefix "sha256:"))
    (if (and text (= (length text) (+ 64 (length prefix))) (string= prefix text :end2 (length prefix))
             (loop for i from (length prefix) below (length text) always (find (char text i) "0123456789abcdef")))
        (subseq text (length prefix))
        (error "~:[a digest is missing~;~:*~s is not a SHA-256 digest~]" text))))

;;; ---- The files ----

(defconstant +max-archive-files+ 100000)
(defconstant +max-file-links+ 40)
(defconstant +max-file-name+ 4096)

(defconstant +max-all-names+ (* 16 1024 1024) "How many characters the names of an archive's files, and of what links lead to, may have together")

(defun clean-name (name &optional (directory ""))
  "The path name, from directory (a clean one) if it is relative, without its . and .. and doubled slashes; nil if it leads out of the root,
   or is the root. A string, not a list: SBCL's hash of a list is of its first elements alone."
  (let ((parts (if (and (plusp (length name)) (char= #\/ (char name 0))) '() (reverse (member-parts directory)))))
    (dolist (part (member-parts name) (and parts (format nil "~{~a~^/~}" (reverse parts))))
      (if (string= part "..")
          (if parts (pop parts) (return nil))
          (push part parts)))))

(defun directory-of (name) (subseq name 0 (or (position #\/ name :from-end t) 0)))

(defmacro with-descriptor ((fd open) &body body)
  "Run body with the descriptor that open returns, and close it however body, or an interrupt, ends it."
  `(let ((,fd nil))
     (unwind-protect (progn (sb-sys:without-interrupts (setf ,fd ,open)) ,@body)
       (when ,fd (close-fd ,fd)))))

(defun compression (head)
  "What the first octets of a file say that it is compressed with."
  (flet ((starts (&rest magic) (and (>= (length head) (length magic)) (every #'= magic head))))
    (cond ((starts #x1f #x8b) :gzip)
          ((starts #x28 #xb5 #x2f #xfd) :zstd))))

(defun content-head (content)
  "Its first four octets, or all if there are fewer."
  (let ((v (make-array 4 :element-type '(unsigned-byte 8))))
    (subseq v 0 (read-at (content-fd content) v 0 (min 4 (content-size content)) (content-start content)))))

(defun index-archive (fd size)
  "A table of the files of the tar archive fd by their clean names: a content, or for a link the clean name of its target. Contents are
   passed over, not read."
  (let ((table (make-hash-table :test 'equal)) (at 0) (pass-to 0) (count 0) (names 0) (compressed (compression (content-head (make-content fd 0 size)))))
    (when compressed (error "the archive is compressed with ~(~a~): decompress it first" compressed))
    (map-tar (lambda (e read)
               (declare (ignore read))
               (when (> (incf count) +max-archive-files+) (error "the archive has more than ~d files" +max-archive-files+))
               (when (> (te-size e) (- size at)) (error "the archive is truncated"))
               (when (> (incf names (+ (length (te-name e)) (length (te-linkname e)))) +max-all-names+) (error "the names of the archive's files are too long"))
               (let ((name (and (<= (max (length (te-name e)) (length (te-linkname e))) +max-file-name+) (clean-name (te-name e)))))
                 (when name
                   (case (te-typeflag e)
                     ((#\0 #\7) (setf (gethash name table) (make-content fd at (te-size e))))
                     (#\1 (setf (gethash name table) (clean-name (te-linkname e))))
                     (#\2 (setf (gethash name table) (clean-name (te-linkname e) (directory-of name)))))))
               (setf pass-to (+ at (te-size e))))
             (lambda (buffer start end)
               (let ((to (if (< at pass-to)
                             (+ start (max 0 (min (- end start) (- pass-to at) (- size at))))
                             (read-at fd buffer start end at))))
                 (incf at (- to start))
                 to)))
    table))

(defun open-in-directory (directory name)
  "A descriptor for the file. Links are followed inside directory, as in an archive: one that is the file itself, not of a directory on the way."
  (loop repeat +max-file-links+
        do (let ((path (format nil "/~a" name)))
             (handler-case (return (host-file-fd (p9-open directory path t nil nil nil)))
               (cl-linux:errno (e)
                 (unless (cl-linux:error-is e :eloop) (error e))
                 (setf name (or (clean-name (p9-readlink directory path) (directory-of name)) (p9-fail :enoent))))))
        finally (p9-fail :eloop)))

;;; Where files are looked for: a table of index-archive, a host-dir, or a registry.
(defgeneric call-with-file (fn files name)
  (:documentation "Call fn with the content of the file name. An errno (not-exist, for one) if there is none."))

(defmethod call-with-file (fn (files hash-table) name)
  (let ((name (or (clean-name name) (p9-fail :enoent))))
    (loop repeat +max-file-links+
          do (let ((found (gethash name files)))
               (cond ((null found) (p9-fail :enoent))
                     ((content-p found) (return (funcall fn found)))
                     (t (setf name found))))
          finally (p9-fail :eloop))))

(defmethod call-with-file (fn (files cl-linux::host-dir) name)
  (let ((name (or (clean-name name) (p9-fail :enoent))))
    (with-descriptor (fd (open-in-directory files name))
      (funcall fn (make-content fd 0 (sb-posix:stat-size (sb-posix:fstat fd)))))))

(defun identity-of (content)
  "What is equal for two contents that are the same part of the same file, whatever links led there."
  (let ((st (sb-posix:fstat (content-fd content)))) (list (sb-posix:stat-ino st) (content-start content) (content-size content))))

(defmacro with-file ((content files name) &body body)
  `(call-with-file (lambda (,content) ,@body) ,files ,name))

(defun call-with-files (fn source)
  (let* ((native (native-path source))
         (mode (handler-case (sb-posix:stat-mode (sb-posix:stat native)) (sb-posix:syscall-error (e) (host-fail (sb-posix:syscall-errno e))))))
    (cond ((and (sb-posix:s-isdir mode) (not (host-dirs-p)))
           (error 'no-host-dirs :message "a directory can be read on macOS only: make a tar archive of it"))
          ((sb-posix:s-isdir mode)
           (let ((d nil))
             (unwind-protect
                  (progn
                    (sb-sys:without-interrupts
                      (setf d (open-host-dir (sb-ext:parse-native-namestring native nil *default-pathname-defaults* :as-directory t))))
                    (funcall fn d))
               (when d (host-dir-close d)))))
          ((sb-posix:s-isreg mode)
           (with-descriptor (fd (sb-posix:open native (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
             (funcall fn (index-archive fd (sb-posix:stat-size (sb-posix:fstat fd))))))
          (t (error "it is neither a file nor a directory")))))
