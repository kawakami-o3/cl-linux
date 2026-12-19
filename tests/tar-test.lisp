;;;; Tests for tar.lisp. Reads and writes interchangeably with Go's archive/tar (tools/tarx). Requires go.
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/tar-test.lisp
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *count* 0)
(defmacro check (name form)
  `(progn (incf *count*)
          (handler-case (if ,form (format t "ok   ~a~%" ,name) (progn (incf *fails*) (format t "FAIL ~a~%" ,name)))
            (error (e) (incf *fails*) (format t "FAIL ~a: ~a~%" ,name e)))))

(defparameter *here* (directory-namestring (or *load-truename* *default-pathname-defaults*)))
(defparameter *dir* (format nil "~a/tar-test-~d/" (string-right-trim "/" (or (sb-posix:getenv "TMPDIR") "/tmp")) (sb-posix:getpid)))
(ensure-directories-exist *dir*)

(defun go-tarx (&rest args)
  (let ((out (make-string-output-stream)))
    (let ((p (sb-ext:run-program "/usr/bin/env"
                                 (list* "GO111MODULE=off" "GOTOOLCHAIN=local" "go" "run" (format nil "~a../tools/tarx/main.go" *here*) args)
                                 :search nil :output out :error *error-output*)))
      (unless (zerop (sb-ext:process-exit-code p)) (error "tarx ~a failed" args)))
    (get-output-stream-string out)))

(defun hex (b) (with-output-to-string (s) (loop for x across (or b #()) do (format s "~(~2,'0x~)" x))))
(defun entry-line (e)
  (format nil "~a|~c|~o|~d|~d|~d|~d|~a|~a|~a|~a"
          (te-name e) (te-typeflag e) (te-mode e) (te-uid e) (te-gid e) (length (or (te-content e) #()))
          (te-mtime e) (te-linkname e) (te-uname e) (te-gname e) (hex (te-content e))))
(defun lines (s) (remove "" (uiop-split s) :test #'string=))
(defun uiop-split (s)
  (loop with start = 0 for p = (position #\Newline s :start start)
        collect (subseq s start (or p (length s))) while p do (setf start (1+ p))))
(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b)))
(defun write-file-octets (path b)
  (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
    (write-sequence b out)))

;;; Read what Go wrote
(let* ((go-tar (format nil "~ago.tar" *dir*)))
  (go-tarx "gen" go-tar)
  (let ((want (lines (go-tarx "list" go-tar)))
        (got (mapcar #'entry-line (tar-read (read-file-octets go-tar)))))
    (check "reads what Go wrote (ustar, PAX, GNU, long names and links, unicode, big ids)"
           (equal got want))
    (unless (equal got want)
      (loop for g in got for w in want unless (equal g w) do (format t "  got  ~a~%  want ~a~%" g w)))
    ;; Go reads what we wrote
    (let ((entries (tar-read (read-file-octets go-tar)))
          (cl-tar (format nil "~acl.tar" *dir*)))
      (write-file-octets cl-tar (tar-write entries))
      (check "Go reads what we wrote" (equal (lines (go-tarx "list" cl-tar)) want))
      (check "round trip" (equal (mapcar #'entry-line (tar-read (read-file-octets cl-tar))) want)))))

;;; Boundaries of lengths and names
(let* ((names (list (make-string 100 :initial-element #\a)
                    (concatenate 'string (make-string 155 :initial-element #\p) "/" (make-string 100 :initial-element #\n))
                    (concatenate 'string (make-string 156 :initial-element #\p) "/n")
                    (make-string 101 :initial-element #\b)
                    (make-string 300 :initial-element #\c)))
       (entries (loop for n in names collect (tar-file n "x" #o644)))
       (back (tar-read (tar-write entries))))
  (check "names at the ustar limits" (equal (mapcar #'te-name back) names)))

(let ((big (make-array (* 3 1024 1024) :element-type '(unsigned-byte 8))))
  (dotimes (i (length big)) (setf (aref big i) (logand (* i 7) 255)))
  (let ((back (first (tar-read (tar-write (list (tar-file "big" big #o600)))))))
    (check "a large file" (equalp (te-content back) big))))

(check "an empty archive" (null (tar-read (tar-write nil))))
(check "no bytes at all" (null (tar-read (make-array 0 :element-type '(unsigned-byte 8)))))
(check "a truncated archive fails"
       (let ((b (tar-write (list (tar-file "f" (make-string 2000 :initial-element #\z) #o644)))))
         (handler-case (progn (tar-read (subseq b 0 1024)) nil) (tar-error () t))))
(check "a bad checksum fails"
       (let ((b (tar-write (list (tar-file "f" "x" #o644)))))
         (setf (aref b 0) (char-code #\g))
         (handler-case (progn (tar-read b) nil) (tar-error () t))))
(check "what is no archive fails"
       (handler-case (progn (tar-read (utf8 (make-string 600 :initial-element #\n))) nil) (tar-error () t)))

(format t "~&tar: ~d/~d passed~%" (- *count* *fails*) *count*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
