;;;; The file that a container's image is converted to.
;;;;
;;;; The file is a file system image (erofs.lisp) with the label cl-linux-root, and right behind it what the image says of its
;;;; programs: lines of ASCII, each a name and a value in which %XX is an octet, in the order of *image-config-lines*:
;;;;
;;;;   cl-linux image 1
;;;;   entrypoint /bin/sh
;;;;   ...
;;;;   end
;;;;
;;;; The guest sees the file system alone. Its size is what the superblock says, and the lines are looked for there and nowhere
;;;; else. (That tells files apart; it is no proof of who wrote one: a guest can make any image of a disk it may write to.)
(in-package :cl-linux)

(defparameter *image-label* "cl-linux-root")
(defparameter *image-magic* "cl-linux image 1" "The number is of the form and of the conversion: another for another content")
(defconstant +max-image-config+ (* 1024 1024))
(defconstant +max-image-strings+ 60000 "What a program's arguments and environment may take: all of them go to the guest in a frame of 64 KiB")

(defparameter *image-config-lines*
  '(("entrypoint" :entrypoint :strings) ("cmd" :cmd :strings) ("env" :env :strings) ("dir" :directory :string) ("user" :user :string)
    ("port" :ports :strings) ("volume" :volumes :strings) ("stop-signal" :stop-signal :number)
    ("health-test" :health-test :strings) ("health-interval" :health-interval :nanoseconds) ("health-timeout" :health-timeout :nanoseconds)
    ("health-start-period" :health-start-period :nanoseconds) ("health-retries" :health-retries :number))
  "The names of the lines, the slots and how their values are written. A list has a line for each element.")

(defun image-config-slot (c slot) (slot-value c (intern (symbol-name slot) :cl-linux)))

(defun image-config-text (c)
  (with-output-to-string (out)
    (format out "~a~%" *image-magic*)
    (loop for (name slot kind) in *image-config-lines*
          for value = (image-config-slot c slot)
          do (when value
               (ecase kind
                 (:strings (dolist (v value) (format out "~a ~a~%" name (escape-path v))))
                 (:string (format out "~a ~a~%" name (escape-path value)))
                 (:number (format out "~a ~d~%" name value))
                 (:nanoseconds (format out "~a ~d~%" name (round (* value 1000000000)))))))
    (format out "end~%")))

(defun check-image-config (c)
  "Refuse what no program could be started with."
  (flet ((strings (&rest slots) (loop for s in slots for v = (image-config-slot c s) append (if (listp v) v (list v)))))
    (dolist (s (strings :entrypoint :cmd :env :directory :user :ports :volumes :health-test))
      (when (find (code-char 0) s) (lerror "linux: image: a NUL in ~s" s)))
    (when (> (loop for s in (strings :entrypoint :cmd :env :directory :user) sum (+ 3 (length (utf8 s)))) +max-image-strings+)
      (lerror "linux: image: its program's arguments and environment are longer than ~d octets" +max-image-strings+)))
  c)

(defun parse-image-config (text)
  "The image-config that text, what image-config-text made, says. Errors are plain ones, for the caller to say of which file."
  (let ((lines (uiop:split-string text :separator '(#\Newline))) (values '()))
    (unless (string= (first lines) *image-magic*)
      (error (if (eql 0 (search "cl-linux image " (first lines))) "it was converted by another version of cl-linux" "what follows its file system is not cl-linux's")))
    (unless (member "end" lines :test #'string=) (error "it ends early"))
    (dolist (line (rest lines))
      (when (string= line "end") (return))
      (let* ((space (or (position #\Space line) (error "the line ~s" line))) (value (subseq line (1+ space)))
             (known (or (assoc (subseq line 0 space) *image-config-lines* :test #'string=) (error "the line ~s" line))))
        (destructuring-bind (slot kind) (rest known)
          (push (ecase kind
                  ((:strings :string) (or (unescape-path value) (error "the line ~s" line)))
                  (:number (or (digits value) (error "the line ~s" line)))
                  (:nanoseconds (/ (or (digits value) (error "the line ~s" line)) 1000000000)))
                (getf values slot)))))
    (let ((c (apply #'make-image-config
                    (loop for (slot value) on values by #'cddr
                          collect slot collect (if (eq :strings (third (find slot *image-config-lines* :key #'second))) (reverse value) (first value))))))
      ;; There is only one way to write it: nothing twice, in another order, or behind the end
      (unless (string= text (image-config-text c)) (error "what it says of its programs is not as cl-linux writes it"))
      (check-image-config c))))

(defun read-image-config (fd &optional start size)
  "If the file fd, or size octets of it from start, is a container's image: what it says of its programs, and the size of its file system. nil for any other file.
   An error for one that is damaged, which must not run as something else."
  (multiple-value-bind (fs-size label) (erofs-size fd (or start 0))
    (when (and fs-size (string= label *image-label*))
      (let ((n (- (or size (sb-posix:stat-size (sb-posix:fstat fd))) fs-size)))
        (unless (plusp n) (error "it ends early"))
        (when (> n +max-image-config+) (error "what follows its file system is not cl-linux's"))
        (let ((v (make-array n :element-type '(unsigned-byte 8))))
          (unless (= n (sb-sys:with-pinned-objects (v) (%pread fd (sb-sys:vector-sap v) n (+ (or start 0) fs-size)))) (error "it cannot be read"))
          (values (parse-image-config (from-latin-1 v)) fs-size))))))

(defun image-file-config (image)
  "What the container's image in the file image (a path, or what open-image-file returned) says of its programs, an image-config;
   nil if it is the image of a file system alone. A path is taken as new-machine takes it, but is one file's."
  (let* ((path (if (image-file-p image) (image-file-path image) (namestring image))) (fd nil))
    (naming-file-errors ((format nil "the image ~a" path))
      (unwind-protect
           (progn
             (sb-sys:without-interrupts (setf fd (sb-posix:open path sb-posix:o-rdonly)))
             (values (if (and (image-file-p image) (image-file-start image))
                         (read-image-config fd (image-file-start image) (image-file-size image))
                         (read-image-config fd))))
        (when fd (sb-posix:close fd))))))

(defun checked-config-text (config)
  "The lines for config, which can be read again."
  (check-image-config config)
  (let ((text (image-config-text config)))
    (when (> (length text) +max-image-config+) (lerror "linux: image: what it says of its programs takes more than ~d octets" +max-image-config+))
    (parse-image-config text)
    text))

(defun write-image-file (destination config uuid lay &key (if-exists :error))
  "Make the file of a container's image. lay is called with a function that lays a layer (a source as map-tar's) over those before. uuid,
   16 octets, says which image it is (finish-erofs). The file is there under its name only once it is whole."
  (naming-file-errors ("write the image")
   (let ((text (checked-config-text config)))
    (with-new-file (out directory) ("write the image" destination if-exists)
      (with-erofs-writer (w out directory)
        (let ((fs (make-rootfs w)))
          (funcall lay (lambda (source) (apply-layer fs source)))
          (finish-erofs w (rf-root fs) :label *image-label* :uuid uuid)))
      (write-sequence (utf8 text) out)
      nil))))

(defun container-image-p (image)
  "Whether new-machine would run the image it is given as a container's; no if it cannot be read, which new-machine tells."
  (ignore-errors
   (if (image-file-p image)
       (image-file-config image)
       (loop for (path) in (parse-disk-spec (namestring image)) thereis (image-file-config path)))))
