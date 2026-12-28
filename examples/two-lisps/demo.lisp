;;;; Two Lisps compute one factorial, each asking the other for the next call: SBCL, and Modus on the Linux that
;;;; runs inside that SBCL. See README.md.
;;;;   MODUS=/path/to/modus-linux-arm64 sbcl --non-interactive --load examples/two-lisps/demo.lisp
(load (merge-pathnames "../../scripts/load.lisp" *load-truename*))
(defpackage :two-lisps (:use :cl))
(in-package :two-lisps)

(defparameter *here* (make-pathname :name nil :type nil :version nil :defaults *load-truename*))
(defun here (name) (merge-pathnames name *here*))

(with-compilation-unit ()               ; its functions call each other: no warnings until all are there
  (load (here "fact.lisp")))

(defparameter *modus-sha-256* "5975a2e2648124a62aa0a8134899ce7e323f6e201ef784b32b44af3bd4b2a45a")

(defun modus ()
  "The program that MODUS names, if it is the one this example was written for."
  (let ((path (or (uiop:getenvp "MODUS") (error "Set MODUS to the path of modus-linux-arm64: see README.md"))))
    (unless (uiop:file-exists-p (uiop:parse-native-namestring path))
      (error "MODUS names no file: ~a" path))
    (unless (uiop:string-prefix-p *modus-sha-256*
                                  (uiop:run-program (list "shasum" "-a" "256" path) :output :string))
      (error "~a is not the modus-linux-arm64 of README.md: its SHA-256 differs" path))
    (uiop:parse-native-namestring path)))

(defun put (machine path from)
  (with-open-file (in from :element-type '(unsigned-byte 8))
    (cl-linux:machine-run machine (list "sh" "-c" (format nil "cat > ~a && chmod 755 ~:*~a" path)) :input in)))

(defun answerer (output)
  "The host's end of the guest's connection: a function of a stream. It is called in a thread of its own, so it is given
where to print."
  (lambda (stream)
    (let ((*wire* stream) (*standard-output* output) (*read-eval* nil))
      (converse))))

(let ((modus (modus))
      ;; The guest has no way out: the one address it may reach is answered by a function.
      (network (cl-linux:make-network :allow '("192.0.2.1:7000") :connect (constantly (answerer *standard-output*)))))
  (cl-linux:with-machine (m :jit :direct :network network
                            :memory-bytes (* 3000 1024 1024)) ; Modus reserves 1.9 GB when it starts
    (put m "/tmp/modus" modus)
    (put m "/tmp/fact.lisp" (here "fact.lisp"))
    (put m "/tmp/guest.lisp" (here "guest.lisp"))
    (cl-linux:machine-run m '("/tmp/modus" "--script" "/tmp/guest.lisp") :output t :timeout 300)))
