;;;; Load this repository's cl-linux with ASDF (for trying it without installing it into Quicklisp or
;;;; Roswell).
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
(require :asdf)
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (asdf:load-asd (merge-pathnames "cl-linux.asd" (truename root))))
(asdf:load-system "cl-linux")
