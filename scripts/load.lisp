;;;; このリポジトリの cl-linux を ASDF で読み込む (Quicklisp や Roswell に入れずに試すとき)。
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
(require :asdf)
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (asdf:load-asd (merge-pathnames "cl-linux.asd" (truename root))))
(asdf:load-system "cl-linux")
