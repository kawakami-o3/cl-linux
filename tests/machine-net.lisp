;;;; For the tests of the network: a state in the place of a machine's, and its network. Loaded by them.
(in-package :cl-linux)

(use-new-state)

(defmacro with-the-net ((net) &body body)
  "Run body with net as the network of the machine there would be."
  (let ((old (gensym "OLD")))
    `(let ((,old *net*))
       (setf *net* ,net)
       (unwind-protect (progn ,@body) (setf *net* ,old)))))
