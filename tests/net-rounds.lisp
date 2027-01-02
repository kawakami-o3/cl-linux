;;;; For netsock-test.lisp and netudp-test.lisp, which load it: the network's thread, played by the test.
(in-package :cl-linux)

(defconstant +loopback+ #x7f000001)
(defun open-fds () (loop for fd below 300 count (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd))))
(defun to (port) "A route: everything to that port of this host." (lambda (ip p) (declare (ignore ip p)) (values +loopback+ port)))
(defvar *short-polls* nil "Whether this thread's polls end soon")
;; Once, and not around each round: a function that is encapsulated while another thread calls it can be a memory fault there, and the
;; threads of the functions that serve connections poll too
(sb-int:encapsulate 'poll-fds 'short (lambda (f v n deadline) (funcall f v n (if *short-polls* (earlier deadline (+ (now-seconds) 0.01)) deadline))))
(defun round-of (net)
  "One round that does not sleep for long."
  (let ((*short-polls* t)) (net-round net)))
(defun sleeps-p (net)
  "Whether rounds without anything to do sleep as long as they may, 10 ms."
  (round-of net) (let ((start (now-seconds))) (loop repeat 10 do (round-of net)) (>= (- (now-seconds) start) 0.09)))
(defun net-work-now (net)
  "Handle the guest's frames, but no sockets yet."
  (setf (net-now net) (now-seconds)) (net-work net nil))
(defun rounds-until (net test &optional (seconds 5))
  (let ((end (+ (now-seconds) seconds)))
    (loop (let ((v (funcall test))) (when v (return v)))
          (when (> (now-seconds) end) (return nil))
          (round-of net))))
