;;;; What Modus runs in the guest: connect to the host's Lisp, and make the first call.
(load "/tmp/fact.lisp")
(let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
  (sb-bsd-sockets:socket-connect socket #(192 0 2 1) 7000)
  (setf *wire* (sb-bsd-sockets:socket-make-stream socket :input t :output t))
  (send :is (answer *top*))
  (read-line *wire* nil))               ; the host hangs up when it has printed everything
