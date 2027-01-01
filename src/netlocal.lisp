;;;; Connections inside this process: of machine-network-dial to a server that is a Lisp function (netjoin.lisp). Each of the two
;;;; ends is a stream as the one a function has for a guest's connection (netserve.lisp), over two pipes in place of sockets.
(in-package :cl-linux)

(defclass local-connection (octet-stream)
  ((source :initarg :source :reader local-connection-source) ; a bpipe each
   (sink :initarg :sink :reader local-connection-sink)
   (said :initform nil :accessor local-connection-said) ; this end has closed its sending side
   (writing :initform nil :accessor local-connection-writing)) ; a write has begun, and did not end if it is not under way
  (:documentation "One end of a connection inside this process: a bivalent stream (octet-stream)."))

(defun local-pair ()
  "The two ends of a new connection."
  (let ((a (make-bpipe)) (b (make-bpipe)))
    (values (make-instance 'local-connection :source a :sink b) (make-instance 'local-connection :source b :sink a))))

(defmacro with-local-connection ((s) &body body)
  "Run body, which uses a pipe of s: that it is closed is said of s, as a function's end may fail by its own stream without a word."
  `(handler-case (progn ,@body)
     (closed-pipe () (error 'connection-closed :message "linux: the other end has closed the connection" :stream ,s))))

(defmethod octet-source-read ((s local-connection) buf start end)
  (with-local-connection (s) (bpipe-read-some (local-connection-source s) buf start end)))

(defmethod octet-sink-write ((s local-connection) buf start end)
  (let ((before (local-connection-writing s)))
    ;; Left in the middle, as by a timeout, it stays: what comes after must not look like all there is
    (setf (local-connection-writing s) t)
    (when (local-connection-said s) (lerror "linux: a write to a connection whose sending side was closed"))
    (unless (typep buf 'octets) (setf buf (coerce buf 'octets)))
    (with-local-connection (s) (bpipe-write (local-connection-sink s) buf start end))
    (setf (local-connection-writing s) before)))

(defmethod octet-source-ready ((s local-connection)) (bpipe-ready (local-connection-source s)))

(defmethod guest-connection-close-write ((s local-connection))
  (os-check s)
  (finish-output s)
  (when (local-connection-writing s) (lerror "linux: a write was left in the middle: what was sent is not all there was to say"))
  (setf (local-connection-said s) t)
  (bpipe-close-write (local-connection-sink s))
  t)

(defmethod guest-connection-set-timeout ((s local-connection) &key (read nil read-p) (write nil write-p))
  (os-check s)
  (flet ((at (seconds) (and seconds (+ (now-seconds) seconds))))
    (when read-p (bpipe-set-deadline (local-connection-source s) :read (at read)))
    (when write-p (bpipe-set-deadline (local-connection-sink s) :write (at write))))
  t)

(defmethod close :before ((s local-connection) &key abort)
  (declare (ignore abort))
  ;; First: what is left to send might wait for the other end, and that for this one to read
  (bpipe-close-read (local-connection-source s)))

(defmethod octet-stream-release ((s local-connection) abort)
  "The first word counts: what an earlier one said of the end of what was sent stays."
  (bpipe-close-write (local-connection-sink s) (when (or abort (local-connection-writing s)) (make-condition 'closed-pipe)))
  (bpipe-close-read (local-connection-source s)))

(defun dial-function (f where count)
  "Have f, a function of a stream, serve a new connection on a thread of the pool: the other end of it. where and count are as
   serve-connection's."
  (multiple-value-bind (ours theirs) (local-pair)
    (let ((served nil))
      (unwind-protect
           (progn (spawn (lambda ()
                           (let ((failure nil))
                             (unwind-protect (setf failure (run-function f theirs))
                               ;; Again: its close may have been interrupted
                               (octet-stream-release theirs t))
                             (when failure (say-serve-failure count where failure)))))
                  (setf served t)
                  ours)
        (unless served (octet-stream-release ours t) (octet-stream-release theirs t))))))
