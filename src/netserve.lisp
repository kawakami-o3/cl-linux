;;;; Lisp functions as the other end of the guest's TCP connections (make-network's connect, machine-network-serve). The network's thread, which never
;;;; waits, has one socket of a pair, as it would have the one to a remote (netsock.lisp); the function has a stream on the other,
;;;; and waits as it likes, or as long as it said, on a thread of the pool.
(in-package :cl-linux)

(defconstant +pair-buffer+ (* 256 1024) "Bytes the pair holds in each direction, in place of macOS's 8 KB")

(defclass served-connection (octet-stream)
  ((fd :initarg :fd :reader served-connection-fd)
   (served :initarg :served :reader served-connection-served)
   (from :initarg :from :initform nil :reader guest-connection-from)
   (read-deadline :initform nil :accessor served-connection-read-deadline) ; now-seconds times
   (write-deadline :initform nil :accessor served-connection-write-deadline))
  (:documentation "A connection of the guest's, as a function that serves it sees it: a bivalent stream (octet-stream)."))

(defun connection-gone (s)
  (error 'connection-closed :message "linux: the guest has ended the connection" :stream s))

(defun await-socket (s events deadline)
  "Wait until s's socket may be ready for events (poll's bits). deadline-exceeded past deadline."
  (when (past-p deadline) (error 'deadline-exceeded))
  (poll-fds (make-array 2 :element-type '(unsigned-byte 32) :initial-contents (list (served-connection-fd s) events)) 1 deadline))

(defmethod octet-source-read ((s served-connection) buf start end)
  (let* ((whole (and (zerop start) (typep buf 'octets))) (b (if whole buf (make-octets (- end start)))))
    (loop (let ((n (socket-read (served-connection-fd s) b (- end start))))
            (case n
              (:again (await-socket s +pollin+ (served-connection-read-deadline s)))
              (:failed (connection-gone s))
              (t (when (and (zerop n) (served-cut (served-connection-served s))) (connection-gone s))
                 (unless whole (replace buf b :start1 start :end2 n))
                 (return n)))))))

(defmethod octet-sink-write ((s served-connection) buf start end)
  (let* ((served (served-connection-served s)) (before (served-writing served)) (deadline (served-connection-write-deadline s)))
    ;; Left in the middle, as by a timeout, it stays: what comes after must not look like all there is
    (setf (served-writing served) t)
    ;; Not connection-closed, which is the guest's doing and not said: this is a mistake of the function's
    (when (served-said served) (lerror "linux: a write to a connection whose sending side was closed"))
    (unless (typep buf 'octets) (setf buf (coerce buf 'octets)))
    (loop while (< start end)
          do (when (past-p deadline) (error 'deadline-exceeded))
             (let ((n (socket-write (served-connection-fd s) buf start end)))
               (case n
                 (:again (await-socket s +pollout+ deadline))
                 (:failed (connection-gone s))
                 (t (incf start n)))))
    (setf (served-writing served) before)))

(defmethod octet-source-ready ((s served-connection))
  (let ((v (make-array 2 :element-type '(unsigned-byte 32) :initial-contents (list (served-connection-fd s) +pollin+))) (b (make-octets 1)))
    (poll-fds v 1 (now-seconds))
    (unless (zerop (ash (aref v 1) -16))
      ;; An end that is a failure is read (signaled) at once
      (if (and (zerop (sb-sys:with-pinned-objects (b)
                        (c-call "recv" sb-alien:long (sb-alien:int (served-connection-fd s)) (sb-sys:system-area-pointer (sb-sys:vector-sap b))
                                (sb-alien:unsigned-long 1) (sb-alien:int sockint::msg-peek))))
               (not (served-cut (served-connection-served s))))
          :eof
          :data))))

(defun decide-outcome (served outcome)
  "How the connection ended for the function: the first word counts."
  (unless (served-outcome served)
    (setf (served-outcome served) (if (served-writing served) :failed outcome)))
  ;; Each time, also if it was decided before: that may have been interrupted here
  (when (and (served-said served) (served-tell served) (eq (served-outcome served) :failed)) (funcall (served-tell served)))
  nil)

(defmethod guest-connection-close-write ((s served-connection))
  (os-check s)                          ; once it is closed, its fd may be another's
  (finish-output s)
  (let ((served (served-connection-served s)))
    (when (served-writing served) (lerror "linux: a write was left in the middle: what was sent is not all there was to say"))
    (setf (served-said served) t)
    ;; Each time: the one before may have been interrupted here
    (c-call "shutdown" sb-alien:int (sb-alien:int (served-connection-fd s)) (sb-alien:int 1)))
  t)

(defmethod guest-connection-set-timeout ((s served-connection) &key (read nil read-p) (write nil write-p))
  (os-check s)
  (flet ((at (seconds) (and seconds (+ (now-seconds) seconds))))
    (when read-p (setf (served-connection-read-deadline s) (at read)))
    (when write-p (setf (served-connection-write-deadline s) (at write))))
  t)

(defmethod octet-stream-release ((s served-connection) abort)
  (decide-outcome (served-connection-served s) (if abort :failed :end))
  ;; Not closed before the function has returned: another connection's socket could get the number
  (c-call "shutdown" sb-alien:int (sb-alien:int (served-connection-fd s)) (sb-alien:int 2)))

(defun socket-pair ()
  "Two connected sockets that never wait; nil if there are none to be had."
  (let ((v (make-array 2 :element-type '(unsigned-byte 32))))
    (when (zerop (sb-sys:with-pinned-objects (v)
                   (c-call "socketpair" sb-alien:int (sb-alien:int sockint::af-local) (sb-alien:int sockint::sock-stream) (sb-alien:int 0)
                           (sb-sys:system-area-pointer (sb-sys:vector-sap v)))))
      (let ((a (aref v 0)) (b (aref v 1)))
        (handler-case
            (progn
              (dolist (fd (list a b))
                (sb-posix:fcntl fd sb-posix:f-setfd 1) ; FD_CLOEXEC
                (sb-posix:fcntl fd sb-posix:f-setfl (logior (sb-posix:fcntl fd sb-posix:f-getfl) sb-posix:o-nonblock))
                #+darwin (set-socket-option fd sockint::sol-socket #x1022 1) ; SO_NOSIGPIPE
                (set-socket-option fd sockint::sol-socket sockint::so-sndbuf +pair-buffer+)
                (set-socket-option fd sockint::sol-socket sockint::so-rcvbuf +pair-buffer+))
              (values a b))
          (error () (end-socket a) (end-socket b) nil))))))

(defun serve-connection (net f served where &key to-machine from (count (lambda () (sb-ext:atomic-incf (network-serve-failures (net-rules net))))))
  "Have f, a function of a stream, be the other end of a connection to where: the socket that leads to it, nil if that failed.
   to-machine: it is none of the user's, and counted apart. from: what guest-connection-from says. count counts a failure of f, and
   says how many were before."
  (multiple-value-bind (ours theirs) (socket-pair)
    (when ours
      (flet ((begun () (if to-machine (sb-ext:atomic-incf (net-carrying net)) (sb-ext:atomic-incf (net-serving net))))
             (ended () (if to-machine (sb-ext:atomic-decf (net-carrying net)) (sb-ext:atomic-decf (net-serving net)))))
        (begun)
        (handler-case (progn (spawn (lambda () (unwind-protect (run-served f served where theirs from count) (ended))))
                             ours)
          (error () (ended) (end-socket ours) (end-socket theirs) nil))))))

(defun run-function (f s)
  "Have f serve the stream s, and close that. What f's failure says, nil if there was none to speak of."
  (let ((failure nil))
    (unwind-protect
         (block serve
           (handler-bind ((serious-condition
                            (lambda (e)
                              (unless (and (typep e 'connection-closed) (eq (stream-error-stream e) s)) (setf failure (failure-text e)))
                              (return-from serve))))
             (with-simple-restart (abort "End the connection.")
               (funcall f s)
               (close s))))
      ;; Unless it was closed: a failure
      (ignore-errors (close s :abort t)))
    failure))

(defun say-serve-failure (count where failure)
  (say-failure (funcall count) "the function for ~a failed: ~a" where failure))

(defun run-served (f served where fd from count)
  (let ((failure nil))
    (unwind-protect (setf failure (run-function f (make-instance 'served-connection :fd fd :served served :from from)))
      ;; The stream has to be closed before its fd is another's, if someone still has it
      (decide-outcome served :failed)
      (end-socket fd))
    (when failure (say-serve-failure count where failure))))
