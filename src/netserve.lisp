;;;; Lisp functions as the other end of the guest's TCP connections (make-network's connect). The network's thread, which never
;;;; waits, has one socket of a pair, as it would have the one to a remote (netsock.lisp); the function has a stream on the other,
;;;; and waits as it likes, on a thread of the pool.
(in-package :cl-linux)

(defconstant +pair-buffer+ (* 256 1024) "Bytes the pair holds in each direction, in place of macOS's 8 KB")

(defclass served-connection (octet-stream)
  ((fd :initarg :fd :reader served-connection-fd)
   (served :initarg :served :reader served-connection-served))
  (:documentation "A connection of the guest's, as a function that serves it sees it: a bivalent stream (octet-stream)."))

(defun connection-gone (s)
  (error 'connection-closed :message "linux: the guest has ended the connection" :stream s))

(defmethod octet-source-read ((s served-connection) buf start end)
  (let* ((whole (and (zerop start) (typep buf 'octets))) (b (if whole buf (make-octets (- end start)))))
    (loop (let ((n (socket-read (served-connection-fd s) b (- end start))))
            (case n
              (:again)                  ; the host was short of memory
              (:failed (connection-gone s))
              (t (when (and (zerop n) (served-cut (served-connection-served s))) (connection-gone s))
                 (unless whole (replace buf b :start1 start :end2 n))
                 (return n)))))))

(defmethod octet-sink-write ((s served-connection) buf start end)
  (let* ((buf (if (typep buf 'octets) buf (coerce buf 'octets))) (served (served-connection-served s)) (before (served-writing served)))
    ;; Left in the middle, as by a timeout, it stays: what comes after must not look like all there is
    (setf (served-writing served) t)
    (loop while (< start end)
          do (let ((n (socket-write (served-connection-fd s) buf start end)))
               (case n
                 (:again)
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
  (unless (served-outcome served) (setf (served-outcome served) (if (served-writing served) :failed outcome)))
  nil)

(defmethod octet-stream-release ((s served-connection) abort)
  (decide-outcome (served-connection-served s) (if abort :failed :end))
  ;; Not closed before the function has returned: another connection's socket could get the number
  (c-call "shutdown" sb-alien:int (sb-alien:int (served-connection-fd s)) (sb-alien:int 2)))

(defun socket-pair ()
  "Two connected sockets, the first of which never waits; nil if there are none to be had."
  (let ((v (make-array 2 :element-type '(unsigned-byte 32))))
    (when (zerop (sb-sys:with-pinned-objects (v)
                   (c-call "socketpair" sb-alien:int (sb-alien:int sockint::af-local) (sb-alien:int sockint::sock-stream) (sb-alien:int 0)
                           (sb-sys:system-area-pointer (sb-sys:vector-sap v)))))
      (let ((a (aref v 0)) (b (aref v 1)))
        (handler-case
            (progn
              (dolist (fd (list a b))
                (sb-posix:fcntl fd sb-posix:f-setfd 1) ; FD_CLOEXEC
                #+darwin (set-socket-option fd sockint::sol-socket #x1022 1) ; SO_NOSIGPIPE
                (set-socket-option fd sockint::sol-socket sockint::so-sndbuf +pair-buffer+)
                (set-socket-option fd sockint::sol-socket sockint::so-rcvbuf +pair-buffer+))
              (sb-posix:fcntl a sb-posix:f-setfl (logior (sb-posix:fcntl a sb-posix:f-getfl) sb-posix:o-nonblock))
              (values a b))
          (error () (end-socket a) (end-socket b) nil))))))

(defun serve-connection (net f served where)
  "Have f, a function of a stream, be the other end of a connection to where: the socket that leads to it, nil if that failed."
  (multiple-value-bind (ours theirs) (socket-pair)
    (when ours
      (sb-ext:atomic-incf (net-serving net))
      (handler-case (progn (spawn (lambda () (unwind-protect (run-served (net-rules net) f served where theirs)
                                               (sb-ext:atomic-decf (net-serving net)))))
                           ours)
        (error () (sb-ext:atomic-decf (net-serving net)) (end-socket ours) (end-socket theirs) nil)))))

(defun run-served (network f served where fd)
  (let ((s nil) (failure nil))
    (unwind-protect
         (block serve
           (setf s (make-instance 'served-connection :fd fd :served served))
           (handler-bind ((serious-condition
                            (lambda (e)
                              (unless (and (typep e 'connection-closed) (eq (stream-error-stream e) s)) (setf failure (failure-text e)))
                              (return-from serve))))
             (with-simple-restart (abort "End the guest's connection.")
               (funcall f s)
               (close s))))
      ;; Unless it was closed: a failure. It has to be closed before its fd is another's, if someone still has it
      (ignore-errors (when s (close s :abort t)))
      (decide-outcome served :failed)
      (end-socket fd))
    (when failure (say-failure (sb-ext:atomic-incf (network-serve-failures network)) "the function for ~a failed: ~a" where failure))))
