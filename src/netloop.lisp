;;;; The thread that carries a machine's network, and how others reach it. One thread for all of the guest's traffic: what it
;;;; keeps (names, and connections once there are any) needs no lock, and a connection cannot be closed while it is in use.
;;;;
;;;; Others hand it work through one queue: the kernel's thread the guest's frames, threads of the pool their results. It
;;;; sleeps in poll(2), which a byte in a pipe ends. It never waits otherwise: what may take time (the host's resolver, a
;;;; predicate of the user) runs on the pool.
(in-package :cl-linux)

(defconstant +round-share+ 256 "Items of the queue handled before sockets and deadlines get their turn")
(defconstant +max-inbox-datagram-bytes+ (* 256 1024)
  "The same for UDP: as nothing slows its sender down, what the guest's connections send would wait behind it")
(defconstant +max-inbox-bytes+ (* 16 1024 1024) "Frames of the guest waiting for the network's thread, at most; it loses the ones beyond")

;;; ---- The queue ----
;;; What the kernel's threads call here signals no error while it holds the lock. A kernel task that fails ends the kernel, and so calls net-stop,
;;; before it is unwound: it would find the lock its own.

(defun write-a-byte (fd)
  "True if a byte went to fd."
  (let ((b (make-octets 1)))
    (loop (let ((n (sb-sys:with-pinned-objects (b)
                     (sb-alien:alien-funcall
                      (sb-alien:extern-alien "write" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer sb-alien:unsigned-long))
                      fd (sb-sys:vector-sap b) 1))))
            (cond ((= n 1) (return t))
                  ((/= (sb-alien:get-errno) sb-posix:eintr) (return nil)))))))

(defun wake-net (net)
  "End the thread's sleep. With the lock held: the pipe may not be closed, and its fd another's, in between."
  (when (and (net-wake-out net) (not (net-woken net)))
    (setf (net-woken net) (write-a-byte (net-wake-out net)))))

(defun datagram-bytes (item)
  "The length of item if it is a frame with a UDP datagram, else 0."
  (if (and (not (functionp item)) (> (length item) 23) (= (be16 item 12) +ether-ipv4+) (= (aref item 23) +ip-udp+)) (length item) 0))

(defun net-post (net item)
  "Have the network's thread handle item, a frame of the guest or a function to call. Not once it has stopped, nor if too many
   datagrams wait already and it is another."
  (let ((datagram (datagram-bytes item)))
    (sb-thread:with-mutex ((net-in-lock net))
      (unless (or (net-halted net)
                  (and (plusp datagram) (> (+ (net-in-datagram-bytes net) datagram) +max-inbox-datagram-bytes+)))
        (push item (net-in net))
        (unless (functionp item) (incf (net-in-bytes net) (length item)))
        (incf (net-in-datagram-bytes net) datagram)
        (wake-net net))))
  nil)

(defun net-room-p (net size)
  "Whether a frame of size bytes may be posted. Only the kernel's thread posts frames, so there still is room when it does."
  (sb-thread:with-mutex ((net-in-lock net))
    (and (not (net-halted net)) (<= (+ (net-in-bytes net) size) +max-inbox-bytes+))))

(defun net-stop (net)
  "Have the network's thread end; does not wait for it."
  (sb-thread:with-mutex ((net-in-lock net))
    (setf (net-halted net) t)
    (wake-net net))
  nil)

(defun net-end (net)
  "What the network's thread leaves: an empty queue that takes nothing more, and no fds."
  (sb-thread:with-mutex ((net-in-lock net))
    (setf (net-halted net) t (net-in net) nil (net-todo net) nil (net-in-bytes net) 0 (net-in-datagram-bytes net) 0)
    (dolist (fd (list (shiftf (net-wake-in net) nil) (shiftf (net-wake-out net) nil)))
      (when fd (ignore-errors (sb-posix:close fd)))))
  nil)

(defun net-take (net readable)
  "Some of what was posted, oldest first; the rest is in net-todo. readable: the pipe has something to read."
  (sb-thread:with-mutex ((net-in-lock net))
    ;; As long as something is left, the pipe is, too: what is posted meanwhile wakes the thread after that
    (unless (net-todo net)
      (when readable
        (let ((b (make-octets 64)))
          (sb-sys:with-pinned-objects (b) (sb-posix:read (net-wake-in net) (sb-sys:vector-sap b) 64)))
        (setf (net-woken net) nil))
      (setf (net-todo net) (nreverse (shiftf (net-in net) nil))))
    (loop repeat +round-share+
          while (net-todo net)
          collect (let ((item (pop (net-todo net))))
                    (unless (functionp item) (decf (net-in-bytes net) (length item)))
                    (decf (net-in-datagram-bytes net) (datagram-bytes item))
                    item))))

;;; ---- The thread ----

(defconstant +pollin+ 1)
(defconstant +pollout+ 4)

(defun poll-fds (v n deadline)
  "Wait until one of the n struct pollfds in v (each two words: the fd; what for, and above it what poll says of it) is ready, or
   deadline (a now-seconds time, nil for none) has passed. Interrupted, as by a garbage collection, none is."
  (declare (type (simple-array (unsigned-byte 32) (*)) v))
  (let ((ms (if deadline (min (ceiling (* 1000 (remaining deadline))) 1000000) -1))) ; rounded up, or it would be repeated until it is there
    (when (minusp (sb-sys:with-pinned-objects (v)
                    (sb-alien:alien-funcall
                     (sb-alien:extern-alien "poll" (function sb-alien:int sb-sys:system-area-pointer sb-alien:unsigned-int sb-alien:int))
                     (sb-sys:vector-sap v) n ms)))
      (let ((e (sb-alien:get-errno)))
        (cond ((= e sb-posix:eintr))
              ((= e sb-posix:eagain) (sleep 0.001)) ; the host is short of memory for now
              (t (lerror "poll: ~a" (make-errno e)))))
      (loop for i below n do (setf (aref v (1+ (* 2 i))) (logand (aref v (1+ (* 2 i))) #xffff))))))

(defun net-fault (net e)
  "Something of the guest's was given up for error e. The guest could repeat it: say so only at first."
  (when (<= (incf (net-faults net)) 3)
    (or-nothing                         ; the stream may be closed
      (format *error-output* "~&cl-linux: network: a frame of the guest was dropped, or a connection ended: ~a~%" (failure-text e)))))

(defun net-work (net readable)
  "Handle what was posted, or a part of it, and the names that are due."
  (dolist (item (net-take net readable))
    (when (net-halted net) (return))
    ;; A mistake here costs the frame, not the machine
    (handler-case (if (functionp item) (funcall item) (net-deliver net (net-handle net item)))
      (error (e) (net-fault net e))))
  (dns-expire net))

(defun net-loop (net)
  (let ((failure nil))
    (unwind-protect
         (handler-case (loop until (net-halted net) do (net-round net))
           (serious-condition (e) (setf failure (failure-text e))))
      (unwind-protect (links-end net) (net-end net)))
    (when failure
      (or-nothing (format *error-output* "~&cl-linux: network: stopped; the machine goes on without it: ~a~%" failure)))))

(defun net-start (net)
  "Start the network's thread. Frames may have been posted before."
  (let ((started nil))
    (unwind-protect
         (multiple-value-bind (in out) (sb-posix:pipe)
           (sb-thread:with-mutex ((net-in-lock net))
             (setf (net-wake-in net) in (net-wake-out net) out)
             (wake-net net))
           (setf (net-thread net) (sb-thread:make-thread #'net-loop :name "network" :arguments (list net))
                 started t))
      (unless started (net-end net))))
  net)

(defun net-close (net)
  "Stop the network and wait for its thread, but not for lookups under way: the host's resolver cannot be interrupted, and what
   comes of them is dropped."
  (net-stop net)
  (when (net-thread net) (sb-thread:join-thread (net-thread net) :timeout 5 :default nil))
  ;; Unless a later machine has its own there
  (sb-ext:compare-and-swap (symbol-value '*net*) net nil)
  nil)

;;; ---- Work that may wait ----

(defun net-ask-pool (net work done)
  "Call work on a thread of the pool, then done on the network's thread, with work's value and nil, or with nil and t if it
   failed. done is called however work ends, unless the network has stopped by then."
  (handler-case
      (spawn (lambda ()
               (let ((value nil) (failed t))
                 (unwind-protect
                      (handler-case (setf value (funcall work) failed nil)
                        (serious-condition ()))
                   (net-post net (lambda () (funcall done value failed)))))))
    ;; No thread could be made
    (error () (funcall done nil t)))
  nil)
