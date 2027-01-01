;;;; Connections to the guest's servers: machine-dial (go-linux's Dial), machine-wait-for (WaitFor) and
;;;; machine-publish (Publish, as docker run -p). The guest's end takes the host's connections on its vsock port 1018:
;;;; the host sends one Dial frame (network, address, a time limit), gets one Reply (an errno), and from then on the
;;;; connection is the one to the address: its bytes for a stream, and for datagrams each one behind its length (u16).

(in-package :cl-linux)

(defconstant +forward-port+ 1018)
(defconstant +max-datagram+ #xffff)
(defparameter *guest-forward* "/usr/lib/go-linux/forward")
(defparameter *forwarder-start* "setsid \"$1\" < /dev/null > /dev/null 2>&1 &"
  "Starts the guest's end in its role of taking the host's connections, apart from the session that starts it.")
(defconstant +publish-dial-timeout+ 30 "Seconds the guest gets to take a published address's connection.")
(defconstant +flow-idle+ 60 "Seconds a published udp address remembers a sender that sends and gets nothing.")

(define-condition connection-closed (linux-error stream-error) ()
  (:documentation "A connection to the guest that has ended, written to (or read from, once closed)."))

(defparameter *stream-networks* '("tcp" "tcp4" "tcp6" "unix"))
(defparameter *datagram-networks* '("udp" "udp4" "udp6"))

;;; ---- The connection ----

(defclass guest-connection (octet-stream)
  ((conn :initarg :conn :reader guest-connection-conn)
   (network :initarg :network :reader guest-connection-network)
   (address :initarg :address :reader guest-connection-address)
   (read-lock :initform (sb-thread:make-mutex :name "datagram read") :reader datagram-read-lock)
   ;; vsock-write lets go of the connection while it waits for the guest's credit: two writers would mix pieces
   (write-lock :initform (sb-thread:make-mutex :name "connection write") :reader connection-write-lock))
  (:documentation "A connection to an address of the guest, as a bivalent stream (see octet-stream): read-line,
   format, read-sequence. Closing it ends the connection. For datagrams (udp), use datagram-send and
   datagram-receive instead of reading and writing the stream."))

(defun vsock-failure (c e)
  "A vsock failure of connection c as the library's condition."
  (case (vsock-error-kind e)
    (:deadline (make-condition 'deadline-exceeded))
    (t (make-condition 'connection-closed :stream c :cause e
                                          :message (format nil "connection to ~a ~a: ~a" (guest-connection-network c)
                                                           (guest-connection-address c) e)))))

(defmethod octet-source-read ((c guest-connection) buf start end)
  (handler-case (vsock-read (guest-connection-conn c) buf :start start :end end)
    (vsock-error (e) (error (vsock-failure c e)))))

(defmethod octet-sink-write ((c guest-connection) buf start end)
  (sb-thread:with-mutex ((connection-write-lock c))
    (handler-case (vsock-write (guest-connection-conn c) buf :start start :end end)
      (vsock-error (e) (error (vsock-failure c e))))))

(defmethod octet-source-ready ((c guest-connection))
  (let ((v (guest-connection-conn c)))
    (sb-thread:with-mutex ((vc-lock v))
      (cond ((plusp (vc-rx-size v)) :data)
            ((or (eq (vc-err v) :eof) (vc-peer-send-done v)) :eof)
            ;; Ended otherwise (closed, reset, the machine stopped): a read signals at once
            ((or (vc-err v) (vc-closed v)) :data)))))

(defmethod octet-stream-release ((c guest-connection) abort)
  (if abort
      (vsock-reset (guest-connection-conn c))
      (ignore-errors (vsock-close (guest-connection-conn c)))))

(defmethod guest-connection-close-write ((c guest-connection))
  (finish-output c)
  (handler-case (vsock-close-write (guest-connection-conn c))
    (vsock-error (e) (error (vsock-failure c e)))))

(defmethod guest-connection-set-timeout ((c guest-connection) &key (read nil read-p) (write nil write-p))
  (flet ((at (s) (and s (+ (now-seconds) s))))
    (apply #'vsock-set-deadline (guest-connection-conn c)
           (append (and read-p (list :read (at read))) (and write-p (list :write (at write)))))))

(defun read-full (conn buf start end)
  "Read buf[start,end) whole from a vsock connection; false if it ends first."
  (loop while (< start end)
        do (let ((n (vsock-read conn buf :start start :end end)))
             (when (zerop n) (return-from read-full nil))
             (incf start n)))
  t)

(defun datagram-send (c octets &key (start 0) (end (length octets)))
  "Send octets[start,end) as one datagram (at most 65535 bytes)."
  (let ((n (- end start)))
    (when (> n +max-datagram+) (lerror "linux: a datagram of ~d bytes" n))
    (let ((framed (make-array (+ 2 n) :element-type '(unsigned-byte 8))))
      (setf (aref framed 0) (ldb (byte 8 0) n) (aref framed 1) (ldb (byte 8 8) n))
      (replace framed octets :start1 2 :start2 start :end2 end)
      (sb-thread:with-mutex ((connection-write-lock c))
        (handler-case (vsock-write (guest-connection-conn c) framed)
          (vsock-error (e) (error (vsock-failure c e)))))
      n)))

(defun datagram-receive (c &optional buf)
  "Take one datagram. Without buf, returns it as octets; with buf, puts what fits in it (the rest is lost, as with
   any datagram socket) and returns the count. nil once the connection has ended. A failure (a read time limit
   too) ends the connection: what of a datagram was read is lost, and the next could not be told from it."
  (sb-thread:with-mutex ((datagram-read-lock c))
    (handler-case
        (let ((conn (guest-connection-conn c)) (head (make-array 2 :element-type '(unsigned-byte 8))))
          (when (read-full conn head 0 2)
            (let* ((n (logior (aref head 0) (ash (aref head 1) 8)))
                   (data (make-array n :element-type '(unsigned-byte 8))))
              (unless (read-full conn data 0 n) (return-from datagram-receive nil))
              (if buf
                  (let ((k (min n (length buf)))) (replace buf data :end2 k) k)
                  data))))
      (vsock-error (e)
        (vsock-reset (guest-connection-conn c))
        (error (vsock-failure c e))))))

;;; ---- Dial ----

(defun dial-failed (network address cause)
  (error 'linux-error :message (format nil "dial ~a ~a: ~a" network address cause) :cause cause))

(defun dial-forwarder (m deadline)
  "Connect to the guest's end that takes the host's connections, starting it if the guest does not run it."
  (let ((started nil))
    (loop
      (check-live m)
      (when (past-p deadline) (error 'deadline-exceeded))
      (handler-case (return (vsock-dial (ks-vsock (machine-state m)) +forward-port+ :timeout (remaining deadline)))
        (vsock-error (e)
          (case (vsock-error-kind e)
            (:refused
             ;; Nothing listens yet
             (unless started
               (install-guest-end m deadline)
               (handler-case (run-system m (list "sh" "-c" *forwarder-start* "sh" *guest-forward*) :deadline deadline)
                 ((or machine-stopped deadline-exceeded) (e) (error e))
                 (error (e) (error 'linux-error :cause e
                                                :message (format nil "linux: start the guest's end for connections: ~a"
                                                                 e))))
               (setf started t))
             (sleep 0.002))
            (:closed (check-live m) (error e))
            (:deadline (error 'deadline-exceeded))
            (t (error e))))))))

(defun read-forward-reply (conn)
  "The errno of the guest's end's answer to a Dial frame."
  (let ((head (make-array 12 :element-type '(unsigned-byte 8))))
    (unless (read-full conn head 0 12) (lerror "linux: the guest's end closed the connection without answering"))
    (let* ((op (le-uint head 0 4)) (len (le-uint head 8 4)))
      (when (> len 4096) (lerror "linux: the guest's end answered a connection with ~d bytes" len))
      (let ((payload (make-array len :element-type '(unsigned-byte 8))))
        (unless (read-full conn payload 0 len) (lerror "linux: the guest's end closed the connection mid-answer"))
        (when (or (/= op +hp-reply+) (< len 4))
          (lerror "linux: the guest's end answered a connection with something else"))
        (le-uint payload 0 4)))))

(defun machine-dial (m network address &key timeout)
  "Connect to an address inside the machine, as a program of the guest would: network \"tcp\" and address
   \"127.0.0.1:5432\" for a server of the guest that listens on its port 5432, or \"unix\" and the guest path of a
   socket. The network is \"tcp\", \"tcp4\", \"tcp6\" or \"unix\" for a stream, or \"udp\", \"udp4\" or \"udp6\" for
   datagrams. Returns a guest-connection (close it when done). The machine needs no network: the connection
   reaches the guest's loopback interface. timeout (seconds) bounds the connecting, not the connection; past it,
   deadline-exceeded. A refusal of the guest's kernel is a linux-error whose cause is the errno
   (error-is c :econnrefused). The path of a \"unix\" socket is one of the kernel's own file system, also in a
   machine on a container's image: a socket of the image is not found by its path there."
  (unless (or (member network *stream-networks* :test #'string=) (member network *datagram-networks* :test #'string=))
    (dial-failed network address (format nil "unknown network ~a" network)))
  (check-live m)
  (guest-end-bytes)
  (let* ((deadline (deadline-from timeout))
         (conn (handler-case (dial-forwarder m deadline)
                 ((or machine-stopped deadline-exceeded) (e) (error e))
                 (error (e) (dial-failed network address e))))
         (ok nil))
    (unwind-protect
         (let ((request (make-enc)))
           (enc-string request network)
           (enc-string request address)
           ;; The guest's own time limit for connecting (ns, 0 for none)
           (enc-u64 request (if deadline (max 1 (round (* (remaining deadline) 1d9))) 0))
           (let ((frame (make-array (+ 12 (length request)) :element-type '(unsigned-byte 8))))
             (replace frame (le-bytes 4 +hp-dial+))
             (replace frame (le-bytes 4 (length request)) :start1 8)
             (replace frame request :start1 12)
             (vsock-set-deadline conn :read deadline :write deadline)
             (let ((errno (handler-case (progn (vsock-write conn frame) (read-forward-reply conn))
                            (vsock-error (e)
                              (if (eq (vsock-error-kind e) :deadline)
                                  (error 'deadline-exceeded)
                                  (progn (check-live m) (dial-failed network address e)))))))
               (unless (zerop errno) (dial-failed network address (make-errno errno)))
               (vsock-set-deadline conn :read nil :write nil)
               (setf ok t)
               (make-instance 'guest-connection :conn conn :network network :address address))))
      (unless ok (vsock-reset conn)))))

(defun machine-wait-for (m network address &key timeout)
  "Wait until a server of the guest takes connections at address: true once a connection as machine-dial makes it
   succeeds. Past timeout (seconds), deadline-exceeded, whose cause is the last failure; a machine that stops,
   machine-stopped. For datagrams there is nothing to wait for: a datagram socket connects to any address. Paths
   are as machine-dial's."
  (check-live m)
  (guest-end-bytes)                     ; below, its lack would be one more failure to wait out
  (let ((deadline (deadline-from timeout)))
    (loop
      (let ((failure (handler-case (progn (close (machine-dial m network address :timeout (remaining deadline))) nil)
                       (machine-stopped (e) (error e))
                       (error (e) e))))
        (unless failure (return t))
        (when (or (typep failure 'deadline-exceeded) (past-p deadline))
          (error 'deadline-exceeded :cause failure
                                    :message (format nil "linux: no server at ~a of the guest yet: ~a" address failure)))
        (sleep *ready-retry*)))))

;;; ---- Publish ----

(defstruct (published-port (:constructor %make-published-port (machine network guest socket host port)))
  "An address of the guest that machine-publish made reachable from outside the machine."
  machine network guest socket host port
  (lock (sb-thread:make-mutex :name "published port"))
  (cv (sb-thread:make-waitqueue))
  (carrying 0)                          ; connections whose guest's side has not ended, and the serving
  (outside nil)                         ; the host's sockets it carries
  (server nil)                          ; the thread that serves it, while it does
  (closer nil)                          ; what machine-close calls for it
  (closed nil))

(defun parse-host-address (address)
  "\"host:port\" -> (values host-octets port)."
  (let ((colon (position #\: address :from-end t)))
    (flet ((bad (why) (error 'linux-error :message (format nil "linux: listen ~a: ~a" address why))))
      (unless colon (bad "missing port in address"))
      (let ((host (string-trim "[]" (subseq address 0 colon)))
            (port (ignore-errors (parse-integer address :start (1+ colon)))))
        (unless (and port (<= 0 port 65535)) (bad "invalid port"))
        (values (cond ((member host '("" "0.0.0.0") :test #'string=) #(0 0 0 0))
                      ((string= host "localhost") #(127 0 0 1))
                      (t (or (ignore-errors (sb-bsd-sockets:make-inet-address host)) (bad "invalid IPv4 address"))))
                port)))))

(defun port-hold (p) (sb-thread:with-mutex ((published-port-lock p)) (incf (published-port-carrying p))))
(defun port-release (p)
  (sb-thread:with-mutex ((published-port-lock p))
    (decf (published-port-carrying p))
    (sb-thread:condition-broadcast (published-port-cv p))))

(defun socket-send-all (socket buf n)
  (let ((at 0))
    (loop while (< at n)
          do (incf at (sb-bsd-sockets:socket-send socket (if (zerop at) buf (subseq buf at n)) (- n at))))))

(defun carry (p outside)
  "Carry one connection of a published tcp address to the guest and back until both ways have ended."
  (let ((guest-ended nil))
    (flet ((ended () (unless guest-ended (setf guest-ended t) (port-release p))))
      (unwind-protect
           (let ((inside (ignore-errors (machine-dial (published-port-machine p) "tcp" (published-port-guest p)
                                                      :timeout +publish-dial-timeout+))))
             (when inside
               (unwind-protect
                    (let* ((conn (guest-connection-conn inside))
                           (in (spawn (lambda ()
                                        (ignore-errors
                                         (let ((buf (make-array 65536 :element-type '(unsigned-byte 8))))
                                           (loop (multiple-value-bind (b n) (sb-bsd-sockets:socket-receive outside buf nil)
                                                   (declare (ignore b))
                                                   (when (or (null n) (zerop n)) (return))
                                                   (vsock-write conn buf :end n)))))
                                        ;; The end of one way is passed on; the other goes on
                                        (ignore-errors (vsock-close-write conn))))))
                      (ignore-errors
                       (let ((buf (make-array 65536 :element-type '(unsigned-byte 8))))
                         (loop for n = (vsock-read conn buf) until (zerop n)
                               do (socket-send-all outside buf n))))
                      (ignore-errors (sb-bsd-sockets:socket-shutdown outside :direction :output))
                      (ended)
                      (join in))
                 (ignore-errors (close inside)))))
        (ended)
        (sb-thread:with-mutex ((published-port-lock p))
          (setf (published-port-outside p) (remove outside (published-port-outside p))))
        (ignore-errors (sb-bsd-sockets:socket-close outside))))))

(defun serve-tcp (p)
  (let* ((socket (published-port-socket p)) (fd (sb-bsd-sockets:socket-file-descriptor socket)))
    (loop until (published-port-closed p)
          do (when (and (ignore-errors (sb-sys:wait-until-fd-usable fd :input 0.1)) (not (published-port-closed p)))
               ;; Under the lock that the close takes: the descriptor is not another's by then
               (let ((outside (sb-thread:with-mutex ((published-port-lock p))
                                (unless (published-port-closed p)
                                  (ignore-errors (sb-bsd-sockets:socket-accept socket)))))
                     (held nil))
                 (when outside
                   (handler-case
                       (progn
                         ;; An accepted socket takes the listener's non-blocking mode on BSD and macOS
                         (setf (sb-bsd-sockets:non-blocking-mode outside) nil)
                         (sb-thread:with-mutex ((published-port-lock p))
                           (incf (published-port-carrying p))
                           (push outside (published-port-outside p))
                           (setf held t))
                         (spawn (lambda () (carry p outside))))
                     (error ()
                       ;; This connection is dropped; the port goes on
                       (when held
                         (sb-thread:with-mutex ((published-port-lock p))
                           (setf (published-port-outside p) (remove outside (published-port-outside p))))
                         (port-release p))
                       (ignore-errors (sb-bsd-sockets:socket-close outside))))))))))

(defun serve-udp (p)
  (let* ((socket (published-port-socket p)) (fd (sb-bsd-sockets:socket-file-descriptor socket))
         (flows (make-hash-table :test 'equal)) (lock (sb-thread:make-mutex :name "udp flows"))
         (buf (make-array +max-datagram+ :element-type '(unsigned-byte 8))))
    (unwind-protect
         (loop until (published-port-closed p)
               do (when (and (ignore-errors (sb-sys:wait-until-fd-usable fd :input 0.1))
                             (not (published-port-closed p)))
                    (multiple-value-bind (b n host port)
                        (sb-thread:with-mutex ((published-port-lock p))
                          (unless (published-port-closed p)
                            (ignore-errors (sb-bsd-sockets:socket-receive socket buf nil))))
                      (declare (ignore b))
                      (when n
                        (let* ((key (format nil "~{~d~^.~}:~d" (coerce host 'list) port))
                               (flow (sb-thread:with-mutex (lock) (gethash key flows))))
                          (unless flow
                            (setf flow (ignore-errors (machine-dial (published-port-machine p) "udp"
                                                                    (published-port-guest p)
                                                                    :timeout +publish-dial-timeout+)))
                            (when flow
                              (sb-thread:with-mutex (lock) (setf (gethash key flows) flow))
                              (let ((flow flow) (host host) (port port) (key key))
                                (spawn (lambda ()
                                         (unwind-protect
                                              (ignore-errors
                                               (loop (guest-connection-set-timeout flow :read +flow-idle+)
                                                     (let ((answer (datagram-receive flow)))
                                                       (unless answer (return))
                                                       ;; The socket is closed by published-port-close under this lock
                                                       (sb-thread:with-mutex ((published-port-lock p))
                                                         (when (published-port-closed p) (return))
                                                         (sb-bsd-sockets:socket-send socket answer (length answer)
                                                                                     :address (list host port))))))
                                           (sb-thread:with-mutex (lock) (remhash key flows))
                                           (ignore-errors (close flow :abort t))))))))
                          ;; A datagram the guest does not take is lost, as datagrams are
                          (when flow
                            (ignore-errors (guest-connection-set-timeout flow :read +flow-idle+))
                            (ignore-errors (datagram-send flow buf :end n))))))))
      (sb-thread:with-mutex (lock)
        (loop for flow being the hash-values of flows do (ignore-errors (close flow :abort t)))))))

(defun machine-publish (m network host-address guest-address)
  "Make an address of the guest reachable from outside the machine, as docker run -p does: listen on host-address
   (\"127.0.0.1:8080\", or port 0 for a free one) and carry each connection to guest-address (\"127.0.0.1:80\")
   inside the machine. The network is \"tcp\" or \"udp\". Returns a published-port (published-port-host and
   published-port-port are where it listens), closed by published-port-close or the machine's close.

   Who may connect is decided by host-address, as for any listener of the host's: 127.0.0.1 is this computer only.
   A tcp connection made while nothing listens at guest-address is closed at once. With udp the datagrams of each
   sender are one flow to guest-address, whose answers go back to that sender; a flow without datagrams for a
   minute is forgotten."
  (check-live m)
  (unless (member network '("tcp" "udp") :test #'string=)
    (lerror "linux: publish: unknown network ~a" network))
  (guest-end-bytes)                     ; its connections would only be closed without it
  (multiple-value-bind (host port) (parse-host-address host-address)
    (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type (if (string= network "tcp") :stream :datagram)
                                                             :protocol (if (string= network "tcp") :tcp :udp))))
      (handler-case
          (progn
            (setf (sb-bsd-sockets:sockopt-reuse-address socket) (string= network "tcp"))
            (sb-bsd-sockets:socket-bind socket host port)
            (when (string= network "tcp") (sb-bsd-sockets:socket-listen socket 128)))
        (error (e)
          (ignore-errors (sb-bsd-sockets:socket-close socket))
          (error 'linux-error :cause e :message (format nil "linux: listen ~a ~a: ~a" network host-address e))))
      (setf (sb-bsd-sockets:non-blocking-mode socket) t)
      (multiple-value-bind (bound-host bound-port) (sb-bsd-sockets:socket-name socket)
        (let ((p (%make-published-port m network guest-address socket
                                       (format nil "~{~d~^.~}" (coerce bound-host 'list)) bound-port)))
          ;; The serving counts as carrying until it ends: what it accepts is counted before shutdown can see none
          (port-hold p)
          (setf (published-port-closer p) (lambda () (published-port-close p)))
          (unless (add-machine-closer m (published-port-closer p))
            (published-port-close p)
            (check-live m)
            (error 'machine-stopped :message "linux: the machine has stopped"))
          (sb-thread:make-thread (lambda ()
                                   (unwind-protect
                                        ;; Whatever fails in the serving ends it, not the process
                                        (ignore-errors
                                         (sb-thread:with-mutex ((published-port-lock p)) (setf (published-port-server p) sb-thread:*current-thread*))
                                         (if (string= network "tcp") (serve-tcp p) (serve-udp p)))
                                     ;; The socket is closed by published-port-close alone (under its lock)
                                     (published-port-close p)
                                     (sb-thread:with-mutex ((published-port-lock p)) (setf (published-port-server p) nil))
                                     (port-release p)))
                                 :name (format nil "publish ~a" host-address))
          p)))))

(defun published-port-close (p)
  "Stop listening. Connections it carries go on until they end; the machine's close ends them."
  (sb-thread:with-mutex ((published-port-lock p))
    (unless (published-port-closed p)
      (setf (published-port-closed p) t)
      ;; At once: a connection made after the close must not be taken
      ;; On Linux a socket that is closed while the serving thread polls it lives until that returns, which the shutdown has it do
      (ignore-errors (sb-bsd-sockets:socket-shutdown (published-port-socket p) :direction :io))
      (ignore-errors (sb-bsd-sockets:socket-close (published-port-socket p)))
      (when (published-port-closer p)
        (remove-machine-closer (published-port-machine p) (published-port-closer p))))
    ;; Once the machine has stopped, the host's side of what it carries is ended too
    (when (machine-stopped-p (published-port-machine p))
      (dolist (s (published-port-outside p))
        (ignore-errors (sb-bsd-sockets:socket-shutdown s :direction :io))))
    ;; And the port is free for another only then. The shutdown makes that soon, unless the thread is busy with a datagram
    #-darwin
    (loop with deadline = (deadline-from 0.2)
          until (or (member (published-port-server p) (list nil sb-thread:*current-thread*)) (past-p deadline))
          do (timed-wait (published-port-cv p) (published-port-lock p) deadline)))
  nil)

(defun published-port-shutdown (p &key timeout)
  "Stop listening, as published-port-close, and wait until each connection it carries has had its guest's side end
   and what the guest sent before that has been passed on, or until timeout (seconds): a machine closed after it
   has lost nothing a server of the guest sent. Past timeout, deadline-exceeded."
  (published-port-close p)
  (let ((deadline (deadline-from timeout)))
    (sb-thread:with-mutex ((published-port-lock p))
      (loop until (zerop (published-port-carrying p))
            do (when (past-p deadline) (error 'deadline-exceeded))
               (timed-wait (published-port-cv p) (published-port-lock p) deadline))))
  nil)
