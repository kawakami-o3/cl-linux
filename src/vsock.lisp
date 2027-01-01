;;;; Host side of vsock: AF_VSOCK between host and guest (stream only). Same protocol as go-linux's
;;;; internal/vsock. It knows nothing about the kernel: guest packets come in through vsock-handle-packet, and
;;;; packets for the guest are passed to the function (deliver) given at creation. The host CID is 2; the
;;;; guest CID is reported by the kernel.
;;;;
;;;; Packet: a 44-byte header (struct virtio_vsock_hdr, little-endian) and a payload.
;;;; Errors are vsock-error (kind is :refused :reset :closed :peer-closed-receive :port-in-use :deadline).
;;;; A read returns 0 once the peer has finished sending (Go's io.EOF).
(in-package :cl-linux)

(defconstant +vsock-host-cid+ 2)
(defconstant +vsock-header-size+ 44)
(defconstant +vs-stream+ 1)
(defconstant +vs-request+ 1)
(defconstant +vs-response+ 2)
(defconstant +vs-reset+ 3)
(defconstant +vs-shutdown+ 4)
(defconstant +vs-rw+ 5)
(defconstant +vs-credit-update+ 6)
(defconstant +vs-credit-request+ 7)
(defconstant +vs-shutdown-receive+ 1)
(defconstant +vs-shutdown-send+ 2)
(defconstant +vs-receive-window+ (* 256 1024) "Per-connection host buffer: the credit given to the guest")
(defconstant +vs-default-max-payload+ 4096 "Payload limit until the kernel reports its maximum packet size")
(defconstant +vs-max-payload-limit+ (* 64 1024))
(defconstant +vs-first-host-port+ 49152 "First host-side port used for Dial")
(defparameter *vs-close-timeout* 8 "Seconds to wait for the guest's reset after Close (Linux VSOCK_CLOSE_TIMEOUT)")
(defparameter *vs-credit-retry* 0.5 "Interval (seconds) at which a writer without credit asks the guest again")

(defconstant +longest-timeout+ (* 1000 86400) "Seconds: a thousand days. The timers of macOS take 100,000,000 at most.")

(defun wait-semaphore (sem timeout)
  "wait-on-semaphore for any timeout: SBCL refuses 0, the time left at a deadline that has come, and very long ones."
  (if (and timeout (<= timeout 0))
      (sb-thread:try-semaphore sem)
      (sb-thread:wait-on-semaphore sem :timeout (and timeout (min timeout +longest-timeout+)))))

(define-condition vsock-error (error)
  ((kind :initarg :kind :reader vsock-error-kind))
  (:report (lambda (c s) (format s "vsock: ~(~a~)" (vsock-error-kind c)))))

(defun vsock-fail-with (kind) (error 'vsock-error :kind kind))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; ---- Thread pool for short host-side jobs ----
;;; Creating a thread is expensive (3-4ms each with a 256MB control stack). vsock and sessions run receiving
;;; and waiting for Close on separate threads per connection, so finished threads are pooled and reused
;;; (the equivalent of Go's goroutines).

(defstruct (future (:constructor make-future ()))
  (sem (sb-thread:make-semaphore)) (values nil) (error nil))

(defvar *pool-idle* nil "(semaphore . job slot) for each thread waiting for a job")
(defvar *pool-lock* (sb-thread:make-mutex :name "host pool"))
(defvar *pool-threads* 0 "Number of threads created for the pool")

(defun pool-worker (cell)
  (loop
    (let ((job (cdr cell)))
      (setf (cdr cell) nil)
      (funcall job))
    (sb-thread:with-mutex (*pool-lock*) (push cell *pool-idle*))
    (sb-thread:wait-on-semaphore (car cell))))

(defun spawn (fn)
  "Run fn on a pool thread and return a future. join waits for its values (an error from fn is
   re-signaled there)."
  (let* ((f (make-future))
         (job (lambda ()
                (handler-case (setf (future-values f) (multiple-value-list (funcall fn)))
                  (error (e) (setf (future-error f) e)))
                (sb-thread:signal-semaphore (future-sem f) 1000000)))
         (cell (sb-thread:with-mutex (*pool-lock*) (pop *pool-idle*))))
    (if cell
        (progn (setf (cdr cell) job) (sb-thread:signal-semaphore (car cell)))
        (let ((cell (cons (sb-thread:make-semaphore) job)))
          (sb-thread:with-mutex (*pool-lock*) (incf *pool-threads*))
          (sb-thread:make-thread #'pool-worker :name "host pool" :arguments (list cell))))
    f))

(defun join (f &key timeout)
  "Wait for the future's values. If it does not finish within timeout seconds, return (values nil :timeout)."
  (unless (wait-semaphore (future-sem f) timeout)
    (return-from join (values nil :timeout)))
  (when (future-error f) (error (future-error f)))
  (values-list (future-values f)))
(defun u32 (x) (ldb (byte 32 0) x))

;;; ---- Header ----

(defstruct (vhdr (:conc-name vh-))
  (src-cid 0) (dst-cid 0) (src-port 0) (dst-port 0) (len 0) (type 0) (op 0) (flags 0) (buf-alloc 0) (fwd-cnt 0))

(defun le-ref (v off n) (loop for i below n sum (ash (aref v (+ off i)) (* 8 i))))
(defun le-set (v off n x) (dotimes (i n) (setf (aref v (+ off i)) (ldb (byte 8 (* 8 i)) x))))

(defun decode-vhdr (p)
  (make-vhdr :src-cid (le-ref p 0 8) :dst-cid (le-ref p 8 8) :src-port (le-ref p 16 4) :dst-port (le-ref p 20 4)
             :len (le-ref p 24 4) :type (le-ref p 28 2) :op (le-ref p 30 2) :flags (le-ref p 32 4)
             :buf-alloc (le-ref p 36 4) :fwd-cnt (le-ref p 40 4)))

(defun encode-vpacket (h payload &optional (start 0) (end (length payload)))
  "Build one packet from header h and start..end of payload (the payload is copied only once, here)."
  (let* ((n (if payload (- end start) 0))
         (p (make-array (+ +vsock-header-size+ n) :element-type '(unsigned-byte 8) :initial-element 0)))
    (le-set p 0 8 (vh-src-cid h)) (le-set p 8 8 (vh-dst-cid h))
    (le-set p 16 4 (vh-src-port h)) (le-set p 20 4 (vh-dst-port h))
    (le-set p 24 4 n) (le-set p 28 2 (vh-type h)) (le-set p 30 2 (vh-op h))
    (le-set p 32 4 (vh-flags h)) (le-set p 36 4 (vh-buf-alloc h)) (le-set p 40 4 (vh-fwd-cnt h))
    (when payload (replace p payload :start1 +vsock-header-size+ :start2 start :end2 end))
    p))

;;; ---- Host ----

(defstruct (vsock-host (:constructor %make-vsock-host))
  deliver
  (lock (sb-thread:make-mutex :name "vsock host"))
  (ready-q (sb-thread:make-waitqueue))
  (guest-cid 0)
  (ready nil)
  (max-payload +vs-default-max-payload+)
  (conns (make-hash-table :test 'equal)) ; (host port . guest port) -> connection
  (listeners (make-hash-table))
  (next-port +vs-first-host-port+)
  (closed nil))

(defun make-vsock-host (deliver)
  "Create a host that passes packets for the guest to deliver. deliver must not block or call back
   into the host."
  (%make-vsock-host :deliver deliver))

(defun vsock-guest-ready (h guest-cid max-packet)
  "What the kernel driver reports at startup: the guest CID and the largest packet it can receive
   (header included)."
  (sb-thread:with-mutex ((vsock-host-lock h))
    (setf (vsock-host-guest-cid h) guest-cid)
    (let ((payload (- max-packet +vsock-header-size+)))
      (when (plusp payload)
        (setf (vsock-host-max-payload h) (min payload +vs-max-payload-limit+))))
    (setf (vsock-host-ready h) t)
    (sb-thread:condition-broadcast (vsock-host-ready-q h))))

(defstruct (vsock-conn (:conc-name vc-))
  host key (guest-cid 0) (max-payload +vs-default-max-payload+)
  (lock (sb-thread:make-mutex :name "vsock conn"))
  (q (sb-thread:make-waitqueue))
  (connected nil)
  (err nil) ; why the connection ended (a keyword); nil while alive
  ;; receive: what the guest sent that has not been read yet. A list of chunks (oldest first), the read
  ;; position in the first chunk, and the total byte count (concatenating the chunks would cost a copy
  ;; proportional to the buffered amount on every packet)
  (rx nil) (rx-tail nil) (rx-head 0) (rx-size 0)
  (fwd-cnt 0) (fwd-cnt-sent 0) (peer-send-done nil)
  ;; send: the guest's credit
  (tx-cnt 0) (peer-buf-alloc 0) (peer-fwd-cnt 0) (peer-recv-done nil) (send-done nil) (closed nil)
  (torn nil) ; the guest's end closed both ways at once: whoever had it was killed, or the guest powered off
  (read-deadline nil) (write-deadline nil)
  (waiters 0 :type fixnum)) ; threads in vc-wait

(defun vsock-host-close (h)
  "Reset all connections and refuse new ones."
  (let (conns)
    (sb-thread:with-mutex ((vsock-host-lock h))
      (loop for c being the hash-values of (vsock-host-conns h) do (push c conns))
      (clrhash (vsock-host-conns h))
      (clrhash (vsock-host-listeners h))
      (setf (vsock-host-closed h) t)
      (sb-thread:condition-broadcast (vsock-host-ready-q h)))
    (dolist (c conns)
      (sb-thread:with-mutex ((vc-lock c)) (vc-fail c :closed)))))

(defun now-seconds () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun timed-wait (q lock until)
  "Wait on q holding lock, until until (a now-seconds time) if given. Always returns holding lock
   (SBCL's condition-wait returns nil without the lock on timeout, so it is re-acquired)."
  (if until
      (let ((left (- until (now-seconds))))
        (when (plusp left)
          (or (sb-thread:condition-wait q lock :timeout left)
              (sb-thread:grab-mutex lock))))
      (sb-thread:condition-wait q lock)))

(defun vc-wait (c &optional until)
  "Wait on c's condition variable (call with c's lock held)."
  (incf (vc-waiters c))
  (unwind-protect (timed-wait (vc-q c) (vc-lock c) until)
    (decf (vc-waiters c))))

(declaim (inline vc-wake))
(defun vc-wake (c)
  "Wake c's waiters (call with c's lock held). Only when there are any: SBCL's broadcast is a system call on
   macOS even when no thread waits, and it would be made for every packet."
  (when (plusp (vc-waiters c)) (sb-thread:condition-broadcast (vc-q c))))

(defun vsock-dial (h guest-port &key timeout)
  "Connect to a port the guest listens on. Waits for the driver to come up and for the guest to respond.
   :deadline after timeout seconds."
  (let ((until (and timeout (+ (now-seconds) timeout))) c)
    (sb-thread:with-mutex ((vsock-host-lock h))
      (loop until (or (vsock-host-ready h) (vsock-host-closed h))
            do (when (and until (<= until (now-seconds))) (vsock-fail-with :deadline))
               (timed-wait (vsock-host-ready-q h) (vsock-host-lock h) until))
      (when (vsock-host-closed h) (vsock-fail-with :closed))
      (setf c (make-vsock-conn :host h :guest-cid (vsock-host-guest-cid h) :max-payload (vsock-host-max-payload h)))
      (loop (let ((key (cons (vsock-host-next-port h) guest-port)))
              (setf (vsock-host-next-port h) (u32 (1+ (vsock-host-next-port h))))
              (when (< (vsock-host-next-port h) +vs-first-host-port+)
                (setf (vsock-host-next-port h) +vs-first-host-port+))
              (unless (gethash key (vsock-host-conns h))
                (setf (vc-key c) key (gethash key (vsock-host-conns h)) c)
                (return)))))
    (let ((err (sb-thread:with-mutex ((vc-lock c))
                 (vc-send c +vs-request+ 0 nil)
                 (loop until (vc-connected c)
                       do (when (and until (<= until (now-seconds)))
                            (vc-send c +vs-reset+ 0 nil)
                            (vc-fail c :deadline)
                            (return))
                          (vc-wait c until))
                 (vc-err c))))
      (when err
        (when (eq err :deadline) (vsock-forget h c))
        (vsock-fail-with err)))
    c))

(defun vsock-listen (h port accept)
  "Accept connections from the guest to host port port: accept is called on a separate thread per
   connection. Returns a function that stops listening."
  (sb-thread:with-mutex ((vsock-host-lock h))
    (when (vsock-host-closed h) (vsock-fail-with :closed))
    (when (gethash port (vsock-host-listeners h)) (vsock-fail-with :port-in-use))
    (setf (gethash port (vsock-host-listeners h)) accept))
  (lambda () (sb-thread:with-mutex ((vsock-host-lock h)) (remhash port (vsock-host-listeners h)))))

(defun vsock-forget (h c)
  (sb-thread:with-mutex ((vsock-host-lock h))
    (when (eq (gethash (vc-key c) (vsock-host-conns h)) c)
      (remhash (vc-key c) (vsock-host-conns h)))))

(defun vsock-handle-packet (h pkt)
  "Receive one packet sent by the guest. Does not block. Does not keep pkt."
  (when (< (length pkt) +vsock-header-size+) (return-from vsock-handle-packet))
  (let ((hdr (decode-vhdr pkt)))
    (when (> (vh-len hdr) (- (length pkt) +vsock-header-size+)) (return-from vsock-handle-packet))
    (let ((payload (subseq pkt +vsock-header-size+ (+ +vsock-header-size+ (vh-len hdr))))
          (key (cons (vh-dst-port hdr) (vh-src-port hdr)))
          c guest-cid accept)
      (sb-thread:with-mutex ((vsock-host-lock h))
        (setf c (gethash key (vsock-host-conns h))
              guest-cid (vsock-host-guest-cid h))
        (let ((listener (gethash (vh-dst-port hdr) (vsock-host-listeners h))))
          (when (and (null c) listener (= (vh-type hdr) +vs-stream+) (= (vh-op hdr) +vs-request+))
            ;; the guest connects to a port the host listens on
            (setf accept listener
                  c (make-vsock-conn :host h :key key :guest-cid (vh-src-cid hdr)
                                     :max-payload (vsock-host-max-payload h) :connected t
                                     :peer-buf-alloc (vh-buf-alloc hdr) :peer-fwd-cnt (vh-fwd-cnt hdr))
                  (gethash key (vsock-host-conns h)) c))))
      (cond (accept
             (sb-thread:with-mutex ((vc-lock c)) (vc-send c +vs-response+ 0 nil))
             (spawn (lambda () (funcall accept c))))
            ((or (null c) (/= (vh-type hdr) +vs-stream+))
             ;; no such connection here: report it with a reset (do not answer a reset)
             (unless (= (vh-op hdr) +vs-reset+)
               (funcall (vsock-host-deliver h)
                        (encode-vpacket (make-vhdr :src-cid +vsock-host-cid+ :dst-cid guest-cid
                                                   :src-port (vh-dst-port hdr) :dst-port (vh-src-port hdr)
                                                   :type (vh-type hdr) :op +vs-reset+)
                                        nil))))
            ((vc-handle c hdr payload) (vsock-forget h c))))))

;;; ---- Connection ----

(defun vc-send (c op flags payload &optional (start 0) (end (and payload (length payload))))
  "Send one packet of the connection to the guest (call with c's lock held)."
  (setf (vc-fwd-cnt-sent c) (vc-fwd-cnt c))
  (funcall (vsock-host-deliver (vc-host c))
           (encode-vpacket (make-vhdr :src-cid +vsock-host-cid+ :dst-cid (vc-guest-cid c)
                                      :src-port (car (vc-key c)) :dst-port (cdr (vc-key c))
                                      :type +vs-stream+ :op op :flags flags
                                      :buf-alloc +vs-receive-window+ :fwd-cnt (vc-fwd-cnt c))
                           payload start end)))

(defun vc-fail (c err)
  "End the connection with err and wake up waiters (call with c's lock held). The first reason is kept."
  (unless (vc-err c) (setf (vc-err c) err))
  (setf (vc-connected c) t)
  (vc-wake c))

(defun vc-handle (c hdr payload)
  "Receive one packet for the connection. True if the connection has ended and can be forgotten."
  (sb-thread:with-mutex ((vc-lock c))
    (setf (vc-peer-buf-alloc c) (vh-buf-alloc hdr)
          (vc-peer-fwd-cnt c) (vh-fwd-cnt hdr))
    (let ((op (vh-op hdr)))
      (cond ((= op +vs-response+) (setf (vc-connected c) t))
            ((= op +vs-reset+)
             (vc-fail c (if (vc-connected c) :reset :refused))
             (return-from vc-handle t))
            ((= op +vs-rw+)
             ;; the guest respects the credit given; data beyond the window is an error and ends the connection
             (when (> (+ (vc-rx-size c) (length payload)) +vs-receive-window+)
               (vc-send c +vs-reset+ 0 nil)
               (vc-fail c :reset)
               (return-from vc-handle t))
             (when (plusp (length payload))
               (let ((cell (list payload)))
                 (if (vc-rx c) (setf (cdr (vc-rx-tail c)) cell) (setf (vc-rx c) cell (vc-rx-head c) 0))
                 (setf (vc-rx-tail c) cell)
                 (incf (vc-rx-size c) (length payload)))))
            ((= op +vs-shutdown+)
             (when (and (logtest (vh-flags hdr) +vs-shutdown-send+) (logtest (vh-flags hdr) +vs-shutdown-receive+) (not (vc-peer-send-done c)))
               (setf (vc-torn c) t))
             (when (logtest (vh-flags hdr) +vs-shutdown-send+) (setf (vc-peer-send-done c) t))
             (when (logtest (vh-flags hdr) +vs-shutdown-receive+) (setf (vc-peer-recv-done c) t))
             (when (and (vc-peer-send-done c) (vc-peer-recv-done c))
               ;; the guest closed the socket: finish closing with a reset. What was sent can be read here
               (vc-send c +vs-reset+ 0 nil)
               (vc-fail c :eof)
               (return-from vc-handle t)))
            ((= op +vs-credit-request+) (vc-send c +vs-credit-update+ 0 nil))))
    (vc-wake c)
    nil))

(defun vsock-read (c buf &key (start 0) (end (length buf)))
  "Read what the guest sent into buf. Returns the number of bytes read; 0 once the peer has finished
   sending and everything has been read."
  (when (= start end) (return-from vsock-read 0))
  (sb-thread:with-mutex ((vc-lock c))
    (loop while (zerop (vc-rx-size c))
          do (cond ((vc-closed c) (vsock-fail-with :closed))
                   ((eq (vc-err c) :eof) (return-from vsock-read 0))
                   ((vc-err c) (vsock-fail-with (vc-err c)))
                   ((vc-peer-send-done c) (return-from vsock-read 0))
                   ((and (vc-read-deadline c) (<= (vc-read-deadline c) (now-seconds))) (vsock-fail-with :deadline)))
             (vc-wait c (vc-read-deadline c)))
    (let ((n 0))
      ;; copy from the chunk list until buf is full or the list is empty
      (loop while (and (vc-rx c) (< (+ start n) end))
            do (let* ((chunk (car (vc-rx c))) (head (vc-rx-head c))
                      (k (min (- end start n) (- (length chunk) head))))
                 (replace buf chunk :start1 (+ start n) :start2 head :end2 (+ head k))
                 (incf n k)
                 (if (= (+ head k) (length chunk))
                     (setf (vc-rx c) (cdr (vc-rx c)) (vc-rx-head c) 0)
                     (setf (vc-rx-head c) (+ head k)))))
      (decf (vc-rx-size c) n)
      (setf (vc-fwd-cnt c) (u32 (+ (vc-fwd-cnt c) n)))
      ;; after reading 1/4 of the window since the last report, report the free space to the guest
      ;; (few reports even under steady flow)
      (when (and (null (vc-err c)) (>= (u32 (- (vc-fwd-cnt c) (vc-fwd-cnt-sent c))) (floor +vs-receive-window+ 4)))
        (vc-send c +vs-credit-update+ 0 nil))
      n)))

(defun s32 (x) (if (>= x (expt 2 31)) (- x (expt 2 32)) x))

(defun vsock-write (c data &key (start 0) (end (length data)))
  "Send data to the guest, waiting for the guest's credit as long as needed."
  (sb-thread:with-mutex ((vc-lock c))
    (loop while (< start end)
          do (cond ((or (vc-closed c) (vc-send-done c)) (vsock-fail-with :closed))
                   ((eq (vc-err c) :eof) (vsock-fail-with :peer-closed-receive))
                   ((vc-err c) (vsock-fail-with (vc-err c)))
                   ((vc-peer-recv-done c) (vsock-fail-with :peer-closed-receive))
                   ((and (vc-write-deadline c) (<= (vc-write-deadline c) (now-seconds))) (vsock-fail-with :deadline)))
             (let ((credit (u32 (- (vc-peer-buf-alloc c) (u32 (- (vc-tx-cnt c) (vc-peer-fwd-cnt c)))))))
               (if (<= (s32 credit) 0)
                   ;; no credit: ask the guest for its counts; wait for a packet or until it is time to ask again
                   (progn (vc-send c +vs-credit-request+ 0 nil)
                          (vc-wait c (let ((retry (+ (now-seconds) *vs-credit-retry*)))
                                       (if (vc-write-deadline c) (min retry (vc-write-deadline c)) retry))))
                   (let ((n (min (- end start) (vc-max-payload c) credit)))
                     (setf (vc-tx-cnt c) (u32 (+ (vc-tx-cnt c) n)))
                     (vc-send c +vs-rw+ 0 data start (+ start n))
                     (incf start n)))))
    t))

(defun vsock-taken-p (c timeout)
  "Whether the guest's program at the other end has received all that was sent, or does within timeout seconds. True too of a connection
   that is at its end, as nothing waits there."
  (sb-thread:with-mutex ((vc-lock c))
    (let* ((now (now-seconds)) (until (+ now timeout)) (ask now))
      (loop (when (or (vc-closed c) (vc-err c) (vc-peer-recv-done c) (= (vc-tx-cnt c) (vc-peer-fwd-cnt c))) (return t))
            (setf now (now-seconds))
            (when (>= now until) (return nil))
            ;; Its answer has the guest's count
            (when (>= now ask) (vc-send c +vs-credit-request+ 0 nil) (setf ask (+ now 0.005)))
            (vc-wait c (min ask until))))))

(defun vsock-close-write (c)
  "Tell the guest the host will send no more (the guest's reader sees end of file). Reading can continue."
  (sb-thread:with-mutex ((vc-lock c))
    (when (or (vc-closed c) (vc-send-done c)) (vsock-fail-with :closed))
    (setf (vc-send-done c) t)
    (unless (vc-err c) (vc-send c +vs-shutdown+ +vs-shutdown-send+ nil))
    (vc-wake c)
    t))

(defun vsock-close (c)
  "Close both directions. The guest answers a two-way shutdown with a reset; if it does not answer
   within *vs-close-timeout* seconds, the host resets."
  (let (alive)
    (sb-thread:with-mutex ((vc-lock c))
      (when (vc-closed c) (vsock-fail-with :closed))
      (setf (vc-closed c) t
            alive (null (vc-err c)))
      (when alive (vc-send c +vs-shutdown+ (logior +vs-shutdown-receive+ +vs-shutdown-send+) nil))
      (vc-wake c))
    (if alive
        (spawn
         (lambda ()
           (let ((until (+ (now-seconds) *vs-close-timeout*)))
             (sb-thread:with-mutex ((vc-lock c))
               (loop while (and (null (vc-err c)) (< (now-seconds) until)) do (vc-wait c until))
               (unless (vc-err c)
                 (vc-send c +vs-reset+ 0 nil)
                 (vc-fail c :closed))))
           (vsock-forget (vc-host c) c)))
        (vsock-forget (vc-host c) c))
    t))

(defun vsock-reset (c)
  "End the connection immediately, without the guest's agreement."
  (sb-thread:with-mutex ((vc-lock c))
    (unless (vc-err c)
      (vc-send c +vs-reset+ 0 nil)
      (vc-fail c :closed))
    (setf (vc-closed c) t))
  (vsock-forget (vc-host c) c))

(defun vsock-set-deadline (c &key (read nil read-p) (write nil write-p))
  "Set the times (now-seconds values; nil means no limit) at which waiting to read/write gives up."
  (sb-thread:with-mutex ((vc-lock c))
    (when read-p (setf (vc-read-deadline c) read))
    (when write-p (setf (vc-write-deadline c) write))
    (vc-wake c)))
