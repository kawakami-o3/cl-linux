;;;; Unit tests for the host side of vsock. Same cases as go-linux's internal/vsock/vsock_test.go.
;;;; sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
(in-package :cl-linux)

(defvar *fails* 0)
(defun expect (name got want)
  (if (equalp got want)
      (format t "~&ok   ~a~%" name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want))))

(defconstant +test-guest-cid+ 3)

;;; Fake guest: records the host's packets and sends the packets the test asks for
(defstruct fguest host (lock (sb-thread:make-mutex)) (packets nil) (arrived (sb-thread:make-semaphore)))

(defun new-guest ()
  (let ((g (make-fguest)))
    (setf (fguest-host g)
          (make-vsock-host (lambda (pkt)
                             (sb-thread:with-mutex ((fguest-lock g))
                               (setf (fguest-packets g)
                                     (append (fguest-packets g)
                                             (list (cons (decode-vhdr pkt) (subseq pkt +vsock-header-size+)))))
                               (sb-thread:signal-semaphore (fguest-arrived g))))))
    (vsock-guest-ready (fguest-host g) +test-guest-cid+ (+ +vsock-header-size+ 1024))
    g))

(defun g-next (g)
  "Wait for the host's next packet (header . payload). nil if none arrives within 10 seconds."
  (loop (sb-thread:with-mutex ((fguest-lock g))
          (when (fguest-packets g) (return (pop (fguest-packets g)))))
        (unless (sb-thread:wait-on-semaphore (fguest-arrived g) :timeout 10) (return nil))))

(defun g-expect (g op)
  (let ((p (g-next g)))
    (unless (and p (= (vh-op (car p)) op))
      (error "the host sent ~s, want op ~d" (and p (vh-op (car p))) op))
    p))

(defun g-send (g req op &key (flags 0) (buf-alloc 0) (fwd-cnt 0) payload)
  "Hand the host one packet of the connection the host opened with req."
  (vsock-handle-packet (fguest-host g)
                       (encode-vpacket (make-vhdr :src-cid +test-guest-cid+ :dst-cid +vsock-host-cid+
                                                  :src-port (vh-dst-port (car req)) :dst-port (vh-src-port (car req))
                                                  :type +vs-stream+ :op op :flags flags :buf-alloc buf-alloc :fwd-cnt fwd-cnt)
                                       payload)))

(defun bytes (s) (if (stringp s) (sb-ext:string-to-octets s :external-format :latin-1) (coerce s 'octets)))
(defun text (b) (sb-ext:octets-to-string (coerce b 'octets) :external-format :latin-1))

(defmacro in-thread (&body body)
  "Run body in another thread. join-thread yields (value . condition)."
  `(sb-thread:make-thread (lambda () (handler-case (cons (progn ,@body) nil) (error (e) (cons nil e))))))

(defun result-kind (th)
  (let ((r (sb-thread:join-thread th :timeout 20 :default '(nil . :timeout))))
    (cond ((eq (cdr r) :timeout) :still-waiting)
          ((typep (cdr r) 'vsock-error) (vsock-error-kind (cdr r)))
          ((cdr r) (princ-to-string (cdr r)))
          (t :ok))))

(defun kind-of (thunk)
  (handler-case (progn (funcall thunk) :ok) (vsock-error (e) (vsock-error-kind e))))

(defun g-dial (g port buf-alloc)
  (let* ((th (in-thread (vsock-dial (fguest-host g) port)))
         (req (g-expect g +vs-request+)))
    (unless (and (= (vh-dst-port (car req)) port) (= (vh-src-cid (car req)) +vsock-host-cid+)
                 (= (vh-dst-cid (car req)) +test-guest-cid+))
      (error "request header ~s" (car req)))
    (g-send g req +vs-response+ :buf-alloc buf-alloc)
    (let ((r (sb-thread:join-thread th)))
      (when (cdr r) (error "dial: ~a" (cdr r)))
      (values (car r) req))))

(defun read-all (c)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buf (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop for n = (vsock-read c buf) until (zerop n)
          do (loop for i below n do (vector-push-extend (aref buf i) out)))
    (coerce out 'octets)))

(defun read-full (c n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))) (got 0))
    (loop while (< got n) do (let ((k (vsock-read c buf :start got))) (when (zerop k) (error "eof")) (incf got k)))
    buf))

;;; TestDialIsRefusedByAReset
(let* ((g (new-guest)) (th (in-thread (vsock-dial (fguest-host g) 7))))
  (g-send g (g-expect g +vs-request+) +vs-reset+)
  (expect "dial is refused by a reset" (result-kind th) :refused))

;;; TestDialWaitsForTheDriverAndHonorsItsContext
(let ((h (make-vsock-host (lambda (p) (declare (ignore p))))))
  (expect "dial before the driver waits and honors its deadline" (kind-of (lambda () (vsock-dial h 7 :timeout 0.05))) :deadline))

;;; TestCloseBeforeTheDriverRefusesDial
(let* ((h (make-vsock-host (lambda (p) (declare (ignore p)))))
       (th (in-thread (vsock-dial h 7 :timeout 30))))
  (sleep 0.05)
  (vsock-host-close h) (vsock-host-close h)
  (expect "a dial waiting when the host closed" (result-kind th) :closed)
  (expect "a dial after the close" (kind-of (lambda () (vsock-dial h 7 :timeout 30))) :closed)
  (vsock-guest-ready h 3 4096)
  (expect "a dial after the close and the driver" (kind-of (lambda () (vsock-dial h 7 :timeout 30))) :closed))

;;; TestDataFlowsBothWaysWithinCredit
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 10)
    (let ((th (in-thread (vsock-write c (bytes "0123456789abcdefghij")))))
      (expect "first packet: the 10 bytes of credit" (text (cdr (g-expect g +vs-rw+))) "0123456789")
      (g-expect g +vs-credit-request+)
      (sleep 0.05)
      (expect "write waits without credit" (sb-thread:thread-alive-p th) t)
      (g-send g req +vs-credit-update+ :buf-alloc 10 :fwd-cnt 10)
      (expect "second packet" (text (cdr (g-expect g +vs-rw+))) "abcdefghij")
      (expect "write" (result-kind th) :ok))
    (g-send g req +vs-rw+ :buf-alloc 10 :fwd-cnt 20 :payload (bytes "hello "))
    (g-send g req +vs-rw+ :buf-alloc 10 :fwd-cnt 20 :payload (bytes "host"))
    (g-send g req +vs-shutdown+ :flags +vs-shutdown-send+ :buf-alloc 10 :fwd-cnt 20)
    (expect "read until end of file" (text (read-all c)) "hello host")))

;;; TestPacketsStayWithinTheDriversMaximum
(let ((g (new-guest)))
  (let* ((c (g-dial g 7 (ash 1 20)))
         (data (make-array 3000 :element-type '(unsigned-byte 8) :initial-element (char-code #\x)))
         (th (in-thread (vsock-write c data)))
         (got nil) (max 0))
    (loop while (< (length got) 3000)
          do (let ((p (cdr (g-expect g +vs-rw+)))) (setf max (max max (length p)) got (concatenate 'octets got p))))
    (expect "packets stay within the driver's 1024" (<= max 1024) t)
    (expect "the packets add up to what was written" got data)
    (expect "write" (result-kind th) :ok)))

;;; TestReaderGrantsCreditAsItReads
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 (ash 1 20))
    (let ((chunk (make-array (floor +vs-receive-window+ 4) :element-type '(unsigned-byte 8) :initial-element 121)))
      (g-send g req +vs-rw+ :buf-alloc (ash 1 20) :payload chunk)
      (read-full c (length chunk))
      (let ((u (car (g-expect g +vs-credit-update+))))
        (expect "credit update after a quarter window" (list (vh-fwd-cnt u) (vh-buf-alloc u))
                (list (length chunk) +vs-receive-window+))))))

;;; TestDataBeyondTheWindowResetsTheConnection
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 (ash 1 20))
    (g-send g req +vs-rw+ :buf-alloc (ash 1 20) :payload (make-array +vs-receive-window+ :element-type '(unsigned-byte 8)))
    (g-send g req +vs-rw+ :buf-alloc (ash 1 20) :payload (bytes #(1)))
    (g-expect g +vs-reset+)
    (expect "write after data beyond the window" (kind-of (lambda () (vsock-write c (bytes "x")))) :reset)))

;;; TestGuestResetEndsReadsAndWrites
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 100)
    (g-send g req +vs-reset+)
    (expect "read after the guest's reset" (kind-of (lambda () (vsock-read c (make-array 1 :element-type '(unsigned-byte 8))))) :reset)
    (expect "write after the guest's reset" (kind-of (lambda () (vsock-write c (bytes "x")))) :reset)))

;;; TestGuestCloseKeepsItsDataReadable
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 100)
    (g-send g req +vs-rw+ :buf-alloc 100 :payload (bytes "last words"))
    (g-send g req +vs-shutdown+ :flags (logior +vs-shutdown-receive+ +vs-shutdown-send+) :buf-alloc 100)
    (g-expect g +vs-reset+)
    (expect "what the guest sent before closing" (text (read-all c)) "last words")
    (expect "write to a closed peer" (kind-of (lambda () (vsock-write c (bytes "x")))) :peer-closed-receive)))

;;; TestCloseShutsDownAndUnblocksAReader
(let ((g (new-guest)))
  (multiple-value-bind (c req) (g-dial g 7 100)
    (let ((th (in-thread (vsock-read c (make-array 1 :element-type '(unsigned-byte 8))))))
      (sleep 0.05)
      (vsock-close-write c)
      (expect "CloseWrite sends shutdown(send)" (vh-flags (car (g-expect g +vs-shutdown+))) +vs-shutdown-send+)
      (vsock-close c)
      (expect "Close sends shutdown(both)" (vh-flags (car (g-expect g +vs-shutdown+)))
              (logior +vs-shutdown-receive+ +vs-shutdown-send+))
      (expect "a blocked read after Close" (result-kind th) :closed)
      (g-send g req +vs-reset+)
      (expect "second Close" (kind-of (lambda () (vsock-close c))) :closed))))

;;; TestPacketForAnUnknownConnectionIsReset
(let ((g (new-guest)))
  (flet ((from-guest (op) (vsock-handle-packet (fguest-host g)
                                               (encode-vpacket (make-vhdr :src-cid +test-guest-cid+ :dst-cid +vsock-host-cid+
                                                                          :src-port 1234 :dst-port 564 :type +vs-stream+ :op op)
                                                               nil))))
    (from-guest +vs-request+)
    (let ((r (car (g-expect g +vs-reset+))))
      (expect "reset for an unknown connection" (list (vh-src-port r) (vh-dst-port r)) '(564 1234)))
    (from-guest +vs-reset+)
    (vsock-handle-packet (fguest-host g) (bytes #(1 2 3)))
    (sleep 0.05)
    (expect "a reset or a malformed packet is not answered" (length (fguest-packets g)) 0)))

;;; TestHostCloseEndsConnectionsAndDials
(let ((g (new-guest)))
  (let ((c (g-dial g 7 100)))
    (vsock-host-close (fguest-host g))
    (expect "read after the host closed" (kind-of (lambda () (vsock-read c (make-array 1 :element-type '(unsigned-byte 8))))) :closed)
    (expect "dial after the host closed" (kind-of (lambda () (vsock-dial (fguest-host g) 7))) :closed)))

;;; TestListenAcceptsTheGuestsConnection
(let* ((g (new-guest)) (h (fguest-host g))
       (accepted (sb-thread:make-semaphore)) (conn nil)
       (stop (vsock-listen h 564 (lambda (c) (setf conn c) (sb-thread:signal-semaphore accepted)))))
  (expect "second Listen" (kind-of (lambda () (vsock-listen h 564 (lambda (c) c)))) :port-in-use)
  (flet ((req-from (port)
           (vsock-handle-packet h (encode-vpacket (make-vhdr :src-cid +test-guest-cid+ :dst-cid +vsock-host-cid+
                                                             :src-port port :dst-port 564 :type +vs-stream+
                                                             :op +vs-request+ :buf-alloc 100)
                                                  nil))))
    (req-from 1234)
    (let ((r (car (g-expect g +vs-response+))))
      (expect "response header" (list (vh-src-port r) (vh-dst-port r) (vh-dst-cid r)) (list 564 1234 +test-guest-cid+)))
    (sb-thread:wait-on-semaphore accepted :timeout 10)
    (let ((req (cons (make-vhdr :src-port 564 :dst-port 1234) nil)))
      (g-send g req +vs-rw+ :buf-alloc 100 :payload (bytes "ping"))
      (expect "read from the accepted connection" (text (read-full conn 4)) "ping")
      (vsock-write conn (bytes "pong"))
      (expect "write to the accepted connection" (text (cdr (g-expect g +vs-rw+))) "pong")
      (vsock-reset conn)
      (g-expect g +vs-reset+))
    (funcall stop)
    (req-from 1235)
    (g-expect g +vs-reset+)
    (expect "after stop, a request is reset" t t)))

(format t "~&~d failure(s)~%" *fails*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
