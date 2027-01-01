;;;; Carries the guest's UDP datagrams on sockets of the host, if the network's rules allow it (go-linux's internal/netstack).
;;;; A flow, one port of the guest talking to one remote address and port, has a socket of its own, connected to the remote: the
;;;; host's kernel then drops what others send to it, and says so if the remote refuses a datagram. All here runs on the
;;;; network's thread, except what net-judge gives to the pool.
;;;;
;;;; Datagrams are lost where a network may lose them: whatever cannot be sent or taken at once is dropped.
(in-package :cl-linux)

(defconstant +flow-idle+ 60 "Seconds a flow lives without a datagram either way")
(defconstant +max-flows+ 64 "Sockets of flows. A new one beyond ends the least recently used flow")
(defconstant +max-flow-waiting+ 16 "Datagrams kept until it is known whether the guest may send them")
(defconstant +flow-share+ 32 "Datagrams read from one flow before the others get their turn")
(defconstant +own-check-time+ 10 "Seconds after which a flow's address is looked at again: it may have become one of the host's own")

(defstruct flow
  (key nil :read-only t)
  (port nil :read-only t)               ; the guest's
  (ip nil :read-only t) (remote-port nil :read-only t)
  (state :asking)                       ; whether the guest may; then :open, :ended
  (fd nil)
  (waiting nil)                         ; the guest's datagrams until then, latest first
  (quote-of nil) (quote-l4 0)           ; what an ICMP error quotes: the last datagram's frame, up to 8 bytes above IP
  (active 0) (use 0)                    ; when a datagram last passed, and its number among those of all flows
  (own nil) (own-time 0)                ; whether the address is one of the host's, and when that was looked at
  (failed nil))                         ; reading failed, and nothing was read since

(defun flow-end (net flow)
  "Forget flow; the guest is not told."
  (setf (flow-state flow) :ended (flow-waiting flow) nil)
  (when (eq (gethash (flow-key flow) (net-flows net)) flow) (remhash (flow-key flow) (net-flows net)))
  (let ((fd (shiftf (flow-fd flow) nil)))
    (when fd (end-socket fd)))
  nil)

(defmacro guarding-flow ((net flow) &body body)
  "Run body; an error in it ends flow, and no other."
  (let ((n (gensym "NET")) (f (gensym "FLOW")) (e (gensym "E")))
    `(let ((,n ,net) (,f ,flow))
       (handler-case (progn ,@body)
         (error (,e) (net-fault ,n ,e) (flow-end ,n ,f)))
       nil)))

;;; ---- From the guest ----

(defun flow-input (net f l4 end)
  "Take the guest's datagram in f's bytes l4..end. Frames that answer it at once."
  (let* ((ip (be32 f 30)) (port (be16 f (+ l4 2))) (from (be16 f l4)) (start (+ l4 8)) (says (+ l4 (be16 f (+ l4 4)))))
    (cond ((not (<= start says end)) nil) ; no telling what it was to be
          ((or (= ip +broadcast-ip+) (= ip (logior +subnet+ 255)) (= (ash ip -28) 14)) nil) ; no errors for what is sent to many
          ((or (zerop port) (not (remote-ip-p ip)))
           (when (errors-told-p net) (icmp-unreachable net f l4 end +guest-ip+ ip +icmp-port-unreachable+)))
          (t (let* ((key (logior (ash from 48) (ash ip 16) port)) (flow (gethash key (net-flows net))) (new nil))
               (when (and flow (flow-moved-p net flow)) (setf flow (flow-end net flow)))
               (unless flow
                 (setf new t flow (make-flow :key key :port from :ip ip :remote-port port)
                       (gethash key (net-flows net)) flow))
               (flow-used net flow)
               (setf (flow-quote-of flow) (subseq f 0 (+ l4 8)) (flow-quote-l4 flow) l4)
               (guarding-flow (net flow)
                 (cond ((eq (flow-state flow) :open) (flow-send net flow f start says))
                       ((< (length (flow-waiting flow)) +max-flow-waiting+) (push (subseq f start says) (flow-waiting flow))))
                 (when new (flow-judge net flow)))
               nil)))))

(defun flow-used (net flow)
  (setf (flow-active flow) (net-now net) (flow-use flow) (incf (net-flow-uses net))))

(defun flow-moved-p (net flow)
  "Whether flow's address has become one of the host's, or is none any more, since the guest was allowed to send there; also if
   that is not to be known. Such a flow is to be judged anew."
  (and (eq (flow-state flow) :open)
       (>= (- (net-now net) (flow-own-time flow)) +own-check-time+)
       (let ((own (own-addresses net)))
         (setf (flow-own-time flow) (net-now net))
         (or (eq own :unknown) (not (eq (flow-own flow) (and (member (flow-ip flow) own) t)))))))

(defun flow-refuse (net flow code)
  "Tell the guest that its last datagram reached nothing."
  (let ((f (flow-quote-of flow)))
    (when (errors-told-p net)
      (net-deliver net (icmp-unreachable net f (flow-quote-l4 flow) (length f) +guest-ip+ (flow-ip flow) code)))))

(defun flow-judge (net flow)
  "Open flow if the guest may, and send what waits."
  (when (peer-range-p net (flow-ip flow)) ; networks of machines carry TCP alone
    (guarding-flow (net flow) (flow-refuse net flow +icmp-prohibited+))
    (return-from flow-judge (flow-end net flow)))
  (net-judge net :udp (flow-ip flow) (flow-remote-port flow)
             (lambda (verdict own target)
               (when (eq (flow-state flow) :asking) ; the network may have stopped
                 (guarding-flow (net flow)
                   (ecase verdict
                     (:allow (setf (flow-own flow) own (flow-own-time flow) (net-now net)) (flow-open net flow target))
                     (:deny (flow-refuse net flow +icmp-prohibited+) (flow-end net flow))
                     (:busy (flow-end net flow))))))))

(defun flows-make-room (net)
  "End the open flow that was used the longest ago if there are as many as may be."
  (let ((open (net-open-flows net)))
    (when (>= (length open) +max-flows+)
      (flow-end net (reduce (lambda (a b) (if (< (flow-use a) (flow-use b)) a b)) open)))))

(defun flow-open (net flow target)
  (multiple-value-bind (ip port) (target-address net target (flow-ip flow) (flow-remote-port flow))
    (flows-make-room net)
    (setf (flow-fd flow) (open-socket sockint::sock-dgram ip port))
    (cond ((flow-fd flow)
           (setf (flow-state flow) :open (flow-active flow) (net-now net))
           (dolist (data (reverse (shiftf (flow-waiting flow) nil)))
             (when (eq (flow-state flow) :open) (flow-send net flow data 0 (length data)))))
          (t (flow-refuse net flow +icmp-port-unreachable+) (flow-end net flow)))))

(defmacro datagram-transfer (call)
  "What call, a recv or send, returned: its bytes; :refused if the remote had refused an earlier datagram; :too-long, this one or
   an earlier one; :dropped if it is not to be done now; :failed. Unlike a connection's, a datagram is not worth waiting for."
  `(loop (let ((n ,call))
           (unless (minusp n) (return n))
           (let ((e (sb-alien:get-errno)))
             (cond ((= e sb-posix:eintr))
                   ((= e sb-posix:econnrefused) (return :refused))
                   ((= e sb-posix:emsgsize) (return :too-long))
                   ((member e (list sb-posix:eagain sb-posix:ewouldblock sb-posix:enobufs)) (return :dropped))
                   (t (return :failed)))))))

(defun datagram-write (fd buf start end)
  (declare (type octets buf) (type (unsigned-byte 32) start end))
  (sb-sys:with-pinned-objects (buf)
    (datagram-transfer (c-call "send" sb-alien:long (sb-alien:int fd) (sb-sys:system-area-pointer (sb-sys:sap+ (sb-sys:vector-sap buf) start))
                               (sb-alien:unsigned-long (- end start)) (sb-alien:int #+darwin 0 #-darwin #x4000))))) ; MSG_NOSIGNAL

(defun datagram-read (fd buf)
  (declare (type octets buf))
  (sb-sys:with-pinned-objects (buf)
    (datagram-transfer (c-call "recv" sb-alien:long (sb-alien:int fd) (sb-sys:system-area-pointer (sb-sys:vector-sap buf))
                               (sb-alien:unsigned-long (length buf)) (sb-alien:int 0)))))

(defun flow-send (net flow f start end)
  "Send f's bytes start..end as one datagram, or drop it."
  (flet ((send () (datagram-write (flow-fd flow) f start end)))
    (let ((n (send)))
      ;; An error may be an earlier datagram's, told in place of sending this one
      (when (eq n :refused) (flow-refuse net flow +icmp-port-unreachable+))
      (when (and (member n '(:refused :too-long :failed)) (eq (send) :failed))
        ;; The host may have changed networks: the guest's next datagram gets a new socket
        (flow-end net flow)))))

;;; ---- To the guest ----

(defun flow-read (net flow)
  "Pass on what the remote sent, as far as there is room for it."
  (let ((buf (or (net-buffer net) (setf (net-buffer net) (make-octets +read-size+)))))
    (loop repeat (min +flow-share+ (datagram-room net))
          while (eq (flow-state flow) :open)
          do (let ((n (datagram-read (flow-fd flow) buf)))
               (case n
                 (:dropped (when (= (sb-alien:get-errno) sb-posix:enobufs) (sleep 0.001)) ; poll may say at once that it is ready
                  (return))
                 (:too-long)            ; the flow learns nothing from it
                 (:refused (flow-refuse net flow +icmp-port-unreachable+))
                 ;; One is an earlier datagram's; more might be told for ever
                 (:failed (if (flow-failed flow) (flow-end net flow) (setf (flow-failed flow) t)))
                 (t (setf (flow-failed flow) nil)
                    (flow-used net flow)
                    ;; 0 bytes are a datagram, too
                    (net-deliver net (udp-frames net (net-mac net) (flow-ip flow) (flow-remote-port flow) +guest-ip+ (flow-port flow)
                                                 (subseq buf 0 n)))))))))

;;; ---- A round of the network's thread (netsock.lisp) ----

(defun net-all-flows (net) (loop for flow being the hash-values of (net-flows net) collect flow))

(defun net-open-flows (net) (remove :open (net-all-flows net) :key #'flow-state :test-not #'eq))

(defun flows-polled (net)
  "What to poll for the flows: lists of an fd, what to wait for, and what to call with what poll says. Each time another one
   comes first: the first may take all the room there is."
  (let ((open (net-open-flows net)))
    (when (and open (plusp (datagram-room net t)))
      (let ((first (mod (incf (net-flow-turn net)) (length open))))
        (loop for flow in (append (nthcdr first open) (subseq open 0 first))
              collect (list (flow-fd flow) +pollin+
                            (let ((flow flow))
                              (lambda (events)
                                (declare (ignore events))
                                (when (eq (flow-state flow) :open) (guarding-flow (net flow) (flow-read net flow)))))))))))

(defun flows-deadline (net)
  "When the first flow is to end for want of datagrams; nil if there is none. Those the user is asked about do not: the answer
   may take its time."
  (let ((first nil))
    (dolist (flow (net-open-flows net) first) (setf first (earlier first (+ (flow-active flow) +flow-idle+))))))

(defun flows-expire (net)
  (dolist (flow (net-open-flows net))
    (when (>= (net-now net) (+ (flow-active flow) +flow-idle+)) (flow-end net flow))))

(defun flows-end (net) (dolist (flow (net-all-flows net)) (ignore-errors (flow-end net flow))))
