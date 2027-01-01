;;;; The guest's TCP connections, ended here (go-linux's internal/netstack/tcp.go): what the guest sent, in order and once, and
;;;; what the remote sent, cut into segments and sent again until the guest has it. No sockets here, and no clock: whoever
;;;; carries a connection on to a remote calls these functions on the network's thread, and keeps net-now up to date.
;;;; Each function returns the frames for the guest that come of it; none does anything to a connection that has ended.
;;;;
;;;;   the guest's segment          tcp-input
;;;;   the remote answered, or not  tcp-connected, tcp-abort
;;;;   from the remote              tcp-room, tcp-send, tcp-end
;;;;   to the remote                tcp-pending, tcp-written, tcp-guest-ended-p
;;;;   time                         tcp-deadline, tcp-tick; tcp-flush once the guest has taken its frames
;;;;   neither side is told         tcp-forget
;;;;
;;;; The frames returned are to be queued for the guest before the next call: how full its queue is decides how much is sent.
;;;; Any of these may end the connection, and call its on-close, before it returns.
;;;;
;;;; The other end is always the guest's kernel, over a link that reorders nothing and loses frames only when a queue is full.
(in-package :cl-linux)

(defconstant +fin+ 1)
(defconstant +syn+ 2)
(defconstant +rst+ 4)
(defconstant +psh+ 8)
(defconstant +ack+ 16)

(defconstant +max-connections+ 128 "The guest's connections at once; one more is reset. Each takes a socket of the host, or two to another machine")
(defconstant +mss+ 1460 "The bytes in a segment, at most, either way: the guest's MTU is 1500")
(defconstant +window-shift+ 4 "The guest is shown its window in units of 16 bytes, if it can scale")
(defconstant +from-guest-buffer+ (* 256 1024) "Bytes of the guest waiting for the remote before the guest's window is closed")
(defconstant +from-remote-buffer+ (* 1024 1024) "Bytes of the remote the guest has not acknowledged, at most")
(defconstant +window-step+ (* 32 1024) "How far the guest's window opens before the guest is told")
(defconstant +busy-frames+ 2048
  "Frames waiting for the guest beyond which no more data is sent. Well below +max-queued-frames+: a frame lost there is
   missed for a second")
(defconstant +busy-frames-bulk+ 1536
  "The same for a connection with much under way: a few of those keep the queue as full as they may, and others need room, too")
(defconstant +bulk+ (* 64 1024))
(defconstant +first-timeout+ 1 "Seconds until something is sent again")
(defconstant +last-timeout+ 8 "It doubles up to this")
(defconstant +max-retries+ 8 "Times something is sent again in vain before the connection is given up")
(defconstant +check-time+ 60
  "Seconds between questions to the guest, once one side has ended, whether it still knows the connection: its kernel forgets
   one whose program is gone, and says so only when asked")

;;; ---- Sequence numbers: 32 bits, and they wrap ----

(declaim (inline seq+ seq-))
(defun seq+ (a n) (ldb (byte 32 0) (+ a n)))
(defun seq- (a b)
  "How far a is after b; negative if it is before."
  (let ((d (ldb (byte 32 0) (- a b)))) (if (logbitp 31 d) (- d (ash 1 32)) d)))

;;; ---- Ring buffers ----

(defconstant +ring-min+ 4096)
(defconstant +ring-keep+ (* 64 1024) "An empty ring larger than this is let go of")

(defstruct ring
  "Bytes in order: size of them, from head on, around the end of buf (whose length is a power of 2)."
  (buf nil :type (or null octets)) (head 0 :type fixnum) (size 0 :type fixnum))

(defun ring-capacity (r) (length (ring-buf r)))

(defun ring-copy (r at to start n)
  "Copy n bytes of r, from the at-th on, to the octets to at start."
  (declare (type ring r) (type octets to) (type (unsigned-byte 32) at start n) (optimize speed))
  (when (plusp n)
    (let* ((buf (ring-buf r)) (cap (length (the octets buf)))
           (from (logand (+ (the (unsigned-byte 32) (ring-head r)) at) (1- cap)))
           (first (min n (- cap from))))
      (declare (type octets buf))
      (replace to buf :start1 start :start2 from :end2 (+ from first))
      (when (< first n) (replace to buf :start1 (+ start first) :start2 0 :end2 (- n first)))))
  nil)

(defun ring-write (r from start end)
  "Append from's bytes start..end."
  (declare (type ring r) (type octets from) (type (unsigned-byte 32) start end) (optimize speed))
  (let* ((n (- end start)) (need (+ (the (unsigned-byte 32) (ring-size r)) n)) (buf (ring-buf r)))
    (declare (type (unsigned-byte 32) n need))
    (when (plusp n)
      (when (or (null buf) (> need (length buf)))
        (let ((new (make-array (max +ring-min+ (ash 1 (integer-length (1- need)))) :element-type '(unsigned-byte 8))))
          (ring-copy r 0 new 0 (ring-size r))
          (setf (ring-buf r) new (ring-head r) 0 buf new)))
      (let* ((cap (length buf))
             (to (logand (+ (the (unsigned-byte 32) (ring-head r)) (the (unsigned-byte 32) (ring-size r))) (1- cap)))
             (first (min n (- cap to))))
        (replace buf from :start1 to :start2 start :end2 (+ start first))
        (when (< first n) (replace buf from :start1 0 :start2 (+ start first) :end2 end))
        (setf (ring-size r) need))))
  nil)

(defun ring-drop (r n)
  "Forget the first n bytes."
  (decf (ring-size r) n)
  (cond ((plusp (ring-size r)) (setf (ring-head r) (logand (+ (ring-head r) n) (1- (length (ring-buf r))))))
        (t (setf (ring-head r) 0)
           (when (and (ring-buf r) (> (length (ring-buf r)) +ring-keep+)) (setf (ring-buf r) nil))))
  nil)

;;; ---- Connections ----

(defstruct tcp
  (net nil :read-only t) (key nil :read-only t)
  (guest-port 0 :read-only t) (ip 0 :read-only t) (port 0 :read-only t) ; port at ip is where the guest connects to
  (state :connecting)                   ; then :syn-received, :established, :closed
  (on-close nil)                        ; called once, when it ends: with it, and whether the remote has all the guest sent, its end included
  (link nil)                            ; what carries it on (netsock.lisp)
  (out nil) (out-count 0)               ; the frames made in this call, latest first
  ;; From the guest
  (irs 0 :read-only t)                  ; its first sequence number
  (rcv 0)                               ; the next one expected
  (scaled nil :read-only t)             ; whether it knows window scaling
  (told 0)                              ; the window it was last told, in bytes
  (from-guest (make-ring))              ; what the remote has not taken
  (guest-fin nil)                       ; it has sent all, and here it is
  ;; To the guest. The stream is SYN, the bytes, FIN; to-guest holds those from una on, sent or not
  (una 0)                               ; the first number not acknowledged
  (nxt 0)                               ; the next to send
  (max 0)                               ; the end of what was ever sent: nxt goes back to send again
  (edge 0)                              ; the end of the guest's window
  (shift 0 :read-only t) (mss 536 :read-only t)
  (to-guest (make-ring))
  (remote-fin nil)                      ; the remote has sent all: FIN follows the bytes
  (fin-acked nil)
  (resending nil)                       ; one segment was sent again, and nothing more is until the guest has it
  (held nil)                            ; there was more to send, but too many frames wait for the guest
  ;; Sending again
  (deadline nil) (timeout +first-timeout+) (retries 0))

(defun tcp-take (c)
  "The frames made since the last time, oldest first."
  (setf (tcp-out-count c) 0)
  (nreverse (shiftf (tcp-out c) nil)))

(defun segment-frame (net ip port guest-port seq ack flags window &key options ring (at 0) (size 0))
  "The frame of one segment for the guest from port at ip, with size bytes of ring from the at-th on."
  (let* ((header (+ 20 (length options)))
         (f (ip-frame net (net-mac net) ip +guest-ip+ +ip-tcp+ (+ header size))))
    (setf (be16 f 34) port
          (be16 f 36) guest-port
          (be32 f 38) seq
          (be32 f 42) (if (logtest flags +ack+) ack 0)
          (aref f 46) (ash header 2)    ; in words, in the upper half
          (aref f 47) flags
          (be16 f 48) window)
    (replace f options :start1 54)
    (when (plusp size) (ring-copy ring at f (+ 34 header) size))
    (setf (be16 f 50) (transport-checksum f ip +guest-ip+ +ip-tcp+))
    f))

(defun tcp-window (c)
  "The bytes the guest may send."
  (let ((free (- +from-guest-buffer+ (ring-size (tcp-from-guest c)))))
    (if (tcp-scaled c)
        (ash (min (ash free (- +window-shift+)) #xffff) +window-shift+)
        (min free #xffff))))

(defun tcp-emit (c flags seq &key options (at 0) (size 0))
  "Make a segment that tells the guest what was received and its window."
  (let* ((window (if (logtest flags +syn+)
                     (min (tcp-window c) #xffff) ; never scaled in a SYN
                     (tcp-window c)))
         (field (if (and (tcp-scaled c) (not (logtest flags +syn+))) (ash window (- +window-shift+)) window)))
    (setf (tcp-told c) window)
    (incf (tcp-out-count c))
    (push (segment-frame (tcp-net c) (tcp-ip c) (tcp-port c) (tcp-guest-port c) seq (tcp-rcv c) flags field
                         :options options :ring (tcp-to-guest c) :at at :size size)
          (tcp-out c)))
  nil)

(defun tcp-ack (c)
  ;; The number is the last one sent up to, also while something is sent again: the guest does not listen to one it is past
  (tcp-emit c +ack+ (tcp-max c)))

(defun tcp-guest-ended-p (c)
  "Whether the guest has sent all, and the remote has it."
  (and (tcp-guest-fin c) (not (eq (tcp-state c) :closed)) (zerop (ring-size (tcp-from-guest c)))))

(defun tcp-forget (c &aux (complete (tcp-guest-ended-p c)))
  "End the connection without a word to the guest."
  (unless (eq (tcp-state c) :closed)
    (setf (tcp-state c) :closed (tcp-deadline c) nil (tcp-held c) nil
          (tcp-from-guest c) (make-ring) (tcp-to-guest c) (make-ring))
    (let ((table (net-tcps (tcp-net c))))
      (when (eq (gethash (tcp-key c) table) c) (remhash (tcp-key c) table)))
    (let ((f (shiftf (tcp-on-close c) nil))) (when f (funcall f c complete))))
  nil)

(defun tcp-finish (c)
  "Forget a connection both sides have ended, once each has all of the other's."
  (when (and (tcp-guest-ended-p c) (tcp-fin-acked c)) (tcp-forget c)))

;;; ---- To the guest ----

(defun tcp-waiting-p (c)
  "Whether the guest has yet to acknowledge something, or to be sent it."
  (or (/= (tcp-una c) (tcp-max c))
      (and (eq (tcp-state c) :established)
           (or (plusp (ring-size (tcp-to-guest c))) (and (tcp-remote-fin c) (not (tcp-fin-acked c)))))))

(defun tcp-wait-time (c)
  "Seconds until the guest is to hear from here again; nil if there is no need."
  (cond ((tcp-waiting-p c) (tcp-timeout c))
        ;; One side has ended. Not while the remote has yet to take what the guest sent: a guest that is gone would say so,
        ;; and that would be lost
        ((and (eq (tcp-state c) :established) (not (eq (tcp-guest-fin c) (tcp-remote-fin c))) (zerop (ring-size (tcp-from-guest c))))
         +check-time+)))

(defun tcp-arm (c)
  "Set the deadline if there is something to wait for, and leave an earlier one."
  (let ((wait (tcp-wait-time c)))
    (when wait
      (let ((at (+ (net-now (tcp-net c)) wait)))
        (when (or (null (tcp-deadline c)) (< at (tcp-deadline c))) (setf (tcp-deadline c) at))))))

(defun tcp-busy-p (c)
  (>= (+ (net-count (tcp-net c)) (tcp-out-count c))
      (if (> (seq- (tcp-nxt c) (tcp-una c)) +bulk+) +busy-frames-bulk+ +busy-frames+)))

(defun tcp-syn-ack (c)
  (tcp-emit c (logior +syn+ +ack+) (tcp-una c)
            :options (append (list 2 4 (ash +mss+ -8) (logand +mss+ 255))
                             (when (tcp-scaled c) (list 1 3 3 +window-shift+))))
  (setf (tcp-nxt c) (seq+ (tcp-una c) 1) (tcp-max c) (tcp-nxt c) (tcp-deadline c) nil)
  (tcp-arm c))

(defun tcp-output (c)
  "Send what the guest's window allows, then FIN if it is due, which needs no window."
  (when (eq (tcp-state c) :established)
    (let ((ring (tcp-to-guest c)) (quiet (= (tcp-una c) (tcp-max c))) (sent nil))
      (setf (tcp-held c) nil)
      (flet ((advance (n)
               (setf (tcp-nxt c) (seq+ (tcp-nxt c) n) sent t)
               (when (plusp (seq- (tcp-nxt c) (tcp-max c))) (setf (tcp-max c) (tcp-nxt c)))))
        (loop until (and (tcp-resending c) (/= (tcp-nxt c) (tcp-una c)))
              do (let* ((at (seq- (tcp-nxt c) (tcp-una c))) (unsent (- (ring-size ring) at)) (room (seq- (tcp-edge c) (tcp-nxt c))))
                   (unless (if (plusp unsent)
                               (plusp room)
                               ;; Negative: FIN was sent
                               (and (zerop unsent) (tcp-remote-fin c) (not (tcp-fin-acked c))))
                     (return))
                   (when (tcp-busy-p c) (setf (tcp-held c) t) (return))
                   (cond ((plusp unsent)
                          (let ((n (min unsent room (tcp-mss c))))
                            (tcp-emit c (if (or (= n unsent) (= n room)) (logior +ack+ +psh+) +ack+) (tcp-nxt c) :at at :size n)
                            (advance n)))
                         (t (tcp-emit c (logior +fin+ +ack+) (tcp-nxt c))
                            (advance 1))))))
      ;; Nothing was on its way: what ran until now was the time of a probe
      (when (and sent quiet) (setf (tcp-timeout c) +first-timeout+ (tcp-retries c) 0 (tcp-deadline c) nil))
      (tcp-arm c)))
  nil)

(defun tcp-flush (c)
  "Go on sending, once the guest has taken frames."
  (tcp-output c)
  (tcp-take c))

(defun tcp-connected (c)
  "The remote is there: answer the guest's SYN."
  (when (eq (tcp-state c) :connecting)
    (setf (tcp-state c) :syn-received)
    (tcp-syn-ack c)
    (tcp-take c)))

(defun tcp-abort (c)
  "End the connection for the guest: refused if it was not made yet, reset otherwise."
  (unless (eq (tcp-state c) :closed)
    (tcp-emit c (logior +rst+ +ack+) (if (eq (tcp-state c) :connecting) 0 (tcp-max c)))
    (tcp-forget c)
    (tcp-take c)))

(defun tcp-room (c)
  "How many bytes of the remote are taken now."
  (if (or (eq (tcp-state c) :closed) (tcp-remote-fin c)) 0 (- +from-remote-buffer+ (ring-size (tcp-to-guest c)))))

(defun tcp-send (c octets start end)
  "The remote sent octets start..end: at most tcp-room."
  (unless (eq (tcp-state c) :closed)
    (unless (<= (- end start) (tcp-room c)) (lerror "a connection of the guest was given ~d bytes and has room for ~d" (- end start) (tcp-room c)))
    (ring-write (tcp-to-guest c) octets start end)
    (tcp-flush c)))

(defun tcp-end (c)
  "The remote has sent all."
  (unless (eq (tcp-state c) :closed)
    (setf (tcp-remote-fin c) t)
    (tcp-flush c)))

(defun tcp-tick (c)
  "Send again what is due by now."
  (when (and (tcp-deadline c) (>= (net-now (tcp-net c)) (tcp-deadline c)))
    (setf (tcp-deadline c) nil)
    (cond ((null (tcp-wait-time c)))
          ((tcp-busy-p c) (setf (tcp-held c) (eq (tcp-state c) :established))) ; not the guest's silence: it has frames to take first
          ;; It was held, and nobody said that it may go on
          ((and (tcp-held c) (= (tcp-una c) (tcp-max c))) (tcp-output c))
          ((> (incf (tcp-retries c)) +max-retries+) (return-from tcp-tick (tcp-abort c)))
          (t (setf (tcp-timeout c) (min (* 2 (tcp-timeout c)) +last-timeout+))
             (cond ((eq (tcp-state c) :syn-received) (tcp-syn-ack c))
                   ;; One segment: the guest keeps what came behind a gap, and may then acknowledge all of it
                   (t (setf (tcp-nxt c) (tcp-una c) (tcp-resending c) (/= (tcp-una c) (tcp-max c)))
                      (tcp-output c)
                      ;; Its window is closed, or there is nothing to send. One from before what it has makes the guest answer
                      (when (zerop (tcp-out-count c)) (tcp-emit c +ack+ (seq+ (tcp-una c) -1)))))))
    (tcp-arm c)
    (tcp-take c)))

;;; ---- To the remote ----

(defun tcp-pending (c)
  "Bytes of the guest for the remote, as far as they lie together: octets, start and end; nil if there are none. They are
   there until the next call for the connection."
  (let* ((r (tcp-from-guest c)) (n (ring-size r)))
    (when (plusp n) (values (ring-buf r) (ring-head r) (min (+ (ring-head r) n) (length (ring-buf r)))))))

(defun tcp-written (c n)
  "The remote took n bytes of tcp-pending."
  (unless (eq (tcp-state c) :closed)
    (unless (<= n (ring-size (tcp-from-guest c))) (lerror "a connection of the guest had fewer than ~d bytes for the remote" n))
    (ring-drop (tcp-from-guest c) n)
    ;; What it was told is either enough to go on with, or opens by this much before all is written
    (when (and (not (tcp-guest-fin c)) (>= (- (tcp-window c) (tcp-told c)) +window-step+)) (tcp-ack c))
    (tcp-finish c)
    (tcp-arm c)
    (tcp-take c)))

;;; ---- From the guest ----

(defun tcp-acknowledged (c ack window)
  "The guest has all before ack, and room for window units from there on."
  (let ((n (seq- ack (tcp-una c))) (sent (seq- (tcp-max c) (tcp-una c))))
    (when (<= 0 n sent)
      (when (plusp n)
        (setf (tcp-una c) ack)
        (when (eq (tcp-state c) :syn-received) (setf (tcp-state c) :established) (decf n))
        (let ((bytes (min n (ring-size (tcp-to-guest c)))))
          (when (> n bytes) (setf (tcp-fin-acked c) t))
          (when (plusp bytes) (ring-drop (tcp-to-guest c) bytes)))
        (when (minusp (seq- (tcp-nxt c) ack)) (setf (tcp-nxt c) ack))
        (setf (tcp-retries c) 0 (tcp-timeout c) +first-timeout+ (tcp-deadline c) nil (tcp-resending c) nil)
        (tcp-arm c))
      (unless (eq (tcp-state c) :syn-received)
        (setf (tcp-edge c) (seq+ ack (ash window (tcp-shift c))))
        ;; A probe was answered
        (when (or (= (tcp-una c) (tcp-max c)) (= (tcp-edge c) (tcp-una c))) (setf (tcp-retries c) 0))))))

(defun tcp-receive (c seq f start end fin)
  "Take the bytes start..end of f, whose number is seq, as far as they are next and there is room; true if the guest is to be told."
  (let ((skip (seq- (tcp-rcv c) seq)) (size (+ (- end start) (if fin 1 0))))
    (cond ((zerop size) (plusp skip))   ; from before: it asks whether anyone is there, or for the window
          ((and (<= 0 skip) (< skip size) (not (tcp-guest-fin c)))
           (let* ((from (min (+ start skip) end))
                  (n (min (- end from) (- +from-guest-buffer+ (ring-size (tcp-from-guest c))))))
             (ring-write (tcp-from-guest c) f from (+ from n))
             (setf (tcp-rcv c) (seq+ (tcp-rcv c) n))
             (when (and fin (= (+ from n) end)) (setf (tcp-guest-fin c) t (tcp-rcv c) (seq+ (tcp-rcv c) 1)))
             t))
          (t t))))

(defun tcp-segment (c flags seq ack window f start end)
  "A segment of the guest for the connection, neither SYN nor RST; its bytes are f's start..end."
  (when (and (logtest flags +ack+) (not (eq (tcp-state c) :connecting)))
    (tcp-acknowledged c ack window)
    (if (eq (tcp-state c) :syn-received)
        ;; It acknowledges something else than the SYN-ACK (RFC 9293, 3.10.7.4)
        (tcp-emit c +rst+ ack)
        (let ((tell (tcp-receive c seq f start end (logtest flags +fin+))))
          (tcp-output c)
          (when (and tell (zerop (tcp-out-count c))) (tcp-ack c))
          (tcp-finish c)))
    (tcp-take c)))

(defun syn-options (f start end)
  "The segment size and the window shift (nil if there is none) among the options in f's bytes start..end."
  (let ((mss 536) (shift nil) (i start))
    (loop while (< i end)
          do (case (aref f i)
               (0 (return))
               (1 (incf i))
               (t (when (>= (1+ i) end) (return))
                  (let ((size (aref f (1+ i))))
                    (when (or (< size 2) (> (+ i size) end)) (return))
                    (case (aref f i)
                      (2 (when (= size 4) (setf mss (be16 f (+ i 2)))))
                      (3 (when (= size 3) (setf shift (min (aref f (+ i 2)) 14)))))
                    (incf i size)))))
    (values (max 64 (min mss +mss+)) shift)))

(defun tcp-open (net key guest-port ip port seq window mss shift)
  (let ((iss (setf (net-iss net) (seq+ (net-iss net) 2654435769)))) ; apart from the last one's
    (setf (gethash key (net-tcps net))
          (make-tcp :net net :key key :guest-port guest-port :ip ip :port port
                    :irs seq :rcv (seq+ seq 1) :scaled (and shift t) :shift (or shift 0) :mss mss
                    :una iss :nxt iss :max iss :edge (seq+ iss (1+ window))))))

(defun tcp-input (net f l4 end)
  "Take the guest's TCP segment in f's bytes l4..end. The frames in answer, the connection it was for, if any, and whether it
   is new: it then waits for tcp-connected, tcp-abort or tcp-forget."
  (let ((data (if (>= (- end l4) 20) (+ l4 (* 4 (ash (aref f (+ l4 12)) -4))) 0)))
    (when (<= (+ l4 20) data end)       ; the checksum is not looked at: the driver leaves it to the device
      (let* ((guest-port (be16 f l4)) (ip (be32 f 30)) (port (be16 f (+ l4 2)))
             (seq (be32 f (+ l4 4))) (ack (be32 f (+ l4 8))) (flags (aref f (+ l4 13))) (window (be16 f (+ l4 14)))
             (key (logior (ash ip 32) (ash guest-port 16) port))
             (c (gethash key (net-tcps net))))
        (flet ((refuse (seq ack flags) (list (segment-frame net ip port guest-port seq ack flags 0))))
          (cond ((logtest flags +rst+)
                 ;; Not one that answers a frame of an earlier connection from the same port
                 (when (and c (<= 0 (seq- seq (tcp-rcv c)) +from-guest-buffer+)) (tcp-forget c))
                 (values nil c))
                ((and (logtest flags +syn+) (not (logtest flags +ack+)))
                 (cond ((and c (= (tcp-irs c) seq)) ; again
                        (when (eq (tcp-state c) :syn-received) (tcp-syn-ack c))
                        (values (tcp-take c) c))
                       (t (when c (tcp-forget c)) ; the guest has forgotten it
                          (if (and (remote-ip-p ip) (< (hash-table-count (net-tcps net)) +max-connections+))
                              (multiple-value-bind (mss shift) (syn-options f (+ l4 20) data)
                                (values nil (tcp-open net key guest-port ip port seq window mss shift) t))
                              (refuse 0 (seq+ seq 1) (logior +rst+ +ack+))))))
                ((and c (not (logtest flags +syn+))) (values (tcp-segment c flags seq ack window f data end) c))
                (c (values nil c))      ; a SYN-ACK, of all things
                ((logtest flags +ack+) (refuse ack 0 +rst+))
                (t (refuse 0 (seq+ seq (+ (- end data) (if (logtest flags +fin+) 1 0))) (logior +rst+ +ack+)))))))))
