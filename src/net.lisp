;;;; The host's end of the guest's network device (go-linux's internal/kernel/netdev.go and internal/netstack): a small
;;;; network that ends the guest's Ethernet frames here.
;;;;
;;;;   10.0.2.0/24   the guest's network
;;;;   10.0.2.2      gateway
;;;;   10.0.2.3      DNS server
;;;;   10.0.2.15     the guest (handed out by DHCP)
;;;;
;;;; It answers ARP, DHCP, pings of the gateway and the DNS server, and DNS (dns.lisp), and carries TCP connections
;;;; (nettcp.lisp, netsock.lisp) and UDP datagrams (netudp.lisp) on.
;;;;
;;;; Two layers. net-handle, on the network's thread (netloop.lisp), takes a frame of the guest and returns the frames
;;;; that answer it at once; later answers go to net-deliver. It does not touch the guest's memory. The device (net-dev-*,
;;;; the kernel's imports) moves frames between it and the guest.
;;;; Nothing in a frame is to be trusted: every length is checked before what it covers is read.
(in-package :cl-linux)

(defconstant +max-guest-frame+ (+ 14 65535) "The longest frame the driver sends (its KWNET_MAX_FRAME): it does TSO")
(defconstant +max-ip-payload+ (- 1500 20) "The most a frame for the guest carries above its IPv4 header: the guest's MTU is 1500")
(defconstant +max-queued-frames+ 4096
  "Frames waiting for the guest, at most. It loses the ones beyond, as on a real link; TCP sends them again")

(defconstant +drained-frames+ 1024 "Frames left for the guest at which connections that were held back go on")

(defconstant +max-queued-datagrams+ 256
  "The datagrams among them (UDP, and errors for what reached nothing) at which no more are read from sockets.
   Nothing slows a sender of those down: they would fill the queue, and no connection would go on")
(defconstant +drained-datagrams+ 128
  "The datagrams at which reading goes on. From there on no errors are told: they would leave no room for what remotes send")

(defconstant +ether-arp+ #x0806)
(defconstant +ether-ipv4+ #x0800)
(defconstant +ip-icmp+ 1)
(defconstant +ip-tcp+ 6)
(defconstant +ip-udp+ 17)

(defconstant +subnet+ #x0a000200)
(defconstant +netmask+ #xffffff00)
(defconstant +gateway-ip+ #x0a000202)
(defconstant +dns-ip+ #x0a000203)
(defconstant +guest-ip+ #x0a00020f)
(defconstant +broadcast-ip+ #xffffffff)

(defconstant +icmp-port-unreachable+ 3)
(defconstant +icmp-prohibited+ 13)

(defun mac-octets (&rest octets) (coerce octets 'octets))
(defparameter *guest-mac* (mac-octets #x52 #x54 #x00 #x12 #x34 #x56) "The hardware address the guest's device gets")
(defparameter *gateway-mac* (mac-octets #x52 #x55 #x0a #x00 #x02 #x02))
(defparameter *broadcast-mac* (mac-octets 255 255 255 255 255 255))

(defvar *resolve-host* 'resolve-host
  "What a new network asks for the addresses of a name: it returns a list of them (integers), nil if there is no such name, or
   fails. The tests put their own here.")

(defvar *net-route* nil
  "For the tests: a function that gets the address (an integer) and port a new network is to connect to, once the rules have
   allowed it, and returns those to use in their place.")

;;; Networks of machines: netjoin.lisp

(defstruct (machine-network (:constructor make-machine-network ()) (:copier nil))
  "A network of machines: those that new-machine's join names it for reach each other by their names, on every TCP port. A machine
   leaves it when it is closed. Lisp functions can be servers on it (machine-network-serve), and this process connects to either by name
   (machine-network-dial)."
  (lock (sb-thread:make-mutex :name "machine network"))
  (peers nil)                           ; in the order they joined, which is that of their addresses
  (assigned 0))                         ; addresses given out: none is used again, as somebody may still have it

(defstruct (peer (:copier nil))
  "A place on a network: a machine's, or that of the servers of this process with one name."
  (network nil :read-only t)
  (host-name nil :read-only t)          ; as the user wrote it
  (name nil :read-only t) (aliases nil :read-only t) ; as read-host-name gives them
  (address nil)
  (machine nil)
  (servers nil)                         ; never empty for a place of servers
  (ready nil)                           ; whether it may be found: not before it has started
  (connected t))

(defstruct (network-server (:copier nil))
  "A Lisp function that is a server on a network of machines (machine-network-serve)."
  (peer nil :read-only t)
  (port nil :read-only t)
  (function nil :read-only t)           ; or its name
  (failures 0 :type sb-ext:word))

(defstruct net
  (state (current-state) :read-only t)  ; its kernel's
  (rules (make-network) :read-only t)   ; where the guest may go (netrule.lisp)
  (peer nil :read-only t)               ; its machine's place on a network of machines (netjoin.lisp)
  (resolve *resolve-host* :read-only t)
  ;; Only the network's thread touches these
  (mac *guest-mac*)                     ; where frames for the guest go, as it last showed it
  (ip-id 0)
  (faults 0)                            ; frames, and answers of other threads, whose handling failed
  (lookups (make-hash-table :test 'equal)) ; the lookups under way by name (dns.lisp)
  (asking 0) (resolving 0)              ; how many wait for the user's predicate, and for the host's resolver
  (directing 0)                         ; calls of its connect function under way
  (serving 0 :type sb-ext:word)         ; functions of the user's that are a connection's other end; also counted down by their threads
  (carrying 0 :type sb-ext:word)        ; the same of its connections to fellow machines
  (resolved (make-resolved))            ; the names of the addresses the guest was given
  (tcps (make-hash-table))              ; the guest's connections (nettcp.lisp)
  (iss (random (ash 1 32) (make-random-state t))) ; the first number of the last one: here, of none
  (now 0)                               ; the time for them, in seconds
  (route *net-route* :read-only t)      ; the rest: netsock.lisp
  (buffer nil)                          ; what is read of a remote goes here first
  (to-guest-bytes 0)                    ; what the connections' buffers for the guest take
  (turn 0)                              ; of those that were held back, which one is the next to go on first
  (flows (make-hash-table))             ; the guest's UDP flows (netudp.lisp)
  (flow-turn 0)                         ; which one is the next to be read first
  (flow-uses 0)                         ; counts the datagrams of all
  (own nil) (own-time nil)              ; the host's addresses, and the round they were looked at in
  (todo nil)                            ; what is left of the last net-take, oldest first
  ;; What waits for that thread, latest first; any thread, under the lock (netloop.lisp)
  (in-lock (sb-thread:make-mutex :name "net from guest"))
  (in nil) (in-bytes 0) (in-datagram-bytes 0)
  (wake-in nil) (wake-out nil)          ; a pipe, once the thread is started
  (woken nil)                           ; whether it holds a byte
  (halted nil)
  (thread nil)
  ;; Frames the kernel has not taken yet, oldest first; any thread, under the lock
  (lock (sb-thread:make-mutex :name "net to guest"))
  (to-guest nil) (tail nil) (count 0)
  (waiting nil)                         ; the thread wants to be told when most of them are gone
  (datagrams 0)                         ; how many of them are datagrams
  (datagrams-waiting nil))              ; the same for those

;;; ---- Frames ----

(defun be16 (f i) (logior (ash (aref f i) 8) (aref f (1+ i))))
(defun be32 (f i) (logior (ash (be16 f i) 16) (be16 f (+ i 2))))
(defun (setf be16) (v f i)
  (setf (aref f i) (ldb (byte 8 8) v) (aref f (1+ i)) (ldb (byte 8 0) v))
  v)
(defun (setf be32) (v f i)
  (setf (be16 f i) (ldb (byte 16 16) v) (be16 f (+ i 2)) (ldb (byte 16 0) v))
  v)

(defun make-octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun checksum (f start end &optional (sum 0))
  "The Internet checksum of f's bytes start..end, with sum (of 16-bit words, not yet folded) added."
  (declare (type octets f) (type (integer 0 #xffffff) start end) (type (unsigned-byte 32) sum) (optimize speed))
  (let ((s sum) (i start))
    (declare (type (unsigned-byte 60) s) (type (integer 0 #x1000000) i))
    (loop while (< (1+ i) end)
          do (setf s (ldb (byte 60 0) (+ s (ash (aref f i) 8) (aref f (1+ i)))))
             (incf i 2))
    (when (< i end) (setf s (ldb (byte 60 0) (+ s (ash (aref f i) 8)))))
    (loop while (> s #xffff) do (setf s (+ (logand s #xffff) (ash s -16))))
    (logxor s #xffff)))

(defun transport-checksum (f src dst proto)
  "The checksum of the TCP segment or UDP datagram that fills frame f above its IPv4 header, with its pseudo header."
  (checksum f 34 (length f) (+ (ash src -16) (logand src #xffff) (ash dst -16) (logand dst #xffff) proto (- (length f) 34))))

(defun ip-frame (net mac src dst proto size)
  "A frame to mac with the Ethernet and IPv4 headers of a packet, and size bytes of zeros above them (from 34 on)."
  (let ((f (make-octets (+ 34 size))))
    (replace f mac)
    (replace f *gateway-mac* :start1 6)
    (setf (be16 f 12) +ether-ipv4+
          (aref f 14) #x45
          (be16 f 16) (+ 20 size)
          (net-ip-id net) (ldb (byte 16 0) (1+ (net-ip-id net)))
          (be16 f 18) (net-ip-id net)
          (be16 f 20) #x4000            ; don't fragment
          (aref f 22) 64
          (aref f 23) proto
          (be32 f 26) src
          (be32 f 30) dst
          (be16 f 24) (checksum f 14 34))
    f))

(defun udp-frames (net mac src src-port dst dst-port data)
  "The frame of one datagram for the guest, in a list: none if it is longer than the guest's MTU (there are no fragments)."
  (let ((size (+ 8 (length data))))
    (when (<= size +max-ip-payload+)
      (let ((f (ip-frame net mac src dst +ip-udp+ size)))
        (setf (be16 f 34) src-port (be16 f 36) dst-port (be16 f 38) size)
        (replace f data :start1 42)
        ;; 0 would mean that there is no checksum
        (let ((sum (transport-checksum f src dst +ip-udp+))) (setf (be16 f 40) (if (zerop sum) #xffff sum)))
        (list f)))))

(defun remote-ip-p (ip)
  "Whether a packet of the guest for ip is for somewhere else: not the guest's network, 0/8, loopback, multicast or above."
  (not (or (= (logand ip +netmask+) +subnet+) (member (ash ip -24) '(0 127)) (>= (ash ip -28) 14))))

;;; ---- The guest's frames: each function returns the frames that answer ----

(defun net-handle (net f)
  "Take one Ethernet frame of the guest (octets); the list of frames for it in answer."
  (when (>= (length f) 14)
    (case (be16 f 12)
      (#.+ether-arp+ (handle-arp net f))
      (#.+ether-ipv4+ (handle-ipv4 net f)))))

(defun handle-arp (net f)
  (when (and (>= (length f) 42) (= (be16 f 20) 1)) ; requests only
    (let ((sender (be32 f 28)) (target (be32 f 38)))
      ;; Not for the guest's own address, nor its probe of whether another has it
      (unless (or (= target sender) (= target +guest-ip+) (/= (logand target +netmask+) +subnet+))
        (setf (net-mac net) (subseq f 22 28))
        (let ((r (make-octets 42)))
          (replace r (net-mac net))
          (replace r *gateway-mac* :start1 6)
          (setf (be16 r 12) +ether-arp+
                (be16 r 14) 1           ; Ethernet
                (be16 r 16) +ether-ipv4+
                (aref r 18) 6 (aref r 19) 4
                (be16 r 20) 2)          ; reply
          (replace r *gateway-mac* :start1 22)
          (setf (be32 r 28) target)
          (replace r (net-mac net) :start1 32)
          (setf (be32 r 38) sender)
          (list r))))))

(defun handle-ipv4 (net f)
  (when (and (>= (length f) 34) (= (ash (aref f 14) -4) 4))
    (let* ((l4 (+ 14 (* 4 (logand (aref f 14) 15))))
           (total (be16 f 16))
           (end (if (zerop total) (length f) (min (length f) (+ 14 total))))) ; 0: TSO, longer than it can say
      (when (and (>= l4 34) (>= end l4)
                 (zerop (logand (be16 f 20) #x3fff))) ; no fragments
        (setf (net-mac net) (subseq f 6 12))
        (case (aref f 23)
          (#.+ip-icmp+ (handle-icmp net f l4 end))
          (#.+ip-tcp+ (handle-tcp net f l4 end))
          (#.+ip-udp+ (handle-udp net f l4 end)))))))

(defun handle-icmp (net f l4 end)
  (when (and (>= (- end l4) 8) (= (aref f l4) 8)) ; echo requests only
    (let ((src (be32 f 26)) (dst (be32 f 30)) (size (- end l4)))
      (cond ((or (= dst +gateway-ip+) (= dst +dns-ip+))
             (when (<= size +max-ip-payload+)
               (let ((r (ip-frame net (net-mac net) dst src +ip-icmp+ size)))
                 (replace r f :start1 34 :start2 l4 :end2 end)
                 (setf (aref r 34) 0 (be16 r 36) 0
                       (be16 r 36) (checksum r 34 (length r)))
                 (list r))))
            ;; Echo requests do not leave the host
            ((and (remote-ip-p dst) (errors-told-p net)) (icmp-unreachable net f l4 end src +gateway-ip+ +icmp-prohibited+))))))

(defun icmp-unreachable (net f l4 end to from code)
  "Tell the guest at to, in the name of from, that its packet in frame f reached nothing. It is quoted up to 8 bytes beyond
   its IP header."
  (let* ((quote-end (min end (+ l4 8)))
         (r (ip-frame net (net-mac net) from to +ip-icmp+ (+ 8 (- quote-end 14)))))
    (setf (aref r 34) 3 (aref r 35) code)
    (replace r f :start1 42 :start2 14 :end2 quote-end)
    (setf (be16 r 36) (checksum r 34 (length r)))
    (list r)))

(defun handle-udp (net f l4 end)
  (when (>= (- end l4) 8)
    (let ((data (+ l4 8)) (data-end (min end (+ l4 (max 8 (be16 f (+ l4 4)))))))
      (case (be16 f (+ l4 2))
        (67 (handle-dhcp net f data data-end))
        (t (let ((to (be32 f 30)))
             (if (and (= (be16 f (+ l4 2)) 53) (or (= to +dns-ip+) (= to +gateway-ip+)))
                 (handle-dns net f data data-end (be32 f 26) (be16 f l4) to)
                 (flow-input net f l4 end))))))))

(defconstant +dhcp-magic+ #x63825363)

(defun dhcp-kind (f start end)
  "The message type among the DHCP options in f's bytes start..end, or 0."
  (let ((i start) (kind 0))
    (loop while (and (< i end) (/= (aref f i) 255))
          do (cond ((zerop (aref f i)) (incf i))
                   ((>= (1+ i) end) (return))
                   (t (when (and (= (aref f i) 53) (< (+ i 2) end)) (setf kind (aref f (+ i 2))))
                      (incf i (+ 2 (aref f (1+ i)))))))
    kind))

(defun handle-dhcp (net f start end)
  "Answer the DHCP message in f's bytes start..end: the guest always gets the same address."
  (when (and (>= (- end start) 240) (= (aref f start) 1) (= (be32 f (+ start 236)) +dhcp-magic+))
    (let* ((kind (dhcp-kind f (+ start 240) end))
           (inform (= kind 8))
           (reply (case kind (1 2) ((3 8) 5)))) ; discover: offer; request and inform: ack
      (when reply
        (flet ((ip (v) (list (ldb (byte 8 24) v) (ldb (byte 8 16) v) (ldb (byte 8 8) v) (ldb (byte 8 0) v))))
          (let* ((options (append (list 53 1 reply)
                                  '(54 4) (ip +gateway-ip+)            ; server
                                  (unless inform (append '(51 4) (ip 86400))) ; lease, in seconds
                                  '(1 4) (ip +netmask+)
                                  '(3 4) (ip +gateway-ip+)             ; router
                                  '(6 4) (ip +dns-ip+)
                                  '(28 4) (ip (logior +subnet+ 255))   ; broadcast
                                  '(255)))
                 (r (make-octets (+ 240 (length options)))))
            (setf (aref r 0) 2 (aref r 1) 1 (aref r 2) 6)
            (flet ((same (from to) (replace r f :start1 from :end1 to :start2 (+ start from))))
              (same 4 8)                ; transaction
              (same 10 12)              ; flags
              (same 12 16)              ; the client's address
              (same 28 44))             ; and hardware address
            (unless inform (setf (be32 r 16) +guest-ip+))
            (setf (be32 r 20) +gateway-ip+
                  (be32 r 236) +dhcp-magic+)
            (replace r options :start1 240)
            (when (= reply 5) (setf (net-mac net) (subseq f (+ start 28) (+ start 34))))
            (udp-frames net *broadcast-mac* +gateway-ip+ 67 +broadcast-ip+ 68 r)))))))

;;; ---- The device ----

(defun datagram-p (f)
  "Whether frame f, one for the guest, is a UDP datagram, or tells that one of the guest reached nothing."
  (and (> (length f) 34) (= (be16 f 12) +ether-ipv4+)
       (or (= (aref f 23) +ip-udp+) (and (= (aref f 23) +ip-icmp+) (= (aref f 34) 3)))))

(defun net-deliver (net frames)
  "Queue frames for the guest, and raise the interrupt if it had taken all there were. May be called from any thread."
  (when frames
    (let ((was-empty (sb-thread:with-mutex ((net-lock net))
                       (prog1 (zerop (net-count net))
                         (dolist (f frames)
                           (when (>= (net-count net) +max-queued-frames+) (return))
                           (let ((cell (list f)))
                             (if (net-to-guest net) (setf (cdr (net-tail net)) cell) (setf (net-to-guest net) cell))
                             (setf (net-tail net) cell)
                             (incf (net-count net))
                             (when (datagram-p f) (incf (net-datagrams net)))))))))
      (when was-empty
        (with-state ((net-state net))
          ;; Not once it is no longer the machine's (net-close)
          (when (eq net *net*) (raise-irq +irq-net+)))))))

;;; The arguments of these imports are 64 bits wide: they are checked as they come, not cut to 32.

(defun net-dev-init (mac)
  "The driver's probe: put the device's hardware address at mac. Negative: there is no device."
  (cond ((not (and *net* (guest-range-p mac 6))) -1)
        (t (copy-in mac *guest-mac*) 0)))

(defun net-dev-send (buf len)
  "Take one frame from the guest. The driver does not look at the result."
  (let ((net *net*))
    (when (and net (<= 14 len +max-guest-frame+) (guest-range-p buf len) (net-room-p net len))
      (net-post net (copy-out buf len))))
  len)

(defun net-dev-rx-len ()
  "The length of the next frame for the guest, 0 if there is none."
  (let ((net *net*))
    (if net
        (sb-thread:with-mutex ((net-lock net)) (if (net-to-guest net) (length (car (net-to-guest net))) 0))
        0)))

(defun net-drained-p (net &optional tell)
  "Whether the guest has taken most of its frames. If not and tell is true, the network's thread is woken once it has."
  (sb-thread:with-mutex ((net-lock net))
    (or (<= (net-count net) +drained-frames+)
        (progn (when tell (setf (net-waiting net) t)) nil))))

(defun datagram-room (net &optional tell)
  "How many more datagrams may be queued. If none and tell is true, the network's thread is woken once there is room."
  (sb-thread:with-mutex ((net-lock net))
    (let ((room (max 0 (- +max-queued-datagrams+ (net-datagrams net)))))
      (when (and tell (zerop room)) (setf (net-datagrams-waiting net) t))
      room)))

(defun errors-told-p (net) "Whether there is room for an error." (> (datagram-room net) (- +max-queued-datagrams+ +drained-datagrams+)))

(defun net-dev-recv (buf max)
  "Take the next frame off the queue: at most max bytes of it go to buf (none if buf is 0: the driver drops it). Its length."
  (let* ((net *net*) (wake nil)
         (f (and net (sb-thread:with-mutex ((net-lock net))
                       (when (net-to-guest net)
                         (decf (net-count net))
                         (when (and (net-waiting net) (<= (net-count net) +drained-frames+))
                           (setf (net-waiting net) nil wake t))
                         (when (datagram-p (car (net-to-guest net)))
                           (decf (net-datagrams net))
                           (when (and (net-datagrams-waiting net) (<= (net-datagrams net) +drained-datagrams+))
                             (setf (net-datagrams-waiting net) nil wake t)))
                         ;; Cut off: a cell that has grown old would keep alive all that ever came after it
                         (let ((cell (net-to-guest net)))
                           (setf (net-to-guest net) (shiftf (cdr cell) nil))
                           (car cell)))))))
    (when wake (net-post net (lambda ())))
    (cond ((null f) 0)
          (t (let ((n (min (length f) (max max 0))))
               (when (and (/= buf 0) (guest-range-p buf n)) (copy-in buf f :end n)))
             (length f)))))
