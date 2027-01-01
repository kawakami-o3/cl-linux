;;;; Carries the guest's TCP connections (nettcp.lisp) on sockets of the host, if the network's rules allow it (go-linux's
;;;; internal/egress, and the goroutines of its netstack). All here runs on the network's thread, except what it gives to
;;;; net-ask-pool; no socket is ever waited for but in the thread's one poll.
;;;;
;;;; The guest's SYN is answered once the remote has answered: that the guest's connect succeeds or fails says whether the
;;;; remote is there.
(in-package :cl-linux)

(defconstant +connect-timeout+ 30 "Seconds for the remote to answer; the time a predicate takes is not in it")
(defconstant +max-directing+ 32 "Calls of the user's connect function at once. The guest repeats what is beyond, after a second")
(defconstant +max-serving+ 128
  "Functions of the user that are a connection's other end, at once. They may go on after the guest has given up its connection")
(defconstant +stuck-timeout+ 300
  "Seconds a remote may take nothing of what is left for it once the guest has ended, as nobody waits for that connection any more;
   and that a guest may go on sending to a function that has ended, and take nothing of what that said")
(defconstant +keepalive-time+ 60 "Seconds of silence after which the host's kernel asks whether the remote is still there")
(defconstant +read-size+ (* 64 1024))
(defconstant +read-share+ (* 256 1024) "Bytes read from one remote before the others get their turn")
(defconstant +max-to-guest-bytes+ (* 24 1024 1024)
  "What the buffers for the guest take, all connections together, before none grows beyond +small-buffer+: 32 MB at most then.
   Those from the guest take as much at most, and cannot be cut: the guest was told that there is room")
(defconstant +small-buffer+ (* 64 1024))

;;; ---- The host's sockets ----
;;; File descriptors and C functions, not sb-bsd-sockets: its socket-receive copies byte by byte

(defmacro c-call (name result &rest typed-args)
  `(sb-alien:alien-funcall (sb-alien:extern-alien ,name (function ,result ,@(mapcar #'first typed-args))) ,@(mapcar #'second typed-args)))

(defconstant +so-linger+ #+darwin #x80 #-darwin 13)
(defconstant +tcp-keep-idle+ #+darwin #x10 #-darwin 4)
(defconstant +tcp-keep-interval+ #+darwin #x101 #-darwin 5)
(defconstant +tcp-keep-count+ #+darwin #x102 #-darwin 6)

(defun set-socket-option (fd level option &rest ints)
  "Failures are ignored: none of the options used here is one a connection cannot do without."
  (let ((v (make-array (length ints) :element-type '(unsigned-byte 32) :initial-contents ints)))
    (sb-sys:with-pinned-objects (v)
      (c-call "setsockopt" sb-alien:int (sb-alien:int fd) (sb-alien:int level) (sb-alien:int option)
              (sb-sys:system-area-pointer (sb-sys:vector-sap v)) (sb-alien:unsigned-int (* 4 (length ints)))))))

(defun socket-error (fd)
  "The error number of what fd was doing, 0 if it went well."
  (let ((v (make-array 2 :element-type '(unsigned-byte 32) :initial-contents '(0 4))))
    (sb-sys:with-pinned-objects (v)
      (if (zerop (c-call "getsockopt" sb-alien:int (sb-alien:int fd) (sb-alien:int sockint::sol-socket) (sb-alien:int sockint::so-error)
                         (sb-sys:system-area-pointer (sb-sys:vector-sap v)) (sb-sys:system-area-pointer (sb-sys:sap+ (sb-sys:vector-sap v) 4))))
          (aref v 0)
          (sb-alien:get-errno)))))

(defun end-socket (fd) (c-call "close" sb-alien:int (sb-alien:int fd)))

(defun open-socket (type ip port &optional (setup (constantly nil)))
  "A socket of type that is connected to port at ip, or about to be, and never waits; nil if that failed at once. setup is
   called with it before."
  (let ((fd (c-call "socket" sb-alien:int (sb-alien:int sockint::af-inet) (sb-alien:int type) (sb-alien:int 0)))
        (address (make-octets 16)) (started nil))
    (unless (minusp fd)
      (unwind-protect
           (progn
             (sb-posix:fcntl fd sb-posix:f-setfd 1) ; FD_CLOEXEC
             (sb-posix:fcntl fd sb-posix:f-setfl (logior (sb-posix:fcntl fd sb-posix:f-getfl) sb-posix:o-nonblock))
             #+darwin (set-socket-option fd sockint::sol-socket #x1022 1) ; SO_NOSIGPIPE
             (funcall setup fd)
             #+darwin (setf (aref address 0) 16)
             (setf (aref address #+darwin 1 #-darwin 0) sockint::af-inet
                   (be16 address 2) port
                   (be32 address 4) ip)
             (setf started
                   (or (zerop (sb-sys:with-pinned-objects (address)
                                (c-call "connect" sb-alien:int (sb-alien:int fd) (sb-sys:system-area-pointer (sb-sys:vector-sap address)) (sb-alien:unsigned-int 16))))
                       ;; Interrupted, it goes on by itself
                       (member (sb-alien:get-errno) (list sb-posix:einprogress sb-posix:eintr)))))
        (unless started (end-socket fd)))
      (and started fd))))

(defun open-connection (ip port)
  "Start to connect to port at ip."
  (open-socket sockint::sock-stream ip port
               (lambda (fd)
                 (set-socket-option fd 6 1 1) ; TCP_NODELAY: the guest's kernel has put together what it wants to
                 (set-socket-option fd sockint::sol-socket sockint::so-keepalive 1)
                 (set-socket-option fd 6 +tcp-keep-idle+ +keepalive-time+)
                 (set-socket-option fd 6 +tcp-keep-interval+ 15) ; and four times without an answer: it is gone, after two minutes
                 (set-socket-option fd 6 +tcp-keep-count+ 4))))

(defmacro socket-transfer (&body call)
  "Bytes moved by call, a recv or send; :again if the socket is not ready; :failed."
  `(loop (let ((n (progn ,@call)))
           (unless (minusp n) (return n))
           (let ((e (sb-alien:get-errno)))
             (cond ((= e sb-posix:eintr))
                   ;; The host is short of memory for now. poll may say that the socket is ready all the same
                   ((= e sb-posix:enobufs) (sleep 0.001) (return :again))
                   ((or (= e sb-posix:eagain) (= e sb-posix:ewouldblock)) (return :again))
                   (t (return :failed)))))))

(defun socket-read (fd buf size)
  (declare (type octets buf))
  (sb-sys:with-pinned-objects (buf)
    (socket-transfer (c-call "recv" sb-alien:long (sb-alien:int fd) (sb-sys:system-area-pointer (sb-sys:vector-sap buf)) (sb-alien:unsigned-long size) (sb-alien:int 0)))))

(defun socket-write (fd buf start end)
  (declare (type octets buf) (type (unsigned-byte 32) start end))
  (sb-sys:with-pinned-objects (buf)
    (socket-transfer (c-call "send" sb-alien:long (sb-alien:int fd) (sb-sys:system-area-pointer (sb-sys:sap+ (sb-sys:vector-sap buf) start))
                             (sb-alien:unsigned-long (- end start)) (sb-alien:int #+darwin 0 #-darwin #x4000))))) ; MSG_NOSIGNAL

(defun checked-addresses (all)
  "all, unless it lacks a loopback address: there always is one, so the list was misread."
  (unless (find 127 all :key (lambda (ip) (ash ip -24))) (lerror "linux: network: the host's addresses lack a loopback one"))
  all)

(defun host-addresses ()
  "The IPv4 addresses (integers) of the host's interfaces. An error if they are not to be had: a guest must not get to the host
   because it was not recognized."
  (sb-alien:with-alien ((first sb-sys:system-area-pointer))
    (unless (zerop (c-call "getifaddrs" sb-alien:int (sb-sys:system-area-pointer (sb-alien:alien-sap (sb-alien:addr first)))))
      (lerror "linux: network: the host's addresses are not to be had: ~a" (make-errno (sb-alien:get-errno))))
    (unwind-protect
         (let ((all (loop with p = first ; struct ifaddrs: next, name, flags, address
                          until (zerop (sb-sys:sap-int p))
                          append (let ((a (sb-sys:sap-ref-sap p 24)))
                                   (when (and (not (zerop (sb-sys:sap-int a))) (= (sb-sys:sap-ref-8 a #+darwin 1 #-darwin 0) sockint::af-inet))
                                     (list (loop with ip = 0 for i from 4 below 8 do (setf ip (+ (* 256 ip) (sb-sys:sap-ref-8 a i))) finally (return ip)))))
                          do (setf p (sb-sys:sap-ref-sap p 0)))))
           (checked-addresses all))
      (c-call "freeifaddrs" sb-alien:void (sb-sys:system-area-pointer first)))))

;;; ---- Links: a connection of the guest and its socket ----

(defstruct link
  (tcp nil :read-only t)
  (state :asking)                       ; whether the guest may; then :connecting, or :dialing another machine (netjoin.lisp), :open, :ended
  (fd nil)
  (served nil)                          ; if the socket is one of a pair, whose other is a function's: the user's, or netjoin.lisp's
  (deadline nil)                        ; while connecting; then while one side has ended, and the other gets no further
  (shut nil)                            ; the remote was told that the guest has ended
  ;; The socket failed. The guest still gets what had come before that, and only then the reset
  (broken nil)                          ; the remote takes nothing more
  (drained nil))                        ; and there is nothing more to read of it

(defstruct served
  "What a connection's end over a pair of sockets does not tell, unlike a reset: set before that side closes its socket."
  (cut nil)                             ; the guest did not get to its end
  (said nil)                            ; the function has closed its sending side: what it said is all, but it may go on reading
  (tell nil)                            ; called if it fails after that, as the network's thread then no longer looks at the socket
  (over nil)                            ; the connection has ended: :complete if all that the guest sent is in the pair, or :cut
  (gone nil)                            ; called then, with whether it is complete; set by who looks at over after that
  (outcome nil)                         ; how it ended for the function: :end, if the guest has to get all it said, or :failed
  (writing nil))                        ; a write of the function has begun, and did not end if it is not under way

(defun link-close (l complete)
  "The connection has ended. Unless the remote has all that the guest sent, and knows that it is all, it gets a reset: it would
   take what it has for all."
  (setf (link-state l) :ended (link-deadline l) nil)
  (let ((fd (shiftf (link-fd l) nil)))
    (when fd
      (unless complete
        (if (link-served l)
            (setf (served-cut (link-served l)) t)
            (set-socket-option fd sockint::sol-socket +so-linger+ 1 0)))
      (end-socket fd)
      (when (link-served l)
        (setf (served-over (link-served l)) (if complete :complete :cut))
        (sb-thread:barrier (:memory))
        (let ((f (served-gone (link-served l)))) (when f (ignore-errors (funcall f complete))))))))

(defmacro guarding ((net l) &body body)
  "Run body; an error in it ends link l's connection, and no other."
  (let ((n (gensym "NET")) (link (gensym "LINK")) (e (gensym "E")))
    `(let ((,n ,net) (,link ,l))
       (handler-case (progn ,@body)
         (error (,e)
           (net-fault ,n ,e)
           ;; Whatever goes wrong now, the others go on
           (handler-case (net-deliver ,n (tcp-abort (link-tcp ,link)))
             (error () (ignore-errors (tcp-forget (link-tcp ,link)))))))
       nil)))

(defun link-abort (net l) (net-deliver net (tcp-abort (link-tcp l))))

(defun link-fail (net l &optional drained)
  "The remote takes nothing more; drained: nor is there anything left to read."
  (unless (link-broken l) (setf (link-deadline l) (+ (net-now net) +stuck-timeout+)))
  (setf (link-broken l) t (link-drained l) (or drained (link-drained l) (tcp-remote-fin (link-tcp l))))
  (link-end-failed net l))

(defun link-end-failed (net l)
  (when (and (link-drained l) (zerop (ring-size (tcp-to-guest (link-tcp l))))) (link-abort net l)))

(defun handle-tcp (net f l4 end)
  "Take the guest's segment in f's bytes l4..end. The frames in answer are queued here, before more is done."
  (multiple-value-bind (frames c new) (tcp-input net f l4 end)
    (net-deliver net frames)
    (cond (new (let ((l (make-link :tcp c)))
                 (setf (tcp-link c) l
                       (tcp-on-close c) (lambda (c complete) (declare (ignore c)) (link-close l complete)))
                 (guarding (net l) (link-judge net l))))
          ((and c (tcp-link c)) (guarding (net (tcp-link c)) (link-write net (tcp-link c)))))
    nil))

(defun own-addresses (net)
  "The host's addresses, looked at once a round; :unknown if they are not to be had."
  (unless (eql (net-own-time net) (net-now net))
    (setf (net-own net) (handler-case (host-addresses) (error (e) (net-fault net e) :unknown))
          (net-own-time net) (net-now net)))
  (net-own net))

(defun still-elsewhere-p (net ip own-p)
  "Whether ip, judged as the host's own or not, still is as it was: the host may have got it while the user's code took its time."
  (or own-p (handler-case (not (member ip (host-addresses))) (error (e) (net-fault net e) nil))))

(defun net-direct (net d own-p then)
  "As net-judge, for a connection the rules permit: where it is to go."
  (let ((rules (net-rules net)) (ip (destination-ip d)))
    (cond ((null (network-connect rules)) (funcall then :allow own-p t))
          ((>= (net-directing net) +max-directing+) (funcall then :busy own-p nil))
          (t (incf (net-directing net))
             (net-ask-pool net (lambda () (network-target rules d))
                           (lambda (target failed)
                             (decf (net-directing net))
                             (if (and target (not failed) (or (not (eq target t)) (still-elsewhere-p net ip own-p)))
                                 (funcall then :allow own-p target)
                                 (funcall then :deny own-p nil))))))
    nil))

(defun net-judge (net protocol ip port then)
  "Whether the guest may get to port at ip over protocol: call then, once, with :allow, :deny, or :busy if it takes the user's
   predicate and that is asked too much already; at once, or later on this thread. If the host's own addresses are not to be had,
   it is :deny. The second argument is whether ip was judged as one of those; the third, with :allow, where the connection is to
   go (network-target)."
  (let* ((rules (net-rules net)) (own (own-addresses net)) (own-p (and (listp own) (member ip own) t))
         (d (make-destination :protocol protocol :names (address-names (net-resolved net) ip) :address ip :port port)))
    (ecase (if (eq own :unknown) :deny (network-verdict rules d own))
      (:deny (funcall then :deny own-p nil))
      (:allow (net-direct net d own-p then))
      (:ask
       (cond ((>= (net-asking net) +max-asking+) (funcall then :busy own-p nil))
             (t (incf (net-asking net))
                (net-ask-pool net (lambda () (network-permits-p rules d own))
                              (lambda (yes failed)
                                (decf (net-asking net))
                                (if (and yes (not failed) (still-elsewhere-p net ip own-p))
                                    (net-direct net d own-p then)
                                    (funcall then :deny own-p nil))))))))
    nil))

(defun link-judge (net l)
  "Connect if the guest may."
  (let ((c (link-tcp l)))
    (cond ((zerop (tcp-port c)) (link-abort net l))
          ((peer-range-p net (tcp-ip c)) (link-to-peer net l))
          (t (net-judge net :tcp (tcp-ip c) (tcp-port c)
                        (lambda (verdict own target)
                          (declare (ignore own))
                          (when (eq (link-state l) :asking) ; the guest may have given up
                            (guarding (net l)
                              (ecase verdict
                                (:allow (link-connect net l target))
                                (:deny (link-abort net l))
                                (:busy (tcp-forget c))))))))))) ; the guest sends its SYN again

(defun target-address (net target ip port)
  "The address and port to connect to for the guest's ip and port."
  (cond ((consp target) (values (car target) (cdr target)))
        ((net-route net) (funcall (net-route net) ip port))
        (t (values ip port))))

(defun link-connect (net l target)
  "Connect to target: net-judge's, or a server of a network of machines."
  (if (or (eq target t) (consp target) (< (net-serving net) +max-serving+))
      (link-start net l target)
      (tcp-forget (link-tcp l))))       ; as if it were busy

(defun link-start (net l target)
  (let* ((c (link-tcp l))
         (fd (flet ((serve (f where &rest more)
                      (setf (link-served l) (make-served :tell (lambda () (net-post net (lambda () (link-served-failed net l))))))
                      (apply #'serve-connection net f (link-served l) where more)))
               (cond ((or (eq target t) (consp target))
                      (multiple-value-call #'open-connection (target-address net target (tcp-ip c) (tcp-port c))))
                     ((network-server-p target)
                      (serve (network-server-function target) (server-address target)
                             :from (peer-host-name (net-peer net)) :count (server-failure-counter target)))
                     (t (serve target (format nil "tcp ~a:~d" (ipv4-string (tcp-ip c)) (tcp-port c))))))))
    (cond (fd (setf (link-fd l) fd (link-state l) :connecting
                    (link-deadline l) (+ (net-now net) +connect-timeout+)))
          (t (link-abort net l)))))

(defun link-connected (net l)
  "The attempt to connect has ended."
  (cond ((zerop (socket-error (link-fd l)))
         (setf (link-state l) :open (link-deadline l) nil)
         (net-deliver net (tcp-connected (link-tcp l))))
        (t (link-abort net l))))

(defun link-heard-p (l)
  "Whether l's function has returned, or closed its stream: what it said is all, and it wants nothing more."
  (and (link-served l) (eq (served-outcome (link-served l)) :end)))

(defun link-end-p (l n)
  "Whether n, no bytes read of the remote, is the end of what it had to say, and no failure."
  (let ((served (link-served l)))
    (if served
        ;; Linux tells of a failure when a function did not read all
        (or (link-heard-p l) (and (eql n 0) (served-said served) (null (served-outcome served))))
        (eql n 0))))

(defun link-served-failed (net l)
  "l's function has failed after it closed its sending side. A guest that waits for nothing more would never hear of it."
  (guarding (net l) (when (eq (link-state l) :open) (link-fail net l))))

(defun link-write (net l)
  "Give the remote what it takes of the guest's bytes, and then the guest's end."
  (when (and (eq (link-state l) :open) (link-broken l)) (link-end-failed net l))
  (when (and (eq (link-state l) :open) (not (link-broken l)))
    (let ((c (link-tcp l)))
      (loop (multiple-value-bind (buf start end) (tcp-pending c)
              (unless buf (return))
              (let ((n (socket-write (link-fd l) buf start end)))
                (case n
                  (:again (return))
                  (:failed
                   (unless (link-heard-p l) (link-fail net l) (return))
                   ;; No reset for a guest that says more than a function wants to know: it would lose what that said
                   (unless (link-deadline l) (setf (link-deadline l) (+ (net-now net) +stuck-timeout+)))
                   (net-deliver net (tcp-written c (- end start))))
                  (t (setf (link-deadline l) nil)
                     (net-deliver net (tcp-written c n)))))))
      (cond ((or (link-broken l) (not (eq (link-state l) :open))))
            ((tcp-pending c)
             (when (and (tcp-guest-fin c) (null (link-deadline l)))
               (setf (link-deadline l) (+ (net-now net) +stuck-timeout+))))
            ((and (tcp-guest-ended-p c) (not (link-shut l)))
             (setf (link-shut l) t)
             (c-call "shutdown" sb-alien:int (sb-alien:int (link-fd l)) (sb-alien:int 1)))))))

(defun link-room (net l)
  "How much of the remote's bytes to take now."
  (let ((c (link-tcp l)))
    (if (< (net-to-guest-bytes net) +max-to-guest-bytes+)
        (tcp-room c)
        (min (tcp-room c) (max 0 (- +small-buffer+ (ring-size (tcp-to-guest c))))))))

(defun link-read (net l)
  "Take what the remote sent, as far as there is room for it."
  (let* ((c (link-tcp l)) (ring (tcp-to-guest c)) (left +read-share+)
         (buf (or (net-buffer net) (setf (net-buffer net) (make-octets +read-size+)))))
    (loop while (and (eq (link-state l) :open) (not (link-drained l)))
          do (let ((size (min left +read-size+ (link-room net l))))
               (when (zerop size) (return))
               (let ((n (socket-read (link-fd l) buf size)))
                 (case n
                   (:again (return))
                   ((:failed 0)
                    ;; After a failure it is no end of what the remote had to say
                    (if (and (not (link-broken l)) (link-end-p l n))
                        (net-deliver net (tcp-end c))
                        (link-fail net l t))
                    (return))
                   (t (when (and (link-deadline l) (link-heard-p l)) (setf (link-deadline l) (+ (net-now net) +stuck-timeout+)))
                      (let ((before (ring-capacity ring)))
                        (net-deliver net (tcp-send c buf 0 n))
                        (incf (net-to-guest-bytes net) (max 0 (- (ring-capacity ring) before))))
                      (decf left n)
                      (when (< n size) (return)))))))))

;;; ---- A round of the network's thread ----

(defun net-connections (net) (loop for c being the hash-values of (net-tcps net) collect c))

(defun link-events (net l)
  "What to wait for (poll's bits), 0 for nothing: such a socket is not polled, as its end would be reported again and again."
  (let ((c (link-tcp l)))
    (case (link-state l)
      (:connecting +pollout+)
      (:open (logior (if (and (not (link-drained l)) (plusp (link-room net l))) +pollin+ 0)
                     (if (and (not (link-broken l)) (tcp-pending c)) +pollout+ 0)))
      (t 0))))

(defun link-ready (net l events)
  "poll reported events of l's socket."
  (guarding (net l)
    (case (link-state l)
      (:connecting (link-connected net l))
      ;; Not only for these bits: a socket that failed has others
      (:open (when (/= events +pollout+) (link-read net l))
       (link-write net l)))))

(defun net-poll (net connections)
  "Sleep until something is to be done. Whether the pipe has something to read, and what to call for the sockets that are ready:
   functions, not their fds, which by the time they are used may be another's."
  (let* ((polled (nconc (loop for c in connections
                              for l = (tcp-link c)
                              for events = (if l (link-events net l) 0)
                              unless (zerop events)
                                collect (list (link-fd l) events (let ((l l)) (lambda (events) (link-ready net l events)))))
                        (flows-polled net)))
         (pipe (net-wake-in net))
         (v (make-array (* 2 (1+ (length polled))) :element-type '(unsigned-byte 32) :initial-element 0))
         (deadline (earlier (dns-deadline net) (flows-deadline net))) (n 0))
    (flet ((add (fd events) (setf (aref v (* 2 n)) fd (aref v (1+ (* 2 n))) events) (incf n))
           (ready (i) (ash (aref v (1+ (* 2 i))) -16)))
      (when pipe (add pipe +pollin+))
      (loop for (fd events) in polled do (add fd events))
      (dolist (c connections)
        (setf deadline (earlier (earlier deadline (tcp-deadline c)) (and (tcp-link c) (link-deadline (tcp-link c))))))
      (when (or (net-todo net) (and (some #'tcp-held connections) (net-drained-p net t))) (setf deadline (now-seconds)))
      (poll-fds v n deadline)
      (values (and pipe (plusp (ready 0)))
              (loop for (nil nil handler) in polled for i from (if pipe 1 0)
                    for events = (ready i)
                    unless (zerop events) collect (let ((h handler) (e events)) (lambda () (funcall h e))))))))

(defun net-round (net)
  "Sleep until there is something to do, and do it."
  (let ((connections (net-connections net)))
    (setf (net-to-guest-bytes net) (loop for c in connections sum (ring-capacity (tcp-to-guest c))))
    (multiple-value-bind (woken ready) (net-poll net connections)
      (setf (net-now net) (now-seconds))
      (net-work net woken)
      (loop for f in ready until (net-halted net) do (funcall f))
      (flows-expire net)
      (let ((connections (net-connections net)))
        (dolist (c connections)
          (when (net-halted net) (return))
          (let ((l (tcp-link c)))
            (guarding (net l)
              (net-deliver net (tcp-tick c))
              (when (and (link-deadline l) (>= (net-now net) (link-deadline l))) (link-abort net l)))))
        (let ((held (remove-if-not #'tcp-held connections)))
          (when (and held (net-drained-p net))
            ;; Each time another one first: the first may take all the room there is
            (let ((first (mod (incf (net-turn net)) (length held))))
              (dolist (c (append (nthcdr first held) (subseq held 0 first)))
                (guarding (net (tcp-link c)) (net-deliver net (tcp-flush c)))))))))))

(defun links-end (net)
  "End all connections and flows: the guest is not told."
  (dolist (c (net-connections net)) (ignore-errors (tcp-forget c)))
  (flows-end net))
