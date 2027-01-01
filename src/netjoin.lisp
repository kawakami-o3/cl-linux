;;;; Networks of machines (go-linux's Network): machines of this process that find each other by name. To a guest, a fellow
;;;; machine is a name with an address, and a TCP connection to that arrives at the same port of the other's loopback interface.
;;;;
;;;; The guest's side of such a connection is as any other's (netsock.lisp), with one of a pair of sockets for the remote. At the
;;;; pair's other end is what carries it to the other machine, over machine-dial (connect.lisp), on threads of the pool.
;;;;
;;;; Lisp functions can be servers on such a network, for its machines (as those of make-network's connect) and for this process.
(in-package :cl-linux)

(defconstant +peer-range+ (ash #xc6120000 -17)
  "198.18.0.0/15, without the bits that tell its addresses apart: set aside for tests of networks, and no host's of the Internet (RFC 2544)")

(defmethod print-object ((n machine-network) stream)
  (print-unreadable-object (n stream :type t :identity t)
    (format stream "~{~a~^ ~}" (mapcar #'peer-name (sb-thread:with-mutex ((machine-network-lock n)) (copy-list (machine-network-peers n)))))))

;;; ---- Joining and leaving ----

(defun read-peer-name (x what most)
  "The name x as names are compared. An error if it cannot be one of a machine on a network."
  (or (and (stringp x) (<= 1 (length x) most) (char/= (char x (1- (length x))) #\.) (read-host-name x))
      (lerror "linux: ~a cannot be ~a on a network: it has letters, digits, -, _ and ., ~d at most, and a guest has to be able to look it up (the part after the last dot is no number)"
              (short-text x) (if (string= what "alias") "an alias" "a name") most)))

(defun read-own-name (x)
  "As read-peer-name, of a machine's or server's own name: a machine's is its host name too."
  ;; A host name of Linux has 64 octets at most; and no program is to take it for an option
  (let ((read (read-peer-name x "name" 63)))
    (unless (alphanumericp (char read 0)) (lerror "linux: ~s cannot be a name on a network: it begins with a letter or a digit" x))
    read))

(defun read-join (join name aliases disconnected)
  "The place that new-machine's arguments ask for, which is not taken yet; nil if none."
  (cond (join
         (unless (machine-network-p join) (lerror "linux: join is a network of machines (make-machine-network), not ~a" (short-text join)))
         (unless (proper-list-p aliases) (lerror "linux: aliases is a list of names, not ~a" (short-text aliases)))
         (make-peer :network join :host-name name :name (read-own-name name)
                    :aliases (mapcar (lambda (a) (read-peer-name a "alias" 253)) aliases) :connected (not disconnected)))
        ((or name aliases disconnected) (lerror "linux: name, aliases and disconnected are a machine's on a network of machines: they need join"))))

(defun named-own (n name)
  "The place whose own name is name, there or not. Under n's lock."
  (find name (machine-network-peers n) :key #'peer-name :test #'string=))

(defun take-place (n p)
  "Put p on n, at an address of its own. Under n's lock."
  (when (>= (machine-network-assigned n) (1- (ash 1 17))) (lerror "linux: the network has given out all of its addresses"))
  (setf (peer-address p) (logior (ash +peer-range+ 17) (incf (machine-network-assigned n)))
        (machine-network-peers n) (append (machine-network-peers n) (list p))))

(defun peer-join (p)
  "Take p's place. An error if its name is taken."
  (let ((n (peer-network p)))
    (sb-thread:with-mutex ((machine-network-lock n))
      (when (named-own n (peer-name p)) (lerror "linux: the network has a member named ~a already" (peer-name p)))
      (take-place n p)))
  p)

(defun peer-found (p)
  "From now on the others find p's machine, unless it is disconnected."
  (sb-thread:with-mutex ((machine-network-lock (peer-network p))) (setf (peer-ready p) t)))

(defun peer-leave (p)
  "Give p's place back, if it has it: any number of times, and never a later machine's of the same name."
  (let ((n (peer-network p)))
    (sb-thread:with-mutex ((machine-network-lock n))
      (setf (machine-network-peers n) (remove p (machine-network-peers n)))))
  nil)

(defun set-connected (n m connected)
  (check-type n machine-network)
  (check-type m machine)
  (sb-thread:with-mutex ((machine-network-lock n))
    (let ((p (find m (machine-network-peers n) :key #'peer-machine)))
      (unless p (lerror "linux: the machine is not on the network"))
      (setf (peer-connected p) connected)))
  n)

(defun machine-network-disconnect (n m)
  "Take machine m off the network n for a while: its names lead nowhere, and nor does its address, until machine-network-connect.
   It keeps them meanwhile. Its own programs still reach the others, and the connections there are go on."
  (set-connected n m nil))

(defun machine-network-connect (n m)
  "Put machine m, which was taken off the network n or joined it disconnected, back on it."
  (set-connected n m t))

;;; ---- Finding ----

(defun peer-there-p (p) (and (peer-connected p) (peer-ready p)))

(defun places-named (n name)
  "The places that name (as read-host-name gives it) leads to: the one with that name, or else all with that alias. Under n's lock."
  (let* ((there (remove-if-not #'peer-there-p (machine-network-peers n))) (own (find name there :key #'peer-name :test #'string=)))
    (if own
        (list own)
        (remove-if-not (lambda (p) (member name (peer-aliases p) :test #'string=)) there))))

(defun named-addresses (n name)
  "The addresses name has on n."
  (sb-thread:with-mutex ((machine-network-lock n)) (mapcar #'peer-address (places-named n name))))

(defun peer-target (p port)
  "What a connection to port of the place p, which may be nil, leads to: a machine, a server of this process, or nothing. Under the lock."
  (cond ((null p) nil)
        ((peer-servers p) (find port (peer-servers p) :key #'network-server-port))
        (t (peer-machine p))))

(defun member-at (n ip port)
  "As peer-target, for the address ip of n."
  (sb-thread:with-mutex ((machine-network-lock n))
    (let ((p (find ip (machine-network-peers n) :key #'peer-address))) (and p (peer-there-p p) (peer-target p port)))))

(defun peer-range-p (net ip)
  "Whether ip is one of the network of machines that net's machine is on, if any, whether or not somebody has it."
  (and (net-peer net) (= (ash ip -17) +peer-range+)))

;;; ---- Carrying a connection to another machine ----

(defun carry-to-machine (s served v tell)
  "Carry a connection of the guest's, whose stream is s, over the vsock connection v to another machine, until both ways have ended.
   tell is called once that goes on. Whether all got through that either side had to say."
  (let ((failed nil)                    ; something did not
        (gone nil)                      ; the guest takes nothing more
        (sent nil)                      ; and the other machine gets nothing more
        (ended nil) (out nil))
    (labels ((settle () (sb-thread:barrier (:memory)) (when (and gone sent) (vsock-reset v)))
             (over (complete)
               ;; The threads may sleep at the other machine's side, and would not hear that the pair is closed
               (setf gone t)
               (cond (complete          ; what the guest sent is in the pair, and still to be passed on
                      (vsock-set-deadline v :write (+ (now-seconds) +stuck-timeout+))
                      (settle))
                     (t (setf failed t) (vsock-reset v))))
             (send ()
               (handler-case
                   (loop with buf = (make-octets +read-size+)
                         for n = (octet-source-read s buf 0 +read-size+)
                         until (zerop n) do (vsock-write v buf :end n)
                         finally (vsock-close-write v))
                 (connection-closed () (setf failed t) (vsock-reset v)) ; the guest's end was none
                 ;; What the other still has to say comes first
                 (serious-condition () (setf failed t)))
               (setf sent t)
               (settle)
               (sb-thread:with-mutex ((vc-lock v)) (vc-wake v))) ; for what waits in receive
             (receive ()
               (loop with buf = (make-octets +read-size+)
                     for n = (vsock-read v buf)
                     until (zerop n)
                     do (unless gone
                          (handler-case (octet-sink-write s buf 0 n)
                            ;; Read on all the same: a server that cannot write may not read, either
                            (connection-closed () (setf gone t) (settle)))))
               (when (vc-torn v) (lerror "linux: the other machine has ended"))
               (unless gone (guest-connection-close-write s))
               ;; The other way goes on, unless the other machine ends: a guest that is silent would not notice
               (sb-thread:with-mutex ((vc-lock v))
                 (loop until (or sent (vc-send-done v) (vc-err v)) do (vc-wait v))
                 (unless (or sent (vc-send-done v)) (lerror "linux: the other machine has ended")))
               (setf ended t)))
      (unwind-protect
           (handler-case
               (progn
                 (setf out (spawn #'send)
                       (served-gone served) #'over)
                 (sb-thread:barrier (:memory))
                 (when (served-over served) (over (eq (served-over served) :complete)))
                 (funcall tell)
                 (receive))
             (error ()))
        ;; The other thread has to end before s's socket is closed, as another one could get the number
        (unless ended
          (setf failed t)
          (ignore-errors (close s :abort t)) ; ends its read
          (vsock-reset v))                   ; and its write
        (when out (join out))))
    (not (or failed gone))))

(defun link-to-peer (net l)
  "Connect to the fellow machine, or the server of this process, at the address the guest wants to, or refuse. The rules have no say in it."
  (let* ((c (link-tcp l)) (x (member-at (peer-network (net-peer net)) (tcp-ip c) (tcp-port c))))
    (cond ((null x) (link-abort net l))
          ((network-server-p x) (link-connect net l x))
          (t (link-to-machine net l x)))))

(defun link-to-machine (net l m)
  (let* ((c (link-tcp l)) (port (tcp-port c)) (told nil)
         (served (make-served :tell (lambda () (net-post net (lambda () (link-served-failed net l)))))))
    (flet ((tell (connected)
             (unless (shiftf told t) (net-post net (lambda () (link-dialed net l connected)))))
           (dial () (ignore-errors (machine-dial m "tcp" (format nil "127.0.0.1:~d" port) :timeout +connect-timeout+))))
      (cond ;; Also of guests that have given up; this one sends its SYN again
            ((>= (net-carrying net) +max-connections+) (tcp-forget c))
            (t (setf (link-served l) served
                     (link-fd l) (serve-connection
                                  net (lambda (s)
                                        ;; Nobody else has the connection to the other machine: it would be left if this network stopped
                                        (let ((conn nil) (through nil))
                                          (unwind-protect
                                               (when (setf conn (dial))
                                                 (setf through (carry-to-machine s served (guest-connection-conn conn) (lambda () (tell t)))))
                                            (tell nil)
                                            (when conn (ignore-errors (close conn :abort (not through))))
                                            (unless through (ignore-errors (close s :abort t))))))
                                  served (format nil "~a:~d" (ipv4-string (tcp-ip c)) port) :to-machine t))
               (if (link-fd l)
                   (setf (link-state l) :dialing (link-deadline l) (+ (net-now net) +connect-timeout+))
                   (link-abort net l)))))))

(defun link-dialed (net l connected)
  "The other machine has taken l's connection, or not."
  (guarding (net l)
    (when (eq (link-state l) :dialing)  ; the guest may have given up
      (if connected (link-connected net l) (link-abort net l)))))

;;; ---- Servers of this process, and connections from it ----

(defun server-address (s) (format nil "~a:~d" (peer-host-name (network-server-peer s)) (network-server-port s)))

(defun server-failure-counter (s) (lambda () (sb-ext:atomic-incf (network-server-failures s))))

(defmethod print-object ((s network-server) stream)
  (print-unreadable-object (s stream :type t :identity t) (write-string (server-address s) stream)))

(defun split-member-address (address)
  "The name and port of \"name:port\"."
  (let* ((colon (and (stringp address) (position #\: address :from-end t))) (port (and colon (read-decimal (subseq address (1+ colon)) 65535))))
    (unless (and port (plusp port)) (lerror "linux: ~a is no name and port on a network, as in \"api:8080\"" (short-text address)))
    (values (subseq address 0 colon) port)))

(defun machine-network-serve (n address function)
  "Make function a server on the network n, at address (\"name:port\"): its machines find the name as they do a machine's, and each
   of their TCP connections to that port is served by a call of function, on a thread of its own. So is each of this process's
   (machine-network-dial). function, or the function it names, gets a stream for bytes and characters; once it returns, that is closed.
   guest-connection-from tells the machine that connected. All else about it is as for a function that make-network's connect returns,
   the limit of 128 at a time for a machine too, which both share. The network's rules are not asked.

   Several ports may share a name, which a machine cannot have at the same time. Returns a network-server: network-server-close takes
   it off the network, and nothing else does; keep it."
  (check-type n machine-network)
  (multiple-value-bind (host-name port) (split-member-address address)
    (let ((name (read-own-name host-name)))
      (unless (or (functionp function) (names-function-p function)) (lerror "linux: ~a is no function that could serve ~a" (short-text function) address))
      (sb-thread:with-mutex ((machine-network-lock n))
        (let* ((there (named-own n name))
               (p (or there (make-peer :network n :host-name host-name :name name :ready t)))
               (s (make-network-server :peer p :port port :function function)))
          (when (and there (null (peer-servers there))) (lerror "linux: ~a is the name of a machine of the network" name))
          (when (peer-target there port) (lerror "linux: the network has a server at ~a:~d already" name port))
          ;; One assignment makes it known: a place without servers would be a machine's
          (cond (there (push s (peer-servers there)))
                (t (setf (peer-servers p) (list s))
                   (take-place n p)))
          s)))))

(defun network-server-close (s)
  "Take the server s off its network: connections to it are refused from now on, and its port, and the name with its last server, are
   free. Calls of its function that were begun go on. Any number of times."
  (let* ((p (network-server-peer s)) (n (peer-network p)))
    (sb-thread:with-mutex ((machine-network-lock n))
      (if (equal (peer-servers p) (list s))
          (setf (machine-network-peers n) (remove p (machine-network-peers n)))
          (setf (peer-servers p) (remove s (peer-servers p))))))
  nil)

(defun machine-network-dial (n network address &key timeout)
  "Connect this process to a member of the network of machines n, at address (\"name:port\"): a stream to read and write, to be closed
   when done, or nothing else ends it. To have a server of this process do all it was asked, read to the end first: closing makes its
   next write fail, and is itself an error (connection-closed) if what was written did not all get there. name is a machine's or server's own, or else an alias, which leads to the first of its machines.
   A machine is reached at that port of its loopback interface, as its fellow machines reach it, and as machine-dial does, whose
   result, failures and timeout these are; network is \"tcp\" for a stream, or \"udp\" for datagrams (datagram-send, datagram-receive).
   To a server of this process (machine-network-serve) there is only \"tcp\", and nothing to wait for."
  (check-type n machine-network)
  (unless (member network '("tcp" "udp") :test #'equal) (lerror "linux: a network of machines carries \"tcp\" and \"udp\", not ~a" (short-text network)))
  (multiple-value-bind (name port) (split-member-address address)
    (let* ((name (read-peer-name name "name" 253)) (found nil)
           (x (sb-thread:with-mutex ((machine-network-lock n))
                (let ((p (first (places-named n name)))) (setf found p) (peer-target p port)))))
      (cond ((null found) (lerror "linux: the network has no member named ~a" name))
            ((typep x 'machine) (machine-dial x network (format nil "127.0.0.1:~d" port) :timeout timeout))
            ((string= network "udp") (lerror "linux: ~a is a server of this process, which takes tcp alone" name))
            ((null x) (lerror "linux: no server of the network listens at ~a" address))
            (t (dial-function (network-server-function x) (server-address x) (server-failure-counter x)))))))
