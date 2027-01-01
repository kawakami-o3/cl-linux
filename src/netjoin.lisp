;;;; Networks of machines (go-linux's Network): machines of this process that find each other by name. To a guest, a fellow
;;;; machine is a name with an address, and a TCP connection to that arrives at the same port of the other's loopback interface.
;;;;
;;;; The guest's side of such a connection is as any other's (netsock.lisp), with one of a pair of sockets for the remote. At the
;;;; pair's other end is what carries it to the other machine, over machine-dial (connect.lisp), on threads of the pool.
(in-package :cl-linux)

(defconstant +peer-range+ (ash #xc6120000 -17)
  "198.18.0.0/15, without the bits that tell its addresses apart: set aside for tests of networks, and no host's of the Internet (RFC 2544)")

(defstruct (machine-network (:constructor make-machine-network ()) (:copier nil))
  "A network of machines: those that new-machine's join names it for reach each other by their names, on every TCP port. A machine
   leaves it when it is closed."
  (lock (sb-thread:make-mutex :name "machine network"))
  (peers nil)                           ; in the order they joined, which is that of their addresses
  (assigned 0))                         ; addresses given out: none is used again, as somebody may still have it

(defstruct (peer (:copier nil))
  "A machine's place on a network."
  (network nil :read-only t)
  (host-name nil :read-only t)          ; as the user wrote it
  (name nil :read-only t) (aliases nil :read-only t) ; as read-host-name gives them
  (address nil)
  (machine nil)
  (ready nil)                           ; whether it may be found: not before it has started
  (connected t))

(defmethod print-object ((n machine-network) stream)
  (print-unreadable-object (n stream :type t :identity t)
    (format stream "~{~a~^ ~}" (mapcar #'peer-name (sb-thread:with-mutex ((machine-network-lock n)) (copy-list (machine-network-peers n)))))))

;;; ---- Joining and leaving ----

(defun read-peer-name (x what most)
  "The name x as names are compared. An error if it cannot be one of a machine on a network."
  (or (and (stringp x) (<= 1 (length x) most) (char/= (char x (1- (length x))) #\.) (read-host-name x))
      (lerror "linux: ~a cannot be a machine's ~a on a network: it has letters, digits, -, _ and ., ~d at most, and a guest has to be able to look it up (the part after the last dot is no number)"
              (short-text x) what most)))

(defun read-join (join name aliases disconnected)
  "The place that new-machine's arguments ask for, which is not taken yet; nil if none."
  (cond (join
         (unless (machine-network-p join) (lerror "linux: join is a network of machines (make-machine-network), not ~a" (short-text join)))
         (unless (proper-list-p aliases) (lerror "linux: aliases is a list of names, not ~a" (short-text aliases)))
         ;; A host name of Linux has 64 octets at most; and no program is to take it for an option
         (let ((read (read-peer-name name "name" 63)))
           (unless (alphanumericp (char read 0)) (lerror "linux: ~s cannot be a machine's name on a network: it begins with a letter or a digit" name))
           (make-peer :network join :host-name name :name read :aliases (mapcar (lambda (a) (read-peer-name a "alias" 253)) aliases)
                      :connected (not disconnected))))
        ((or name aliases disconnected) (lerror "linux: name, aliases and disconnected are a machine's on a network of machines: they need join"))))

(defun peer-join (p)
  "Take p's place. An error if its name is taken."
  (let ((n (peer-network p)))
    (sb-thread:with-mutex ((machine-network-lock n))
      (when (find (peer-name p) (machine-network-peers n) :key #'peer-name :test #'string=)
        (lerror "linux: the network has a machine named ~a already" (peer-name p)))
      (when (>= (machine-network-assigned n) (1- (ash 1 17))) (lerror "linux: the network has given out all of its addresses"))
      (setf (peer-address p) (logior (ash +peer-range+ 17) (incf (machine-network-assigned n)))
            (machine-network-peers n) (append (machine-network-peers n) (list p)))))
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

(defun named-addresses (n name)
  "The addresses name (as read-host-name gives it) has on n: of the machine with that name, or else of all with that alias."
  (sb-thread:with-mutex ((machine-network-lock n))
    (let* ((there (remove-if-not #'peer-there-p (machine-network-peers n))) (own (find name there :key #'peer-name :test #'string=)))
      (if own
          (list (peer-address own))
          (loop for p in there when (member name (peer-aliases p) :test #'string=) collect (peer-address p))))))

(defun machine-at (n ip)
  "The machine at address ip of n, nil if there is none."
  (sb-thread:with-mutex ((machine-network-lock n))
    (let ((p (find ip (machine-network-peers n) :key #'peer-address))) (and p (peer-there-p p) (peer-machine p)))))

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
               (settle))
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

(defun link-to-machine (net l)
  "Connect to the fellow machine at the address the guest wants to, or refuse. The rules have no say in it."
  (let* ((c (link-tcp l)) (port (tcp-port c)) (m (machine-at (peer-network (net-peer net)) (tcp-ip c))) (told nil)
         (served (make-served :tell (lambda () (net-post net (lambda () (link-served-failed net l)))))))
    (flet ((tell (connected)
             (unless (shiftf told t) (net-post net (lambda () (link-dialed net l connected)))))
           (dial () (ignore-errors (machine-dial m "tcp" (format nil "127.0.0.1:~d" port) :timeout +connect-timeout+))))
      (cond ((null m) (link-abort net l))
            ;; Also of guests that have given up; this one sends its SYN again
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
                                  served (format nil "~a:~d" (ipv4-string (tcp-ip c)) port) t))
               (if (link-fd l)
                   (setf (link-state l) :dialing (link-deadline l) (+ (net-now net) +connect-timeout+))
                   (link-abort net l)))))))

(defun link-dialed (net l connected)
  "The other machine has taken l's connection, or not."
  (guarding (net l)
    (when (eq (link-state l) :dialing)  ; the guest may have given up
      (if connected (link-connected net l) (link-abort net l)))))
