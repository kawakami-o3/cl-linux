;;;; Where a machine's guest may connect to (go-linux's internal/netrule, and the part of internal/egress that remembers
;;;; names). dns.lisp asks about names, netsock.lisp about connections.
;;;;
;;;; A network says it with two rules, each a list of patterns or a predicate in Lisp: allow, and private, which an address of
;;;; an internal network needs besides. They are asked twice: when the guest looks a name up, and when it connects to an
;;;; address, which comes with the names the guest got it for. A name permits the addresses the guest was given for it, by the
;;;; host's resolver or a table of the user's (hosts), so it cannot mean one address when it is judged and another when it is used.
;;;;
;;;; What cannot be read is an error, never a rule that matches nothing, or all. Only ASCII is looked at, a character at a time:
;;;; parse-integer takes "+1" and " 1", and digit-char-p and alphanumericp know the digits and letters of other scripts.
(in-package :cl-linux)

;;; ---- Reading names and addresses ----

(defun ends-with-p (s end) (let ((n (- (length s) (length end)))) (and (>= n 0) (string= s end :start1 n))))
(defun starts-with-p (s start) (and (>= (length s) (length start)) (string= s start :end1 (length start))))
(defun ascii-digits-p (s) (and (plusp (length s)) (every (lambda (c) (char<= #\0 c #\9)) s)))

(defun read-decimal (s max)
  "The number s is in decimal, from 0 to max, without zeros in front; nil if it is not one."
  (when (and (ascii-digits-p s) (<= (length s) 5) (or (= (length s) 1) (char/= (char s 0) #\0)))
    (let ((n (parse-integer s))) (and (<= n max) n))))

(defun split-at (char s)
  "The parts of s between chars: one more than there are of those."
  (loop with start = 0
        for p = (position char s :start start)
        collect (subseq s start p)
        while p do (setf start (1+ p))))

(defun read-ipv4 (s)
  "The address s is (\"203.0.113.7\") as an integer; nil if it is not one."
  (let ((parts (mapcar (lambda (p) (read-decimal p 255)) (split-at #\. s))))
    (when (and (= (length parts) 4) (notany #'null parts))
      (reduce (lambda (a b) (+ (* 256 a) b)) parts))))

(defun ipv4-string (ip)
  (format nil "~d.~d.~d.~d" (ldb (byte 8 24) ip) (ldb (byte 8 16) ip) (ldb (byte 8 8) ip) (ldb (byte 8 0) ip)))

(defun read-host-name (s)
  "The host name s is, in lower case and without the dot that may end it; nil if it is not one. A name whose last label is a
   number (0x7f too), or begins with a -, is none: it would be an address, or a mistake in one."
  (let* ((n (length s))
         (s (string-downcase (if (and (plusp n) (char= (char s (1- n)) #\.)) (subseq s 0 (1- n)) s)))
         (labels (split-at #\. s)))
    (when (and (<= (length s) 253)
               (every (lambda (l)
                        (and (<= 1 (length l) 63)
                             (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (char= c #\-) (char= c #\_))) l)))
                      labels)
               (let ((last (car (last labels)))) (not (or (ascii-digits-p last) (char= (char last 0) #\-) (starts-with-p last "0x")))))
      (coerce s 'simple-base-string))))  ; a fresh one, of a byte a character: many are remembered

;;; ---- Destinations ----

(defun short-text (x)
  "x as a message shows it: what the user passed may be long, or circular."
  (let ((*print-circle* t) (*print-length* 10) (*print-level* 4)) (prin1-to-string x)))

(defun proper-list-p (x) (and (listp x) (ignore-errors (list-length x)) t))

(defstruct (destination (:constructor %make-destination (protocol name-list ip port)) (:copier nil))
  "Where the guest wants to go. When it looks a name up, that name, and nothing else. When it connects: the protocol, address
   and port, and the names it got the address for, if any."
  (protocol nil :read-only t)           ; :tcp or :udp
  (name-list nil :read-only t)          ; as read-host-name gives them
  (ip nil :read-only t)                 ; an integer
  (port nil :read-only t))

(defmethod print-object ((d destination) stream)
  (print-unreadable-object (d stream :type t)
    (format stream "~{~a~^ ~}~@[ ~a~]" (destination-name-list d) (connection-string d))))

(defun connection-string (d)
  "As in \"tcp 203.0.113.7:443\"; nil when a name is looked up."
  (and (destination-ip d) (format nil "~(~a~) ~a:~d" (destination-protocol d) (destination-address d) (destination-port d))))

(defun destination-names (d)
  "The names: in lower case, without a dot at the end."
  (mapcar #'copy-seq (destination-name-list d)))

(defun destination-address (d)
  "The address, as in \"203.0.113.7\"; nil when a name is looked up."
  (and (destination-ip d) (ipv4-string (destination-ip d))))

(defun make-destination (&key protocol names address port)
  "A destination, as a predicate is given it: a lookup, of names' one name, or a connection, with a protocol (:tcp or :udp), an
   address (a string, or an integer) and a port. Anything else is an error: a connection
   without its address would be judged as a lookup is, that is without a look at the address."
  (unless (proper-list-p names) (lerror "linux: network: names is a list of host names, not ~a" (short-text names)))
  (let ((list (mapcar (lambda (name)
                        (or (and (stringp name) (read-host-name name)) (lerror "linux: network: ~s is not a host name" name)))
                      names)))
    (cond ((and (null protocol) (null address) (null port))
           (unless (= (length list) 1) (lerror "linux: network: a lookup is of one name, not ~d" (length list)))
           (%make-destination nil list nil nil))
          (t
           (unless (member protocol '(:tcp :udp)) (lerror "linux: network: ~s is not a protocol (:tcp or :udp)" protocol))
           (unless (typep port '(unsigned-byte 16)) (lerror "linux: network: ~s is not a port" port))
           (%make-destination protocol list
                              (or (typecase address (string (read-ipv4 address)) ((unsigned-byte 32) address))
                                  (lerror "linux: network: ~s is not an IPv4 address" address))
                              port)))))

;;; ---- Patterns ----
;;; Read: :any, (:address first last), (:name name), (:below ".example.com") or (:any-end "example."), or one of those for one
;;; port: (:port port pattern)

(defun bad-pattern (s why) (lerror "linux: network: ~s is not a pattern: ~a" s why))

(defun read-pattern (s)
  "A pattern of hosts, and of a port if it ends in one, read."
  (unless (stringp s) (bad-pattern s "it is not a string"))
  (let ((colon (position #\: s)))
    (if colon
        (let ((port (read-decimal (subseq s (1+ colon)) 65535)))
          (unless (and port (plusp port))
            (bad-pattern s "after a : comes a port, from 1 to 65535, and nothing else (no http://, and no IPv6)"))
          (list :port port (read-host-pattern (subseq s 0 colon) s)))
        (read-host-pattern s s))))

(defun read-host-pattern (s whole)
  "The pattern of hosts s, a part of the pattern whole."
  (flet ((bad-pattern (part why) (declare (ignore part)) (bad-pattern whole why))
         (name (part)
           (or (read-host-name part)
               (bad-pattern whole (cond ((find #\* s) "a * stands for all of the first labels, or for the last one: *.example.com, example.*, or * alone")
                                    (t "neither a host name nor an IPv4 address"))))))
    (let ((slash (position #\/ s)))
      (cond ((string= s "*") :any)
            (slash
             (let ((ip (read-ipv4 (subseq s 0 slash))) (bits (read-decimal (subseq s (1+ slash)) 32)))
               (unless (and ip bits) (bad-pattern s "a / is for a range of addresses, as in 203.0.113.0/24"))
               (let ((rest (1- (ash 1 (- 32 bits)))))
                 (unless (zerop (logand ip rest))
                   (bad-pattern s (format nil "the range that holds this address is ~a/~d" (ipv4-string (logandc2 ip rest)) bits)))
                 (list :address ip (+ ip rest)))))
            ((read-ipv4 s) (list :address (read-ipv4 s) (read-ipv4 s)))
            ((starts-with-p s "*.") (list :below (concatenate 'string "." (name (subseq s 2)))))
            ((ends-with-p s ".*")
             (let ((stem (subseq s 0 (- (length s) 2))))
               ;; read-host-name lets a dot end a name: here it would be an empty label
               (when (ends-with-p stem ".") (bad-pattern s "it has an empty label"))
               (list :any-end (concatenate 'string (name stem) "."))))
            (t (list :name (name s)))))))

(defun pattern-matches-p (pattern d)
  "Whether a pattern that was read matches one of d's names, or its address; and its port, if it says one."
  (if (eq pattern :any)
      t
      (destructuring-bind (kind a &optional b) pattern
        (case kind
          (:address (and (destination-ip d) (<= a (destination-ip d) b)))
          ;; Without a look at the port when a name is looked up: it is not known yet, and is judged when the guest connects
          (:port (and (or (null (destination-port d)) (= (destination-port d) a)) (pattern-matches-p b d)))
          (t
            (some (lambda (name)
                    (ecase kind
                      (:name (string= name a))
                      (:below (ends-with-p name a))
                      (:any-end (and (starts-with-p name a) (not (find #\. name :start (length a)))))))
                  (destination-name-list d)))))))

(defun destination-matches-p (d &rest patterns)
  "Whether one of the patterns matches one of d's names, or its address: example.com, *.example.com (all below it, not itself),
   example.* (any one last label), 203.0.113.7, 203.0.113.0/24, or * (anything). Each may end in a port, as in
   example.com:443: it matches that port alone, over TCP and UDP, and any lookup of the name. For use in a predicate."
  (some (lambda (p) (pattern-matches-p p d)) (mapcar #'read-pattern patterns))) ; all are read, so that a bad one is an error

;;; ---- Rules ----

(defstruct (network (:constructor %make-network (allow private &optional connect hosts)) (:copier nil))
  "What a guest may reach: two rules, each nil (nothing), t (anything), a list of patterns that were read, or a predicate."
  (allow nil :read-only t)
  (private nil :read-only t)
  (connect nil :read-only t)            ; a function that says where to instead (network-target)
  (hosts nil :read-only t)              ; nil, or a table: name (as read-host-name gives it) -> addresses (integers)
  ;; Failures of each of these, and of the functions connect returned, over all machines
  (failures 0 :type sb-ext:word)
  (connect-failures 0 :type sb-ext:word)
  (serve-failures 0 :type sb-ext:word))

(defun ip-range (pattern) (rest (read-pattern pattern)))
(defun in-ranges-p (ip ranges) (loop for (first last) in ranges thereis (<= first ip last)))

(defparameter *private-ranges*
  (mapcar #'ip-range '("10.0.0.0/8" "100.64.0.0/10" ; internal in many clouds
                       "169.254.0.0/16"             ; link-local; clouds serve credentials there
                       "172.16.0.0/12" "192.0.0.0/24" "192.168.0.0/16"
                       "198.18.0.0/15"))            ; for tests of networks; some proxies hand these out
  "What needs private's permission, besides the host's own addresses.")

(defparameter *unreachable-ranges* (mapcar #'ip-range '("0.0.0.0/8" "10.0.2.0/24" "127.0.0.0/8" "224.0.0.0/3"))
  "What remote-ip-p says no to, whatever the rules say.")

(defun pattern-within-p (pattern ranges)
  "Whether a pattern that was read is of addresses that are all in one of ranges."
  (case (if (consp pattern) (first pattern))
    (:port (pattern-within-p (third pattern) ranges))
    (:address (loop for (first last) in ranges thereis (<= first (second pattern) (third pattern) last)))))

(defun refuse-within (patterns ranges why)
  "An error if one of patterns, strings, can only match addresses in ranges."
  (when (consp patterns)
    (let ((p (find-if (lambda (p) (pattern-within-p (read-pattern p) ranges)) patterns)))
      (when p (lerror "linux: network: ~s would permit nothing: ~a" p why)))))

(defun patterns-meet-p (a b)
  "Whether patterns that were read, of which a is of addresses, can match the same connection. Any address can have the name of b."
  (flet ((port (p) (when (eq (first p) :port) (second p))) (hosts (p) (if (eq (first p) :port) (third p) p)))
    (let ((a (hosts a)) (pa (port a)) (b (if (consp b) (hosts b) b)) (pb (and (consp b) (port b))))
      (and (or (null pa) (null pb) (= pa pb))
           (or (atom b) (not (eq (first b) :address)) (and (<= (second a) (third b)) (<= (second b) (third a))))))))

(defun names-function-p (x) (and (symbolp x) (fboundp x) (not (macro-function x)) (not (special-operator-p x))))

(defun read-rule (what x)
  (cond ((member x '(nil t)) x)
        ((functionp x) x)
        ;; Called by its name, so that defining it anew counts from the next question on
        ((symbolp x)
         (unless (names-function-p x) (lerror "linux: network: ~(~s~) ~s names no function" what x))
         x)
        ((proper-list-p x) (mapcar #'read-pattern x))
        (t (lerror "linux: network: ~(~s~) is a list of patterns, a predicate, t or nil, not ~a" what (short-text x)))))

;;; ---- Names and addresses the user gives ----

(defconstant +max-names-per-address+ 16 "Names remembered of an address; the one first looked up is forgotten first")
(defconstant +max-addresses-per-name+ 15 "What fits in the answer to a question for the longest name (answer-room)")

(defun ports-permitted (rule d)
  "The ports on which rule may permit d, which has none, not calling a predicate: nil among them is any port."
  (cond ((null rule) '())
        ((consp rule) (loop for p in rule when (pattern-matches-p p d) collect (and (consp p) (eq (first p) :port) (second p))))
        (t '(nil))))

(defun check-host (network name ip)
  "An error if a guest that looks name up could never connect to ip, which hosts gives it."
  (let* ((d (%make-destination nil (list name) ip nil)) (allowed (ports-permitted (network-allow network) d)))
    (flet ((bad (why) (lerror "linux: network: hosts gives ~a the address ~a, which the guest could not reach: ~a" name (ipv4-string ip) why)))
      (unless (remote-ip-p ip)
        (bad "it never reaches the host's loopback, its own network (10.0.2.0/24), 0.0.0.0/8 or multicast"))
      (when (in-ranges-p ip *private-ranges*)
        (let ((private (ports-permitted (network-private network) d)))
          (cond ((null private) (bad "private has to permit internal addresses"))
                ((notany (lambda (a) (some (lambda (p) (or (null a) (null p) (= a p))) private)) allowed)
                 (bad "allow and private permit it on different ports"))))))))

(defun read-hosts (hosts)
  "The table of hosts, a list of (name address...); nil if it is empty."
  (unless (and (proper-list-p hosts) (every (lambda (h) (and (consp h) (proper-list-p h))) hosts))
    (lerror "linux: network: hosts is a list of lists of a name and its addresses, not ~a" (short-text hosts)))
  (when hosts
    (let ((table (make-hash-table :test 'equal)) (names (make-hash-table)))
      (loop for (given . addresses) in hosts
            for name = (or (and (stringp given) (read-host-name given))
                           (lerror "linux: network: hosts: ~a is not a host name" (short-text given)))
            for ips = (mapcar (lambda (a) (or (and (stringp a) (read-ipv4 a))
                                              (lerror "linux: network: hosts: ~a, of ~a, is not an IPv4 address" (short-text a) name)))
                              addresses)
            do (when (gethash name table) (lerror "linux: network: hosts has ~a twice: put its addresses in one list" name))
               (unless (<= 1 (length ips) +max-addresses-per-name+)
                 (lerror "linux: network: hosts: ~a has ~d addresses, and needs from 1 to ~d" name (length ips) +max-addresses-per-name+))
               (dolist (ip (remove-duplicates ips))
                 ;; The guest's connections to the address would be refused or not by what it looked up last
                 (when (> (incf (gethash ip names 0)) +max-names-per-address+)
                   (lerror "linux: network: hosts gives more than ~d names the address ~a" +max-names-per-address+ (ipv4-string ip))))
               (setf (gethash name table) ips))
      table)))

(defun make-network (&key allow private connect hosts)
  "What a guest may reach. allow is a list of patterns (destination-matches-p), a predicate of a destination, t for anything, or
   nil for nothing. Addresses of internal networks are refused whatever allow says, unless private, of the same forms, permits
   them too: for all that allow permits, so private t lets whoever answers for a name that is allowed lead the guest to any of
   them. The two are asked apart: a port that is to narrow private's hosts has to be in private. Some addresses are refused
   whatever both say: the guest's own network, loopback, multicast. A pattern of addresses that could permit nothing is an error,
   and so is private or connect alone.
   connect is a function that is called with the destination of each connection the rules permit, and says where it goes: t,
   there; nil, nowhere; an address and port, as in \"127.0.0.1:8080\", there instead, whatever the rules say of that; or, for
   TCP, a function, which is called with a stream to the guest and is the connection's other end until it returns.
   hosts is a list of names with their addresses, as in ((\"db.test\" \"192.0.2.1\")): what the guest is told of these names, which
   the host's resolver is not asked for. It permits nothing: allow, and private, have to permit them, and it is an error if
   they cannot."
  (unless (or (null connect) (functionp connect) (and (not (eq connect t)) (names-function-p connect)))
    (lerror "linux: network: connect is a function of a destination, not ~a" (short-text connect)))
  (let ((network (%make-network (read-rule :allow allow) (read-rule :private private) connect (read-hosts hosts))))
    (when (and private (null allow))
      (lerror "linux: network: private permits nothing by itself: what it names has to be in allow too"))
    (when (and connect (null allow))
      (lerror "linux: network: connect is asked only about what allow permits, which is nothing"))
    (when hosts
      (loop for name being the hash-keys of (network-hosts network) using (hash-value ips)
            do (when (eq (ask-rule (network-allow network) (%make-destination nil (list name) nil nil)) :deny)
                 (lerror "linux: network: hosts has ~a, which allow does not let the guest look up: it has to be in allow too" name))
               (dolist (ip ips) (check-host network name ip))))
    (dolist (rule (list allow private))
      (refuse-within rule *unreachable-ranges* "a guest never reaches the host's loopback, its own network (10.0.2.0/24), 0.0.0.0/8 or multicast"))
    (when (and (consp allow) (consp (network-private network)))
      (loop for p in allow for read in (network-allow network)
            when (and (pattern-within-p read *private-ranges*) (notany (lambda (q) (patterns-meet-p read q)) (network-private network)))
              do (lerror "linux: network: ~s would permit nothing: private has no pattern for these internal addresses and this port" p)))
    (unless private (refuse-within allow *private-ranges* "internal addresses need make-network's private too (cl-linux --allow-private)"))
    network))

(defun as-network (x)
  "The network that x stands for: one of make-network, nil for none, or what its allow takes."
  (if (or (null x) (network-p x)) x (make-network :allow x)))

(defun ask-rule (rule d)
  "What rule says of d without calling a predicate: :allow, :deny or :ask."
  (cond ((null rule) :deny)
        ((eq rule t) :allow)
        ((consp rule) (if (some (lambda (p) (pattern-matches-p p d)) rule) :allow :deny))
        (t :ask)))

(defun rules-for (network d own)
  "The rules that must all permit d, or :never."
  (let ((ip (destination-ip d)))
    (cond ((null ip) (list (network-allow network)))
          ((not (remote-ip-p ip)) :never)
          ((or (in-ranges-p ip *private-ranges*) (member ip own)) (list (network-allow network) (network-private network)))
          (t (list (network-allow network))))))

(defun network-verdict (network d own)
  "Whether the guest may go to d: :allow, :deny, or :ask if it takes a predicate to tell, which this does not call (it may take
   its time). own is a list of the host's own addresses (integers), which count as private: the same for network-permits-p."
  ;; An address of another form would equal none, and the host be reached
  (unless (and (proper-list-p own) (every (lambda (ip) (typep ip '(unsigned-byte 32))) own))
    (lerror "linux: network: the host's addresses are integers, not ~a" (short-text own)))
  (let ((rules (rules-for network d own)))
    (if (eq rules :never)
        :deny
        (let ((said (mapcar (lambda (r) (ask-rule r d)) rules)))
          (cond ((member :deny said) :deny)
                ((member :ask said) :ask)
                (t :allow))))))

(defun network-permits-p (network d &optional (own (host-addresses)))
  "Whether a guest with this network (new-machine's) may go to d, t or nil, calling the predicates if need be: in the caller's
   thread, for as long as they take. own is a list of the host's own addresses, as integers, which count as internal."
  (let ((network (as-network network)))
    (when network
      (ecase (network-verdict network d own)
        (:allow t)
        (:deny nil)
        (:ask (every (lambda (rule) (ecase (ask-rule rule d) (:allow t) (:ask (predicate-permits-p network rule d))))
                     (rules-for network d own)))))))

(defconstant +max-said-failures+ 10 "Failures of a network's predicates that are written to *error-output*: the guest could repeat them")

(defmacro or-nothing (&body body)
  "The value of body, which runs the user's code; nil if that fails in any way or chooses to abort."
  `(handler-case (with-simple-restart (abort "Give up on this.") ,@body)
     (serious-condition () nil)))

(defun plain-text (s)
  "s without what a terminal would obey, and not too long: an error may hold what the guest sent."
  (let ((s (if (> (length s) 2000) (concatenate 'string (subseq s 0 2000) "...") s)))
    (substitute-if #\? (lambda (c) (not (or (graphic-char-p c) (char= c #\Newline)))) s)))

(defun say-line (control &rest args)
  "Write a line to *error-output*, from any thread; nothing if that fails, as when the stream is closed."
  (or-nothing
    (let ((text (plain-text (format nil "cl-linux: ~?" control args))))
      (if *raw-terminal*
          (format *error-output* "~c~%~{~a~c~%~}" #\Return (loop for line in (split-at #\Newline text) collect line collect #\Return))
          (format *error-output* "~&~a~%" text))
      (finish-output *error-output*))))

(defun failure-text (e)
  "What condition e says. A stack or heap that is exhausted has no room to say it."
  (or (unless (typep e 'storage-condition)
        (or-nothing (let ((*print-circle* t) (*print-length* 10) (*print-level* 4)) (princ-to-string e))))
      (prin1-to-string (type-of e))))

(defun say-failure (before control &rest args)
  "Write of a failure in the user's code, unless many were before, whose number that is: the guest could repeat it."
  (when (< before +max-said-failures+)
    (say-line "network: ~?~@[ (further failures are not shown)~]" control args (= (1+ before) +max-said-failures+))))

(defmacro ask-user ((d what count) &body body) `(call-user ,d ,what (lambda () ,@body) (lambda () (sb-ext:atomic-incf ,count))))

(defun call-user (d what f count)
  "The value of f, which asks the user's function what about d: a failure in it, which count counts, or a choice of its abort
   restart, is a no."
  (let ((failure nil))
    (or (block ask
          ;; The text is made before the stack is unwound: what the condition holds may live there
          (handler-bind ((serious-condition (lambda (e) (setf failure (failure-text e)) (return-from ask nil))))
            (with-simple-restart (abort "Refuse the guest this destination.") (funcall f))))
        (when failure
          (say-failure (funcall count) "refused ~a, as ~a failed: ~a" (or (connection-string d) (first (destination-name-list d))) what failure)
          nil))))

(defun predicate-permits-p (network f d) (and (ask-user (d "the predicate" (network-failures network)) (funcall f d)) t))

;;; ---- Where a permitted connection goes ----

(defun read-target (x d)
  "What the user's connect function said of d: t, nil, an address and port as a cons, or a function."
  (cond ((member x '(t nil)) x)
        ((stringp x)
         (let* ((colon (position #\: x)) (ip (read-ipv4 (subseq x 0 colon))) (port (and colon (read-decimal (subseq x (1+ colon)) 65535))))
           (unless (and ip port (plusp port)) (lerror "~s is not an IPv4 address and port, as in \"127.0.0.1:8080\"" x))
           ;; 0.0.0.0 would be this host, without saying so
           (when (or (< ip (ash 1 24)) (>= (ash ip -28) 14)) (lerror "~s is no address of one host" x))
           (cons ip port)))
        ((or (functionp x) (names-function-p x))
         (unless (eq (destination-protocol d) :tcp) (lerror "a function can be the other end of a TCP connection only"))
         x)
        (t (lerror "it returned ~a, which is not t, nil, an address and port, or a function" (short-text x)))))

(defun network-target (network d)
  "Where the connection d goes, which the rules permit (read-target's): in the caller's thread, for as long as that takes."
  (let ((f (network-connect network)))
    (or (null f) (ask-user (d "the connect function" (network-connect-failures network)) (read-target (funcall f d) d)))))

;;; ---- The names the guest got its addresses for ----

(defconstant +max-resolved+ 4096
  "Addresses whose names are remembered; the one first resolved the longest ago is forgotten first, and the guest has to look its
   name up again to reach it")

(defstruct (resolved (:copier nil))
  "One machine's; for one thread."
  (names (make-hash-table))             ; address (an integer) -> names, the one first resolved last
  (order nil) (tail nil))               ; the addresses, oldest first

(defun remember-address (r ip name)
  "The guest was given address ip (an integer) for name (as read-host-name gives it)."
  (let ((table (resolved-names r)))
    (multiple-value-bind (names known) (gethash ip table)
      (unless (member name names :test #'string=)
        (unless known
          (when (>= (hash-table-count table) +max-resolved+)
            (remhash (pop (resolved-order r)) table))
          (let ((cell (list ip)))
            (if (resolved-order r) (setf (cdr (resolved-tail r)) cell) (setf (resolved-order r) cell))
            (setf (resolved-tail r) cell)))
        (setf (gethash ip table)
              (cons name (if (>= (length names) +max-names-per-address+) (butlast names) names)))))))

(defun address-names (r ip)
  "The names the guest was given address ip for."
  (copy-list (gethash ip (resolved-names r))))
