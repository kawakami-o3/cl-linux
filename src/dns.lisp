;;;; The DNS server the guest sees at 10.0.2.3 (and .2): it answers questions for the IPv4 addresses of a name, with what the
;;;; host's resolver says, or the network's own table (make-network's hosts), if the network's rules allow the name (go-linux's
;;;; netstack dnsQuery and egress Lookup). A name they do not allow does not exist for the guest, and is not asked of the host.
;;;; The names of fellow machines (netjoin.lisp) come before all that.
;;;; All here runs on the network's thread, except what it gives to net-ask-pool.
(in-package :cl-linux)

(defconstant +lookup-timeout+ 10 "Seconds until the guest hears that its question failed")
(defconstant +max-resolving+ 16 "Names asked of the host's resolver at once. A question beyond is dropped: the guest asks again")
(defconstant +max-asking+ 8 "Names the user's predicate is asked about at once; beyond, the same")
(defconstant +max-questions+ 32 "Questions that wait for one name")
(defconstant +max-dns-answer+ 512 "The longest answer to a question without EDNS: some resolvers cut what is longer")

(defconstant +dns-server-failure+ 2)
(defconstant +dns-no-such-name+ 3)

(defstruct question
  octets                                ; the guest's message, up to the end of its question
  from from-port to
  deadline)

(defstruct lookup
  "A name that is being judged or resolved, once for all who ask: a guest that waits asks again every few seconds."
  name (questions nil))

;;; ---- Messages ----

(defun read-question (f start end)
  "Read the DNS query in f's bytes start..end. Its name (as read-host-name gives it; nil if it is no host name), type, class and
   the index of its question's end; nothing if it is to be dropped."
  (when (and (>= (- end start) 12)
             (zerop (logand (aref f (+ start 2)) #x80)) ; not an answer
             (= (be16 f (+ start 4)) 1))                ; one question
    (let ((i (+ start 12)) (labels nil))
      (loop (when (>= i end) (return-from read-question nil))
            (let ((n (aref f i)))
              (when (zerop n) (return))
              ;; Above 63: a pointer to another name
              (when (or (> n 63) (> (+ i 1 n) end)) (return-from read-question nil))
              ;; Longer than a name can be: a frame holds one of 64 KB, which would take milliseconds to put together
              (when (> (+ i 1 n 1 (- start) -12) 255) (return-from read-question nil))
              (push (map 'string #'code-char (subseq f (1+ i) (+ i 1 n))) labels)
              (incf i (1+ n))))
      (when (<= (+ i 5) end)
        (values (and labels
                     (notany (lambda (l) (find #\. l)) labels) ; a label may hold a dot, and would be read as two
                     (read-host-name (format nil "~{~a~^.~}" (reverse labels))))
                (be16 f (+ i 1)) (be16 f (+ i 3)) (+ i 5))))))

(defun answer-room (q) "How many addresses fit in the answer to q." (max 0 (floor (- +max-dns-answer+ (length (question-octets q))) 16)))

(defun answer-frames (net q code &optional addresses)
  "The frame that answers q with addresses (integers), or with an error code and none."
  (let* ((n (length (question-octets q)))
         (r (make-octets (+ n (* 16 (length addresses))))))
    (replace r (question-octets q))
    (setf (aref r 2) (logior #x80 (logand (aref r 2) 1)) ; an answer; recursion desired as asked
          (aref r 3) (logior #x80 code)                  ; recursion available
          (be16 r 6) (length addresses)
          (be32 r 8) 0)                                  ; nothing further
    (loop for ip in addresses
          for i from n by 16
          do (setf (be16 r i) #xc00c    ; the question's name
                   (be16 r (+ i 2)) 1 (be16 r (+ i 4)) 1 ; an address
                   (be32 r (+ i 6)) 60                   ; seconds it holds
                   (be16 r (+ i 10)) 4
                   (be32 r (+ i 12)) ip))
    (udp-frames net (net-mac net) (question-to q) 53 (question-from q) (question-from-port q) r)))

;;; ---- Lookups ----

(defun handle-dns (net f start end from from-port to)
  "Take the guest's DNS message in f's bytes start..end; the frames that answer it at once."
  (multiple-value-bind (name type class question-end) (read-question f start end)
    (when question-end
      (let ((peers (and name (net-peer net) (named-addresses (peer-network (net-peer net)) name)))
            (q (make-question :octets (subseq f start question-end) :from from :from-port from-port :to to
                              :deadline (+ (now-seconds) +lookup-timeout+))))
        (cond ((not (and (= type 1) (= class 1))) (answer-frames net q 0)) ; no records of other types
              ((null name) (answer-frames net q +dns-no-such-name+))
              (peers (answer-frames net q 0 (subseq peers 0 (min (length peers) (answer-room q)))))
              ((gethash name (net-lookups net)) (add-question (gethash name (net-lookups net)) q))
              (t (let ((d (make-destination :names (list name))) (l (make-lookup :name name :questions (list q))))
                   (ecase (network-verdict (net-rules net) d nil)
                     (:deny (answer-frames net q +dns-no-such-name+))
                     (:allow (resolve-name net l))
                     (:ask (ask-for-name net l d))))))))))

(defun add-question (l q)
  (let ((waiting (lookup-questions l)))
    (unless (or (>= (length waiting) +max-questions+)
                (find-if (lambda (w) (and (= (question-from-port w) (question-from-port q))
                                          (= (question-from w) (question-from q)) (= (question-to w) (question-to q))
                                          (= (be16 (question-octets w) 0) (be16 (question-octets q) 0))))
                         waiting))
      (setf (lookup-questions l) (append waiting (list q)))))
  nil)

(defun forget-lookup (net l) (remhash (lookup-name l) (net-lookups net)) nil)

(defun finish-lookup (net l code &optional addresses)
  "Answer all who wait for l."
  (forget-lookup net l)
  (when (lookup-questions l)
    ;; The questions are the same but for their numbers, and the case of their letters
    (let ((given (subseq addresses 0 (min (length addresses) (answer-room (first (lookup-questions l)))))))
      ;; Before the guest hears of them, and only what it hears of
      (dolist (ip given) (remember-address (net-resolved net) ip (lookup-name l)))
      (dolist (q (lookup-questions l)) (net-deliver net (answer-frames net q code given)))))
  nil)

(defun ask-for-name (net l d)
  "Ask the user's predicate about l's name, and go on if it permits it."
  (when (< (net-asking net) +max-asking+)
    (setf (gethash (lookup-name l) (net-lookups net)) l)
    (incf (net-asking net))
    (net-ask-pool net (lambda () (network-permits-p (net-rules net) d nil))
                  (lambda (yes failed)
                    (decf (net-asking net))
                    (cond (failed (finish-lookup net l +dns-server-failure+)) ; it was not answered
                          ((not yes) (finish-lookup net l +dns-no-such-name+))
                          ((lookup-questions l) (resolve-name net l))
                          (t (forget-lookup net l)))))))

(defun given-addresses (net name)
  "The addresses the network's user gave name, nil if none."
  (let ((hosts (network-hosts (net-rules net)))) (and hosts (gethash name hosts))))

(defun resolve-name (net l)
  "Answer with the addresses of l's name, which the rules allow: those the network's user gave it, or else the host's resolver's.
   If too many are asked for, l is dropped."
  (cond ((given-addresses net (lookup-name l)) (finish-lookup net l 0 (given-addresses net (lookup-name l))))
        ((>= (net-resolving net) +max-resolving+) (forget-lookup net l))
        (t (setf (gethash (lookup-name l) (net-lookups net)) l)
           (incf (net-resolving net))
           (net-ask-pool net (let ((resolve (net-resolve net))) (lambda () (funcall resolve (lookup-name l))))
                         (lambda (addresses failed)
                           (decf (net-resolving net))
                           (cond (failed (finish-lookup net l +dns-server-failure+))
                                 ((null addresses) (finish-lookup net l +dns-no-such-name+))
                                 (t (finish-lookup net l 0 addresses))))))))

(defun dns-deadline (net)
  "When the first of the questions that wait is due; nil if there is none."
  (let ((first nil))
    (loop for l being the hash-values of (net-lookups net)
          do (dolist (q (lookup-questions l)) (setf first (earlier first (question-deadline q)))))
    first))

(defun dns-expire (net)
  "Tell the guest of the questions that are due. Their lookups remain, and count, until the host's resolver is done with them."
  (loop for l being the hash-values of (net-lookups net)
        do (let ((due (remove-if-not #'past-p (lookup-questions l) :key #'question-deadline)))
             (when due
               (setf (lookup-questions l) (set-difference (lookup-questions l) due))
               (dolist (q due) (net-deliver net (answer-frames net q +dns-server-failure+)))))))

;;; ---- The host's resolver ----

(defvar *hosts-file* #+darwin nil #-darwin "/etc/hosts"
  "The host's file of names that resolve-host looks in itself, or nil: glibc does not find a name in it that ends with a dot")

(defun addresses-in-hosts-file (name)
  "The IPv4 addresses (integers) that *hosts-file* has for name, also those written ::ffff:a.b.c.d."
  (when *hosts-file*
    (with-open-file (in (sb-ext:parse-native-namestring *hosts-file*) :external-format :latin-1 :if-does-not-exist nil)
      (when in
        (loop for line = (loop for l = (read-line in nil) while l when (search name l :test #'char-equal) return l) while line
              for (address . names) = (remove "" (uiop:split-string (subseq line 0 (position #\# line)) :separator '(#\Space #\Tab #\Return)) :test #'string=)
              for ip = (and (member name names :test #'string-equal) (read-ipv4 (if (eql 7 (mismatch "::ffff:" address :test #'char-equal)) (subseq address 7) address)))
              when ip collect ip into found
              finally (return (remove-duplicates found :from-end t)))))))

(defconstant +eai-nodata+ #+darwin 7 #-darwin -5 "sb-bsd-sockets does not define it")

(defun resolve-host (name)
  "The IPv4 addresses (integers) the host's resolver has for name, nil if there are none."
  (or (ignore-errors (addresses-in-hosts-file name)) (ask-resolver name)))

(defun ask-resolver (name)
  ;; Not sb-bsd-sockets' get-host-by-name, which asks for one name at a time in the whole process: a slow one would hold up all.
  ;; Nor without interrupts, as sb-bsd-sockets calls it: exit would wait for a slow one
  (sb-alien:with-alien ((hints (sb-alien:struct sockint::addrinfo)) (found (* (sb-alien:struct sockint::addrinfo))))
    (let ((h (sb-alien:addr hints)))
      (dotimes (i sockint::size-of-addrinfo) (setf (sb-sys:sap-ref-8 (sb-alien:alien-sap h) i) 0))
      (setf (sockint::addrinfo-family h) sockint::af-inet
            (sockint::addrinfo-socktype h) sockint::sock-stream) ; each address once
      ;; The dot: the name as it is, not completed with the host's search domains
      (let ((e (sockint::getaddrinfo (concatenate 'string name ".") nil h (sb-alien:addr found))))
        (cond ((zerop e)
               (unwind-protect
                    (loop with p = found
                          until (sb-alien:null-alien p)
                          collect (let ((sap (sb-alien:alien-sap (sockint::addrinfo-addr p)))) ; a struct sockaddr_in
                                    (loop with ip = 0 for i from 4 below 8 do (setf ip (+ (* 256 ip) (sb-sys:sap-ref-8 sap i)))
                                          finally (return ip)))
                          do (setf p (sockint::addrinfo-next p)))
                 (sockint::freeaddrinfo found)))
              ((or (= e sockint::eai-noname) (= e +eai-nodata+)) nil)
              (t (lerror "linux: network: the host's resolver failed (~d)" e)))))))
