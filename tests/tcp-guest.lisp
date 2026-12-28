;;;; For nettcp-test.lisp and netsock-test.lisp, which load it: expect, and the guest's end of a TCP connection, played by hand.
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)
(defun expect (name got want)
  (incf *checks*)
  (if (equalp got want)
      (format t "~&ok   ~a~%" name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want))))

(defconstant +elsewhere+ #x5db8d822 "93.184.216.34")
(defconstant +syn-ack+ (logior +syn+ +ack+))
(defconstant +fin-ack+ (logior +fin+ +ack+))
(defconstant +rst-ack+ (logior +rst+ +ack+))
(defconstant +data+ (logior +psh+ +ack+))

(defun bytes (x) (if (stringp x) (map 'octets #'char-code x) (coerce x 'octets)))
(defun text (x) (map 'string #'code-char x))
(defun u16 (v) (list (ash v -8) (logand v 255)))
(defun mss (n) (list* 2 4 (u16 n)))
(defparameter *scaled* '(1 3 3 7) "A window shift of 7, as the guest's kernel offers")

;;; ---- The guest's end, played by hand ----

(defstruct (guest (:conc-name g-))
  (net (make-net)) (port 40000) (ip +elsewhere+) (nxt 1000) (rcv 0) (window 65535)
  c                                     ; the connection
  (closed 0) (complete nil)             ; how often it was told to end, and how the last time
  (seen nil))                           ; frames not looked at yet, oldest first

(defstruct seg seq ack flags window options data)

(defun parse (f)
  "The segment in a frame for the guest; an error if anything is wrong with it."
  (let ((data (+ 34 (* 4 (ash (aref f 46) -4)))))
    (unless (and (= (aref f 23) 6) (= (be16 f 16) (- (length f) 14)) (<= (length f) 1514) (<= data (length f))
                 (zerop (checksum f 14 34)) (zerop (transport-checksum f (be32 f 26) (be32 f 30) 6)))
      (error "a bad frame"))
    (make-seg :seq (be32 f 38) :ack (be32 f 42) :flags (aref f 47) :window (be16 f 48) :options (subseq f 54 data) :data (subseq f data))))

(defun saw (g frames) (setf (g-seen g) (append (g-seen g) (mapcar #'parse frames))) nil)
(defun next (g) (or (pop (g-seen g)) (error "nothing for the guest")))
(defun all-seen (g) (shiftf (g-seen g) nil))

(defun segment-in (g seq flags &key options data (ack (g-rcv g)) (window (g-window g)))
  "A frame of the guest."
  (let* ((l4 (concatenate 'list (u16 (g-port g)) (u16 80) (u16 (ash seq -16)) (u16 (logand seq #xffff))
                          (u16 (ash ack -16)) (u16 (logand ack #xffff))
                          (list (ash (+ 5 (ceiling (length options) 4)) 4) flags) (u16 window) '(0 0 0 0) options))
         (f (make-octets (+ 34 (length l4) (length data)))))
    (setf (be16 f 12) +ether-ipv4+ (aref f 14) #x45 (aref f 23) 6 (be32 f 26) +guest-ip+ (be32 f 30) (g-ip g))
    (replace f l4 :start1 34)
    (replace f (bytes (or data #())) :start1 (+ 34 (length l4)))
    f))

(defun input (g f)
  (multiple-value-bind (frames c new) (tcp-input (g-net g) f 34 (length f))
    (unless (eq (and new t) (and c (not (eq c (g-c g))) (gethash (tcp-key c) (net-tcps (g-net g))) t)) (error "new is not right"))
    (when new
      (setf (g-c g) c (tcp-on-close c) (lambda (x complete) (when (eq x c) (incf (g-closed g)) (setf (g-complete g) complete)))))
    (saw g frames)))

(defun g-send-at (g seq flags &rest args) (input g (apply #'segment-in g seq flags args)))
(defun g-send (g flags &rest args &key data &allow-other-keys)
  "A segment in order."
  (apply #'g-send-at g (g-nxt g) flags args)
  (setf (g-nxt g) (seq+ (g-nxt g) (+ (length data) (if (logtest flags (logior +syn+ +fin+)) 1 0)))))

(defun open-guest (&rest args &key (options (append (mss 1460) *scaled*)) (window 65535) (iss nil) (nxt 1000) &allow-other-keys)
  "A guest that has sent SYN and got the SYN-ACK."
  (let ((g (apply #'make-guest :window window :nxt nxt :allow-other-keys t args)))
    (when iss (setf (net-iss (g-net g)) (seq+ iss (- 2654435769))))
    (g-send g +syn+ :options options)
    (saw g (tcp-connected (g-c g)))
    (let ((s (next g)))
      (unless (and (= (seg-flags s) +syn-ack+) (= (seg-ack s) (g-nxt g))) (error "no SYN-ACK"))
      (setf (g-rcv g) (seq+ (seg-seq s) 1)))
    g))
(defun connect-guest (&rest args)
  (let ((g (apply #'open-guest args))) (g-send g +ack+) (when (g-seen g) (error "an answer to the handshake's end")) g))

(defun from-remote (g data) (let ((b (bytes data))) (saw g (tcp-send (g-c g) b 0 (length b)))))
(defun remote-ends (g) (saw g (tcp-end (g-c g))))
(defun wait (g seconds) (incf (net-now (g-net g)) seconds) (saw g (tcp-tick (g-c g))))
(defun to-remote (g &optional (most most-positive-fixnum))
  "The remote takes at most most bytes."
  (let ((all nil))
    (loop (multiple-value-bind (buf start end) (tcp-pending (g-c g))
            (when (or (null buf) (zerop most)) (return))
            (let ((n (min most (- end start))))
              (push (subseq buf start (+ start n)) all) (decf most n)
              (saw g (tcp-written (g-c g) n)))))
    (apply #'concatenate 'octets (reverse all))))
(defun take-data (g)
  "The guest takes all it was sent, which must be in order."
  (let ((all nil))
    (dolist (s (all-seen g) (apply #'concatenate 'octets (reverse all)))
      (when (plusp (length (seg-data s)))
        (unless (= (seg-seq s) (g-rcv g)) (error "data at ~d, not ~d" (seg-seq s) (g-rcv g)))
        (push (seg-data s) all) (setf (g-rcv g) (seq+ (g-rcv g) (length (seg-data s))))))))
(defun brief (s) (list (seg-flags s) (seg-seq s) (seg-ack s) (length (seg-data s))))
(defun state (g) (tcp-state (g-c g)))
(defun known (g) (hash-table-count (net-tcps (g-net g))))
