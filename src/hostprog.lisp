;;;; Host programs: Lisp functions the guest runs as programs of its own, and the guest's files seen from the
;;;; host (machine-fs). A port of go-linux's program.go, fs.go and internal/hostprog (with its wire protocol).
;;;;
;;;; The guest has an executable file for each program: a mark the guest's kernel knows (binfmt_misc), then the
;;;; program's path. The kernel runs such a file through the guest's end (go-linux's internal/hostprog/guest,
;;;; installed by install-guest-end), which connects to the host's vsock port 1019 and sends Start: who the process
;;;; is and the file it was run for. The host runs the program whose file it is, on that connection's thread; the
;;;; program reaches the guest only through its process, whose requests (open, read, spawn...) the guest's end
;;;; carries out as that process. A request that has to wait holds up no other. Exit ends the process.
(in-package :cl-linux)

;;; ---- Wire (go-linux's internal/hostprog/wire; the guest's end speaks it, so nothing here may change) ----
;;;
;;; A frame is a u32 operation, a u32 request number, a u32 payload length and the payload. Integers are
;;; little-endian; a string is a u32 length and its bytes; "rest" is what remains of the payload.

(defconstant +hp-port+ 1019)
(defconstant +hp-version+ 1)
(defconstant +hp-io-chunk+ (ash 1 20) "The most one read or write request carries")
(defconstant +hp-max-frame+ (+ (ash 1 20) (ash 64 10)) "The largest payload either side accepts")
(defconstant +hp-cannot-run+ 126)
(defconstant +hp-current-dir+ #xffffff9c "AT_FDCWD as a u32")
(defconstant +hp-keep-id+ #xffffffff)
(defconstant +hp-keep-time+ #xfffffffffffffffe)
(defconstant +hp-stat-bytes+ 92)
(defconstant +hp-read-ahead+ (ash 64 10) "Memory a frame gets before any of its payload has arrived")

;; The connection's own operations
(defconstant +hp-start+ 1)
(defconstant +hp-reply+ 2)
(defconstant +hp-exit+ 3)
;; Requests of the host
(defconstant +hp-read+ 16)
(defconstant +hp-pread+ 17)
(defconstant +hp-write+ 18)
(defconstant +hp-pwrite+ 19)
(defconstant +hp-seek+ 20)
(defconstant +hp-close+ 21)
(defconstant +hp-fstat+ 22)
(defconstant +hp-ftruncate+ 23)
(defconstant +hp-fsync+ 24)
(defconstant +hp-fchmod+ 25)
(defconstant +hp-fchown+ 26)
(defconstant +hp-getdents+ 27)
(defconstant +hp-openat+ 32)
(defconstant +hp-statat+ 33)
(defconstant +hp-mkdirat+ 34)
(defconstant +hp-unlinkat+ 35)
(defconstant +hp-renameat+ 36)
(defconstant +hp-linkat+ 37)
(defconstant +hp-symlinkat+ 38)
(defconstant +hp-readlinkat+ 39)
(defconstant +hp-utimensat+ 40)
(defconstant +hp-fchmodat+ 41)
(defconstant +hp-fchownat+ 42)
(defconstant +hp-chdir+ 48)
(defconstant +hp-getcwd+ 49)
(defconstant +hp-umask+ 50)
(defconstant +hp-spawn+ 56)
(defconstant +hp-wait+ 57)
(defconstant +hp-kill+ 58)
(defconstant +hp-pipe+ 59)
(defconstant +hp-dial+ 60)

;; Flags of the path operations, as Linux numbers them
(defconstant +l-at-symlink-nofollow+ #x100)
(defconstant +l-at-removedir+ #x200)

(define-condition hostprog-error (linux-error) ()
  (:documentation "The guest's end broke the protocol, or its connection ended mid-frame."))

(defun hp-fail (fmt &rest args) (error 'hostprog-error :message (apply #'format nil fmt args)))

;;; Building a payload: an adjustable octet vector, each function returning it.

(defun make-enc () (make-array 64 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))

(defun enc-uint (e n v)
  (dotimes (i n e) (vector-push-extend (ldb (byte 8 (* 8 i)) v) e)))
(defun enc-u32 (e v) (enc-uint e 4 v))
(defun enc-u64 (e v) (enc-uint e 8 v))

(defun bytes-of (s)
  "The bytes of a string (UTF-8) or of an octet vector (as they are)."
  (if (stringp s) (utf8 s) s))

(defun enc-rest (e s)
  (loop for b across (bytes-of s) do (vector-push-extend b e))
  e)
(defun enc-string (e s)
  (let ((b (bytes-of s)))
    (enc-u32 e (length b))
    (enc-rest e b)))
(defun enc-strings (e list)
  (enc-u32 e (length list))
  (dolist (s list e) (enc-string e s)))

(defun enc (&rest u32s)
  "A payload that starts with these u32s."
  (let ((e (make-enc))) (dolist (v u32s e) (enc-u32 e v))))

;;; Reading a payload front to back. short is set once more was asked for than there is; what is read from then
;;; on is zero or empty.

(defstruct (decoder (:constructor make-decoder (vec &optional (pos 0) (end (length vec)))))
  vec pos end (short nil))

(defun guest-string (vec &optional (start 0) (end (length vec)))
  "A string the guest sent: UTF-8, with what is not UTF-8 replaced (the guest can make such names)."
  (sb-ext:octets-to-string vec :external-format '(:utf-8 :replacement #\ufffd) :start start :end end))

(defun dec-take (d n)
  "The start of the next n bytes, or nil (and short) when there are fewer."
  (let ((at (decoder-pos d)))
    (if (or (decoder-short d) (> (+ at n) (decoder-end d)))
        (progn (setf (decoder-short d) t (decoder-pos d) (decoder-end d)) nil)
        (progn (setf (decoder-pos d) (+ at n)) at))))

(defun le-uint (v at n)
  (let ((x 0)) (dotimes (i n x) (setf x (logior x (ash (aref v (+ at i)) (* 8 i)))))))

(defun dec-u32 (d) (let ((at (dec-take d 4))) (if at (le-uint (decoder-vec d) at 4) 0)))
(defun dec-u64 (d) (let ((at (dec-take d 8))) (if at (le-uint (decoder-vec d) at 8) 0)))

(defun dec-octets (d)
  "A counted byte string, as (values vec start end)."
  (let* ((n (dec-u32 d)) (at (dec-take d n)))
    (if at (values (decoder-vec d) at (+ at n)) (values (decoder-vec d) 0 0))))

(defun dec-string (d) (multiple-value-call #'guest-string (dec-octets d)))

(defun dec-strings (d)
  (let ((n (dec-u32 d)))
    ;; Each string takes 4 bytes at least: a count beyond that is a lie, refused before any memory is taken.
    (when (> (* 4 n) (- (decoder-end d) (decoder-pos d)))
      (setf (decoder-short d) t (decoder-pos d) (decoder-end d))
      (return-from dec-strings nil))
    (loop repeat n
          for s = (dec-string d)
          when (decoder-short d) return nil
          collect s)))

(defun dec-rest (d)
  "What remains, as (values vec start end)."
  (let ((at (decoder-pos d)))
    (setf (decoder-pos d) (decoder-end d))
    (values (decoder-vec d) at (decoder-end d))))

(defun dec-rest-string (d) (multiple-value-call #'guest-string (dec-rest d)))

(defun le-bytes (n v)
  (let ((b (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n b) (setf (aref b i) (ldb (byte 8 (* 8 i)) v)))))

;;; ---- The connection ----

(defstruct (hp-conn (:constructor make-hp-conn (read write close)))
  "A connection as a session uses it. read (buf start end) returns the bytes read, 0 at the end; write (buf
   start end) sends them; close ends it."
  read write close)

(defun vsock-hp-conn (c)
  (make-hp-conn (lambda (buf start end) (vsock-read c buf :start start :end end))
                (lambda (buf start end) (vsock-write c buf :start start :end end))
                (lambda () (ignore-errors (vsock-close c)))))

(defstruct (hp-reader (:constructor make-hp-reader (conn)))
  conn
  (buf (make-array 65536 :element-type '(unsigned-byte 8)) :type octets)
  (pos 0 :type fixnum) (lim 0 :type fixnum))

(defun rd-full (r out start end)
  "Read out[start,end) whole, from what is buffered and then from the connection. Returns how many bytes were
   read: fewer than asked once the connection has ended."
  (let ((at start) (buf (hp-reader-buf r)) (read (hp-conn-read (hp-reader-conn r))))
    (loop while (< at end)
          do (let ((pos (hp-reader-pos r)) (lim (hp-reader-lim r)))
               (cond ((< pos lim)
                      (let ((n (min (- end at) (- lim pos))))
                        (replace out buf :start1 at :start2 pos :end2 (+ pos n))
                        (incf at n)
                        (setf (hp-reader-pos r) (+ pos n))))
                     ((>= (- end at) (length buf))
                      ;; A large read goes straight where it is wanted
                      (let ((n (funcall read out at end)))
                        (if (zerop n) (return) (incf at n))))
                     (t (let ((n (funcall read buf 0 (length buf))))
                          (when (zerop n) (return))
                          (setf (hp-reader-pos r) 0 (hp-reader-lim r) n))))))
    (- at start)))

(defun hp-read-header (r)
  "A frame's operation, request number and payload size."
  (let* ((h (make-array 12 :element-type '(unsigned-byte 8)))
         (n (rd-full r h 0 12)))
    (cond ((zerop n) (hp-fail "hostprog: EOF"))
          ((< n 12) (hp-fail "hostprog: unexpected EOF")))
    (let ((size (le-uint h 8 4)))
      (when (> size +hp-max-frame+) (hp-fail "hostprog: a frame of ~d bytes" size))
      (values (le-uint h 0 4) (le-uint h 4 4) size))))

(defun hp-read-payload (r size &optional into (into-start 0) (into-end (if into (length into) 0)))
  "Read size bytes of payload, into into[into-start,into-end) if they fit there, and else into memory taken as the
   bytes arrive (not on the sender's word). Returns (values vec start end)."
  (if (and into (<= size (- into-end into-start)))
      (progn (unless (= (rd-full r into into-start (+ into-start size)) size) (hp-fail "hostprog: unexpected EOF"))
             (values into into-start (+ into-start size)))
      (let ((v (make-array (min size +hp-read-ahead+) :element-type '(unsigned-byte 8))) (got 0))
        (loop while (< got size)
              do (when (= got (length v))
                   (let ((more (make-array (min size (* 2 (length v))) :element-type '(unsigned-byte 8))))
                     (replace more v)
                     (setf v more)))
                 (let* ((want (min (length v) size)) (n (rd-full r v got want)))
                   (incf got n)
                   (when (< got want) (hp-fail "hostprog: unexpected EOF"))))
        (values v 0 size))))

;;; ---- Session (go-linux's internal/hostprog) ----

(defstruct (hp-session (:conc-name hs-))
  ;; Start: the content of the file the process was run for (Latin-1, one character a byte), the arguments (the
  ;; first is the name it was called by), the environment, and who the process is to the guest
  file args env pid ppid uid euid gid egid
  conn reader
  ;; The requests that wait for their reply, by number, and the last number
  (lock (sb-thread:make-mutex :name "hostprog session"))
  (cv (sb-thread:make-waitqueue))
  (waiting (make-hash-table)) (last 0)
  ;; Keeps frames sent from several threads apart
  (write-lock (sb-thread:make-mutex :name "hostprog write"))
  ;; Set when the connection has ended, with why
  (done nil) (cause nil))

(defstruct (hp-wait (:constructor make-hp-wait (into into-start into-end)))
  "A request that waits for its reply: where the caller wants the result, and the reply once it came."
  into into-start into-end (replied nil) vec start end (errno 0))

(defun octets-key (vec &optional (start 0) (end (length vec)))
  "A string with one character a byte, to look file contents up by exactly."
  (sb-ext:octets-to-string vec :external-format :latin-1 :start start :end end))

(defun hp-accept (conn)
  "Read the Start of a connection the guest's end opened."
  (let ((r (make-hp-reader conn)))
    (multiple-value-bind (op id size) (hp-read-header r)
      (declare (ignore id))
      (multiple-value-bind (vec start end) (hp-read-payload r size)
        (unless (= op +hp-start+) (hp-fail "hostprog: the connection starts with operation ~d" op))
        (let* ((d (make-decoder vec start end))
               (version (dec-u32 d)))
          (when (and (/= version +hp-version+) (not (decoder-short d)))
            (hp-fail "hostprog: protocol version ~d, not ~d" version +hp-version+))
          (let ((s (make-hp-session :conn conn :reader r)))
            (setf (hs-file s) (multiple-value-call #'octets-key (dec-octets d))
                  (hs-pid s) (dec-u32 d) (hs-ppid s) (dec-u32 d)
                  (hs-uid s) (dec-u32 d) (hs-euid s) (dec-u32 d)
                  (hs-gid s) (dec-u32 d) (hs-egid s) (dec-u32 d)
                  (hs-args s) (dec-strings d) (hs-env s) (dec-strings d))
            (when (decoder-short d) (hp-fail "hostprog: the start of the connection is cut short"))
            s))))))

(defun hp-end (s cause)
  (sb-thread:with-mutex ((hs-lock s))
    (unless (hs-done s) (setf (hs-done s) t (hs-cause s) cause))
    (sb-thread:condition-broadcast (hs-cv s))))

(defun hp-take-reply (s)
  "Hand one reply to its request."
  (let ((r (hs-reader s)))
    (multiple-value-bind (op id size) (hp-read-header r)
      (unless (= op +hp-reply+) (hp-fail "hostprog: operation ~d where a reply belongs" op))
      (let ((w (sb-thread:with-mutex ((hs-lock s))
                 (prog1 (gethash id (hs-waiting s)) (remhash id (hs-waiting s))))))
        (unless w (hp-fail "hostprog: a reply to no request"))
        (when (< size 4) (hp-fail "hostprog: a reply without its error number"))
        (let ((errno (make-array 4 :element-type '(unsigned-byte 8))))
          (unless (= (rd-full r errno 0 4) 4) (hp-fail "hostprog: unexpected EOF"))
          (multiple-value-bind (vec start end)
              (hp-read-payload r (- size 4) (hp-wait-into w) (hp-wait-into-start w) (hp-wait-into-end w))
            (sb-thread:with-mutex ((hs-lock s))
              (setf (hp-wait-vec w) vec (hp-wait-start w) start (hp-wait-end w) end
                    (hp-wait-errno w) (le-uint errno 0 4) (hp-wait-replied w) t)
              (sb-thread:condition-broadcast (hs-cv s)))))))))

(defun hp-serve (s)
  "Start taking the guest's replies, on a thread of their own. Requests come after this."
  (spawn (lambda ()
           (let ((cause (handler-case (loop (hp-take-reply s))
                          (serious-condition (e) e))))
             (hp-end s cause)
             (funcall (hp-conn-close (hs-conn s)))))))

(defun hp-gone (s)
  "Why requests fail from now on: once the session has ended."
  (sb-thread:with-mutex ((hs-lock s))
    (loop until (hs-done s) do (sb-thread:condition-wait (hs-cv s) (hs-lock s))))
  (error 'process-gone :cause (hs-cause s)))

(defun hp-write-frame (s op id payload &optional data (data-start 0) (data-end (if data (length data) 0)))
  "Send one frame: its payload is payload and then data[data-start,data-end)."
  (let ((write (hp-conn-write (hs-conn s)))
        (payload (coerce payload 'octets)))
    (sb-thread:with-mutex ((hs-write-lock s))
      (let ((head (make-array 12 :element-type '(unsigned-byte 8))))
        (replace head (le-bytes 4 op))
        (replace head (le-bytes 4 id) :start1 4)
        (replace head (le-bytes 4 (+ (length payload) (- data-end data-start))) :start1 8)
        (funcall write head 0 12))
      (when (plusp (length payload)) (funcall write payload 0 (length payload)))
      (when (< data-start data-end) (funcall write data data-start data-end)))))

(defun hp-request (s op payload &key data (data-start 0) (data-end (if data (length data) 0))
                                     into (into-start 0) (into-end (if into (length into) 0)))
  "Have the guest process do one operation: its payload is payload and then data[data-start,data-end). Returns
   (values vec start end errno): the result is vec[start,end), in into[into-start,...) when it fits there. A
   request larger than a frame is not sent: its errno is E2BIG. Once the guest process is gone, signals
   process-gone. Requests made side by side are carried out side by side."
  (when (> (+ (length payload) (- data-end data-start)) +hp-max-frame+)
    (return-from hp-request (values nil 0 0 (errno-value :e2big))))
  ;; Checked before anything is sent: a frame cut short after its header would leave both ends waiting.
  (check-type data (or null (vector (unsigned-byte 8))))
  (let ((w (make-hp-wait into into-start into-end)) id)
    (sb-thread:with-mutex ((hs-lock s))
      (when (hs-done s) (setf id nil))
      (unless (hs-done s)
        (setf id (setf (hs-last s) (ldb (byte 32 0) (1+ (hs-last s)))))
        (setf (gethash id (hs-waiting s)) w)))
    (unless id (hp-gone s))
    (unless (ignore-errors (hp-write-frame s op id payload data data-start data-end) t)
      (sb-thread:with-mutex ((hs-lock s)) (remhash id (hs-waiting s)))
      ;; Part of the frame may be out: the connection cannot go on
      (funcall (hp-conn-close (hs-conn s)))
      (hp-gone s))
    (sb-thread:with-mutex ((hs-lock s))
      (loop until (or (hp-wait-replied w) (hs-done s))
            do (sb-thread:condition-wait (hs-cv s) (hs-lock s))))
    (unless (hp-wait-replied w) (hp-gone s))
    (values (hp-wait-vec w) (hp-wait-start w) (hp-wait-end w) (hp-wait-errno w))))

(defun hp-exit (s status message)
  "End the guest process with a status, after it wrote message, if not empty, to its standard error. Ends the
   connection. The guest may be gone already: nothing is signaled."
  (let ((text (utf8 message)))
    ;; What does not fit a frame is cut: the guest's end refuses a larger one
    (ignore-errors (hp-write-frame s +hp-exit+ 0 (le-bytes 4 (ldb (byte 32 0) status)) text
                                   0 (min (length text) (- +hp-max-frame+ 4)))))
  (funcall (hp-conn-close (hs-conn s)))
  nil)

;;; ---- Process (go-linux's Process): the guest process a program runs as ----

(defstruct (process (:constructor %make-process (session)))
  "The guest process a host program runs as: the program's way to the machine. Its operations are carried out by
   the guest's kernel for that process: paths are the guest's, relative ones start at the process's working
   directory, and the process's user decides what is permitted. They may be called from several threads, and one
   that waits holds up no other. They signal process-gone (through a path-error for a path operation) once the
   process has ended. Strings the guest sends are read as UTF-8, a name that is not UTF-8 with its bad bytes
   replaced (U+FFFD): such a name cannot be asked for again by its string."
  session (std (vector nil nil nil)))

(defstruct (guest-file (:constructor %make-guest-file (process fd name)))
  "An open file of a guest process: a descriptor of that process, which the guest's kernel reads and writes for
   it. Once closed, nothing is asked of it (the guest gives its descriptor to the next file it opens)."
  process fd name
  ;; Directory entries taken from the guest and not given out yet, and whether the guest has no more
  (listed nil) (ended nil)
  (closed nil))

(defun make-process-of (s)
  (let ((p (%make-process s)))
    (loop for fd from 0 for name in '("/dev/stdin" "/dev/stdout" "/dev/stderr")
          do (setf (svref (process-std p) fd) (%make-guest-file p fd name)))
    p))

(defun process-args (p) "The program's arguments; the first is the name it was called by." (copy-list (hs-args (process-session p))))
(defun process-env (p) "The environment the process started with, KEY=VALUE strings." (copy-list (hs-env (process-session p))))
(defun process-pid (p) (hs-pid (process-session p)))
(defun process-parent-pid (p) (hs-ppid (process-session p)))
(defun process-uid (p)
  "The effective user, who decides what the process may do in the guest. It is what the guest's end says, which any
   guest process could claim: not for deciding what the host lets it do."
  (hs-euid (process-session p)))
(defun process-gid (p) "The effective group." (hs-egid (process-session p)))
(defun process-stdin (p) (svref (process-std p) 0))
(defun process-stdout (p) (svref (process-std p) 1))
(defun process-stderr (p) (svref (process-std p) 2))

(defun process-gone-p (p)
  "Whether the guest process has ended (it was killed, or its machine stopped): go-linux's cancelled context."
  (let ((s (process-session p))) (sb-thread:with-mutex ((hs-lock s)) (hs-done s))))

(defun process-wait-gone (p &key timeout)
  "Wait until the guest process has ended, at most timeout seconds (nil: no limit). True if it has."
  (let* ((s (process-session p)) (until (and timeout (+ (now-seconds) timeout))))
    (sb-thread:with-mutex ((hs-lock s))
      (loop until (or (hs-done s) (and until (>= (now-seconds) until)))
            do (timed-wait (hs-cv s) (hs-lock s) until))
      (hs-done s))))

(defun p-transfer (p op payload &rest keys)
  "Have the guest do an operation; returns the result as (values vec start end), or signals its errno."
  (multiple-value-bind (vec start end errno) (apply #'hp-request (process-session p) op payload keys)
    (if (zerop errno) (values vec start end) (error (make-errno errno)))))

(defun p-request (p op payload)
  "Have the guest do an operation; returns a decoder of its result."
  (multiple-value-call #'make-decoder (p-transfer p op payload)))

(defmacro with-path-error ((op path &optional new-path) &body body)
  "Run body; a failure of the guest's (an errno, process-gone) becomes a path-error of op on path."
  (let ((e (gensym "E")))
    `(handler-case (progn ,@body)
       ((or errno process-gone) (,e)
         (error 'path-error :op ,op :path ,path :new-path ,new-path :cause ,e)))))

(defun fail-path (op path cause &optional new-path)
  (error 'path-error :op op :path path :new-path new-path
                     :cause (if (keywordp cause) (make-errno cause) cause)))

(defun check-path (op name)
  "Refuse, without asking the guest, what cannot be a guest path."
  (let ((problem (cond ((zerop (length name)) :enoent)
                       ((>= (length (bytes-of name)) +max-guest-path+) :enametoolong)
                       ((find 0 (bytes-of name)) :einval))))
    (when problem (fail-path op (if (stringp name) name (guest-string name)) problem))))

(defun from-dir () (enc +hp-current-dir+))

(defun on-path (p name op verb payload)
  "Have the guest do op on the path name: payload is what the request has ahead of the path."
  (check-path verb name)
  (with-path-error (verb name)
    (p-request p op (enc-rest payload name))))

(defun short-result (verb name) (fail-path verb name :eio))

(defun go-base (name)
  "The last element of a path (go-linux names a file's stat after it, as Go's path.Base)."
  (let ((end (length name)))
    (loop while (and (> end 1) (char= (char name (1- end)) #\/)) do (decf end))
    (cond ((zerop end) ".")
          ((and (= end 1) (char= (char name 0) #\/)) "/")
          (t (subseq name (1+ (or (position #\/ name :end end :from-end t) -1)) end)))))

(defun process-dir (p)
  "The process's working directory."
  (with-path-error ("getwd" ".")
    (dec-rest-string (p-request p +hp-getcwd+ (make-enc)))))

(defun process-chdir (p dir)
  "Change the process's working directory."
  (on-path p dir +hp-chdir+ "chdir" (make-enc))
  nil)

(defun call-failed (name cause)
  (error 'linux-error :message (format nil "~a: ~a" name cause) :cause cause))

(defmacro with-call-error ((name) &body body)
  (let ((e (gensym "E")))
    `(handler-case (progn ,@body)
       ((or errno process-gone) (,e) (call-failed ,name ,e)))))

(defun process-umask (p mask)
  "Set the permission bits the process's new files do not get; returns the ones before."
  (with-call-error ("umask")
    (logand (dec-u32 (p-request p +hp-umask+ (enc (logand mask #o777)))) #o777)))

;;; Flags of process-open-file: one of +o-rdonly+, +o-wronly+ and +o-rdwr+, with any of the others. They are the
;;; guest's (Linux on arm64), not the host's.
(defconstant +o-rdonly+ #x0)
(defconstant +o-wronly+ #x1)
(defconstant +o-rdwr+ #x2)
(defconstant +o-create+ #x40)
(defconstant +o-excl+ #x80)
(defconstant +o-trunc+ #x200)
(defconstant +o-append+ #x400)
(defconstant +o-nonblock+ #x800)
(defconstant +o-dsync+ #x1000)
(defconstant +o-directory+ #x4000)
(defconstant +o-nofollow+ #x8000)
(defconstant +o-sync+ #x101000)

(defun opened (p d verb name)
  (let ((fd (dec-u32 d)))
    (when (decoder-short d) (short-result verb name))
    (%make-guest-file p fd name)))

(defun process-open-file (p name flags &optional (perm 0))
  "Open a file of the guest as open(2) does for the process. A file it creates has the permission bits of perm
   (setuid, setgid and sticky included), less the process's umask."
  (opened p (on-path p name +hp-openat+ "open" (enc +hp-current-dir+ flags (logand perm #o7777))) "open" name))

(defun process-open (p name)
  "Open a file of the guest for reading."
  (process-open-file p name +o-rdonly+))

;;; ---- What the guest says about a file ----

(defstruct guest-stat
  "What the guest's kernel says about a file. type is :file, :directory, :symlink, :fifo, :socket, :char-device or
   :block-device; mode is st_mode as Linux has it, perm its permission bits (#o7777); uid and gid are the guest's
   numbers; times are Unix seconds (rationals, exact to the nanosecond)."
  name type mode perm uid gid size nlink ino dev rdev blksize blocks atime mtime ctime)

(defun mode-type (mode)
  (case (logand mode #o170000)
    (#o040000 :directory) (#o120000 :symlink) (#o010000 :fifo) (#o140000 :socket)
    (#o060000 :block-device) (#o020000 :char-device) (t :file)))

(defun s64 (x) (if (logbitp 63 x) (- x (ash 1 64)) x))

(defun decode-stat (name d)
  "Read the answer of a stat request (+hp-stat-bytes+)."
  (flet ((at () (/ (s64 (dec-u64 d)) 1000000000)))
    (let* ((dev (dec-u64 d)) (ino (dec-u64 d)) (nlink (dec-u64 d)) (rdev (dec-u64 d))
           (size (s64 (dec-u64 d))) (blksize (s64 (dec-u64 d))) (blocks (s64 (dec-u64 d)))
           (atime (at)) (mtime (at)) (ctime (at))
           (mode (dec-u32 d)) (uid (dec-u32 d)) (gid (dec-u32 d)))
      (when (decoder-short d) (short-result "stat" name))
      (make-guest-stat :name name :type (mode-type mode) :mode mode :perm (logand mode #o7777) :uid uid :gid gid
                       :size size :nlink nlink :ino ino :dev dev :rdev rdev :blksize blksize :blocks blocks
                       :atime atime :mtime mtime :ctime ctime))))

(defun p-stat (p name flags)
  (decode-stat (go-base (if (stringp name) name (guest-string name)))
               (on-path p name +hp-statat+ "stat" (enc +hp-current-dir+ flags))))

(defun process-stat (p name) "Describe the file a path leads to." (p-stat p name 0))
(defun process-lstat (p name)
  "Describe the file at a path, a symbolic link as itself."
  (p-stat p name +l-at-symlink-nofollow+))

;;; ---- Changes by path ----

(defun process-mkdir (p name &optional (perm #o777))
  "Make a directory with the permission bits of perm, less the process's umask."
  (on-path p name +hp-mkdirat+ "mkdir" (enc +hp-current-dir+ (logand perm #o7777)))
  nil)

(defun p-unlink (p name verb flags)
  (on-path p name +hp-unlinkat+ verb (enc +hp-current-dir+ flags))
  nil)

(defun process-unlink (p name) "Remove the name of a file that is not a directory (unlink(2))." (p-unlink p name "unlink" 0))
(defun process-rmdir (p name) "Remove an empty directory (rmdir(2))." (p-unlink p name "rmdir" +l-at-removedir+))

(defun process-remove (p name)
  "Remove a file or an empty directory."
  (handler-case (p-unlink p name "remove" 0)
    (path-error (e)
      (if (error-is e :eisdir) (p-unlink p name "remove" +l-at-removedir+) (error e)))))

(defun p-pair (p op verb old new flags)
  "An operation on an old and a new path; flags, if any, come between the descriptors and the paths."
  (check-path verb old)
  (check-path verb new)
  (with-path-error (verb old new)
    (let ((e (enc +hp-current-dir+ +hp-current-dir+)))
      (when flags (enc-u32 e flags))
      (p-request p op (enc-string (enc-string e old) new))))
  nil)

(defun process-rename (p old new) "Move a file to a new path, replacing what is there." (p-pair p +hp-renameat+ "rename" old new nil))
(defun process-link (p old new) "Make new another name of the file old." (p-pair p +hp-linkat+ "link" old new 0))

(defun process-symlink (p target name)
  "Make name a symbolic link to target."
  (check-path "symlink" name)
  (let ((problem (cond ((>= (length (bytes-of target)) +max-guest-path+) :enametoolong)
                       ((find 0 (bytes-of target)) :einval))))
    (when problem (fail-path "symlink" target problem name)))
  (with-path-error ("symlink" target name)
    (p-request p +hp-symlinkat+ (enc-rest (enc-string (from-dir) target) name)))
  nil)

(defun process-readlink (p name)
  "What the symbolic link at a path points to."
  (dec-rest-string (on-path p name +hp-readlinkat+ "readlink" (from-dir))))

(defun process-chmod (p name mode)
  "Set the permission bits of the file a path leads to."
  (on-path p name +hp-fchmodat+ "chmod" (enc +hp-current-dir+ (logand mode #o7777)))
  nil)

(defun owner-on-wire (id) (if (minusp id) +hp-keep-id+ id))

(defun p-chown (p name verb flags uid gid)
  (on-path p name +hp-fchownat+ verb (enc +hp-current-dir+ flags (owner-on-wire uid) (owner-on-wire gid)))
  nil)

(defun process-chown (p name uid gid)
  "Set the user and group that own the file a path leads to, as the guest numbers them; -1 leaves one as it is."
  (p-chown p name "chown" 0 uid gid))
(defun process-lchown (p name uid gid)
  "process-chown for the file at a path, a symbolic link as itself."
  (p-chown p name "lchown" +l-at-symlink-nofollow+ uid gid))

(defun time-on-wire (seconds)
  (if seconds (ldb (byte 64 0) (round (* seconds 1000000000))) +hp-keep-time+))

(defun p-chtimes (p name flags atime mtime)
  (on-path p name +hp-utimensat+ "chtimes"
           (enc-u64 (enc-u64 (enc +hp-current-dir+ flags) (time-on-wire atime)) (time-on-wire mtime)))
  nil)

(defun process-chtimes (p name atime mtime)
  "Set the access and modification times (Unix seconds, rationals for fractions) of the file a path leads to; nil
   leaves one as it is."
  (p-chtimes p name 0 atime mtime))
(defun process-lchtimes (p name atime mtime)
  "process-chtimes for the file at a path, a symbolic link as itself."
  (p-chtimes p name +l-at-symlink-nofollow+ atime mtime))

;;; ---- Files ----

(defun file-check (f verb)
  (when (guest-file-closed f) (fail-path verb (guest-file-name f) (make-condition 'file-closed))))

(defun file-request (f op verb payload)
  (file-check f verb)
  (with-path-error (verb (guest-file-name f))
    (p-request (guest-file-process f) op payload)))

(defun file-on (f &rest u32s) (apply #'enc (guest-file-fd f) u32s))

(defun file-read (f buf start end op payload)
  (file-check f "read")
  (when (= start end) (return-from file-read 0))
  (multiple-value-bind (vec rs re)
      (with-path-error ("read" (guest-file-name f))
        (p-transfer (guest-file-process f) op payload :into buf :into-start start :into-end end))
    (let ((n (- re rs)))
      (cond ((zerop n) 0)
            ((and (eq vec buf) (= rs start)) n)
            ;; The guest gave more than it was asked for: what fits
            (t (let ((k (min n (- end start)))) (replace buf vec :start1 start :start2 rs :end2 (+ rs k)) k))))))

(defun guest-file-read (f buf &key (start 0) (end (length buf)))
  "Read from the file into buf[start,end), at most 1MiB at a time. Returns the number of bytes read, 0 at the
   end of the file."
  (let ((end (min end (+ start +hp-io-chunk+))))
    (file-read f buf start end +hp-read+ (file-on f (- end start)))))

(defun guest-file-read-at (f buf offset &key (start 0) (end (length buf)))
  "Read from the file at offset into buf[start,end), as much as there is. Returns the number of bytes read, fewer
   only at the end of the file."
  (let ((done 0))
    (loop while (< (+ start done) end)
          do (let* ((want (min (- end start done) +hp-io-chunk+))
                    (n (file-read f buf (+ start done) (+ start done want) +hp-pread+
                                  (enc-u64 (file-on f want) (ldb (byte 64 0) (+ offset done))))))
               (when (zerop n) (return))
               (incf done n)))
    done))

(defun guest-file-read-all (f)
  "Read the rest of the file, as an octet vector."
  (let ((out (make-array (* 256 1024) :element-type '(unsigned-byte 8))) (at 0))
    (loop (when (= at (length out))
            (let ((more (make-array (* 2 (length out)) :element-type '(unsigned-byte 8))))
              (replace more out)
              (setf out more)))
          (let ((n (guest-file-read f out :start at)))
            (when (zerop n) (return))
            (incf at n)))
    (subseq out 0 at)))

(defun file-write (f data start end op request)
  "Send data[start,end) in requests of operation op until all of it is written: request gives the payload for what
   comes after the first done bytes."
  (file-check f "write")
  (let ((data (if (stringp data) (utf8 (subseq data start end)) data))
        (done 0))
    (when (stringp data) (setf start 0 end (length data)))
    (loop while (< (+ start done) end)
          do (let* ((from (+ start done)) (to (min end (+ from +hp-io-chunk+)))
                    (d (with-path-error ("write" (guest-file-name f))
                         (multiple-value-call #'make-decoder
                           (p-transfer (guest-file-process f) op (funcall request done)
                                       :data data :data-start from :data-end to))))
                    (n (dec-u32 d)))
               (when (decoder-short d) (short-result "write" (guest-file-name f)))
               ;; Nothing written, or more than was sent: the guest's word cannot be taken
               (when (or (zerop n) (> n (- to from))) (fail-path "write" (guest-file-name f) :eio))
               (incf done n)))
    done))

(defun guest-file-write (f data &key (start 0) (end (length data)))
  "Write data[start,end) (octets, or a string as UTF-8) to the file, all of it. Returns the bytes written."
  (file-write f data start end +hp-write+ (lambda (done) (declare (ignore done)) (file-on f))))

(defun guest-file-write-at (f data offset &key (start 0) (end (length data)))
  "Write data[start,end) (octets, or a string as UTF-8) to the file at offset, all of it. Returns the bytes
   written."
  (file-write f data start end +hp-pwrite+
              (lambda (done) (enc-u64 (file-on f) (ldb (byte 64 0) (+ offset done))))))

(defun guest-file-seek (f offset &optional (whence :start))
  "Set the offset of the next read or write: from :start, :current or :end. Returns the new offset."
  (let* ((w (ecase whence (:start 0) (:current 1) (:end 2)))
         (d (file-request f +hp-seek+ "seek" (enc-u64 (file-on f w) (ldb (byte 64 0) offset))))
         (pos (dec-u64 d)))
    (when (decoder-short d) (short-result "seek" (guest-file-name f)))
    ;; A directory is read from its new position
    (setf (guest-file-listed f) nil (guest-file-ended f) nil)
    pos))

(defun guest-file-close (f)
  "Close the file in the guest process. A second close fails (file-closed)."
  (when (sb-ext:compare-and-swap (guest-file-closed f) nil t)
    (fail-path "close" (guest-file-name f) (make-condition 'file-closed)))
  (with-path-error ("close" (guest-file-name f))
    (p-request (guest-file-process f) +hp-close+ (file-on f)))
  nil)

(defun guest-file-stat (f)
  "Describe the file."
  (decode-stat (go-base (guest-file-name f)) (file-request f +hp-fstat+ "stat" (file-on f))))

(defun guest-file-sync (f) "Have the guest commit the file to its storage." (file-request f +hp-fsync+ "sync" (file-on f)) nil)
(defun guest-file-truncate (f size)
  "Change the file's size."
  (file-request f +hp-ftruncate+ "truncate" (enc-u64 (file-on f) size)) nil)
(defun guest-file-chmod (f mode)
  "Set the file's permission bits."
  (file-request f +hp-fchmod+ "chmod" (file-on f (logand mode #o7777))) nil)
(defun guest-file-chown (f uid gid)
  "Set the user and group that own the file; -1 leaves one as it is."
  (file-request f +hp-fchown+ "chown" (file-on f (owner-on-wire uid) (owner-on-wire gid))) nil)

;;; ---- Directories ----

(defstruct (dir-entry (:constructor %make-dir-entry (dir name raw kind)))
  "One entry of a directory: its name, the name's bytes as the guest has them, and its type as the guest's
   kernel numbers it (d_type)."
  dir name raw kind)

(defun dir-entry-type (e)
  "The entry's type: :file :directory :symlink :fifo :socket :char-device :block-device, or :unknown on a file
   system that does not tell (dir-entry-info does)."
  (case (dir-entry-kind e)
    (1 :fifo) (2 :char-device) (4 :directory) (6 :block-device) (8 :file) (10 :symlink) (12 :socket) (t :unknown)))

(defun join-path (dir name)
  (if (and (plusp (length dir)) (char= (char dir (1- (length dir))) #\/))
      (concatenate 'string dir name)
      (concatenate 'string dir "/" name)))

(defun dir-entry-info (e)
  "Describe the entry as process-lstat does: through its directory while that is open (whatever the working
   directory has become, and whatever links the directory's path went through), and by the directory's path
   and the entry's name once it is closed (its descriptor may be another file's by then)."
  (let* ((dir (dir-entry-dir e)) (p (guest-file-process dir)))
    (if (guest-file-closed dir)
        (let ((path (concatenate 'octets (utf8 (guest-file-name dir)) (utf8 "/") (dir-entry-raw e))))
          (check-path "stat" path)
          (decode-stat (dir-entry-name e)
                       (with-path-error ("stat" (join-path (guest-file-name dir) (dir-entry-name e)))
                         (p-request p +hp-statat+ (enc-rest (enc +hp-current-dir+ +l-at-symlink-nofollow+) path)))))
        (decode-stat (dir-entry-name e)
                     (with-path-error ("stat" (join-path (guest-file-name dir) (dir-entry-name e)))
                       (p-request p +hp-statat+
                                  (enc-rest (enc (guest-file-fd dir) +l-at-symlink-nofollow+) (dir-entry-raw e))))))))

(defun file-list (f)
  "Take the next entries of the directory from the guest, as its kernel gives them (linux_dirent64: u64 inode,
   u64 offset, u16 the entry's whole length, u8 type, the name with its terminator)."
  (let ((d (file-request f +hp-getdents+ "readdir" (file-on f (ash 64 10)))) (batch nil))
    (multiple-value-bind (vec at end) (dec-rest d)
      (setf (guest-file-ended f) (= at end))
      (loop while (< at end)
            do (when (< (- end at) 19) (short-result "readdir" (guest-file-name f)))
               (let ((len (le-uint vec (+ at 16) 2)))
                 (when (or (< len 19) (> len (- end at))) (short-result "readdir" (guest-file-name f)))
                 (let* ((name-end (or (position 0 vec :start (+ at 19) :end (+ at len)) (+ at len)))
                        (raw (subseq vec (+ at 19) name-end)))
                   (unless (or (equalp raw #(46)) (equalp raw #(46 46)))
                     (push (%make-dir-entry f (guest-string raw) raw (aref vec (+ at 18))) batch)))
                 (incf at len)))
      (setf (guest-file-listed f) (nconc (guest-file-listed f) (nreverse batch))))))

(defun guest-file-read-dir (f &optional (n 0))
  "The entries of a directory, without . and ..: at most n of them when n is positive (nil once there are no
   more), and else all that are left."
  (file-check f "readdir")
  (loop until (or (guest-file-ended f) (and (plusp n) (>= (length (guest-file-listed f)) n)))
        do (file-list f))
  (let* ((listed (guest-file-listed f))
         (take (if (plusp n) (min n (length listed)) (length listed))))
    (setf (guest-file-listed f) (nthcdr take listed))
    (subseq listed 0 take)))

;;; ---- Child processes, pipes, connections ----

(defstruct (child (:constructor %make-child (process pid)))
  "A program a host program's process started: a child process of it in the guest."
  process pid)

(defun process-start (p args &key (env nil env-p) dir stdin stdout stderr)
  "Start a program of the guest as a child of the process, with the process's user: args is the program and its
   arguments (a name without a slash is looked up in the PATH of the environment). env is the environment (not
   given: the one the process started with; () is an empty one), dir the working directory (nil: the process's);
   stdin, stdout and stderr are open guest-files of the process (nil: its own). The child lives on if the program returns without waiting
   for it."
  (let ((name (or (first args) "")))
    (flet ((failed (cause) (fail-path "exec" name cause)))
      (when (string= name "") (failed :enoent))
      (let ((payload (make-enc)))
        (loop for fd from 0 for file in (list stdin stdout stderr)
              do (cond ((null file) (enc-u32 payload fd))
                       ((or (not (eq (guest-file-process file) p)) (guest-file-closed file)) (failed :ebadf))
                       (t (enc-u32 payload (guest-file-fd file)))))
        (let ((env (if env-p env (hs-env (process-session p)))))
          (when (some (lambda (s) (find (code-char 0) s)) (append (list (or dir "")) args env)) (failed :einval))
          (let ((d (with-path-error ("exec" name)
                     (p-request p +hp-spawn+ (enc-strings (enc-strings (enc-string payload (or dir "")) args) env)))))
            (let ((pid (dec-u32 d)))
              (when (decoder-short d) (failed :eio))
              (%make-child p pid))))))))

(defun child-wait (c)
  "Wait for the child to end: nil when it exited with code 0, and else an exit-error is signaled. A child is
   waited for once."
  (let* ((d (with-call-error ("wait") (p-request (child-process c) +hp-wait+ (enc (child-pid c)))))
         (signaled (dec-u32 d)) (code (dec-u32 d)))
    (cond ((decoder-short d) (call-failed "wait" (make-errno :eio)))
          ((/= signaled 0) (error 'exit-error :code -1 :signal code))
          ((/= code 0) (error 'exit-error :code code))
          (t nil))))

(defun child-signal (c sig)
  "Send the child a signal: a number, or a name parse-signal reads."
  (let ((n (if (integerp sig) sig (parse-signal sig))))
    (with-call-error ("kill") (p-request (child-process c) +hp-kill+ (enc (child-pid c) n)))
    nil))

(defun process-pipe (p)
  "Make a pipe in the guest process: (values read-end write-end). With process-start it connects the process to
   a program it starts."
  (let* ((d (with-call-error ("pipe") (p-request p +hp-pipe+ (make-enc))))
         (r (dec-u32 d)) (w (dec-u32 d)))
    (when (decoder-short d) (call-failed "pipe" (make-errno :eio)))
    (values (%make-guest-file p r "|0") (%make-guest-file p w "|1"))))

(defun process-dial (p network address &key timeout)
  "Connect to an address through the guest's network, as the process: network and address as Go's net.Dial takes
   them (\"tcp\" \"example.com:443\"; \"unix\" and a guest path). timeout is in seconds (nil: as long as the
   guest's kernel waits). The connection is a guest-file of the process."
  (flet ((failed (cause)
           (error 'linux-error :message (format nil "dial ~a ~a: ~a" network address cause) :cause cause)))
    (when (or (find (code-char 0) network) (find (code-char 0) address)) (failed (make-errno :einval)))
    (let ((d (handler-case
                 (p-request p +hp-dial+ (enc-u64 (enc-string (enc-string (make-enc) network) address)
                                                 (if timeout (max 0 (round (* timeout 1000000000))) 0)))
               ((or errno process-gone) (e) (failed e)))))
      (let ((fd (dec-u32 d)))
        (when (decoder-short d) (failed (make-errno :eio)))
        (%make-guest-file p fd address)))))

;;; ---- A guest-file as a Lisp stream ----

(defclass guest-file-stream (octet-stream)
  ((file :initarg :file :reader guest-file-stream-file))
  (:documentation "A guest-file as a bivalent stream (see octet-stream). Closing the stream does not close the
   file."))

(defun guest-file-stream (f)
  "A stream on the guest-file f (format to a process's standard output, read-line from its standard input...)."
  (make-instance 'guest-file-stream :file f))

(defmethod octet-source-read ((s guest-file-stream) buf start end)
  (guest-file-read (guest-file-stream-file s) buf :start start :end end))

(defmethod octet-sink-write ((s guest-file-stream) buf start end)
  (guest-file-write (guest-file-stream-file s) buf :start start :end end))

;;; ---- Programs (go-linux's Program, installPrograms, runProgram) ----

(defstruct (program (:constructor make-program (&key path run)))
  "A program of the host that the guest runs as one of its own: the guest has an executable file at path (what
   was there is replaced, and directories above it are made), and each process that executes it calls run with
   its process, on a thread of its own. run's result, an integer, is the process's exit code (the guest sees its
   low 8 bits; anything else is 0). A run that signals ends the process with code 70 and the condition on the
   process's standard error. What run does on the host is the host's: the guest reaches the host only through
   what run hands over."
  path run)

(defconstant +default-max-host-programs+ 32
  "How many processes may run a host program at once on a machine made without :max-host-programs")

(defconstant +program-failed+ 70 "The exit code of a process whose program signaled (EX_SOFTWARE)")

(defun program-file (path)
  "The content of a program's file: the mark the guest's kernel knows, then the path."
  (utf8 (concatenate 'string +guest-magic+ path (string #\Newline))))

(defun guest-program-path (p)
  "The clean form of a program's guest path, or why it cannot be one."
  (unless (and (stringp p) (plusp (length p)) (char= (char p 0) #\/) (not (find (code-char 0) p))
               (< (length (utf8 p)) +max-guest-path+))
    (lerror "linux: program path ~s: not an absolute guest path" p))
  (let ((clean (clean-path p)))
    (when (string= clean "/") (lerror "linux: a program cannot replace the guest's root"))
    clean))

(defun resolve-programs (programs)
  "Check the programs before anything boots: a list of (clean-path . program)."
  (let ((out nil))
    (dolist (p programs (nreverse out))
      (unless (program-p p) (lerror "linux: ~s is not a program (make-program)" p))
      (let ((clean (guest-program-path (program-path p))))
        (unless (and (program-run p) (or (functionp (program-run p)) (fboundp (program-run p))))
          (lerror "linux: program ~s: no run function" clean))
        (when (assoc clean out :test #'string=) (lerror "linux: program path ~s: given twice" clean))
        (push (cons clean p) out)))))

(defparameter +install-program+ "mkdir -p \"${1%/*}/\" && rm -f \"$1\" && cat > \"$1\" && chmod 755 \"$1\"")

(defun remove-programs (m paths programs deadline)
  "Take the programs at paths away, those of the machine that m was restored from, but for those programs, m's own, will
   replace, and those where the guest has put something else since. One whose directory the path does not lead to any more, as a link was
   changed or lay in a mount, stays: it runs nothing."
  (dolist (path paths)
    (unless (assoc path programs :test #'string=)
      ;; A file: the guest may have put a pipe there, which nobody writes
      (prepare-guest m (format nil "remove the saved program ~a" path)
                     (program-command m "[ -f \"$1\" ] && cmp -s \"$1\" - && rm -f \"$1\"" path)
                     :stdin (program-file path) :deadline deadline :may-fail t))))

(defun remove-guest-end (m deadline)
  "Take away the guest's end, which the machine that m was restored from had for its programs. (install-guest-end puts it
   there again when something else needs it.)"
  (prepare-guest m "remove the saved machine's end of host programs"
                 (list "sh" "-c" +remove-guest-end+ "sh" +guest-end+ +guest-end-rule+) :deadline deadline))

(defun install-programs (m programs max &optional (deadline (deadline-from +prepare-timeout+)))
  "Put the programs' files in the booted guest and serve the processes that run them. programs is what
   resolve-programs returned."
  (setf (machine-program-paths m) (mapcar #'car programs)) ; for a snapshot
  (when programs
    (install-guest-end m deadline)
    (sb-thread:with-mutex ((machine-hp-lock m))
      (setf (machine-max-programs m) (if (and max (plusp max)) max +default-max-host-programs+))
      (loop for (path . p) in programs
            do (setf (gethash (octets-key (program-file path)) (machine-programs m)) (cons path p))))
    (serve-host-programs m)
    (loop for (path) in programs
          ;; The path is removed first: writing through a symbolic link there would replace the file it points to.
          do (prepare-guest m (format nil "program ~a" path) (program-command m +install-program+ path)
                            :stdin (program-file path) :deadline deadline))))

(defun serve-host-programs (m)
  "Serve the guest processes that run host programs (or a guest-fs's process), once for a machine."
  (sb-thread:with-mutex ((machine-hp-lock m))
    (unless (machine-serving m)
      (check-live m)
      (handler-case (vsock-listen (ks-vsock (machine-state m)) +hp-port+ (lambda (c) (run-program m c)))
        (vsock-error () (check-live m) (lerror "linux: the guest's vsock is closed")))
      (setf (machine-serving m) t))))

(defun run-program (m c)
  "Serve one guest process that executed a file the guest's kernel hands to the host: a guest-fs's process, or a
   program's."
  (let ((s (handler-case (hp-accept (vsock-hp-conn c))
             (serious-condition () (ignore-errors (vsock-reset c)) (return-from run-program))))
        waiter entry admitted)
    (sb-thread:with-mutex ((machine-hp-lock m))
      (setf waiter (gethash (hs-file s) (machine-fs-waiters m)))
      ;; A guest-fs's file starts one process: any later one is refused.
      (remhash (hs-file s) (machine-fs-waiters m))
      (setf entry (gethash (hs-file s) (machine-programs m)))
      (when (and entry (not waiter) (< (machine-running m) (machine-max-programs m)))
        (incf (machine-running m))
        (setf admitted t)))
    (cond (waiter (fs-waiter-serve waiter s c))
          ((null entry)
           (hp-exit s +hp-cannot-run+ (format nil "go-linux: the file is not a program of this machine's host~%")))
          ((not admitted)
           (hp-exit s +hp-cannot-run+
                    (format nil "go-linux: ~a: the machine runs as many host programs as Limits.MaxHostPrograms allows~%"
                            (car entry))))
          (t (unwind-protect (run-hosted s (car entry) (cdr entry))
               (sb-thread:with-mutex ((machine-hp-lock m)) (decf (machine-running m))))))))

(defun run-hosted (s path program)
  (hp-serve s)
  ;; The process ends however run is left (a restart, a thread's end): with code 70 unless run returned.
  (let ((status +program-failed+) (message (format nil "~a: the program did not return~%" path)))
    (unwind-protect
         (multiple-value-setq (status message)
           (block run
             (handler-bind ((serious-condition
                              (lambda (e)
                                (return-from run
                                  (values +program-failed+
                                          (or (ignore-errors (format nil "~a: ~a~%" path e))
                                              (format nil "~a: the program failed~%" path)))))))
               (let ((code (funcall (program-run program) (make-process-of s))))
                 (values (if (integerp code) (ldb (byte 32 0) code) 0) "")))))
      (hp-exit s status message))))

;;; ---- The guest's files from the host (go-linux's Machine.FS) ----

(defstruct (fs-waiter (:constructor make-fs-waiter ()))
  "A guest-fs's process: waited for from the moment its file is in the guest until it starts, and kept until the
   guest-fs is closed."
  (lock (sb-thread:make-mutex :name "guest-fs"))
  (cv (sb-thread:make-waitqueue))
  (process nil) (exited nil) (done nil))

(defun fs-waiter-serve (w s c)
  "Hand the process, whose session s is on the connection c, to its guest-fs and keep it until the guest-fs is closed
   or the process ends."
  (hp-serve s)
  (sb-thread:with-mutex ((fs-waiter-lock w))
    (setf (fs-waiter-process w) (make-process-of s))
    (sb-thread:condition-broadcast (fs-waiter-cv w)))
  ;; The session's end is told through its own lock: look at both
  (loop until (or (sb-thread:with-mutex ((fs-waiter-lock w)) (fs-waiter-done w))
                  (sb-thread:with-mutex ((hs-lock s)) (hs-done s)))
        do (sb-thread:with-mutex ((fs-waiter-lock w))
             (unless (fs-waiter-done w) (timed-wait (fs-waiter-cv w) (fs-waiter-lock w) (+ (now-seconds) 0.5)))))
  ;; A process that was stopped takes nothing more, and a write to it may hold the connection: the end of the
  ;; connection lets go of all that wait for it
  (let ((exit (spawn (lambda () (hp-exit s 0 "")))))
    (when (eq :timeout (nth-value 1 (join exit :timeout 3))) (vsock-reset c))))

(defstruct (guest-fs (:constructor %make-guest-fs (machine process waiter exited &optional (root ""))))
  "A machine's file system as its programs see it, read and written in place, in the guest, as root: an fs (the
   fs-* generic functions) whose names are io/fs names. Close it with guest-fs-close. It can be the fs of another
   machine's mount; guest-fs-sub gives one of its directories as such an fs."
  machine process waiter exited
  ;; The guest's path of ".", empty for the guest's root
  root)

(defun random-hex (n)
  (let ((b (make-array n :element-type '(unsigned-byte 8))))
    ;; An interrupt while it is opened or closed would leave it open. Reading it does not wait
    (sb-sys:without-interrupts
      ;; Not a type that the defaults may have: there is no /dev/urandom.lisp
      (with-open-file (in (make-pathname :type :unspecific :defaults "/dev/urandom") :element-type '(unsigned-byte 8))
        (read-sequence b in)))
    (format nil "~(~{~2,'0x~}~)" (coerce b 'list))))

(defun machine-fs (m &key timeout)
  "Open the machine's file system. It starts a guest process, which takes about as long as an exec and lives until
   guest-fs-close. timeout (seconds) bounds the start."
  (check-live m)
  (guest-end-bytes)
  (let* ((deadline (deadline-from timeout))
         ;; The process runs a host program's file made for this guest-fs alone: the host serves the first process
         ;; that sends its content, and the file is gone once that one has started. Its name is no secret (ls / shows
         ;; it), and a guest process can connect to the host's port and claim to be anyone, so the content holds a
         ;; secret line besides the name; the file is root's and nobody else may read it.
         (name (format nil "/.go-linux-fs-~a" (random-hex 16)))
         (file (concatenate 'octets (program-file name) (utf8 (format nil "~a~%" (random-hex 32)))))
         (where (concatenate 'string (machine-root m) name))
         (key (octets-key file))
         (w (make-fs-waiter)))
    (flet ((failed (e)
             (sb-thread:with-mutex ((machine-hp-lock m)) (remhash key (machine-fs-waiters m)))
             (sb-thread:with-mutex ((fs-waiter-lock w))
               (setf (fs-waiter-done w) t)
               (sb-thread:condition-broadcast (fs-waiter-cv w)))
             (unless (machine-result m) (ignore-errors (run-system m (list "rm" "-f" where))))
             (if (typep e '(or machine-stopped deadline-exceeded))
                 (error e)
                 (error 'linux-error :message (format nil "linux: FS: ~a" e) :cause e))))
      (handler-case
          (progn
            (install-guest-end m deadline)
            (serve-host-programs m)
            (sb-thread:with-mutex ((machine-hp-lock m)) (setf (gethash key (machine-fs-waiters m)) w))
            (run-system m (list "sh" "-c" "umask 077 && rm -f \"$1\" && cat > \"$1\" && chmod 700 \"$1\"" "sh" where)
                        :stdin file :deadline deadline)
            (let* ((stderr (make-obuf))
                   (c (%make-cmd :machine m :args (rooted-command m (list name)) :stderr (obuf-sink stderr))))
              (cmd-start-session c (cmd-args c) nil "/" "root" nil deadline)
              (let ((exited (spawn (lambda ()
                                     (ignore-errors (%cmd-wait c nil))
                                     (sb-thread:with-mutex ((fs-waiter-lock w))
                                       (setf (fs-waiter-exited w) t)
                                       (sb-thread:condition-broadcast (fs-waiter-cv w)))))))
                (sb-thread:with-mutex ((fs-waiter-lock w))
                  (loop until (or (fs-waiter-process w) (fs-waiter-exited w) (past-p deadline))
                        do (timed-wait (fs-waiter-cv w) (fs-waiter-lock w) deadline)))
                (cond ((fs-waiter-process w)
                       ;; The file is a leftover once the process runs
                       (ignore-errors (run-system m (list "rm" "-f" where)))
                       (%make-guest-fs m (fs-waiter-process w) w exited))
                      ((fs-waiter-exited w)
                       (check-live m)
                       (lerror "the guest process ended: ~a"
                               (string-trim '(#\Space #\Tab #\Newline) (obuf-string stderr))))
                      (t (ignore-errors (session-close (cmd-process c)))
                         (error 'deadline-exceeded))))))
        (error (e) (failed e))))))

(defun guest-fs-close (f)
  "End the guest-fs's guest process. Files opened through it stop working, and so do its mounts in other machines
   and what guest-fs-sub made of it. Closing again does nothing. It waits for the process to end, which one that
   was stopped (SIGSTOP) does not before its machine does."
  (let ((w (guest-fs-waiter f)))
    (sb-thread:with-mutex ((fs-waiter-lock w))
      (setf (fs-waiter-done w) t)
      (sb-thread:condition-broadcast (fs-waiter-cv w))))
  (join (guest-fs-exited f))
  nil)

(defun guest-fs-closed (f)
  "Whether it, or what it was made of by guest-fs-sub, was closed."
  (let ((w (guest-fs-waiter f))) (sb-thread:with-mutex ((fs-waiter-lock w)) (fs-waiter-done w))))

(defun guest-fs-sub (f name)
  "The directory name (an io/fs name) of the guest-fs f as a guest-fs of its own, for a mount of that directory alone.
   Whether it is there is not looked at. It works through f's guest process: closing either closes both. Names lead
   no further up than the directory, but it is no wall: a program that can write there can reach the machine's other
   files through symbolic links it makes."
  (let ((path (io-guest-path f "sub" name)))
    (%make-guest-fs (guest-fs-machine f) (guest-fs-process f) (guest-fs-waiter f) (guest-fs-exited f) (if (string= path "/") "" path))))

;;; io/fs names: slash-separated, without a leading slash, from the root ("." is the root).

(defun below-root (f path)
  "The guest's path of a path from f's root."
  (let ((root (guest-fs-root f)))
    (cond ((string= root "") path) ((string= path "/") root) (t (concatenate 'string root path)))))

(defun io-guest-path (f op name)
  "The guest path of an io/fs name of f; a name that is not one fails as EINVAL, the guest not asked."
  (handler-case (below-root f (io-name-path name))
    (errno () (fail-path op name :einval))))

(defmacro with-io-name ((name &optional new) &body body)
  "Run body; a path-error names the io/fs names it was asked by."
  (let ((e (gensym "E")))
    `(handler-case (progn ,@body)
       (path-error (,e)
         (error 'path-error :op (path-error-op ,e) :path ,name :new-path ,new :cause (linux-error-cause ,e))))))

(defun stat-info (name st)
  (make-file-info :name name
                  :type (case (guest-stat-type st) ((:directory :symlink) (guest-stat-type st)) (t :file))
                  :mode (logand (guest-stat-mode st) #o777) :size (guest-stat-size st)
                  :mtime (guest-stat-mtime st)
                  ;; Files of different file systems of the guest often have the same number
                  :ino (if (zerop (guest-stat-ino st)) 0 (p9-inode name (guest-stat-ino st) (guest-stat-dev st)))))

(defun guest-fs-stat (f name)
  "Describe a file, following a symbolic link (a guest-stat)."
  (let ((p (io-guest-path f "stat" name)))
    (with-io-name (name)
      (let ((st (process-stat (guest-fs-process f) p)))
        (setf (guest-stat-name st) (base-name name))
        st))))

(defun guest-fs-lstat (f name)
  "Describe a file, a symbolic link as itself (a guest-stat)."
  (let ((p (io-guest-path f "lstat" name)))
    (with-io-name (name)
      (let ((st (process-lstat (guest-fs-process f) p)))
        (setf (guest-stat-name st) (base-name name))
        st))))

(defmethod fs-stat ((f guest-fs) name)
  ;; The root is a directory also when a link leads to it
  (stat-info (base-name name) (if (string= name ".") (guest-fs-stat f name) (guest-fs-lstat f name))))

(defun guest-fs-read-dir (f name)
  "The entries of a directory, sorted by name, as (name . guest-stat) of each (a symbolic link as itself)."
  (let ((p (io-guest-path f "readdir" name)))
    (with-io-name (name)
      (let ((dir (process-open (guest-fs-process f) p)) (ok nil))
        (unwind-protect
             ;; An entry removed since it was listed is left out
             (prog1 (sort (loop for e in (guest-file-read-dir dir)
                                for info = (handler-case (dir-entry-info e)
                                             (path-error (c) (if (error-is c :enoent) nil (error c))))
                                when info collect (cons (dir-entry-name e) info))
                          #'string< :key #'car)
               (setf ok t))
          (if ok (guest-file-close dir) (ignore-errors (guest-file-close dir))))))))

(defmethod fs-read-dir ((f guest-fs) name)
  (mapcar (lambda (e) (stat-info (car e) (cdr e))) (guest-fs-read-dir f name)))

(defmethod fs-open-file ((f guest-fs) name)
  (let ((p (io-guest-path f "open" name)))
    (with-io-name (name)
      (let ((file (process-open (guest-fs-process f) p)) (ok nil))
        (unwind-protect (prog1 (guest-file-read-all file) (setf ok t))
          (if ok (guest-file-close file) (ignore-errors (guest-file-close file))))))))

(defmethod fs-read-link ((f guest-fs) name)
  (let ((p (io-guest-path f "readlink" name)))
    (with-io-name (name) (process-readlink (guest-fs-process f) p))))

(defmethod fs-write-file ((f guest-fs) name octets perm)
  (let ((p (io-guest-path f "open" name)))
    (with-io-name (name)
      (let ((file (process-open-file (guest-fs-process f) p (logior +o-wronly+ +o-create+ +o-trunc+) perm))
            (ok nil))
        (unwind-protect (progn (guest-file-write file octets) (setf ok t))
          (if ok (guest-file-close file) (ignore-errors (guest-file-close file))))
        nil))))

(defmethod fs-mkdir ((f guest-fs) name perm)
  (let ((p (io-guest-path f "mkdir" name)))
    (with-io-name (name) (process-mkdir (guest-fs-process f) p perm))))

(defmethod fs-remove ((f guest-fs) name)
  (let ((p (io-guest-path f "remove" name)))
    (with-io-name (name) (process-remove (guest-fs-process f) p))))

(defmethod fs-rename ((f guest-fs) old new)
  (let ((from (io-guest-path f "rename" old)) (to (io-guest-path f "rename" new)))
    (with-io-name (old new) (process-rename (guest-fs-process f) from to))))

(defmethod fs-symlink ((f guest-fs) target name)
  ;; The target is stored as given: the guest resolves it, from the link's directory or the root.
  (let ((p (io-guest-path f "symlink" name)))
    (with-io-name (target name) (process-symlink (guest-fs-process f) target p))))

(defmethod fs-link ((f guest-fs) old new)
  (let ((from (io-guest-path f "link" old)) (to (io-guest-path f "link" new)))
    (with-io-name (old new) (process-link (guest-fs-process f) from to))))

(defmethod fs-chmod ((f guest-fs) name mode)
  (let ((p (io-guest-path f "chmod" name)))
    (with-io-name (name) (process-chmod (guest-fs-process f) p mode))))

(defmethod fs-chtimes ((f guest-fs) name atime mtime)
  (let ((p (io-guest-path f "chtimes" name)))
    (with-io-name (name) (process-chtimes (guest-fs-process f) p atime mtime))))

;;; ---- A guest-fs as another machine's mount ----
;;;
;;; The server reads and writes the files in place, as a host-dir's (go-linux goes through its fs-* methods, which
;;; know whole files only). A failure is a path-error of the guest's errno, or of process-gone: EIO.

(defmethod p9-fs-of ((f guest-fs))
  (when (or (guest-fs-closed f) (process-gone-p (guest-fs-process f))) (lerror "linux: mount: the other machine's file system is closed"))
  f)

(defun guest-attr (st)
  "The p9-attr of a guest-stat. What is no file, directory or link shows as a file, which cannot be opened."
  (let ((type (case (guest-stat-type st) (:directory :dir) (:symlink :symlink) (t :file))))
    (make-p9-attr :type type :mode (logand (guest-stat-mode st) #o777) :size (if (eq type :dir) 0 (max 0 (guest-stat-size st)))
                  :nlink (guest-stat-nlink st) :ino (guest-stat-ino st) :dev (guest-stat-dev st)
                  :atime (ns-of (guest-stat-atime st)) :mtime (ns-of (guest-stat-mtime st)) :ctime (ns-of (guest-stat-ctime st)))))

(defun fs-path-stat (f path)
  (let ((p (guest-fs-process f)) (name (below-root f path)))
    (if (string= path "/") (process-stat p name) (process-lstat p name))))

(defun check-regular (st)
  (case (guest-stat-type st) (:file) (:directory (p9-fail :eisdir)) (:symlink (p9-fail :eloop)) (t (p9-fail :eperm))))

(defun open-regular (f path flags)
  "Open the regular file at path. What is there is looked at first, as opening a FIFO has effects, and again once it is open."
  (check-regular (fs-path-stat f path))
  (let ((file (process-open-file (guest-fs-process f) (below-root f path) (logior flags +o-nofollow+ +o-nonblock+))))
    (handler-case (progn (check-regular (guest-file-stat file)) file)
      (error (e) (ignore-errors (guest-file-close file)) (error e)))))

(defun open-directory (f path)
  (process-open-file (guest-fs-process f) (below-root f path)
                     (logior +o-rdonly+ +o-directory+ (if (string= path "/") 0 +o-nofollow+))))

(defun set-perm (f path type perm)
  "Set the permission bits of what is at path, of this type: through a descriptor, as a name could have become a link."
  (let ((file (if (eq type :directory) (open-directory f path) (open-regular f path +o-rdonly+))))
    (unwind-protect (guest-file-chmod file (logand perm #o777)) (ignore-errors (guest-file-close file)))))

(defmethod p9-stat ((f guest-fs) path) (guest-attr (fs-path-stat f path)))

(defmethod p9-read-dir ((f guest-fs) path)
  (let ((dir (open-directory f path)))
    (unwind-protect
         (sort (loop for e in (guest-file-read-dir dir)
                     for name = (dir-entry-name e)
                     ;; A name that is not UTF-8 is left out, and one that went away since
                     for attr = (and (equalp (utf8 name) (dir-entry-raw e))
                                     (handler-case (guest-attr (dir-entry-info e))
                                       (path-error (c) (if (typep (linux-error-cause c) 'errno) nil (error c)))))
                     when attr collect (make-p9-dirent :name name :type (pa-type attr) :ino (pa-ino attr) :dev (pa-dev attr)))
               #'string< :key #'pd-name)
      (ignore-errors (guest-file-close dir)))))

(defmethod p9-open ((f guest-fs) path read write truncate append)
  (declare (ignore append))           ; the mounting guest's business: its kernel places each write at the end
  (let ((file (open-regular f path (cond ((and read write) +o-rdwr+) (write +o-wronly+) (t +o-rdonly+)))))
    (handler-case (progn (when truncate (guest-file-truncate file 0)) file)
      (error (e) (ignore-errors (guest-file-close file)) (error e)))))

;; The mounting guest has applied its umask: the process's own must take nothing more away

(defmethod p9-create ((f guest-fs) path perm)
  (let* ((perm (logand perm #o777))
         (file (process-open-file (guest-fs-process f) (below-root f path) (logior +o-rdwr+ +o-create+ +o-excl+) perm)))
    (handler-case (progn (guest-file-chmod file perm) file)
      (error (e) (ignore-errors (guest-file-close file)) (error e)))))

(defmethod p9-mkdir ((f guest-fs) path perm)
  (process-mkdir (guest-fs-process f) (below-root f path) (logand perm #o777))
  (set-perm f path :directory perm)
  nil)

(defmethod p9-symlink ((f guest-fs) path target) (process-symlink (guest-fs-process f) target (below-root f path)))

(defmethod p9-readlink ((f guest-fs) path)
  (multiple-value-bind (vec start end) (dec-rest (on-path (guest-fs-process f) (below-root f path) +hp-readlinkat+ "readlink" (from-dir)))
    (handler-case (sb-ext:octets-to-string vec :external-format '(:utf-8 :replacement nil) :start start :end end)
      (error () (p9-fail :eilseq)))))

(defmethod p9-remove ((f guest-fs) path dir)
  (let ((p (guest-fs-process f)) (name (below-root f path)))
    (if dir (process-rmdir p name) (process-unlink p name))))

(defmethod p9-rename ((f guest-fs) from to) (process-rename (guest-fs-process f) (below-root f from) (below-root f to)))
(defmethod p9-link ((f guest-fs) target path) (process-link (guest-fs-process f) (below-root f target) (below-root f path)))

(defmethod p9-setattr ((f guest-fs) path change)
  (let ((p (guest-fs-process f)) (name (below-root f path)) (type (guest-stat-type (fs-path-stat f path))))
    (flet ((seconds (ns) (and ns (/ ns 1000000000))))
      (when (ps-size change)
        (when (eq type :symlink) (p9-fail :einval))
        (let ((file (open-regular f path +o-wronly+)))
          (unwind-protect (guest-file-truncate file (ps-size change)) (ignore-errors (guest-file-close file)))))
      ;; A link has no mode of its own on Linux, and its target is not this request's to change
      (when (and (ps-mode change) (not (eq type :symlink))) (set-perm f path type (ps-mode change)))
      (when (or (ps-atime change) (ps-mtime change))
        (funcall (if (string= path "/") #'process-chtimes #'process-lchtimes) p name (seconds (ps-atime change)) (seconds (ps-mtime change))))))
  nil)

;; The guest's end has no request for it
(defmethod p9-statfs ((f guest-fs)) (make-p9-statfs))

(defmethod pf-read-at ((f guest-file) buf start end offset) (guest-file-read-at f buf offset :start start :end end))
(defmethod pf-write-at ((f guest-file) buf start end offset) (guest-file-write-at f buf offset :start start :end end))
(defmethod pf-stat ((f guest-file)) (guest-attr (guest-file-stat f)))
(defmethod pf-truncate ((f guest-file) size) (guest-file-truncate f size))
(defmethod pf-sync ((f guest-file)) (guest-file-sync f))
(defmethod pf-close ((f guest-file)) (guest-file-close f))
