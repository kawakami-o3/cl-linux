;;;; Tests of the 9P2000.L server (p9.lisp) over host directories and fs-* file systems (hostfs.lisp): the same
;;;; checks as go-linux's internal/p9 tests (server_test.go, session_test.go, files_test.go and names_test.go, with
;;;; protocol_test.go's helpers). No kernel is booted: a test client speaks 9P to p9-serve over an in-memory pipe
;;;; (the Go tests use net.Pipe). Temporary directories go to $TMPDIR/p9-test-PID/ and are removed at the end.
;;;;
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/p9-test.lisp
(in-package :cl-linux)

(setf *print-pretty* nil)               ; one line per check

(defvar *fails* 0)
(defvar *count* 0)
(defvar *test* "" "The name of the Go test running, for the check lines.")

(defun expect (name ok &optional detail)
  (incf *count*)
  (if ok
      (format t "~&ok   ~a: ~a~%" *test* name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~a~@[ (~a)~]~%" *test* name detail)))
  (finish-output)
  ok)

(defmacro check (name form)
  (let ((n (gensym "NAME")) (e (gensym "ERROR")))
    `(let ((,n "?"))
       (handler-case (progn (setf ,n ,name) (expect ,n ,form))
         (no-host-dirs (,e) (error ,e))  ; the test is skipped
         (error (,e) (expect ,n nil (princ-to-string ,e)))))))

;;; ---- Test runs and their cleanups ----

(defvar *skipped* 0 "Tests that need host directories, on an operating system without")
(defvar *cleanups* nil "What the running test undoes when it ends, last first.")
(defun cleanup (fn) (push fn *cleanups*))

(defun run-test (fn)
  "Run one test function. An error ends the test (as Go's t.Fatal) and counts as one failure."
  (let ((*test* (string-downcase (symbol-name fn))) (*cleanups* nil))
    (unwind-protect
         (handler-case (funcall fn)
           (no-host-dirs (e) (incf *skipped*) (format t "~&skip ~a: ~a~%" *test* e))
           (error (e) (expect "the test ran to its end" nil (princ-to-string e))))
      (dolist (f *cleanups*)
        (handler-case (funcall f)
          (error (e) (expect "cleanup" nil (princ-to-string e))))))))

(defparameter *tmp*
  (format nil "~a/p9-test-~d/" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")) (sb-posix:getpid)))
(defvar *tmp-count* 0)

(defun temp-dir ()
  "A new empty directory (without a trailing slash), as Go's t.TempDir."
  (let ((dir (format nil "~a~d" *tmp* (incf *tmp-count*))))
    (ensure-directories-exist (format nil "~a/" dir))
    dir))

;;; ---- An in-memory connection (Go's net.Pipe) ----

(defconstant +wait-seconds+ 20 "How long the client waits for the server before the test fails")

(defstruct (byteq (:constructor make-byteq ()))
  "Bytes sent one way and not read yet."
  (data (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (head 0))

(defun byteq-size (q) (- (fill-pointer (byteq-data q)) (byteq-head q)))

(defun byteq-put (q buf start end)
  (loop for i from start below end do (vector-push-extend (aref buf i) (byteq-data q))))

(defun byteq-take (q buf start end)
  (let ((n (min (- end start) (byteq-size q))))
    (replace buf (byteq-data q) :start1 start :end1 (+ start n) :start2 (byteq-head q))
    (incf (byteq-head q) n)
    (when (= (byteq-head q) (fill-pointer (byteq-data q)))
      (setf (fill-pointer (byteq-data q)) 0 (byteq-head q) 0))
    n))

(defstruct (test-pipe (:constructor make-test-pipe ()))
  "Both directions of one connection. closed is set when either end closes it; reset when the server reset it."
  (lock (sb-thread:make-mutex :name "test pipe")) (cv (sb-thread:make-waitqueue))
  (to-server (make-byteq)) (to-client (make-byteq)) closed reset)

(defun pipe-server-conn (p)
  "The server's end: reads see the bytes sent before the close, then the end."
  (let ((lock (test-pipe-lock p)) (cv (test-pipe-cv p)))
    (make-p9-conn
     (lambda (buf start end)
       (sb-thread:with-mutex (lock)
         (loop until (or (plusp (byteq-size (test-pipe-to-server p))) (test-pipe-closed p))
               do (sb-thread:condition-wait cv lock))
         (if (plusp (byteq-size (test-pipe-to-server p)))
             (byteq-take (test-pipe-to-server p) buf start end)
             0)))
     (lambda (buf start end)
       (sb-thread:with-mutex (lock)
         (when (test-pipe-closed p) (error 'vsock-error :kind :closed))
         (byteq-put (test-pipe-to-client p) buf start end)
         (sb-thread:condition-broadcast cv)))
     (lambda ()
       (sb-thread:with-mutex (lock)
         (setf (test-pipe-reset p) t (test-pipe-closed p) t)
         (sb-thread:condition-broadcast cv))))))

(defun pipe-wait (p pred)
  "Wait (lock held) until pred is true, for at most +wait-seconds+."
  (let ((deadline (+ (get-internal-real-time) (* +wait-seconds+ internal-time-units-per-second))))
    (loop until (funcall pred)
          do (when (>= (get-internal-real-time) deadline)
               (error "the server did not answer in ~d seconds" +wait-seconds+))
             (sb-thread:condition-wait (test-pipe-cv p) (test-pipe-lock p) :timeout 1))))

;;; ---- The client (protocol_test.go's client) ----

(defstruct (client (:constructor make-client (pipe thread)))
  pipe thread (tag 0))

(defun client-send (c octets)
  (let ((p (client-pipe c)))
    (sb-thread:with-mutex ((test-pipe-lock p))
      (when (test-pipe-closed p) (error "send: the connection is closed"))
      (byteq-put (test-pipe-to-server p) octets 0 (length octets))
      (sb-thread:condition-broadcast (test-pipe-cv p)))))

(defun client-receive (c n)
  "n bytes from the server, or an error if the connection ends first."
  (let ((p (client-pipe c)) (buf (make-array n :element-type '(unsigned-byte 8))) (at 0))
    (sb-thread:with-mutex ((test-pipe-lock p))
      (loop while (< at n)
            do (pipe-wait p (lambda () (or (plusp (byteq-size (test-pipe-to-client p))) (test-pipe-closed p))))
               (when (zerop (byteq-size (test-pipe-to-client p)))
                 (error "reply: the connection ended~:[~; (reset by the server)~]" (test-pipe-reset p)))
               (incf at (byteq-take (test-pipe-to-client p) buf at n))))
    buf))

(defun client-close (c)
  (let ((p (client-pipe c)))
    (sb-thread:with-mutex ((test-pipe-lock p))
      (setf (test-pipe-closed p) t)
      (sb-thread:condition-broadcast (test-pipe-cv p)))))

(defun client-wait-done (c)
  "Wait until the server is done with the connection: true if it is."
  (handler-case (progn (sb-thread:join-thread (client-thread c) :default nil :timeout +wait-seconds+)
                       (not (sb-thread:thread-alive-p (client-thread c))))
    (error () nil)))

(defun client-wait-reset (c)
  "Wait until the server reset the connection (Go's <-c.reset): true if it did."
  (let ((p (client-pipe c)))
    (sb-thread:with-mutex ((test-pipe-lock p))
      (handler-case (progn (pipe-wait p (lambda () (test-pipe-reset p))) t)
        (error () nil)))))

(defun connect (server)
  "A connection the server serves until the test ends (Go's connect and serveConn)."
  (let* ((p (make-test-pipe))
         (thread (sb-thread:make-thread (lambda () (p9-serve server (pipe-server-conn p))) :name "p9 serve"))
         (c (make-client p thread)))
    (cleanup (lambda ()
               (client-close c)
               (unless (client-wait-done c) (error "the server still serves a closed connection"))))
    c))

(defun msg (fields)
  "A message body from fields: :u8 :u16 :u32 :u64 then an integer, :s then a string (length-prefixed UTF-8), :b
   then octets (length-prefixed), :raw then octets or a string (as they are)."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (labels ((int (n v) (dotimes (i n) (vector-push-extend (ldb (byte 8 (* 8 i)) v) out)))
             (bytes (b) (loop for x across b do (vector-push-extend x out)))
             (octets (v) (if (stringp v) (sb-ext:string-to-octets v :external-format :utf-8) v)))
      (loop while fields
            do (let ((k (pop fields)) (v (pop fields)))
                 (ecase k
                   (:u8 (int 1 v)) (:u16 (int 2 v)) (:u32 (int 4 v)) (:u64 (int 8 v))
                   ((:s :b) (let ((b (octets v))) (int 2 (length b)) (bytes b)))
                   (:raw (bytes (octets v)))))))
    (coerce out 'octets)))

(defun le (b start n) (loop for i below n sum (ash (aref b (+ start i)) (* 8 i))))

(defun c-call (c typ fields)
  "Send one request; the reply's type and body."
  (let* ((body (msg fields))
         (tag (setf (client-tag c) (ldb (byte 16 0) (1+ (client-tag c)))))
         (req (msg (list :u32 (+ 7 (length body)) :u8 typ :u16 tag :raw body))))
    (client-send c req)
    (let ((head (client-receive c 7)))
      (unless (= (le head 5 2) tag) (error "reply tag ~d, want ~d" (le head 5 2) tag))
      (values (aref head 4) (client-receive c (- (le head 0 4) 7))))))

(defun errno-of-reply (typ body)
  (if (and (= typ +rlerror+) (>= (length body) 4)) (le body 0 4) 0))

(defun c-ok (c typ &rest fields)
  "Send a request that must succeed (else the test ends); the reply's body."
  (multiple-value-bind (got body) (c-call c typ fields)
    (unless (= got (1+ typ))
      (error "request ~d answered with ~d (errno ~d)" typ got (errno-of-reply got body)))
    body))

(defun c-fails (c want typ &rest fields)
  "Send a request that must be answered with the error want (a key)."
  (multiple-value-bind (got body) (c-call c typ fields)
    (expect (format nil "request ~d ~s fails with ~(~a~)" typ (subseq fields 0 (min 6 (length fields))) want)
            (and (= got +rlerror+) (= (errno-of-reply got body) (errno-value want)))
            (format nil "answered with ~d, errno ~d; want ~d" got (errno-of-reply got body) (errno-value want)))))

(defun c-fails-with-some-errno (c typ &rest fields)
  (multiple-value-bind (got body) (c-call c typ fields)
    (expect (format nil "request ~d fails" typ) (and (= got +rlerror+) (/= 0 (errno-of-reply got body)))
            (format nil "answered with ~d" got))))

(defun c-attach (c export)
  "Open a session on the export, with fid 0 at its root."
  (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
  (c-ok c +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0))

;;; Reading replies (protocol_test.go's fields).

(defstruct (rfields (:constructor fields-of (b))) b (at 0))

(defun f-take (f n)
  (let ((b (rfields-b f)) (at (rfields-at f)))
    (when (> (+ at n) (length b)) (error "the reply ends ~d bytes early" (- (+ at n) (length b))))
    (setf (rfields-at f) (+ at n))
    (subseq b at (+ at n))))
(defun f-int (f n) (le (f-take f n) 0 n))
(defun f-u8 (f) (f-int f 1))
(defun f-u16 (f) (f-int f 2))
(defun f-u32 (f) (f-int f 4))
(defun f-u64 (f) (f-int f 8))
(defun text (octets) (map 'string #'code-char octets))
(defun f-str (f) (text (f-take f (f-u16 f))))
(defun f-qid (f) (list (f-u8 f) (f-u32 f) (f-u64 f)))
(defun f-time (f) (let* ((sec (f-u64 f)) (nsec (f-u64 f))) (+ (* sec 1000000000) nsec)))
(defun f-rest (f) (- (length (rfields-b f)) (rfields-at f)))

(defun qid-typ (q) (first q))
(defun qid-version (q) (second q))
(defun qid-path (q) (third q))

(defun c-walk (c fid newfid &rest names)
  "Walk fid to newfid through names: the qids."
  (let ((f (fields-of (apply #'c-ok c +twalk+ :u32 fid :u32 newfid :u16 (length names)
                             (loop for n in names append (list :s n))))))
    (loop repeat (f-u16 f) collect (f-qid f))))

(defstruct gattr valid qid mode uid gid nlink rdev size block-size blocks atime mtime ctime)

(defun c-getattr (c fid)
  (let ((f (fields-of (c-ok c +tgetattr+ :u32 fid :u64 #x7ff))))
    (make-gattr :valid (f-u64 f) :qid (f-qid f) :mode (f-u32 f) :uid (f-u32 f) :gid (f-u32 f)
                :nlink (f-u64 f) :rdev (f-u64 f) :size (f-u64 f) :block-size (f-u64 f) :blocks (f-u64 f)
                :atime (f-time f) :mtime (f-time f) :ctime (f-time f))))

(defstruct dent qid offset typ name)

(defun c-readdir (c fid offset count)
  (let* ((f (fields-of (c-ok c +treaddir+ :u32 fid :u64 offset :u32 count)))
         (data (fields-of (f-take f (f-u32 f)))))
    (loop while (plusp (f-rest data))
          collect (make-dent :qid (f-qid data) :offset (f-u64 data) :typ (f-u8 data) :name (f-str data)))))

(defun c-read (c fid offset count)
  (let ((f (fields-of (c-ok c +tread+ :u32 fid :u64 offset :u32 count))))
    (text (f-take f (f-u32 f)))))

(defun setattr-req (fid valid mode size &optional atime mtime)
  "The fields of a Tsetattr; times are Unix nanoseconds (nil sends zeros)."
  (flet ((sec (ns) (if ns (floor ns 1000000000) 0)) (nsec (ns) (if ns (mod ns 1000000000) 0)))
    (list :u32 fid :u32 valid :u32 mode :u32 0 :u32 0 :u64 size
          :u64 (sec atime) :u64 (nsec atime) :u64 (sec mtime) :u64 (nsec mtime))))

;;; More of the protocol's numbers the tests send.
(defconstant +open-read-write+ 2)
(defconstant +setattr-uid+ 2)
(defconstant +setattr-gid+ 4)

;;; ---- The host's files ----

(defun host-path (root name) (format nil "~a/~a" root name))

(defun write-host-file (root name data)
  (with-open-file (out (host-path root name) :direction :output :element-type '(unsigned-byte 8)
                                             :if-exists :supersede)
    (write-sequence (sb-ext:string-to-octets data :external-format :utf-8) out))
  (sb-posix:chmod (host-path root name) #o644))

(defun host-content (root name)
  (with-open-file (in (host-path root name) :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence b in)
      (text b))))

(defun mkdirs (root &rest names)
  (dolist (name names)
    (let ((path root))
      (loop for part in (uiop:split-string name :separator "/")
            do (setf path (format nil "~a/~a" path part))
               (handler-case (sb-posix:mkdir path #o755)
                 (sb-posix:syscall-error (e) (unless (= (sb-posix:syscall-errno e) sb-posix:eexist) (error e))))))))

(defun host-symlink (root name target) (sb-posix:symlink target (host-path root name)))

(defun host-remove (root name)
  "Remove a file or an empty directory (Go's os.Remove)."
  (let ((path (host-path root name)))
    (if (= (logand (sb-posix:stat-mode (sb-posix:lstat path)) #o170000) #o040000)
        (sb-posix:rmdir path)
        (sb-posix:unlink path))))

(defun host-stat (root name)
  "The p9-attr of a host file, with its times in nanoseconds (the host's AT_FDCWD is -2)."
  (lstat-at -2 (host-path root name)))

(defun host-gone-p (root name)
  (handler-case (progn (sb-posix:lstat (host-path root name)) nil)
    (sb-posix:syscall-error (e) (= (sb-posix:syscall-errno e) sb-posix:enoent))))

(defun serve-dir (read-only)
  "A server with an export of a new host directory: the server, the export and the directory."
  (let* ((root (temp-dir)) (dir (open-host-dir root)) (server (make-p9-server)))
    (cleanup (lambda () (host-dir-close dir)))
    (values server (p9-server-add server dir :read-only read-only) root)))

(defun serve-fs (fs)
  "A connection attached to an export of fs."
  (let* ((server (make-p9-server)) (export (p9-server-add server fs)) (c (connect server)))
    (c-attach c export)
    c))

;;; ---- File systems of the tests ----

;;; fstest.MapFS: files by name, their directories made up.
(defclass map-fs () ((files :initarg :files :reader map-files)))

(defun make-map-fs (&rest specs)
  "specs: (name data) lists."
  (make-instance 'map-fs :files (loop for (name data) in specs
                                      collect (cons name (sb-ext:string-to-octets data :external-format :utf-8)))))

(defun map-dir-p (m name)
  (or (string= name ".")
      (let ((prefix (concatenate 'string name "/")))
        (some (lambda (f) (and (> (length (car f)) (length prefix)) (string= prefix (car f) :end2 (length prefix))))
              (map-files m)))))

(defmethod fs-stat ((m map-fs) name)
  (let ((file (assoc name (map-files m) :test #'string=)) (base (subseq name (1+ (or (position #\/ name :from-end t) -1)))))
    (cond (file (make-file-info :name base :type :file :mode 0 :size (length (cdr file)) :mtime 0))
          ((map-dir-p m name) (make-file-info :name base :type :directory :mode #o555))
          (t (fs-error :enoent)))))

(defmethod fs-read-dir ((m map-fs) name)
  (unless (map-dir-p m name) (fs-error :enotdir))
  (let ((prefix (if (string= name ".") "" (concatenate 'string name "/"))) (seen nil))
    (loop for (path . nil) in (map-files m)
          do (when (and (> (length path) (length prefix)) (string= prefix path :end2 (length prefix)))
               (let* ((rest (subseq path (length prefix))) (slash (position #\/ rest))
                      (child (subseq rest 0 slash)))
                 (unless (member child seen :test #'string=) (push child seen)))))
    (loop for child in (reverse seen)
          collect (fs-stat m (if (string= prefix "") child (concatenate 'string prefix child))))))

(defmethod fs-open-file ((m map-fs) name)
  (let ((file (assoc name (map-files m) :test #'string=)))
    (unless file (fs-error (if (map-dir-p m name) :eisdir :enoent)))
    (copy-seq (cdr file))))

;;; A p9 file system wrapping another, for the tests' faulty and counting file systems.
(defclass wrapped-fs () ((inner :initarg :inner :reader inner)))
(defmethod p9-stat ((w wrapped-fs) path) (p9-stat (inner w) path))
(defmethod p9-read-dir ((w wrapped-fs) path) (p9-read-dir (inner w) path))
(defmethod p9-open ((w wrapped-fs) path read write truncate append) (p9-open (inner w) path read write truncate append))
(defmethod p9-create ((w wrapped-fs) path perm) (p9-create (inner w) path perm))
(defmethod p9-mkdir ((w wrapped-fs) path perm) (p9-mkdir (inner w) path perm))
(defmethod p9-symlink ((w wrapped-fs) path target) (p9-symlink (inner w) path target))
(defmethod p9-readlink ((w wrapped-fs) path) (p9-readlink (inner w) path))
(defmethod p9-remove ((w wrapped-fs) path dir) (p9-remove (inner w) path dir))
(defmethod p9-rename ((w wrapped-fs) from to) (p9-rename (inner w) from to))
(defmethod p9-link ((w wrapped-fs) target path) (p9-link (inner w) target path))
(defmethod p9-setattr ((w wrapped-fs) path change) (p9-setattr (inner w) path change))
(defmethod p9-statfs ((w wrapped-fs)) (p9-statfs (inner w)))

;;; session_test.go's faultyFS: fails where it is told to. stat is an alist of paths and functions that signal the
;;; failure; statfs one such function; root the attributes of "/"; symlinks an alist of links and targets.
(defclass faulty-fs (wrapped-fs)
  ((stat :initarg :stat :initform nil :reader faulty-stat)
   (statfs :initarg :statfs :initform nil :reader faulty-statfs)
   (root :initarg :root :initform nil :reader faulty-root)
   (symlinks :initarg :symlinks :initform nil :reader faulty-symlinks)))

(defun make-faulty (&rest args) (apply #'make-instance 'faulty-fs :inner (make-fs-adapter (make-map-fs)) args))

(defmethod p9-stat ((f faulty-fs) path)
  (let ((fail (cdr (assoc path (faulty-stat f) :test #'string=))))
    (when fail (funcall fail)))
  (cond ((assoc path (faulty-symlinks f) :test #'string=) (make-p9-attr :type :symlink :mode #o777))
        ((and (string= path "/") (faulty-root f)) (faulty-root f))
        (t (call-next-method))))

(defmethod p9-readlink ((f faulty-fs) path)
  (let ((link (assoc path (faulty-symlinks f) :test #'string=)))
    (if link (cdr link) (call-next-method))))

(defmethod p9-statfs ((f faulty-fs))
  (if (faulty-statfs f) (funcall (faulty-statfs f)) (call-next-method)))

;;; session_test.go's countingFS: counts the files open of the file system it wraps.
(defclass counting-fs (wrapped-fs)
  ((lock :initform (sb-thread:make-mutex :name "counting-fs") :reader counting-lock)
   (open :initform 0 :accessor counting-open)))

(defstruct (counted-file (:constructor make-counted-file (file fs))) file fs)

(defmethod p9-open ((c counting-fs) path read write truncate append)
  (let ((file (call-next-method)))
    (sb-thread:with-mutex ((counting-lock c)) (incf (counting-open c)))
    (make-counted-file file c)))

(defun opened (c) (sb-thread:with-mutex ((counting-lock c)) (counting-open c)))

(defmethod pf-read-at ((f counted-file) buf start end offset) (pf-read-at (counted-file-file f) buf start end offset))
(defmethod pf-write-at ((f counted-file) buf start end offset) (pf-write-at (counted-file-file f) buf start end offset))
(defmethod pf-stat ((f counted-file)) (pf-stat (counted-file-file f)))
(defmethod pf-truncate ((f counted-file) size) (pf-truncate (counted-file-file f) size))
(defmethod pf-sync ((f counted-file)) (pf-sync (counted-file-file f)))
(defmethod pf-close ((f counted-file))
  (let ((c (counted-file-fs f)))
    (sb-thread:with-mutex ((counting-lock c)) (decf (counting-open c))))
  (pf-close (counted-file-file f)))

(defun unix-ns (year month day hour minute second nsec)
  (+ (* (- (encode-universal-time second minute hour day month year 0) (encode-universal-time 0 0 0 1 1 1970 0))
        1000000000)
     nsec))

;;; ---- server_test.go ----

(defun test-session-reads-and-writes-files ()
  ;; TestSessionReadsAndWritesFiles
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "greeting" "hello")
    (let ((c (connect server)))
      (c-attach c export)
      (c-ok c +twalk+ :u32 0 :u32 1 :u16 1 :s "greeting")
      (c-ok c +tlopen+ :u32 1 :u32 0)
      (let ((data (c-ok c +tread+ :u32 1 :u64 1 :u32 100)))
        (check "read from offset 1" (and (= (le data 0 4) 4) (string= (text (subseq data 4)) "ello"))))
      ;; A read past the end is no bytes, not an error.
      (check "read past the end" (= 0 (le (c-ok c +tread+ :u32 1 :u64 99 :u32 100) 0 4)))
      (c-ok c +twalk+ :u32 0 :u32 2 :u16 0)
      (c-ok c +tlcreate+ :u32 2 :s "made" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-ok c +twrite+ :u32 2 :u64 0 :u32 3 :raw "abc")
      (c-ok c +twrite+ :u32 2 :u64 5 :u32 1 :raw "z")
      (c-ok c +tclunk+ :u32 2)
      (check "the host file holds abc\\0\\0z"
             (string= (host-content root "made") (format nil "abc~c~cz" (code-char 0) (code-char 0))))
      (c-fails c :ebadf +tread+ :u32 2 :u64 0 :u32 1))))

(defun test-walk-stays-below-the-root ()
  ;; TestWalkStaysBelowTheRoot
  (multiple-value-bind (server export root) (serve-dir nil)
    (mkdirs root "sub")
    (let ((c (connect server)))
      (c-attach c export)
      ;; ".." from the root is the root.
      (check "walk walked 3 of 3 names"
             (= 3 (le (c-ok c +twalk+ :u32 0 :u32 1 :u16 3 :s ".." :s ".." :s "sub") 0 2)))
      (loop for (name want) in `(("a/b" :einval) ("" :einval) ("." :einval)
                                 (,(format nil "a~cb" (code-char 0)) :einval)
                                 (#.(coerce #(255 254) '(vector (unsigned-byte 8))) :eilseq)
                                 ("missing" :enoent))
            do (c-fails c want +twalk+ :u32 0 :u32 9 :u16 1 :b name))
      (c-fails c :einval +tmkdir+ :u32 0 :s ".." :u32 #o755 :u32 0)
      (c-fails c :einval +tlcreate+ :u32 0 :s "x/y" :u32 +open-read-write+ :u32 #o600 :u32 0))))

(defun test-malformed-requests-are-answered-not-obeyed ()
  ;; TestMalformedRequestsAreAnsweredNotObeyed
  (multiple-value-bind (server export) (serve-dir nil)
    (let ((c (connect server)))
      ;; Before the attach nothing is served.
      (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
      (c-fails c :ebadf +twalk+ :u32 0 :u32 1 :u16 0)
      (c-fails c :enoent +tattach+ :u32 0 :u32 #xffffffff :s "user" :s "no-such-export" :u32 0)
      (c-attach c export)
      ;; A message shorter than its fields, and a string longer than the message.
      (c-fails c :eproto +twalk+ :u32 0)
      (c-fails c :eproto +twalk+ :u32 0 :u32 1 :u16 1 :u16 500 :raw "ab")
      (c-fails c :eproto +twrite+ :u32 0 :u64 0 :u32 (ash 1 30))
      (c-fails c :ebadf +tgetattr+ :u32 77 :u64 0)
      (c-fails c :eopnotsupp 250)
      ;; A second connection cannot take the export over.
      (let ((other (connect server)))
        (c-ok other +tversion+ :u32 (* 128 1024) :s "9P2000.L")
        (c-fails other :ebusy +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0))
      ;; A message larger than the server's maximum ends the connection.
      (client-send c (msg (list :u32 (ash 1 30))))
      (check "a message too large resets the connection" (client-wait-reset c)))))

(defun test-read-only-export-refuses-changes ()
  ;; TestReadOnlyExportRefusesChanges
  (multiple-value-bind (server export root) (serve-dir t)
    (write-host-file root "file" "kept")
    (let ((c (connect server)))
      (c-attach c export)
      (c-ok c +twalk+ :u32 0 :u32 1 :u16 1 :s "file")
      (c-fails c :erofs +tlopen+ :u32 1 :u32 +open-write-only+)
      (c-fails c :erofs +tlopen+ :u32 1 :u32 +open-truncate+)
      (c-fails c :erofs +tlcreate+ :u32 0 :s "new" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-fails c :erofs +tmkdir+ :u32 0 :s "dir" :u32 #o755 :u32 0)
      (c-fails c :erofs +tremove+ :u32 1)
      (c-ok c +twalk+ :u32 0 :u32 1 :u16 1 :s "file")
      (c-ok c +tlopen+ :u32 1 :u32 0)
      (check "the host file is kept" (string= (host-content root "file") "kept")))))

(defun test-open-files-are-bounded ()
  ;; TestOpenFilesAreBounded
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "file" "")
    (let ((c (connect server)) (limit 1024))
      (c-attach c export)
      (loop for fid from 1 to limit
            do (c-ok c +twalk+ :u32 0 :u32 fid :u16 1 :s "file")
               (c-ok c +tlopen+ :u32 fid :u32 0))
      (c-ok c +twalk+ :u32 0 :u32 (+ limit 1) :u16 1 :s "file")
      (c-fails c :enfile +tlopen+ :u32 (+ limit 1) :u32 0)
      (c-ok c +twalk+ :u32 0 :u32 (+ limit 2) :u16 0)
      (c-fails c :enfile +tlcreate+ :u32 (+ limit 2) :s "new" :u32 +open-read-write+ :u32 #o600 :u32 0)
      ;; Closing one makes room for one.
      (c-ok c +tclunk+ :u32 1)
      (c-ok c +tlopen+ :u32 (+ limit 1) :u32 0))))

(defun test-removed-export-ends-its-connection ()
  ;; TestRemovedExportEndsItsConnection
  (multiple-value-bind (server export) (serve-dir nil)
    (let ((c (connect server)))
      (c-attach c export)
      (p9-export-remove export)
      (check "the removal resets the connection" (client-wait-reset c))
      (let ((again (connect server)))
        (c-ok again +tversion+ :u32 (* 128 1024) :s "9P2000.L")
        (c-fails again :enoent +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0)))))

;;; ---- session_test.go ----

(defun test-version-negotiation ()
  ;; TestVersionNegotiation
  (multiple-value-bind (server export) (serve-dir nil)
    (let ((c (connect server)))
      (loop for (msize version want-msize want-version) in '((#.(ash 1 20) "9P2000.L" #.(* 128 1024) "9P2000.L")
                                                             (8192 "9P2000.u" 8192 "unknown"))
            do (let* ((f (fields-of (c-ok c +tversion+ :u32 msize :s version))) (m (f-u32 f)) (v (f-str f)))
                 (check (format nil "version ~d ~s: answered ~d ~s" msize version m v)
                        (and (= m want-msize) (string= v want-version)))))
      (c-fails c :eproto +tversion+ :u32 8192)
      ;; An msize the server cannot answer with one no larger is refused.
      (c-fails c :einval +tversion+ :u32 100 :s "9P2000.L")
      (c-attach c export)
      (c-walk c 0 1)
      (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
      (c-fails c :ebadf +twalk+ :u32 1 :u32 2 :u16 0))))

(defun test-message-size-bounds-reads ()
  ;; TestMessageSizeBoundsReads
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "big" (make-string 10000 :initial-element (code-char 0)))
    (let ((c (connect server)))
      (c-ok c +tversion+ :u32 4096 :s "9P2000.L")
      (c-ok c +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0)
      (c-walk c 0 1 "big")
      (c-ok c +tlopen+ :u32 1 :u32 0)
      ;; The header and the count take 11 bytes of the 4096.
      (let ((got (c-read c 1 0 10000)))
        (check (format nil "a read of 10000 bytes returns ~d" (length got)) (= (length got) (- 4096 11)))))))

(defun test-message-size-bounds-replies ()
  ;; TestMessageSizeBoundsReplies: Treadlink and Tgetlock never emit a reply larger than the session's msize.
  (let* ((msize 4096)
         (fit-target (make-string (- msize 7 2) :initial-element #\a))
         (over-target (make-string (- msize 7 2 -1) :initial-element #\b))
         (fs (make-faulty :symlinks `(("/fit" . ,fit-target) ("/over" . ,over-target))))
         (server (make-p9-server))
         (export (p9-server-add server fs))
         (c (connect server)))
    (c-ok c +tversion+ :u32 msize :s "9P2000.L")
    (c-ok c +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0)
    (c-walk c 0 1 "fit")
    (check "readlink of a target that fits" (string= (f-str (fields-of (c-ok c +treadlink+ :u32 1))) fit-target))
    (c-walk c 0 2 "over")
    (c-fails c :enametoolong +treadlink+ :u32 2)
    ;; Rgetlock is header (7) + type (1) + start (8) + length (8) + proc (4) + strlen (2) + client.
    (let ((fit-client (make-string (- msize 30) :initial-element #\c))
          (over-client (make-string (- msize 30 -1) :initial-element #\d)))
      (let ((f (fields-of (c-ok c +tgetlock+ :u32 0 :u8 1 :u64 0 :u64 1 :u32 7 :s fit-client))))
        (f-u8 f) (f-u64 f) (f-u64 f) (f-u32 f)
        (check "getlock of a client that fits" (string= (f-str f) fit-client)))
      (c-fails c :eoverflow +tgetlock+ :u32 0 :u8 1 :u64 0 :u64 1 :u32 7 :s over-client))))

(defun test-truncated-requests-preserve-fids ()
  ;; TestTruncatedRequestsPreserveFids: truncated Tclunk, Tremove (also of a read-only export) and Twalk fail with
  ;; EPROTO without removing or rebinding fid 0.
  (multiple-value-bind (server export root) (serve-dir nil)
    (mkdirs root "sub")
    (let* ((c (connect server)) (root-qid (progn (c-attach c export) (gattr-qid (c-getattr c 0)))))
      (c-walk c 0 1 "sub")
      (c-fails c :eproto +tclunk+)
      (c-fails c :eproto +tclunk+ :u16 0)
      (c-fails c :eproto +tremove+)
      (c-fails c :eproto +twalk+ :u32 1)
      (check "fid 0 is unchanged after truncated requests" (equal (gattr-qid (c-getattr c 0)) root-qid))
      (c-walk c 0 2 "sub")))
  (multiple-value-bind (server export) (serve-dir t)
    (let* ((ro (connect server)) (root-qid (progn (c-attach ro export) (gattr-qid (c-getattr ro 0)))))
      (c-fails ro :eproto +tremove+)
      (check "read-only fid 0 is unchanged after a truncated Tremove" (equal (gattr-qid (c-getattr ro 0)) root-qid)))))

(defun test-requests-without-state ()
  ;; TestRequestsWithoutState
  (multiple-value-bind (server export) (serve-dir nil)
    (let ((c (connect server)))
      (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
      (c-fails c :eopnotsupp +tauth+ :u32 1 :s "user" :s "" :u32 0)
      (c-attach c export)
      (check "Rflush is empty" (zerop (length (c-ok c +tflush+ :u16 1))))
      (check "a lock is granted"
             (= 0 (f-u8 (fields-of (c-ok c +tlock+ :u32 0 :u8 1 :u32 0 :u64 0 :u64 10 :u32 42 :s "client")))))
      (c-fails c :ebadf +tlock+ :u32 9)
      (let* ((f (fields-of (c-ok c +tgetlock+ :u32 0 :u8 1 :u64 5 :u64 10 :u32 42 :s "client")))
             (typ (f-u8 f)) (start (f-u64 f)) (length (f-u64 f)) (proc (f-u32 f)) (client (f-str f)))
        (check (format nil "getlock: type ~d, ~d+~d, proc ~d, client ~s; want the lock unlocked" typ start length proc client)
               (and (= typ 2) (= start 5) (= length 10) (= proc 42) (string= client "client"))))
      (c-fails c :ebadf +tgetlock+ :u32 9 :u8 1 :u64 5 :u64 10 :u32 42 :s "client")
      (c-fails c :eproto +tgetlock+ :u32 0 :u8 1)
      (c-fails c :eopnotsupp +tmknod+ :u32 0 :s "dev" :u32 #o20644 :u32 1 :u32 3 :u32 0)
      (c-fails c :eopnotsupp +txattrwalk+ :u32 0 :u32 1 :s "user.x")
      (c-fails c :eopnotsupp +txattrcreate+ :u32 0 :s "user.x" :u64 1 :u32 0))))

(defun test-attach ()
  ;; TestAttach
  (multiple-value-bind (server export) (serve-dir nil)
    (let ((other (p9-server-add server (make-fs-adapter (make-map-fs))))
          (c (connect server)))
      (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
      (c-fails c :eproto +tattach+ :u32 0)
      (c-attach c export)
      ;; Another user of the session attaches to the same export.
      (c-ok c +tattach+ :u32 1 :u32 #xffffffff :s "other" :s (ex-name export) :u32 1001)
      (c-fails c :enoent +tattach+ :u32 2 :u32 #xffffffff :s "user" :s (ex-name other) :u32 0)))
  (loop for (name fs want) in (list (list "a root that fails"
                                          (make-faulty :stat (list (cons "/" (lambda () (error "the disk is gone")))))
                                          :eio)
                                    (list "a root that is a file" (make-faulty :root (make-p9-attr :type :file))
                                          :enotdir))
        do (let* ((*test* (format nil "~a/~a" *test* name))
                  (server (make-p9-server)) (export (p9-server-add server fs)) (c (connect server)))
             (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
             (c-fails c want +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0))))

(defun test-errors-answered-by-meaning ()
  ;; TestErrorsAnsweredByMeaning. Common Lisp has no io/fs errors: an errno condition (p9-fail, fs-error) answers
  ;; its number, a host errno its Linux number by meaning (unknown ones EIO), any other error EIO.
  (let* ((errs (list (cons "/errno" (lambda () (p9-fail :edquot)))
                     (cons "/host" (lambda () (host-fail sb-posix:eacces)))
                     (cons "/host-numbered-differently" (lambda () (host-fail sb-posix:enotempty)))
                     (cons "/unmapped-host" (lambda () (host-fail #xffff)))
                     (cons "/not-exist" (lambda () (fs-error :enoent)))
                     (cons "/exist" (lambda () (fs-error :eexist)))
                     (cons "/permission" (lambda () (fs-error :eacces)))
                     (cons "/invalid" (lambda () (fs-error :einval)))
                     (cons "/other" (lambda () (error "the disk is on fire")))))
         (c (serve-fs (make-faulty :stat errs))))
    (loop for (name want) in '(("errno" :edquot) ("host" :eacces) ("host-numbered-differently" :enotempty)
                               ("unmapped-host" :eio) ("not-exist" :enoent) ("exist" :eexist)
                               ("permission" :eacces) ("invalid" :einval) ("other" :eio))
          do (c-fails c want +twalk+ :u32 0 :u32 1 :u16 1 :s name)))
  ;; A host directory's own failure: macOS's ENOTEMPTY (66) is Linux's 39.
  (multiple-value-bind (server export root) (serve-dir nil)
    (mkdirs root "full/inner")
    (let ((c (connect server)))
      (c-attach c export)
      (c-fails c :enotempty +tunlinkat+ :u32 0 :s "full" :u32 +unlink-remove-dir+))))

(defun test-stat-fs ()
  ;; TestStatFS
  (let* ((root (temp-dir)) (dir (open-host-dir root)))
    (cleanup (lambda () (host-dir-close dir)))
    (let* ((want (p9-statfs dir)) (c (serve-fs dir))
           (f (fields-of (c-ok c +tstatfs+ :u32 0)))
           (magic (f-u32 f)) (bsize (f-u32 f)) (blocks (f-u64 f)))
      (f-u64 f) (f-u64 f)
      (let ((files (f-u64 f)))
        (f-u64 f) (f-u64 f)
        (let ((namelen (f-u32 f)))
          ;; The host reports how many files its file system holds (hostCountsFiles).
          (check (format nil "statfs: magic ~x, block size ~d, ~d blocks, ~d files, names of ~d; want ~a"
                         magic bsize blocks files namelen want)
                 (and (= magic #x01021997) (= bsize (pst-block-size want)) (= blocks (pst-blocks want))
                      (/= files 0) (= namelen 255)))))
      (c-fails c :ebadf +tstatfs+ :u32 9)))
  (let* ((unknown (serve-fs (make-fs-adapter (make-map-fs))))
         (f (fields-of (c-ok unknown +tstatfs+ :u32 0)))
         (magic (f-u32 f)) (bsize (f-u32 f)) (blocks (f-u64 f)))
    (check (format nil "statfs of unknown space: magic ~x, block size ~d, ~d blocks" magic bsize blocks)
           (and (= magic #x01021997) (= bsize 4096) (= blocks 0))))
  (let ((failing (serve-fs (make-faulty :statfs (lambda () (fs-error :eacces))))))
    (c-fails failing :eacces +tstatfs+ :u32 0)))

(defun test-session-end-closes-its-files ()
  ;; TestSessionEndClosesItsFiles
  (let* ((counting (make-instance 'counting-fs :inner (make-fs-adapter (make-map-fs '("f" "x")))))
         (server (make-p9-server))
         (export (p9-server-add server counting))
         (c (connect server)))
    (c-attach c export)
    (c-walk c 0 1 "f")
    (c-ok c +tlopen+ :u32 1 :u32 0)
    (c-ok c +tlopen+ :u32 1 :u32 0)
    (check (format nil "after opening a fid twice ~d files are open" (opened counting)) (= 1 (opened counting)))
    (c-walk c 0 1 "f")
    (check (format nil "after a walk over the open fid ~d files are open" (opened counting)) (= 0 (opened counting)))
    (c-walk c 0 1 "f")
    (c-ok c +tlopen+ :u32 1 :u32 0)
    (c-ok c +tversion+ :u32 (* 128 1024) :s "9P2000.L")
    (check (format nil "after a new version ~d files are open" (opened counting)) (= 0 (opened counting)))
    (c-ok c +tattach+ :u32 0 :u32 #xffffffff :s "user" :s (ex-name export) :u32 0)
    (c-walk c 0 1 "f")
    (c-ok c +tlopen+ :u32 1 :u32 0)
    (client-close c)
    (check "the server is done with the closed connection" (client-wait-done c))
    (check (format nil "after the connection ended ~d files are open" (opened counting)) (= 0 (opened counting)))))

(defun test-server-stops-at-a-broken-connection ()
  ;; TestServerStopsAtABrokenConnection
  (let ((server (make-p9-server)))
    (let ((c (connect server)))
      ;; A request of 100 bytes, of which 7 come.
      (client-send c (coerce (list 100 0 0 0 +tversion+ 0 0) 'octets))
      (client-close c)
      (check "a connection that ends inside a request" (client-wait-done c)))
    (let ((c (connect server)))
      (client-send c (concatenate 'octets (coerce (list 21 0 0 0 +tversion+ 1 0) 'octets)
                                  (msg (list :u32 8192 :s "9P2000.L"))))
      (client-close c)
      (check "a connection that ends before the reply" (client-wait-done c)))))

;;; ---- files_test.go ----

(defun test-lopen ()
  ;; TestLopen
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "hello")
    (write-host-file root "gone" "x")
    (write-host-file root "changed" "x")
    (mkdirs root "d")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1 "f")
      (let ((q (f-qid (fields-of (c-ok c +tlopen+ :u32 1 :u32 (logior +open-read-write+ +open-truncate+))))))
        (check (format nil "opened file: ~a" q) (= 0 (qid-typ q))))
      (check "a truncating open empties the host file" (string= (host-content root "f") ""))
      (c-fails c :ebadf +tlopen+ :u32 9 :u32 0)
      (c-fails c :eproto +tlopen+ :u32 1)

      (c-walk c 0 2 "gone")
      (host-remove root "gone")
      (c-fails c :enoent +tlopen+ :u32 2 :u32 0)

      (c-walk c 0 3 "changed")
      (host-remove root "changed")
      (mkdirs root "changed")
      (c-fails c :estale +tlopen+ :u32 3 :u32 0)

      ;; A directory opens, but does not read or write as a file.
      (c-walk c 0 4 "d")
      (let ((q (f-qid (fields-of (c-ok c +tlopen+ :u32 4 :u32 0)))))
        (check (format nil "opened directory: ~a" q) (= +qid-dir+ (qid-typ q))))
      (c-fails c :eisdir +tread+ :u32 4 :u64 0 :u32 10)
      (c-fails c :eisdir +twrite+ :u32 4 :u64 0 :u32 1 :raw "x"))))

(defun test-lopen-of-a-file-system-that-cannot-change ()
  ;; TestLopenOfAFileSystemThatCannotChange
  (let ((c (serve-fs (make-fs-adapter (make-map-fs '("f" "x"))))))
    (c-walk c 0 1 "f")
    (c-fails c :erofs +tlopen+ :u32 1 :u32 +open-write-only+)
    (c-ok c +tlopen+ :u32 1 :u32 0)))

(defun test-lcreate-of-an-existing-name ()
  ;; TestLcreateOfAnExistingName
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "old")
    (mkdirs root "d")
    (host-symlink root "l" "f")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1)
      (c-ok c +tlcreate+ :u32 1 :s "f" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-ok c +twrite+ :u32 1 :u64 0 :u32 3 :raw "new")
      (check "the host file holds new" (string= (host-content root "f") "new"))
      (c-walk c 0 2)
      (c-ok c +tlcreate+ :u32 2 :s "f" :u32 (logior +open-write-only+ +open-truncate+) :u32 #o600 :u32 0)
      (check "a truncating create empties the host file" (string= (host-content root "f") ""))

      (c-walk c 0 3)
      (c-fails c :eexist +tlcreate+ :u32 3 :s "f" :u32 (logior +open-read-write+ +open-exclusive+) :u32 #o600 :u32 0)
      (c-fails c :eisdir +tlcreate+ :u32 3 :s "d" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-fails c :eexist +tlcreate+ :u32 3 :s "l" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-walk c 0 4 "d")
      (c-walk c 4 5 ".." "l")
      (c-fails c :enotdir +tlcreate+ :u32 5 :s "x" :u32 +open-read-write+ :u32 #o600 :u32 0)
      (c-fails c :eproto +tlcreate+ :u32 3 :s "x"))))

(defun test-read-and-write ()
  ;; TestReadAndWrite
  (multiple-value-bind (server export root) (serve-dir nil)
    (let ((content (with-output-to-string (s) (dotimes (i 1000) (write-string "0123456789" s)))))
      (write-host-file root "big" content)
      (let ((c (connect server)))
        (c-attach c export)
        (c-walk c 0 1 "big")
        (c-ok c +tlopen+ :u32 1 :u32 0)
        (let ((got (c-read c 1 1 8192)))
          (check (format nil "read ~d bytes, want 8192 from offset 1" (length got)) (string= got (subseq content 1 8193))))
        (c-fails c :eproto +tread+ :u32 1 :u64 0)
        (c-fails c :ebadf +twrite+ :u32 1 :u64 0 :u32 1 :raw "x")

        ;; A fid walked but not opened.
        (c-walk c 0 2 "big")
        (c-fails c :ebadf +tread+ :u32 2 :u64 0 :u32 10)
        (c-fails c :ebadf +twrite+ :u32 2 :u64 0 :u32 1 :raw "x")
        (c-fails c :ebadf +twrite+ :u32 9 :u64 0 :u32 1 :raw "x")
        (c-fails c :eproto +twrite+ :u32 2 :u64 0)

        (c-walk c 0 3 "big")
        (c-ok c +tlopen+ :u32 3 :u32 +open-write-only+)
        (c-fails c :ebadf +tread+ :u32 3 :u64 0 :u32 10)
        (check "a write writes its 2 bytes" (= 2 (f-u32 (fields-of (c-ok c +twrite+ :u32 3 :u64 0 :u32 2 :raw "ab")))))
        (check "after the write the host file starts ab23" (string= (subseq (host-content root "big") 0 4) "ab23"))))))

(defun test-fsync ()
  ;; TestFsync
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "x")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1 "f")
      (c-ok c +tfsync+ :u32 1 :u32 0)
      (c-ok c +tlopen+ :u32 1 :u32 +open-read-write+)
      (c-ok c +tfsync+ :u32 1 :u32 0)
      (c-fails c :ebadf +tfsync+ :u32 9 :u32 0))))

(defun test-getattr ()
  ;; TestGetattr
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" (make-string 1000 :initial-element #\x))
    (sb-posix:chmod (host-path root "f") #o640)
    (let ((mtime (unix-ns 2020 1 2 3 4 5 6000)))
      (set-times-at -2 (host-path root "f") mtime mtime)
      (mkdirs root "d")
      (host-symlink root "l" "f")
      (let ((c (connect server)))
        (c-attach c export)
        (c-walk c 0 1 "f")
        (let ((a (c-getattr c 1)))
          (check (format nil "file: ~a" a)
                 (and (= (gattr-valid a) #x7ff) (= (qid-typ (gattr-qid a)) 0) (= (gattr-mode a) (logior #o100000 #o640))
                      (= (gattr-uid a) +p9-default-owner+) (= (gattr-gid a) +p9-default-owner+)))
          (check (format nil "file: ~d links, ~d bytes, ~d blocks of ~d"
                         (gattr-nlink a) (gattr-size a) (gattr-blocks a) (gattr-block-size a))
                 (and (= (gattr-nlink a) 1) (= (gattr-size a) 1000) (= (gattr-block-size a) 4096) (= (gattr-blocks a) 2)))
          (check (format nil "file times: ~d, ~d, ~d; want ~d" (gattr-atime a) (gattr-mtime a) (gattr-ctime a) mtime)
                 (= (gattr-mtime a) (gattr-atime a) (gattr-ctime a) mtime)))
        (c-walk c 0 2 "d")
        (let ((a (c-getattr c 2)))
          (check (format nil "directory: ~a" a)
                 (and (= (logand (gattr-mode a) #o170000) #o040000) (= (qid-typ (gattr-qid a)) +qid-dir+)
                      (>= (gattr-nlink a) 2))))
        (c-walk c 0 3 "l")
        (let ((a (c-getattr c 3)))
          (check (format nil "link: ~a" a)
                 (and (= (logand (gattr-mode a) #o170000) #o120000) (= (qid-typ (gattr-qid a)) +qid-symlink+))))

        (c-ok c +tlopen+ :u32 1 :u32 0)
        (host-remove root "f")
        (check "an open file whose name is gone has its size" (= 1000 (gattr-size (c-getattr c 1))))
        (c-walk c 0 4 "l")
        (host-remove root "l")
        (c-fails c :enoent +tgetattr+ :u32 4 :u64 0)))))

(defun test-getattr-of-files-without-link-counts ()
  ;; TestGetattrOfFilesWithoutLinkCounts
  (let ((c (serve-fs (make-fs-adapter (make-map-fs '("d/f" "x"))))))
    (c-walk c 0 1 "d")
    (c-walk c 0 2 "d" "f")
    (let ((d (c-getattr c 1)) (f (c-getattr c 2)))
      (check (format nil "a directory has ~d links, a file ~d" (gattr-nlink d) (gattr-nlink f))
             (and (= (gattr-nlink d) 2) (= (gattr-nlink f) 1))))))

(defun test-setattr ()
  ;; TestSetattr
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "0123456789")
    (write-host-file root "g" "0123456789")
    (write-host-file root "h" "0123456789")
    (let ((c (connect server))
          (atime (* 1000000000 1000000000))
          (mtime (+ (* 1100000000 1000000000) 500))
          (all (logior +setattr-mode+ +setattr-uid+ +setattr-gid+ +setattr-size+ +setattr-atime+ +setattr-atime-set+
                       +setattr-mtime+ +setattr-mtime-set+)))
      (c-attach c export)
      (c-walk c 0 1 "f")
      (apply #'c-ok c +tsetattr+ (setattr-req 1 all #o170600 4 atime mtime))
      (let ((a (host-stat root "f")))
        (check (format nil "after the change: ~d bytes, mode ~o, mtime ~d" (pa-size a) (pa-mode a) (pa-mtime a))
               (and (= (pa-size a) 4) (= (pa-mode a) #o600) (= (pa-mtime a) mtime))))

      ;; The owner alone is no change.
      (apply #'c-ok c +tsetattr+ (setattr-req 1 (logior +setattr-uid+ +setattr-gid+) 0 0))
      ;; Times as now. The host may store times coarser than the clock.
      (let ((before (- (unix-now-ns) 1000000000)))
        (apply #'c-ok c +tsetattr+ (setattr-req 1 (logior +setattr-atime+ +setattr-mtime+) 0 0))
        (let ((after (+ (unix-now-ns) 1000000000)) (m (pa-mtime (host-stat root "f"))))
          (check (format nil "after setting the times to now: ~d" m) (<= before m after))))

      ;; The size of an open file whose name is gone.
      (c-walk c 0 2 "g")
      (c-ok c +tlopen+ :u32 2 :u32 +open-read-write+)
      (host-remove root "g")
      (apply #'c-ok c +tsetattr+ (setattr-req 2 +setattr-size+ 0 3))
      (let ((size (gattr-size (c-getattr c 2))))
        (check (format nil "an open file whose name is gone has ~d bytes" size) (= size 3)))
      ;; The size of an open file through its handle, its mode by name.
      (c-walk c 0 3 "h")
      (c-ok c +tlopen+ :u32 3 :u32 +open-read-write+)
      (apply #'c-ok c +tsetattr+ (setattr-req 3 (logior +setattr-size+ +setattr-mode+) #o640 2))
      (let ((a (host-stat root "h")))
        (check (format nil "after the change of an open file: ~d bytes, mode ~o" (pa-size a) (pa-mode a))
               (and (= (pa-size a) 2) (= (pa-mode a) #o640))))
      ;; A handle open for reading only cannot set the size.
      (c-walk c 0 4 "h")
      (c-ok c +tlopen+ :u32 4 :u32 0)
      (apply #'c-fails-with-some-errno c +tsetattr+ (setattr-req 4 +setattr-size+ 0 1))

      (apply #'c-fails c :ebadf +tsetattr+ (setattr-req 9 +setattr-mode+ #o600 0))
      (c-fails c :eproto +tsetattr+ :u32 1 :u32 +setattr-mode+))))

;;; ---- names_test.go ----

(defun test-walk ()
  ;; TestWalk
  (multiple-value-bind (server export root) (serve-dir nil)
    (mkdirs root "a/b")
    (write-host-file root "a/f" "x")
    (host-symlink root "a/l" "f")
    (let ((c (connect server)))
      (c-attach c export)
      (let ((qids (c-walk c 0 1 "a" "b" ".." "f")))
        (check (format nil "walked ~a" qids)
               (and (= (length qids) 4) (= (qid-typ (first qids)) +qid-dir+) (= (qid-typ (second qids)) +qid-dir+)
                    (= (qid-typ (fourth qids)) 0)))
        (check (format nil "a/b/.. is ~a, a is ~a" (third qids) (first qids)) (equal (third qids) (first qids))))
      (let ((q (c-walk c 0 2 "a" "l")))
        (check (format nil "a link walked as ~a" (second q)) (= (qid-typ (second q)) +qid-symlink+)))

      (let ((n (f-u16 (fields-of (c-ok c +twalk+ :u32 0 :u32 3 :u16 3 :s "a" :s "missing" :s "f")))))
        (check (format nil "a walk that stops at its second name walked ~d" n) (= n 1)))
      (c-fails c :ebadf +tgetattr+ :u32 3 :u64 0)

      (c-walk c 0 4 "a" "f")
      (c-fails c :enotdir +twalk+ :u32 4 :u32 5 :u16 1 :s "x")
      (c-fails c :enametoolong +twalk+ :u32 0 :u32 5 :u16 1 :s (make-string 256 :initial-element #\n))
      (c-fails c :ebadf +twalk+ :u32 9 :u32 5 :u16 0))))

(defun test-qids-of-files-without-inodes ()
  ;; TestQidsOfFilesWithoutInodes. map-fs files have mtime 0 (the Unix epoch).
  (let* ((c (serve-fs (make-fs-adapter (make-map-fs '("d/f" "x") '("g" "y") '("epoch" "")))))
         (q1 (c-walk c 0 1 "d" "f")) (again (c-walk c 0 2 "d" "f")) (other (c-walk c 0 3 "g")))
    (check (format nil "qids: d/f ~a and again ~a, g ~a, d ~a" (second q1) (second again) (first other) (first q1))
           (and (= (qid-path (second q1)) (qid-path (second again)))
                (/= (qid-path (second q1)) (qid-path (first other)))
                (/= (qid-path (first q1)) (qid-path (second q1)))))
    (check (format nil "a qid made from a path is ~x, want the top bit set" (qid-path (second q1)))
           (logbitp 63 (qid-path (second q1))))
    (c-walk c 0 4 "epoch")
    (check "an empty file of time 0 has a qid version other than 0" (/= 0 (qid-version (gattr-qid (c-getattr c 4)))))))

(defun test-mkdir-and-symlink ()
  ;; TestMkdirAndSymlink
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "x")
    (let ((c (connect server)))
      (c-attach c export)
      (let ((q (f-qid (fields-of (c-ok c +tmkdir+ :u32 0 :s "d" :u32 #o750 :u32 0)))))
        (check (format nil "made directory: ~a" q) (= (qid-typ q) +qid-dir+)))
      ;; The host may take bits away (its umask), but no more.
      (let ((a (host-stat root "d")))
        (check (format nil "the host directory: ~a" a)
               (and (eq (pa-type a) :dir) (zerop (logandc2 (pa-mode a) #o750)) (= (logand (pa-mode a) #o700) #o700))))
      (c-fails c :eexist +tmkdir+ :u32 0 :s "d" :u32 #o750 :u32 0)
      (c-fails c :eproto +tmkdir+ :u32 0 :s "e")
      (c-walk c 0 1 "f")
      (c-fails c :enotdir +tmkdir+ :u32 1 :s "x" :u32 #o755 :u32 0)

      (let ((q (f-qid (fields-of (c-ok c +tsymlink+ :u32 0 :s "l" :s "d" :u32 0)))))
        (check (format nil "made link: ~a" q) (= (qid-typ q) +qid-symlink+)))
      (check "the host link points to d" (string= (sb-posix:readlink (host-path root "l")) "d"))
      (c-fails c :eexist +tsymlink+ :u32 0 :s "l" :s "d" :u32 0)
      (c-fails c :eilseq +tsymlink+ :u32 0 :s "bad" :b (coerce #(255) 'octets) :u32 0))))

(defun test-readlink ()
  ;; TestReadlink
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "x")
    (host-symlink root "l" "some/where")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1 "l")
      (let ((target (f-str (fields-of (c-ok c +treadlink+ :u32 1)))))
        (check (format nil "readlink: ~s" target) (string= target "some/where")))
      (c-walk c 0 2 "f")
      (c-fails c :einval +treadlink+ :u32 2)
      (c-fails c :ebadf +treadlink+ :u32 9))))

(defun test-link ()
  ;; TestLink
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "data")
    (mkdirs root "d")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1 "f")
      (c-walk c 0 2 "d")
      (c-ok c +tlink+ :u32 2 :u32 1 :s "hard")
      (check "the hard link holds data" (string= (host-content root "d/hard") "data"))
      (let ((n (gattr-nlink (c-getattr c 1))))
        (check (format nil "the linked file has ~d links" n) (= n 2)))
      (c-fails c :eperm +tlink+ :u32 0 :u32 2 :s "dirlink")
      (c-fails c :enotdir +tlink+ :u32 1 :u32 1 :s "x")
      (c-fails c :ebadf +tlink+ :u32 9 :u32 1 :s "x")
      (c-fails c :ebadf +tlink+ :u32 0 :u32 9 :s "x")
      (c-fails c :einval +tlink+ :u32 0 :u32 1 :s "a/b"))))

(defun test-removals ()
  ;; TestRemovals
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "f" "x")
    (write-host-file root "g" "y")
    (mkdirs root "d")
    (let ((c (connect server)))
      (c-attach c export)
      (c-fails c :eisdir +tunlinkat+ :u32 0 :s "d" :u32 0)
      (c-fails c :enotdir +tunlinkat+ :u32 0 :s "f" :u32 +unlink-remove-dir+)
      (c-fails c :einval +tunlinkat+ :u32 0 :s ".." :u32 0)
      (c-fails c :ebadf +tunlinkat+ :u32 9 :s "f" :u32 0)
      (c-ok c +tunlinkat+ :u32 0 :s "f" :u32 0)
      (c-ok c +tunlinkat+ :u32 0 :s "d" :u32 +unlink-remove-dir+)
      (check "f is gone from the host" (host-gone-p root "f"))
      (check "d is gone from the host" (host-gone-p root "d"))
      (c-fails c :enoent +tunlinkat+ :u32 0 :s "f" :u32 0)

      ;; Tremove removes the fid's file and lets the fid go, even when it refuses to remove the root.
      (c-walk c 0 1 "g")
      (c-ok c +tremove+ :u32 1)
      (check "g is gone from the host" (host-gone-p root "g"))
      (c-fails c :ebadf +tgetattr+ :u32 1 :u64 0)
      (c-walk c 0 2)
      (c-fails c :ebusy +tremove+ :u32 2)
      (c-fails c :ebadf +tgetattr+ :u32 2 :u64 0)
      (c-fails c :ebadf +tremove+ :u32 9)
      (c-fails c :ebadf +tclunk+ :u32 9))))

(defun test-renames ()
  ;; TestRenames
  (multiple-value-bind (server export root) (serve-dir nil)
    (mkdirs root "d" "e")
    (write-host-file root "d/f" "x")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1 "d")
      (c-walk c 0 2 "e")
      (c-walk c 0 3 "d" "f")

      (c-ok c +trenameat+ :u32 1 :s "f" :u32 2 :s "g")
      (check "d/f is gone from the host" (host-gone-p root "d/f"))
      (check "the fid of the renamed file follows it" (= 1 (gattr-size (c-getattr c 3))))
      (c-ok c +trename+ :u32 2 :u32 0 :s "moved")
      (check "after the renames the host has moved/g" (string= (host-content root "moved/g") "x"))
      ;; The fid below the renamed directory follows it too: at its old name there is nothing.
      (check "the fid of the file in the renamed directory follows it" (= 1 (gattr-size (c-getattr c 3))))

      (c-ok c +trenameat+ :u32 0 :s "moved" :u32 0 :s "moved")
      (c-fails c :enoent +trenameat+ :u32 0 :s "missing" :u32 0 :s "missing")
      (write-host-file root "gone" "z")
      (c-walk c 0 4 "gone")
      (c-ok c +tunlinkat+ :u32 0 :s "gone" :u32 0)
      (c-fails c :enoent +trename+ :u32 4 :u32 0 :s "gone")
      (c-fails c :einval +trenameat+ :u32 0 :s "moved" :u32 2 :s "inner")
      (c-fails c :ebusy +trename+ :u32 0 :u32 0 :s "x")
      (c-fails c :enoent +trenameat+ :u32 0 :s "missing" :u32 0 :s "x")
      (c-fails c :enotdir +trenameat+ :u32 3 :s "g" :u32 0 :s "x")
      (c-fails c :enotdir +trenameat+ :u32 0 :s "moved" :u32 3 :s "x")
      (c-fails c :einval +trenameat+ :u32 0 :s ".." :u32 0 :s "x")
      (c-fails c :ebadf +trename+ :u32 9 :u32 0 :s "x")
      (c-fails c :enotdir +trename+ :u32 3 :u32 3 :s "x")
      (c-fails c :einval +trename+ :u32 3 :u32 0 :s "a/b"))))

(defun test-readdir ()
  ;; TestReaddir
  (multiple-value-bind (server export root) (serve-dir nil)
    (write-host-file root "a" "x")
    (mkdirs root "b/sub")
    (host-symlink root "c" "a")
    (let ((c (connect server)))
      (c-attach c export)
      (c-walk c 0 1)
      (let ((list (c-readdir c 1 0 8192)))
        (loop for e in list for i from 0
              do (check (format nil "entry ~d ~s has offset ~d" i (dent-name e) (dent-offset e))
                        (= (dent-offset e) (1+ i))))
        (check (format nil "listed ~a" (mapcar #'dent-name list))
               (and (= (length list) 5) (string= (dent-name (first list)) ".") (string= (dent-name (second list)) "..")))
        (loop for (name typ) in '(("." 4) (".." 4) ("a" 8) ("b" 4) ("c" 10))
              do (let ((e (find name list :key #'dent-name :test #'string=)))
                   (check (format nil "~s listed of type ~a, want ~d" name (and e (dent-typ e)) typ)
                          (and e (= (dent-typ e) typ)))))
        (let ((walked (c-walk c 0 2 "a")) (e (find "a" list :key #'dent-name :test #'string=)))
          (check (format nil "a listed with qid ~a, walked to ~a" (and e (dent-qid e)) (first walked))
                 (and e (equal (dent-qid e) (list 0 0 (qid-path (first walked)))))))

        ;; "." and ".." take 25 and 26 bytes.
        (let ((part (c-readdir c 1 0 51)))
          (check (format nil "a count for two entries listed ~a" (mapcar #'dent-name part)) (= (length part) 2)))
        (write-host-file root "later" "x")
        (let ((rest (c-readdir c 1 2 8192)))
          (check (format nil "the rest of the listing: ~a" (mapcar #'dent-name rest)) (= (length rest) 3)))
        (let ((again (c-readdir c 1 0 8192)))
          (check (format nil "a listing from the start again: ~a" (mapcar #'dent-name again)) (= (length again) 6)))

        ;; The entries of a directory below the root, ".." its parent.
        (c-walk c 0 3 "b")
        (let ((sub (c-readdir c 3 0 8192)))
          (check (format nil "listed b: ~a" (mapcar #'dent-name sub))
                 (and (= (length sub) 3) (string= (dent-name (second sub)) "..") (string= (dent-name (third sub)) "sub")
                      (= (dent-typ (third sub)) 4)))
          ;; "." and ".." are the files Tgetattr tells of: the root is its own parent.
          (let ((root-path (qid-path (gattr-qid (c-getattr c 1)))) (b-path (qid-path (gattr-qid (c-getattr c 3)))))
            (loop for (name got want) in (list (list "the root's ." (qid-path (dent-qid (first list))) root-path)
                                               (list "the root's .." (qid-path (dent-qid (second list))) root-path)
                                               (list "b's ." (qid-path (dent-qid (first sub))) b-path)
                                               (list "b's .." (qid-path (dent-qid (second sub))) root-path))
                  do (check (format nil "~a listed with the inode ~x, Tgetattr gives ~x" name got want) (= got want))))))

      (c-fails c :enotdir +treaddir+ :u32 2 :u64 0 :u32 8192)
      (c-fails c :ebadf +treaddir+ :u32 9 :u64 0 :u32 8192)
      (c-fails c :eproto +treaddir+ :u32 1 :u64 0)
      (c-walk c 0 4 "b" "sub")
      (host-remove root "b/sub")
      (c-fails c :enoent +treaddir+ :u32 4 :u64 0 :u32 8192))))

;;; ---- Run ----

(defparameter *tests*
  '(;; files_test.go
    test-lopen test-lopen-of-a-file-system-that-cannot-change test-lcreate-of-an-existing-name test-read-and-write
    test-fsync test-getattr test-getattr-of-files-without-link-counts test-setattr
    ;; names_test.go
    test-walk test-qids-of-files-without-inodes test-mkdir-and-symlink test-readlink test-link test-removals
    test-renames test-readdir
    ;; server_test.go
    test-session-reads-and-writes-files test-walk-stays-below-the-root test-malformed-requests-are-answered-not-obeyed
    test-read-only-export-refuses-changes test-open-files-are-bounded test-removed-export-ends-its-connection
    ;; session_test.go
    test-version-negotiation test-message-size-bounds-reads test-message-size-bounds-replies
    test-truncated-requests-preserve-fids test-requests-without-state test-attach test-errors-answered-by-meaning
    test-stat-fs test-session-end-closes-its-files test-server-stops-at-a-broken-connection))

(unwind-protect
     (progn (ensure-directories-exist *tmp*)
            (mapc #'run-test *tests*))
  (uiop:delete-directory-tree (pathname *tmp*) :validate t :if-does-not-exist :ignore))

(format t "~&p9: ~d/~d passed~:[~*~;, ~d tests skipped~]~%" (- *count* *fails*) *count* (plusp *skipped*) *skipped*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
