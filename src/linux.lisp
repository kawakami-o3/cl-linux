;;;; Public API: machines, Cmd, Exec, and copying files in and out. Behaves like go-linux's linux.go, cmd.go,
;;;; signal.go, copy.go and part of program.go.
;;;;
;;;; Go's context became a per-call :timeout (seconds; nil means no limit). Internally it is kept as an
;;;; absolute deadline (now-seconds). Any number of machines run at the same time: what the host keeps of a machine's
;;;; kernel is in its state (kernel-state.lisp), and they share the kernel's translated functions.
(in-package :cl-linux)

;;; ---- Failures ----
;;; Instead of go-linux's errors.Is / As, use error-is, which follows the chain of causes.

(define-condition linux-error (error)
  ((message :initarg :message :initform nil :reader linux-error-message)
   (cause :initarg :cause :initform nil :reader linux-error-cause))
  (:report (lambda (c s)
             (format s "~a" (or (linux-error-message c) "linux error"))
             (when (and (linux-error-cause c) (not (linux-error-message c)))
               (format s ": ~a" (linux-error-cause c))))))

(defun lerror (fmt &rest args) (error 'linux-error :message (apply #'format nil fmt args)))

(define-condition machine-stopped (linux-error) ())
(defparameter *ready-retry* 0.05 "Seconds that waits for a program of the guest pause between two tries.")
(define-condition deadline-exceeded (linux-error) () (:default-initargs :message "context deadline exceeded"))

(define-condition exit-error (linux-error)
  ((code :initarg :code :initform -1 :reader exit-error-code)
   (signal :initarg :signal :initform 0 :reader exit-error-signal)
   (stderr :initarg :stderr :initform nil :accessor exit-error-stderr))
  (:report (lambda (c s)
             (if (plusp (exit-error-signal c))
                 (format s "signal: ~a" (signal-string (exit-error-signal c)))
                 (format s "exit status ~d" (exit-error-code c))))))

(defstruct exec-result (stdout "") (stderr "") (exit-code 0) (signal 0))

(define-condition output-limit (linux-error)
  ((result :initarg :result :reader output-limit-result))
  (:default-initargs :message "linux: the program's output exceeds Limits.MaxExecOutputBytes"))

;;; Linux error numbers (same numbers and messages as go-linux's Errno)
(defparameter *errnos*
  '((:eperm 1 "operation not permitted") (:enoent 2 "no such file or directory") (:esrch 3 "no such process")
    (:eintr 4 "interrupted system call") (:eio 5 "input/output error") (:e2big 7 "argument list too long")
    (:ebadf 9 "bad file descriptor") (:echild 10 "no child processes") (:eagain 11 "resource temporarily unavailable")
    (:enomem 12 "cannot allocate memory") (:eacces 13 "permission denied") (:ebusy 16 "device or resource busy")
    (:eexist 17 "file exists") (:exdev 18 "invalid cross-device link") (:enotdir 20 "not a directory")
    (:eisdir 21 "is a directory") (:einval 22 "invalid argument") (:enfile 23 "too many open files in system")
    (:emfile 24 "too many open files") (:enotty 25 "inappropriate ioctl for device") (:efbig 27 "file too large")
    (:enospc 28 "no space left on device") (:espipe 29 "illegal seek") (:erofs 30 "read-only file system")
    (:emlink 31 "too many links") (:epipe 32 "broken pipe") (:enametoolong 36 "file name too long")
    (:enosys 38 "function not implemented") (:enotempty 39 "directory not empty")
    (:eloop 40 "too many levels of symbolic links") (:eproto 71 "protocol error")
    (:eoverflow 75 "value too large for defined data type") (:eilseq 84 "invalid or incomplete multibyte or wide character")
    (:eopnotsupp 95 "operation not supported") (:enetunreach 101 "network is unreachable")
    (:etimedout 110 "connection timed out") (:econnrefused 111 "connection refused") (:ehostunreach 113 "no route to host")
    (:estale 116 "stale file handle") (:edquot 122 "disk quota exceeded")))

(defun errno-value (key) (or (second (assoc key *errnos*)) (error "unknown errno ~s" key)))

(define-condition errno (linux-error)
  ((number :initarg :number :reader errno-number))
  (:report (lambda (c s)
             (let ((e (find (errno-number c) *errnos* :key #'second)))
               (if e (write-string (third e) s) (format s "Linux error ~d" (errno-number c)))))))

(define-condition path-error (linux-error)
  ((op :initarg :op :reader path-error-op)
   (path :initarg :path :reader path-error-path)
   (new-path :initarg :new-path :initform nil :reader path-error-new-path))
  (:report (lambda (c s)
             (format s "~a ~a~@[ ~a~]: ~a" (path-error-op c) (path-error-path c) (path-error-new-path c)
                     (linux-error-cause c))))
  (:documentation "An operation on a guest path failed: op names it (open, stat, rename...), and the cause is why
   (an errno, process-gone or file-closed). go-linux's fs.PathError and os.LinkError."))

(define-condition process-gone (linux-error) ()
  (:default-initargs :message "linux: the guest process is gone")
  (:documentation "The guest process of a host program or a guest-fs has ended (it was killed, or its machine
   stopped)."))

(define-condition file-closed (linux-error) ()
  (:default-initargs :message "file already closed"))

(defun make-errno (key-or-number)
  (make-condition 'errno :number (if (integerp key-or-number) key-or-number (errno-value key-or-number))))

(defun error-is (c target)
  "Whether c, or any of its causes, is target. target is a condition itself, a condition type, an errno key
   (:enoent etc.), an io/fs category (:not-exist :exist :permission :invalid; same as go-linux's Errno.Is),
   :stopped, :deadline, :closed (a closed guest-file) or :gone (an ended host program's process)."
  (loop while c
        do (when (cond ((typep target 'condition) (eq c target))
                       ((member target '(:not-exist :exist :permission :invalid))
                        (and (typep c 'errno)
                             (member (errno-number c)
                                     (mapcar #'errno-value (ecase target (:not-exist '(:enoent)) (:exist '(:eexist))
                                                             (:permission '(:eacces :eperm)) (:invalid '(:einval)))))))
                       ((eq target :stopped) (typep c 'machine-stopped))
                       ((eq target :deadline) (typep c 'deadline-exceeded))
                       ((eq target :closed) (typep c 'file-closed))
                       ((eq target :gone) (typep c 'process-gone))
                       ((keywordp target) (and (typep c 'errno) (= (errno-number c) (errno-value target))))
                       (t (typep c target)))
             (return t))
           (setf c (and (typep c 'linux-error) (linux-error-cause c)))))

;;; ---- Signals (Linux numbers; these differ from macOS: SIGUSR1 is 10 here) ----

(defparameter *signal-names*
  '((1 . "HUP") (2 . "INT") (3 . "QUIT") (4 . "ILL") (5 . "TRAP") (6 . "ABRT") (7 . "BUS") (8 . "FPE")
    (9 . "KILL") (10 . "USR1") (11 . "SEGV") (12 . "USR2") (13 . "PIPE") (14 . "ALRM") (15 . "TERM")
    (17 . "CHLD") (18 . "CONT") (19 . "STOP") (20 . "TSTP") (21 . "TTIN") (22 . "TTOU") (23 . "URG")
    (24 . "XCPU") (25 . "XFSZ") (26 . "VTALRM") (27 . "PROF") (28 . "WINCH") (29 . "IO") (30 . "PWR") (31 . "SYS")))
(defconstant +sighup+ 1) (defconstant +sigint+ 2) (defconstant +sigkill+ 9) (defconstant +sigterm+ 15)

(defun signal-name (n) (cdr (assoc n *signal-names*)))
(defun signal-string (n)
  (let ((name (signal-name n))) (if name (format nil "SIG~a" name) (format nil "signal ~d" n))))

(defun parse-signal (text)
  "Docker and OCI image notation: a name (with or without SIG, case-insensitive) or a number."
  (let ((n (handler-case (parse-integer text) (error () nil))))
    (cond (n (unless (<= 1 n 64) (lerror "linux: ~d is no signal of Linux" n)) n)
          (t (let* ((up (string-upcase text))
                    (name (if (and (>= (length up) 3) (string= "SIG" up :end2 3)) (subseq up 3) up)))
               (or (car (rassoc name *signal-names* :test #'string=))
                   (lerror "linux: ~s is no signal of Linux" text)))))))

;;; ---- Deadlines ----

(defun deadline-from (timeout) (and timeout (+ (now-seconds) (min timeout +longest-timeout+))))
(defun earlier (a b) (cond ((null a) b) ((null b) a) (t (min a b))))
(defun remaining (deadline) (and deadline (max 0 (- deadline (now-seconds)))))
(defun past-p (deadline) (and deadline (>= (now-seconds) deadline)))

(defmacro with-deadline-action ((deadline fired) action &body body)
  "Run body, and action in another thread if deadline is reached before body is done: one or the other. fired is true in body from
   then on, and a body that returns nevertheless is too late: deadline-exceeded, as action has undone what it returns."
  (let ((timer (gensym "TIMER")) (d (gensym "D")) (state (gensym "STATE")))
    `(let* ((,d ,deadline) (,state (list nil)) ; whichever comes first: :fired or :done
            (,timer (when ,d (sb-ext:make-timer (lambda () (unless (sb-ext:compare-and-swap (car ,state) nil :fired) ,action)) :thread t))))
       (symbol-macrolet ((,fired (eq (car ,state) :fired)))
         (when ,timer (sb-ext:schedule-timer ,timer (remaining ,d)))
         (unwind-protect (multiple-value-prog1 (progn ,@body)
                           (when (sb-ext:compare-and-swap (car ,state) nil :done) (error 'deadline-exceeded)))
           (sb-ext:compare-and-swap (car ,state) nil :done)
           (when ,timer (sb-ext:unschedule-timer ,timer)))))))

;;; ---- Byte pipes (Cmd's StdinPipe / StdoutPipe / StderrPipe) ----
;;; A replacement for Go's io.Pipe. The writer can buffer up to +pipe-capacity+; beyond that it waits for the
;;; reader.

(defstruct (bpipe (:constructor make-bpipe ()))
  (lock (sb-thread:make-mutex :name "bpipe"))
  (q (sb-thread:make-waitqueue))
  (chunks nil) (tail nil) (head 0) (size 0)
  (wclosed nil) (werr nil) (rclosed nil)
  (read-by nil) (write-by nil))         ; now-seconds times

(define-condition closed-pipe (linux-error) () (:default-initargs :message "io: read/write on closed pipe"))

(defun bpipe-write (p data &optional (start 0) (end (length data)))
  "Write data. Fails if the reader has closed."
  (sb-thread:with-mutex ((bpipe-lock p))
    (loop while (< start end)
          do (when (or (bpipe-rclosed p) (bpipe-wclosed p)) (error 'closed-pipe))
             (when (past-p (bpipe-write-by p)) (error 'deadline-exceeded))
             (let ((room (- +pipe-capacity+ (bpipe-size p))))
               (if (<= room 0)
                   (timed-wait (bpipe-q p) (bpipe-lock p) (bpipe-write-by p))
                   (let* ((n (min room (- end start)))
                          (cell (list (subseq data start (+ start n)))))
                     ;; Whole, also if a timeout of the caller's interrupts it: the size would be wrong, or the reader not woken
                     (sb-sys:without-interrupts
                       (if (bpipe-tail p) (setf (cdr (bpipe-tail p)) cell) (setf (bpipe-chunks p) cell))
                       (setf (bpipe-tail p) cell)
                       (incf (bpipe-size p) n)
                       (sb-thread:condition-broadcast (bpipe-q p)))
                     (incf start n)))))
    (- end start)))

(defun bpipe-read-some (p buf &optional (start 0) (end (length buf)))
  "Read what has arrived into buf (waiting until something arrives). Returns 0 at the end. If the writer
   closed with a failure, signal that condition."
  (sb-thread:with-mutex ((bpipe-lock p))
    (loop until (or (bpipe-chunks p) (bpipe-wclosed p) (bpipe-rclosed p))
          do (when (past-p (bpipe-read-by p)) (error 'deadline-exceeded))
             (timed-wait (bpipe-q p) (bpipe-lock p) (bpipe-read-by p)))
    (cond ((bpipe-rclosed p) (error 'closed-pipe))
          ((bpipe-chunks p)
           (let ((got 0))
             (sb-sys:without-interrupts
               (loop while (and (bpipe-chunks p) (< (+ start got) end))
                     do (let* ((c (first (bpipe-chunks p)))
                               (n (min (- (length c) (bpipe-head p)) (- end start got))))
                          (replace buf c :start1 (+ start got) :start2 (bpipe-head p) :end2 (+ (bpipe-head p) n))
                          (incf got n) (incf (bpipe-head p) n)
                          (when (= (bpipe-head p) (length c))
                            (pop (bpipe-chunks p)) (setf (bpipe-head p) 0)
                            (unless (bpipe-chunks p) (setf (bpipe-tail p) nil)))))
               (decf (bpipe-size p) got)
               (sb-thread:condition-broadcast (bpipe-q p)))
             got))
          ((bpipe-werr p) (error (bpipe-werr p)))
          (t 0))))

(defun bpipe-set-deadline (p &key (read nil read-p) (write nil write-p))
  "Set the times (now-seconds values; nil means none) at which waiting to read or write gives up, also what waits already."
  (sb-thread:with-mutex ((bpipe-lock p))
    (sb-sys:without-interrupts
      (when read-p (setf (bpipe-read-by p) read))
      (when write-p (setf (bpipe-write-by p) write))
      (sb-thread:condition-broadcast (bpipe-q p)))))

(defun bpipe-ready (p)
  "As octet-source-ready, of p's reader."
  (sb-thread:with-mutex ((bpipe-lock p))
    (cond ((bpipe-chunks p) :data)
          ((bpipe-rclosed p) nil)
          ((bpipe-wclosed p) (if (bpipe-werr p) :data :eof))))) ; a failure is read (signaled) at once

(defun bpipe-read-all (p)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buf (make-array 32768 :element-type '(unsigned-byte 8))))
    (loop for n = (bpipe-read-some p buf) until (zerop n)
          do (append-octets out (subseq buf 0 n)))
    (coerce out 'octets)))

(defun bpipe-close-write (p &optional err)
  "Close the writer: after reading what was buffered, the reader gets the end (or the failure, if err is
   given)."
  (sb-thread:with-mutex ((bpipe-lock p))
    (sb-sys:without-interrupts
      (unless (bpipe-wclosed p) (setf (bpipe-werr p) err (bpipe-wclosed p) t))
      (sb-thread:condition-broadcast (bpipe-q p)))))

(defun bpipe-close-read (p)
  "Close the reader: the writer (including one that is waiting) fails."
  (sb-thread:with-mutex ((bpipe-lock p))
    (sb-sys:without-interrupts
      (setf (bpipe-rclosed p) t (bpipe-chunks p) nil (bpipe-tail p) nil (bpipe-size p) 0)
      (sb-thread:condition-broadcast (bpipe-q p)))))

;;; ---- Byte buffer with a lock ----

(defstruct (obuf (:constructor make-obuf ()))
  (lock (sb-thread:make-mutex :name "obuf"))
  (bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))

(defun obuf-add (b data start end)
  (sb-thread:with-mutex ((obuf-lock b)) (append-octets (obuf-bytes b) (subseq data start end))))
(defun obuf-octets (b) (sb-thread:with-mutex ((obuf-lock b)) (coerce (obuf-bytes b) 'octets)))
(defun obuf-string (b) (from-utf8 (obuf-octets b)))
(defun obuf-sink (b) (lambda (data start end) (obuf-add b data start end)))

;;; ---- Machines ----

(defconstant +default-memory-bytes+ (* 256 1024 1024))

(defun open-image-file (path &key start size)
  "Open a distribution image file. If it does not exist, signal a not-exist errno. With start and size, the image is that part of the
   file: size octets from start."
  (check-type start (or null (integer 0)))
  (check-type size (or null (integer 1)))
  (unless (eq (null start) (null size)) (lerror "linux: image: a part of ~a needs both :start and :size" path))
  (let ((st (handler-case (sb-posix:stat path)
              (sb-posix:syscall-error (e)
                (error 'linux-error :message (format nil "open ~a: ~a" path (make-errno (sb-posix:syscall-errno e)))
                                    :cause (make-errno (sb-posix:syscall-errno e)))))))
    (when (and start (> (+ start size) (sb-posix:stat-size st)))
      (lerror "linux: image: ~a has ~d octets, not ~d from ~d on" path (sb-posix:stat-size st) size start))
    (%make-image-file :path (if (stringp path) path (sb-ext:native-namestring path)) :start start :size (or size (sb-posix:stat-size st)))))

(defstruct (machine (:constructor %make-machine))
  (state nil :type kernel-state :read-only t)
  env work-dir user exec-timeout max-output net
  image-config           ; of a machine on a container's image (container.lisp)
  ;; The sessions of the programs Cmds started in the image, for machine-kill-image-programs; those that ended are let go now and then
  (image-programs nil) (image-programs-lock (sb-thread:make-mutex :name "image's programs"))
  (closed nil)
  (peer nil)             ; its place on a network of machines (netjoin.lisp)
  (guest-lock (sb-thread:make-mutex :name "guest end"))
  (guest-done nil)
  (mounts nil)           ; the paths of its mounts, in the order they were made
  ;; Host programs (hostprog.lisp): the programs by the content of their files, how many run and may run, the
  ;; guest-fs processes waited for by the content of their files, and whether the host program port is served.
  (hp-lock (sb-thread:make-mutex :name "host programs"))
  (programs (make-hash-table :test 'equal)) (program-paths nil)
  (running 0) (max-programs 32)
  (fs-waiters (make-hash-table :test 'equal))
  (serving nil)
  ;; What machine-close closes too (published ports), and its lock
  (closers nil) (closers-lock (sb-thread:make-mutex :name "machine closers")))

(defun add-machine-closer (m fn)
  "Have machine-close call fn (once the machine has stopped). False, and fn not kept, if the machine is closed."
  (sb-thread:with-mutex ((machine-closers-lock m))
    (unless (machine-closed m)
      (push fn (machine-closers m))
      t)))

(defun remove-machine-closer (m fn)
  (sb-thread:with-mutex ((machine-closers-lock m))
    (setf (machine-closers m) (remove fn (machine-closers m)))))


(defun machine-result (m)
  "How the machine ended if it has stopped, nil if it is running."
  (ks-result (machine-state m)))

(defun stopped-condition (m)
  (let ((r (machine-result m)))
    (make-condition 'machine-stopped
                    :message (case (first r)
                               (:halt "linux: the machine has stopped: the guest powered off")
                               (:panic (format nil "linux: the machine has stopped: kernel panic: ~a" (third r)))
                               (:error (format nil "linux: the machine has stopped: ~a" (second r)))
                               (t "linux: the machine has stopped")))))

(defun check-live (m) (when (machine-result m) (error (stopped-condition m))))


(defvar *wait-for-network* t "Whether new-machine waits for the guest's network; run-console does so itself, beside the terminal")

(defconstant +prepare-timeout+ 120
  "Seconds the guest gets to boot and mount the machine's file systems (go-linux's prepareTimeout).")

(defmacro preparing-machine ((m) &body body)
  "Run body, what the started machine m needs before its user has it, and return m. If it fails m is closed, and the
   condition is a linux-error. m is closed once the failure has unwound, so that no lock taken where it was signaled is
   held while the machine stops."
  (let ((ok (gensym "OK")))
    `(let ((,ok nil))
       (unwind-protect
            (handler-bind ((error (lambda (e)
                                    (unless (typep e 'linux-error)
                                      (error 'linux-error :message (format nil "linux: ~a" e) :cause e)))))
              ,@body
              (setf ,ok t))
         (unless ,ok (machine-close ,m)))
       ,m)))

(defun new-machine (&key image env work-dir user (memory-bytes 0) exec-timeout max-exec-output-bytes
                      randomize-addresses mounts programs max-host-programs network join name aliases disconnected console (wasm (default-wasm)) cache jit)
  "Start a machine and return once the kernel starts running (the first program waits for the guest to boot;
   same as go-linux's New). image is an image path or the result of open-image-file. On a container's image programs run in the
   image's root, which this waits for, as user, in the directory and with the environment that the image names, under env, work-dir
   and user; paths of mounts, programs and files are the image's; a program or a user that is not there is exit code 127
   or 126, with the reason on standard error. env, work-dir and user
   are program defaults (go-linux's ProcessConfig), exec-timeout (seconds), max-exec-output-bytes and
   max-host-programs (how many processes may run a host program at once; nil is 32) are Limits. programs is a
   list of make-program, put in place once the guest has booted and mounted the mounts. mounts is a list of
   make-mount: with mounts, this waits for the guest to boot and mount them (as
   go-linux's New does). console is where the kernel console output goes (nil discards it). cache is where the
   translated kernel is kept, in a directory of its own there (by default, default-cache). While
   other machines run, wasm has to be the kernel that they use, and cache is not looked at: compiled functions go where theirs do. jit true offers
   the kernel's interpreter of the guest's code a JIT: it hands hot code over as wasm, compiled here on threads of
   their own while it goes on interpreting (machine-jit-stats). jit :direct (experimental; on arm64 only) runs
   the guest's code translated to the host's machine code instead.
   network is what the guest may reach outside, by name lookups, TCP and UDP: nil (it has no network device), t (anything
   but internal networks), a list of patterns (destination-matches-p), a predicate of a destination, or what make-network
   returns, which can also permit internal networks. With it, this waits for the guest to boot and configure its
   network: a fraction of a second, but about a minute when the kernel is run for the first time (see compile-kernel).
   join is a network of machines (make-machine-network), and name what the others on it call this one, which is also its host
   name; aliases are other names for it, which several may share. Whatever network says, they reach each other's servers on
   127.0.0.1, at every TCP port. disconnected true: none finds it until machine-network-connect. This waits as with network."
  (let* ((peer (read-join join name aliases disconnected))
         (network (or (as-network network) (and peer (make-network))))
         (mounts (resolve-mounts mounts))
         (programs (resolve-programs programs))
         (m (prog2 (need-guest-end programs peer image)
                (start-new-machine image env work-dir user memory-bytes exec-timeout max-exec-output-bytes
                               randomize-addresses console wasm cache jit network peer))))
    (preparing-machine (m)
      (when (and (machine-net m) *wait-for-network*) (wait-for-network m))
      ;; After the network, whose name servers it has, and its own name, and before what lies in it
      (let ((deadline (deadline-from +prepare-timeout+)))
        (name-machine m deadline)
        (enter-image m deadline)
        (mount-all m mounts deadline)
        (install-programs m programs max-host-programs deadline)))))

(defun need-guest-end (programs peer image)
  "Have the guest's end before a machine with these is started: later, the machine and a time limit would wait for the user's answer."
  (when (or programs peer (container-image-p image)) (guest-end-bytes)))

(defun start-new-machine (image env work-dir user memory-bytes exec-timeout max-exec-output-bytes
                          randomize-addresses console wasm cache jit network peer &optional snapshot)
  "peer: its place on a network of machines, which this takes. snapshot: what the machine goes on from (restore-machine) instead of
   booting; then the others do not find it yet (peer-found)."
  (let ((state (new-kernel-state)) (started nil))
    (with-state (state)
      (unwind-protect
           (progn
             (when peer
               (guest-end-bytes)        ; which takes the connections: an error here if there is none, not when one is made
               (peer-join peer))
             (let ((m (sb-thread:with-mutex (*machine-lock*)
                        (start-in-state image env work-dir user memory-bytes exec-timeout max-exec-output-bytes
                                        randomize-addresses console wasm cache jit network peer snapshot))))
               (when (and peer (not snapshot)) (peer-found peer))
               (setf started t)
               m))
        ;; What it was given already; nobody else would give it back. Without the lock: it may wait
        (unless started
          (when peer (peer-leave peer))
          ;; The kernel first: net-close may wait, and be left
          (unwind-protect (end-kernel)
            (when *net* (ignore-errors (net-close *net*)))))))))

(defmacro with-linux-errors ((what) &body body)
  "An error in body is a linux-error, which says what could not be done if it was none."
  (let ((e (gensym "E")))
    `(handler-case (progn ,@body)
       (linux-error (,e) (error ,e))
       (error (,e) (error 'linux-error :message (format nil "linux: ~@[~a: ~]~a" ,what ,e) :cause ,e)))))

(defvar *processors* 1 "How many processors a new machine has, 16 at most. More than one needs unkernel's kernel for several, which is
  not fetched: another starts one alone")

(defun start-in-state (image env work-dir user memory-bytes exec-timeout max-exec-output-bytes
                       randomize-addresses console wasm cache jit network peer snapshot)
  "Fill the present state, a new one, start its kernel and return its machine."
  (with-linux-errors ("kernel") (use-kernel wasm (if cache (cache-in cache wasm) (default-cache wasm))))
  (let ((size (if (zerop memory-bytes) +default-memory-bytes+ memory-bytes))
        (min (initial-memory-bytes)))
    (when (< size min)
      (lerror "linux: kernel: MemoryBytes ~d is below the kernel image size ~d" size min))
    (setf *ram-bytes* (* 65536 (ceiling size 65536))))
  (when image
    ;; An image-file is one file, whatever its name
    (let ((disks (if (image-file-p image) (list image) (namestring image))))
      (with-linux-errors (nil)
        (attach-disks disks)
        (check-disks-free))))
  (setf *cpu-count* *processors*)
  (when snapshot
    (when (> *cpu-count* 1) (lerror "linux: a saved machine has one processor"))
    (check-snapshot-fits snapshot))
  (setf *cmdline-extra* (if randomize-addresses " kw.aslr=1" "")
        *direct* (eq jit :direct)
        *jit* (and jit (not *direct*))
        *console* (or console (make-broadcast-stream))
        *net* (and network (make-net :rules network :peer peer)))
  (with-linux-errors ("the kernel cannot be started") (ready-state))
  (when snapshot (place-snapshot snapshot))
  (let ((m (%make-machine :state (current-state) :env env :work-dir work-dir :user user :exec-timeout exec-timeout
                          :max-output max-exec-output-bytes :net *net* :peer peer
                          :image-config (and (plusp (length *disks*)) (disk-config (aref *disks* 0))))))
    ;; First: if it cannot be started, there is no machine that would seem to run
    (when *net* (start-network m *net*))
    (with-linux-errors ("the kernel cannot be started") (start-machine snapshot))
    (when peer (setf (peer-machine peer) m))
    m))

(defun start-network (m net)
  (handler-case (net-start net)
    (error (e) (error 'linux-error :message (format nil "linux: network: ~a" e) :cause e)))
  (add-machine-closer m (lambda () (net-close net))))

(defun end-kernel (&optional (timeout 10))
  "Stop the kernel of the present state, if it runs, and give back what it held: once no task can touch it (go-linux's Close does the same).
   If a task does not let go within timeout seconds, it does that itself when it ends. Any number of threads may call this."
  (stop-machine)
  (stop-jit)
  (when (wait-workers-idle timeout) (release-state)))

(defun machine-close (m)
  "Stop and release the machine. Running programs end too. Safe to call any number of times."
  (unwind-protect
       ;; Waited for once: also if that was left, or a task did not end
       (with-state ((machine-state m)) (end-kernel (if (machine-closed m) 0 10)))
    ;; Each time: an earlier one may have been interrupted
    (when (machine-peer m) (peer-leave (machine-peer m)))
    (dolist (fn (sb-thread:with-mutex ((machine-closers-lock m))
                  (setf (machine-closed m) t) ; no more come after this
                  (shiftf (machine-closers m) nil)))
      (ignore-errors (funcall fn))))
  nil)

(defun machine-stopped-p (m) (and (machine-result m) t))

(defun machine-jit-stats (m)
  "What kwemu's JIT did on machine m since it started, also when it has stopped or is closed, as a plist: :requests (modules kwemu handed over),
   :compiled, :memo-hits (compiled already, for this or another machine), :disk-hits (compiled by an earlier process, loaded
   from the cache), :installed, :stale (compiled after
   kwemu let the slot go), :refused (not of kwemu's form, or not compiled), :queue-full (refused: too many
   waiting), :frees, :compile-seconds and :pending. All
   zeros without :jit. With :jit :direct, others: :native and :kwemu (instructions run as machine code, and by kwemu),
   :blocks (translated), :refused (by the verifier), and more."
  (let ((direct (ks-direct (machine-state m))))
    (cond ((consp direct) direct) (direct (direct-stats direct)) (t (with-state ((machine-state m)) (jit-stats))))))

;;; ---- Cmd ----

(defstruct (terminal (:constructor make-terminal (&key (rows 0) (cols 0) (term ""))))
  rows cols term)

(defstruct (cmd (:constructor %make-cmd))
  machine args env dir user terminal stdin stdout stderr
  process (copies nil) (copy-err nil) (copy-lock (sb-thread:make-mutex :name "cmd copy")) (started nil)
  (resize-lock (sb-thread:make-mutex :name "cmd resize"))
  own-stdin own-stdout own-stderr) ; the Cmd's own pipes (made by StdinPipe etc.)

(defun machine-command (m name &rest args)
  "A Cmd that runs name with args (shaped like os/exec's Cmd). Can be run only once."
  (%make-cmd :machine m :args (cons name args)))

(defun cmd-string (c) (format nil "~{~a~^ ~}" (cmd-args c)))

(defun cmd-copy-failed (c err)
  (sb-thread:with-mutex ((cmd-copy-lock c))
    (unless (cmd-copy-err c) (setf (cmd-copy-err c) err))))

(defun sink-writer (sink)
  "Output destination -> a function taking (data start end). nil discards."
  (etypecase sink
    (null nil)
    (function sink)
    (bpipe (lambda (d s e) (bpipe-write sink d s e)))
    (stream (lambda (d s e) (write-sequence d sink :start s :end e) (force-output sink)))))

(defun source-reader (src)
  "Input -> (buf start end) -> number read (0 at the end)."
  (etypecase src
    (function src)
    (bpipe (lambda (b s e) (bpipe-read-some src b s e)))
    (stream (lambda (b s e) (- (read-sequence b src :start s :end e) s)))))

(defun cmd-copy-out (c sink spipe own-pipe)
  "Copy one output stream to sink until it ends. If sink fails, kill the program (its output has nowhere to
   go). When done, close the Cmd's own pipe."
  (let ((w (sink-writer sink)) (p (cmd-process c)))
    (push (spawn (lambda ()
                   (unwind-protect
                        (loop for chunk = (handler-case (spipe-read spipe) (error () nil))
                              while chunk
                              do (when w
                                   (handler-case (funcall w chunk 0 (length chunk))
                                     ;; The Cmd's own pipe closed by its reader: the rest is dropped, as
                                     ;; output nobody wants (the program is not killed for it)
                                     (closed-pipe (e)
                                       (if (and own-pipe (eq sink own-pipe))
                                           (setf w nil)
                                           (progn (cmd-copy-failed c e)
                                                  (spawn (lambda () (session-close p)))
                                                  (return))))
                                     (error (e)
                                       (cmd-copy-failed c e)
                                       (spawn (lambda () (session-close p)))
                                       (return)))))
                     (when own-pipe (bpipe-close-write own-pipe)))))
          (cmd-copies c))))

(defun cmd-copy-in (c src)
  "Copy standard input, then send end of input. Failing to write (a program that ended without reading) is not
   a failure. Failing to read is a Wait failure if the program is still running (same as os/exec)."
  (let ((p (cmd-process c)))
    (spawn (lambda ()
             (block copy
               (typecase src
                 (null)
                 ((or string vector)
                  (ignore-errors (session-write p (if (stringp src) (utf8 src) (coerce src 'octets)))))
                 (t
                  (let ((read (source-reader src))
                        (buf (make-array 32768 :element-type '(unsigned-byte 8))))
                    (loop (let ((n (handler-case (funcall read buf 0 (length buf))
                                     (error (e)
                                       (unless (sp-finished p) (cmd-copy-failed c e))
                                       (return-from copy)))))
                            (when (zerop n) (return-from copy))
                            (handler-case (session-write p (if (= n (length buf)) buf (subseq buf 0 n)))
                              (error () (return-from copy)))))))))
             (session-close-stdin p)))))

(defun session-terminal (c)
  (let ((tm (cmd-terminal c)))
    (when tm
      (if (and (plusp (terminal-rows tm)) (plusp (terminal-cols tm)))
          (list (terminal-rows tm) (terminal-cols tm) (terminal-term tm))
          (list 24 80 (terminal-term tm))))))

(defun dial-machine (m deadline)
  "Connect to machine m's session service, once the guest has booted."
  (handler-case (dial-session (machine-state m) :timeout (or (remaining deadline) (* 30 86400)))
    (error (e)
      (cond ((machine-result m) (error (stopped-condition m)))
            ((past-p deadline) (error 'deadline-exceeded))
            ((typep e 'linux-error) (error e))
            (t (error 'linux-error :message (format nil "linux: connecting to the guest: ~a" e) :cause e))))))

(defun cmd-start-session (c args env dir user terminal deadline)
  "Start running args in the guest as this Cmd's program (go-linux's Cmd.start)."
  (setf (cmd-started c) t)
  (let ((m (cmd-machine c)))
    (check-live m)
    (let ((conn (dial-machine m deadline)))
      (let ((p (with-deadline-action (deadline fired) (ignore-errors (vsock-close conn))
                 (handler-case (session-start (vsock-conn-ops conn) args :state (machine-state m) :env env :dir dir :user (or user "")
                                              :terminal terminal)
                   (session-too-long ()
                     (error 'linux-error :message (format nil "linux: cannot run ~s: ~a" (first (cmd-args c)) (make-errno :e2big))
                                         :cause (make-errno :e2big)))
                   (error (e)
                     (cond (fired (error 'deadline-exceeded))
                           ((and (typep e 'session-error) (eq (session-error-kind e) :protocol))
                            (lerror "linux: cannot run ~s: ~a" (first (cmd-args c)) (session-error-message e)))
                           ((machine-result m) (error (stopped-condition m)))
                           (t (error e))))))))
        (setf (cmd-process c) p)
        (cmd-copy-out c (cmd-stdout c) (sp-stdout p) (cmd-own-stdout c))
        (cmd-copy-out c (cmd-stderr c) (sp-stderr p) (cmd-own-stderr c))
        (cmd-copy-in c (cmd-stdin c))
        c))))

(defun %cmd-start (c deadline)
  (when (cmd-started c) (lerror "linux: Cmd already started"))
  (let ((m (cmd-machine c)))
    (unless (cmd-args c) (lerror "linux: no program to run"))
    (when (machine-image-config m)
      (cmd-start-session c (image-program m c) nil "/" "root" (session-terminal c) deadline)
      (sb-thread:with-mutex ((machine-image-programs-lock m))
        (setf (machine-image-programs m) (cons (cmd-process c) (delete-if #'sp-finished (machine-image-programs m)))))
      (return-from %cmd-start c))
    (cmd-start-session c (cmd-args c) (append (machine-env m) (cmd-env c))
                       (or (cmd-dir c) (machine-work-dir m)) (or (cmd-user c) (machine-user m))
                       (session-terminal c) deadline)))

(defun cmd-start (c &key timeout)
  "Start the program. Wait for it to end with cmd-wait to release it."
  (%cmd-start c (deadline-from timeout)))

(defun %cmd-wait (c deadline)
  (let ((p (cmd-process c)) (m (cmd-machine c)))
    (unwind-protect
         (progn
           (unless (wait-done p (remaining deadline))
             ;; Deadline: abandon the program (it gets SIGHUP when the connection is closed)
             (session-close p)
             (mapc #'join (cmd-copies c))
             (error 'deadline-exceeded))
           (mapc #'join (cmd-copies c))
           (let ((copy-err (sb-thread:with-mutex ((cmd-copy-lock c)) (cmd-copy-err c)))
                 (err (sp-err p)) (status (sp-status p)))
             (cond (copy-err (error copy-err))
                   (err (if (machine-result m) (error (stopped-condition m)) (error err)))
                   ((getf status :signaled) (error 'exit-error :code -1 :signal (getf status :code)))
                   ((/= (getf status :code) 0) (error 'exit-error :code (getf status :code)))
                   (t nil))))
      ;; Writes to StdinPipe after the end fail
      (when (cmd-own-stdin c) (bpipe-close-read (cmd-own-stdin c))))))

(defun cmd-wait (c &key timeout)
  "Wait for a started program to end. Returns nil on code 0, otherwise signals exit-error."
  (unless (cmd-process c) (lerror "linux: Cmd not started"))
  (%cmd-wait c (deadline-from timeout)))

(defun cmd-run (c &key timeout)
  "Run and wait for the end. The deadline is the earlier of timeout and the Limits exec-timeout (when reached,
   kill the program and signal deadline-exceeded)."
  (let ((deadline (earlier (deadline-from timeout) (deadline-from (machine-exec-timeout (cmd-machine c))))))
    (%cmd-start c deadline)
    (%cmd-wait c deadline)))

(defun cmd-output (c &key timeout)
  "Run and return standard output (bytes). If Stderr is nil, put the first 32KiB of standard error in the
   exit-error's stderr."
  (when (cmd-stdout c) (lerror "linux: Stdout already set"))
  (let ((out (make-obuf)) (first nil))
    (setf (cmd-stdout c) (obuf-sink out))
    (unless (cmd-stderr c)
      (setf first (make-obuf)
            (cmd-stderr c) (lambda (d s e)
                             (let ((room (- 32768 (length (obuf-bytes first)))))
                               (when (plusp room) (obuf-add first d s (min e (+ s room))))))))
    (handler-case (cmd-run c :timeout timeout)
      (exit-error (e)
        (when first (setf (exit-error-stderr e) (obuf-octets first)))
        (error e)))
    (obuf-octets out)))

(defun cmd-combined-output (c &key timeout)
  "Run and return standard output and standard error combined."
  (when (cmd-stdout c) (lerror "linux: Stdout already set"))
  (when (cmd-stderr c) (lerror "linux: Stderr already set"))
  (let ((both (make-obuf)))
    (setf (cmd-stdout c) (obuf-sink both) (cmd-stderr c) (obuf-sink both))
    (cmd-run c :timeout timeout)
    (obuf-octets both)))

(defun cmd-stdin-pipe (c)
  "A pipe to standard input (write with bpipe-write, end input with bpipe-close-write). Call before Start."
  (when (cmd-stdin c) (lerror "linux: Stdin already set"))
  (when (cmd-started c) (lerror "linux: StdinPipe after the Cmd started"))
  (let ((p (make-bpipe))) (setf (cmd-stdin c) p (cmd-own-stdin c) p) p))

(defun cmd-stdout-pipe (c)
  "A pipe from standard output (read with bpipe-read-some / bpipe-read-all). It ends when output ends. Read it
   fully before Wait."
  (when (cmd-stdout c) (lerror "linux: Stdout already set"))
  (when (cmd-started c) (lerror "linux: StdoutPipe after the Cmd started"))
  (let ((p (make-bpipe))) (setf (cmd-stdout c) p (cmd-own-stdout c) p) p))

(defun cmd-stderr-pipe (c)
  (when (cmd-stderr c) (lerror "linux: Stderr already set"))
  (when (cmd-started c) (lerror "linux: StderrPipe after the Cmd started"))
  (let ((p (make-bpipe))) (setf (cmd-stderr c) p (cmd-own-stderr c) p) p))

(defun session-call (c fn &rest args)
  "Call a session function on c's program; its failure is the machine's stop when the machine has stopped,
   otherwise a linux-error caused by it."
  (handler-case (apply fn (cmd-process c) args)
    (error (e)
      (let ((m (cmd-machine c)))
        (if (machine-result m)
            (error (stopped-condition m))
            (error 'linux-error :message (format nil "linux: ~a" e) :cause e))))))

(defparameter *of-a-session*
  "{ read -r stat < \"/proc/$1/stat\"; } 2>/dev/null || exit 0
stat=${stat##*) ? }
{ read -r parent < \"/proc/${stat%% *}/comm\"; } 2>/dev/null || exit 0
[ \"$parent\" = kwtty ] || exit 0
"
  "Ends unless the process $1 is a session's program: once such a one has ended, its number, and its terminal's, may be another's.")

(defparameter *signal-program* "kill -\"$2\" \"$1\" || [ ! -e \"/proc/$1\" ]" "Sends the process $1 signal $2.")

(defparameter *resize-program*
  "/run/kw-lower/bin/stty -F \"/dev/pts/$2\" rows \"$3\" cols \"$4\" || [ ! -e \"/proc/$1\" ]"
  "Gives the terminal $2 of the process $1 $3 rows and $4 columns. stty is not the last command, for which the shell might make way: it
   leads its session, and a leader that opens a terminal can become the terminal's owner.")

(defun %cmd-signal (c sig deadline)
  (unless (cmd-process c) (lerror "linux: Cmd not started"))
  (let ((name (signal-name sig)))
    (unless name (lerror "linux: ~a cannot be sent to a program" (signal-string sig)))
    (unless (session-call c #'session-signal name)
      (by-another-session c "send a signal" *signal-program* (list sig) deadline))
    nil))

(defun by-another-session (c what program args deadline)
  "Do to c's program what would wait behind its input: run program, with the program's process and args. Nothing if it has ended."
  (let* ((p (cmd-process c)) (pid (sp-pid p)))
    ;; The last session with this number is the one that has it
    (when (eq p (with-state ((sp-state p)) (sb-thread:with-mutex (*sessions-lock*) (find pid *sessions* :key #'sp-pid))))
      (handler-case (prepare-guest (cmd-machine c) what
                                   (list* "/run/kw-lower/bin/sh" "-c" (concatenate 'string *of-a-session* program) "sh"
                                          (mapcar #'princ-to-string (cons pid args)))
                                   :deadline deadline)
        (linux-error (e) (error e))
        (error (e) (error 'linux-error :message (format nil "linux: ~a: ~a" what e) :cause e))))))

(defun cmd-signal (c sig)
  "Send a signal to the running program (named ones only; real-time signals cannot be sent). It arrives also if the program does not
   read its standard input, and then maybe before what was written there."
  (%cmd-signal c sig nil))

(defun cmd-stop (c &key timeout)
  "Same as docker stop: send SIGTERM, or the stop signal of the machine's container image, and wait for the end;
   SIGKILL when timeout is reached. Returns the same as Wait. For a program that does not read its input both are sent another way:
   then a timeout of 0 may leave no time for the first, and it is deadline-exceeded if the guest cannot send SIGKILL in a minute."
  (unless (cmd-process c) (lerror "linux: Cmd not started"))
  (let ((deadline (deadline-from timeout)))
    (handler-case (%cmd-signal c (stop-signal (cmd-machine c)) deadline)
      (deadline-exceeded () nil))
    (unless (wait-done (cmd-process c) (remaining deadline))
      (%cmd-signal c +sigkill+ (deadline-from 60)))
    (%cmd-wait c nil)))

(defun cmd-resize (c rows cols)
  "Report the terminal window size (the program receives SIGWINCH). It arrives also if the program does not read its input; a size of 0
   does not then, and it is deadline-exceeded if the guest cannot do it in a minute
   (not counting earlier calls, which come first)."
  (unless (cmd-process c) (lerror "linux: Cmd not started"))
  (unless (cmd-terminal c) (lerror "linux: the Cmd's program runs on no terminal"))
  ;; One at a time: the two ways take unlike times, and the last size is to stay
  (sb-thread:with-mutex ((cmd-resize-lock c))
    (unless (session-call c #'session-resize rows cols)
      (by-another-session c "resize the terminal" *resize-program* (list (sp-pts (cmd-process c)) (ldb (byte 16 0) rows) (ldb (byte 16 0) cols))
                          (deadline-from 60))))
  nil)

;;; ---- Exec ----

(defun output-budget (limit)
  "The Limits max-exec-output-bytes shared by a program's outputs: (values wrap over-p). wrap turns a sink (a
   function of data start end) into one that passes on what the budget leaves and then fails, which kills the
   program; over-p tells whether the budget was spent. A limit of nil or 0 is no limit."
  (let ((left (or limit 0)) (over nil) (lock (sb-thread:make-mutex :name "output budget")))
    (values (lambda (sink)
              (if (and limit (plusp limit))
                  (lambda (d s e)
                    (let ((n (sb-thread:with-mutex (lock)
                               (let ((n (min (- e s) left)))
                                 (when (< n (- e s)) (setf over t))
                                 (decf left n)
                                 n))))
                      (funcall sink d s (+ s n))
                      (when (sb-thread:with-mutex (lock) over) (lerror "output budget spent"))))
                  sink))
            (lambda () (sb-thread:with-mutex (lock) over)))))

(defun machine-exec (m args &key timeout)
  "Run args to completion and return an exec-result (output as strings). Ending with a nonzero code is not a
   failure. If output exceeds the Limits max-exec-output-bytes, kill the program and signal output-limit (with
   the result)."
  (let ((c (apply #'machine-command m args))
        (out (make-obuf)) (err (make-obuf)))
    (multiple-value-bind (limited over-p) (output-budget (machine-max-output m))
      (setf (cmd-stdout c) (funcall limited (obuf-sink out)) (cmd-stderr c) (funcall limited (obuf-sink err)))
      (let* ((failure (handler-case (progn (cmd-run c :timeout timeout) nil) (error (e) e)))
             (res (make-exec-result :stdout (obuf-string out) :stderr (obuf-string err))))
        (cond ((funcall over-p) (error 'output-limit :result res))
              ((typep failure 'exit-error)
               (setf (exec-result-exit-code res) (exit-error-code failure)
                     (exec-result-signal res) (exit-error-signal failure))
               res)
              (failure (error failure))
              (t res))))))

;;; ---- Guest tools (as root from /; outside the machine's environment and deadline) ----

(defun run-system (m args &key stdin deadline)
  "Run a guest tool as root. A failed tool reports what it wrote to standard error, if anything (cause is
   exit-error)."
  (let* ((stderr (make-obuf))
         (c (%make-cmd :machine m :args args :stdin stdin :stderr (obuf-sink stderr))))
    (cmd-start-session c args nil "/" "root" nil deadline)
    (handler-case (%cmd-wait c deadline)
      (exit-error (e)
        (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) (obuf-string stderr))))
          (if (plusp (length text))
              (error 'linux-error :message text :cause e)
              (error e)))))))

;;; ---- The network ----

(defconstant +network-timeout+ 600
  "Seconds the guest gets to boot and configure its network. The first boot of a kernel compiles much of it on the way: about
   65 seconds on an idle host.")

(defparameter *network-wait*
  "PATH=/run/kw-lower/bin
up() { /usr/lib/kw/net wait 2>/dev/null; ip -4 addr show dev eth0 2>/dev/null | grep -q 'inet '; }
up || { rm -f /run/kw-net.msg; /usr/lib/kw/net background; up; } || { echo 'no DHCP lease on eth0' >&2; exit 1; }"
  "Wait until the guest's boot has configured eth0. Its DHCP client gives up after three tries a second apart, in which a
   kernel used for the first time may still be compiling the functions it needs: so it gets a second round. Whether there is
   an address decides, as 'net wait' reports a failure only where the boot left DHCP to a job (a distribution's does not).")

(defun tool-failure-p (e)
  "Whether run-system's error e is the tool's own: it ran, and failed."
  (or (typep e 'exit-error) (typep (linux-error-cause e) 'exit-error)))

(defun prepare-guest (m what args &key stdin deadline may-fail)
  "run-system for what a machine needs before its user has it: a failure says what it was for. may-fail: the tool may."
  (handler-case (run-system m args :stdin stdin :deadline deadline)
    (machine-stopped (e) (error e))
    (deadline-exceeded (e)
      (error 'deadline-exceeded :message (format nil "linux: ~a: the guest did not do it in time" what) :cause e))
    (linux-error (e)
      (unless (and may-fail (tool-failure-p e))
        (error 'linux-error :message (format nil "linux: ~a: ~a" what e) :cause e)))))

(defun wait-for-network (m)
  (handler-case (run-system m (list "sh" "-c" *network-wait*) :deadline (deadline-from +network-timeout+))
    (machine-stopped (e) (error e))
    (deadline-exceeded (e)
      (error 'deadline-exceeded :message "linux: network: the guest did not configure it in time" :cause e))
    (linux-error (e) (error 'linux-error :message (format nil "linux: network: ~a" e) :cause e))))

(defun name-machine (m deadline)
  "A machine on a network of machines is called by its name there."
  (when (machine-peer m)
    (prepare-guest m "the machine's name" (list "hostname" (peer-host-name (machine-peer m))) :deadline deadline)))

;;; ---- Guest end (go-linux's internal/hostprog/guest; an aarch64 Go executable for the guest) ----

(defparameter +guest-end+ "/usr/lib/go-linux/hostprog")
(defparameter +guest-end-rule+ "go-linux")
(defparameter +guest-copy+ "/usr/lib/go-linux/copy")
(defparameter +guest-enter+ "/usr/lib/go-linux/enter")
(defparameter +guest-init+ "/usr/lib/go-linux/init")
(defparameter +guest-kill-all+ "/usr/lib/go-linux/killall")
(defparameter +guest-magic+ (format nil "~cgo-linux-program~%" (code-char 127)))
(defconstant +copy-errno-base+ 64)
(defconstant +copy-without-errno+ 255)
(defconstant +max-guest-path+ 4096)

(defparameter +install-guest-end+
  "set -e
d=/proc/sys/fs/binfmt_misc
mountpoint -q $d || mount -t binfmt_misc binfmt_misc $d
[ ! -e \"$d/$2\" ] || echo -1 > \"$d/$2\"
mkdir -p \"$(dirname \"$1\")\"
rm -f \"$1\"
cat > \"$1\"
chmod 755 \"$1\"
for name in enter forward init copy killall; do ln -sf \"$(basename \"$1\")\" \"$(dirname \"$1\")/$name\"; done
printf '%s' \"$3\" > $d/register")

(defparameter +remove-guest-end+
  "d=/proc/sys/fs/binfmt_misc
[ ! -e \"$d/$2\" ] || echo -1 > \"$d/$2\"
cd \"$(dirname \"$1\")\" && rm -f \"$(basename \"$1\")\" enter forward init copy killall")

(defvar *guest-end-bytes* nil "The guest end executable (in the core if it was read when building the core)")

(defun guest-end-bytes ()
  "The guest end executable. part-missing without one: what will need it calls this first, where the user can still be asked."
  (or *guest-end-bytes*
      (setf *guest-end-bytes* (read-guest-end (need-part :guest-end)))))

(defun read-guest-end (file)
  (let ((bytes (handler-case (read-file-octets (if (stringp file) (native-file file) file))
                 (error (e) (error 'linux-error :cause e :message (format nil "linux: the guest's end ~a (GO_LINUX_GUEST_END) cannot be read: ~a" file e))))))
    (check-fetched (find-part :guest-end) file (hex-digest (sb-md5:md5sum-sequence bytes)))
    bytes))

(defun guest-end-registration ()
  "binfmt_misc rule: run files starting with the magic via the guest end. P (preserve the invoked name), F
   (open it now)."
  (format nil ":~a:M::~{\\x~(~2,'0x~)~}::~a:PF" +guest-end-rule+ (coerce (utf8 +guest-magic+) 'list) +guest-end+))

(defun install-guest-end (m deadline)
  "Install the guest end into the machine only once."
  (sb-thread:with-mutex ((machine-guest-lock m))
    (unless (machine-guest-done m)
      (handler-case
          (run-system m (list "sh" "-c" +install-guest-end+ "sh" +guest-end+ +guest-end-rule+ (guest-end-registration))
                      :stdin (guest-end-bytes) :deadline deadline)
        ((or machine-stopped deadline-exceeded) (e) (error e))
        (error (e) (error 'linux-error :message (format nil "linux: install the guest's end: ~a" e) :cause e)))
      (setf (machine-guest-done m) t))))

;;; ---- CopyTo / CopyFrom ----

(define-condition copy-error (linux-error)
  ((path :initarg :path :reader copy-error-path)
   (said :initarg :said :reader copy-error-said))
  (:report (lambda (c s)
             (if (and (string= (copy-error-said c) "") (linux-error-cause c))
                 (format s "linux: copy ~a: ~a" (copy-error-path c) (linux-error-cause c))
                 (format s "linux: copy ~a: ~a" (copy-error-path c) (copy-error-said c))))))

(defun guest-path-problem (name)
  "Why name cannot be a guest path (an errno), or nil."
  (cond ((string= name "") (make-errno :enoent))
        ((>= (length (utf8 name)) +max-guest-path+) (make-errno :enametoolong))
        ((find (code-char 0) name) (make-errno :einval))))

(defun machine-copy (m way name in out timeout)
  (let ((perr (guest-path-problem name)))
    (when perr (error 'copy-error :path name :said (princ-to-string perr) :cause perr)))
  (check-live m)
  (guest-end-bytes)
  (let ((deadline (deadline-from timeout)))
    (install-guest-end m deadline)
    (let* ((stderr (make-obuf))
           (args (list +guest-copy+ (machine-root m) way name))
           (c (%make-cmd :machine m :args args :stdin in :stdout out :stderr (obuf-sink stderr))))
      (cmd-start-session c args nil "/" "root" nil deadline)
      (handler-case (%cmd-wait c deadline)
        (exit-error (e)
          (let ((code (exit-error-code e)))
            (error 'copy-error :path name
                               :said (string-trim '(#\Space #\Tab #\Newline #\Return) (obuf-string stderr))
                               :cause (if (< +copy-errno-base+ code +copy-without-errno+)
                                          (make-errno (- code +copy-errno-base+))
                                          e))))))))

(defun machine-copy-to (m dir archive &key timeout)
  "Extract a tar archive (bytes, a bpipe, a reader function or a binary stream) into dir on the machine (same
   as docker cp. dir is created if missing. Modes, owners and times are kept as in the archive. Written by
   root)."
  (machine-copy m "in" dir archive nil timeout)
  nil)

(defun machine-copy-from (m name &key sink timeout)
  "Write a file or directory (with its contents) of the machine as tar. If sink is nil, return bytes. Names in
   the archive start from the last element of name (same as docker cp)."
  (let ((buf (unless sink (make-obuf))))
    (machine-copy m "out" name nil (or sink (obuf-sink buf)) timeout)
    (when buf (obuf-octets buf))))
