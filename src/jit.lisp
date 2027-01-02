;;;; The host side of kwemu's JIT. kwemu (the kernel's interpreter of the guest's aarch64 code) turns hot guest
;;;; code into small wasm modules and hands them to the host to compile into its function table
;;;; (kw_host_jit_compile). Here they go through the same translator as the kernel, and SBCL's compile.
;;;;
;;;; Compiling here costs a thousand times what a browser's engine does (about 30 ms a KiB of module), so it
;;;; happens on threads of its own: kw_host_jit_compile reads, checks and translates the module, answers, and
;;;; leaves kwemu's stub in the slot; the compiled function takes the slot when it is ready. A stub hands the
;;;; block back at its first op, so until then kwemu interprets the block as before (unkernel's
;;;; .agents/kwemu.md, Slots).
;;;;
;;;; Compiled modules are kept: in the process (by their MD5, for later machines) and on disk, next to the
;;;; kernel's own fasls (jit/<MD5>.fasl), for later processes; a core built from the cache holds them all.
(in-package :cl-linux)

(defvar *jit-threads* nil
  "How many modules are compiled at once (nil: from the processors and the free heap, at least 1 and at most 4)")
(defvar *jit-cache* t "Whether compiled modules are kept on disk, under the kernel's cache (jit/)")
(defparameter *jit-heap-per-thread* (* 384 1024 1024)
  "Free heap a compiling thread needs. A big module's compile holds about 90 MB, and the collector needs room to
   copy: four at once on SBCL's default heap (1 GB) exhaust it")
(defparameter *jit-memo-limit* 2048 "How many compiled modules are kept to be used again (about 50 KB each)")
(defparameter *jit-queue-limit* 256 "How many modules of a machine may wait to be compiled; past it, kwemu's are refused")
(defparameter *jit-queue-total* 768 "What all machines together should not pass (about 160 KB each): with many, each has a smaller share")

(defconstant +jit-cap-available+ 1)
(defconstant +jit-cap-memory32+ 2)
(defconstant +jit-type+ (type-number (make-functype :params '(:i64 :i64 :i64 :i64) :results '(:i64))) "Of a module's function f")
(defconstant +jit-slow+ 2
  "kw_host_jit_compile's answer for a module taken: blocks wait twice kwemu's threshold before they are compiled,
   as kwemu asks of a host whose compiles are slow (one step up is the most it takes)")

;;; What all machines share: the compiled modules, the queue and the threads that compile. What is of one machine is in its state
;;; (*jit*, *jit-open*, *jit-slots*, *jit-stats*). All of it is under *jit-lock*, but for the table's slots, which kernel tasks
;;; read without it.
(defvar *jit-lock* (sb-thread:make-mutex :name "jit"))
(defvar *jit-ready* (sb-thread:make-waitqueue))
(defvar *jit-queue* (make-array 0 :adjustable t :fill-pointer t) "Jobs waiting, oldest first")
(defvar *jit-workers* 0 "Compiling threads running")
(defvar *jit-in-hand* '() "The keys of the modules that are being compiled")
(defvar *jit-limit* 1 "How many compiles may run at once, as the last start of a machine set it")
(defvar *jit-loaded* nil "Set by a module's fasl as it is loaded")
(sb-ext:defglobal **jit-files** (list 0) "Counts the temporary files made, for their names")
(defvar *jit-memo* (make-hash-table :test 'equal) "MD5 of a module -> its compiled f")
(defvar *jit-memo-order* (make-array 0 :adjustable t :fill-pointer t) "The memo's keys, oldest first")
(defvar *jit-machines* '() "The states of the machines with a JIT that run")
(defvar *jit-saved-nursery* nil "bytes-consed-between-gcs before a machine with a JIT raised it, and what it set")

(defstruct jit-slot
  stub        ; kwemu's stub function, compiled: what the slot holds when no module is installed
  (gen 0))    ; counts compiles and frees into it: a job of an older one is stale

(defstruct (jit-job (:constructor make-jit-job (form key slot gen state)))
  form key slot gen
  (state nil :type kernel-state))       ; its machine's

(defun jit-stat (name &optional (n 1))
  "For the present state's machine."
  (incf (getf *jit-stats* name 0) n))

(defun stop-jit ()
  "The machine has ended: its jobs are void, and once none has a JIT, the garbage collector is as it was. Safe to call any number
   of times."
  (sb-thread:with-mutex (*jit-lock*)
    (let ((state (current-state)))
      (setf *jit-open* nil)
      (clrhash *jit-slots*)
      (drop-jit-jobs state)
      (setf *jit-machines* (remove state *jit-machines*)))
    (when (and *jit-saved-nursery* (null *jit-machines*))
      (destructuring-bind (before . ours) *jit-saved-nursery*
        ;; Unless someone else has set it since
        (when (= (sb-ext:bytes-consed-between-gcs) ours)
          ;; Not its setf: that takes the difference from the next collection's trigger too, though raising it had not added it
          ;; there, and fails if less than nothing is left (no collection has run meanwhile)
          (setf (sb-alien:extern-alien "bytes_consed_between_gcs" sb-alien:unsigned-long) before)))
      (setf *jit-saved-nursery* nil))))

(defun drop-jit-jobs (state)
  "With *jit-lock* held. The jobs of a machine go, and with them what they hold (its state, a translated module)."
  (let ((kept (remove state *jit-queue* :key #'jit-job-state)))
    (fill *jit-queue* nil)
    (setf (fill-pointer *jit-queue*) (length kept))
    (replace *jit-queue* kept)))

(defparameter *jit-slot-counts* '((10 . 4096))
  "The versions of kwemu's interface (KW_ABI_VERSION) that :jit t is written for, each with how many slots kwemu has: the last
   entries of the kernel's function table, all of them functions of the type +jit-type+")
(defparameter *direct-abis* '(10) "Those that :jit :direct is written for")
(defparameter *direct-functions* '("kw_run" "kw_flush_tlb_range" ".Lemu.kwemu.Cpu.flushAll")
  "The kernel's functions that :jit :direct puts its own in the place of (direct-hooks). A kernel without one of them has it as a part
   of others, where ours would not be called.")

(defun kwemu-abi ()
  "The version the kernel in use says it has; nil if it says none."
  (when (find "kw_abi_version" (module-exports *m*) :key #'first :test #'string=)
    (funcall (fdefinition (func-name (export-index "kw_abi_version" :func))))))

(defun jit-abis (jit) (if (eq jit :direct) *direct-abis* (mapcar #'car *jit-slot-counts*)))

(defun kernel-has-p (name)
  "Whether the kernel in use has a function of this name."
  (loop for v being the hash-values of *names* thereis (string= v name)))

(defun jit-kernel-p (jit)
  "Whether jit, t or :direct, works with the kernel in use."
  (and (member (kwemu-abi) (jit-abis jit))
       ;; A shared memory is that of the kernel for several processors, which neither JIT is written for
       (not (limits-shared (memory-limits)))
       (or (not (eq jit :direct)) (every #'kernel-has-p *direct-functions*))
       t))

(defun check-jit ()
  "Before anything is made for the machine. With another kwemu a JIT would take other slots of the table, and read other fields of
   kwemu's structs, than are meant."
  (let ((jit (if *direct* :direct *jit*)))
    (when (and jit (not (jit-kernel-p jit)))
      (error 'linux-error :message (format nil "linux: :jit ~(~s~) does not work with the kernel ~a yet (~a): leave it out~@[, take ~a~], or use the kernel cl-linux fetches"
                                           jit *m-path*
                                           (cond ((limits-shared (memory-limits)) "it is one for several processors")
                                                 ((member (kwemu-abi) (jit-abis jit)) "it is a build that cl-linux does not know")
                                                 (t (format nil "its kwemu has the interface ~a, not ~{~a~^ or ~}" (or (kwemu-abi) "of no version") (jit-abis jit))))
                                           (and (eq jit :direct) (jit-kernel-p t) ":jit t"))))))

(defun start-jit ()
  "Once the boot's table is built."
  (when *jit*
    (sweep-jit-cache)
    (sb-thread:with-mutex (*jit-lock*)
      (setf *jit-open* t)
      (push (current-state) *jit-machines*)
      (setf *jit-limit*
            (or *jit-threads*
                (max 1 (min 4 (floor (processors) 2)
                            (floor (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage)) *jit-heap-per-thread*)))))
      ;; A compile allocates about 40 MB, all of it garbage at once. Collections every 50 MB (SBCL's default)
      ;; stop the kernel's thread for most of the time it compiles (17 s of a 20 s run); a quarter of the free
      ;; heap between them makes them few (the same run: 4 s), and leaves the collector its room
      (let ((want (min (expt 2 30) (floor (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage)) 4)))
            (now (sb-ext:bytes-consed-between-gcs)))
        (when (< now want)
          (setf *jit-saved-nursery* ;; Raised for another machine already, or since set by someone else
                                          (cons (if (eql now (cdr *jit-saved-nursery*)) (car *jit-saved-nursery*) now) want)
                (sb-ext:bytes-consed-between-gcs) want))))))

(defun processors ()
  (let ((n (sb-alien:alien-funcall
            (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int))
            #+darwin 58 #-darwin 84)))           ; _SC_NPROCESSORS_ONLN
    (if (plusp n) n 2)))

(defun jit-caps () (if *jit* (logior +jit-cap-available+ +jit-cap-memory32+) 0))

;;; ---- What a module must be ----

(defparameter *jit-form-names*
  (let ((names (make-hash-table :test 'eq)))
    (dolist (n (append
                ;; The function, its variables and its control
                '(lambda let let* declare type ignorable optimize speed safety debug sb-sys:system-area-pointer
                  setq psetq setf values block tagbody go return-from progn if when case t nil)
                ;; Arithmetic; quote is (coerce x 'single-float)'s
                '(= /= < <= > >= + - * / logand logior logxor abs float-sign fceiling ffloor ftruncate fround
                  coerce quote single-float double-float ldb byte sb-c::mask-signed-field)
                (mapcar (lambda (s) (intern (string-upcase s) :cl-linux.kernel))
                        '("fn" "i32" "i64" "b" "w32" "u32" "u64" "trap" "loop-check"
                          "i32.add" "i32.sub" "i32.mul" "i32.div_s" "i32.div_u" "i32.rem_s" "i32.rem_u"
                          "i64.add" "i64.sub" "i64.mul" "i64.div_s" "i64.div_u" "i64.rem_s" "i64.rem_u"
                          "i32.shl" "i32.shr_s" "i32.shr_u" "i32.rotl" "i32.rotr" "i32.clz" "i32.ctz" "i32.popcnt"
                          "i64.shl" "i64.shr_s" "i64.shr_u" "i64.rotl" "i64.rotr" "i64.clz" "i64.ctz" "i64.popcnt"
                          "fmin" "fmax" "fsqrt" "trunc-checked" "trunc-sat" "f32<-bits" "f64<-bits" "bits<-f32" "bits<-f64"
                          ;; The memory. The translator writes the last three at the start of a function and nowhere else
                          "mem" "ea" "memory-copy" "memory-fill" "%k" "*k*" "**mem**"))
                (mapcar #'third *loads*) (mapcar #'second *stores*))
               names)
      (setf (gethash n names) t)))
  "What a translated module may be made of, besides the variables and labels the translator makes up")

(defun jit-form-safe-p (form)
  "Whether the translated module uses nothing but its arguments and the memory: no call (its function indexes
   would name the kernel's functions), no global, no memory size or growth (the kernel's). It is so if every name in it is
   known not to be one of these: a name that is new in the translator's output is refused until it is listed."
  (labels ((made-up-p (x)
             (let ((n (symbol-name x)))
               (and (eq (symbol-package x) (find-package :cl-linux.kernel))
                    (> (length n) 1) (find (char n 0) "VTPRBL") (every #'digit-char-p (subseq n 1)))))
           (walk (x)
             (cond ((consp x) (and (walk (car x)) (walk (cdr x))))
                   ((symbolp x) (or (gethash x *jit-form-names*) (made-up-p x)))
                   (t t))))
    (walk form)))

(defun jit-module-form (bytes)
  "The function f of a module of kwemu's JIT as a lambda form, or nil if the module is not of the form kwemu
   makes (it imports the 32-bit env.memory only, and exports f of type (i64 i64 i64 i64) -> i64), or does not
   translate to code that keeps to its memory. An error if it cannot be read, or has a function type without a number."
  (let* ((m (read-module-octets bytes))
         (imports (module-imports m))
         (funcs (module-funcs m))
         (export (find "f" (module-exports m) :key #'first :test #'string=)))
    (when (and (= (length imports) 1)
               (equal (import-module (first imports)) "env")
               (equal (import-name (first imports)) "memory")
               (eq (import-kind (first imports)) :memory)
               (not (limits-mem64 (import-desc (first imports))))
               (= (length funcs) 1)
               export (eq (second export) :func) (eql (third export) (func-index (aref funcs 0))))
      (let ((ft (aref (module-types m) (func-type (aref funcs 0)))))
        (when (= (type-number ft) +jit-type+)
          (multiple-value-bind (form unsupported)
              (let ((*split-bytes* nil)) (translate-function m (aref funcs 0))) ; one lambda, whatever its size
            (destructuring-bind (defun name args &rest body) form
              (declare (ignore defun name))
              (let ((l `(lambda ,args ,@body)))
                (when (and (null unsupported) (jit-form-safe-p l))
                  l)))))))))

(defmacro with-jit-compiler (&body body)
  ;; Constraint propagation and the solving of optimistic types cost five sixths of the compile time of these
  ;; modules (one big loop each), and buy little in them
  `(let ((sb-c::*constraint-propagate* nil)
         (sb-c::*optimistic-solve-depth* 0)
         (*error-output* (make-broadcast-stream))
         (*standard-output* (make-broadcast-stream)))
     (handler-bind ((warning #'muffle-warning))
       ,@body)))

(defun jit-compile-form (form)
  (multiple-value-bind (fn warnings-p failure-p) (with-jit-compiler (compile nil form))
    (declare (ignore warnings-p))
    ;; A failed compile's function signals an error when called
    (unless failure-p fn)))

;;; ---- On disk ----

(defparameter *jit-format-version* "3"
  "Bump when what a module's fasl holds changes without the translator's version changing: the rules of what
   module is taken (jit-module-form), or the form a fasl is written in. A fasl found on disk is installed without
   those checks, so the directory must name them.")

(defvar *jit-cache-dir* nil "Where compiled modules are kept, if not under the kernel's cache (for the tests)")

(defun jit-cache-dir ()
  (when *jit-cache*
    (or *jit-cache-dir*
        (when *cache* (format nil "~ajit-v~a/" *cache* *jit-format-version*)))))

(defun jit-fasl-path (key)
  (let ((dir (jit-cache-dir))) (when dir (format nil "~a~a.fasl" dir key))))

(defun load-jit-fasl (path)
  "The function a module's fasl holds, or nil if it cannot be loaded (damaged, or of another SBCL)."
  (let ((*jit-loaded* nil))
    (handler-case (with-jit-compiler (load path))
      (serious-condition () (setf *jit-loaded* nil)))
    (and (functionp *jit-loaded*) *jit-loaded*)))

(defun jit-compile-to-disk (form path)
  "Compile form into the fasl at path and load it: the function, or :failed if it did not compile. Signals if the
   fasl cannot be written or read back: the caller compiles form in memory."
  (let* ((tag (format nil "~d-~d" (sb-posix:getpid) (sb-ext:atomic-incf (car **jit-files**))))
         (src (format nil "~a.~a.lisp" path tag))
         (tmp (format nil "~a.~a.fasl" path tag)))
    (ensure-directories-exist path)
    (unwind-protect
         (progn
           (with-open-file (s src :direction :output :if-exists :supersede :external-format :utf-8)
             ;; Every symbol with its package: the file is read back in whatever package compile-file is in
             (with-standard-io-syntax
               (let ((*package* (find-package :keyword)) (*print-readably* t))
                 (prin1 `(setq *jit-loaded* ,form) s))))
           (multiple-value-bind (out warnings-p failure-p)
               (with-standard-io-syntax (with-jit-compiler (compile-file src :output-file tmp)))
             (declare (ignore warnings-p))
             (cond ((or (null out) failure-p) :failed)
                   (t (sb-posix:rename tmp path)
                      (or (load-jit-fasl path)
                          ;; Not to be found by the next process either
                          (progn (ignore-errors (delete-file path))
                                 (error "cl-linux: the fasl ~a just written does not load" path)))))))
      (when (probe-file src) (delete-file src))
      (when (probe-file tmp) (delete-file tmp)))))

(defvar *jit-swept* nil "The cache directory whose leftovers this process has removed")

(defun sweep-jit-cache ()
  "Remove what compiles left half done (their process ended meanwhile): the temporary files, if old."
  (let ((dir (jit-cache-dir)))
    (when (and dir (not (equal dir *jit-swept*)))
      (setf *jit-swept* dir)
      (let ((old (- (get-universal-time) 600)))
        (dolist (p (ignore-errors (directory (concatenate 'string dir "*.*.*"))))
          (ignore-errors
           (when (< (file-write-date p) old) (delete-file p))))))))

(defun jit-compile-job (form key)
  "The module's compiled function (nil if it fails to compile), kept on disk when the cache is on."
  (let* ((path (jit-fasl-path key))
         ;; Whatever goes wrong with the disk (full, the directory gone), the module is compiled all the same
         (fn (and path (handler-case (jit-compile-to-disk form path) (error () nil)))))
    (case fn
      (:failed nil)
      ((nil) (jit-compile-form form))
      (t fn))))

(defun preload-jit (&optional (dir (jit-cache-dir)))
  "Load every compiled module in dir into the memo (used when building a core). Returns the number loaded."
  (let ((n 0))
    (when dir
      (sb-thread:with-mutex (*jit-lock*)
        (dolist (p (directory (concatenate 'string dir "*.fasl")))
          (let ((key (pathname-name p)))
            (when (and (= (length key) 32) (< n *jit-memo-limit*))
              (let ((fn (load-jit-fasl p)))
                (when fn (memo-put key fn) (incf n))))))))
    n))

;;; ---- The slots ----

(defun jit-slot-usable-p (slot)
  "Whether slot, which the guest's kernel names, is one of kwemu's, for a function of the type jit-module-form asks for."
  (let ((n (length cl-linux.kernel::**types**)) (slots (or (cdr (assoc (kwemu-abi) *jit-slot-counts*)) 0)))
    (and (integerp slot) (<= (max 0 (- n slots)) slot (1- n))
         (= (aref cl-linux.kernel::**types** slot) +jit-type+))))

(defun jit-slot-stub-of (slot)
  "kwemu's stub for a slot that had no module yet. It is compiled now, so that the slot never holds the stub that compiles on its first
   call (and would then write the table itself)."
  (let ((fi (gethash slot *slot-funcs*)))
    (if fi (ensure-compiled fi) (svref cl-linux.kernel::**table** slot))))

(defun jit-queue-full-p ()
  "Whether the present state's machine has its share of the queue. With *jit-lock* held."
  (>= (count (current-state) *jit-queue* :key #'jit-job-state)
      (min *jit-queue-limit* (max 32 (floor *jit-queue-total* (max 1 (length *jit-machines*)))))))

(defun install-jit (table slot fn)
  ;; What the function's code and constants are must be seen by the kernel task before the function is
  (sb-thread:barrier (:write))
  (setf (svref table slot) fn))

(defun memo-put (key fn)
  (unless (gethash key *jit-memo*)
    (vector-push-extend key *jit-memo-order*)
    (when (> (length *jit-memo-order*) *jit-memo-limit*)
      ;; The older half goes
      (let ((half (floor (length *jit-memo-order*) 2)))
        (loop for i below half do (remhash (aref *jit-memo-order* i) *jit-memo*))
        (replace *jit-memo-order* *jit-memo-order* :start2 half)
        (decf (fill-pointer *jit-memo-order*) half))))
  (setf (gethash key *jit-memo*) fn))

(defun jit-host-compile (ptr len slot flags)
  "kw_host_jit_compile: take the module at [ptr, ptr+len) for slot. The answer is at once: +jit-slow+ (taken: its
   compiled function takes the slot when it is ready) or -1 (refused: kwemu never compiles that block)."
  (declare (ignore flags))
  (flet ((refuse (why) (sb-thread:with-mutex (*jit-lock*) (jit-stat why)) (return-from jit-host-compile -1)))
    (sb-thread:with-mutex (*jit-lock*) (jit-stat :requests))
    (unless (and *jit-open* (jit-slot-usable-p slot) (< 8 len 1048576) (guest-range-p (ldb (byte 32 0) ptr) len))
      (refuse :refused))
    (let* ((bytes (copy-out (ldb (byte 32 0) ptr) len))
           (key (format nil "~(~{~2,'0x~}~)" (coerce (sb-md5:md5sum-sequence bytes) 'list))))
      (multiple-value-bind (memo full s)
          (sb-thread:with-mutex (*jit-lock*) (values (gethash key *jit-memo*) (jit-queue-full-p) (gethash slot *jit-slots*)))
        ;; Without the lock, which other machines need: this can take long, and waits while anyone compiles. The slot stays as it is
        ;; meanwhile, or gets what was compiled for it before: only this machine's kernel asks for it, on this thread
        (let* ((disk (unless memo
                       (let ((path (jit-fasl-path key))) (and path (probe-file path) (load-jit-fasl path)))))
               (form (unless (or memo disk)
                       (when full (refuse :queue-full))
                       (or (handler-case (jit-module-form bytes) (serious-condition () nil)) (refuse :refused))))
               (stub (if s (jit-slot-stub s) (jit-slot-stub-of slot))))
          (sb-thread:with-mutex (*jit-lock*)
            ;; The machine has ended
            (unless *jit-open* (jit-stat :refused) (return-from jit-host-compile -1))
            (when disk (memo-put key disk))
            ;; Another machine's may have been compiled meanwhile
            (let* ((memo (or memo (unless disk (gethash key *jit-memo*)))) (fn (or memo disk))
                   (s (or s (setf (gethash slot *jit-slots*) (make-jit-slot :stub stub))))
                   (gen (incf (jit-slot-gen s))))
              (cond (fn
                     (jit-stat (if memo :memo-hits :disk-hits))
                     (jit-stat :installed)
                     (install-jit cl-linux.kernel::**table** slot fn))
                    (t
                     ;; The slot's old code is another module's: the stub stands in until this one is compiled
                     (setf (svref cl-linux.kernel::**table** slot) (jit-slot-stub s))
                     (vector-push-extend (make-jit-job form key slot gen (current-state)) *jit-queue*)
                     (ensure-jit-workers)
                     (sb-thread:condition-notify *jit-ready*)))))
          +jit-slow+)))))

(defun jit-host-free (slot)
  "kw_host_jit_free: the slot's stub again."
  (sb-thread:with-mutex (*jit-lock*)
    (jit-stat :frees)
    (let ((s (gethash slot *jit-slots*)))
      (when s
        (incf (jit-slot-gen s))
        (setf (svref cl-linux.kernel::**table** slot) (jit-slot-stub s)))))
  (values))

;;; ---- The compiling threads ----

(defun jit-job-current-p (job)
  "In the job's state. None is once its machine has ended (stop-jit)."
  (let ((s (gethash (jit-job-slot job) *jit-slots*)))
    (and *jit-open* s (= (jit-job-gen job) (jit-slot-gen s)))))

(defun ensure-jit-workers ()
  "With *jit-lock* held. If the host has no more threads, those there are do the work, and with none the kernel goes on interpreting."
  (loop while (< *jit-workers* *jit-limit*)
        do (handler-case (sb-thread:make-thread #'jit-worker-loop :name "jit compile")
             (error () (return)))
           (incf *jit-workers*)))

(defun next-jit-job ()
  "Take the oldest job from the queue that may be compiled now, nil if there is none. With *jit-lock* held. Not one whose module is being
   compiled, for another machine: it will be there soon."
  (let ((i (and (< (length *jit-in-hand*) *jit-limit*)
                (position-if-not (lambda (job) (member (jit-job-key job) *jit-in-hand* :test #'string=)) *jit-queue*))))
    (when i
      (prog1 (aref *jit-queue* i)
        (replace *jit-queue* *jit-queue* :start1 i :start2 (1+ i))
        (setf (aref *jit-queue* (1- (fill-pointer *jit-queue*))) nil)
        (decf (fill-pointer *jit-queue*))))))

(defun take-jit-job ()
  "The oldest job still wanted (hot blocks of the work running now come in order)."
  (sb-thread:with-mutex (*jit-lock*)
    (loop
      (let ((job (next-jit-job)))
        (if (null job)
            (sb-thread:condition-wait *jit-ready* *jit-lock*)
            (with-state ((jit-job-state job))
              (let ((memo (gethash (jit-job-key job) *jit-memo*)))
                (cond ((not (jit-job-current-p job)) (jit-stat :stale))
                      (memo
                       (jit-stat :memo-hits)
                       (jit-stat :installed)
                       (install-jit cl-linux.kernel::**table** (jit-job-slot job) memo))
                      (t (push (jit-job-key job) *jit-in-hand*)
                         (return job))))))))))

(defun jit-worker-loop ()
  (unwind-protect
       (loop
         (let* ((job (take-jit-job))
                (t0 (get-internal-real-time))
                (fn nil))
           ;; However the compile is left, it no longer counts against the limit
           (unwind-protect
                (setf fn (handler-case (jit-compile-job (jit-job-form job) (jit-job-key job))
                           (serious-condition () nil)))
             (sb-thread:with-mutex (*jit-lock*)
               ;; First, for those that wait for this module
               (when fn (memo-put (jit-job-key job) fn))
               (setf *jit-in-hand* (remove (jit-job-key job) *jit-in-hand* :test #'string=))
               ;; One that waits for a compile to end may go
               (sb-thread:condition-broadcast *jit-ready*)))
           (sb-thread:with-mutex (*jit-lock*)
             (with-state ((jit-job-state job))
               (jit-stat :compile-seconds (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second)))
               (cond ((null fn) (jit-stat :refused))
                     (t (jit-stat :compiled)
                        (if (jit-job-current-p job)
                            (progn (jit-stat :installed) (install-jit cl-linux.kernel::**table** (jit-job-slot job) fn))
                            (jit-stat :stale))))))))
    ;; A thread that ends (it never should) is made again at the next compile
    (sb-thread:with-mutex (*jit-lock*) (decf *jit-workers*))))

(defun jit-stats ()
  "What kwemu's JIT did for the machine of the present state (a plist)."
  (sb-thread:with-mutex (*jit-lock*)
    (list* :pending (count (current-state) *jit-queue* :key #'jit-job-state) (copy-list *jit-stats*))))
