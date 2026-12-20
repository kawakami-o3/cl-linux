;;;; The host side of kwemu's JIT. kwemu (the kernel's interpreter of the guest's aarch64 code) turns hot guest
;;;; code into small wasm modules and hands them to the host to compile into its function table
;;;; (kw_host_jit_compile). Here they go through the same translator as the kernel, and SBCL's compile.
;;;;
;;;; Compiling here costs a thousand times what a browser's engine does (about 30 ms a KiB of module), so it
;;;; happens on threads of its own: kw_host_jit_compile reads, checks and translates the module, answers, and
;;;; leaves kwemu's stub in the slot; the compiled function takes the slot when it is ready. A stub hands the
;;;; block back at its first op, so until then kwemu interprets the block as before (unkernel's
;;;; .agents/kwemu.md, Slots).
(in-package :cl-linux)

(defvar *jit* nil "Whether the machine being started offers kwemu a JIT (new-machine's :jit)")

(defvar *jit-threads* nil "How many threads compile modules (nil: half the processors, at least 1 and at most 4)")
(defparameter *jit-memo-limit* 2048 "How many compiled modules are kept to be used again (about 50 KB each)")
(defparameter *jit-queue-limit* 256 "How many modules may wait to be compiled; past it, kwemu's are refused")

(defconstant +jit-cap-available+ 1)
(defconstant +jit-cap-memory32+ 2)
(defconstant +jit-stub-slots+ 1024 "kwemu's slots: the last entries of the kernel's function table")
(defconstant +jit-slow+ 2
  "kw_host_jit_compile's answer for a module taken: blocks wait twice kwemu's threshold before they are compiled,
   as kwemu asks of a host whose compiles are slow (one step up is the most it takes)")

;;; All the state below is under *jit-lock*, but for the table's slots, which kernel tasks read without it.
(defvar *jit-lock* (sb-thread:make-mutex :name "jit"))
(defvar *jit-ready* (sb-thread:make-waitqueue))
(defvar *jit-queue* (make-array 0 :adjustable t :fill-pointer t) "Jobs waiting, oldest first")
(defvar *jit-workers* 0 "Compiling threads running")
(defvar *jit-table* nil "The function table of the current boot: a job of another is never installed")
(defvar *jit-slots* (make-hash-table) "Slot -> jit-slot")
(defvar *jit-memo* (make-hash-table :test 'equal) "MD5 of a module -> its compiled f")
(defvar *jit-memo-order* (make-array 0 :adjustable t :fill-pointer t) "The memo's keys, oldest first")
(defvar *jit-stats* nil)
(defvar *jit-saved-nursery* nil "bytes-consed-between-gcs before a machine with a JIT raised it, and what it set")

(defstruct jit-slot
  stub        ; kwemu's stub function, compiled: what the slot holds when no module is installed
  (gen 0))    ; counts compiles and frees into it: a job of an older one is stale

(defstruct (jit-job (:constructor make-jit-job (form key slot gen table)))
  form key slot gen table)

(defun jit-stat (name &optional (n 1)) (incf (getf *jit-stats* name 0) n))

(defun stop-jit ()
  "The machine has ended: the jobs waiting are void, and the garbage collector is as it was."
  (sb-thread:with-mutex (*jit-lock*)
    (setf *jit-table* nil)
    (clear-jit-queue)
    (when *jit-saved-nursery*
      (destructuring-bind (before . ours) *jit-saved-nursery*
        ;; Unless someone else has set it since
        (when (= (sb-ext:bytes-consed-between-gcs) ours)
          (setf (sb-ext:bytes-consed-between-gcs) before)))
      (setf *jit-saved-nursery* nil))))

(defun clear-jit-queue ()
  "With *jit-lock* held. The jobs go, and with them what they hold (a table, a translated module)."
  (fill *jit-queue* nil)
  (setf (fill-pointer *jit-queue*) 0))

(defun reset-jit ()
  "Before every boot builds its table: no slot holds compiled code, and the jobs of the last boot are void."
  (stop-jit)
  (sb-thread:with-mutex (*jit-lock*)
    (setf *jit-stats* (list :requests 0 :compiled 0 :memo-hits 0 :installed 0 :stale 0 :refused 0 :queue-full 0
                            :frees 0 :compile-seconds 0.0))
    (clrhash *jit-slots*)))

(defun start-jit ()
  "Once the boot's table is built."
  (sb-thread:with-mutex (*jit-lock*)
    (setf *jit-table* cl-linux.kernel::**table**)
    (when *jit*
      (unless *jit-threads*
        (setf *jit-threads* (max 1 (min 4 (floor (processors) 2)))))
      ;; A compile allocates about 40 MB, all of it garbage at once. Collections every 50 MB (SBCL's default)
      ;; stop the kernel's thread for most of the time it compiles (17 s of a 20 s run); a quarter of the free
      ;; heap between them makes them few (the same run: 4 s), and leaves the collector its room
      (let ((want (min (expt 2 30) (floor (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage)) 4)))
            (now (sb-ext:bytes-consed-between-gcs)))
        (when (< now want)
          (setf *jit-saved-nursery* (cons now want)
                (sb-ext:bytes-consed-between-gcs) want))))))

(defun processors ()
  (let ((n (sb-alien:alien-funcall
            (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int))
            #+darwin 58 #-darwin 84)))           ; _SC_NPROCESSORS_ONLN
    (if (plusp n) n 2)))

(defun jit-caps () (if *jit* (logior +jit-cap-available+ +jit-cap-memory32+) 0))

;;; ---- What a module must be ----

(defun jit-form-safe-p (form)
  "Whether the translated module uses nothing but its arguments and the memory: no call (its function indexes
   would name the kernel's functions), no global, no memory size or growth (the kernel's)."
  (labels ((walk (x)
             (cond ((consp x) (and (walk (car x)) (walk (cdr x))))
                   ((symbolp x)
                    (not (or (member x '(cl-linux.kernel::**globals** cl-linux.kernel::**mem-pages**
                                         cl-linux.kernel::memory-grow cl-linux.kernel::host-call
                                         cl-linux.kernel::**table** cl-linux.kernel::**imports**))
                             (let ((n (symbol-name x)))
                               (and (eq (symbol-package x) (find-package :cl-linux.kernel))
                                    (> (length n) 1) (char= (char n 0) #\F)
                                    (every #'digit-char-p (subseq n 1)))))))
                   (t t))))
    (walk form)))

(defun jit-module-form (bytes)
  "The function f of a module of kwemu's JIT as a lambda form, or nil if the module is not of the form kwemu
   makes (it imports the 32-bit env.memory only, and exports f of type (i64 i64 i64 i64) -> i64), or does not
   translate to code that keeps to its memory."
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
        (when (and (equal (functype-params ft) '(:i64 :i64 :i64 :i64))
                   (equal (functype-results ft) '(:i64)))
          (multiple-value-bind (form unsupported) (translate-function m (aref funcs 0))
            (destructuring-bind (defun name args &rest body) form
              (declare (ignore defun name))
              (let ((l `(lambda ,args ,@body)))
                (when (and (null unsupported) (jit-form-safe-p l))
                  l)))))))))

(defun jit-compile-form (form)
  ;; Constraint propagation and the solving of optimistic types cost five sixths of the compile time of these
  ;; modules (one big loop each), and buy little in them
  (let ((sb-c::*constraint-propagate* nil)
        (sb-c::*optimistic-solve-depth* 0)
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (fn warnings-p failure-p)
        (handler-bind ((warning #'muffle-warning))
          (compile nil form))
      (declare (ignore warnings-p))
      ;; A failed compile's function signals an error when called
      (unless failure-p fn))))

;;; ---- The slots ----

(defun jit-slot-usable-p (slot)
  (let ((n (length cl-linux.kernel::**table**)))
    (and (integerp slot) (<= (- n +jit-stub-slots+) slot (1- n)))))

(defun jit-slot-of (slot)
  "The slot's record. Its stub is compiled now, so that the slot never holds the stub that compiles on its first
   call (and would then write the table itself)."
  (or (gethash slot *jit-slots*)
      (let ((fi (gethash slot *slot-funcs*)))
        (setf (gethash slot *jit-slots*)
              (make-jit-slot :stub (if fi (ensure-compiled fi) (svref cl-linux.kernel::**table** slot)))))))

(defun install-jit (slot fn)
  ;; What the function's code and constants are must be seen by the kernel task before the function is
  (sb-thread:barrier (:write))
  (setf (svref cl-linux.kernel::**table** slot) fn))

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
  (sb-thread:with-mutex (*jit-lock*)
    (jit-stat :requests)
    (flet ((refuse () (jit-stat :refused) (return-from jit-host-compile -1)))
      (unless (and *jit* *jit-table* (jit-slot-usable-p slot) (< 8 len 1048576)
                   (guest-range-p (ldb (byte 32 0) ptr) len))
        (refuse))
      (let* ((bytes (let ((v (make-array len :element-type '(unsigned-byte 8))))
                      (dotimes (i len v) (setf (aref v i) (m8 (+ ptr i))))))
             (key (map 'string #'code-char (sb-md5:md5sum-sequence bytes)))
             (fn (gethash key *jit-memo*))
             (form (unless fn (handler-case (jit-module-form bytes) (serious-condition () nil)))))
        (unless (or fn form) (refuse))
        (unless (or fn (< (fill-pointer *jit-queue*) *jit-queue-limit*))
          (jit-stat :queue-full)
          (return-from jit-host-compile -1))
        (let* ((s (jit-slot-of slot))
               (gen (incf (jit-slot-gen s))))
          (cond (fn
                 (jit-stat :memo-hits)
                 (jit-stat :installed)
                 (install-jit slot fn))
                (t
                 ;; The slot's old code is another module's: the stub stands in until this one is compiled
                 (setf (svref cl-linux.kernel::**table** slot) (jit-slot-stub s))
                 (vector-push-extend (make-jit-job form key slot gen *jit-table*) *jit-queue*)
                 (ensure-jit-workers)
                 (sb-thread:condition-notify *jit-ready*))))
        +jit-slow+))))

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
  (let ((s (gethash (jit-job-slot job) *jit-slots*)))
    (and s (eq (jit-job-table job) *jit-table*) (= (jit-job-gen job) (jit-slot-gen s)))))

(defun ensure-jit-workers ()
  "With *jit-lock* held."
  (loop while (< *jit-workers* *jit-threads*)
        do (sb-thread:make-thread #'jit-worker-loop :name "jit compile")
           (incf *jit-workers*)))

(defun take-jit-job ()
  "The oldest job still wanted (hot blocks of the work running now come in order)."
  (sb-thread:with-mutex (*jit-lock*)
    (loop
      (loop while (zerop (fill-pointer *jit-queue*))
            do (sb-thread:condition-wait *jit-ready* *jit-lock*))
      (let ((job (aref *jit-queue* 0)))
        (replace *jit-queue* *jit-queue* :start2 1)
        (setf (aref *jit-queue* (1- (fill-pointer *jit-queue*))) nil)
        (decf (fill-pointer *jit-queue*))
        (if (jit-job-current-p job)
            (return job)
            (jit-stat :stale))))))

(defun jit-worker-loop ()
  (unwind-protect
       (loop
         (let* ((job (take-jit-job))
                (t0 (get-internal-real-time))
                (fn (handler-case (jit-compile-form (jit-job-form job))
                      (serious-condition () nil)))
                (sec (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))
           (sb-thread:with-mutex (*jit-lock*)
             (jit-stat :compile-seconds sec)
             (cond ((null fn) (jit-stat :refused))
                   (t (jit-stat :compiled)
                      (memo-put (jit-job-key job) fn)
                      (if (jit-job-current-p job)
                          (progn (jit-stat :installed) (install-jit (jit-job-slot job) fn))
                          (jit-stat :stale)))))))
    ;; A thread that ends (it never should) is made again at the next compile
    (sb-thread:with-mutex (*jit-lock*) (decf *jit-workers*))))

(defun jit-stats ()
  "What kwemu's JIT did on the current boot (a plist)."
  (sb-thread:with-mutex (*jit-lock*)
    (list* :pending (fill-pointer *jit-queue*) (copy-list *jit-stats*))))
