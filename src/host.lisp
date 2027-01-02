;;;; Host that runs the translated kernel.
;;;;
;;;; - Functions are translated and compiled the first time they are called (lazy loading). The fasl is
;;;;   kept in a cache, so later runs only need to load it.
;;;; - Memory reserves 4GiB + a bit with mmap and puts its base in **mem**.
;;;; - Imports match the behavior of go-linux (internal/kernel) when no devices are attached.
;;;; - wasm_switch_to assigns one SBCL thread to each kernel task and hands the CPU over with
;;;;   semaphores (of each processor's tasks, one runs at any time).

(in-package :cl-linux)

(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))

(defvar *m* nil "The loaded wasm module")
(defvar *names* nil "Function index -> name")
(defvar *cache* nil "fasl cache directory (with a trailing /)")
(defvar *cache-closed* nil "Whether nothing can be written to *cache*: what is not there is compiled all the same (use-kernel)")
(defvar *trace-compile* t)
(defvar *raw-terminal* nil "Whether this process's terminal is raw now (with-raw-terminal): a newline alone does not begin a line there")

;;; ---- Lazy loading ----

(defvar *table-slots* (make-hash-table) "Function index -> the table slots it was placed in")
(defvar *slot-funcs* (make-hash-table) "Table slot -> the function index placed in it")
(defvar *compiled* (make-hash-table :synchronized t) "Indices of compiled functions")
(defvar *cp-limit* (let ((s (sb-ext:posix-getenv "CL_LINUX_CP_LIMIT"))) (if s (parse-integer s) 1500))
  "Functions of at most this many bytes are compiled with constraint propagation enabled")

(defun func-of (i) (aref (module-funcs *m*) (- i (module-num-imported-funcs *m*))))
(defun fname-of (i) (or (gethash i *names*) (format nil "F~d" i)))

(defun function-size (i) (let ((f (func-of i))) (- (func-body-end f) (func-body-start f))))

(defun translate-kernel-function (i)
  "Function i of the kernel as a defun form, with the fix there is for it (fix.lisp), and the defuns of its pieces."
  (multiple-value-bind (form unsupported pieces) (translate-function *m* (func-of i))
    (declare (ignore unsupported))
    (let ((fix (cl-linux.kernel::fix-of (module-digest) (gethash i *names*))))
      (values (if fix (funcall fix form (lambda (name &rest arguments) `(,(func-name (kernel-function-index name)) ,@arguments))) form)
              pieces))))

(defun write-function (i s)
  "Write function i, translated, to the stream s."
  (multiple-value-bind (form pieces) (translate-kernel-function i)
    ;; Each a form of its own: the compiler lets go of one before the next
    (dolist (f (append pieces (list form)))
      (prin1 f s)
      (terpri s))))

(defun write-source (i path)
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*package* (find-package :cl-linux.kernel)) (*print-readably* nil))
        (format s "(in-package :cl-linux.kernel)~%")
        (write-function i s)))))

(defun compile-to-cache (i)
  "Translate function i and write its fasl to the cache. Returns the elapsed seconds."
  ;; Build under a temporary name and then rename, so as not to race with precompilation in another process
  (let* ((tag (format nil "~d-~d" (sb-posix:getpid) (random 1000000)))
         (src (format nil "~aF~d.~a.lisp" *cache* i tag))
         (tmp (format nil "~aF~d.~a.fasl" *cache* i tag))
         (fasl (format nil "~aF~d.fasl" *cache* i))
         (size (function-size i))
         (t0 (get-internal-real-time)))
    (write-source i src)
    (let ((sb-c::*constraint-propagate* (<= size *cp-limit*))
          (*error-output* (make-broadcast-stream))
          (*standard-output* (make-broadcast-stream)))
      (handler-bind ((warning #'muffle-warning))
        (compile-file src :output-file tmp)))
    (delete-file src)
    (sb-posix:rename tmp fasl)
    (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))

(defun say-compiling (control &rest args)
  "Write a line on how compiling goes; not on a raw terminal, where a program of the guest has the screen."
  (when (and *trace-compile* (not *raw-terminal*))
    ;; Nobody may read it any more
    (ignore-errors
     (format *error-output* "~&[~?]~%" control args)
     (finish-output *error-output*))))

(defun compile-in-memory (i)
  "Translate function i and define it, without a file."
  (multiple-value-bind (form pieces) (translate-kernel-function i)
    (let ((*package* (find-package :cl-linux.kernel)) (sb-ext:*evaluator-mode* :compile)
          (sb-c::*constraint-propagate* (<= (function-size i) *cp-limit*))
          (*error-output* (make-broadcast-stream)) (*standard-output* (make-broadcast-stream)))
      (handler-bind ((warning #'muffle-warning))
        (mapc #'eval (append pieces (list form)))))))

(defvar *compile-lock* (sb-thread:make-mutex :name "compile a function")
  "Held while a function of the kernel is compiled or loaded, which two machines may ask for at once. One for all functions: SBCL's
   compiler takes one at a time too")

(defun load-function (i)
  "With *compile-lock* held."
  (unless (gethash i *compiled*)
    (let ((fasl (format nil "~aF~d.fasl" *cache* i)))
      (unless (probe-file fasl)
        (let ((size (function-size i)))
          (when (> size 4000) (say-compiling "compile ~a (~d bytes)..." (fname-of i) size))
          (if *cache-closed*
              (compile-in-memory i)
              (let ((sec (compile-to-cache i)))
                (when (> sec 1) (say-compiling "compiled ~a in ~,1fs" (fname-of i) sec))))))
      (unless (and *cache-closed* (not (probe-file fasl)))
        (handler-bind ((warning #'muffle-warning)) (load fasl)))
      (setf (gethash i *compiled*) t))))

(defun ensure-compiled (i)
  "Function i, compiled. The table of the kernel that asks has it then in place of its stub: also if another kernel had it compiled,
   which cannot know of this one's table."
  (unless (gethash i *compiled*)
    (sb-thread:with-mutex (*compile-lock*)
      ;; Each of a kernel's processors may have waited here for another's function, and its machine be closed meanwhile
      (when cl-linux.kernel::**stop** (check-alive))
      (load-function i)))
  (let ((fn (fdefinition (func-name i))) (table cl-linux.kernel::**table**))
    ;; None yet, or no kernel's (load-kernel): init-table will take the function from its name
    (unless (zerop (length table))
      (dolist (slot (gethash i *table-slots*))
        ;; A stub is a closure (make-stub); what the JIT has put there (install-jit) is none, and stays
        (when (sb-kernel:closurep (svref table slot)) (setf (svref table slot) fn))))
    fn))

(defun make-stub (i)
  (lambda (&rest args)
    (apply (ensure-compiled i) args)))

(defun install-stubs ()
  (loop for f across (module-funcs *m*)
        for i = (func-index f)
        do (setf (fdefinition (func-name i)) (make-stub i))))

;;; ---- Instantiation ----

(defun eval-const (expr)
  (destructuring-bind ((op val)) expr
    (ecase op ((:i32.const :i64.const) val))))

(defun custom-bytes (name)
  (let ((c (find name (module-customs *m*) :key #'first :test #'string=)))
    (when c (subseq (module-bytes *m*) (second c) (third c)))))

(defvar *mem-reserve* (+ (expt 2 33) (expt 2 24))
  "Address space reserved for the guest's memory: every address a load or store computes (a u32 address and a u32
   offset) falls inside. Only the RAM's part can be read and written; the rest faults, as a trap (go-linux's guard
   pages).")

(defvar *spare-memory* '() "Reservations that no kernel uses, all of them guards. With *kernels-lock* held")
;; Those of the process that saved a core are not this one's
(defun forget-spare-memory () (setf *spare-memory* '()))
(pushnew 'forget-spare-memory sb-ext:*init-hooks*)

(defun guard-reservation (sap)
  "Make the whole reservation at sap a guard (inaccessible), dropping its pages, and keep the addresses: mapped
   over in place rather than unmapped, for the next kernel, and so that a stray access faults."
  (sb-posix:mmap sap *mem-reserve* sb-posix:prot-none
                 (logior sb-posix:map-private sb-posix:map-anon sb-posix:map-fixed) -1 0))

(defun forget-memory () (do-cpus (setf (cl-linux.kernel::k-base cl-linux.kernel::*k*) +nowhere+ cl-linux.kernel::**mem-pages** 0)))

(defun release-memory ()
  "Give the guest's memory back (once no kernel task runs). Code that still looked would fault, as outside the RAM."
  (when *mem-mapped*
    (forget-memory)
    (let ((sap (shiftf *mem-mapped* nil)))
      (guard-reservation sap)
      (sb-thread:with-mutex (*kernels-lock*) (push sap *spare-memory*)))))

(defun init-memory ()
  (unless (<= *ram-bytes* (expt 2 32))
    (error "a guest's memory is at most 4 GiB (wasm32): ~d bytes asked" *ram-bytes*))
  ;; A reservation is used again by later kernels: it is clear, and its RAM part is opened here
  (let ((sap (sb-sys:without-interrupts ; or the reservation could be nobody's
               ;; First, so that release-memory has it whatever fails from here on
               (setf *mem-mapped* (or (sb-thread:with-mutex (*kernels-lock*) (pop *spare-memory*))
                                      (sb-posix:mmap nil *mem-reserve* sb-posix:prot-none
                                                     (logior sb-posix:map-private sb-posix:map-anon)
                                                     -1 0))))))
    (setf cl-linux.kernel::**mem** sap)
    (sb-posix:mprotect sap *ram-bytes* (logior sb-posix:prot-read sb-posix:prot-write))
    ;; The kernel learns the RAM size from memory.size. Grow it to the configured size before booting
    ;; (same as go-linux).
    (setf cl-linux.kernel::**mem-pages** (floor *ram-bytes* 65536))
    (setf cl-linux.kernel::**max-pages** cl-linux.kernel::**mem-pages**)
    ;; Data segments
    (let ((bytes (module-bytes *m*)))
      (dolist (d (module-datas *m*))
        (when (eq (data-mode d) :active)
          (copy-in (eval-const (data-offset d)) bytes :start (data-start d) :end (data-end d)))))))

(defun cl-linux.kernel::memory-init (segment d s n)
  "memory.init: copy n octets from s on of the module's data segment to d."
  (let ((data (nth segment (module-datas *m*))) (d (u32 d)) (s (u32 s)) (n (u32 n)))
    (when (or (> (+ s n) (- (data-end data) (data-start data))) (> (+ d n) (* 65536 cl-linux.kernel::**mem-pages**)))
      (cl-linux.kernel::trap "memory.init out of bounds"))
    (copy-in d (module-bytes *m*) :start (+ (data-start data) s) :end (+ (data-start data) s n))
    (values)))

(defun run-start-function ()
  "What a kernel for several processors puts its data in place with. That of one processor's kernel only clears memory, which is clear."
  (when (find :passive (module-datas *m*) :key #'data-mode)
    (funcall (fdefinition (func-name (module-start *m*))))))

(defun init-globals ()
  (loop for g in (module-globals *m*) for i from 0
        do (setf (cl-linux.kernel::global-at i) (eval-const (global-init g)))))

(defun add-cpu (number)
  "The state of the processor of this number, which the kernel has chosen: on the same memory as the first, with globals, a function table and
   tasks of its own. An error if there is one. To be called by a task of the kernel: while it runs, the memory is not given back."
  (unless *mem-mapped* (error "a processor for a kernel without memory"))
  (let* ((first (ks-cpu0 (current-state))) (cpu (%new-cpu (current-state) number)))
    (macrolet ((same (&rest slots) `(setf ,@(loop for s in slots append `((,s cpu) (,s first))))))
      (same cl-linux.kernel::k-base cl-linux.kernel::k-mem-pages cl-linux.kernel::k-max-pages cl-linux.kernel::k-imports))
    (with-cpu (cpu) (init-globals) (fill-table))
    (sb-ext:atomic-update (ks-cpus (current-state))
                          (lambda (cpus)
                            (when (find number cpus :key #'cpu-number) (error "the kernel has a processor ~d" number))
                            (append cpus (list cpu))))
    ;; The end sets *result* and then looks at the list (stop-cpus)
    (sb-thread:barrier (:memory))
    (when *result* (setf (cl-linux.kernel::k-stop cpu) t))
    cpu))

(defun stop-cpus ()
  "Once *result* is set: the code that runs sees it at its next loop, if it does not enter the host first."
  (do-cpus (setf cl-linux.kernel::**stop** t)))

(defvar *table-module* nil "The module that *table-slots*, *slot-funcs* and *table-types* are of")
(defvar *table-types* nil "The type-number of the function in each slot of the table, 0 for an empty one: all machines' k-types")

(defun active-elements (function)
  "Call function with each slot of the function table that the module fills, and the index of the function."
  (dolist (e (module-elems *m*))
    (when (eq (elem-mode e) :active)
      (loop for fi in (elem-funcs e)
            for slot from (eval-const (elem-offset e))
            do (funcall function slot fi)))))

(defun init-table ()
  ;; Once for each module: the running kernels read them without a lock
  (unless (eq *table-module* *m*)
    (setf *table-module* nil)
    (clrhash *table-slots*)
    (clrhash *slot-funcs*)
    (let ((types (make-array (limits-min (second (first (module-tables *m*)))) :element-type '(unsigned-byte 32) :initial-element 0)))
      (active-elements (lambda (slot fi)
                         (push slot (gethash fi *table-slots*))
                         (setf (gethash slot *slot-funcs*) fi
                               (aref types slot) (type-number (func-type-of *m* fi)))))
      (setf *table-types* types))
    (setf *table-module* *m*))
  (fill-table))

(defun fill-table ()
  "Give the processor a function table of its own."
  ;; An empty slot holds no function: its type, 0, is nobody's
  (let ((tab (make-array (length *table-types*) :initial-element 0)))
    (active-elements (lambda (slot fi) (setf (svref tab slot) (fdefinition (func-name fi)))))
    (setf cl-linux.kernel::**table** tab cl-linux.kernel::**types** *table-types*)))

;;; ---- Memory reads and writes (host side) ----

(declaim (inline m8 m32 m64 (setf m8) (setf m32) (setf m64)))
(defun m8 (a) (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun m32 (a) (sb-sys:sap-ref-32 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun m64 (a) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun (setf m8) (v a) (setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) v))
(defun (setf m32) (v a) (setf (sb-sys:sap-ref-32 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) (ldb (byte 32 0) v)))
(defun (setf m64) (v a) (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) (ldb (byte 64 0) v)))

(defun copy-out (addr n)
  "Copy n bytes from guest memory at addr (not truncated) into a new vector. The caller checks the range."
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (when (plusp n)
      (sb-sys:with-pinned-objects (v)
        (cl-linux.kernel::%memmove (sb-sys:vector-sap v) (sb-sys:sap+ cl-linux.kernel::**mem** addr) n)))
    v))
(defun copy-in (addr bytes &key (start 0) (end (length bytes)))
  "Copy start..end of bytes (a simple octet vector) into guest memory at addr (not truncated)."
  (let ((n (- end start)))
    (when (plusp n)
      (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
          (sb-sys:with-pinned-objects (bytes)
            (cl-linux.kernel::%memmove (sb-sys:sap+ cl-linux.kernel::**mem** addr) (sb-sys:sap+ (sb-sys:vector-sap bytes) start) n))
          (loop for k from start below end for p from addr do (setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** p) (aref bytes k)))))))
(defun mem-bytes (a n) (copy-out (ldb (byte 32 0) a) n))
(defun mem-put (a bytes &key (start 0) (end (length bytes)))
  (copy-in (ldb (byte 32 0) a) bytes :start start :end end))
(defun mem-string (a n) (map 'string #'code-char (mem-bytes a n)))

;;; ---- Kernel termination ----

(defconstant +panic-text-max+ 4096 "Keep only this many trailing bytes of stderr (the panic text) (same as go-linux)")
(defun keep-panic-text (bytes)
  (sb-thread:with-mutex (*panic-lock*)
    (loop for b across bytes do (vector-push-extend b *panic-text*))
    (let ((over (- (fill-pointer *panic-text*) +panic-text-max+)))
      (when (> over +panic-text-max+)
        (replace *panic-text* *panic-text* :start2 over)
        (setf (fill-pointer *panic-text*) +panic-text-max+)))))
(defun panic-text ()
  (let ((octets (sb-thread:with-mutex (*panic-lock*)
                  (subseq *panic-text* (max 0 (- (fill-pointer *panic-text*) +panic-text-max+))))))
    (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :external-format '(:utf-8 :replacement #\?))))
(defvar *stop-hooks* nil "Functions called when the kernel stops (closing session output, etc.)")

(defun error-text (e)
  "What condition e says, or if that fails (or takes memory that is not there), of what type it is."
  (handler-case (princ-to-string e)
    (serious-condition () (handler-case (format nil "an error of type ~s" (type-of e))
                            (serious-condition () "an error that cannot be told")))))

(defun try-to-stop (what function)
  "Call function, a step of the kernel's end. The others have to be done whatever fails there."
  (handler-case (funcall function)
    (serious-condition (e) (say-line "stopping ~a: ~a" what (error-text e)))))

(defun finish-kernel (result)
  ;; The first end wins: a panic on a kernel thread can race machine-close's stop on the user's thread
  ;; It is read first, as the exchange alone would not notice that there is no state
  (when (and (null *result*) (null (sb-ext:compare-and-swap (ks-result (current-state)) nil result)))
    ;; host-switch-to looks at *result* after it has parked its task, and this for parked tasks after it has set *result*
    (sb-thread:barrier (:memory))
    (stop-cpus)
    ;; Without its last steps tasks would sleep for ever, and no other machine could start
    (unwind-protect
         (progn
           ;; Same as go-linux's closeDevices: end all vsock connections and wake the waiting host-side threads
           (when *vsock* (try-to-stop "the connections" (lambda () (vsock-host-close *vsock*))))
           (when *net* (try-to-stop "the network" (lambda () (net-stop *net*))))
           (dolist (f *stop-hooks*) (try-to-stop f f)))
      (unwind-protect (progn (try-to-stop "the waits" #'wake-atomic-waiters) (retire-tasks))
        (sb-thread:signal-semaphore *wake*)
        (sb-thread:signal-semaphore *done*)))))

;;; ---- Waiting for a word of memory (wasm's memory.atomic.wait and notify) ----
;;; Who notifies has written the word before, and takes the lock then. Who waits reads the word and gets into the list under the lock. So
;;; either the new word is seen, or the one who waits is found.

(defstruct (atomic-waiter (:constructor make-atomic-waiter (address)))
  (address 0 :type (unsigned-byte 62))
  (sem (sb-thread:make-semaphore :name "atomic wait")))

(defun cl-linux.kernel::atomic-wait (bits address expected timeout)
  "Wait until another thread notifies the word at address, if it is expected, for timeout ns at most (negative: as long as it takes).
   Returns 0 once it was notified, 1 if the word is not expected, and 2 when the time is over."
  (let ((waiter (make-atomic-waiter address)) (state (current-state)) (notified nil))
    (flet ((expected-p ()
             (if (= bits 32)
                 (= (cl-linux.kernel::atomic.load 32 cl-linux.kernel::**mem** address) (ldb (byte 32 0) expected))
                 (= (cl-linux.kernel::atomic.load 64 cl-linux.kernel::**mem** address) (ldb (byte 64 0) expected)))))
      ;; Before the lock too: outside the memory it is a fault, whose handler ends the machine, and takes the lock for that
      (unless (expected-p) (return-from cl-linux.kernel::atomic-wait 1))
      (unwind-protect
           (progn
             (sb-thread:with-mutex (*atomic-lock*)
               ;; The stop is set before the lock is taken for it (wake-atomic-waiters)
               (when cl-linux.kernel::**stop** (check-alive))
               (unless (expected-p) (return-from cl-linux.kernel::atomic-wait 1))
               (setf *atomic-waiters* (append *atomic-waiters* (list waiter))))
             (wait-semaphore (atomic-waiter-sem waiter) (and (>= timeout 0) (/ timeout 1d9))))
        (sb-thread:with-mutex ((ks-atomic-lock state))
          ;; Who was notified as the time ran out was notified: it is counted there
          (if (member waiter (ks-atomic-waiters state))
              (setf (ks-atomic-waiters state) (remove waiter (ks-atomic-waiters state)))
              (setf notified t)))))
    (when cl-linux.kernel::**stop** (check-alive))
    (if notified 0 2)))

(defun cl-linux.kernel::atomic-notify (address count)
  "End the waits of count threads at most for the word at address, of those that came first. Returns how many there were."
  (let ((n 0))
    (sb-thread:with-mutex (*atomic-lock*)
      (setf *atomic-waiters* (remove-if (lambda (waiter)
                                          (when (and (< n count) (= (atomic-waiter-address waiter) address))
                                            (incf n)
                                            (sb-thread:signal-semaphore (atomic-waiter-sem waiter))
                                            t))
                                        *atomic-waiters*)))
    ;; The first processor sleeps in the host (wasi-poll-oneoff), not for the word
    (when (= address *irq-word*) (sb-thread:signal-semaphore *wake*))
    (cl-linux.kernel::w32 n)))

(defun wake-atomic-waiters ()
  "Once **stop** is set: they look at it."
  (sb-thread:with-mutex (*atomic-lock*)
    (dolist (waiter *atomic-waiters*) (sb-thread:signal-semaphore (atomic-waiter-sem waiter)))))

;;; ---- Interrupts (same as go-linux's internal/kernel/irq.go) ----
;;; Interrupt lines are bits of a 32-bit word in the kernel called wasm_host_irqs, which is the first processor's: it alone takes the
;;; devices' interrupts. The kernel for one processor takes bits out of the word with no atomic operation, so other threads just OR into a
;;; pending word, and that processor writes the word inside the imports the kernel calls right before it looks at the word (clock, idle
;;; wait, yield). The other processors write their interrupts for the first into the word themselves, and notify it (atomic-notify).
(defconstant +irq-net+ 2)
(defconstant +irq-vsock+ 6)
(defconstant +irq-snapshot+ 8)
(defconstant +irq-drop-caches+ 11)
(defun raise-irqs (bits)
  "Raise the interrupts whose bits are set, together, and end the idle wait. May be called from any thread."
  (let ((was (sb-thread:with-mutex (*irq-lock*)
               (prog1 *pending-irqs* (setf *pending-irqs* (logior *pending-irqs* bits))))))
    ;; Wake only when nothing was pending (go-linux's wake holds at most one)
    (when (zerop was) (sb-thread:signal-semaphore *wake*))))
(defun raise-irq (line) (raise-irqs (ash 1 line)))

(declaim (inline deliver-irqs))
(defun deliver-irqs ()
  "Write pending interrupts to the kernel's word, on the first processor. Another one that did might have taken them and not yet written
   them when the first looks at both and goes to sleep."
  (unless (or (zerop *pending-irqs*) (plusp (cpu-number (current-cpu))))
    (let ((bits (sb-thread:with-mutex (*irq-lock*) (prog1 *pending-irqs* (setf *pending-irqs* 0)))))
      (cl-linux.kernel::atomic.rmw logior 32 cl-linux.kernel::**mem** *irq-word* bits))))

;;; Signaled when a thread is being discarded
(define-condition stack-dropped (error) ())

;;; ---- WASI ----

(defconstant +esuccess+ 0)
(defconstant +eagain+ 6)
(defconstant +ebadf+ 8)
(defconstant +einval+ 28)
(defconstant +enoent+ 44)
(defconstant +enotdir+ 54)
(defconstant +erofs+ 69)

(defun monotonic-ns ()
  (* (- (get-internal-real-time) *start-time*)
     (floor 1000000000 internal-time-units-per-second)))
(defun realtime-ns ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ (* sec 1000000000) (* usec 1000))))
(defun clock-ns (id) (if (= id 0) (realtime-ns) (monotonic-ns)))

(defun check-alive () (when *result* (error 'stack-dropped)))

;;; Console input. The host side queues it with queue-input. The idle wait is woken via *wake*.
(defun queue-input (octets)
  (sb-thread:with-mutex (*input-lock*)
    (loop for b across octets do (vector-push-extend b *input*)))
  (sb-thread:signal-semaphore *wake*))
(defun input-queued () (sb-thread:with-mutex (*input-lock*) (length *input*)))
(defun read-input (n)
  (sb-thread:with-mutex (*input-lock*)
    (let* ((k (min n (length *input*)))
           (out (subseq *input* 0 k)))
      (replace *input* *input* :start2 k)
      (setf (fill-pointer *input*) (- (length *input*) k))
      out)))

(defun wasi-args-sizes-get (argc size)
  (setf (m32 argc) (length *args*)
        (m32 size) (reduce #'+ *args* :key #'length))
  +esuccess+)

(defun wasi-args-get (argv buf)
  (let ((p (ldb (byte 32 0) buf)))
    (loop for a in *args* for i from 0
          do (setf (m32 (+ argv (* 4 i))) p)
             (mem-put p a)
             (incf p (length a))))
  +esuccess+)

(defun wasi-clock-time-get (id precision out)
  (declare (ignore precision))
  (check-alive)
  (if (> (ldb (byte 32 0) id) 3)
      +einval+
      (progn (setf (m64 out) (clock-ns id))
             ;; The kernel checks the interrupt word right after reading the monotonic clock
             (unless (zerop id) (deliver-irqs))
             +esuccess+)))

(defun wasi-random-get (buf n)
  "The operating system's random bytes (getentropy, at most 256 a call), as go-linux's crypto/rand."
  (let ((chunk (make-array 256 :element-type '(unsigned-byte 8))) (n (ldb (byte 32 0) n)) (at 0))
    (loop while (< at n)
          do (let ((k (min 256 (- n at))))
               (unless (zerop (sb-sys:with-pinned-objects (chunk)
                                (sb-alien:alien-funcall
                                 (sb-alien:extern-alien "getentropy" (function sb-alien:int sb-sys:system-area-pointer sb-alien:unsigned-long))
                                 (sb-sys:vector-sap chunk) k)))
                 (error "getentropy failed"))
               (dotimes (i k) (setf (m8 (+ buf at i)) (aref chunk i)))
               (incf at k)))
    +esuccess+))

(defun iovecs (iovs n)
  (loop for i below n
        for b = (+ (ldb (byte 32 0) iovs) (* 8 i))
        collect (cons (m32 b) (m32 (+ b 4)))))

(defun write-console (octets)
  "With *console-lock* held."
  ;; A byte stream gets the bytes as they are (a terminal's control sequences, a UTF-8 character cut between two writes); a
  ;; character stream gets them as text
  (if (subtypep (stream-element-type *console*) '(unsigned-byte 8))
      (write-sequence octets *console*)
      (write-string (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?)) *console*)))

(defun wasi-fd-write (fd iovs n nwritten)
  (if (not (member fd '(1 2)))
      +ebadf+
      (let ((parts (loop for (p . len) in (iovecs iovs n) collect (mem-bytes p len))))
        (cond ((= fd 2) (mapc #'keep-panic-text parts))
              (t
               ;; Whole, as another processor may write too
               (sb-thread:with-mutex (*console-lock*)
                 (mapc #'write-console parts)
                 (finish-output *console*))
               (when (and *stop-marker* (some (lambda (octets) (search *stop-marker* (map 'string #'code-char octets))) parts))
                 (finish-kernel (list :marker *stop-marker*)))))
        (setf (m32 nwritten) (reduce #'+ parts :key #'length))
        +esuccess+)))

(defun wasi-fd-read (fd iovs n nread)
  (let ((total 0))
    (cond ((= fd 0)
           (loop for (p . len) in (iovecs iovs n)
                 do (let ((got (read-input len)))
                      (mem-put p got)
                      (incf total (length got))
                      (when (< (length got) len) (return))))
           (when (and (zerop total) (plusp n)) (return-from wasi-fd-read +eagain+)))
          (t
           (let ((f (gethash fd *files*)))
             (unless f (return-from wasi-fd-read +ebadf+))
             (loop for (p . len) in (iovecs iovs n)
                   do (let* ((data (car f)) (pos (cdr f))
                             (got (min len (- (length data) pos))))
                        (mem-put p data :start pos :end (+ pos got))
                        (incf (cdr f) got)
                        (incf total got)
                        (when (< got len) (return)))))))
    (setf (m32 nread) total)
    +esuccess+))

(defun wasi-fd-close (fd)
  (if (remhash fd *files*) +esuccess+ +ebadf+))

(defun wasi-fd-filestat-get (fd buf)
  (multiple-value-bind (ftype size)
      (case fd
        ((0 1 2) (values 2 0))
        (3 (values 3 0))
        (t (let ((f (gethash fd *files*)))
             (unless f (return-from wasi-fd-filestat-get +ebadf+))
             (values 4 (length (car f))))))
    (dotimes (k 64) (setf (m8 (+ buf k)) 0))
    (setf (m8 (+ buf 16)) ftype
          (m64 (+ buf 24)) 1
          (m64 (+ buf 32)) size)
    +esuccess+))

(defun wasi-fd-prestat-get (fd buf)
  (if (/= fd 3)
      +ebadf+
      (progn (setf (m32 buf) 0 (m32 (+ buf 4)) 1) +esuccess+)))

(defun wasi-path-open (dirfd dirflags path path-len oflags rights-base rights-inh fdflags opened)
  (declare (ignore dirflags rights-base rights-inh fdflags))
  (cond ((/= dirfd 3)
         (if (or (<= 0 dirfd 2) (gethash dirfd *files*)) +enotdir+ +ebadf+))
        ((logtest oflags (logior 1 8)) +erofs+)
        (t
         (let ((name (string-left-trim "/" (mem-string path path-len))))
           (when (and (>= (length name) 2) (string= "./" name :end2 2))
             (setf name (subseq name 2)))
           (cond ((string/= name "initrd") +enoent+)
                 ((logtest oflags 2) +enotdir+)
                 (t (let ((fd (loop for fd from 4 unless (gethash fd *files*) return fd)))
                      (setf (gethash fd *files*) (cons *initrd* 0))
                      (setf (m32 opened) fd)
                      +esuccess+)))))))

(defun wasi-poll-oneoff (in out nsubs nevents)
  (check-alive)
  (when (zerop nsubs) (return-from wasi-poll-oneoff +einval+))
  (let ((subs (loop for i below nsubs
                    for b = (+ (ldb (byte 32 0) in) (* 48 i))
                    collect (let ((ud (m64 b)) (tag (m8 (+ b 8))))
                              (if (= tag 0)
                                  (let* ((clock (m32 (+ b 16)))
                                         (timeout (m64 (+ b 24)))
                                         (abs (logtest (m8 (+ b 40)) 1)))
                                    (list ud tag (if abs timeout (+ (clock-ns clock) timeout)) clock))
                                  (list ud tag nil (m32 (+ b 16))))))))
    (flet ((ready ()
             (loop for (ud tag deadline x) in subs
                   when (cond ((= tag 0) (>= (clock-ns x) deadline))
                              ((and (= tag 1) (= x 0)) (plusp (input-queued)))
                              (t t))
                     collect (list ud tag (if (or (= tag 0) (member x '(0 1 2)) (gethash x *files*)) 0 +ebadf+)))))
      (let ((evs (ready)))
        (unless evs
          (let ((waits (loop for (nil tag deadline clock) in subs
                             when (= tag 0) collect (- deadline (clock-ns clock)))))
            (let ((sec (if waits (max 0d0 (/ (reduce #'min waits) 1d9)) 1d0))
                  (t0 (get-internal-real-time)))
              ;; Another processor's interrupt is in the word before it wakes this one, which may have been long ago
              (when (and (plusp sec) (zerop (cl-linux.kernel::atomic.load 32 cl-linux.kernel::**mem** *irq-word*)))
                (sb-thread:wait-on-semaphore *wake* :timeout sec)
                ;; Treat all accumulated wakeups as one (so the backlog does not end the next wait immediately)
                (loop while (sb-thread:try-semaphore *wake*)))
              (incf *slept* (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second 1d0)))))
          (check-alive)
          (setf evs (ready)))
        (deliver-irqs)
        (loop for (ud tag errno) in evs for i from 0
              for b = (+ (ldb (byte 32 0) out) (* 32 i))
              do (dotimes (k 32) (setf (m8 (+ b k)) 0))
                 (setf (m64 b) ud (m8 (+ b 8)) errno (m8 (+ b 10)) tag))
        (setf (m32 nevents) (length evs))
        +esuccess+))))

(defun wasi-sched-yield () (check-alive) (deliver-irqs) +esuccess+)

(defun wasi-proc-exit (code)
  (finish-kernel (if (= code 253)
                     (list :panic code (panic-text))
                     (list :halt code)))
  (error 'stack-dropped))

;;; ---- Task switching ----
;;; One thread per kernel task (address of its task_struct); of each processor's, one runs at a time. A task that goes to another processor
;;; gets a new thread there.

(defstruct task id thread (sem (sb-thread:make-semaphore)) (dropped nil) (cpu (current-cpu) :read-only t))

(defparameter *switch-spin-us* 200
  "Microseconds a task that gave up the CPU watches for its turn before it sleeps. Waking a sleeping thread takes
   macOS tens of microseconds, and work that crosses the host and the guest (a 9p read, say) switches between the
   same few tasks every few microseconds.")

(defun wait-turn (sem)
  "Wait until sem is signaled: watch it for a while first, then sleep."
  (let ((until (+ (get-internal-real-time)
                  (* *switch-spin-us* (/ internal-time-units-per-second 1000000)))))
    (loop until (or (plusp (sb-thread:semaphore-count sem)) (> (get-internal-real-time) until))
          do (dotimes (i 32) (sb-ext:spin-loop-hint))))
  (sb-thread:wait-on-semaphore sem))
(defvar *self* nil "The task this thread runs (bound per thread)")
(defun report-error (text)
  "Write what has ended a kernel task, and where it was. Nothing if that fails, as when *error-output* is closed: the kernel has to be
   stopped all the same, or whoever waits for it would wait for ever."
  (handler-case (write-report text) (serious-condition () nil)))

(defun write-report (text)
  (format *error-output* "~&~%*** kernel thread error: ~a~%" text)
  (block walk
   (let ((n 0))
    (sb-debug:map-backtrace
     (lambda (frame)
       (let* ((name (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))
              (s (and (symbolp name) (symbol-name name))))
         (when (and s (> (length s) 1) (char= (char s 0) #\F) (every #'digit-char-p (subseq s 1)))
           (setf name (format nil "~a (~a)" s (fname-of (parse-integer s :start 1)))))
         (if (< (incf n) 60)
             (format *error-output* "  ~d: ~a~%" n name)
             ;; A deep stack (an exhausted one has millions of frames) is not walked to its end
             (return-from walk)))))))
  (format *error-output* "panic text so far: ~a~%" (panic-text))
  (finish-output *error-output*))

;;; Task threads are reused: a new one on every fork takes time, for its stack above all.
;;; A finished task's thread unwinds, returns to the idle queue, and takes on the next task.

(defstruct worker thread (sem (sb-thread:make-semaphore)) job)

(defvar *idle* nil "Workers waiting for their next job")
(defvar *idle-lock* (sb-thread:make-mutex :name "idle workers"))
(defvar *threads-created* 0)

(defun run-task (task fn)
  (let ((*self* task))
    (setf *running* task)
    ;; wasm's floats never trap: NaN and the infinities are values (a guest's log(0) must not stop the machine)
    (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
      (handler-case
          ;; serious-condition, not only error: an exhausted stack (a recursion with no end) is a
          ;; storage-condition, which would otherwise end the whole process
          (handler-bind ((serious-condition
                           (lambda (e)
                             ;; An exhausted stack is told once it has unwound (below), not on what is left of it
                             (unless (typep e '(or stack-dropped storage-condition))
                               (if (typep e 'sb-sys:memory-fault-error)
                                   ;; Outside the guest's RAM: its guard (init-memory)
                                   (finish-kernel (list :error "wasm trap: out of bounds memory access"))
                                   (let ((text (error-text e)))
                                     (report-error text)
                                     (finish-kernel (list :error text))))))))
            (funcall fn))
        (stack-dropped () nil)
        (storage-condition (e)
          (let ((text (error-text e)))
            (handler-case (progn (format *error-output* "~&~%*** kernel thread error: ~a~%" text) (finish-output *error-output*))
              (serious-condition () nil))
            (finish-kernel (list :error text))))
        (serious-condition () nil)))))

(defun wait-workers-idle (&optional (timeout 10))
  "Wait until no thread runs a task of the kernel (all have unwound). True if so, nil after
   timeout seconds."
  (let ((until (+ (now-seconds) timeout)))
    (sb-thread:with-mutex (*idle-lock*)
      (loop until (zerop *busy-workers*)
            do (when (>= (now-seconds) until) (return-from wait-workers-idle nil))
               (timed-wait *workers-idle* *idle-lock* until))
      t)))

(defun count-task-ended ()
  (when (sb-thread:with-mutex (*idle-lock*)
          (when (zerop (decf *busy-workers*))
            (sb-thread:condition-broadcast *workers-idle*)
            t))
    ;; The last one, as parked tasks have threads too. Nobody may close a machine that ended by itself
    (when *result* (release-state))))

(defun worker-loop (w)
  ;; When a task ends (even when the kernel stops and it is unwound), the thread returns to the idle queue and is
  ;; reused by the next machine
  (loop
    (destructuring-bind (task . fn) (worker-job w)
      (setf (worker-job w) nil)
      (with-cpu ((task-cpu task))
        (unwind-protect (run-task task fn) (count-task-ended))))
    (sb-thread:with-mutex (*idle-lock*) (push w *idle*))
    (sb-thread:wait-on-semaphore (worker-sem w))))

(defun host-cpu-start (number idle)
  "Start the processor of this number at its idle task, as the kernel's first processor asks."
  (if (or (plusp (cpu-number (current-cpu))) (not (< 0 number *cpu-count*)) (find number *cpus* :key #'cpu-number))
      -38                               ; ENOSYS
      ;; If it cannot be, that is an error here, which ends the machine
      (let* ((entry (func-name (export-index "kw_secondary_entry" :func))) (cpu (add-cpu number)))
        (with-cpu (cpu)
          (spawn-task (make-task :id 0) (lambda () (funcall (fdefinition entry) idle) (error "processor ~d's first task returned" number))))
        0)))

(defun host-stack-drop (task)
  "The kernel has started task anew on another processor: unwind what waits here to be switched to."
  (let ((old (gethash task *parked*)))
    (when old
      (remhash task *parked*)
      (setf (task-dropped old) t)
      (sb-thread:signal-semaphore (task-sem old))))
  (values))

(defun retire-tasks ()
  "When the kernel stops: mark the tasks waiting to be switched to as finished and wake them. The unwound
   threads return to the idle queue.
   A task that is marked does not run any more, whatever it finds then."
  ;; Left halfway, those taken from the table would sleep for ever: nobody would find them again
  (sb-sys:without-interrupts
    (do-cpus
      (let ((parked (let (l) (maphash (lambda (k v) (declare (ignore k)) (push v l)) *parked*) l)))
        (clrhash *parked*)
        (dolist (task parked) (setf (task-dropped task) t) (sb-thread:signal-semaphore (task-sem task)))))))

(defun spawn-task (task fn)
  "Run fn as task on a worker's thread. If the host has no more threads, that is an error, and nothing has changed."
  ;; An interrupt (a user's C-c, a timeout) that left this midway would leave the count of busy workers wrong for ever
  (sb-sys:without-interrupts
    (let ((w (sb-thread:with-mutex (*idle-lock*) (incf *busy-workers*) (pop *idle*))))
      (cond (w
             (setf (worker-job w) (cons task fn)
                   (task-thread task) (worker-thread w))
             (sb-thread:signal-semaphore (worker-sem w)))
            (t
             (let ((w (make-worker :job (cons task fn))) (started nil))
               (unwind-protect
                    (setf (worker-thread w) (sb-thread:make-thread (lambda () (worker-loop w)) :name "kernel task")
                          (task-thread task) (worker-thread w)
                          started t)
                 ;; It was counted before, as the thread may end before this goes on
                 (unless started (count-task-ended)))
               (sb-thread:with-mutex (*idle-lock*) (incf *threads-created*))))))))

(defun host-switch-to (prev next is-new prev-dead)
  (check-alive)
  (incf *switches*)
  (let ((self *self*))
    (setf (task-id self) prev)
    (unless (/= prev-dead 0)
      (setf (gethash prev *parked*) self)
      ;; If the kernel has been stopped since the look above, nobody may be left to wake this task
      (sb-thread:barrier (:memory))
      (check-alive))
    (setf *from* prev)
    (setf *handoff-at* (get-internal-real-time))
    (if (/= is-new 0)
        (progn
          ;; A task that starts anew leaves its old stack behind
          (host-stack-drop next)
          (spawn-task (make-task :id next)
                      (lambda ()
                        (funcall (fdefinition (func-name (export-index "ret_from_fork" :func))) prev next)
                        (error "task returned from ret_from_fork"))))
        (let ((nt (gethash next *parked*)))
          (unless nt
            (check-alive)
            (error "switch to unknown task ~x" next))
          (remhash next *parked*)
          (sb-thread:signal-semaphore (task-sem nt))))
    (when (/= prev-dead 0)
      (error 'stack-dropped))
    (wait-turn (task-sem self))
    (incf *handoff-total* (- (get-internal-real-time) *handoff-at*))
    (when (or (task-dropped self) *result*)
      (error 'stack-dropped))
    (setf *running* self)
    *from*))

;;; ---- Import table ----

;;; ---- Block devices (same conventions as go-linux's internal/kernel/block.go) ----
;;; Disks are host files. Requests complete immediately (done by the time submit returns; reap always returns 0).
;;; pread/pwrite transfer data directly between the file and guest memory.

(defconstant +enodev+ -19)
(defconstant +max-disks+ 16 "Number of disks the kernel handles (/dev/wda to /dev/wdp)")

(defstruct (image-file (:constructor %make-image-file))
  "An image: the file at path, or of it size octets from start."
  path size (start nil))

(defstruct disk
  path fd size writable
  file                                  ; (device . inode)
  (start 0)                             ; where in the file it begins
  config)                               ; of a container's image: what it says of its programs (container.lisp)

(defconstant +blk-sector+ 512)
(defconstant +eio+ -5)
(defconstant +eintr-errno+ 4)
(defconstant +erofs-errno+ -30)
(defconstant +eopnotsupp+ -95)

(defun open-disk (path &key writable start size)
  "The file at path as a disk, or of it size octets from start."
  (let ((fd (sb-posix:open path (if writable sb-posix:o-rdwr sb-posix:o-rdonly))) (disk nil))
    (unwind-protect
         ;; From the same descriptor, so that all is of one file
         (multiple-value-bind (config fs-size) (handler-case (read-image-config fd start size) (error (e) (error "the image ~a: ~a" path e)))
           ;; Of a container's image the guest sees the file system alone
           (let ((size (or fs-size size (sb-posix:stat-size (sb-posix:fstat fd)))))
             (unless (and (plusp size) (zerop (mod size +blk-sector+)))
               (error "disk ~a: size ~d is not a positive multiple of 512" path size))
             (setf disk (make-disk :path path :fd fd :file (let ((s (sb-posix:fstat fd))) (cons (sb-posix:stat-dev s) (sb-posix:stat-ino s))) :start (or start 0) :size size :writable writable :config config))))
      (unless disk (sb-posix:close fd)))))

(defun parse-disk-spec (spec)
  "Turn the BOOT_DISKS form (comma-separated path[:rw]) into ((path . writable-p) ...). Empty entries or 17 or more disks are an error."
  (let ((items (loop with start = 0 for p = (position #\, spec :start start)
                     collect (subseq spec start p)
                     while p do (setf start (1+ p)))))
    (when (> (length items) +max-disks+)
      (error "~d disks: the kernel takes at most ~d" (length items) +max-disks+))
    (loop for item in items
          for rw = (and (>= (length item) 3) (string= ":rw" item :start2 (- (length item) 3)))
          for path = (if rw (subseq item 0 (- (length item) 3)) item)
          do (when (zerop (length path)) (error "an empty disk entry in ~s" spec))
          collect (cons path rw))))

(defun close-disks ()
  (loop for d across *disks* do (ignore-errors (sb-posix:close (disk-fd d))))
  (setf *disks* (vector)))

(defun attach-disks (spec)
  "Open the disks in spec (parse-disk-spec's form, or a list of what it returns and image-files) and set *disks*. Previous disks are closed. If any fails to open, close the ones opened and signal an error."
  (close-disks)
  (let ((opened nil))
    (handler-case
        (dolist (e (if (stringp spec) (parse-disk-spec spec) spec))
          (push (if (image-file-p e)
                    (open-disk (image-file-path e) :start (image-file-start e) :size (and (image-file-start e) (image-file-size e)))
                    (open-disk (car e) :writable (cdr e)))
                opened))
      (error (c)
        (dolist (d opened) (ignore-errors (sb-posix:close (disk-fd d))))
        (error "BOOT_DISKS: ~a" c)))
    (setf opened (nreverse opened))
    (when (and (some #'disk-config opened) (or (rest opened) (disk-writable (first opened))))
      (dolist (d opened) (ignore-errors (sb-posix:close (disk-fd d))))
      (error "a container's image can be neither written to (:rw) nor used with other disks"))
    ;; Attaching the same file twice gives the guest two devices with separate page caches, and one goes stale
    ;; (go-linux too)
    (loop for (a . rest) on opened
          do (dolist (b rest)
               (when (equal (disk-file a) (disk-file b))
                 (warn "BOOT_DISKS: ~a and ~a are the same file" (disk-path a) (disk-path b)))))
    (setf *disks* (coerce opened 'vector))))

(defun check-disks-free ()
  "An error if a disk of the present state is one of another running kernel, and either writes to it: each has its own page cache, and
   the file system would be destroyed."
  (flet ((conflict (k)
           (loop for d across *disks*
                 thereis (loop for other across (ks-disks k)
                               thereis (and (equal (disk-file d) (disk-file other)) (or (disk-writable d) (disk-writable other)) d)))))
    (dolist (k (running-kernels))
      (when (conflict k)
        ;; One that has ended is about to let go
        (when (ks-result k) (with-state (k) (when (wait-workers-idle) (release-state))))
        (let ((d (conflict k)))
          (when d (error "the disk ~a is another running machine's, and one of the two would write to it" (disk-path d))))))))

(defun guest-range-p (addr n)
  (and (<= 0 addr) (<= 0 n) (<= (+ addr n) (* cl-linux.kernel::**mem-pages** 65536))))

;;; Block requests pass addresses as u64. Instead of m32/m64 (which truncate to 32 bits), use the address as
;;; checked by guest-range-p (so that nothing else is read or written even when memory is 4GiB or larger).
(defun g32 (a) (sb-sys:sap-ref-32 cl-linux.kernel::**mem** a))
(defun g64 (a) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** a))
(defun (setf g32) (v a) (setf (sb-sys:sap-ref-32 cl-linux.kernel::**mem** a) v))
(defun (setf g64) (v a) (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** a) v))

(defconstant +max-rw+ (ash 1 30) "Maximum length of one pread/pwrite (macOS returns EINVAL for lengths over INT_MAX; Go also uses 1GiB chunks)")

(defun file-io (write fd addr n off)
  "Read or write n bytes between guest memory at addr and the file at off. Returns t on success."
  (loop while (> n 0)
        do (let* ((p (sb-sys:sap+ cl-linux.kernel::**mem** addr))
                  (k (min n +max-rw+))
                  (errno 0)
                  (r (sb-sys:without-interrupts
                       (prog1 (if write
                         (sb-alien:alien-funcall
                          (sb-alien:extern-alien "pwrite" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer
                                                                    sb-alien:unsigned-long sb-alien:long))
                          fd p k off)
                         (sb-alien:alien-funcall
                          (sb-alien:extern-alien "pread" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer
                                                                   sb-alien:unsigned-long sb-alien:long))
                          fd p k off))
                         ;; Read errno right after the call, with interrupts still disabled
                         (setf errno (sb-alien:get-errno))))))
             (cond ((and (< r 0) (= errno +eintr-errno+)) (setf r 0)) ; Retry if interrupted
                   ((<= r 0) (return-from file-io nil)))
             (incf addr r) (incf off r) (decf n r)))
  t)

(defun block-info (dev info)
  (cond ((or (< dev 0) (>= dev (length *disks*))) +enodev+)
        ((not (guest-range-p info 16)) +eio+)
        (t (let ((d (aref *disks* dev)))
             ;; The only flag is read-only (1). Advertising discard etc. makes the kernel send op 3, 4
             (setf (g64 info) (disk-size d)
                   (g32 (+ info 8)) (if (disk-writable d) 0 1)
                   (g32 (+ info 12)) +blk-sector+)
             0))))

(defun block-submit (req)
  ;; struct kwblk_req: dev u32, op u32, sector u64, bytes u64, nr_segs u32, status s32, {addr u64, len u64}...
  (unless (guest-range-p req 32) (return-from block-submit +eio+))
  (let ((dev (g32 req)) (op (g32 (+ req 4))) (sector (g64 (+ req 8)))
        (len (g64 (+ req 16))) (segs (g32 (+ req 24))))
    (when (>= dev (length *disks*)) (return-from block-submit +enodev+))
    (let ((d (aref *disks* dev)))
      (case op
        (2 0)                                ; flush: writes go straight to the file, so nothing to do
        ((0 1)
         (let ((size (disk-size d)))
           (cond ((and (= op 1) (not (disk-writable d))) +erofs-errno+)
                 ((or (> sector (floor size +blk-sector+)) (> len (- size (* sector +blk-sector+)))) +eio+)
                 ((not (guest-range-p (+ req 32) (* segs 16))) +eio+)
                 (t (let ((off (* sector +blk-sector+)))
                      (dotimes (i segs 0)
                        (let* ((sg (+ req 32 (* i 16))) (addr (g64 sg)) (n (g64 (+ sg 8))))
                          (unless (and (guest-range-p addr n) (file-io (= op 1) (disk-fd d) addr n (+ (disk-start d) off)))
                            (return +eio+))
                          (incf off n))))))))
        (t +eopnotsupp+)))))


;;; ---- vsock device ----
(defun vsock-deliver (pkt)
  "Queue a packet for the guest and raise an interrupt. May be called from any thread."
  (let ((cell (list pkt)))
    (sb-thread:with-mutex (*to-guest-lock*)
      (if *to-guest* (setf (cdr *to-guest-tail*) cell) (setf *to-guest* cell))
      (setf *to-guest-tail* cell)))
  (raise-irq +irq-vsock+))

(defun vsock-dev-send (hdr data len)
  (let ((len (u32 len)))
    (if (and (guest-range-p hdr +vsock-header-size+) (guest-range-p data len))
        (let ((pkt (make-array (+ +vsock-header-size+ len) :element-type '(unsigned-byte 8))))
          (sb-sys:with-pinned-objects (pkt)
            (cl-linux.kernel::%memmove (sb-sys:vector-sap pkt) (sb-sys:sap+ cl-linux.kernel::**mem** hdr) +vsock-header-size+)
            (when (plusp len)
              (cl-linux.kernel::%memmove (sb-sys:sap+ (sb-sys:vector-sap pkt) +vsock-header-size+) (sb-sys:sap+ cl-linux.kernel::**mem** data) len)))
          (vsock-handle-packet *vsock* pkt)
          0)
        +eio+)))

(defun vsock-dev-rx-len ()
  (sb-thread:with-mutex (*to-guest-lock*) (if *to-guest* (length (car *to-guest*)) 0)))

(defun vsock-dev-recv (buf max)
  (let ((pkt (sb-thread:with-mutex (*to-guest-lock*) (pop *to-guest*))))
    (if (null pkt)
        0
        (let ((n (min (length pkt) (u32 max))))
          (if (guest-range-p buf n)
              (progn (copy-in buf pkt :end n) (length pkt))
              +eio+)))))

(defun export-index (name kind)
  (let ((e (find name (module-exports *m*) :key #'first :test #'string=)))
    (unless (and e (eq (second e) kind)) (error "the module exports no ~(~a~) ~a" kind name))
    (third e)))

(defun init-devices ()
  (setf *vsock* (let ((state (current-state)))
                  ;; Any thread sends packets
                  (make-vsock-host (lambda (packet) (with-state (state) (vsock-deliver packet)))))
        ;; There are no imported globals (if there are none, the export index is the position in globals as is)
        *irq-word* (progn (assert (notany (lambda (im) (eq (import-kind im) :global)) (module-imports *m*)))
                          (ldb (byte 32 0) (cl-linux.kernel::global-at (export-index "wasm_host_irqs" :global))))))

(defun check-first-cpu (name)
  (when (plusp (cpu-number (current-cpu)))
    (error "the kernel called ~a on processor ~d: the devices are the first one's" name (cpu-number (current-cpu)))))

(defun host-functions ()
  "Import name -> function"
  (let ((h (make-hash-table :test 'equal)))
    (macrolet ((def (name args &body body)
                 `(setf (gethash ,name h)
                        (let ((cell (or (gethash ,name *counts*) (setf (gethash ,name *counts*) (list 0)))))
                          (lambda ,args
                            (declare (ignorable ,@args))
                            (incf (car cell))
                            ,@(remove-if (lambda (f) (and (consp f) (eq (car f) 'declare))) body)))))
               ;; What the kernel calls on its first processor alone, and the host keeps with no lock
               (def-first (name args &body body) `(def ,name ,args (check-first-cpu ,name) ,@body)))
      (def "wasm_switch_to" (prev next is-new prev-dead) (host-switch-to prev next is-new prev-dead))
      ;; Of a kernel for several processors
      (def "wasm_cpu_count" () *cpu-count*)
      (def "wasm_cpu_start" (cpu idle) (host-cpu-start cpu idle))
      (def "wasm_stack_drop" (task) (host-stack-drop task))
      (def "wasm_init_flag" () (cl-linux.kernel::global-at (export-index "__wasm_init_memory_flag" :global)))
      (def-first "wasm_snapshot_point" (result blocker free-map free-bits) (snapshot-point result blocker free-map free-bits))
      ;; Around the sync that IRQ 4 asks for, which is not sent here
      (def "wasm_sync_begin" () (values))
      (def "wasm_sync_end" () (values))
      (def "wasm_dump_stacktrace" (buf max) (when (> max 0) (setf (m8 buf) 0)) (values))
      (def "random_get" (buf n) (wasi-random-get buf n))
      (def "clock_time_get" (id p out) (wasi-clock-time-get id p out))
      (def "proc_exit" (code) (wasi-proc-exit code))
      (def "fd_write" (fd iovs n nw) (wasi-fd-write fd iovs n nw))
      (def "fd_read" (fd iovs n nr) (wasi-fd-read fd iovs n nr))
      (def-first "poll_oneoff" (in out ns ne) (wasi-poll-oneoff in out ns ne))
      (def "sched_yield" () (wasi-sched-yield))
      (def "args_sizes_get" (a b) (wasi-args-sizes-get a b))
      (def "args_get" (a b) (wasi-args-get a b))
      (def "fd_prestat_get" (fd buf) (wasi-fd-prestat-get fd buf))
      (def "path_open" (a b c d e f g h i) (wasi-path-open a b c d e f g h i))
      (def "fd_close" (fd) (wasi-fd-close fd))
      (def "fd_filestat_get" (fd buf) (wasi-fd-filestat-get fd buf))
      (def "wasm_driver_console_size" () 0)
      ;; kwemu's JIT (jit.lisp)
      (def "kw_host_jit_caps" () (jit-caps))
      (def "kw_host_jit_compile" (ptr len slot flags) (jit-host-compile ptr len slot flags))
      (def "kw_host_jit_free" (slot) (jit-host-free slot))
      ;; No devices attached: probes return ENODEV / -1 (same as go-linux)
      (def "wasm_driver_fb_init" () +enodev+)
      (def "wasm_driver_virtio_init" (x) (declare (ignore x)) +enodev+)
      (def "wasm_driver_serial_init" () +enodev+)
      (def "wasm_driver_shm_init" (x) (declare (ignore x)) +enodev+)
      (def "wasm_driver_usb_init" () +enodev+)
      (def "wasm_driver_input_init" () +enodev+)
      (def "wasm_driver_camera_init" () +enodev+)
      (def "wasm_driver_bt_init" () +enodev+)
      (def "wasm_driver_sound_init" () +enodev+)
      ;; The network device (net.lisp), if the machine has one
      (def-first "wasm_driver_net_init" (mac) (net-dev-init mac))
      (def-first "wasm_driver_net_send" (buf len) (net-dev-send buf len))
      (def-first "wasm_driver_net_rx_len" () (net-dev-rx-len))
      (def-first "wasm_driver_net_recv" (buf max) (net-dev-recv buf max))
      (def-first "wasm_driver_block_info" (dev info) (block-info dev info))
      (def-first "wasm_driver_block_submit" (req) (block-submit req))
      (def-first "wasm_driver_block_reap" () 0)
      ;; vsock (same as go-linux's internal/kernel/vsockdev.go)
      (def-first "wasm_driver_vsock_init" (cid maxp) (vsock-guest-ready *vsock* (u32 cid) (u32 maxp)) 0)
      (def-first "wasm_driver_vsock_send" (hdr data len) (vsock-dev-send hdr data len))
      (def-first "wasm_driver_vsock_rx_len" () (vsock-dev-rx-len))
      (def-first "wasm_driver_vsock_recv" (buf max) (vsock-dev-recv buf max))
      ;; No connections to keep when resuming from a snapshot
      (def "wasm_driver_vsock_keep" (a b) (declare (ignore a b)) 0))
    h))

(defun init-imports ()
  (let ((h (host-functions)) (i 0))
    (dolist (im (module-imports *m*))
      (when (eq (import-kind im) :func)
        (setf (svref cl-linux.kernel::**imports** i)
              (or (gethash (import-name im) h)
                  (let ((name (import-name im)))
                    (lambda (&rest args)
                      (error "kernel called ~a~a of a device the host does not provide" name args)))))
        (incf i)))))

;;; ---- Top level ----

(defvar *m-path* nil "Path of the wasm that *m* was read from")

(defvar *built-in-kernel* nil "Whether the kernel loaded counts as this program's own (load-kernel): no file of it is asked for")
(defun built-in-kernel-p () *built-in-kernel*)

(defun take-out-inlined ()
  "Make functions of their own of what the kernel's compiler had put into others, where that is needed (fix.lisp)."
  (loop for (name in . place) in (cl-linux.kernel::inlined-functions (module-digest))
        do (setf (gethash (apply #'outline *m* (func-of (kernel-function-index in)) place) *names*) name)))

(defun load-module (wasm-path)
  "Read the wasm and install lazy-loading stubs for all functions: the part of instantiation that can be saved in a core (save-lisp-and-die)."
  (setf *m* (read-module wasm-path)
        *built-in-kernel* nil
        *names* (function-names *m*)
        *m-path* wasm-path)
  (take-out-inlined)
  (clrhash *compiled*)
  (install-stubs)
  (unless (cl-linux.kernel::known-kernel-p (module-digest))
    (say-line "~a is not the kernel that cl-linux fetches: the faults that are corrected in that one, some of which lose data in mounted directories, are left as they are in this"
              wasm-path)))

(defun preload (cache-dir &optional (before-each (constantly nil)))
  "Load every fasl in the cache (used when building a core), calling before-each in between. Returns the number of functions loaded."
  (setf *cache* cache-dir)
  (funcall before-each)
  (load-first-functions :check before-each)
  (let ((n (hash-table-count *compiled*)))
    (loop for f across (module-funcs *m*)
          for i = (func-index f)
          when (and (not (gethash i *compiled*)) (file-there-p (small-fasl i)))
            do (funcall before-each) (ensure-compiled i) (incf n))
    n))

;;; ---- Default locations ----

(defparameter *translator-version* "8"
  "Bump when the translator's output, or a fix (fix.lisp), changes. It is part of the cache's location, so stale caches are not used.")

(defvar *kernel-digests* (make-hash-table :test 'equal :synchronized t)
  "Kernel MD5s by (path size modification-time): hashing the kernel takes about 30ms, and every new-machine
   asks")

(defun hex-digest (octets) (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun kernel-digest (wasm)
  "The MD5 of the kernel wasm as hex: of the one loaded, if it is from there (the file may be another by now, or gone), or else the file's,
   remembered while its path, size and modification time stay the same."
  (when (and *m* (equal wasm *m-path*)) (return-from kernel-digest (module-digest)))
  (let* ((st (sb-posix:stat wasm))
         (key (list (namestring (truename wasm)) (sb-posix:stat-size st) (sb-posix:stat-mtime st))))
    (or (gethash key *kernel-digests*)
        (let ((digest (hex-digest (sb-md5:md5sum-file wasm))))
          (check-fetched (find-part :kernel) wasm digest)
          (setf (gethash key *kernel-digests*) digest)))))

(defvar *module-digest* nil "(module . digest) of the module asked for last")
(defun module-digest ()
  "The MD5, as hex, of the kernel loaded now (its file may have changed since)."
  (cdr (if (and *module-digest* (eq *m* (car *module-digest*)))
           *module-digest*
           (setf *module-digest* (cons *m* (hex-digest (sb-md5:md5sum-sequence (module-bytes *m*))))))))

(defun cache-in (directory wasm)
  "The part of directory where translated and compiled functions are stored: one for each kernel (by its MD5), translator version,
   layout of the kernel's state and SBCL version. Functions of another would load without an error, and then read and write
   memory at the wrong places. directory itself, if it is such a part already (default-cache's value, say)."
  (let ((own (let ((digest (kernel-digest wasm)))
               ;; -o: compiled before functions were taken out of others (take-out-inlined), one would still have kw_run in it, and
               ;; :jit :direct no effect
               (format nil "~a-v~a~:[~;-o~]-~a-sbcl-~a" digest *translator-version* (cl-linux.kernel::inlined-functions digest)
                       cl-linux.kernel::*k-layout* (lisp-implementation-version))))
        (directory (if (pathnamep directory) (sb-ext:native-namestring directory) directory)))
    (setf directory (if (string= directory "") "." (string-right-trim "/" directory)))
    (if (uiop:string-suffix-p directory (format nil "/~a" own))
        (format nil "~a/" directory)
        (format nil "~a/~a/" directory own))))

(defun default-cache (&optional (wasm (default-wasm)))
  "Where translated and compiled functions are stored: a part (cache-in) of the directory in the CL_LINUX_CACHE environment variable, or
   else of cl-linux/kernel/ under the user's cache directory."
  (let ((env (sb-ext:posix-getenv "CL_LINUX_CACHE")))
    (cache-in (if (plusp (length env)) env (namestring (uiop:xdg-cache-home "cl-linux" "kernel/"))) wasm)))

;;; The order in which locks are taken, never the other way round:
;;; - a snapshot's -> *machine-lock* -> *compile-lock* -> the lock of SBCL's compiler;
;;; - a kernel's *release-lock* -> *jit-lock*, or *kernels-lock*. It may be taken under *machine-lock*.
;;; - a kernel's *console-lock*, under which the user's stream is written to, and *panic-lock*: no other is taken under them, but by that stream.
;;;   The kernel's end does not take the first, which may be held for long.
;;; Under *jit-lock*, *kernels-lock*, *idle-lock* and *atomic-lock* no other is taken, and nothing is compiled or waited for.
(defvar *machine-lock* (sb-thread:make-mutex :name "machines")
  "Held while a machine starts, and while the kernel's module may be replaced. Not while one ends")

(defun running-kernels ()
  "The states of the kernels that run, or have ended and still hold something."
  (sb-thread:with-mutex (*kernels-lock*) (copy-list *kernels*)))

(defun kernel-busy-p ()
  "Whether a kernel still runs: :running, or :unwinding if all have ended but the tasks of some have not within 10 seconds."
  (let ((kernels (running-kernels)) (until (+ (now-seconds) 10)))
    (cond ((notevery #'ks-result kernels) :running)
          ((notevery (lambda (k) (with-state (k) (wait-workers-idle (max 0 (- until (now-seconds)))))) kernels) :unwinding))))

(defun load-kernel (&key jit (before-each (constantly nil)))
  "Load the kernel (default-wasm) with all of it that the cache holds compiled, and with jit the modules of :jit t, and make it this
   program's own: machines need no file of it any more, nor does a core or an executable that is saved now
   (sb-ext:save-lisp-and-die, before any machine has started). The guest's end, which images, copies and host
   programs need, is loaded too if it is there (fetch-parts). Compiled are the functions that compile-kernel has
   compiled and those that machines on this computer have used so far; the others still are when they are first used. before-each is called
   many times while they are loaded, which may take seconds, and may leave. Returns how many there are. An error while a machine runs;
   before-each must not start or close one."
  (let ((wasm (default-wasm)))          ; without the lock, as the user may be asked about it
    (sb-thread:with-mutex (*machine-lock*)
      (when (kernel-busy-p) (lerror "linux: load-kernel: a machine runs"))
      (load-own-kernel wasm jit before-each))))

(defun load-own-kernel (wasm jit before-each)
  (let* ((cache (default-cache wasm)))
    (unless (and *m* (equal *m-path* wasm)) (load-module wasm))
    (when (part-there (find-part :guest-end)) (guest-end-bytes))
    (preload cache before-each)
    (when jit (preload-jit))
    (module-digest)                     ; remembered, or every start of the program would compute it
    (setf *m-path* "the kernel in this program" *built-in-kernel* t))
  (hash-table-count *compiled*))

;;; Translated functions keep the wasm stack on the Lisp stack, and a function that is not in the cache is compiled on the
;;; task's thread. The tasks were seen to use up to 48 KB, the compiler of the kernel's largest functions less than 2 MB.
;;; No more than needed: on arm64 SBCL writes zeros over all that is free of every thread's stack at each garbage
;;; collection. With 256 MB each, the 30 threads of a machine took 8 GB of memory, and a collection took seconds on a
;;; busy host, in which the guest's connections to the host timed out.
;;; SBCL sizes a new thread's stack from the runtime variable thread_control_stack_size, which is what
;;; --control-stack-size sets; a larger one given there is left alone. Set it before creating task threads so it need
;;; not be given on the command line.
;;; It is read and written as 32 bits: in SBCL 2.6 on arm64 the 64 bits at its address are 0x10000000200000 by
;;; default, whose upper half is a neighbouring variable. The setting is process-wide: every thread created
;;; afterwards (the user's too) gets a stack of this size.
(defparameter *task-stack-bytes* (* 4 1024 1024))
(defun ensure-task-stack-size ()
  (let ((v (sb-alien:extern-alien "thread_control_stack_size" (sb-alien:unsigned 32))))
    (when (< v *task-stack-bytes*)
      (setf (sb-alien:extern-alien "thread_control_stack_size" (sb-alien:unsigned 32)) *task-stack-bytes*))))

(defun cache-writable-p ()
  (ignore-errors (ensure-directories-exist *cache*) (sb-posix:access (string-right-trim "/" *cache*) sb-posix:w-ok) t))

(defun release-state ()
  "Give back what the kernel held, unless one of its tasks still runs. Safe to call any number of times, from several threads: its last
   task does (count-task-ended), and who closes its machine."
  (sb-thread:with-mutex (*release-lock*)
    (when (zerop *busy-workers*)
      (unless (eq *made-in* *areas-process*)
        ;; It came with a saved core: what lies at these addresses, and what has these numbers, is something else's now
        (setf *disks* (vector) *mem-mapped* nil)
        (forget-memory)
        (forget-direct-areas-of-state))
      ;; Each whatever the others do: on the last task's thread nobody would handle an error
      (try-to-stop "the JIT" #'stop-jit)
      ;; Left halfway (with-timeout), the reservation would be lost, or a disk's number closed again when it is another file's
      (sb-sys:without-interrupts
        (try-to-stop "the disks" #'close-disks)
        (try-to-stop "the translator" #'release-direct)
        (try-to-stop "the memory" #'release-memory))
      ;; Its user may keep the machine for long
      (setf *initrd* nil *console* (make-broadcast-stream))
      (do-cpus (setf cl-linux.kernel::**types** (make-array 0 :element-type '(unsigned-byte 32)) cl-linux.kernel::**table** (vector)))
      (clrhash *files*)
      (let ((state (current-state)))
        (sb-thread:with-mutex (*kernels-lock*) (setf *kernels* (remove state *kernels*)))))))

(defun same-kernel-p (wasm-path)
  "Whether the kernel loaded is the one in this file."
  (and *m* (or (equal *m-path* wasm-path) (string= (kernel-digest wasm-path) (module-digest)))))

(defun use-kernel (wasm-path cache-dir)
  "Have the kernel at wasm-path loaded, and compiled functions kept in cache-dir. There is one set of functions: while kernels run, it has
   to be theirs, and stays in the cache it is in. With *machine-lock* held where there are machines."
  (let ((same (same-kernel-p wasm-path)))
    (unless (and same (running-kernels))
      (when (kernel-busy-p)
        (error "the kernel ~a cannot be used while a machine runs with another one, ~a" wasm-path *m-path*))
      (unless same (load-module wasm-path))
      (setf *cache* cache-dir
            ;; A program that has its kernel in it also runs where it can write nothing
            *cache-closed* (and *built-in-kernel* (not (cache-writable-p))))
      (unless *cache-closed*
        (ensure-directories-exist *cache*)
        (load-first-functions)))))

(defun ready-state ()
  "Make the kernel in use ready to start, in the present state: a new one, whose disks, network and sizes are set. Returns its command line."
  (when *result* (error "this state is of a kernel that has ended"))
  (check-jit)
  (setf *start-time* (get-internal-real-time))
  (ensure-task-stack-size)
  (init-memory)
  (init-globals)
  (init-table)
  (start-jit)
  (init-imports)
  (run-start-function)
  (init-devices)
  (start-direct)
  (let ((cmdline (concatenate 'string (map 'string #'code-char (custom-bytes "unkernel.cmdline")) *cmdline-extra*)))
    (setf *args* (list (sb-ext:string-to-octets (format nil "vmlinux~c" (code-char 0)))
                       (sb-ext:string-to-octets (format nil "~a~c" cmdline (code-char 0)))))
    (setf *initrd* (custom-bytes "unkernel.initrd"))
    cmdline))

(defun instantiate (wasm-path cache-dir)
  "For programs that run a kernel without a machine: use-kernel and ready-state."
  (use-kernel wasm-path cache-dir)
  (ready-state))

(defun memory-limits ()
  "Of the module's memory, its own or imported."
  (or (first (module-memories *m*))
      (let ((i (find :memory (module-imports *m*) :key #'import-kind))) (and i (import-desc i)))))

(defun initial-memory-bytes ()
  "The module's initial memory size (the minimum that holds the kernel image)."
  (* 65536 (limits-min (memory-limits))))

(defun start-first-task (function)
  (let ((state (current-state)))
    (sb-thread:with-mutex (*kernels-lock*) (pushnew state *kernels*)))
  (spawn-task (make-task :id 0) (lambda () (funcall (fdefinition (func-name function))) (error "the kernel's first task returned"))))

(defun start-machine (&optional resume)
  "Start running _start as the kernel's first task and return immediately. Completion is visible via *done* / *result*.
   resume: the memory is a saved kernel's (place-snapshot), which goes on at kw_resume."
  (start-first-task (export-index (if resume "kw_resume" "_start") :func)))

(defun stop-machine ()
  "Stop the kernel. vsock connections are closed, and waiting host-side threads return :closed."
  (finish-kernel (list :stopped))
  ;; Again: who ended it may have been interrupted before the tasks were told, and they have to end
  (stop-cpus)
  (wake-atomic-waiters)
  (retire-tasks)
  (sb-thread:signal-semaphore *wake*))

(defun boot (&key (timeout nil))
  "Run _start as the kernel's first task and wait until it finishes."
  (start-first-task (export-index "_start" :func))
  (if timeout
      (wait-semaphore *done* timeout)
      (sb-thread:wait-on-semaphore *done*))
  *result*)
;;; ---- Observation ----

(defun frame-names (thread n)
  "Interrupt thread and return the names of its top n frames."
  (let ((out nil) (done (sb-thread:make-semaphore)))
    (handler-case
        (sb-thread:interrupt-thread
         thread
         (lambda ()
           (let ((k 0))
             (sb-debug:map-backtrace
              (lambda (frame)
                (let* ((name (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))
                       (s (and (symbolp name) (symbol-name name))))
                  (when (and s (> (length s) 1) (char= (char s 0) #\F) (every #'digit-char-p (subseq s 1)))
                    (when (<= (incf k) n)
                      (push (fname-of (parse-integer s :start 1)) out)))))))
           (sb-thread:signal-semaphore done)))
      (error () (sb-thread:signal-semaphore done)))
    (sb-thread:wait-on-semaphore done :timeout 5)
    (nreverse out)))

(defun start-monitor (interval)
  (let ((state (current-state)))
    (sb-thread:make-thread (lambda () (with-state (state) (monitor interval))) :name "monitor")))

(defun switches () "How often the kernel's processors switched tasks" (loop for cpu in *cpus* sum (cpu-switches cpu)))

(defun monitor (interval)
  "What runs, and the times, are the first processor's."
  (loop
    (sleep interval)
    (when *result* (return))
    (let ((r *running*))
      (format *error-output* "~&[monitor] switches=~d handoff=~,3fs loaded=~d slept=~,1fs calls=~a~%  running ~x: ~{~a~^ < ~}~%"
              (switches) (/ *handoff-total* (float internal-time-units-per-second)) (hash-table-count *compiled*) *slept*
              (let (l) (maphash (lambda (k v) (when (plusp (car v)) (push (cons k (car v)) l))) *counts*)
                (sort l #'> :key #'cdr))
              (and r (task-id r))
              (and r (task-thread r) (frame-names (task-thread r) 12)))
      (finish-output *error-output*))))
