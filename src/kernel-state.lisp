;;;; What the host keeps of a running kernel: a struct for each kernel, so that nothing of one can reach another.
;;;; It goes on where the part that the translated functions read ends (cl-linux.kernel::k, state.lisp), and is the value of
;;;; cl-linux.kernel::*k*.
;;;;
;;;; Who sees which state:
;;;; - A kernel's threads have their own kernel's: worker-loop binds *k* for every task. So have a machine's start and end.
;;;; - Nobody else has one. *k* is then a state whose slots are not set: reading them is an error. No thread takes over the state
;;;;   of its maker, or a function that asks for the wrong machine's would find it, and nobody would notice.
;;;; - What other threads call takes the state from what it is given (a machine, a network, a session) and says so: with-state.
(in-package :cl-linux)

(defmacro define-kernel-state (&rest slots)
  "Each slot is (*name* initial-value documentation). *name* reads and writes the slot of the state seen now. It is no variable:
   let does not bind it (it would hide it in its body alone, and no warning tells); see with-state."
  (let ((names (loop for (name) in slots collect (intern (string-trim "*" (symbol-name name))))))
    `(progn
       (defstruct (kernel-state (:include cl-linux.kernel::k) (:conc-name ks-) (:copier nil) (:predicate nil)
                                (:constructor new-kernel-state ())
                                ;; Without a value: the slots stay unset
                                (:constructor make-unset-state (&aux ,@names)))
         ,@(loop for name in names for (nil init) in slots collect (list name init)))
       ,@(loop for name in names for (var nil documentation) in slots
               collect `(define-symbol-macro ,var (,(intern (format nil "KS-~a" name)) (current-state)))
               when documentation collect `(setf (documentation ',var 'variable) ,documentation))
       (defparameter *state-names* ',(mapcar #'first slots) "The names define-kernel-state made."))))

(defmacro current-state () '(the kernel-state cl-linux.kernel::*k*))

(defvar *areas-process* (list nil) "Of the areas mapped by this process; a core saved from it holds their addresses, not them")
(defun forget-areas () (setf *areas-process* (list nil)))
;; When the core starts, not when it is saved: saving can fail, and this process goes on with its areas
(pushnew 'forget-areas sb-ext:*init-hooks*)

;;; What the kernels of this process share, besides the translated functions: who runs, and what the ended ones left to the next
(defvar *kernels* '() "The states of the kernels that were started and have not given back all they held")
(defvar *kernels-lock* (sb-thread:make-mutex :name "kernels")
  "For *kernels*, *spare-memory* and *spare-direct-areas*. Held briefly, and no other lock is taken under it")
;; Those of a saved core do not run in this process
(defun forget-kernels () (setf *kernels* '()))
(pushnew 'forget-kernels sb-ext:*init-hooks*)

(define-kernel-state
  (*made-in* *areas-process* "The process whose addresses and open files are in it (release-state)")
  ;; Its start
  (*ram-bytes* (* 256 1024 1024) "The size of the guest's memory")
  (*mem-mapped* nil "The reservation that the guest's memory lies in (init-memory), until release-state")
  (*cmdline-extra* "" "Extra text appended to the kernel command line (e.g. kw.aslr=1 for go-linux's RandomizeAddresses)")
  (*args* nil) (*initrd* nil)
  (*files* (make-hash-table) "What the kernel has opened: fd -> (octets . position)")
  (*start-time* (get-internal-real-time) "Where the kernel's monotonic clock begins")
  ;; Its end
  (*result* nil "How the kernel ended, nil before that (finish-kernel)")
  (*done* (sb-thread:make-semaphore) "Signaled when it has ended")
  (*panic-text* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (*stop-marker* nil "Stop the kernel when this string appears in the console output (for measurements)")
  ;; The console
  (*console* *standard-output*)
  (*input* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) "Typed and not yet read")
  (*input-lock* (sb-thread:make-mutex))
  ;; Interrupts and the idle wait
  (*wake* (sb-thread:make-semaphore) "Ends the idle wait")
  (*pending-irqs* 0)
  (*irq-lock* (sb-thread:make-mutex :name "irqs"))
  (*irq-word* 0 "Address of the wasm_host_irqs word")
  ;; Threads that wait for a word of the guest's memory (atomic-wait), the oldest first
  (*atomic-waiters* '())
  (*atomic-lock* (sb-thread:make-mutex :name "atomic waits") "For *atomic-waiters*")
  ;; Devices
  (*disks* (vector) "In the order of the guest's /dev/wda, /dev/wdb, ...")
  (*net* nil "The machine's network (net.lisp), nil if it has none. Set before instantiate")
  (*vsock* nil "Host side of vsock (vsock.lisp). Created by instantiate")
  (*to-guest* nil "vsock packets for the guest that the kernel has not taken yet (oldest first)")
  (*to-guest-tail* nil)
  (*to-guest-lock* (sb-thread:make-mutex :name "vsock to guest"))
  ;; Tasks
  (*parked* (make-hash-table :synchronized t) "Tasks waiting to be switched to")
  (*from* 0 "The task that most recently gave up the CPU")
  (*running* nil "The task currently holding the CPU")
  (*busy-workers* 0 "Number of threads running a task (nothing of the kernel's is given back before it is 0)")
  (*workers-idle* (sb-thread:make-waitqueue :name "workers idle") "Signaled when *busy-workers* reaches 0")
  (*release-lock* (sb-thread:make-mutex :name "release") "Held while what the kernel held is given back (release-state)")
  ;; Its programs, and a snapshot asked for
  (*sessions* nil "Running sessions (session.lisp)")
  (*sessions-lock* (sb-thread:make-mutex :name "sessions"))
  (*snapshot-request* nil "The snap-request the kernel is asked for")
  (*snapshot-lock* (sb-thread:make-mutex :name "snapshots") "Held by the one who asks: one at a time")
  ;; What runs the guest's code, if not the kernel's interpreter alone (new-machine's :jit)
  (*jit* nil "Whether kwemu is offered a JIT (jit.lisp)")
  (*jit-open* nil "Whether modules are taken, and what was compiled goes into the table: from start-jit to stop-jit")
  (*jit-slots* (make-hash-table) "Slot of the table -> jit-slot")
  (*jit-stats* (list :requests 0 :compiled 0 :memo-hits 0 :disk-hits 0 :installed 0 :stale 0 :refused 0
                     :queue-full 0 :frees 0 :compile-seconds 0.0))
  (*direct* nil "For :direct: true; its state (direct-state.lisp) once it is started; its counts once the machine has ended")
  ;; For observation
  (*counts* (make-hash-table :test 'equal) "How often the kernel called each of the host's functions")
  (*slept* 0d0 "Seconds in the idle wait")
  (*switches* 0)
  (*handoff-at* 0 "Time the last handoff woke the other task (internal-real-time)")
  (*handoff-total* 0 "Total time from waking the other task until it starts running (internal-real-time units)"))

(defconstant +nowhere+ (ash 1 55)
  "Where the memory of a state without one lies: no address of a process, with or without a guest's address added, on arm64 or
   x86-64 (0 would not do: SBCL has areas of its own below 4 GiB on Linux).")

(defun make-nobodys-state () (let ((k (make-unset-state))) (setf (cl-linux.kernel::k-base k) +nowhere+) k))
(defvar *nobodys-state* (make-nobodys-state) "The state of the threads that have none")
(setf cl-linux.kernel::*k* *nobodys-state*)

(defmethod print-object ((k kernel-state) stream)
  ;; Briefly: what it holds (a network, sessions, tasks) leads back to it
  (print-unreadable-object (k stream :type t :identity t) (when (eq k *nobodys-state*) (write-string "of nobody" stream))))

(defun nobodys-state-untouched-p ()
  "Whether nobody has set anything in the state that is nobody's. Reading there is an error, but writing is not: for the tests."
  (let ((k *nobodys-state*))
    (flet ((unset-p (name)
             (handler-case (progn (funcall (find-symbol (format nil "KS-~a" (string-trim "*" (symbol-name name))) :cl-linux) k) nil)
               (error () t))))
      (and (every #'unset-p *state-names*)
           (= +nowhere+ (cl-linux.kernel::k-base k))
           (null (cl-linux.kernel::k-stop k)) (every #'null (cl-linux.kernel::k-imports k))
           (equal '(0 0 0 0) (list (length (cl-linux.kernel::k-table k)) (length (cl-linux.kernel::k-types k)) (cl-linux.kernel::k-mem-pages k) (cl-linux.kernel::k-max-pages k)))
           (every #'zerop (let ((cl-linux.kernel::*k* k)) (cl-linux.kernel::kernel-globals)))))))

(defmacro with-state ((state) &body body)
  "Run body with the names of define-kernel-state being those of state. Threads made in it do not have it."
  `(let ((cl-linux.kernel::*k* (the kernel-state ,state))) ,@body))

(defun use-new-state ()
  "For programs that run a kernel, or a part of the host, without a machine (scripts, tests): a new state for all threads."
  (setf cl-linux.kernel::*k* (new-kernel-state)))
