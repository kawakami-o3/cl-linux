;;;; What :jit :direct keeps of one machine: what a64.lisp (the translator), verify.lisp and direct.lisp work on. A struct for each
;;;; machine that runs so, about 1 MB of heap and the two areas that translated code uses.
;;;;
;;;; Unlike what the host keeps (kernel-state.lisp) it is not read through *k*, but through a variable of its own, *d*: the kernel's
;;;; functions that are replaced (direct-hooks) bind it once for each call, and all that they call finds it there. Nothing but
;;;; them, the machine's start and end, and those who ask for its counts has it.
(in-package :cl-linux)

(defconstant +max-block+ 64 "Instructions in a block, at most")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *direct-stat-names*
    '(:native :kwemu :kwemu-calls :blocks :refused :lookups :misses :flushes :dropped :resets)))

(deftype word () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype index () '(unsigned-byte 40))
(deftype code-word () '(integer 0 #.(ash 1 40))) ; which word of the code area, or of a block

(defmacro define-direct-state (&rest slots)
  "Each slot is (**name** initial-value type). **name** reads and writes the slot of the state in %d. It is no variable: let does
   not bind it."
  (flet ((bare (name) (string-trim "*" (symbol-name name))))
    `(progn
       (defstruct (direct-state (:conc-name ds-) (:copier nil) (:predicate nil))
         ,@(loop for (name init type) in slots collect `(,(intern (bare name)) ,init :type ,type)))
       (defparameter *direct-state-names* ',(mapcar #'first slots) "The names define-direct-state made.")
       ,@(loop for (name) in slots collect `(define-symbol-macro ,name (,(intern (format nil "DS-~a" (bare name))) %d))))))

(define-direct-state
  ;; The two areas (take-direct-areas), and what is where in them
  (**st** (sb-sys:int-sap +nowhere+) sb-sys:system-area-pointer) ; the state translated code runs on (x25)
  (**code** (sb-sys:int-sap +nowhere+) sb-sys:system-area-pointer) ; the code area
  (**areas** nil list)                  ; both, as they go back (release-direct)
  (**code-bytes** 0 index)              ; the size of the code area
  (**code-pos** 0 code-word)            ; the first free word
  (**stubs-end** 0 code-word)
  (**entry** 0 u64)                    ; the host address of emit-entry's code
  (**link-near** 0 u64)                ; host addresses of what a link's slot holds at first, to its own page or another
  (**link-far** 0 u64)
  (**stub-exit** 0 code-word)           ; words of the code area
  (**stub-dispatch** 0 code-word)
  (**stub-fp-load** 0 code-word)
  (**nlinks** 0 fixnum)                 ; slots taken by the blocks before the one being translated
  ;; The guest's memory and code
  (**ram** 0 index)
  (**flushes** 0 fixnum)                ; counts the kernel's TLB flushes
  (**pages** (vector) simple-vector)    ; guest page -> its code-page or nil
  (**npages** 0 fixnum)                 ; those that are not nil
  (**entries** (make-array 8192 :element-type '(unsigned-byte 8)) (simple-array (unsigned-byte 8) (8192))) ; cold entries, by a hash of the pc
  (**cached** (make-array 65536 :element-type 'bit) (simple-array bit (65536))) ; virtual pages (hashed) in the jump cache
  (**fetch-vpn** (make-array 1024 :element-type 'fixnum) (simple-array fixnum (1024))) ; walks for code, since the last flush
  (**fetch-lin** (make-array 1024 :element-type 'fixnum) (simple-array fixnum (1024)))
  (**fetch-flushes** (make-array 1024 :element-type 'fixnum :initial-element -1) (simple-array fixnum (1024)))
  (**filled** (make-array 128 :element-type 'fixnum) (simple-array fixnum (128))) ; TLB sets filled since the last flush of all
  (**nfilled** 129 fixnum)              ; 129: more than there is room for
  ;; What is known of kwemu and the host (*kwemu-places*, host-isa)
  (**abi** 0 (unsigned-byte 32))        ; the version of kwemu's interface
  (**monitor** nil t)                   ; whether +misc-resv+ is known: else exclusives are kwemu's
  (**resv-off** 0 index)                ; the exclusive monitor's address in struct kw_cpu, and its size
  (**resv-size-off** 0 index)
  (**isa-off** nil (or null index))     ; where struct kw_cpu says which optional instructions kwemu runs, or nil
  (**host-isa** 0 (unsigned-byte 16))   ; those the host has, of the ones that are translated
  (**isa** 0 (unsigned-byte 16))        ; those that are translated now
  ;; Counts, and the last block that verify-block refused: (pc word reason)
  (**stats** (make-array #.(length *direct-stat-names*) :element-type 'u64) (simple-array u64 (#.(length *direct-stat-names*))))
  (**refused** nil list)
  ;; The code being made. One block at a time: the machine's kernel tasks run one at a time
  (**w** (make-array 8192 :element-type 'word) (simple-array word (8192)))
  (**w32** (make-array 8192 :element-type '(unsigned-byte 32)) (simple-array (unsigned-byte 32) (8192))) ; **w** as it goes to the code area
  (**pos** 0 code-word)                 ; the next word's index in **w**
  (**at** 0 code-word)                  ; the word of the code area **w** will be copied to
  (**block-pc** 0 u64)
  (**k** 0 fixnum)                      ; the instruction being translated
  (**n** 0 fixnum)                      ; the block's instructions, once they are known
  (**cold** '() list)                   ; (branch . function): code after the body, and the branch to it
  (**starts** (make-array +max-block+ :initial-element 0) (simple-vector #.+max-block+)) ; the word each instruction starts at
  (**links** '() list)                  ; the pcs the block's links go to, the last one first
  ;; Its check, by word of the block. Kept from one to the next, as **w** is: made anew for each they would bring the collector on
  (**next** (make-array 8192 :element-type 'fixnum) (simple-array fixnum (8192))) ; where it goes: on, or -1
  (**other** (make-array 8192 :element-type 'fixnum) (simple-array fixnum (8192))) ; and by a branch, or -1
  (**values-at** (make-array 65536 :element-type 'fixnum) (simple-array fixnum (65536))) ; what t0 to t3 hold before it, and the constants
  (**fp-at** (make-array 8192 :initial-element nil) (simple-vector 8192)) ; :own, the host's own FPCR is there; :guest, the guest's
  ;; The most of the charge that was given back; -1: straight from the test of the charge; -2: no path came there yet
  (**given-at** (make-array 8192 :element-type 'fixnum) (simple-array fixnum (8192)))
  (**order** (make-array 8192 :element-type 'fixnum) (simple-array fixnum (8192))) ; the words that are reached, each before those it goes to
  (**come-to** (make-array 8192 :element-type 'bit) (simple-array bit (8192)))
  (**done** (make-array 8192 :element-type 'bit) (simple-array bit (8192))))

(defmethod print-object ((d direct-state) stream) (print-unreadable-object (d stream :type t :identity t)))

(declaim (type direct-state *d*))
;; Nobody's: its areas are nowhere, so that what uses them without a machine's faults
(defvar *d* (make-direct-state))
(declaim (sb-ext:always-bound *d*))

(defun nobodys-direct-state-untouched-p ()
  "Whether nobody has set anything of the state that is nobody's (kernel-state.lisp has the same for its own): for the tests."
  (let ((d (sb-ext:symbol-global-value '*d*)) (new (make-direct-state)))
    (loop for name in *direct-state-names*
          for read = (fdefinition (find-symbol (format nil "DS-~a" (string-trim "*" (symbol-name name))) :cl-linux))
          always (flet ((value (d) (let ((v (funcall read d))) (if (sb-sys:system-area-pointer-p v) (sb-sys:sap-int v) v))))
                   (equalp (value d) (value new))))))

;;; Where the state is: in defun/d a local variable, for reading *d* takes several instructions each time; else *d* itself
(define-symbol-macro %d *d*)
(defmacro defun/d (name parameters &body body)
  "defun for a function that uses the state in *d* more than once"
  (multiple-value-bind (forms declarations documentation) (sb-int:parse-body body t)
    `(defun ,name ,parameters
       ,@(when documentation (list documentation))
       ,@declarations
       (let ((%d *d*)) ,@forms))))
