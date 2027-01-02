;;;; Tests of :jit :direct (src/a64.lisp, src/verify.lisp, src/direct.lisp) against kwemu, the kernel's own interpreter: random
;;;; instructions run by both from the same registers and memory must leave the same registers, memory and event.
;;;; No kernel is booted: only its memory is set up, and its kw_run and flushes are called.
;;;;   UNKERNEL_WASM=... sbcl --non-interactive --load scripts/load.lisp --load tests/direct-test.lisp
;;;; DIRECT_TEST_CASES: how many random cases (20000); DIRECT_TEST_SEED: a number, for others than the usual ones.
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (unless ok (incf *fails*))
  (format t "~&~:[FAIL~;ok  ~] ~a~%" ok name)
  (finish-output))
(defun env-number (name default)
  (let ((v (sb-posix:getenv name))) (if (and v (string/= v "")) (parse-integer v) default)))

#-arm64
(progn (format t "~&skip: :jit :direct is for arm64~%") (sb-ext:exit :code 0 :abort t))

(use-new-state)
(setf *ram-bytes* (* 128 1024 1024) *jit* nil)
(defun release-old () (when (typep *direct* 'direct-state) (release-direct)))
(defun start-anew ()
  "Another machine with it, whose state is what this file's functions work on: the machine's own functions bind it themselves."
  (release-old)
  (setf *direct* t)
  (start-direct)
  (setf *d* *direct*))
(flet ((booted (direct)
         (setf *direct* direct)
         (instantiate (default-wasm) (default-cache (default-wasm)))
         (let ((memory (make-array (ash *ram-bytes* -3) :element-type '(unsigned-byte 64))))
           (sb-sys:with-pinned-objects (memory)
             (sb-kernel:system-area-ub8-copy cl-linux.kernel::**mem** 0 (sb-sys:vector-sap memory) 0 *ram-bytes*))
           (list memory (cl-linux.kernel::kernel-globals)))))
  (let ((without (booted nil)) (with (booted t)))
    (setf *d* *direct*)
    (check "starting it changes nothing of the guest's" (equalp without with))))

;;; ---- The guest: page tables, code, data, in memory the kernel's image leaves free ----

(defconstant +tables+ (* 64 1024 1024))
(defconstant +code-lin+ (+ +tables+ #x10000))    ; four pages
(defconstant +data-lin+ (+ +tables+ #x20000))    ; eight pages
(defconstant +regs+ (+ +tables+ #x30000))
(defconstant +irq+ (+ +tables+ #x31000))
(defconstant +code-va+ #x400000)
(defconstant +data-va+ #x7f0000000)
(defconstant +rwx+ #b11011111)
(defconstant +rw+ #b11010111)
(defconstant +ro+ #b11010011)
(defconstant +rx+ #b11011011)

(defun kernel-function (name)
  (fdefinition (func-name (loop for i being the hash-keys of *names* using (hash-value v) when (string= v name) return i))))
(defconstant +cpu-all+ (* 9 1024 1024) "KW_CPU_SIZE: struct kw_cpu with what is kwemu's own")
(defparameter *own-cpu* (cdr (assoc (module-digest) '(("6e46b60e8f7012786c4c6af92385f59c" 1856920 1856912 1856944)) :test #'equal))
  "Of a kernel whose boot finds room for struct kw_cpu (since Linux 7.4): its variables for where that is (wasm_kw_cpu) and for how
   large (kw_cpu_size), and the one that flush_tlb_mm compares the mm with, whose page table kwemu has")
(defvar *cpu* (* 32 1024 1024))
(defun kw-set-pgd (pgd)
  (if *own-cpu* (funcall (kernel-function "kw_set_pgd") *cpu* pgd) (funcall (kernel-function "kw_set_pgd") pgd)))
(defun set-pgd () (kw-set-pgd +tables+))
(defun flush-page (va) (funcall (kernel-function "kw_flush_tlb_range") *cpu* va (+ va 4096)))
;; The kernel's stack, and what its boot does for kwemu
(setf (cl-linux.kernel::global-at 0) (- +tables+ 4096))
(when *own-cpu*
  (destructuring-bind (at size mm) *own-cpu* (declare (ignore mm)) (setf (m64 at) *cpu* (m64 size) +cpu-all+)))
(funcall (kernel-function "kw_cpu_setup"))
(unless *own-cpu*                       ; kw_set_pgd says where it is
  (kw-set-pgd #x123456789abcd000)
  (setf *cpu* (- (loop for a from 0 below +tables+ by 8 when (= (m64 a) #x123456789abcd000) return a) 8)))

(defvar *next-table* (+ +tables+ 4096))
(defun map-page (va lin flags)
  "Map a page (flags 0: unmap it), with no flush."
  (let ((table +tables+))
    (loop for shift in '(39 30 21)
          do (let ((a (+ table (* 8 (ldb (byte 9 shift) va)))))
               (when (zerop (m64 a)) (setf (m64 a) (logior 1 (ash (shiftf *next-table* (+ *next-table* 4096)) -2))))
               (setf table (ash (ash (m64 a) -10) 12))))
    (setf (m64 (+ table (* 8 (ldb (byte 9 12) va)))) (if (zerop flags) 0 (logior flags (ash (ash lin -12) 10))))))
(defun reset-maps ()
  (dotimes (i 4) (map-page (+ +code-va+ (* i 4096)) (+ +code-lin+ (* i 4096)) +rx+))
  ;; Data: five pages read and written, one only read, one unmapped, one more
  (dotimes (i 8) (map-page (+ +data-va+ (* i 4096)) (+ +data-lin+ (* i 4096)) (case i (5 +ro+) (6 0) (t +rw+)))))

;;; Where kwemu keeps the exclusive monitor and what instructions it runs (*kwemu-places*)
(defun words-equal (start end step value among)
  "The offsets from start of the words of step (4 or 8) bytes that are value: of those among, or of all (:any)."
  (declare (type index start end) (type (member 4 8) step) (type u64 value) (optimize speed))
  (flet ((found (a) (declare (type index a)) (= value (if (= step 8) (r64 a) (r32 a)))))
    (if (eq among :any)
        (loop for a of-type index from start to (- end step) by step when (found a) collect (- a start))
        (remove-if-not (lambda (off) (declare (type index off)) (found (the index (+ start off)))) (the list among)))))

(defun find-monitor (cpu end regs code va data run)
  "Find where kwemu keeps the exclusive monitor, in the part of struct kw_cpu that is its own: run a few exclusives of
   different addresses and sizes there, and look for the words that follow them. The two places, if each was found, in one place
   only, and is all that an exclusive store goes by (with several CPUs it also goes by the value that was loaded)."
  (declare (type function run))
  (let ((addresses :any) (sizes :any))
    ;; LDXRB, LDXR W, LDXP X, LDXRH, LDXR X of x1, then CLREX
    (loop for (word size) in '((#x085f7c20 1) (#x885f7c20 4) (#xc87f0820 16) (#x485f7c20 2) (#xc85f7c20 8) (#xd5033f5f nil))
          for i from 0
          for address = (+ va 4096 (* 48 i))
          do (setf (r32 (+ code (* 4 i))) word
                   (r64 (+ regs 8)) address)
             (unless (= (funcall run (* 4 i)) +ev-budget+) (return-from find-monitor nil))
             (setf addresses (words-equal cpu end 8 (if size address +no-tag+) addresses))
             (when size (setf sizes (words-equal cpu end 4 size sizes))))
    (when (and (= (length addresses) (length sizes) 1) (>= (first addresses) +cpu-size+) (>= (first sizes) +cpu-size+)
               ;; LDXR X0, [X1]; the kernel changes it; STXR W2, X3, [X1]
               (progn
                 (setf (r64 (+ regs 8)) (+ va 4096) (r64 (+ regs 16)) 1
                       (r32 (+ code 256)) #xc85f7c20 (r32 (+ code 260)) #xc8027c23)
                 (loop for at in '(256 260) always (= (funcall run at) +ev-budget+) do (incf (r64 data))))
               (= 0 (r64 (+ regs 16))))
      (list (first addresses) (first sizes)))))

(defun find-isa (cpu end regs code va run)
  "Where in struct kw_cpu kwemu keeps which optional instructions it runs (kw_set_isa), or nil: the one word whose bits
   turn each of them off. Before anything else ran: kwemu's working words are still 0."
  (declare (type function run) (type index cpu end regs code) (type u64 va))
  (let ((at 1024) (candidates (loop with some = (logior (ash 1 +isa-aes+) (ash 1 +isa-sha1+) (ash 1 +isa-sha2+))
                                    for a of-type index from (+ cpu +cpu-size+) to (- end 8) by 8
                                    for v = (r64 a) when (and (< v 65536) (= (logand v some) some)) collect a)))
    (flet ((runs-p (word)
             ;; Another place and another register each time, should kwemu remember what it made of a word
             (when (>= at 4096) (return-from find-isa nil))
             (setf (r32 (+ code at)) (logior word (logand (ash at -2) 31))
                   (r64 (+ regs 8)) (+ va 4096))
             (let ((event (funcall run at)))
               (incf at 4)
               (cond ((= event +ev-budget+) t) ((= event +ev-illegal+) nil) (t (return-from find-isa nil))))))
      (flet ((off-p (a bit word)
               (let ((old (r64 a)))
                 (setf (r64 a) (logandc2 old (ash 1 bit)))
                 (unwind-protect (not (runs-p word)) (setf (r64 a) old)))))
        (let ((aes (second (first *isa-words*))))
          (when (and (<= (length candidates) 64) (runs-p aes))
            (let ((found (remove-if-not (lambda (a) (off-p a +isa-aes+ aes)) candidates)))
              (when (and found (null (rest found))
                         (loop for (bit word) in *isa-words*
                               always (and (off-p (first found) bit word) (eq (logbitp bit (r64 (first found))) (runs-p word)))))
                (- (first found) cpu)))))))))

(setf (m64 *cpu*) 0 (m64 (+ *cpu* 16)) 0)
(let* ((va #x2345678aa000) (code (+ +tables+ #x40000)) (data (+ code 4096)))
  (map-page va code +rx+)
  (map-page (+ va 4096) data +rw+)
  (set-pgd)
  (flet ((run-at (at)
           (setf (m64 (+ +regs+ +regs-pc+)) (+ va at) (m64 (+ *cpu* +cpu-budget+)) 1)
           (ldb (byte 32 0) (funcall **kwemu** *cpu* +regs+))))
    (let* ((end (min *ram-bytes* (+ *cpu* +cpu-all+))) (isa (find-isa *cpu* end +regs+ code va #'run-at))
           (found (append (find-monitor *cpu* end +regs+ code va data #'run-at) (list isa))))
      (check (format nil "kwemu's places are where the table says:~{ ~a~}" found)
             (and (= 3 (length found)) (equal found (cdr (assoc (module-digest) *kwemu-places* :test #'equal)))
                  **monitor** (equal found (list **resv-off** **resv-size-off** **isa-off**)))))))
(reset-maps)
(set-pgd)

(defun reg (g) (m64 (+ +regs+ (* 8 g))))
(defun (setf reg) (v g) (setf (m64 (+ +regs+ (* 8 g))) v))
(defun pc () (m64 (+ +regs+ 256)))
(defun (setf pc) (v) (setf (m64 (+ +regs+ 256)) v))
(defun code (at &rest words) (loop for w in words for a from (+ +code-lin+ at) by 4 do (setf (m32 a) w)))
(defun hot () "The next block is translated at once." (fill **entries** (1- +threshold+)))
(defun run (fn budget)
  (setf (m64 (+ *cpu* 24)) budget)
  ;; Kernel tasks run so too
  (ldb (byte 32 0) (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
                     (funcall fn *cpu* +regs+))))
(defun direct (&optional (budget 1000)) (hot) (run #'direct-run budget))

;;; ---- Random instructions ----

(defvar *random* (sb-ext:seed-random-state (env-number "DIRECT_TEST_SEED" 1)))
(defun rnd (n) (random n *random*))
(defun pick (list) (nth (rnd (length list)) list))

(defparameter *forms*
  ;; (mask value name): the bits outside the mask are random. Broad ones take in what has no translation and what
  ;; is no instruction; narrow ones make sure of what is rare among those.
  '((#x1c000000 #x10000000 dp-immediate) (#x0e000000 #x0a000000 dp-register) (#x0e000000 #x0e000000 simd-fp)
    (#x1f800000 #x12000000 logical-immediate) (#x7f800000 #x13000000 bitfield) (#x1f800000 #x12800000 move-wide)
    (#x7fa00000 #x13800000 extract) (#x1f000000 #x0b000000 add-register) (#x1f000000 #x0a000000 logical-register)
    (#x1fe00c00 #x1a400000 conditional-compare) (#x3fe00800 #x1a800000 conditional-select)
    (#x7fe0c000 #x1ac00000 two-sources) (#x7fffe000 #x5ac00000 one-source) (#x7f000000 #x1b000000 three-sources)
    (#x3b000000 #x39000000 load-store-unsigned) (#x3b200000 #x38000000 load-store-9) (#x3b200c00 #x38200800 load-store-register)
    (#x3a000000 #x28000000 load-store-pair) (#x3f000000 #x08000000 exclusive) (#xbf000000 #x0c000000 structures) (#xbf000000 #x0d000000 elements)
    (#xbfbf0000 #x0c000000 structures-at) (#xbf9f0000 #x0d000000 elements-at)
    (#x3f200c00 #x38200000 atomic) (#x3fa07c00 #x08a07c00 compare-and-swap)
    (#x3b000000 #x18000000 load-literal) (#x9f20fc00 #x0e201c00 simd-logical) (#xbfe0fc00 #x0e000c00 dup)
    (#x9f200400 #x0e200400 simd-three-same) (#xdf200400 #x5e200400 simd-scalar-three-same)
    (#x9f3e0c00 #x0e200800 simd-two-misc) (#xdf3e0c00 #x5e200800 simd-scalar-two-misc)
    (#x9f3e0c00 #x0e300800 simd-across) (#xdf3e0c00 #x5e300800 simd-pair) (#x9f200c00 #x0e200000 simd-three-different)
    (#x9f800400 #x0f000400 simd-shift) (#xdf800400 #x5f000400 simd-scalar-shift)
    (#x9f000400 #x0f000000 simd-by-element) (#xdf000400 #x5f000000 simd-scalar-by-element)
    (#x9fe08400 #x0e000400 simd-copy) (#xffe0fc00 #x5e000400 simd-scalar-copy) (#xbfe0ec00 #x0e002c00 smov-umov)
    (#xffe0fc00 #x4e001c00 ins-general) (#xbfe08c00 #x0e000000 table) (#xbf208c00 #x0e000800 permute)
    (#xbfe08400 #x2e000000 extract-bytes) (#xff20fc00 #x7e202c00 uqsub)
    (#xffffcc00 #x4e284800 aes) (#xffe08c00 #x5e000000 sha-three) (#xffff8c00 #x5e280800 sha-two) (#xbfe0fc00 #x0ee0e000 pmull-64)
    (#xffe0f000 #xce608000 sha512-three) (#xfffffc00 #xcec08000 sha512-two) (#xffc08000 #xce000000 eor3-bcax)
    (#xffe00000 #xce800000 xar) (#xff000000 #xce000000 cryptographic) (#x7fe0e000 #x1ac04000 crc32)
    (#x9ff80400 #x0f000400 movi) (#x7f20fc00 #x1e200000 fp-general) (#xff207c00 #x1e204000 fp-one)
    (#xff200c00 #x1e200c00 fcsel) (#xff201fe0 #x1e201000 fmov-immediate)
    (#x3b204c00 #x38204800 load-store-extended) (#x3f204c00 #x38204800 load-store-extended-x)
    (#xff800000 #x1f000000 fp-three) (#xffa00c00 #x1e200800 fp-two) (#xffa07c00 #x1e204000 fp-one-sd)
    (#xffa0fc07 #x1e202000 fp-compare) (#xffa00c00 #x1e200400 fp-conditional-compare) (#x7fa0fc00 #x1e200000 fp-integer)
    (#xffffffc0 #xd53b4400 mrs-fpcr-fpsr) (#xffffffc0 #xd51b4400 msr-fpcr-fpsr)
    (#xfffefc00 #x9e660000 fmov-x-d) (#xfffefc00 #x1e260000 fmov-w-s) (#xfffefc00 #x9eae0000 fmov-x-high)
    (#xffa67c00 #x1e204000 fmov-fabs-fneg) (#xfc000000 #xf8000000 load-store-x) (#xbf800000 #x29000000 pair-offset)
    (#xffffffe0 #xd53bd040 mrs-tpidr) (#xffffffe0 #xd51bd040 msr-tpidr) (#xffffffe0 #xd53b4200 mrs-nzcv)
    (#xffffffe0 #xd51b4200 msr-nzcv) (#xffffffe0 #xd53b0020 mrs-ctr) (#xffffffe0 #xd53b00e0 mrs-dczid)
    (#x3fff7c00 #x085f7c00 load-exclusive) (#x3fe07c00 #x08007c00 store-exclusive)
    (#xbfff0000 #x887f0000 load-exclusive-pair) (#xbfe00000 #x88200000 store-exclusive-pair)
    (#x3ffffc00 #x08dffc00 load-acquire) (#x3ffffc00 #x089ffc00 store-release) (#xfffff0ff #xd503305f clrex)
    (#xfffff01f #xd503201f hint) (#xfffff01f #xd503301f barrier) (#xffffffe0 #xd50b7420 dc-zva)
    (#xffc00000 #xd5000000 system)))
(defparameter *branches* '(b bl b.cond cbz tbz br blr ret))

(defun random-insn (name k n)
  "An instruction of the form name; branches go to a place in the n instructions around the k-th."
  (let ((off (- (rnd n) k)))
    (ecase name
      (b (logior #x14000000 (ldb (byte 26 0) off)))
      (bl (logior #x94000000 (ldb (byte 26 0) off)))
      (b.cond (logior #x54000000 (ash (ldb (byte 19 0) off) 5) (rnd 16)))
      (cbz (logior #x34000000 (ash (rnd 2) 31) (ash (rnd 2) 24) (ash (ldb (byte 19 0) off) 5) (rnd 32)))
      (tbz (logior #x36000000 (ash (rnd 2) 31) (ash (rnd 2) 24) (ash (rnd 32) 19) (ash (ldb (byte 14 0) off) 5) (rnd 32)))
      (br (logior #xd61f0000 (ash (rnd 32) 5))) (blr (logior #xd63f0000 (ash (rnd 32) 5)))
      (ret (logior #xd65f0000 (ash (rnd 32) 5))))))
(defun random-word (form)
  (destructuring-bind (mask value name) form
    (declare (ignore name))
    (logior value (logandc2 (rnd (ash 1 32)) mask))))

(defun random-double ()
  "The bits of a double, one in two of a kind that arithmetic treats apart"
  (logior (ash (rnd 2) 63)
          (case (rnd 12)
            (0 0) (1 #x7ff0000000000000) (2 #x7ff8000000000000)
            (3 (logior #x7ff8000000000000 (rnd (ash 1 51)))) (4 (logior #x7ff0000000000001 (rnd (ash 1 51)))) ; NaNs
            (5 (rnd (ash 1 52)))        ; denormal
            (6 (logior (ash (+ 1023 62 (rnd 3)) 52) (* (rnd 2) (rnd (ash 1 52))))) ; near the bounds of integers
            (7 (logior (ash (+ 1023 30 (rnd 3)) 52) (rnd (ash 1 52))))
            (t (logior (ash (+ 1023 -30 (rnd 60)) 52) (rnd (ash 1 52)))))))
(defun random-single ()
  (logior (ash (rnd 2) 31)
          (case (rnd 12)
            (0 0) (1 #x7f800000) (2 #x7fc00000) (3 (logior #x7fc00000 (rnd (ash 1 22)))) (4 (logior #x7f800001 (rnd (ash 1 21))))
            (5 (rnd (ash 1 23)))
            (6 (logior (ash (+ 127 62 (rnd 3)) 23) (rnd (ash 1 23)))) (7 (logior (ash (+ 127 30 (rnd 3)) 23) (rnd (ash 1 23))))
            (t (logior (ash (+ 127 -20 (rnd 40)) 23) (rnd (ash 1 23)))))))

(defvar *aligned* nil "Whether most registers are addresses that exclusives can use")
(defun random-regs ()
  (dotimes (g 32)
    (setf (reg g)
          (case (rnd 10)
            ((0 1 2 3 4) (+ +data-va+ (rnd (* 5 4096)))) ; an address (some accesses cross pages)
            (5 (+ +data-va+ (* 8 (rnd 4096))))           ; aligned, also in the pages that fault
            (6 (rnd 64))
            (7 (+ +code-va+ (* 4 (rnd 32))))
            (8 (u64 (- (rnd 256))))
            (t (rnd (ash 1 64))))))
  (setf (m32 (+ +regs+ 264)) (ash (rnd 16) 28) (m32 (+ +regs+ 268)) (if (zerop (rnd 3)) 0 (ash (rnd 32) 22))
        (m32 (+ +regs+ 272)) (if (zerop (rnd 3)) (logand (rnd (ash 1 32)) #x0800009f) 0)
        (m64 (+ +regs+ 280)) (rnd (ash 1 64)))
  (dotimes (i 64)
    (setf (m64 (+ +regs+ 288 (* 8 i)))
          (case (rnd 3) (0 (rnd (ash 1 64))) (1 (random-double)) (t (logior (random-single) (ash (random-single) 32))))))
  (when *aligned*
    (dotimes (g 32)
      (when (< (rnd 10) 8)
        (setf (reg g) (+ +data-va+ (* 4096 (if (< (rnd 6) 5) (rnd 5) (rnd 9))) (if (zerop (rnd 4)) (- 4096 (* 16 (1+ (rnd 4)))) (* 16 (rnd 256)))
                         (if (zerop (rnd 12)) (rnd 16) 0)))))))

(defconstant +state-words+ (+ 102 (* 8 512))) ; struct kw_regs, the data pages and the exclusive monitor
(defconstant +monitor-word+ (+ 100 (* 8 512)))
(defun save (to)
  (dotimes (i 100) (setf (aref to i) (m64 (+ +regs+ (* 8 i)))))
  (dotimes (i (* 8 512)) (setf (aref to (+ 100 i)) (m64 (+ +data-lin+ (* 8 i)))))
  ;; Its size says nothing when it is closed
  (let ((address (m64 (+ *cpu* **resv-off**))))
    (setf (aref to +monitor-word+) address
          (aref to (1+ +monitor-word+)) (if (= address +no-tag+) 0 (m32 (+ *cpu* **resv-size-off**))))))
(defun restore (from)
  (dotimes (i 100) (setf (m64 (+ +regs+ (* 8 i))) (aref from i)))
  (dotimes (i (* 8 512)) (setf (m64 (+ +data-lin+ (* 8 i))) (aref from (+ 100 i)))))
(defun new-state () (make-array +state-words+ :element-type 'u64))
(defvar *before* (new-state))
(defvar *a* (new-state))
(defvar *b* (new-state))

(defun outcome (fn budget)
  "What a run answers: the event, its details and what is left of the budget; and how icount moved."
  (let ((icount (m64 (+ *cpu* 32))) (ev (run fn budget)))
    (list ev (m64 (+ *cpu* 24)) (- (m64 (+ *cpu* 32)) icount) (m32 (+ *cpu* 44)) (m64 (+ *cpu* 48)) (m64 (+ *cpu* 56)))))

(defun differences ()
  (loop for i below +state-words+
        unless (= (aref *a* i) (aref *b* i))
          collect (format nil "~a: kwemu ~x, translated ~x"
                          (cond ((< i 31) (format nil "x~d" i)) ((= i 31) "sp") ((= i 32) "pc") ((= i 33) "nzcv, fpcr")
                                ((< i 36) (format nil "regs+~d" (* 8 i))) ((< i 100) (format nil "v~d[~d]" (floor (- i 36) 2) (mod i 2)))
                                ((>= i +monitor-word+) (nth (- i +monitor-word+) '("monitor" "monitor's size")))
                                (t (format nil "data+~x" (* 8 (- i 100)))))
                          (aref *a* i) (aref *b* i))))

(defvar *shown* 0)
(defun compare (words budget &optional (translated #'direct-run) (prepare (lambda ())))
  "Run words at +code-va+ by kwemu and translated; true when both do the same. prepare may change the registers."
  (apply #'code 0 words)
  (random-regs)
  (funcall prepare)
  (setf (pc) +code-va+)
  (dotimes (i 16) (setf (m64 (+ +data-lin+ (* 8 (rnd 4096)))) (rnd (ash 1 64))))
  (save *before*)
  (set-pgd)
  (let ((a (outcome **kwemu** budget)) b)
    (save *a*)
    (restore *before*)
    (set-pgd)                           ; the exclusive monitor closes, the TLBs are empty
    (hot)
    (setf b (outcome translated budget))
    (save *b*)
    (or (and (equal a b) (null (mismatch *a* *b*)))
        (progn
          (when (< (incf *shown*) 6)
            (format t "~&  differs, budget ~d:~{ ~8,'0x~}~%    kwemu ~a, translated ~a~%~{    ~a~%~}" budget words a b
                    (let ((d (differences))) (subseq d 0 (min 8 (length d))))))
          nil))))

(defconstant +svc+ #xd4000001)
(defun base-fits-p (rn address)
  "Whether register rn can hold the address of an access: SP that is no multiple of 16 cannot, in kwemu since the interface 10."
  (or (/= rn 31) (< **abi** 10) (zerop (logand address 15))))
(defun clean-data () (dotimes (i 4096) (setf (m64 (+ +data-lin+ (* 8 i))) 0)))
(let* ((cases (env-number "DIRECT_TEST_CASES" 20000)) (bad 0) (t0 (get-internal-real-time)) (native (getf (direct-stats) :native)))
  ;; One at a time, every form as often
  (loop for form in *forms*
        do (let ((n (ceiling cases (* 2 (length *forms*)))) (wrong 0) (translated 0))
             (loop repeat n
                   do (let ((before (getf (direct-stats) :native)))
                        (unless (compare (list (random-word form) +svc+) 100) (incf wrong))
                        (when (> (getf (direct-stats) :native) (1+ before)) (incf translated))))
             (incf bad wrong)
             (when (member (third form) '(fp-three fp-two fp-one-sd fp-compare fp-conditional-compare fp-integer
                                          mrs-fpcr-fpsr msr-fpcr-fpsr load-exclusive store-exclusive load-exclusive-pair
                                          store-exclusive-pair load-acquire store-release clrex dc-zva
                                          atomic compare-and-swap aes sha-three sha-two pmull-64 sha512-three sha512-two eor3-bcax xar crc32))
               (check (format nil "~(~a~) are translated" (third form)) (> translated 0)))
             (check (format nil "~(~a~): ~d of ~d instructions as kwemu (~d translated)" (third form) (- n wrong) n translated)
                    (zerop wrong))))
  ;; Together, with branches; the budget often ends inside
  (let ((n (ceiling cases 2)) (wrong 0))
    (loop repeat n
          do (let* ((len (1+ (rnd 30))) (budget (if (zerop (rnd 3)) (1+ (rnd 40)) 300)))
               (unless (compare (append (loop for k below len
                                              collect (if (< (rnd 6) 1)
                                                          (random-insn (pick *branches*) k (1+ len))
                                                          (random-word (pick (cdddr *forms*)))))
                                        (list +svc+ +svc+))
                                budget)
                 (incf wrong))))
    (incf bad wrong)
    (check (format nil "~d of ~d blocks of random instructions as kwemu" (- n wrong) n) (zerop wrong)))
  ;; Short blocks over three pages, that go to each other
  (let ((n (ceiling cases 4)) (wrong 0) (places '(0 6 12 1018 1024 1030 2040 2048 2054)))
    (loop repeat n
          do (let ((blocks (loop for at in places
                                 collect (append (loop repeat (rnd 4) collect (random-word (find (pick '(add-register logical-immediate load-store-9 conditional-select)) *forms* :key #'third)))
                                                 (list +svc+)))))
               (loop for block in blocks for at in places
                     for k = (+ at (1- (length block)))
                     do (flet ((branch (kinds) (let ((off (- (pick places) k)))
                                                 (ecase (pick kinds)
                                                   (b (logior #x14000000 (ldb (byte 26 0) off))) (bl (logior #x94000000 (ldb (byte 26 0) off)))
                                                   (b.cond (logior #x54000000 (ash (ldb (byte 19 0) off) 5) (rnd 16)))
                                                   (cbz (logior #x34000000 (ash (rnd 2) 31) (ash (rnd 2) 24) (ash (ldb (byte 19 0) off) 5) (rnd 32)))
                                                   (svc +svc+)))))
                          (setf (first (last block)) (branch '(b b.cond cbz bl)))
                          (apply #'code (* 4 at) (append block (list (if (zerop (rnd 20)) +svc+ (let ((k (1+ k))) (logior #x14000000 (ldb (byte 26 0) (- (pick places) k))))))))))
               (unless (compare (first blocks) (1+ (rnd 400))) (incf wrong))))
    (incf bad wrong)
    (check (format nil "~d of ~d webs of linked blocks as kwemu" (- n wrong) n) (zerop wrong)))
  ;; Exclusives in pairs that mostly fit, with others between, at addresses that are mostly right; also changing between
  ;; kwemu and translated code at any place
  (let ((n (ceiling cases 2)) (wrong 0) (*aligned* t) (stored 0) (failed 0))
    (flet ((form (name) (random-word (find name *forms* :key #'third)))
           (at (w rn) (dpb rn (byte 5 5) w))
           (in-turn (first second k)
             (lambda (cpu regs)
               (let ((budget (m64 (+ cpu 24))))
                 (setf (m64 (+ cpu 24)) (min k budget))
                 (let ((ev (funcall first cpu regs)))
                   (if (or (/= ev 0) (<= budget k))
                       (progn (when (> budget k) (incf (m64 (+ cpu 24)) (- budget k))) ev)
                       (progn (setf (m64 (+ cpu 24)) (- budget k)) (hot) (funcall second cpu regs))))))))
      (loop repeat n
            do (let* ((pair (zerop (rnd 3))) (rn (rnd 32)) (rs (rnd 31)) (load (at (form (if pair 'load-exclusive-pair 'load-exclusive)) rn))
                      (store (dpb rs (byte 5 16) (at (form (if pair 'store-exclusive-pair 'store-exclusive)) (if (zerop (rnd 10)) (rnd 32) rn))))
                      (store (if (zerop (rnd 8)) store (dpb (ldb (byte 2 30) load) (byte 2 30) store)))
                      (words (append (list load)
                                     (loop repeat (rnd 3)
                                           collect (case (rnd 10) (8 (form 'atomic)) (9 (form 'compare-and-swap)) (0 (form 'clrex)) (1 (form 'store-release)) (2 (form 'dc-zva)) (3 (form 'load-acquire))
                                                     (4 (form 'store-exclusive)) (5 (form 'load-store-9)) (t (form 'hint))))
                                     (list store store +svc+)))
                      (budget (if (zerop (rnd 3)) (1+ (rnd 6)) 100)) (k (1+ (rnd 5))))
                 (unless (compare words budget (case (rnd 3) (0 #'direct-run) (1 (in-turn **kwemu** #'direct-run k)) (t (in-turn #'direct-run **kwemu** k))))
                   (incf wrong))))
      ;; That both ways of a store are taken: the plain case, and a store with no load before
      (clean-data)
      (loop for (word status) in '((#xc85f7c20 0) (#xd503201f 1))
            do (code 0 word #xc8027c23 +svc+) ; LDXR X0, [X1] or NOP; STXR W2, X3, [X1]
               (setf (reg 1) +data-va+ (reg 2) 7 (reg 3) 5 (pc) +code-va+ (m64 +data-lin+) 0)
               (set-pgd) (hot) (run #'direct-run 100)
               (when (and (= (reg 2) status) (= (m64 +data-lin+) (if (= status 0) 5 0))) (if (= status 0) (incf stored) (incf failed)))))
    (incf bad wrong)
    (check "a store-exclusive stores after its load, and does not without" (= stored failed 1))
    (check (format nil "~d of ~d runs of exclusives as kwemu" (- n wrong) n) (zerop wrong)))
  (format t "~&     ~d instructions translated, ~,1f s~%" (- (getf (direct-stats) :native) native)
          (/ (- (get-internal-real-time) t0) 1e6)))

;;; ---- AdvSIMD, all of it: what is translated is what kwemu runs, and does the same ----

(defvar *illegal* (progn (code 0 0) (set-pgd) (setf (pc) +code-va+) (run **kwemu** 1)) "The event of an illegal instruction")
(defun not-translated-p (w)
  "AdvSIMD that a kwemu may run and is left to it: SDOT and UDOT."
  (or (is w #x9fe0fc00 #x0e809400) (is w #x9fc0f400 #x0f80e000)))
(defun stat (name) (getf (direct-stats) name))
(defun isa-word () (m64 (+ *cpu* **isa-off**)))
(defun (setf isa-word) (v) (setf (m64 (+ *cpu* **isa-off**)) v))
(defun one-direct (w)
  "What w and an SVC after it do translated, if they are, with **isa** as the kernel's word says now: the event, and how
   many instructions ran as machine code"
  (reset-code)
  (code 0 w +svc+)
  (set-pgd)
  (hot)
  (setf (pc) +code-va+ (reg 1) +data-va+)
  (let ((before (stat :native)))
    (values (run #'direct-run 100) (- (stat :native) before))))
(defparameter *edges* '(#x8080808080808080 #x8000800080008000 #x8000000080000000 #x8000000000000000 #xffffffffffffffff
                        #x7c017c017c017c01 #x7f8000017f800001 #x7ff0000000000001)
  "The least integer of each size, -1, a signaling NaN of each precision: random values may never saturate or raise a flag.")
(deftype regs () '(simple-array (unsigned-byte 64) (100)))
(defun copy-regs (to)
  (declare (type regs to))
  (dotimes (i 100 to) (setf (aref to i) (m64 (+ +regs+ (* 8 i))))))
(defun set-regs (from)
  (declare (type regs from))
  (dotimes (i 100) (setf (m64 (+ +regs+ (* 8 i))) (aref from i))))
(defvar *sets*
  (coerce (loop for k below 80
                do (random-regs)
                   ;; First the same edge in every V register, then others in those next to each other
                   (when (< k 16)
                     (dotimes (i 64) (setf (m64 (+ +regs+ 288 (* 8 i))) (nth (mod (+ k (if (< k 8) 0 (floor i 2))) 8) *edges*)))
                     (setf (m32 (+ +regs+ 272)) 0))
                   (setf (pc) +code-va+)
                collect (copy-regs (make-array 100 :element-type 'u64)))
          'simple-vector)
  "Registers to start from: 16 of edges, then random ones")

(let ((t0 (get-internal-real-time)) (bits '()) (state '()) (extra '()) (missing '()) (changing '()) (optional '()))
  (flet ((judge (chunk)                 ; at most four pages of words, each run on its own
           (apply #'code 0 chunk)
           (set-pgd)
           (dotimes (round 18)
             (let ((set (svref *sets* round)))
               (set-regs set)
               (loop for w in chunk for at from +code-va+ by 4 for i from 0 for v = (+ 36 (* 2 (logand w 31)))
                     do (when (and (>= round 16) (zerop (logand i 15))) (set-regs (setf set (svref *sets* (+ 16 (rnd 64))))))
                        (setf (m32 (+ +regs+ 268)) 0 (m32 (+ +regs+ 272)) 0 (pc) at)
                        (let ((runs (/= (run **kwemu** 1) *illegal*)) (kind (simd-kind w)))
                          (cond ((and kind (not runs)) (pushnew w extra))
                                ((and (= round 0) kind (crypto-feature w)) (push w optional))
                                ((and runs (not kind) (not (not-translated-p w))) (pushnew w missing))
                                ((and (eq kind :bits) (/= 0 (m32 (+ +regs+ 272)))) (pushnew w changing)))
                          (when (= round 0) (case kind (:bits (push w bits)) (:state (push w state)))))
                        ;; What it wrote, as it was
                        (loop for k in (list v (1+ v)) do (setf (m64 (+ +regs+ (* 8 k))) (aref (the regs set) k)))))))
         (word (i) (logior #x0e000000 (ash (ldb (byte 3 15) i) 28) (ash (ldb (byte 15 0) i) 10) (rnd 1024)))
         (none (what words) (check (format nil "~a~@[: ~{~8,'0x~^ ~}~]" what (subseq words 0 (min 8 (length words)))) (null words))))
    (reset-maps)
    ;; Bits 30, 29, 28, 24 and 23-10; not those of scalar floating point
    (loop for from below (ash 1 18) by 4096
          do (judge (loop for i from from below (+ from 4096) for w = (word i)
                          unless (and (logbitp 28 w) (not (logbitp 30 w))) collect w)))
    ;; The other cryptographic ones: bits 23-10
    (loop for from below (ash 1 14) by 4096
          do (judge (loop for i from from below (+ from 4096) collect (logior #xce000000 (ash i 10) (rnd 1024)))))
    (none "no AdvSIMD word is translated that kwemu refuses" extra)
    (none "every other AdvSIMD word kwemu runs is translated" missing)
    (none "no AdvSIMD word thought to leave FPSR alone changes it" changing)
    (none "no word with bit 31 is taken for AdvSIMD"
          (loop for i below (ash 1 18) for w = (logior (word i) (ash 1 31)) when (and (/= (ash w -24) #xce) (simd-kind w)) collect w))
    ;; What the kernel turns off is an illegal instruction again, and nothing else is
    (let ((all (isa-word)) (crc #x1ac24020))
      (check (format nil "~d words are of features the kernel can turn off" (length optional)) (= (length optional) 4520))
      (loop for (bit word name) in *isa-words*
            do (setf (isa-word) (logandc2 all (ash 1 bit)))
               (check (format nil "~a turned off is an illegal instruction" name)
                      (and (equal (multiple-value-list (one-direct word)) (list *illegal* 0)) (not (logbitp bit **isa**))
                           (loop for w in optional for at from 0 ; kwemu says which are the feature's
                                 always (let ((at (* 4 (mod at 4096))))
                                          (code at w)
                                          (setf (pc) (+ +code-va+ at))
                                          (eq (null (simd-kind w)) (= *illegal* (run **kwemu** 1)))))
                           (eq (null (integer-fields crc)) (= bit +isa-crc32+))))
               (setf (isa-word) all)
               (check (format nil "and on again it is translated") (equal (multiple-value-list (one-direct word)) (list +ev-syscall+ 2))))
      ;; Not known what kwemu runs, or not there on the host: they are kwemu's
      (flet ((left-p () (loop for (nil word) in *isa-words*
                              always (multiple-value-bind (event native) (one-direct word) (and (= event +ev-syscall+) (< native 2) (= 0 **isa**))))))
        (let ((off **isa-off**) (host **host-isa**))
          (check "all are translated here" (= host (logand all host) #b11111111))
          (setf **isa-off** nil)
          (check "with no word of kwemu's, they are left to it" (left-p))
          (setf **isa-off** off **host-isa** 0)
          (check "and so they are on a host that has none" (left-p))
          (setf **host-isa** host)
          (one-direct crc)))))
  (let ((extra '()) (missing '()))
    (dotimes (i 512)
      ;; Its registers with a home, without one, and 31
      (dolist (g '(3 17 28 31))
        (let ((w (logior #x1ac00000 (ash (ldb (byte 3 6) i) 29) (ash (ldb (byte 6 0) i) 10) g (ash (mod (+ g i) 32) 5) (ash (mod (* g i) 32) 16))))
          (code 0 w)
          (set-pgd)
          (setf (pc) +code-va+)
          (let ((runs (/= *illegal* (run **kwemu** 1))) (fields (integer-fields w)))
            (cond ((and fields (not runs)) (push w extra)) ((and runs (not fields)) (push w missing)))
            (unless (eq runs (plusp (translate-block +code-va+ 1 (lambda (k) (declare (ignore k)) w)))) (push w missing))))))
    (check (format nil "CRC32 and those of its group: what kwemu runs is translated, and no more~{ ~8,'0x~}" (append extra missing)) (null (append extra missing))))
  ;; LD1 ... LD4, ST1 ... ST4: bits 30 and 24-10
  (let ((extra '()) (missing '()) (unchecked '()) (miscounted '()) (wrong '()) (left '()) (runs 0) (accepted '()))
    (loop for from below (ash 1 16) by 4096
          do (let ((words (loop for i from from below (+ from 4096)
                                collect (logior #x0c000000 (ash (ldb (byte 1 15) i) 30) (ash (ldb (byte 15 0) i) 10) (rnd 1024)))))
               (apply #'code 0 words)
               (set-pgd)
               (loop for w in words for at from +code-va+ by 4
                     do (random-regs)
                        (setf (reg (bits w 9 5)) +data-va+ (pc) at)
                        (let ((runs (/= *illegal* (run **kwemu** 1))) (bytes (structure-bytes w)))
                          (cond ((and bytes (not runs)) (push w extra)) ((and runs (not bytes)) (push w missing)))
                          ;; What the base moved by: the bytes, as kwemu counts them
                          (when (and bytes (logbitp 23 w) (= (bits w 20 16) 31) (/= (reg (bits w 9 5)) (+ +data-va+ bytes))) (push w miscounted))
                          (when bytes (push w accepted))
                          ;; The verifier's own reading of what is emitted for it
                          (unless (logbitp 23 w)
                            (let ((emitted (dpb +t1+ (byte 5 5) w)))
                              (unless (equal (multiple-value-list (access-form emitted))
                                             (if bytes (list :structure (logbitp 22 w) bytes t) '(nil)))
                                (push w unchecked))))))))
    (check (format nil "LD1 ... ST4: what kwemu runs is translated, and no more~{ ~8,'0x~}" (append extra missing)) (null (append extra missing)))
    (check (format nil "and the verifier reads them alike~{ ~8,'0x~}" unchecked) (null unchecked))
    (check (format nil "their bytes are those kwemu counts~{ ~8,'0x~}" miscounted) (null miscounted))
    ;; No two pages next to each other for the guest are so for the host: an access past the end of one is seen
    (dotimes (i 8) (map-page (+ +data-va+ (* i 4096)) (+ +data-lin+ (* 4096 (mod (* 3 i) 8))) (case i (5 +ro+) (6 0) (t +rw+))))
    ;; Rn and Rm with a home, without one, and sp; where all is in one page nothing may be left to kwemu
    (dolist (w accepted)
      (let* ((bytes (structure-bytes w)) (checked (ash 1 (integer-length (1- bytes)))))
        (dolist (place '(:in :end :fits :across :anywhere))
          (let* ((rn (pick '(0 7 17 28 30 31))) (w (dpb rn (byte 5 5) w)) (w (if (zerop (rnd 3)) (dpb (+ 29 (rnd 3)) (byte 5 0) w) w)) (rm (bits w 20 16))
                 (page (* 4096 (if (eq place :anywhere) (rnd 7) (if (eq place :across) (rnd 6) (rnd 5)))))
                 (va (+ +data-va+ page (ecase place (:in (rnd (- 4097 64))) (:end (- 4096 checked)) (:fits (- 4096 bytes)) (:across (- 4097 (max 2 bytes))) (:anywhere (rnd 4096)))))
                 (before (stat :native)))
            (incf runs)
            (unless (compare (list w +svc+) 100 #'direct-run
                             (lambda ()
                               (when (and (< rm 31) (zerop (rnd 2))) (setf (reg rm) (rnd 128)))
                               (setf (reg rn) va)))
              (pushnew w wrong))
            (when (and (member place '(:in :end)) (base-fits-p rn va) (/= (- (stat :native) before) 2)) (pushnew w left))))))
    (check (format nil "all ~d as kwemu, in ~d runs~@[; not ~{~8,'0x~^ ~}~]" (length accepted) runs (subseq wrong 0 (min 8 (length wrong)))) (and accepted (null wrong)))
    (reset-maps)
    (check (format nil "and none by kwemu in one page~@[; but ~{~8,'0x~^ ~}~]" (subseq left 0 (min 8 (length left)))) (null left)))
  ;; Atomics: every size, operation and order, and what is next to them
  (let ((extra '()) (missing '()) (unchecked '()) (wrong '()) (left '()) (runs 0) (accepted '()) (stored 0) (kept 0))
    (loop for w in (append (loop for i below 512
                                 collect (logior #x38200000 (ash (ldb (byte 2 7) i) 30) (ash (ldb (byte 1 6) i) 26) (ash (ldb (byte 2 4) i) 22) (ash (ldb (byte 4 0) i) 12)))
                           (loop for i below 512 collect (logior #x08a00000 (ash (ldb (byte 2 7) i) 30) (ash (ldb (byte 1 6) i) 22) (ash (ldb (byte 6 0) i) 10)))
                           (list #x38bfc000 #x78bfc000 #xb8bfc000 #xf8bfc000) ; LDAPR
                           (loop for i below 8 collect (logior #x08207c00 (ash (ldb (byte 1 2) i) 30) (ash (ldb (byte 1 1) i) 22) (ash (ldb (byte 1 0) i) 15)))) ; CASP
          for word = (if (= (bits w 20 16) 0) (logior w (ash 4 16) (ash 1 5) 6) (logior w (ash 1 5) 6))
          do (code 0 word)
             (set-pgd)
             (random-regs)
             (setf (reg 1) +data-va+ (pc) +code-va+)
             (let ((runs (/= *illegal* (run **kwemu** 1)))
                   (translated (plusp (translate-block +code-va+ 1 (lambda (k) (declare (ignore k)) word))))
                   (form (access-form (dpb +t1+ (byte 5 5) word))))
               (cond ((and translated (not runs)) (push w extra))
                     ((and runs (not translated) (not (is w #xbfa07c00 #x08207c00)) (not (is w #x3ffffc00 #x38bfc000))) (push w missing)))
               (unless (eq translated (and form t)) (push w unchecked))
               (when translated (push w accepted))))
    (check (format nil "atomics: what kwemu runs is translated, but CASP and LDAPR, and no more~{ ~8,'0x~}" (append extra missing)) (null (append extra missing)))
    (check (format nil "and the verifier takes the same~{ ~8,'0x~}" unchecked) (null unchecked))
    (dolist (w accepted)
      (let ((size (bits w 31 30)) (cas (is w #x3fa07c00 #x08a07c00)))
        (dolist (place '(:in :in :in :in :in :in :in :in :anywhere :anywhere :odd))
          (let* ((rn (pick '(0 7 17 28 30 31))) (rt (pick '(0 5 7 16 24 29 30 31))) (rs (pick '(0 5 7 17 18 25 30 31)))
                 (w (dpb rs (byte 5 16) (dpb rn (byte 5 5) (dpb rt (byte 5 0) w)))) (hit (zerop (rnd 2)))
                 (at (logior (* 4096 (if (eq place :in) (rnd 5) (rnd 8))) (logandc2 (rnd 4096) 7) (if (eq place :odd) (1+ (rnd 7)) (logandc2 (rnd 8) (1- (ash 1 size))))))
                 (before (stat :native)) (old 0))
            (incf runs)
            (unless (compare (list w +svc+) 100 #'direct-run
                             (lambda ()
                               (setf (m64 (+ +data-lin+ (logandc2 at 7))) (rnd (ash 1 64)) old (m64 (+ +data-lin+ (logandc2 at 7))))
                               (when (and cas hit (/= rs 31)) ; what it compares with, and other bits above
                                 (setf (reg rs) (logior (ldb (byte (ash 8 size) (* 8 (logand at 7))) (logior old (ash (rnd (ash 1 64)) 64)))
                                                        (if (= size 3) 0 (ash (rnd (ash 1 32)) (ash 8 size))))))
                               (setf (reg rn) (+ +data-va+ at))))
              (pushnew w wrong))
            (when (and cas (eq place :in)) (if (= old (m64 (+ +data-lin+ (logandc2 at 7)))) (incf kept) (incf stored)))
            (when (and (eq place :in) (base-fits-p rn at) (/= (- (stat :native) before) 2)) (pushnew w left))))))
    (check (format nil "all ~d as kwemu, in ~d runs~@[; not ~{~8,'0x~^ ~}~]" (length accepted) runs (subseq wrong 0 (min 8 (length wrong)))) (and accepted (null wrong)))
    (check (format nil "and none by kwemu at an aligned place~@[; but ~{~8,'0x~^ ~}~]" (subseq left 0 (min 8 (length left)))) (null left))
    (check (format nil "a CAS stores, and does not (~d and ~d times)" stored kept) (and (> stored 20) (> kept 20))))
  ;; An instruction that needs FPCR or FPSR in a block that has another gets them even if it is not known to need them, and
  ;; the other hides its flags: those that need them go one by one, the others among themselves
  (let ((n (+ (length bits) (length state))) (wrong '()) (left '()) (runs 0)
        (a (make-array 100 :element-type 'u64)) (b (make-array 100 :element-type 'u64)))
    (flet ((try (words)
             (apply #'code 0 (append words (list +svc+)))
             (set-pgd)
             (hot)
             (loop for k in (append (loop for i below 16 collect i) (loop repeat 8 collect (+ 16 (rnd 64))))
                   do (flet ((outcome (fn to)
                               (set-regs (svref *sets* k))
                               (setf (m32 (+ +regs+ 268)) (ash (logand runs 31) 22)) ; every FPCR in turn
                               (prog1 (run fn 100) (copy-regs to))))
                        (let* ((ev (outcome **kwemu** a)) (native (getf (direct-stats) :native)))
                          (unless (and (= ev (outcome #'direct-run b)) (null (mismatch a b))) (pushnew (first words) wrong))
                          (when (<= (- (getf (direct-stats) :native) native) (length words)) (pushnew (first words) left))
                          (incf runs))))))
      (dolist (w state) (try (list w)))
      (loop while bits do (try (loop repeat 5 while bits collect (pop bits)))))
    (check (format nil "all ~d AdvSIMD words translated as kwemu, in ~d runs~@[; not the blocks of ~{~8,'0x~^ ~}~]" n runs (subseq wrong 0 (min 8 (length wrong))))
           (and (= n (+ 39475 4520)) (null wrong)))
    (check (format nil "and none of it by kwemu~@[; the blocks of ~{~8,'0x~^ ~}~]" (subseq left 0 (min 8 (length left)))) (null left)))
  (format t "~&     ~,1f s~%" (/ (- (get-internal-real-time) t0) 1e6)))

;;; ---- What changes under a translation ----

(defmacro mov (d imm) `(logior #xd2800000 (ash ,imm 5) ,d))
(defun clean ()
  (reset-maps)
  (dotimes (i 4096) (setf (m64 (+ +data-lin+ (* 8 i))) 0))
  (dotimes (g 32) (setf (reg g) 0))
  (setf (m64 (+ *cpu* 16)) 0)
  (set-pgd))
(defun go-at (pc &optional (budget 1000)) (setf (pc) pc) (direct budget))

(clean)
(code 0 (mov 1 5) +svc+)
(go-at +code-va+)
(code 0 (mov 1 6))
(flush-page +code-va+)
(go-at +code-va+)
(check "a code page changed by the kernel and flushed is translated again" (= (reg 1) 6))

(let ((blocks (stat :blocks)))
  (set-pgd) (go-at +code-va+)
  (check "one that did not change keeps its translations over a flush" (and (= (reg 1) 6) (= blocks (stat :blocks)))))

(clean)
(code #x1000 (mov 1 7) +svc+)
(code 0 (mov 1 6) +svc+)
(go-at +code-va+)
(map-page +code-va+ (+ +code-lin+ #x1000) +rx+)
(flush-page +code-va+)
(go-at +code-va+)
(check "another page mapped at the address" (= (reg 1) 7))
(map-page +code-va+ +code-lin+ +rx+)
(flush-page +code-va+)
(go-at +code-va+)
(check "and the first one again" (= (reg 1) 6))

(clean)
(code 0 (mov 1 1) +svc+)
(code 64 (mov 3 1) +svc+)
(go-at +code-va+)
(code 64 (mov 3 2))                     ; as read() into a page of which other code ran: no flush
(go-at (+ +code-va+ 64))
(check "code written where none was translated yet" (= (reg 3) 2))
(code 64 (mov 3 1))
(flush-page +code-va+)
(go-at (+ +code-va+ 64))
(check "and put back, with a flush" (= (reg 3) 1))

(clean)                                 ; the data page is another mapping of the code page
(map-page +data-va+ +code-lin+ +rw+)
(code 0 #xb9000041 +svc+)               ; STR w1, [x2]
(code 64 (mov 3 1) +svc+)
(setf (reg 1) (mov 3 2) (reg 2) (+ +data-va+ 128))
(go-at +code-va+)                       ; a store into the page, before all of it that will be is translated
(check "a store into the page of the code that makes it" (= (m32 (+ +code-lin+ 128)) (mov 3 2)))
(go-at (+ +code-va+ 64))
(check "the code there runs" (= (reg 3) 1))
(setf (reg 2) (+ +data-va+ 64))
(go-at +code-va+)
(go-at (+ +code-va+ 64))
(check "a store into translated code, through another address, drops it" (= (reg 3) 2))

(clean)                                 ; a write TLB entry from before the page had translations
(map-page +data-va+ (+ +code-lin+ #x1000) +rw+)
(code 0 #xb9000041 +svc+)
(code #x1000 (mov 3 1) +svc+)
(setf (reg 1) (mov 3 1) (reg 2) +data-va+)
(go-at +code-va+)
(go-at (+ +code-va+ #x1000))
(setf (reg 1) (mov 3 2))
(go-at +code-va+)
(go-at (+ +code-va+ #x1000))
(check "a page's write entries go when it is first translated" (= (reg 3) 2))

(clean)
(code 0 (mov 1 1) #xd4000001)
(go-at +code-va+)
(code 0 (mov 1 2))                      ; no flush
(code 64 #xd50b7522 +svc+)              ; IC IVAU, x2
(setf (reg 2) +code-va+)
(go-at (+ +code-va+ 64))
(go-at +code-va+)
(check "IC IVAU drops a page's translations" (= (reg 1) 2))

(clean)
(code 0 #xf9400041 +svc+)               ; LDR x1, [x2]
(setf (reg 2) +data-va+ (m64 +data-lin+) 42)
(go-at +code-va+)
(code 0 (mov 1 9))                      ; no flush, and the TLB is emptied of the data page only
(flush-page +data-va+)
(setf (reg 2) (+ +data-va+ (* 6 4096))) ; unmapped
(check "code changed with no flush under an access that misses: the run goes on" (= (go-at +code-va+) +ev-syscall+))
(check "with what is there now" (= (reg 1) 9))

(clean)                                 ; one page of code at two addresses
(map-page (+ +code-va+ 4096) +code-lin+ +rx+)
(code 0 (mov 3 1) +svc+)
(go-at +code-va+)
(go-at (+ +code-va+ 4096))
(map-page +code-va+ 0 0)
(flush-page +code-va+)
(go-at (+ +code-va+ 4096))              ; compared again, at the other address
(code 0 (mov 3 2))
(map-page +code-va+ +code-lin+ +rx+)    ; as at a fault: no flush
(go-at +code-va+)
(check "a page the kernel wrote while it was mapped elsewhere only" (= (reg 3) 2))

(defun left-load (rn) "LDP X9, X9, [Xn]: kwemu runs it, and it has no translation" (logior #xa9402409 (ash rn 5)))
(clean)
(code 0 (left-load 2) +svc+)
(setf (reg 2) +data-va+)
(let ((kwemu (stat :kwemu)))
  (check "a pair's load of one register twice runs, and by kwemu" (and (= (go-at +code-va+) +ev-syscall+) (= (- (stat :kwemu) kwemu) 1))))
(flet ((self-changing (translated)
         ;; The first store makes the second, into a page with translations
         (clean)
         (map-page (+ +data-va+ #x1000) (+ +code-lin+ #x1000) +rw+)
         (map-page +data-va+ +code-lin+ +rw+)
         (code #x1000 (mov 5 1) +svc+)
         (go-at (+ +code-va+ #x1000))
         (ecase translated
           (:casp (code 0 #x08267c48 (left-load 2) (left-load 2) +svc+)) ; CASP W6, W7, W8, W9, [X2]
           (:swp (code 0 #xb821805f (left-load 2) (left-load 2) +svc+))
           ((nil) (code 0 #xb9000041 #xd503201f #xd503201f +svc+)))
         (setf (reg 1) #xb9000083 (reg 2) (+ +data-va+ 8) (reg 3) (mov 5 2) (reg 4) (+ +data-va+ #x1000) (pc) +code-va+
               (reg 6) (left-load 2) (reg 7) +svc+ (reg 8) (reg 1) (reg 9) +svc+)
         (if translated (direct) (progn (fill **entries** 0) (run #'direct-run 100)))
         (go-at (+ +code-va+ #x1000))
         (= (reg 5) 2)))
  (check "a store that makes a later instruction a store, in code not translated yet" (self-changing nil))
  (check "and among instructions that have no translation" (self-changing :casp))
  (let ((host **host-isa**))            ; atomics are among them on a host without
    (setf **host-isa** 0)
    (check "an SWP that is kwemu's too" (self-changing :swp))
    (setf **host-isa** host)))

(clean)                                 ; two pages of one TLB set, written in turn: both ways
(let ((other (+ +data-va+ (* 1024 4096))))
  (map-page other (+ +data-lin+ 4096) +rw+)
  (code 0 #xb9000041 #xb9000061 #xb9000441 #xb9000461 #xb9400045 #xb9400066 +svc+)
  (setf (reg 1) 77 (reg 2) +data-va+ (reg 3) other)
  (let ((misses (stat :misses)))
    (go-at +code-va+)
    (go-at +code-va+)
    (check "two pages of one TLB set are both kept"
           (and (= 77 (m32 +data-lin+) (m32 (+ +data-lin+ 4100)) (reg 5) (reg 6)) (= (- (stat :misses) misses) 4))))
  ;; The entry in the second way goes too when its page gets translations
  (map-page (+ +code-va+ #x2000) +data-lin+ +rx+)
  (setf (m32 +data-lin+) (mov 7 1) (m32 (+ +data-lin+ 4)) +svc+)
  (go-at (+ +code-va+ #x2000))
  (setf (reg 1) (mov 7 2))
  (go-at +code-va+)
  (setf (m32 (+ +data-lin+ 4)) +svc+)
  (go-at (+ +code-va+ #x2000))
  (check "a page's write entry in the second way goes when it is first translated" (= (reg 7) 2)))

;; After a flush, a block that is not wanted again takes no room there
(clean)
(reset-code)
(code 0 (mov 1 1) +svc+)
(code #x40 (mov 1 2) +svc+)
(flet ((there-p (pc)
         (let ((tag (logxor pc (st64 +misc-epoch+))) (i (jump-index pc)))
           (or (= tag (st64 (+ +jump+ (* 16 i)))) (= tag (st64 (+ +jump+ (* 16 (logxor i (ash 1 (1- +jump-bits+)))))))))))
  (loop repeat 6 do (go-at +code-va+) (go-at (+ +code-va+ #x40)))
  (let ((before (and (there-p +code-va+) (there-p (+ +code-va+ #x40)))))
    (flush-page +code-va+)
    (go-at +code-va+)
    (check "a flush brings back to the jump cache only what runs again"
           (and before (= (reg 1) 1) (there-p +code-va+) (not (there-p (+ +code-va+ #x40)))))
    (go-at (+ +code-va+ #x40))
    (check "and the rest when it runs" (and (= (reg 1) 2) (there-p (+ +code-va+ #x40))))))

(clean)
(code 0 #x91000421 #xd61f0040 0 #x91000421 +svc+) ; ADD x1, x1, #1; BR x2: the second block is found by dispatch
(setf (reg 2) (+ +code-va+ 12))
(check "the jump cache over 2^16 epochs"
       (loop for i below 70000 do (new-epoch)
             always (or (/= 0 (mod i 16)) (progn (setf (reg 1) 0) (go-at +code-va+) (= (reg 1) 2)))))

(clean)
(code 0 #x91000421 #x17ffffff)          ; ADD x1, x1, #1; B .-4
(setf (m64 (+ *cpu* 16)) +irq+ (m32 +irq+) 0)
(let ((th (sb-thread:make-thread (lambda () (sleep 0.05) (setf (m32 +irq+) 1)))))
  (check "a loop sees the interrupt word" (= (go-at +code-va+ (ash 1 40)) +ev-interrupt+))
  (sb-thread:join-thread th))
(check "and stops between two instructions, all counted"
       (= (- (ash 1 40) (m64 (+ *cpu* 24))) (- (* 2 (reg 1)) (if (= (pc) +code-va+) 0 1))))
(check "set on entry, nothing runs" (let ((n (reg 1))) (and (= (go-at +code-va+) +ev-interrupt+) (= n (reg 1)))))

(clean)
(code 0 #x91000421 #x91000421 #x91000421 #x17fffffd)
(check "the budget ends exactly, at every length"
       (loop for n from 0 to 200
             always (progn (setf (reg 1) 0)
                           (and (= (go-at +code-va+ n) +ev-budget+) (= (m64 (+ *cpu* 24)) 0)
                                (= (reg 1) (- n (floor n 4))) (= (pc) (+ +code-va+ (* 4 (mod n 4))))))))

(check "pcs of no word, of 2^48 or more, unmapped"
       (loop for pc in (list (+ +code-va+ 2) (+ (ash 1 48) +code-va+) (ash 1 50) #x900000 (u64 -4))
             always (let ((a (progn (setf (pc) pc) (list (run **kwemu** 5) (pc) (m64 (+ *cpu* 48))))))
                      (setf (pc) pc)
                      (equal a (list (direct 5) (pc) (m64 (+ *cpu* 48)))))))

;;; ---- What a kwemu of the interface 10 does and older ones do not (each test compares with the kernel's) ----

(clean)
(let ((new (>= **abi** 10)) (tagged (logior (ash #x5a 56) +code-va+)) (wrong '()))
  ;; X2 and SP are 8 past a multiple of 16, or 0
  (loop for (name . word) in '(("LDR" . #xf94003e1) ("STR" . #xf90003e1) ("LDR, register" . #xf87f6be1) ("STR, post-index" . #xf80107e1) ("LDR, pre-index" . #xf8410fe1)
                               ("LDUR" . #xf85f83e1) ("LDP" . #xa9400fe1) ("STP, pre-index" . #xa9bf0fe1) ("LDR Q" . #x3dc003e1) ("STP Q" . #xad000fe1)
                               ("LDXR" . #xc85f7fe1) ("LDAR" . #xc8dfffe1) ("STLR" . #xc89fffe1) ("LD1" . #x4c407fe1) ("ST1, one element" . #x0d0087e1)
                               ("LDADD" . #xf82103e3) ("CAS" . #xc8a17fe3))
        do (dolist (off '(0 8))
             (let (event (before (stat :native)))
               (unless (compare (list word +svc+) 100 (lambda (cpu regs) (setf event (direct-run cpu regs))) (lambda () (setf (reg 31) (+ +data-va+ 1024 off))))
                 (push (list name off) wrong))
               ;; Off by 8, the access raises the event MISALIGNED (5) and the block did not run on
               (unless (if (and new (= off 8))
                           (and (= event 5) (= (m32 (+ *cpu* 44)) 1) (= (m64 (+ *cpu* 48)) (reg 31)) (= (pc) +code-va+))
                           (and (= event +ev-syscall+) (= 2 (- (stat :native) before))))
                 (push (list name off event) wrong)))))
  (check (format nil "a base SP that is no multiple of 16~@[; not ~s~]" wrong) (null wrong))
  (check "nor does looking at SP lose the index"
         (loop for off in '(0 8) always (compare (list #xf8306be1 +svc+) 100 #'direct-run ; STR x1, [sp, x16]
                                                 (lambda () (setf (reg 16) 16 (reg 31) (+ +data-va+ 1024 off))))))
  (check "where nothing is accessed it may be anything"
         (every (lambda (word) (compare (list word +svc+) 100 #'direct-run (lambda () (setf (reg 31) (+ +data-va+ 1032)))))
                '(#xf98003e0 #x910043e1 #x910043ff))) ; PRFM, ADD from and to SP
  (check "in the middle of a block, after a branch over the access before it, and counted"
         (loop for taken in '(0 1)
               always (compare (list #xb4000041 #xf94003e2 #x910023ff #xf94003e3 +svc+) 100 #'direct-run ; CBZ x1, .+8; LDR; ADD sp, sp, #8; LDR
                               (lambda () (setf (reg 1) taken (reg 31) (+ +data-va+ 1024))))))

  ;; The pc's top byte
  (check "a branch to a tagged address"
         (loop for word in '(#xd61f0040 #xd63f0040 #xd65f0040) ; BR, BLR, RET x2
               always (loop for to in (list tagged (logior (ash #xaa 56) +code-va+) (logior (ash 1 55) +code-va+) (logior (ash #xff 56) +code-va+))
                            always (loop for budget in '(1 2 3 4 100) ; 3: it ends with the branch
                                         always (compare (list #xb4000061 #xd2800001 word +svc+) budget #'direct-run ; CBZ x1, .+12; MOV x1, #0
                                                         (lambda () (setf (reg 1) 1 (reg 2) to)))))))
  (when new
    (clean)
    (code 0 #xd61f0040)                 ; BR x2, to itself
    (setf (reg 2) tagged (m64 (+ *cpu* 16)) +irq+ (m32 +irq+) 0)
    (let ((th (sb-thread:make-thread (lambda () (sleep 0.05) (setf (m32 +irq+) 1)))))
      (check "an interrupt that waits at one" (and (= (go-at +code-va+ (ash 1 40)) +ev-interrupt+) (= (pc) +code-va+)))
      (sb-thread:join-thread th))
    (clean)                             ; the data page is another mapping of the code page
    (map-page +data-va+ +code-lin+ +rw+)
    (code 0 #xd61f0040)
    (code 64 (mov 3 1) +svc+)
    (code 128 #xb90000a1 +svc+)         ; STR w1, [x5]
    (setf (reg 1) (mov 3 2) (reg 2) (+ tagged 128) (reg 5) (+ +data-va+ 64))
    (go-at (+ +code-va+ 64))
    (go-at (+ +code-va+ 132))
    (go-at +code-va+)
    (go-at (+ +code-va+ 64))
    (check "a store right after one drops the translations of what it writes" (= (reg 3) 2))
    (clean))
  (flet ((enter (fn budget) (setf (pc) tagged) (let ((event (outcome fn budget))) (list event (pc)))))
    (code 0 (mov 1 1) +svc+)
    (set-pgd)
    (setf (m64 (+ *cpu* 16)) +irq+ (m32 +irq+) 0)
    (check "a run that begins at one" (loop for budget in '(0 1 9) always (equal (enter **kwemu** budget) (progn (hot) (enter #'direct-run budget)))))
    (setf (m32 +irq+) 1)
    (check "and with an interrupt there" (equal (enter **kwemu** 9) (enter #'direct-run 9)))
    (check "leaves the address itself" (eq new (= (pc) +code-va+)))))

(when (>= **abi** 10)
  (clean)                               ; the data page is another mapping of the code page
  (map-page +data-va+ +code-lin+ +rw+)
  (code 64 (mov 3 1) +svc+)
  (code 128 #xd9000041 +svc+)           ; STLUR x1, [x2]
  (setf (reg 1) (logior (mov 3 2) (ash +svc+ 32)) (reg 2) (+ +data-va+ 64))
  (go-at (+ +code-va+ 64))
  (go-at (+ +code-va+ 132))             ; the SVC after it: a block translated then would find the page changed by itself
  (let ((isa (isa-word)))
    (setf (isa-word) (logior isa (ash 1 10))) ; KW_ISA_LRCPC
    (check "an STLUR runs" (= (go-at (+ +code-va+ 128)) +ev-syscall+))
    (setf (isa-word) isa))
  (go-at (+ +code-va+ 64))
  (check "and drops the translations of what it writes" (= (reg 3) 2))

  (clean)
  (let ((flushes (stat :flushes)) (misses (stat :misses)))
    (code 0 #xf9400041 +svc+)           ; LDR x1, [x2]
    (setf (reg 2) +data-va+ (m64 +data-lin+) 42 (m64 (+ +data-lin+ 4096)) 43)
    (go-at +code-va+)
    (map-page +data-va+ (+ +data-lin+ 4096) +rw+)
    (kw-set-pgd +tables+)
    (go-at +code-va+)
    (check "kw_set_pgd empties the TLB, through the function it calls" (and (= (reg 1) 43) (= (stat :flushes) (1+ flushes)) (= (stat :misses) (+ 2 misses))))
    (map-page +data-va+ +data-lin+ +rw+)
    (funcall (kernel-function "flush_tlb_mm") (m64 (third *own-cpu*)))
    (go-at +code-va+)
    (check "and so does flush_tlb_mm" (and (= (reg 1) 42) (= (stat :flushes) (+ 2 flushes))))))

;;; ---- Links between blocks ----

(defun b (from to) (logior #x14000000 (ldb (byte 26 0) (ash (- to from) -2))))
(defun slots () "The links' slots that go to a block" (loop for i below **nlinks** for a = (+ +links+ (* 16 i))
                                                            unless (member (st64 a) (list **link-near** **link-far**)) collect a))
(defun noted () (loop for i below (st64 +misc-linked+) collect (- (st64 (+ +linked+ (* 8 i))) (sb-sys:sap-int **st**))))
(loop for (name other) in '(("of one page" #x40) ("of two pages" #x1000))
      do (clean)
         (reset-code)
         (code 0 #x91000421 (b 4 other))        ; ADD x1, x1, #1; B
         (code other #x91000421 (b (+ other 4) 0))
         (let ((lookups (stat :lookups)))
           (go-at +code-va+ 60000)
           (check (format nil "two blocks ~a that go to each other are linked" name)
                  (and (= (reg 1) 30000) (= 2 (length (slots))) (<= (- (stat :lookups) lookups) 2)
                       (= (length (noted)) (if (= other #x40) 0 2)))))
         (check "the budget ends exactly" (loop for n from 1 to 50 always (progn (setf (reg 1) 0) (go-at +code-va+ n) (= (reg 1) (ceiling n 2)))))
         (setf (m64 (+ *cpu* 16)) +irq+ (m32 +irq+) 0 (reg 1) 0)
         (let ((th (sb-thread:make-thread (lambda () (sleep 0.05) (setf (m32 +irq+) 1)))) (budget (ash 1 33)))
           (check "and they see the interrupt word" (= (go-at +code-va+ budget) +ev-interrupt+))
           (sb-thread:join-thread th)
           (check "between two instructions, all counted" (= (- budget (m64 (+ *cpu* 24))) (- (* 2 (reg 1)) (if (= (logand (pc) 4) 0) 0 1))))))

(clean)                                 ; back by a branch in the middle of a block: what of it did not run is given back
(code 0 #x91000421 (b 4 #x40))          ; ADD x1, x1, #1; B
(code #x40 #x91000421 #xb5fffde1 #x91000421 +svc+) ; ADD; CBNZ x1 back to 0
(setf (m64 (+ *cpu* 16)) +irq+ (m32 +irq+) 0)
(go-at +code-va+ 100)
(let ((th (sb-thread:make-thread (lambda () (sleep 0.05) (setf (m32 +irq+) 1)))) (budget (ash 1 33)))
  (setf (reg 1) 0)
  (check "a conditional branch back sees the interrupt word, all counted"
         (and (= (go-at +code-va+ budget) +ev-interrupt+)
              (= (- budget (m64 (+ *cpu* 24)))
                 (+ (* 4 (floor (reg 1) 2)) (ecase (- (pc) +code-va+) (0 0) (#x40 2))))))
  (sb-thread:join-thread th))

(clean)
(code 0 (b 0 #x1000))
(code #x1000 (mov 3 1) +svc+)
(code #x2000 (mov 3 2) +svc+)
(flet ((go-twice () (setf (reg 3) 0) (go-at +code-va+) (go-at +code-va+) (reg 3))
       (target (page) (map-page (+ +code-va+ #x1000) (+ +code-lin+ page) +rx+)))
  (check "a link to another page" (and (= (go-twice) 1) (= (length (noted)) 1)))
  (target #x2000)
  (flush-page (+ +code-va+ #x1000))
  (check "goes when that page is mapped anew" (= (go-twice) 2))
  (target #x1000)
  (set-pgd)
  (check "with the page tables" (= (go-twice) 1))
  (code #x1000 (mov 3 3))
  (flush-page (+ +code-va+ #x1000))
  (check "when the kernel changes the page" (= (go-twice) 3))
  (target 0) (map-page (+ +code-va+ #x1000) 0 0)
  (flush-page (+ +code-va+ #x1000))
  (check "and when there is none" (and (/= (go-at +code-va+) +ev-syscall+) (= (pc) (+ +code-va+ #x1000)))))

(loop for (name target) in '(("another page" #x1000) ("its page" #x40))
      do (clean)
         (map-page +data-va+ (+ +code-lin+ (logandc2 target 4095)) +rw+)
         (code 0 #xb9000041 (b 4 target))       ; STR w1, [x2]
         (code target (mov 3 1) +svc+)
         (reset-code)
         (setf (reg 1) (mov 3 2) (reg 2) (+ +data-va+ 8192)) ; elsewhere at first
         (loop repeat 4 do (go-at +code-va+))
         (let ((linked (length (slots))) (r3 (reg 3)))
           (setf (reg 2) (+ +data-va+ (logand target 4095)))
           (go-at +code-va+)
           (check (format nil "a store just before a link, into the code it goes to, in ~a" name) (and (= linked r3 1) (= (reg 3) 2)))))

(clean)
(reset-code)
(code 0 (b 0 #x40))
(code #x40 (mov 3 1) +svc+)
(code #x1000 (b 0 #x40))
(code #x1040 (mov 3 2) +svc+)
(flet ((through (page) (map-page +code-va+ (+ +code-lin+ page) +rx+) (flush-page +code-va+) (go-at +code-va+) (go-at +code-va+) (reg 3)))
  (check "links within a page, of two pages mapped at one address in turn" (equal (list 1 2 1 2) (mapcar #'through '(0 #x1000 0 #x1000))))
  (let ((linked (slots)))
    (through 0)
    (check "stay over a flush" (and (= (length linked) 2) (equal linked (slots)))))
  (code #x40 (mov 3 5))
  (check "but not over a change" (= (through 0) 5)))

(clean)                                 ; four pages, each instruction a block that goes to the next page: 4095 links
(reset-code)
(dotimes (page 4)
  (dotimes (i 1024)
    (let ((at (+ (* 4096 page) (* 4 i)))) (code at (if (= at #x3ffc) +svc+ (b at (if (= page 3) (+ (* 4 i) 4) (+ at 4096))))))))
(let ((other (+ +code-va+ (* 16 4096))))        ; and once more at another address
  (dotimes (i 4) (map-page (+ other (* i 4096)) (+ +code-lin+ (* i 4096)) +rx+))
  (loop for pc in (list +code-va+ other) do (loop repeat 6 do (go-at pc 5000)))
  (check "more links to other pages than can be noted"
         (and (= (pc) (+ other #x4000)) (= (st64 +misc-linked+) (ash 1 +linked-bits+) (length (slots))) (null (set-exclusive-or (slots) (noted)))))
  (map-page (+ other #x1000) (+ +data-lin+ 0) +rx+)
  (dotimes (i 1024) (setf (m32 (+ +data-lin+ (* 4 i))) +svc+))
  (flush-page (+ other #x1000))
  (check "are all undone" (null (slots)))
  (go-at other 5000)
  (check "and the guest goes on right" (= (pc) (+ other #x1004))))

(clean)                                 ; the page linked to is at two addresses, and its own links too
(code 0 (b 0 #x1000))
(code #x1000 (b #x1000 #x1040))
(code #x1040 (mov 3 1) +svc+)
(let ((other (+ +code-va+ (* 16 4096))))
  (dotimes (i 2) (map-page (+ other (* i 4096)) (+ +code-lin+ (* i 4096)) +rx+))
  (flet ((both () (loop for pc in (list +code-va+ other) do (setf (reg 3) 0) (go-at pc) (go-at pc) collect (reg 3))))
    (let ((first (both)))
      (code #x1040 (mov 3 2))
      (flush-page (+ other #x1000))     ; the kernel flushes each address at which it is mapped
      (flush-page (+ +code-va+ #x1000))
      (check "links to a page mapped at two addresses, before and after a change" (equal (list first (both)) '((1 1) (2 2)))))
    (code #x1040 (mov 3 3))
    (map-page (+ other #x1000) 0 0)
    (flush-page (+ other #x1000))
    (map-page (+ +code-va+ #x1000) 0 0)
    (flush-page (+ +code-va+ #x1000))
    (map-page (+ +code-va+ #x1000) (+ +code-lin+ #x1000) +rx+)
    (go-at +code-va+)
    (check "and when one of them is gone" (and (= (reg 3) 3) (/= (go-at other) +ev-syscall+)))))

;; A branch over 2^48: with the epoch in its bits, the tag of such a pc is that of a block of an older epoch
(clean)
(let ((high (- (ash 1 48) 4096)) (seen '()))
  (map-page high (+ +code-lin+ #x1000) +rx+)
  (code 0 (mov 3 1) +svc+)
  (code #x1000 (b 0 (+ 4096 +code-va+)))
  (loop repeat 4
        do (go-at +code-va+)            ; in the jump cache
           (set-pgd)
           (setf (reg 3) 0)
           (loop repeat 2 do (push (list (/= (go-at high) +ev-syscall+) (reg 3) (= (pc) (+ (ash 1 48) +code-va+))) seen)))
  (check "a branch to 2^48 or more goes nowhere" (and (= (length seen) 8) (every (lambda (s) (equal s '(t 0 t))) seen))))

(clean)
(reset-code)
(let ((*direct-links* 300) (resets (stat :resets)) (wrong 0))
  (loop for i below 300
        do (code 0 (mov 1 i) #xb4000062 (b 8 #x1000) 0 (mov 5 i) (b 20 #x1000)) ; CBZ x2 over the B
           (code #x1000 +svc+)
           (flush-page +code-va+)
           (loop for x2 in '(0 1 0 1) do (setf (reg 5) 70000 (reg 2) x2) (go-at +code-va+)
                 (unless (and (= (reg 1) i) (= (reg 5) (if (= x2 0) i 70000)) (= (pc) (+ +code-va+ #x1004))) (incf wrong))))
  (check "links are bounded" (and (> (stat :resets) (1+ resets)) (= wrong 0) (<= **nlinks** 300))))

;; Thrown out of at any moment of linking: no link that a new epoch would leave
(clean)
(reset-code)
(dotimes (i 200) (code (* 4 i) (b (* 4 i) (+ (* 4 i) 4096))) (code (+ 4096 (* 4 i)) (b (+ 4096 (* 4 i)) (if (= i 199) 0 (* 4 (1+ i))))))
(loop repeat 6 do (go-at +code-va+ 400))
(let ((me sb-thread:*current-thread*) (thrown 0) (wrong 0) (n 500))
  (loop repeat n
        do (let* ((ready nil)
                  (th (sb-thread:make-thread
                       (lambda ()
                         (loop until ready)
                         (let ((until (+ (get-internal-real-time) (rnd 200)))) (loop while (< (get-internal-real-time) until)))
                         (sb-thread:interrupt-thread me (lambda () (throw 'out :thrown)))))))
             (setf (pc) +code-va+)
             (when (eq :thrown (catch 'out
                                 (setf ready t)
                                 (loop (dolist (p (list (page-at +code-lin+) (page-at (+ +code-lin+ 4096))))
                                         (new-epoch)
                                         (loop for first across (cp-blocks p) do (loop for b = first then (cb-next b) while b do (cache-block b))))
                                       (setf (pc) +code-va+)
                                       (run #'direct-run 400))))
               (incf thrown))
             (sb-thread:join-thread th)
             (when (set-difference (slots) (noted)) (incf wrong))))
  (new-epoch)
  (check (format nil "a throw leaves no link that is not noted (~d of ~d thrown)" thrown n) (and (= thrown n) (= wrong 0) (null (slots)))))

;;; ---- Exclusives ----

(check "the exclusive monitor was found" (and **monitor** (> **resv-off** 0) (> **resv-size-off** 0)))
;; Without it they are kwemu's, and work
(clean)
(setf **monitor** nil)
(code 0 #x885f7c20 #x88027c23 +svc+)
(setf (reg 1) +data-va+ (reg 3) 9)
(let ((kwemu (stat :kwemu)))
  (go-at +code-va+)
  (check "a kernel whose monitor is not found runs them by kwemu" (and (= (reg 2) 0) (= (m64 +data-lin+) 9) (= 2 (- (stat :kwemu) kwemu)))))
(setf **monitor** t)
(flush-page +code-va+)
(clean)
;; The code page also mapped to be written: an exclusive store there changes code that has run
(map-page (+ +data-va+ 4096) +code-lin+ +rw+)
(code #x100 (mov 5 1) +svc+)
(go-at (+ +code-va+ #x100))
(code 0 #x885f7c20 #x88027c23 +svc+)    ; LDXR W0, [X1]; STXR W2, W3, [X1]
(setf (reg 1) (+ +data-va+ 4096 #x100) (reg 3) (mov 5 2))
(go-at +code-va+)
(let ((status (reg 2)))
  (go-at (+ +code-va+ #x100))
  (check "an exclusive store into translated code is seen" (and (= status 0) (= (reg 5) 2))))
(clean)
(map-page (+ +data-va+ 4096) +code-lin+ +rw+)
(code #x100 (mov 5 1) +svc+)
(go-at (+ +code-va+ #x100))
(code #x1000 #x0d008025 +svc+)          ; ST1 {V5.S}[0], [X1]
(setf (reg 1) (+ +data-va+ 4096 #x100) (m64 (+ +regs+ 288 (* 16 5))) (mov 5 2))
(go-at (+ +code-va+ #x1000))
(go-at (+ +code-va+ #x100))
(check "and an ST1" (= (reg 5) 2))
(clean)
;; So is a compare-and-swap that also acquires, though it has a load's bit, and other atomics; kwemu runs all of them there
(loop for (name word) in '(("CASA" #x88e67c28) ("CASPA" #x08667c28) ("SWPA" #xb8a8802a) ("LDADDAL" #xb8eb002a))
      ;; W6 (and W7) for W8 (and W9) at X1; W8 there; W11 added, 0x20: what loads 2 instead of 1
      do (clean)
         (map-page (+ +data-va+ 4096) +code-lin+ +rw+)
         (code #x100 (mov 5 1) +svc+)
         (go-at (+ +code-va+ #x100))
         (code #x1000 word +svc+)       ; in another page: the one written is not looked at for it
         (setf (reg 1) (+ +data-va+ 4096 #x100) (reg 6) (mov 5 1) (reg 7) +svc+ (reg 8) (mov 5 2) (reg 9) +svc+ (reg 11) (- (mov 5 2) (mov 5 1)))
         (go-at (+ +code-va+ #x1000))
         (go-at (+ +code-va+ #x100))
         (check (format nil "and a ~a" name) (= (reg 5) 2)))
;; A pair's load of one register twice is kwemu's, but no store
(clean)
(map-page (+ +data-va+ 4096) (+ +code-lin+ 4096) +rw+)
(code #x1000 (mov 5 1) +svc+ 7 0)
(go-at (+ +code-va+ #x1000))
(code 0 #xc87f1425 +svc+)               ; LDXP X5, X5, [X1]
(go-at (+ +code-va+ 4))                 ; the page's old translations go now
(setf (reg 1) (+ +data-va+ 4096))
(let ((dropped (stat :dropped)))
  (go-at +code-va+)
  (check "LDXP drops no translations" (and (= (reg 5) (m64 (+ +code-lin+ #x1008))) (= dropped (stat :dropped)))))
(clean)
;; A counter, as a lock's or an atomic's: LDAXR, ADD, STLXR, CBNZ back, SUBS, B.NE back, SVC
(code 0 #xc85ffc20 #x91000400 #xc802fc20 #x35ffffa2 #xf1000463 #x54ffff61 +svc+)
(setf (reg 1) +data-va+ (reg 3) 10000)
(let ((native (stat :native)) (kwemu (stat :kwemu)))
  (go-at +code-va+ 100000)
  (check "a loop of exclusives is translated, and counts" (and (= (m64 +data-lin+) 10000) (> (- (stat :native) native) 59000) (< (- (stat :kwemu) kwemu) 50))))

;;; ---- FPCR: the guest's while its code runs, the host's in Lisp ----

(defun modes () (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow) (sb-int:get-floating-point-modes)))
(clean)
;; v0 += v1, for ever, rounding up
(code 0 #x1e612800 #x17ffffff)
(flet ((sum (fn budget)
         (setf (pc) +code-va+ (m64 (+ +regs+ 288)) 0 (m64 (+ +regs+ 304)) #x3fb999999999999a
               (m32 (+ +regs+ 268)) (ash 1 22) (m32 (+ +regs+ 272)) 0)
         (hot)
         (list (run fn budget) (m64 (+ +regs+ 288)) (m32 (+ +regs+ 268)) (m32 (+ +regs+ 272)))))
  (let ((modes (modes)) (budget 60000000) (gcs 0) (interrupts 0) (done nil) (me sb-thread:*current-thread*))
    (check "what floating point leaves in FPCR and FPSR" (equal (sum **kwemu** 1000) (sum #'direct-run 1000)))
    (check "the host's FPCR is back" (equal modes (modes)))
    (let ((quiet (sum #'direct-run budget)))
    (let* ((th (sb-thread:make-thread
                (lambda ()
                  (loop until done
                        do (sb-ext:gc) (incf gcs)
                           (sb-thread:interrupt-thread me (lambda () (incf interrupts)))
                           (sleep 0.002)))))
           (disturbed (loop for i from 1 to 300 ; on a busy machine the other thread gets few turns
                              collect (sum #'direct-run budget) until (and (>= i 5) (> gcs 5) (> interrupts 5)))))
      (setf done t)
      (sb-thread:join-thread th)
      (check (format nil "~d collections and ~d interrupts meanwhile do not change the guest's sum" gcs interrupts)
             (and (> gcs 5) (> interrupts 5) (every (lambda (d) (equal d quiet)) disturbed)))
      (check "nor the host's FPCR" (equal modes (modes))))
    ;; The host's own rounding: unlike the guest's, and back whichever way the machine code is left
    (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
      (sb-int:set-floating-point-modes :rounding-mode :zero)
      (let ((before (sb-vm:floating-point-modes)) (thrown 0) (kept 0) (host-seen 0))
        (check "a host that rounds another way does not change the guest" (equal (sum #'direct-run budget) quiet))
        (check "and rounds so afterwards" (= before (sb-vm:floating-point-modes)))
        (loop repeat 40
              do (let ((th (sb-thread:make-thread
                            (lambda ()
                              (sleep 0.003)
                              (sb-thread:interrupt-thread
                               me (lambda ()
                                    (unless (= before (sb-vm:floating-point-modes)) (incf host-seen))
                                    (throw 'out :thrown)))))))
                   (when (eq :thrown (catch 'out (sum #'direct-run (ash 1 40)))) (incf thrown))
                   (sb-thread:join-thread th)
                   (when (and (= before (sb-vm:floating-point-modes)) (= 0 (st64 +misc-fp+))) (incf kept))))
        (check (format nil "nor when an interrupt throws out of it (~d of 40 thrown, ~d with the guest's modes)" thrown host-seen)
               (and (= thrown kept 40) (> host-seen 0)))
        ;; Entered again and again, so that some throws come while the guest's FPCR is being put in place
        (code 0 #x1e612800 +svc+)
        (let ((wrong 0) (thrown 0) (n 1500))
          (loop repeat n
                do (let* ((ready nil)
                          (th (sb-thread:make-thread
                               (lambda ()
                                 (loop until ready)
                                 (let ((until (+ (get-internal-real-time) (rnd 300)))) (loop while (< (get-internal-real-time) until)))
                                 (sb-thread:interrupt-thread me (lambda () (throw 'out :thrown)))))))
                     (when (eq :thrown (catch 'out
                                         (setf (m32 (+ +regs+ 268)) (ash 1 22) ready t)
                                         (hot)
                                         (loop (setf (pc) +code-va+) (run #'direct-run 100))))
                       (incf thrown))
                     (sb-thread:join-thread th)
                     (unless (and (= before (sb-vm:floating-point-modes)) (= 0 (st64 +misc-fp+)))
                       (incf wrong)
                       (setf (st64 +misc-fp+) 0 (sb-vm:floating-point-modes) before))))
          (check (format nil "at whatever moment (~d of ~d thrown, ~d left the guest's)" thrown n wrong)
                 (and (= thrown n) (= wrong 0)))))
      (sb-int:set-floating-point-modes :rounding-mode :nearest)))))

;;; ---- The guest's page tables are not trusted ----

(clean)
(check "a page is found" (eql (walk *cpu* (+ +data-va+ 4100) +need-read+) (+ +data-lin+ 4096)))
(check "one not writable is not, for a store" (and (walk *cpu* (+ +data-va+ #x5000) +need-read+)
                                                   (null (walk *cpu* (+ +data-va+ #x5000) +need-write+))))
(check "nothing outside the guest's memory is ever a page"
       (loop for lin in (list *ram-bytes* (ash 1 32) (ash 1 40) (ash (1- (ash 1 44)) 12))
             always (progn (map-page +data-va+ lin +rwx+)
                           (notany (lambda (need) (walk *cpu* +data-va+ need)) (list +need-read+ +need-write+ +need-exec+)))))
(check "nor a table there"
       (loop for table in (list *ram-bytes* (ash 1 40) (ash (1- (ash 1 44)) 12) (- (ash 1 64) 4096))
             always (progn (setf (m64 (+ *cpu* 8)) table) (null (walk *cpu* +data-va+ +need-read+)))))
(set-pgd)
(check "nor with a physical base past it"
       (prog1 (loop for base in (list *ram-bytes* (ash 1 63) (- (ash 1 64) 4096) 2048)
                    always (progn (setf (m64 *cpu*) base) (null (walk *cpu* +code-va+ +need-exec+))))
         (setf (m64 *cpu*) 0)))
(check "registers outside it are refused" (handler-case (progn (direct-run *cpu* (- *ram-bytes* 16)) nil) (error () t)))

;;; ---- Installing code ----

;; Thrown out of at any moment of it: the code that is there, on the same page of the host, still runs
(clean)
(reset-code)
(code 0 (mov 1 7) +svc+)
(go-at +code-va+)
(let ((me sb-thread:*current-thread*) (thrown 0) (wrong 0) (n 500) (pos **code-pos**))
  (loop repeat n
        do (let* ((ready nil)
                  (th (sb-thread:make-thread
                       (lambda ()
                         (loop until ready)
                         (let ((until (+ (get-internal-real-time) (rnd 100)))) (loop while (< (get-internal-real-time) until)))
                         (sb-thread:interrupt-thread me (lambda () (throw 'out :thrown)))))))
             (fill **w** #xd503201f)
             (when (eq :thrown (catch 'out
                                 (setf ready t)
                                 (loop (setf **code-pos** pos) (install-code 16))))
               (incf thrown))
             (sb-thread:join-thread th)
             (setf (reg 1) 0)
             (handler-case (go-at +code-va+) (error () nil))
             (unless (= (reg 1) 7) (incf wrong))))
  (check (format nil "code still runs after a throw out of installing more (~d of ~d thrown, ~d wrong)" thrown n wrong)
         (and (= thrown n) (= wrong 0))))

;;; ---- The code area full ----

(clean)
(reset-code)
(let ((bytes (shiftf **code-bytes** (* 4 (+ **code-pos** 8192 2000)))) (resets (stat :resets)) (wrong 0))
  (loop repeat 1000
        do (let ((n (rnd 65536)))
             (code 0 (mov 1 n) #x91000421 (b 8 #x40))
             (code #x40 (b #x40 #x1000))
             (code #x1000 +svc+)
             (flush-page +code-va+)
             (setf (reg 1) 0)
             (go-at +code-va+)
             (go-at +code-va+)          ; linked
             (unless (= (reg 1) (1+ n)) (incf wrong))))
  (setf **code-bytes** bytes)
  (check "the code area is emptied when it is full, and the guest goes on" (and (> (stat :resets) (1+ resets)) (zerop wrong))))

(clean)
(reset-code)
(let ((resets (stat :resets)) (wrong 0))
  (loop for i from 0 below 9000
        do (let ((lin (+ +tables+ #x100000 (* 4096 (mod i 9000)))) (va (+ +code-va+ #x2000)))
             (map-page va lin +rx+)
             (setf (m32 lin) (mov 1 (logand i 65535)) (m32 (+ lin 4)) +svc+)
             (flush-page va)
             (go-at va)
             (unless (= (reg 1) (logand i 65535)) (incf wrong))))
  (check "pages with translations are bounded" (and (= wrong 0) (= (stat :resets) (1+ resets)) (<= **npages** +max-pages+))))
(clean)
(code 0 (mov 1 3) +svc+)
(loop for i below 5000
      do (let ((va (+ #x10000000 (* i 4096)))) (map-page va +code-lin+ +rx+) (go-at va)))
(check "and so are one page's blocks" (<= (cp-count (page-at +code-lin+)) +max-page-blocks+))

(check "no block was refused" (= 0 (stat :refused)))

;;; ---- What checks the machine code (src/verify.lisp) ----

(defun translated (&rest words)
  "Translate words as the block at +code-va+, into **w**; its instructions"
  (setf **at** **code-pos**)
  (translate-block +code-va+ (length words) (lambda (k) (nth k words))))
(defun word-at (test &key (from 2) (nth 0))
  (loop for i from from below **pos** when (and (funcall test (aref **w** i)) (minusp (decf nth))) return i finally (error "no such word")))
(defun one-of (mask value) (lambda (w) (= (logand w mask) value)))
(defmacro emitted (&body body)
  "The word body emits"
  `(let ((pos **pos**) (w (aref **w** 0))) (setf **pos** 0) ,@body (prog1 (aref **w** 0) (setf (aref **w** 0) w **pos** pos))))

(let* ((ldr-read (emitted (ldp-x +t3+ +t1+ +t1+ +tlb+))) (ldr-write (emitted (ldp-x +t3+ +t1+ +t1+ (+ +tlb+ 16))))
       (adds (one-of #xffe0fc00 #x8b000000)) (tag-check (one-of #xff00001f (logior #xb5000000 +t3+)))
       (access (one-of #x3b200c00 #x38200800)) (exit-reason (one-of #xff80001f (logior #xd2800000 +t0+)))
       (memory '(#xf9400458 #xf9000883 #x8b000230)) ; ldr x24, [x2, #8]; str x3, [x4, #16]; add x16, x17, x0
       (nop (emitted (mov-reg 0 0))))
  (labels ((put-at (i w) (setf (aref **w** i) w))
           (fields (w &rest changes) (loop for (byte v) on changes by #'cddr do (setf w (dpb v byte w))) w)
           (rd (r) (list (byte 5 0) r)) (rn (r) (list (byte 5 5) r)) (rm (r) (list (byte 5 16) r))
           (put-all (old new) (loop for i below **pos** when (= (aref **w** i) old) do (put-at i new)))
           (entry (off) (emitted (ldp-x +t3+ +t1+ +t1+ (+ +tlb+ off))))
           (change (test &rest changes) (let ((i (word-at test))) (put-at i (apply #'fields (aref **w** i) (reduce #'append changes)))))
           (exits (&optional (reason nil)) ; the words before a branch to stub-exit, its reason among them
             (loop for i from 2 below **pos**
                   when (and (is (aref **w** i) #xfc000000 #x14000000) (= (+ **at** i (sext (ldb (byte 26 0) (aref **w** i)) 26)) **stub-exit**)
                             (or (null reason) (= reason (ldb (byte 3 5) (aref **w** (1- i))))))
                     return i
                   finally (error "no such exit"))))
    (loop for (name words change) in
          `(("an access at the address itself" ,memory ,(lambda () (change access (rm +t0+))))
            ("an access through a guest's register" ,memory ,(lambda () (change access (rn 2))))
            ("the offset of another address" ,memory ,(lambda () (change (one-of #xfffffc1f (logior #x92402c00 +t2+)) (rn 3))))
            ("a load by an entry for stores" ,memory ,(lambda () (put-all ldr-read ldr-write) (put-all (entry 32) (entry 48))))
            ("a store by an entry for loads" ,memory ,(lambda () (put-all ldr-write ldr-read) (put-all (entry 48) (entry 32))))
            ("an access without the check of the tag" ,memory ,(lambda () (put-at (word-at tag-check) nop)))
            ("one that goes on where the tag differs" ,memory ,(lambda () (let ((i (word-at tag-check))) (put-at i (logxor (aref **w** i) (ash 1 24))))))
            ("a tag compared with the first byte's page only" ,memory
             ,(lambda () (put-at (word-at (one-of #xffffffff (emitted (add-imm +t2+ +t0+ 7)))) (emitted (add-imm +t2+ +t0+ 3)))))
            ("a TLB set outside the TLB" ,memory ,(lambda () (change (one-of #xffe0001f (logior #xd3400000 (ash 0 21) +t1+)) (list (byte 6 10) 40))))
            ("the second way of the other kind" ,memory
             ,(lambda () (put-all (entry 32) (entry 48))))
            ("a page of the TLB for the guest to see" ,memory ,(lambda () (put-at (1+ (word-at (one-of #xffffffff ldr-read))) (emitted (mov-reg 0 +t1+)))))
            ("one for its memory" ,memory ,(lambda () (change (one-of #x3b600c00 #x38200800) (rd +t1+))))
            ("one for its flags" ,memory ,(lambda () (put-at (1+ (word-at (one-of #xffffffff ldr-read))) (emitted (msr-nzcv +t1+)))))
            ("the state's address for it to see" ,memory ,(lambda () (change adds (rn +st+))))
            ("it added to a product" (#x9b020c20) ,(lambda () (change (one-of #xffe08000 #x9b000000) (list (byte 5 10) +st+))))
            ("it in a V register" (#x9e670020) ,(lambda () (change (one-of #xfffffc00 #x9e670000) (rn +st+))))
            ("it in both halves of one" (#x4e080c20) ,(lambda () (change (one-of #xfffffc00 #x4e080c00) (rn +st+))))
            ("it in one element" (#x4e081c20) ,(lambda () (change (one-of #xfffffc00 #x4e081c00) (rn +st+))))
            ("it in a CRC32" (#x1ac24020) ,(lambda () (change (one-of #x7fe0e000 #x1ac04000) (rn +st+))))
            ("and as its second" (#x1ac24020) ,(lambda () (change (one-of #x7fe0e000 #x1ac04000) (rm +st+))))
            ("a CRC32 of eight bytes by its short form" (#x1ac24020) ,(lambda () (change (one-of #x7fe0e000 #x1ac04000) (list (byte 2 10) 3))))
            ("a V register's element in x28" (#x4e083c20) ,(lambda () (change (one-of #xfffffc00 #x4e083c00) (rd 28))))
            ("what is left of the budget too" ,memory ,(lambda () (change adds (rn +left+))))
            ("x28 written" ,memory ,(lambda () (change adds (rd 28))))
            ("x18 read" ,memory ,(lambda () (change adds (rm 18))))
            ("the state's address changed" ,memory ,(lambda () (change adds (rd +st+))))
            ("sp changed" (#x91000420) ,(lambda () (change (one-of #xffc00000 #x91000000) (rd 31))))
            ("a load from sp" ,memory ,(lambda () (put-at (word-at adds) #xf94003e0)))
            ("a load from anywhere" ,memory ,(lambda () (put-at (word-at adds) #xf9400020)))
            ("a store anywhere" ,memory ,(lambda () (put-at (word-at adds) #xf9000020)))
            ("an atomic access" ,memory ,(lambda () (put-at (word-at adds) #xf8200020)))
            ("a store through a structure's instruction" ,memory ,(lambda () (put-at (word-at adds) #x4c007020)))
            ("a load of a host's word in the state" ,memory ,(lambda () (put-at (word-at adds) (emitted (ldr-imm 3 0 +st+ +misc-vregs+)))))
            ("a store into the TLB" ,memory ,(lambda () (put-at (word-at adds) (emitted (str-imm 3 0 +st+ +tlb+)))))
            ("the interrupt word's address for the guest" ,memory ,(lambda () (put-at (word-at adds) (emitted (ldr-imm 3 0 +st+ +misc-irq+)))))
            ("the slot of a register with a home" ,memory ,(lambda () (change (one-of #xffe00c00 #xf8000000) (list (byte 9 12) 256))))
            ("no charge" ,memory ,(lambda () (put-at 0 (emitted (add-imm +left+ +left+ 0)))))
            ("a charge of one less" ,memory ,(lambda () (decf (aref **w** 0) (ash 1 10))))
            ("no test of the charge" ,memory ,(lambda () (put-at 1 nop)))
            ("one the other way" ,memory ,(lambda () (setf (ldb (byte 1 24) (aref **w** 1)) 0)))
            ("one that goes to the block's start" ,memory ,(lambda () (setf (ldb (byte 14 5) (aref **w** 1)) (ldb (byte 14 0) -1))))
            ("one that goes on in the block" ,memory ,(lambda () (setf (ldb (byte 14 5) (aref **w** 1)) 1)))
            ("all of the charge given back" ,memory ,(lambda () (put-at (word-at adds) (emitted (add-imm +left+ +left+ 3)))))
            ("more of it taken" ,memory ,(lambda () (put-at (word-at adds) (logior #xd1000400 (ash +left+ 5) +left+))))
            ("a loop past the charge" ,memory ,(lambda () (let ((i (word-at adds))) (put-at i (logior #x14000000 (ldb (byte 26 0) (- 2 i)))))))
            ("a loop of a conditional branch" ,memory ,(lambda () (let ((i (word-at adds))) (put-at i (logior #x54000000 (ash (ldb (byte 19 0) (- 2 i)) 5))))))
            ("a branch past the block" ,memory ,(lambda () (let ((i (word-at adds))) (put-at i (logior #x14000000 (- **pos** i))))))
            ("a branch into the middle of a stub" ,memory ,(lambda () (incf (aref **w** (exits)))))
            ("a conditional one past the block" ,memory ,(lambda () (let ((i (word-at adds))) (put-at i (logior #x54000000 (ash (- **pos** i) 5))))))
            ("the end of the block with no branch" ,memory ,(lambda () (put-at (1- **pos**) nop)))
            ("a branch to where the guest says" ,memory ,(lambda () (put-at (word-at adds) #xd61f0000)))
            ("a call" ,memory ,(lambda () (put-at (word-at adds) #x94000001)))
            ("an SVC" ,memory ,(lambda () (put-at (word-at adds) +svc+)))
            ("a system register" ,memory ,(lambda () (put-at (word-at adds) #xd51bd040))) ; the host's TPIDR_EL0
            ("a link slot of another block" ,memory ,(lambda () (incf (aref **w** (1- (word-at (one-of #xffe0fc00 #xf8607800)))) (ash 2 5))))
            ("the word past a link slot's address" ,memory ,(lambda () (incf (aref **w** (1- (word-at (one-of #xffe0fc00 #xf8607800)))) (ash 1 5))))
            ("a miss that names no instruction of the block" ,memory ,(lambda () (setf (aref **w** (- (exits +exit-miss+) 3)) (emitted (mov-const +t1+ 0)))))
            ("one that gives back too much" ,memory ,(lambda () (incf (aref **w** (1- (exits +exit-miss+))) (ash 1 (+ 5 3)))))
            ("an exit for a reason of the guest's" (,+svc+) ,(lambda () (put-at (1- (exits +exit-syscall+)) (emitted (mov-reg +t0+ 0)))))
            ("one for no reason Lisp knows" (,+svc+) ,(lambda () (setf (ldb (byte 3 5) (aref **w** (1- (exits +exit-syscall+)))) 7)))
            ("an exit by budget that gives back less" ,memory ,(lambda () (decf (aref **w** (1- (exits +exit-budget+))) (ash 1 (+ 5 3)))))
            ("the exit after a charge that was too much for another reason" ,memory
             ,(lambda () (setf (aref **w** (1- (exits +exit-budget+))) (emitted (mov-const +t0+ +exit-irq+)))))
            ("a dispatch there" ,memory ,(lambda () (incf (aref **w** (exits +exit-budget+)) (- **stub-dispatch** **stub-exit**))))
            ("a jump to an address of the host's" (#xd61f0020) ,(lambda () (change (one-of #xffe0ffff (logior #xaa0003e0 +t1+)) (rm +st+))))
            ("floating point without the guest's FPCR" (#x1e622820) ,(lambda () (put-at (word-at (one-of #xff00001f (logior #xb4000000 +t0+))) nop)))
            ("FPCR as the guest says" (#xd51b4401 #x1e622820) ,(lambda () (put-at (word-at (one-of #xfffffc1f (logior #x120a1000 +t2+))) (emitted (mov-reg +t2+ 1))))))
          do (let ((n (apply #'translated words)))
               (if (or (/= n (length words)) (verify-block n))
                   (check (format nil "~a: the block itself is refused: ~a" name (verify-block n)) nil)
                   (progn (funcall change)
                          (check (format nil "refused: ~a" name) (verify-block n))
                          (when (sb-posix:getenv "DIRECT_TEST_REASONS") (format t "       ~a~%" (verify-block n)))))))))

;;; Blocks put together by hand: each passes as it should be, and not with what is wrong in it
(flet ((by-hand (body)
         (setf **pos** 0 **at** **code-pos** **block-pc** +code-va+ **k** 0 **n** 3 **links** '() **cold** '())
         (put (logior #xd1000c00 (ash +left+ 5) +left+))
         (put (logior #xb7f80000 +left+))
         (later (lambda () (exit-at +code-va+ (exit-word +exit-budget+ :refund 3))))
         (funcall body)
         (exit-at (+ +code-va+ 4) +exit-syscall+)
         (loop while **cold** do (destructuring-bind (branch . fn) (pop **cold**) (patch branch **pos**) (funcall fn)))
         (verify-block 3)))
  (macrolet ((hand (name &body body) ; (wrong x): only in the one to be refused; (right x): only in the other
               `(let ((good (by-hand (lambda () (macrolet ((wrong (x) (declare (ignore x)) nil) (right (x) x)) ,@body))))
                      (bad (by-hand (lambda () (macrolet ((wrong (x) x) (right (x) (declare (ignore x)) nil)) ,@body)))))
                  (check (format nil "by hand, refused: ~a" ,name) (and (null good) bad))
                  (when good (format t "       as it should be: ~a~%" good))
                  (when (sb-posix:getenv "DIRECT_TEST_REASONS") (format t "       ~a~%" bad)))))
    (flet ((load-fp ()
             (ldr-imm 3 +t0+ +st+ +misc-fp+) (cbz-x +t0+)
             (let ((back **pos**)) (later (lambda () (adr-back +t1+ back) (b-to-stub **stub-fp-load**)))))
           (ldp-at-t1 (a b &optional (off 0)) (ldp-x a b +t1+ off))
           (ldr-at-t1 (d) (put (logior #xf8606800 (ash +t2+ 16) (ash +t1+ 5) d))))
      (hand "a pair at a page checked for another address"
            (mov-reg +t0+ 2) (tlb-check nil 4) (wrong (mov-reg +t0+ 3)) (insert-page-offset +t1+ +t0+) (ldp-at-t1 5 6))
      (hand "one register at the offset of another address"
            (mov-reg +t0+ 2) (tlb-check nil 3) (wrong (mov-reg +t0+ 3)) (page-offset +t2+ +t0+) (ldr-at-t1 5))
      (hand "a pair at the page's start" (mov-reg +t0+ 2) (tlb-check nil 4) (right (insert-page-offset +t1+ +t0+)) (ldp-at-t1 5 6))
      (flet ((ld1 (registers &optional (rn +t1+)) (put (logior #x4c400000 (ash (ecase registers (1 7) (2 10) (3 6) (4 2)) 12) (ash rn 5) 5)))
             (st1-element (scale) (put (logior #x0d000000 (ash (ecase scale (0 0) (2 #x80) (3 #x84)) 8) (ash +t1+ 5) 5))))
        (hand "a structure at a page checked for another address"
              (mov-reg +t0+ 2) (tlb-check nil 6) (wrong (mov-reg +t0+ 3)) (insert-page-offset +t1+ +t0+) (ld1 4))
        (hand "a structure at the page's start" (mov-reg +t0+ 2) (tlb-check nil 6) (right (insert-page-offset +t1+ +t0+)) (ld1 4))
        (hand "one of more registers than were checked"
              (mov-reg +t0+ 2) (tlb-check nil 5) (insert-page-offset +t1+ +t0+) (wrong (ld1 3)) (right (ld1 2)))
        (hand "one register more than was checked"
              (mov-reg +t0+ 2) (tlb-check nil 4) (insert-page-offset +t1+ +t0+) (wrong (ld1 2)) (right (ld1 1)))
        (hand "one that stores at a page checked for loads"
              (mov-reg +t0+ 2) (tlb-check nil 6) (insert-page-offset +t1+ +t0+) (wrong (st1-element 0)) (right (ld1 4)))
        ;; Every one of them, with a check of half the bytes
        (let ((n 0) (wrong '()))
          (dotimes (i (ash 1 10))
            (let* ((w (logior #x0c000005 (ash (ldb (byte 1 9) i) 30) (ash (ldb (byte 1 8) i) 24) (ash (ldb (byte 1 7) i) 22)
                              (ash (ldb (byte 1 6) i) 21) (ash (ldb (byte 6 0) i) 10)))
                   (bytes (structure-bytes w)))
              (when bytes
                (let ((size (integer-length (1- bytes))))
                  (flet ((refused (size)
                           (by-hand (lambda () (mov-reg +t0+ 2) (tlb-check (not (logbitp 22 w)) size) (insert-page-offset +t1+ +t0+) (put (dpb +t1+ (byte 5 5) w))))))
                    (incf n)
                    (when (or (refused size) (and (plusp size) (not (refused (1- size))))) (push w wrong)))))))
          (check (format nil "all ~d structures with the check of their bytes, and with no less~{ ~8,'0x~}" n wrong) (and (= n 378) (null wrong))))
        (hand "a larger element than was checked"
              (mov-reg +t0+ 2) (tlb-check t 2) (insert-page-offset +t1+ +t0+) (wrong (st1-element 3)) (right (st1-element 2)))
        (hand "a structure at an address of the guest's"
              (mov-reg +t0+ 2) (tlb-check nil 6) (insert-page-offset +t1+ +t0+) (wrong (ld1 4 2)) (right (ld1 4)))
        (hand "one that moves its address"
              (mov-reg +t0+ 2) (tlb-check nil 6) (insert-page-offset +t1+ +t0+) (wrong (put (logior #x4cdf2005 (ash +t1+ 5)))) (right (ld1 4)))
        (hand "one with a register to move it by, and none of its other bits"
              (mov-reg +t0+ 2) (tlb-check nil 6) (insert-page-offset +t1+ +t0+) (wrong (put (logior #x4c432005 (ash +t1+ 5)))) (right (ld1 4))))
      ;; Atomics: LDADD Ws, Wt and CAS Ws, Wt at t1
      (flet ((ldadd (rs rt &optional (rn +t1+)) (put (logior #xb8200000 (ash rs 16) (ash rn 5) rt)))
             (cas (rs rt &optional (rn +t1+)) (put (logior #x88a07c00 (ash rs 16) (ash rn 5) rt))))
        (macrolet ((at-host ((write size) &body body) `(progn (mov-reg +t0+ 2) (tlb-check ,write ,size) (insert-page-offset +t1+ +t0+) (align-down +t1+ +t1+ 2) ,@body)))
          (hand "an atomic addition at a page checked for loads" (at-host ((or (right t) (wrong nil)) 2) (ldadd 3 4)))
          (hand "and a CAS" (at-host ((or (right t) (wrong nil)) 2) (cas 3 4)))
          (hand "one of more bytes than were checked" (at-host (t (or (wrong 1) (right 2))) (ldadd 3 4)))
          (hand "a CAS of more" (at-host (t (or (wrong 1) (right 2))) (cas 3 4)))
          (hand "an addition at an address of the guest's" (at-host (t 2) (wrong (ldadd 3 4 2)) (right (ldadd 3 4))))
          (hand "a CAS at one" (at-host (t 2) (wrong (cas 3 4 2)) (right (cas 3 4))))
          (hand "an addition of a host's address" (at-host (t 2) (wrong (ldadd +t1+ 4)) (right (ldadd 3 4))))
          (hand "one of the state's" (at-host (t 2) (wrong (ldadd +st+ 4)) (right (ldadd 3 4))))
          (hand "a CAS that compares with one" (at-host (t 2) (wrong (cas +t1+ 4)) (right (cas 3 4))))
          (hand "and one that stores one" (at-host (t 2) (wrong (cas 3 +st+)) (right (cas 3 4))))
          (hand "an addition that writes x28" (at-host (t 2) (wrong (ldadd 3 28)) (right (ldadd 3 4))))
          (hand "one that writes the budget" (at-host (t 2) (wrong (ldadd 3 +left+)) (right (ldadd 3 4))))
          (dolist (g '(18 25 26 29))
            (hand (format nil "an addition that writes x~d" g) (at-host (t 2) (wrong (ldadd 3 g)) (right (ldadd 3 4))))
            (hand (format nil "a CAS that does" ) (at-host (t 2) (wrong (cas g 4)) (right (cas 3 4)))))
          (hand "one of 64 bytes (LD64B)" (at-host (t 2) (wrong (put (logior #xf83fd004 (ash +t1+ 5)))) (right (ldadd 3 4))))
          (hand "a CAS with another field" (at-host (t 2) (wrong (put (logior #x88a37804 (ash +t1+ 5)))) (right (cas 3 4))))
          (hand "an atomic at an address that may not be aligned"
                (mov-reg +t0+ 2) (tlb-check t 2) (insert-page-offset +t1+ +t0+) (right (align-down +t1+ +t1+ 2)) (ldadd 3 4))
          (hand "one of eight bytes aligned to four"
                (mov-reg +t0+ 2) (tlb-check t 3) (insert-page-offset +t1+ +t0+) (wrong (align-down +t1+ +t1+ 2)) (right (align-down +t1+ +t1+ 3))
                (put (logior #xf8230004 (ash +t1+ 5))))
          (hand "a host's address without its upper bits" ; AND #0xfff
                (at-host (t 2) (wrong (put (logior #x92402c00 (ash +t1+ 5) +t1+))) (ldadd 3 4)))
          (hand "one without a bit in the middle"
                (mov-reg +t0+ 2) (tlb-check t 2) (insert-page-offset +t1+ +t0+)
                (wrong (put (logior #x92400000 (ash 62 16) (ash 60 10) (ash +t1+ 5) +t1+))) (right (align-down +t1+ +t1+ 2)) (ldadd 3 4))
          (hand "one before the offset in the page is there"
                (mov-reg +t0+ 2) (tlb-check t 0) (right (insert-page-offset +t1+ +t0+)) (put (logior #x38230004 (ash +t1+ 5))))
          (hand "one at a page checked for another address"
                (mov-reg +t0+ 2) (tlb-check t 0) (wrong (mov-reg +t0+ 3)) (insert-page-offset +t1+ +t0+) (put (logior #x38230004 (ash +t1+ 5))))
          (let ((isa **isa**))
            (hand "one where the kernel has turned them off"
                  (at-host (t 2) (wrong (setf **isa** (logandc2 isa (ash 1 +isa-lse+)))) (right (setf **isa** isa)) (ldadd 3 4)))
            (setf **isa** isa))
          (hand "a CASP, whose registers nobody looks at" (at-host (t 3) (wrong (put (logior #x08247c06 (ash +t1+ 5)))) (right (cas 3 4))))
          (hand "an atomic of floating point" (at-host (t 2) (wrong (put (logior #xbc230004 (ash +t1+ 5)))) (right (ldadd 3 4))))))
      (hand "a pair of loads further on" (mov-reg +t0+ 2) (tlb-check nil 6) (insert-page-offset +t1+ +t0+) (wrong (ldp-at-t1 5 6 16)) (right (ldp-at-t1 5 6)))
      (hand "a zeroing store past what was checked"
            (mov-reg +t0+ 2) (tlb-check t 6) (insert-page-offset +t1+ +t0+) (wrong (stp-x +zr+ +zr+ +t1+ 64)) (right (stp-x +zr+ +zr+ +t1+ 48)))
      (hand "and one before it" (mov-reg +t0+ 2) (tlb-check t 6) (insert-page-offset +t1+ +t0+) (wrong (stp-x +zr+ +zr+ +t1+ -16)))
      (hand "a pair into one register" (mov-reg +t0+ 2) (tlb-check nil 4) (insert-page-offset +t1+ +t0+) (wrong (ldp-at-t1 5 5)) (right (ldp-at-t1 5 6)))
      (hand "a check that a branch passes over"
            (mov-reg +t0+ 2) (cbz-x 3)
            (let ((branch (1- **pos**)))
              (right (patch branch **pos**))
              (tlb-check nil 3)
              (wrong (patch branch **pos**)))
            (page-offset +t2+ +t0+) (ldr-at-t1 5))
      (hand "two checks that meet, one of fewer bytes"
            (mov-reg +t0+ 2) (cbz-x 3)
            (let ((branch (1- **pos**)))
              (tlb-check nil 3)
              (put #x14000000)
              (let ((over (1- **pos**)))
                (patch branch **pos**)
                (wrong (tlb-check nil 0))
                (right (tlb-check nil 3))
                (patch over **pos**)))
            (page-offset +t2+ +t0+) (ldr-at-t1 5))
      (hand "a TLB set past the last"
            (mov-reg +t0+ 2) (add-imm +t2+ +t0+ 7) (ubfx +t1+ +t0+ 12 +tlb-bits+) (add-reg +t1+ +st+ +t1+ 6)
            (wrong (ldp-x +t3+ +t1+ +t1+ (+ +tlb+ 64))) (right (ldp-x +t3+ +t1+ +t1+ +tlb+)))
      (hand "a tag compared with another register's page"
            (mov-reg +t0+ 2) (right (add-imm +t2+ +t0+ 7)) (wrong (mov-reg +t2+ 3))
            (ubfx +t1+ +t0+ 12 +tlb-bits+) (add-reg +t1+ +st+ +t1+ 6) (ldp-x +t3+ +t1+ +t1+ +tlb+) (eor-lsr +t3+ +t3+ +t2+ 12))
      (hand "a link slot that is another's on one way there"
            (push +code-va+ **links**)
            (mov-const +t1+ (+ (ash +links+ -3) (* 2 **nlinks**)))
            (cbz-x 3)
            (let ((branch (1- **pos**)))
              (wrong (mov-const +t1+ 0)) (right (mov-reg 5 5))
              (patch branch **pos**))
            (put (logior #xf8607800 (ash +t1+ 16) (ash +st+ 5) +t0+))
            (br +t0+))
      (flet ((slot-of (link) (mov-const +t1+ (+ (ash +links+ -3) (* 2 (+ **nlinks** link)))) (put (logior #xf8607800 (ash +t1+ 16) (ash +st+ 5) +t0+))))
        (hand "one of two link slots, with a number of the guest's"
              (push +code-va+ **links**) (push +code-va+ **links**)
              (cbz-x 3)
              (let ((branch (1- **pos**)))
                (slot-of 0) (right (br +t0+)) (put #x14000000)
                (let ((over (1- **pos**)))
                  (patch branch **pos**) (slot-of 1) (patch over **pos**)))
              (wrong (mov-reg +t1+ 2)) (br +t0+))
        (hand "the same, the number changed on one way only"
              (push +code-va+ **links**) (push +code-va+ **links**)
              (cbz-x 3)
              (let ((branch (1- **pos**)))
                (slot-of 0) (right (br +t0+)) (put #x14000000)
                (let ((over (1- **pos**)))
                  (patch branch **pos**) (slot-of 1) (wrong (mov-reg +t1+ 2)) (patch over **pos**)))
              (br +t0+)))
      (hand "a miss at a pc between two instructions"
            (cbz-x 3) (let ((off 0)) (wrong (setf off 2)) (exit-at (+ +code-va+ 4 off) (exit-word +exit-miss+ :refund 2)))
            (patch 2 **pos**))
      (hand "a register's slot loaded into nothing" (wrong (put (logior #xf8400000 (ash (ldb (byte 9 0) (slot 16)) 12) (ash +st+ 5) 31))))
      (hand "a pointer of the state's in a guest's register" (wrong (ldr-imm 3 5 +st+ +misc-irq+)) (right (ldr-imm 3 +t0+ +st+ +misc-irq+)))
      (hand "a branch by a bit of the host's" (ldr-imm 3 +t0+ +st+ +misc-irq+)
            (wrong (progn (put (logior #x36000000 +t0+)) (patch (1- **pos**) (1+ **pos**)))) (mov-reg 0 0))
      (hand "stub-fp-load twice"
            (load-fp)
            (wrong (progn (put (logior #x10000040 +t1+)) (b-to-stub **stub-fp-load**))))
      (hand "floating point where one way there passes over stub-fp-load"
            (cbz-x 3)
            (let ((branch (1- **pos**)))
              (right (patch branch **pos**)) (load-fp) (wrong (patch branch **pos**)))
            (put #x1e622820))
      (hand "the same, the other way first"
            (cbz-x 3)
            (let ((branch (1- **pos**)))
              (right (load-fp)) (mov-reg 5 5) (put #x14000000)
              (let ((over (1- **pos**)))
                (patch branch **pos**) (load-fp) (patch over **pos**)))
            (put #x1e622820))
      (hand "a scratch register kept over stub-fp-load" (wrong (mov-reg +t3+ 2)) (load-fp) (right (mov-reg +t3+ 2)) (mov-reg 5 +t3+))
      (hand "all given back, on one way of two"
            (cbz-x 3)
            (let ((branch (1- **pos**)))
              (add-imm +left+ +left+ 1)
              (wrong (add-imm +left+ +left+ 1))
              (patch branch **pos**))
            (add-imm +left+ +left+ 1))
      (hand "the exit by budget from the block" (mov-reg 0 0)
            (wrong (progn (cbz-x 3) (let ((branch (1- **pos**)))
                                      ;; Last, when the charge's test has its target
                                      (setf **cold** (append **cold** (list (cons branch (lambda () (patch branch (1+ (ldb (byte 14 5) (aref **w** 1))))))))))))))))

;;; Two instructions of the guest's that come out as words of the TLB's check, their registers being without a home
(loop for (word host) in '((#xd34c5719 #xd34c5611) (#xb3402f19 #xb3402e11)) ; ubfx x25, x24, #12, #10; bfxil x25, x24, #0, #12
      do (let ((n (translated word)))
           (check (format nil "a guest's ~8,'0x is ~8,'0x, and accepted" word host) (and (= n 1) (find host **w** :end **pos**) (null (verify-block n))))))
(let ((n (translated #xd5033f5f)))
  (check "the exclusive monitor's place is a block's" (null (verify-block n)))
  (setf **monitor** nil)
  (check "but not when it was not found" (verify-block n))
  (setf **monitor** t))

;;; Every kind of instruction on its own, never run: what the translator makes of it is accepted
(let ((made 0) (refused '()) (n (* 5 (env-number "DIRECT_TEST_CASES" 20000))))
  (dotimes (i n)
    (let ((w (if (zerop (rnd 8)) (random-insn (pick *branches*) (rnd 3) 3) (random-word (pick *forms*)))))
      (when (plusp (translated w))
        (incf made)
        (when (verify-block **n**) (pushnew w refused)))))
  (check (format nil "~d translations of one instruction are accepted~{ ~8,'0x~}" made (subseq refused 0 (min 8 (length refused))))
         (and (> made (floor n 3)) (null refused))))

;;; Blocks that are refused are kwemu's, and do the same
(clean)
(let ((n 2000) (refusals 0) (before (stat :refused)))
  (sb-int:encapsulate 'verify-block 'refuse (lambda (f &rest args) (if (zerop (rnd 2)) (progn (incf refusals) '(0 "a test")) (apply f args))))
  (let ((wrong (loop repeat n count (not (compare (append (loop for k below 12 collect (if (< (rnd 6) 1) (random-insn (pick *branches*) k 13) (random-word (pick (cdddr *forms*)))))
                                                          (list +svc+ +svc+))
                                                  (1+ (rnd 200)))))))
    (check (format nil "~d runs with blocks refused at random, as kwemu" n) (and (= wrong 0) (> refusals 1000) (= refusals (- (stat :refused) before)))))
  ;; A branch, with what has no translation behind it, to a store into code that was translated
  (clean)
  (map-page (+ +code-va+ #x2000) (+ +code-lin+ #x2000) +rwx+)
  (code #x2000 (mov 5 1) +svc+)
  (go-at (+ +code-va+ #x2000))
  (sb-int:unencapsulate 'verify-block 'refuse)
  (sb-int:encapsulate 'verify-block 'refuse (lambda (f &rest args) (declare (ignore f args)) '(0 "a test")))
  (code 0 #x14000400 (left-load 1) (left-load 1) (left-load 1)) ; b +0x1000
  (code #x1000 #xd503201f #xb9000022 #x140003fe)       ; nop; str w2, [x1]; b to the page of the code
  (setf (reg 1) (+ +code-va+ #x2000) (reg 2) (mov 5 2))
  (go-at +code-va+)
  (check "nor does a refused branch hide a store into code" (= (reg 5) 2))
  (sb-int:unencapsulate 'verify-block 'refuse)
  (setf (aref **stats** (position :refused *direct-stat-names*)) before))

;;; Machine code with a fault in it. What is refused does not run; what is not refused may do what it likes to the guest,
;;; but nothing to the host: so it runs, and then everything of the host's must be as it was
(defvar *faults* nil "A function that changes the block in **w**")
(defvar *ran-with-fault* 0)
(defun with-fault (verify n &rest rest)
  (declare (ignore rest))
  (or (funcall verify n)
      (when *faults*
        (let ((good (subseq **w** 0 **pos**)))
          (funcall *faults*)
          (cond ((funcall verify n) (replace **w** good))
                ((mismatch **w** good :end1 (length good)) (incf *ran-with-fault*)))
          nil))))
(defun random-fault ()
  (flet ((at () (rnd **pos**)))
    (loop repeat (if (zerop (rnd 4)) 2 1)
          do (let ((i (at)))
               (setf (aref **w** i)
                     (case (rnd 8)
                       (0 (aref **w** (at)))
                       (1 #xd503201f)
                       (2 (random-word (pick *forms*)))
                       (3 (let ((j (at))) (prog1 (aref **w** j) (setf (aref **w** j) (aref **w** i)))))
                       (4 (dpb (pick (list +t0+ +t1+ +t2+ +t3+ +st+ +left+ 31 28)) (byte 5 (pick '(0 5 10 16))) (aref **w** i)))
                       (t (logxor (aref **w** i) (ash 1 (rnd 32))))))))))
(defun kwemu-made-them-p (words budget)
  "Whether kwemu, run as the block was, leaves in these words of *b* what the block left there. It knows no address of the
   host's: a number that looks like one is then the guest's own, as the sum of two others may be. All is put back, and
   nothing flushed, so that what comes after goes on as if this had not been."
  (flet ((put (state)
           (restore state)
           (setf (m64 (+ *cpu* **resv-off**)) (aref state +monitor-word+)
                 (m32 (+ *cpu* **resv-size-off**)) (aref state (1+ +monitor-word+)))))
    (put *before*)
    (run **kwemu** budget)
    (save *a*)
    (put *b*)
    (loop for i in words always (= (aref *a* i) (aref *b* i)))))
(defun host-harmed (budget)
  "What a block that ran with this budget did to the host: nil if nothing"
  (let ((ram (mem-base)) (st (sb-sys:sap-int **st**)) (code (sb-sys:sap-int **code**)))
    (flet ((in-code-p (a) (and (zerop (logand a 3)) (< (1- code) a (+ code (* 4 **code-pos**))))))
      (cond
        ;; Those there are to be had: what the state's words and the TLB hold, the state's own, and the code's
        ((let ((found (loop for i below +state-words+ for v = (aref *b* i)
                            when (and (/= v (aref *before* i))
                                      (or (<= (+ ram +data-lin+) v (+ ram +regs+ #xfff))
                                          (= v (st64 +misc-resv+)) (= v (st64 +misc-resv-size+))
                                          (<= (- st 256) v (+ st +jump+)) (<= code v (+ code (* 4 **code-pos**)))))
                              collect i)))
           (and found (not (kwemu-made-them-p found budget))))
         "an address of the host's in the guest")
        ((not (and (= (st64 +misc-irq+) (+ st +misc-zero+)) (= 0 (st64 +misc-zero+)) (= (st64 +misc-vregs+) (+ ram +regs+ +regs-v+))
                   (= (st64 +misc-resv+) (+ ram *cpu* **resv-off**)) (= (st64 +misc-resv-size+) (+ ram *cpu* **resv-size-off**))
                   (= 0 (st64 +misc-fp+))))
         "the state's own words")
        ((loop for o from +tlb+ below +jump+ by 16 for i from 0
                 thereis (let ((tag (st64 o)) (page (st64 (+ o 8))))
                           (not (if (= tag +no-tag+) (= page 0)
                                    (and (= (logand tag 1023) (ash i -2))
                                         (eql page (let ((lin (walk *cpu* (ash tag 12) (if (oddp i) +need-write+ +need-read+)))) (and lin (+ ram lin)))))))))
         "the TLB")
        ((loop for i below **nlinks** thereis (not (in-code-p (st64 (+ +links+ (* 16 i)))))) "a link")))))

;; What looks for them finds an address, and not a number of the guest's that is the same
(flet ((run-one (&rest words)
         (clean)
         (apply #'code 0 (append words (list +svc+)))
         (random-regs)
         (setf (pc) +code-va+)
         (save *before*)
         (flush-page +code-va+)
         (hot)
         (run #'direct-run 100)
         (save *b*)
         (host-harmed 100)))
  (let* ((*random* (make-random-state *random*)) ; the cases below stay those of the seed
         (a (sb-sys:sap-int **st**)) (move #xaa0103e5) ; mov x5, x1
         (own (run-one (logior #xd2800005 (ash (bits a 15 0) 5)) (logior #xf2a00005 (ash (bits a 31 16) 5))
                       (logior #xf2c00005 (ash (bits a 47 32) 5))))
         (own-in-x5 (= (reg 5) a)))
    (check "a number of the guest's that is an address of the host's is no harm" (and own-in-x5 (null own)))
    (sb-int:encapsulate 'verify-block 'leak
                        (lambda (f &rest args)
                          (declare (ignore f args))
                          (let ((i (position-if (one-of #xffe0ffe0 (logand move #xffe0ffe0)) **w** :end **pos**)))
                            (setf (aref **w** i) (dpb +st+ (byte 5 16) (aref **w** i)))
                            nil)))
    (let ((leak (run-one move)))
      (sb-int:unencapsulate 'verify-block 'leak)
      (check "one that a block gave the guest is" (and (= (reg 5) a) (equal leak "an address of the host's in the guest"))))
    (reset-code)))

(let ((cases (* 2 (env-number "DIRECT_TEST_CASES" 20000))) (harm '()) (memory (make-array (ash *ram-bytes* -3) :element-type 'u64)))
  (clean)
  (flet ((copy-memory (to) (sb-sys:with-pinned-objects (to)
                             (sb-kernel:system-area-ub8-copy cl-linux.kernel::**mem** 0 (sb-sys:vector-sap to) 0 *ram-bytes*))))
    (copy-memory memory)
    (sb-int:encapsulate 'verify-block 'fault #'with-fault)
    (setf *faults* #'random-fault)
    (loop repeat cases
          do (let* ((len (1+ (rnd 12)))
                    (words (append (loop for k below len
                                         collect (if (zerop (rnd 6)) (random-insn (pick *branches*) k (1+ len)) (random-word (pick (cdddr *forms*)))))
                                   (list +svc+))))
               (when (> (* 4 (+ **code-pos** 100000)) *direct-code-bytes*) (reset-code))
               (apply #'code 0 words)
               (random-regs)
               (setf (pc) +code-va+)
               (save *before*)
               (flush-page +code-va+)
               (hot)
               (let* ((budget (if (zerop (rnd 3)) (1+ (rnd 40)) 300))
                      (why (handler-case (progn (run #'direct-run budget) nil) (serious-condition (e) (remove #\Newline (princ-to-string e))))))
                 (save *b*)
                 (let ((why (or why (host-harmed budget))))
                   (when why
                     (when (< (length harm) 5) (format t "~&  ~a:~{ ~8,'0x~}~%" why words))
                     (push why harm)
                     (set-pgd))))))
    (setf *faults* nil)
    (sb-int:unencapsulate 'verify-block 'fault)
    (check (format nil "~d blocks with a fault passed and ran, and did nothing to the host" *ran-with-fault*)
           (and (null harm) (> *ran-with-fault* (floor cases 40))))
    (let ((after (make-array (ash *ram-bytes* -3) :element-type 'u64)) (changed '()))
      (copy-memory after)
      (loop for a below *ram-bytes* by 8
            do (unless (or (= (aref memory (ash a -3)) (aref after (ash a -3)))
                           (<= *cpu* a (+ *cpu* +cpu-all+ -1)) (<= (- +tables+ 65536) a +tables+) ; the kernel's own and its stack
                           (<= +code-lin+ a (+ +code-lin+ #x3fff)) (<= +data-lin+ a (+ +data-lin+ #x7fff))
                           (<= +regs+ a (+ +regs+ +regs-size+ -1)))
                 (push a changed)))
      (check (format nil "nor to the guest's memory it could not reach~{ ~x~}" (subseq changed 0 (min 8 (length changed)))) (null changed)))
    (reset-code)))

(release-old)
(setf *direct* nil)
(let ((name (func-name (loop for i being the hash-keys of *names* using (hash-value v) when (string= v "kw_run") return i))))
  (start-direct)
  (let ((native (stat :native)) (kwemu (stat :kwemu-calls)))
    (check "in a machine without it, the kernel's own function runs"
           (progn (clean) (code 0 +svc+) (setf (pc) +code-va+)
                  (and (not (eq (fdefinition name) **kwemu**)) (= +ev-syscall+ (run (fdefinition name) 5))
                       (= native (stat :native)) (= kwemu (stat :kwemu-calls))))))
  (start-anew))

(clean)
(code 0 (b 0 #x1000))
(code #x1000 +svc+)
(go-at +code-va+) (go-at +code-va+)
(let ((before (list **nlinks** (st64 +misc-linked+))))
  (start-anew)
  (check "one started after another has none of its links" (and (every #'plusp before) (= 0 **nlinks** (st64 +misc-linked+)))))
(let ((*kwemu-places* '()))
  (start-anew)
  (check "with a kernel whose places are not known, one starts all the same" (and *direct-saved* (null **monitor**) (null **isa-off**))))
(start-anew)
(check "and the next knows them" (and **monitor** **isa-off**))
(let* ((saved (assoc (func-name (kernel-function-index "kw_run")) *direct-saved*)) (ours (third saved)))
  (start-anew)
  (check "ours stay in their places" (eq ours (fdefinition (first saved))))
  (setf (fdefinition (first saved)) (second saved)) ; as when the kernel's functions are loaded anew
  (start-anew)
  (check "and are put there again when they were lost" (and (not (eq (second saved) (fdefinition (first saved)))) (= (if *own-cpu* 3 4) (length *direct-saved*))))
  (check "over the kernel's own" (eq **kwemu** (second saved)))
  (check "whose areas are one machine's after the other" (null *spare-direct-areas*))
  (let* ((areas **areas**) (*direct-code-bytes* (* 2 *direct-code-bytes*)))
    (setf **code-bytes** 0)
    (start-anew)
    (check "unless another size is wanted" (and (null *spare-direct-areas*) (not (eq areas **areas**)) (= *direct-code-bytes* **code-bytes** (first **areas**))))
    (sb-int:encapsulate 'map-code-area 'test (lambda (f bytes) (declare (ignore f bytes)) (error "no memory")))
    (setf *direct-code-bytes* (* 2 *direct-code-bytes*))
    (unwind-protect (check "without room there is an error, and nothing is held"
                           (and (nth-value 1 (ignore-errors (start-anew))) (null *spare-direct-areas*) (eq *direct* t)))
      (sb-int:unencapsulate 'map-code-area 'test)))
  (start-anew))
(let ((name (first (first *direct-saved*))) (other (lambda ())) (kept (mapcar #'second *direct-saved*)))
  (setf (fdefinition name) other)       ; as another kernel loaded since
  (stop-direct)
  (check "nor puts them over another kernel's" (and (eq (fdefinition name) other) kept)))

(format t "~&direct: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
