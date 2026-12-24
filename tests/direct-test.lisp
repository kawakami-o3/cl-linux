;;;; Tests of :jit :direct (src/a64.lisp, src/direct.lisp) against kwemu, the kernel's own interpreter: random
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

#-(and arm64 darwin)
(progn (format t "~&skip: :jit :direct is for macOS on arm64~%") (sb-ext:exit :code 0 :abort t))

(setf *ram-bytes* (* 128 1024 1024) *jit* nil)
(flet ((booted (direct)
         (setf *direct* direct)
         (instantiate (default-wasm) (default-cache (default-wasm)))
         (let ((memory (make-array (ash *ram-bytes* -3) :element-type '(unsigned-byte 64))))
           (sb-sys:with-pinned-objects (memory)
             (sb-kernel:system-area-ub8-copy cl-linux.kernel::**mem** 0 (sb-sys:vector-sap memory) 0 *ram-bytes*))
           (list memory (copy-seq cl-linux.kernel::**globals**)))))
  (let ((without (booted nil)) (with (booted t)))
    (check "looking for the exclusive monitor leaves memory and globals as they were" (and **monitor** (equalp without with)))))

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
(defun set-pgd () (funcall (kernel-function "kw_set_pgd") +tables+))
(defvar *cpu*)
(defun flush-page (va) (funcall (kernel-function "kw_flush_tlb_range") *cpu* va (+ va 4096)))
;; The kernel's stack, and what its boot does for kwemu
(setf (aref cl-linux.kernel::**globals** 0) (- +tables+ 4096))
(funcall (kernel-function "kw_cpu_setup"))
(setf *cpu*                             ; kw_set_pgd says where the kernel's struct kw_cpu is
  (progn (funcall (kernel-function "kw_set_pgd") #x123456789abcd000)
         (- (loop for a from 0 below +tables+ by 8 when (= (m64 a) #x123456789abcd000) return a) 8)))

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

(setf (m64 *cpu*) 0 (m64 (+ *cpu* 16)) 0)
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
    (#x3a000000 #x28000000 load-store-pair) (#x3f000000 #x08000000 exclusive) (#xbf000000 #x0c000000 structures)
    (#x3b000000 #x18000000 load-literal) (#x9f20fc00 #x0e201c00 simd-logical) (#xbfe0fc00 #x0e000c00 dup)
    (#x9f200400 #x0e200400 simd-three-same) (#xdf200400 #x5e200400 simd-scalar-three-same)
    (#x9f3e0c00 #x0e200800 simd-two-misc) (#xdf3e0c00 #x5e200800 simd-scalar-two-misc)
    (#x9f3e0c00 #x0e300800 simd-across) (#xdf3e0c00 #x5e300800 simd-pair) (#x9f200c00 #x0e200000 simd-three-different)
    (#x9f800400 #x0f000400 simd-shift) (#xdf800400 #x5f000400 simd-scalar-shift)
    (#x9f000400 #x0f000000 simd-by-element) (#xdf000400 #x5f000000 simd-scalar-by-element)
    (#x9fe08400 #x0e000400 simd-copy) (#xffe0fc00 #x5e000400 simd-scalar-copy) (#xbfe0ec00 #x0e002c00 smov-umov)
    (#xffe0fc00 #x4e001c00 ins-general) (#xbfe08c00 #x0e000000 table) (#xbf208c00 #x0e000800 permute)
    (#xbfe08400 #x2e000000 extract-bytes) (#xff20fc00 #x7e202c00 uqsub)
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
(defun compare (words budget &optional (translated #'direct-run))
  "Run words at +code-va+ by kwemu and translated; true when both do the same."
  (apply #'code 0 words)
  (random-regs)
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
                                          store-exclusive-pair load-acquire store-release clrex dc-zva))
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
                                           collect (case (rnd 8) (0 (form 'clrex)) (1 (form 'store-release)) (2 (form 'dc-zva)) (3 (form 'load-acquire))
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
  "AdvSIMD that kwemu runs and is left to it: the cryptographic ones, 64-bit PMULL, SDOT and UDOT."
  (or (is w #xff3e0c00 #x4e280800) (is w #xff208c00 #x5e000000) (is w #xff3e0c00 #x5e280800)
      (is w #xbfe0fc00 #x0ee0e000) (is w #x9fe0fc00 #x0e809400) (is w #x9fc0f400 #x0f80e000)))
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
                                ((and kind (not-translated-p w)) (pushnew w optional))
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
    (none "no AdvSIMD word is translated that kwemu refuses" extra)
    (none "nor one that the kernel can turn off" optional)
    (none "every other AdvSIMD word kwemu runs is translated" missing)
    (none "no AdvSIMD word thought to leave FPSR alone changes it" changing)
    (none "no word with bit 31 is taken for AdvSIMD"
          (loop for i below (ash 1 18) for w = (logior (word i) (ash 1 31)) when (simd-kind w) collect w)))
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
           (and (= n 39475) (null wrong)))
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
(defun stat (name) (getf (direct-stats) name))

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

(flet ((self-changing (translated)
         ;; The first store makes the second, into a page with translations
         (clean)
         (map-page (+ +data-va+ #x1000) (+ +code-lin+ #x1000) +rw+)
         (map-page +data-va+ +code-lin+ +rw+)
         (code #x1000 (mov 5 1) +svc+)
         (go-at (+ +code-va+ #x1000))
         (if translated                 ; SWP, or STR
             (code 0 #xb821805f #x4e20d400 #x4e20d400 +svc+)
             (code 0 #xb9000041 #xd503201f #xd503201f +svc+))
         (setf (reg 1) #xb9000083 (reg 2) (+ +data-va+ 8) (reg 3) (mov 5 2) (reg 4) (+ +data-va+ #x1000) (pc) +code-va+)
         (if translated (direct) (progn (fill **entries** 0) (run #'direct-run 100)))
         (go-at (+ +code-va+ #x1000))
         (= (reg 5) 2)))
  (check "a store that makes a later instruction a store, in code not translated yet" (self-changing nil))
  (check "and among instructions that have no translation" (self-changing t)))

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
                                         (dolist (b (cp-list p)) (cache-block b)))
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
;; So is a compare-and-swap that also acquires, though it has a load's bit: kwemu runs both
(loop for (name word) in '(("CASA" #x88e67c28) ("CASPA" #x08667c28)) ; W6 (and W7) for W8 (and W9) at X1
      do (clean)
         (map-page (+ +data-va+ 4096) +code-lin+ +rw+)
         (code #x100 (mov 5 1) +svc+)
         (go-at (+ +code-va+ #x100))
         (code #x1000 word +svc+)       ; in another page: the one written is not looked at for it
         (setf (reg 1) (+ +data-va+ 4096 #x100) (reg 6) (mov 5 1) (reg 7) +svc+ (reg 8) (mov 5 2) (reg 9) +svc+)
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

;;; ---- The code area full ----

(clean)
(reset-code)
(let ((*direct-code-bytes* (* 4 (+ **code-pos** 8192 2000))) (resets (stat :resets)) (wrong 0))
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

(setf *direct* nil)
(let ((name (func-name (loop for i being the hash-keys of *names* using (hash-value v) when (string= v "kw_run") return i))))
  (start-direct)
  (check "a machine without it gets the kernel's functions back" (eq (fdefinition name) **kwemu**)))

(clean)
(code 0 (b 0 #x1000))
(code #x1000 +svc+)
(go-at +code-va+) (go-at +code-va+)
(let ((before (list **nlinks** (st64 +misc-linked+))))
  (setf *direct* t)
  (start-direct)
  (check "one started after another has none of its links" (and (every #'plusp before) (= 0 **nlinks** (st64 +misc-linked+)))))
(let ((name (first (first *direct-saved*))) (other (lambda ())) (kept (mapcar #'second *direct-saved*)))
  (setf (fdefinition name) other)       ; as another kernel loaded since
  (stop-direct)
  (check "nor puts them over another kernel's" (and (eq (fdefinition name) other) kept)))

(format t "~&direct: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
