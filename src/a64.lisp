;;;; The guest's aarch64 instructions, translated to the host's: machine code for one block (direct.lisp runs it).
;;;; A port of go-linux's internal/translate (decode.go, emit.go, translate.go).
;;;;
;;;; Host registers while a block runs:
;;;;   x0-x15, x19-x23, x30   the guest's registers of the same numbers
;;;;   x25 (+st+)             the state (direct.lisp has its layout)
;;;;   x26 (+left+)           instructions left; a block returns when it would go negative
;;;;   x16, x17, x24, x27     scratch (+t0+ to +t3+)
;;;;   x18, x28, x29, sp      never touched
;;;;   v0-v31, NZCV           the guest's
;;;; The guest's other registers (x16-x18, x24-x29, sp) live in the state.
;;;;
;;;; An instruction is translated only when every bit of it is known here; any other is left to kwemu. That is
;;;; what keeps the guest inside: nothing but the instructions below reaches the host, and every load and store
;;;; goes through a TLB check.
(in-package :cl-linux)

(deftype word () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(defconstant +st+ 25)
(defconstant +left+ 26)
(defconstant +t0+ 16)
(defconstant +t1+ 17)
(defconstant +t2+ 24)
(defconstant +t3+ 27)
(defconstant +zr+ 31)
(defconstant +max-block+ 64 "Instructions in a block, at most")

;;; Offsets in the state
(defconstant +misc-tpidr+ 0)
(defconstant +misc-irq+ 8 "Host address of the interrupt word")
(defconstant +misc-reason+ 16 "Why the block returned: +exit-...+, and more above it (exit-word)")
(defconstant +misc-pc+ 24 "The guest pc it returned at")
(defconstant +misc-nzcv+ 32)
(defconstant +misc-va+ 40 "The address of the access that missed the TLB")
(defconstant +misc-vregs+ 48 "Host address of the guest's V registers")
(defconstant +misc-epoch+ 56 "The jump cache's epoch, in bits 48-63")
(defconstant +misc-zero+ 64 "The interrupt word when there is none")
(defconstant +misc-host-fpcr+ 72 "The host's FPCR and FPSR while the guest's are in their place")
(defconstant +misc-host-fpsr+ 80)
(defconstant +misc-fp+ 88 "1: they are (emit-fp-load)")
(defconstant +misc-resv+ 96 "Host addresses of the exclusive monitor's two fields, in kwemu's part of struct kw_cpu")
(defconstant +misc-resv-size+ 104)
(defconstant +misc-link-slot+ 112 "The slot a link stub is at work on")
(defconstant +misc-linked+ 120 "How many slots of links to other pages are noted (emit-dispatch)")
(defconstant +fpcr-bits+ #x07c00000 "What kwemu keeps of FPCR: AHP, DN, FZ, RMode; no trap enables, nothing newer")
(defconstant +fpsr-bits+ #x0800009f "And of FPSR: QC, IDC and the other exceptions' flags")
(defconstant +tlb+ 256 "Sets of two ways of {read tag, read page, write tag, write page}")
(defconstant +tlb-bits+ 10)
(defconstant +jump+ (+ +tlb+ (* 64 (ash 1 +tlb-bits+))) "The jump cache: {pc xor epoch, host address}")
(defconstant +jump-bits+ 14)
(defconstant +links+ (+ +jump+ (ash 16 +jump-bits+)) "The links' slots: {host address, guest's pc} (jump-to)")
(defconstant +max-links+ (ash 1 18))
(defconstant +linked+ (+ +links+ (* 16 +max-links+)) "The addresses of the slots to undo at the next epoch")
(defconstant +linked-bits+ 12)
(defconstant +state-end+ (+ +linked+ (ash 8 +linked-bits+)))
(defconstant +no-tag+ (1- (ash 1 64)))

;;; Why a block returned
(defconstant +exit-budget+ 1)
(defconstant +exit-irq+ 2)
(defconstant +exit-lookup+ 3)
(defconstant +exit-syscall+ 4)
(defconstant +exit-miss+ 5)

;;; ---- The code being made. One block at a time: the machine's kernel tasks run one at a time ----

(declaim (type (simple-array word (*)) **w**) (type (integer 0 #.(ash 1 40)) **pos** **at** **stub-exit** **stub-dispatch** **stub-fp-load**)
         (type fixnum **k** **n** **nlinks**))
(sb-ext:defglobal **w** (make-array 8192 :element-type 'word))
(sb-ext:defglobal **pos** 0)            ; the next word's index in **w**
(sb-ext:defglobal **at** 0)             ; the word of the code area **w** will be copied to
(sb-ext:defglobal **stub-exit** 0)      ; words of the code area
(sb-ext:defglobal **stub-dispatch** 0)
(sb-ext:defglobal **stub-fp-load** 0)
(sb-ext:defglobal **monitor** nil)      ; whether +misc-resv+ is known (find-monitor): else exclusives are kwemu's
;; Instructions that the kernel can turn off, or that a kwemu does not know: bits of unkernel's KW_ISA_*. Those kwemu runs
;; now and the host has are translated; none, when it is not known what kwemu runs (find-isa)
(defconstant +isa-aes+ 0)
(defconstant +isa-pmull+ 1)
(defconstant +isa-sha1+ 2)
(defconstant +isa-sha2+ 3)
(defconstant +isa-crc32+ 4)
(defconstant +isa-lse+ 5)
(defconstant +isa-sha512+ 6)
(defconstant +isa-sha3+ 7)
(declaim (type (unsigned-byte 16) **isa**))
(sb-ext:defglobal **isa** 0)
(defun feature-p (bit) (declare (type (integer 0 15) bit)) (logbitp bit **isa**))
(sb-ext:defglobal **block-pc** 0)
(sb-ext:defglobal **k** 0)              ; the instruction being translated
(sb-ext:defglobal **n** 0)              ; the block's instructions, once they are known
(sb-ext:defglobal **cold** '())         ; (branch . function): code after the body, and the branch to it
(sb-ext:defglobal **starts** (make-array +max-block+ :initial-element 0)) ; the word each instruction starts at

(sb-ext:defglobal **links** '())        ; the pcs the block's links go to, the last one first
(sb-ext:defglobal **nlinks** 0)         ; slots taken by the blocks before it

(defmacro bits (w hi lo) `(ldb (byte ,(1+ (- hi lo)) ,lo) ,w))
(defmacro is (w mask value) `(= (logand ,w ,mask) ,value))
(declaim (inline sext u64 put))
(defun sext (v n) (if (logbitp (1- n) v) (- v (ash 1 n)) v))
(defun u64 (v) (ldb (byte 64 0) v))
(defun put (w)
  (declare (type word w))
  (setf (aref **w** **pos**) w)
  (incf **pos**))

(defun add-imm (d n imm)
  "ADD Xd, Xn, #imm, or SUB for a negative one"
  (let* ((op (if (minusp imm) #xd1000000 #x91000000)) (v (abs imm)))
    (multiple-value-bind (field shift)
        (cond ((< v 4096) (values v 0))
              ((and (zerop (ldb (byte 12 0) v)) (< v (ash 1 24))) (values (ash v -12) 1))
              (t (error "a64: add immediate ~d" imm)))
      (put (logior op (ash shift 22) (ash field 10) (ash n 5) d)))))
(defun add-const (d n v)
  "d = n + v, |v| below 2^24"
  (if (or (< (abs v) 4096) (zerop (ldb (byte 12 0) (abs v))))
      (add-imm d n v)
      (let ((s (signum v)) (a (abs v)))
        (add-imm d n (* s (logandc2 a 4095)))
        (add-imm d d (* s (logand a 4095))))))
(defun add-reg (d n m shift) (put (logior #x8b000000 (ash m 16) (ash shift 10) (ash n 5) d)))
(defun eor-lsr (d n m shift) (put (logior #xca400000 (ash m 16) (ash shift 10) (ash n 5) d)))
(defun ubfx (d n lsb width) (put (logior #xd3400000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash n 5) d)))
(defun page-offset (d n) (put (logior #x92402c00 (ash n 5) d))) ; AND Xd, Xn, #0xfff
(defun insert-page-offset (d n) (put (logior #xb3402c00 (ash n 5) d))) ; BFXIL Xd, Xn, #0, #12
(defun align-down (d n scale) (put (logior #x92400000 (ash (- 64 scale) 16) (ash (- 63 scale) 10) (ash n 5) d))) ; AND Xd, Xn, #~(2^scale - 1)
(defun mov-reg (d m) (put (logior #xaa0003e0 (ash m 16) d)))
(defun mov-const (d v)
  (let ((first t))
    (dotimes (hw 4)
      (let ((part (ldb (byte 16 (* 16 hw)) v)))
        (unless (zerop part)
          (put (logior (if first #xd2800000 #xf2800000) (ash hw 21) (ash part 5) d))
          (setf first nil))))
    (when first (put (logior #xd2800000 d)))))
(defun ldr-imm (size rt n off) (put (logior #x39400000 (ash size 30) (ash (ash off (- size)) 10) (ash n 5) rt)))
(defun str-imm (size rt n off) (put (logior #x39000000 (ash size 30) (ash (ash off (- size)) 10) (ash n 5) rt)))
(defun ldp-x (r1 r2 n off) (put (logior #xa9400000 (ash (ldb (byte 7 0) (ash off -3)) 15) (ash r2 10) (ash n 5) r1)))
(defun stp-x (r1 r2 n off) (put (logior #xa9000000 (ash (ldb (byte 7 0) (ash off -3)) 15) (ash r2 10) (ash n 5) r1)))
(defun ldp-q (r1 r2 n off) (put (logior #xad400000 (ash (ldb (byte 7 0) (ash off -4)) 15) (ash r2 10) (ash n 5) r1)))
(defun stp-q (r1 r2 n off) (put (logior #xad000000 (ash (ldb (byte 7 0) (ash off -4)) 15) (ash r2 10) (ash n 5) r1)))
(defun cbz-x (r) (put (logior #xb4000000 r)))   ; the branches' offsets come with patch
(defun cbnz-x (r) (put (logior #xb5000000 r)))
(defun tbnz (r bit) (put (logior #x37000000 (ash bit 19) r))) ; bit below 32
(defun cbnz-w (r) (put (logior #x35000000 r)))
(defun mrs-nzcv (r) (put (logior #xd53b4200 r)))
(defun msr-nzcv (r) (put (logior #xd51b4200 r)))
(defun ldur-w (rt n off) (put (logior #xb8400000 (ash (ldb (byte 9 0) off) 12) (ash n 5) rt)))
(defun stur-w (rt n off) (put (logior #xb8000000 (ash (ldb (byte 9 0) off) 12) (ash n 5) rt)))
(defun mrs-fpcr (r) (put (logior #xd53b4400 r)))
(defun msr-fpcr (r) (put (logior #xd51b4400 r)))
(defun mrs-fpsr (r) (put (logior #xd53b4420 r)))
(defun msr-fpsr (r) (put (logior #xd51b4420 r)))
(defun mask-fpcr (d n) (put (logior #x120a1000 (ash n 5) d))) ; AND Wd, Wn, #+fpcr-bits+
(defun adr-back (d target)
  "ADR Xd, to word target of **w**, before this one"
  (put (logior #x10000000 (ash (ldb (byte 19 0) (- target **pos**)) 5) d)))
(defun br (r) (put (logior #xd61f0000 (ash r 5))))

(defun patch (i target)
  "Make the branch at word i go to word target."
  (let ((w (aref **w** i)) (off (- target i)))
    (flet ((field (bits pos)
             (assert (<= (- (ash 1 (1- bits))) off (1- (ash 1 (1- bits)))))
             (setf (aref **w** i) (dpb off (byte bits pos) w))))
      (cond ((is w #x7c000000 #x14000000) (field 26 0))
            ((or (is w #x7e000000 #x34000000) (is w #xff000010 #x54000000)) (field 19 5))
            ((is w #x7e000000 #x36000000) (field 14 5))
            (t (error "a64: patching ~8,'0x" w))))))
(defun b-to (target) (put #x14000000) (patch (1- **pos**) target))
(defun b-to-stub (stub) (b-to (- stub **at**)))

(defun later (fn)
  "The branch just emitted goes to what fn emits, after the body."
  (push (cons (1- **pos**) fn) **cold**))

;;; ---- Leaving a block ----

(defun exit-word (reason &key (refund 0) (size 0) write)
  "What a block returns with: the reason; the instructions charged that did not run; for a TLB miss, the log2 of
   the access's bytes, and whether it is a store."
  (logior reason (ash refund 3) (ash size 10) (if write (ash 1 13) 0)))
(defun exit-at (pc word)
  (mov-const +t1+ pc)
  (mov-const +t0+ word)
  (b-to-stub **stub-exit**))

(defun insn-pc () (+ **block-pc** (* 4 **k**)))

(defun same-page-p (a b) (= (ash a -12) (ash b -12)))
(defun jump-to (pc &optional (from (insn-pc)))
  "Go on at the guest's pc, from the instruction at from: the block's own start (a loop) at once, any other through a
   link, a slot in the state. It holds the address of a stub that finds the block in the jump cache and puts the block's
   address in its place (emit-dispatch). A link to another page is undone at each new epoch, as the jump cache is. One
   within a page stays: the page's blocks are dropped together, so while the one runs the other is there.
   Linked code looks at the interrupt word nowhere else: a branch back is in every cycle of blocks, so there it does."
  (unless (> pc from)
    (ldr-imm 3 +t0+ +st+ +misc-irq+)
    (ldr-imm 2 +t0+ +t0+ 0)
    (cbnz-w +t0+)
    (later (lambda () (exit-at pc (exit-word +exit-irq+)))))
  (cond ((= pc **block-pc**) (b-to 0))
        (t (mov-const +t1+ (+ (ash +links+ -3) (* 2 (+ **nlinks** (length **links**)))))
           (push pc **links**)
           (put (logior #xf8607800 (ash +t1+ 16) (ash +st+ 5) +t0+)) ; LDR t0, [st, t1, LSL #3]
           (br +t0+))))

(defun side-exit (target)
  "The conditional branch just emitted leaves for target; the instructions it skips are given back. One further on
   in the block is reached inside it."
  (let ((k **k**) (pc (insn-pc)))
    (later (lambda ()
             (let ((to (ash (- target **block-pc**) -2)))
               (if (and (> target pc) (< to **n**))
                   (progn
                     (unless (= to (1+ k)) (add-imm +left+ +left+ (- to k 1)))
                     (b-to (aref **starts** to)))
                   (progn
                     (unless (= **n** (1+ k)) (add-imm +left+ +left+ (- **n** k 1)))
                     (jump-to target pc))))))))

;;; ---- Guest registers. 31 is sp in the state's array ----

(declaim (inline home-p slot))
(defun home-p (g) (or (<= g 15) (<= 19 g 23) (= g 30)))
(defun slot (g) (- (* 8 g) 256))
(defun load-slot (r g) (put (logior #xf8400000 (ash (ldb (byte 9 0) (slot g)) 12) (ash +st+ 5) r)))
(defun store-slot (r g) (put (logior #xf8000000 (ash (ldb (byte 9 0) (slot g)) 12) (ash +st+ 5) r)))
(defun load-reg (g scratch) (if (home-p g) g (progn (load-slot scratch g) scratch)))
(defun load-reg-zr (g scratch) (if (= g 31) +zr+ (load-reg g scratch)))
(defun dest-reg (g scratch) (if (home-p g) g scratch))
(defun finish-reg (g r) (unless (home-p g) (store-slot r g)))
(defun set-reg (g r)
  (cond ((not (home-p g)) (store-slot r g))
        ((/= g r) (mov-reg g r))))

(defun copy-insn (w rd rn rm ra)
  "The instruction as it is, its register fields pointing at the host's registers. rd: nil, :w (written), :rw, :sp
   (written, 31 is sp); rn: nil, :r, :sp; rm and ra: whether there is one."
  (let ((loaded '()) (scratch (list +t0+ +t1+ +t2+ +t3+)) (out w) (d (bits w 4 0)))
    (flet ((source (g sp)
             (cond ((and (= g 31) (not sp)) 31)
                   ((home-p g) g)
                   ((cdr (assoc g loaded)))
                   (t (let ((r (pop scratch))) (load-slot r g) (push (cons g r) loaded) r)))))
      (when rn (setf (ldb (byte 5 5) out) (source (bits w 9 5) (eq rn :sp))))
      (when rm (setf (ldb (byte 5 16) out) (source (bits w 20 16) nil)))
      (when ra (setf (ldb (byte 5 10) out) (source (bits w 14 10) nil)))
      (let ((r (cond ((null rd) nil)
                     ((and (= d 31) (not (eq rd :sp))) nil)
                     ((home-p d) nil)
                     ((eq rd :rw) (source d nil))
                     ((cdr (assoc d loaded)))
                     (t (pop scratch)))))
        (when r (setf (ldb (byte 5 0) out) r))
        (put out)
        (when r (store-slot r d)))
      :next)))

;;; ---- Instructions. Each function emits one and answers :next, or :end after a block's last; nil, with nothing
;;; emitted, for one left to kwemu ----

(defun valid-bit-mask-p (n imms sf)
  (let* ((v (logior (ash n 6) (logxor imms #x3f))) (len (1- (integer-length v))))
    (and (>= len 1) (or (= sf 1) (<= len 5))
         (let ((levels (1- (ash 1 len)))) (/= (logand imms levels) levels)))))

(defun dp-imm (w)
  (let ((sf (bits w 31 31)) (opc (bits w 30 29)) (n (bits w 22 22)) (d (bits w 4 0)))
    (case (bits w 25 23)
      ((0 1)                            ; ADR, ADRP
       (let* ((imm (sext (logior (ash (bits w 23 5) 2) opc) 21))
              (v (u64 (if (= sf 1) (+ (logandc2 (insn-pc) 4095) (ash imm 12)) (+ (insn-pc) imm)))))
         (unless (= d 31)
           (let ((r (dest-reg d +t0+))) (mov-const r v) (finish-reg d r)))
         :next))
      (2 (copy-insn w (if (= (bits w 29 29) 1) :w :sp) :sp nil nil))
      (4 (unless (or (and (= sf 0) (= n 1)) (not (valid-bit-mask-p n (bits w 15 10) sf)))
           (copy-insn w (if (= opc 3) :w :sp) :r nil nil)))
      (5 (unless (or (= opc 1) (and (= sf 0) (>= (bits w 22 21) 2)))
           (copy-insn w (if (= opc 3) :rw :w) nil nil nil)))
      (6 (unless (or (= opc 3) (/= n sf) (and (= sf 0) (or (= (bits w 21 21) 1) (= (bits w 15 15) 1))))
           (copy-insn w (if (= opc 1) :rw :w) :r nil nil)))
      (7 (unless (or (/= opc 0) (/= (bits w 21 21) 0) (/= n sf) (and (= sf 0) (= (bits w 15 15) 1)))
           (copy-insn w :w :r t nil))))))

(defun dp-reg (w)
  (let ((sf (bits w 31 31)) (op2 (bits w 24 21)) (opcode (bits w 15 10)))
    (cond
      ((= (bits w 28 28) 0)
       (cond ((not (logbitp 3 op2))     ; logical
              (unless (and (= sf 0) (logbitp 15 w)) (copy-insn w :w :r t nil)))
             ((not (logbitp 0 op2))     ; add, subtract (shifted)
              (unless (or (= (bits w 23 22) 3) (and (= sf 0) (logbitp 15 w))) (copy-insn w :w :r t nil)))
             ((or (/= (bits w 23 22) 0) (> (bits w 12 10) 4)) nil)
             (t (copy-insn w (if (logbitp 29 w) :w :sp) :sp t nil)))) ; (extended)
      ((= op2 0) (when (= opcode 0) (copy-insn w :w :r t nil))) ; with carry
      ((= op2 2)                        ; conditional compare
       (when (and (logbitp 29 w) (not (logbitp 10 w)) (not (logbitp 4 w)))
         (copy-insn w nil :r (not (logbitp 11 w)) nil)))
      ((= op2 4) (unless (or (logbitp 29 w) (logbitp 11 w)) (copy-insn w :w :r t nil))) ; conditional select
      ((= op2 6)
       (cond ((logbitp 29 w) nil)
             ((not (logbitp 30 w))
              (when (or (member opcode '(2 3 8 9 10 11))
                        (and (<= 16 opcode 23) (= sf (if (= (logand opcode 3) 3) 1 0)) (feature-p +isa-crc32+))) ; CRC32, CRC32C
                (copy-insn w :w :r t nil)))
             ((/= (bits w 20 16) 0) nil)
             ((or (<= opcode 2) (= opcode 4) (= opcode 5) (and (= opcode 3) (= sf 1))) (copy-insn w :w :r nil nil))))
      ((logbitp 3 op2)                  ; three sources
       (let ((op31 (bits w 23 21)))
         (cond ((/= (bits w 30 29) 0) nil)
               ((or (= op31 0) (and (= sf 1) (or (= op31 1) (= op31 5)))) (copy-insn w :w :r t t))
               ((and (= sf 1) (or (= op31 2) (= op31 6)) (not (logbitp 15 w)) (= (bits w 14 10) 31))
                (copy-insn w :w :r t nil))))))))

(defun fp-arithmetic-p (w)
  "Whether the word is scalar floating point of single or double precision that goes by FPCR and sets FPSR, or may
   be, but for conversions to and from general registers: those of ARMv8.0, all of whose bits are checked."
  (and (not (logbitp 23 w))             ; half precision
       (or (is w #xff000000 #x1f000000) ; FMADD, FMSUB, FNMADD, FNMSUB
           (and (is w #xff200c00 #x1e200800) (<= (bits w 15 12) 8)) ; FMUL, FDIV, FADD, FSUB, FMAX, FMIN, ... FNMUL
           (is w #xff200c00 #x1e200400) ; FCCMP, FCCMPE
           (and (is w #xff20fc07 #x1e202000) (or (not (logbitp 3 w)) (= (bits w 20 16) 0))) ; FCMP, FCMPE
           (and (is w #xff207c00 #x1e204000)
                (let ((opcode (bits w 20 15)) (double (logbitp 22 w)))
                  (or (= opcode 3)                                       ; FSQRT
                      (= opcode (if double 4 5))                         ; FCVT
                      (<= 8 opcode 12) (<= 14 opcode 15)))))))           ; FRINT
(defun fp-conversion (w)
  "Of an integer in a general register: :to it, :from it, or nil for another instruction"
  (when (and (is w #x7f20fc00 #x1e200000) (not (logbitp 23 w)))
    (let ((rmode (bits w 20 19)) (opcode (bits w 18 16)))
      (cond ((<= opcode 1) :to)         ; FCVTNS ... FCVTZU
            ((/= rmode 0) nil)
            ((<= opcode 3) :from)       ; SCVTF, UCVTF
            ((<= opcode 5) :to)))))     ; FCVTAS, FCVTAU
(defun fp-state-word-p (w)
  "Whether the instruction needs the guest's FPCR and FPSR in the host's."
  (or (is w #xffdfffc0 #xd51b4400)      ; MRS, MSR of either
      (fp-arithmetic-p w)
      (and (fp-conversion w) t)
      (eq (simd-kind w) :state)))

;;; ---- AdvSIMD ----
;;; What is here must be what kwemu runs, no more: the host knows newer instructions that the guest must see as illegal.
;;; The cryptographic ones and 64-bit PMULL depend on what kwemu has turned on (feature-p). Left to kwemu: SDOT and UDOT.

(defun crypto-feature (w)
  "The feature a cryptographic instruction belongs to, 64-bit PMULL among them; nil for any other word"
  (let ((op (bits w 14 12)))
    (cond ((is w #xffffcc00 #x4e284800) +isa-aes+)                                 ; AESE, AESD, AESMC, AESIMC
          ((is w #xffe08c00 #x5e000000) (case op ((0 1 2 3) +isa-sha1+) ((4 5 6) +isa-sha2+))) ; SHA1C ... SHA256SU1
          ((is w #xffff8c00 #x5e280800) (case op ((0 1) +isa-sha1+) (2 +isa-sha2+))) ; SHA1H, SHA1SU1, SHA256SU0
          ((is w #xbfe0fc00 #x0ee0e000) +isa-pmull+)
          ((is w #xffe0f000 #xce608000) (if (= (bits w 11 10) 3) +isa-sha3+ +isa-sha512+)) ; RAX1; SHA512H, H2, SU1
          ((is w #xfffffc00 #xcec08000) +isa-sha512+)                              ; SHA512SU0
          ((or (is w #xffc08000 #xce000000) (is w #xffe00000 #xce800000)) +isa-sha3+)))) ; EOR3, BCAX; XAR

(defmacro with-simd-fields ((w) &body body)
  "scalar, q, u, sz, size: the fields of w; (sizes MASK): whether the elements' size is one of MASK's bits, and not
   one lone 64-bit element in a vector; fp-fits: the same for floating point; (fp-op OP V0 V1 V2 V3 S0 S1 S2 S3): whether
   OP is in the list for its u and bit 23, of the vector ones or the scalar ones."
  `(let* ((scalar (logbitp 28 ,w)) (q (logbitp 30 ,w)) (u (logbitp 29 ,w)) (size (bits ,w 23 22))
          (sz (logbitp 22 ,w)) (fp-fits (or scalar q (not sz))))
     (declare (ignorable scalar q u size sz fp-fits))
     (flet ((sizes (mask) (and (logbitp size mask) (or scalar q (< size 3))))
            (fp-op (op &rest lists)
              (and fp-fits (member op (nth (+ (if scalar 4 0) (if u 2 0) (ash size -1)) lists)) :state)))
       (declare (ignorable #'sizes #'fp-op))
       ,@body)))

(defun simd-three-same (w)
  (with-simd-fields (w)
    (let ((op (bits w 15 11)))
      (flet ((int (kind vectors scalars) (and (sizes (if scalar scalars vectors)) kind)))
        (case op
          ((0 2 4 12 13 14 15 18 20 21) (int :bits #b0111 0)) ; halving, maximum, difference, MLA, pairwise maximum
          ((1 5 9 11) (int :state #b1111 #b1111))             ; saturating: add, subtract, shift
          (3 (unless scalar :bits))                           ; logical
          ((6 7 8 10 16 17) (int :bits #b1111 #b1000))        ; compare, shift, add, subtract
          (19 (int :bits (if u #b0001 #b0111) 0))             ; PMUL, MUL
          (22 (int :state #b0110 #b0110))                     ; SQDMULH, SQRDMULH
          (23 (unless u (int :bits #b1111 0)))                ; ADDP
          ;; U 0: 24 FMAXNM, FMINNM; 25 FMLA, FMLS; 26 FADD, FSUB; 27 FMULX; 28 FCMEQ; 30 FMAX, FMIN; 31 FRECPS, FRSQRTS
          ;; U 1: 24, 30 the pairwise ones; 26 FADDP, FABD; 27 FMUL; 28 FCMGE, FCMGT; 29 FACGE, FACGT; 31 FDIV
          (t (fp-op op '(24 25 26 27 28 30 31) '(24 25 26 30 31) '(24 26 27 28 29 30 31) '(24 26 28 29 30)
                    '(27 28 31) '(31) '(28 29) '(26 28 29))))))))

(defun simd-two-misc (w)
  (with-simd-fields (w)
    (let ((op (bits w 16 12)) (narrow (< size 3)))
      (case op
        ((3 7) (and (sizes #b1111) :state)) ; SUQADD, USQADD, SQABS, SQNEG
        ((8 9 10 11) (and (not (and u (= op 10))) (sizes (if scalar #b1000 #b1111)) :bits)) ; compare with 0, ABS, NEG
        (15 (and (not scalar) (>= size 2) fp-fits :bits)) ; FABS, FNEG
        (18 (if u (and narrow :state) (and narrow (not scalar) :bits))) ; SQXTUN, XTN
        (20 (and narrow :state))                                        ; SQXTN, UQXTN
        (22 (and (= (logand size 2) 0) (if u sz (not scalar)) :state))  ; FCVTN, FCVTXN
        (23 (and (= (logand size 2) 0) (not u) (not scalar) :state))    ; FCVTL
        (t (or (and (not scalar)
                    (case op
                      (0 (and (< size (if u 2 3)) :bits)) ; REV
                      (1 (and (not u) (= size 0) :bits))
                      ((2 4 6) (and narrow :bits)) ; pairwise long add, CLS, CLZ
                      (5 (and (<= size (if u 1 0)) :bits)) ; CNT, NOT, RBIT
                      (19 (and u narrow :bits))            ; SHLL
                      (28 (and (= size 2) :bits))))        ; URECPE, URSQRTE
               ;; 12, 13, 14 compare with 0; 24, 25 FRINT and 26, 27, 28 FCVT to integers, by rounding; 29 SCVTF, UCVTF,
               ;; FRECPE, FRSQRTE; 31 FSQRT, FRECPX
               (fp-op op '(24 25 26 27 28 29) '(12 13 14 24 25 26 27 29) '(24 25 26 27 28 29) '(12 13 25 26 27 29 31)
                      '(26 27 28 29) '(12 13 14 26 27 29 31) '(26 27 28 29) '(12 13 26 27 29))))))))

(defun simd-across (w)
  "Across lanes; for a scalar, the pair of them."
  (with-simd-fields (w)
    (let ((op (bits w 16 12)))
      (if scalar
          (case op
            (27 (and (not u) (= size 3) :bits)) ; ADDP
            ((12 15) (and u :state))            ; FMAXNMP, FMINNMP, FMAXP, FMINP
            (13 (and u (< size 2) :state)))     ; FADDP
          (case op
            ((3 10 26 27) (and (not (and u (= op 27))) (< size (if q 3 2)) :bits)) ; ADDLV, MAXV, MINV, ADDV
            ((12 15) (and u q (not sz) :state)))))))

(defun simd-three-different (w)
  (with-simd-fields (w)
    (case (bits w 15 12)
      ((0 1 2 3 4 5 6 7 8 10 12) (and (not scalar) (< size 3) :bits))
      ((9 11 13) (and (not u) (<= 1 size 2) :state)) ; SQDMLAL, SQDMLSL, SQDMULL
      (14 (and (not u) (not scalar) (= size 0) :bits))))) ; PMULL

(defun simd-shift (w)
  "Shifts by an immediate; the element's size is where the highest bit of immh is."
  (with-simd-fields (w)
    (let* ((element (1- (integer-length (bits w 22 19)))) (narrow (< element 3)) (whole (or scalar q narrow)))
      (case (bits w 15 11)
        ((0 2 4 6 10) (and (if scalar (not narrow) whole) :bits)) ; SSHR, SSRA, SRSHR, SRSRA, SHL, SLI
        (8 (and u (if scalar (not narrow) whole) :bits))          ; SRI
        (12 (and u whole :state))                                 ; SQSHLU
        (14 (and whole :state))                                   ; SQSHL, UQSHL
        ((16 17) (and narrow (if u :state (and (not scalar) :bits)))) ; SQSHRUN, SHRN
        ((18 19) (and narrow :state))                             ; SQSHRN, UQSHRN
        (20 (and (not scalar) narrow :bits))                      ; SSHLL, USHLL
        ((28 31) (and (>= element 2) whole :state))))))           ; to and from fixed point

(defun simd-by-element (w)
  (with-simd-fields (w)
    (let ((op (bits w 15 12)) (int (<= 1 size 2)))
      (case op
        ((1 5 9) (and (or (not u) (= op 9)) ; FMLA, FMLS, FMUL, FMULX
                       (>= size 2) fp-fits (not (and sz (logbitp 21 w))) :state))
        ((0 4) (and u (not scalar) int :bits))         ; MLA, MLS
        (8 (and (not u) (not scalar) int :bits))       ; MUL
        ((2 6 10) (and (not scalar) int :bits))        ; MLAL, MLSL, MULL
        ((3 7 11 12 13) (and (not u) int :state))))))  ; SQDMLAL, SQDMLSL, SQDMULL, SQDMULH, SQRDMULH

(defun simd-copy (w)
  (with-simd-fields (w)
    (let* ((imm5 (bits w 20 16)) (size (1- (integer-length (logand imm5 (- imm5))))) (whole (or q (< size 3))))
      (and (/= (logand imm5 15) 0)
           (if u
               q                        ; INS (element)
               (case (bits w 14 11)
                 ((0 1) whole)          ; DUP
                 (3 q)                  ; INS (general)
                 (5 (< size (if q 3 2))) ; SMOV
                 (7 (eq q (= size 3))))) ; UMOV
           :bits))))

(defun simd-kind (w)
  "How the host can run an AdvSIMD instruction as it is: :bits, one that neither goes by FPCR nor changes FPSR; :state,
   one that may (saturating integers set FPSR's QC); nil for any other word."
  (flet ((vector-or-scalar (mask value)
           (or (is w (logior mask #x90000000) value)
               (is w (logior mask #xd0000000) (logior value #x50000000)))))
    (cond ((crypto-feature w) (and (feature-p (crypto-feature w)) :bits))
          ((not (is w #x8e000000 #x0e000000)) nil)
          ((vector-or-scalar #x0f200400 #x0e200400) (simd-three-same w))
          ((vector-or-scalar #x0f3e0c00 #x0e300800) (simd-across w))
          ((vector-or-scalar #x0f3e0c00 #x0e200800) (simd-two-misc w))
          ((vector-or-scalar #x0f200c00 #x0e200000) (simd-three-different w))
          ((is w #x9ff80400 #x0f000400) ; MOVI and the like
           (unless (or (logbitp 11 w) (and (= (bits w 15 12) 15) (logbitp 29 w) (not (logbitp 30 w)))) :bits))
          ((vector-or-scalar #x0f800400 #x0f000400) (when (/= (bits w 22 19) 0) (simd-shift w)))
          ((vector-or-scalar #x0f000400 #x0f000000) (simd-by-element w))
          ((is w #x9fe08400 #x0e000400) (simd-copy w))
          ((is w #xffe0fc00 #x5e000400) (when (/= (bits w 19 16) 0) :bits)) ; DUP (element), scalar
          ((is w #xbfe08c00 #x0e000000) :bits)                              ; TBL, TBX
          ((is w #xbf208c00 #x0e000800)                                     ; UZP, TRN, ZIP
           (when (and (/= (bits w 13 12) 0) (or (logbitp 30 w) (/= (bits w 23 22) 3))) :bits))
          ((is w #xbfe08400 #x2e000000) (when (or (logbitp 30 w) (not (logbitp 14 w))) :bits))))) ; EXT

(defun simd (w)
  "Scalar floating point and AdvSIMD."
  (cond ((fp-arithmetic-p w) (copy-insn w nil nil nil nil))
        ((fp-conversion w) (if (eq (fp-conversion w) :to) (copy-insn w :w nil nil nil) (copy-insn w nil :r nil nil)))
        ((is w #x7f20fc00 #x1e200000)   ; FMOV between a general register and a V one
         (let ((ftype (bits w 23 22)) (sf (bits w 31 31)) (rmode (bits w 20 19)) (opcode (bits w 18 16)))
           (when (and (>= opcode 6)
                      (or (and (= rmode 0) (<= ftype 1) (= sf ftype)) (and (= rmode 1) (= ftype 2) (= sf 1))))
             (if (= opcode 6) (copy-insn w :w nil nil nil) (copy-insn w nil :r nil nil)))))
        ((or (and (is w #xffa07c00 #x1e204000) (<= (bits w 20 15) 2)) ; FMOV, FABS, FNEG
             (is w #xffa00c00 #x1e200c00)                             ; FCSEL
             (is w #xffa01fe0 #x1e201000))                            ; FMOV (immediate)
         (copy-insn w nil nil nil nil))
        ((null (simd-kind w)) nil)
        ((is w #xbfe0ec00 #x0e002c00) (copy-insn w :w nil nil nil)) ; SMOV, UMOV
        ((is w #xbfe0ec00 #x0e000c00) (copy-insn w nil :r nil nil)) ; DUP, INS (general)
        (t (copy-insn w nil nil nil nil))))

(defun system (w)
  (let ((read (logbitp 21 w)) (rt (bits w 4 0)) (reg (bits w 20 5)))
    (cond
      ((is w #xfffff01f #xd503201f) :next) ; hints
      ((and (is w #xfffff01f #xd503301f) (<= 4 (bits w 7 5) 6)) :next) ; DSB, DMB, ISB: there is one CPU
      ((and **monitor** (is w #xfffff0ff #xd503305f)) (close-monitor) :next) ; CLREX
      ((is w #xffffffe0 #xd50b7420) (dc-zva rt) :next)
      ((member reg '(#xde82 #xda10))    ; TPIDR_EL0, NZCV
       (let ((tpidr (= reg #xde82)))
         (if read
             (unless (= rt 31)
               (let ((r (dest-reg rt +t0+)))
                 (if tpidr (ldr-imm 3 r +st+ +misc-tpidr+) (mrs-nzcv r))
                 (finish-reg rt r)))
             (let ((r (load-reg-zr rt +t0+)))
               (if tpidr (str-imm 3 r +st+ +misc-tpidr+) (msr-nzcv r))))
         :next))
      ((member reg '(#xda20 #xda21))    ; FPCR, FPSR: the host's are the guest's here (translate-block)
       (let ((fpcr (= reg #xda20)))
         (cond ((not read)
                (let ((r (load-reg-zr rt +t0+)))
                  (cond (fpcr (mask-fpcr +t2+ r) (msr-fpcr +t2+))
                        (t (mov-const +t3+ +fpsr-bits+)
                           (put (logior #x0a000000 (ash +t3+ 16) (ash r 5) +t2+)) ; AND Wd, Wn, Wm
                           (msr-fpsr +t2+)))))
               ((/= rt 31)
                (let ((r (dest-reg rt +t0+)))
                  (if fpcr (mrs-fpcr r) (mrs-fpsr r))
                  (finish-reg rt r)))))
       :next)
      ((and read (member reg '(#xd801 #xd807))) ; CTR_EL0, DCZID_EL0: what kwemu says
       (unless (= rt 31)
         (let ((r (dest-reg rt +t0+))) (mov-const r (if (= reg #xd801) #x8444c004 4)) (finish-reg rt r)))
       :next))))

(defun branch-sys (w)
  (flet ((target (off) (u64 (+ (insn-pc) off)))
         (link () (mov-const 30 (+ (insn-pc) 4))))
    (cond
      ((is w #x7c000000 #x14000000)     ; B, BL
       (when (logbitp 31 w) (link))
       (jump-to (target (sext (ash (bits w 25 0) 2) 28)))
       :end)
      ((or (is w #x7e000000 #x34000000) (is w #x7e000000 #x36000000)) ; CBZ, CBNZ, TBZ, TBNZ
       (let ((r (load-reg-zr (bits w 4 0) +t2+)) (test (logbitp 25 w)))
         (put (logior (logandc2 w (if test #x7ffff #xffffff)) r))
         (side-exit (target (if test (sext (ash (bits w 18 5) 2) 16) (sext (ash (bits w 23 5) 2) 21))))
         :next))
      ((is w #xff000010 #x54000000)     ; B.cond
       (put (logandc2 w (ash #x7ffff 5)))
       (side-exit (target (sext (ash (bits w 23 5) 2) 21)))
       :next)
      ((is w #xffe0001f #xd4000001)     ; SVC
       (exit-at (+ (insn-pc) 4) (exit-word +exit-syscall+))
       :end)
      ((or (is w #xfffffc1f #xd61f0000) (is w #xfffffc1f #xd63f0000) (is w #xfffffc1f #xd65f0000)) ; BR, BLR, RET
       (mov-reg +t1+ (load-reg-zr (bits w 9 5) +t1+))
       (when (= (bits w 24 21) 1) (link))
       (b-to-stub **stub-dispatch**)
       :end)
      ((is w #xffc00000 #xd5000000) (system w)))))

;;; Loads and stores

(defun close-monitor ()
  (mov-const +t2+ +no-tag+)
  (ldr-imm 3 +t1+ +st+ +misc-resv+)
  (str-imm 3 +t2+ +t1+ 0))

(defun dc-zva (rt)
  (align-down +t0+ (load-reg-zr rt +t3+) 6)
  (tlb-check t 6)
  (insert-page-offset +t1+ +t0+)
  (loop for off from 0 below 64 by 16 do (stp-x +zr+ +zr+ +t1+ off)))
(defun tlb-check (write size)
  "Check an access of 2^size bytes at t0, and leave the host address of its page in t1. An entry is found by the first
   byte's page and tagged with the last one's, so an access of two pages always misses. The second way is looked at out
   of line; a miss of both leaves the block, before anything of the instruction happened.
   While the processor speculates past the check, t1 is another entry's page or 0, and the access starts in that page
   and ends at most 63 bytes past it: it never reaches an address of the guest's choice."
  (let ((off (+ +tlb+ (if write 16 0))) (access 0) (k **k**) (pc (insn-pc)))
    (flet ((way (off)
             (ubfx +t1+ +t0+ 12 +tlb-bits+)
             (add-reg +t1+ +st+ +t1+ 6)
             (ldp-x +t3+ +t1+ +t1+ off)
             (eor-lsr +t3+ +t3+ +t2+ 12)))
      (add-imm +t2+ +t0+ (1- (ash 1 size)))
      (way off)
      (cbnz-x +t3+)
      (setf access **pos**)
      (later (lambda ()
               (way (+ off 32))
               (cbz-x +t3+)
               (patch (1- **pos**) access)
               (str-imm 3 +t0+ +st+ +misc-va+)
               (exit-at pc (exit-word +exit-miss+ :refund (- **n** k) :size size :write write)))))))

(defun access (w mode &key load pair simd form size (imm 0))
  "One load or store: the address, the check, the access, the writeback. form: the bits of the host's instruction that
   say what is accessed. size: the log2 of one register's bytes. mode: :offset, :pre, :post, :reg, :literal."
  (let ((rt (bits w 4 0)) (rn (bits w 9 5)) (rt2 (bits w 14 10)))
    (flet ((data-reg (g scratch)
             (cond (simd g) ((= g 31) +zr+) (load (dest-reg g scratch)) (t (load-reg g scratch))))
           (loaded (g r) (when (and load (not simd) (/= g 31)) (finish-reg g r))))
      (case mode
        (:literal (mov-const +t0+ (u64 (+ (insn-pc) imm))))
        (:reg (let ((base (load-reg rn +t3+)) (index (load-reg-zr (bits w 20 16) +t2+)))
                (put (logior #x8b200000 (ash index 16) (ash (bits w 15 13) 13) (ash (if (logbitp 12 w) size 0) 10)
                              (ash base 5) +t0+))))
        (t (add-const +t0+ (load-reg rn +t3+) (if (eq mode :post) 0 imm))))
      (tlb-check (not load) (if pair (1+ size) size))
      (if pair
          (let ((r1 (data-reg rt +t2+)) (r2 (data-reg rt2 +t3+)))
            (insert-page-offset +t1+ +t0+)
            (put (logior form #x29000000 (ash r2 10) (ash +t1+ 5) r1))
            (loaded rt r1)
            (loaded rt2 r2))
          (let ((r (data-reg rt +t3+)))
            (page-offset +t2+ +t0+)
            (put (logior form #x38206800 (ash +t2+ 16) (ash +t1+ 5) r))
            (loaded rt r)))
      (case mode
        (:pre (set-reg rn +t0+))
        (:post (add-const +t0+ +t0+ imm) (set-reg rn +t0+)))
      :next)))

(defun aligned-address (rn scale write)
  "The guest's register rn in t0. What is no multiple of 2^scale leaves as a miss does; filling the TLB does not help it,
   and then it is kwemu's."
  (add-imm +t0+ (load-reg rn +t3+) 0)
  (when (plusp scale)
    (ubfx +t2+ +t0+ 0 scale)
    (cbnz-x +t2+)
    (let ((k **k**) (pc (insn-pc)))
      (later (lambda ()
               (str-imm 3 +t0+ +st+ +misc-va+)
               (exit-at pc (exit-word +exit-miss+ :refund (- **n** k) :size scale :write write)))))))

(defun atomic (w)
  "LDADD and its like, SWP, CAS: the host's own instruction at the host's address. All need to write, a CAS that does not
   store too, so none touches a page with translations. As kwemu's, they leave the exclusive monitor alone. CASP is
   kwemu's, and LDAPR, which not every kwemu runs."
  (let* ((size (bits w 31 30)) (rs (bits w 20 16)) (rn (bits w 9 5)) (rt (bits w 4 0))
         (cas (is w #x3fa07c00 #x08a07c00)))
    (when (and (feature-p +isa-lse+)
               (or cas (is w #x3f208c00 #x38200000) (is w #x3f20fc00 #x38208000)))
      (aligned-address rn size t)
      (tlb-check t size)
      (insert-page-offset +t1+ +t0+)
      ;; It is aligned: this changes nothing, but is what the verifier sees. On an address that is not, the host's may fault
      (when (plusp size) (align-down +t1+ +t1+ size))
      (let ((s (load-reg-zr rs +t2+))
            (r (cond (cas (load-reg-zr rt +t3+)) ((= rt 31) +zr+) (t (dest-reg rt +t3+)))))
        (put (dpb s (byte 5 16) (dpb +t1+ (byte 5 5) (dpb r (byte 5 0) w))))
        (let ((g (if cas rs rt))) (unless (= g 31) (finish-reg g (if cas s r)))))
      :next)))

(defun exclusive (w)
  "LDXR, STXR, their pairs, LDAR, STLR and the like. There is one CPU: they are plain accesses, but for the monitor, which
   is kwemu's own. So whatever is left to kwemu, every fault among it, finds the monitor as this code left it."
  (let* ((size (bits w 31 30)) (ordered (logbitp 23 w)) (load (logbitp 22 w)) (pair (logbitp 21 w))
         (rs (bits w 20 16)) (rn (bits w 9 5)) (rt (bits w 4 0)) (rt2 (bits w 14 10))
         (scale (if pair (1+ size) size)))
    (labels ((aligned () (aligned-address rn scale (not load)))
             (plain ()
               (access w :offset :load load :pair pair :size size
                         :form (logior (if pair (ash (logand size 1) 31) (ash size 30)) (if load (ash 1 22) 0))))
             (unless-zero (r) (cbnz-x r) (1- **pos**))
             (status (v)
               (unless (= rs 31)
                 (let ((r (dest-reg rs +t2+))) (mov-const r v) (finish-reg rs r)))
               (close-monitor)))
      (cond
        (ordered (when (and (not pair) (logbitp 15 w) (= rs 31) (= rt2 31))
                   (aligned)
                   (plain)))
        ((not **monitor**) nil)
        ((if pair (or (< size 2) (and load (= rt rt2))) (/= rt2 31)) nil)
        (load (when (= rs 31)
                (aligned)
                (plain)
                (ldr-imm 3 +t1+ +st+ +misc-resv+)
                (str-imm 3 +t0+ +t1+ 0)
                (mov-const +t2+ (ash 1 scale))
                (ldr-imm 3 +t1+ +st+ +misc-resv-size+)
                (str-imm 2 +t2+ +t1+ 0)
                :next))
        (t (aligned)
           (ldr-imm 3 +t1+ +st+ +misc-resv+)
           (ldr-imm 3 +t1+ +t1+ 0)
           (eor-lsr +t1+ +t1+ +t0+ 0)
           (let ((elsewhere (unless-zero +t1+)))
             (ldr-imm 3 +t1+ +st+ +misc-resv-size+)
             (ldr-imm 2 +t1+ +t1+ 0)
             (mov-const +t2+ (ash 1 scale))
             (eor-lsr +t1+ +t1+ +t2+ 0)
             (let ((other-size (unless-zero +t1+)))
               (plain)
               (status 0)
               (put #x14000000)
               (let ((done (1- **pos**)))
                 (patch elsewhere **pos**)
                 (patch other-size **pos**)
                 (status 1)
                 (patch done **pos**))))
           :next)))))

(defun structure-bytes (w)
  "The bytes that LD1 ... LD4 or ST1 ... ST4 loads or stores; nil for any other word, those of later architectures among
   them (LDAP1, STL1)"
  (let ((q (logbitp 30 w)) (size (bits w 11 10)))
    (when (and (is w #xbe000000 #x0c000000) (or (logbitp 23 w) (= (bits w 20 16) 0)))
      (if (logbitp 24 w)
          ;; One element of each register, or one for all of its elements
          (let ((scale (case (bits w 15 14)
                         (0 0)
                         (1 (and (not (logbitp 10 w)) 1))
                         (2 (cond ((= size 0) 2) ((and (= size 1) (not (logbitp 12 w))) 3)))
                         (t (and (logbitp 22 w) (not (logbitp 12 w)) size)))))
            (and scale (ash (+ 1 (bits w 21 21) (* 2 (bits w 13 13))) scale)))
          (let* ((op (bits w 15 12)) (registers (case op ((0 2) 4) ((4 6) 3) ((8 10) 2) (7 1))))
            (and registers (not (logbitp 21 w))
                 (or q (< size 3) (member op '(2 6 7 10))) ; only LD1 and ST1 have registers of one element
                 (* registers (if q 16 8))))))))

(defun load-store-structure (w)
  "The host's instruction has the V registers of the guest's, but the address is in t1, and writing it back is done here.
   The check is of a power of 2: 3 registers near a page's end may go to kwemu though all of them are in the page."
  (let ((bytes (structure-bytes w)) (rn (bits w 9 5)) (rm (bits w 20 16)))
    (when bytes
      (add-imm +t0+ (load-reg rn +t3+) 0)
      (tlb-check (not (logbitp 22 w)) (integer-length (1- bytes)))
      (insert-page-offset +t1+ +t0+)
      (put (dpb +t1+ (byte 5 5) (logandc2 w #x009f0000))) ; no writeback, no Rm
      (when (logbitp 23 w)
        (if (= rm 31) (add-imm +t0+ +t0+ bytes) (add-reg +t0+ +t0+ (load-reg rm +t2+) 0))
        (set-reg rn +t0+))
      :next)))

(defun load-store (w)
  (cond ((or (is w #x3fa07c00 #x08a07c00) (is w #x3f200c00 #x38200000)) (atomic w))
        ((is w #x3f000000 #x08000000) (exclusive w))
        ((is w #xbe000000 #x0c000000) (load-store-structure w))
        ((is w #x3b000000 #x18000000) (load-literal w))
        ((is w #x38000000 #x28000000) (load-store-pair w))
        ((or (is w #x3b000000 #x38000000) (is w #x3b000000 #x39000000)) (load-store-one w))))

(defun load-literal (w)
  (let ((opc (bits w 31 30)) (imm (sext (ash (bits w 23 5) 2) 21)))
    (flet ((form (size form &optional simd) (access w :literal :load t :simd simd :form form :size size :imm imm)))
      (if (logbitp 26 w)
          (case opc
            (0 (form 2 #x84400000 t))
            (1 (form 3 #xc4400000 t))
            (2 (form 4 #x04c00000 t)))
          (case opc
            (0 (form 2 #x80400000))
            (1 (form 3 #xc0400000))
            (2 (form 2 #x80800000))     ; LDRSW
            (3 :next))))))              ; PRFM

(defun load-store-pair (w)
  (let ((index (bits w 25 23)) (opc (bits w 31 30)) (load (logbitp 22 w)) (simd (logbitp 26 w))
        (rt (bits w 4 0)) (rt2 (bits w 14 10)) (rn (bits w 9 5)))
    (unless (or (> index 3) (= opc 3)
                (and (not simd) (= opc 1) (or (not load) (= index 0)))
                ;; What the architecture leaves open, kwemu decides
                (and load (= rt rt2))
                (and load (not simd) (oddp index) (/= rn 31) (or (= rn rt) (= rn rt2))))
      (let ((size (cond (simd (+ 2 opc)) ((= opc 2) 3) (t 2))))
        (access w (case index (1 :post) (3 :pre) (t :offset))
                :load load :pair t :simd simd :form (logand w #xc4400000) :size size
                :imm (* (sext (bits w 21 15) 7) (ash 1 size)))))))

(defun load-store-one (w)
  (let* ((size (bits w 31 30)) (opc (bits w 23 22)) (simd (logbitp 26 w)) (unsigned (logbitp 24 w))
         (kind (bits w 11 10)) (by-register (and (not unsigned) (logbitp 21 w)))
         (scale (if (and simd (>= opc 2)) 4 size))
         (mode (cond (unsigned :offset) (by-register :reg) ((= kind 1) :post) ((= kind 3) :pre) (t :offset)))
         (writeback (member mode '(:pre :post)))
         (load (if simd (oddp opc) (/= opc 0)))
         (unprivileged (and (not unsigned) (not by-register) (= kind 2))))
    (cond ((and simd (>= opc 2) (/= size 0)) nil)
          ((and by-register (or (/= kind 2) (not (logbitp 14 w)))) nil)
          ((and simd unprivileged) nil)
          ((and (not simd) (= opc 2) (= size 3)) (unless (or writeback unprivileged) :next)) ; PRFM
          ((and (not simd) (= opc 3) (> size 1)) nil)
          ((and load (not simd) writeback (/= (bits w 9 5) 31) (= (bits w 9 5) (bits w 4 0))) nil)
          (t (access w mode :load load :simd simd :form (logand w #xc4c00000) :size scale
                     :imm (if unsigned (ash (bits w 21 10) scale) (sext (bits w 20 12) 9)))))))

(defun emit-insn (w)
  (cond ((is w #x1c000000 #x10000000) (dp-imm w))
        ((is w #x1c000000 #x14000000) (branch-sys w))
        ((is w #x0a000000 #x08000000) (load-store w))
        ((is w #x0e000000 #x0a000000) (dp-reg w))
        ((is w #x0e000000 #x0e000000) (simd w))))

(defun fp-ahead-p (count word)
  "Whether an instruction up to the block's end needs the guest's FPCR and FPSR."
  (declare (type function word))
  (loop for k below (min count +max-block+)
        for w = (funcall word k)
        do (cond ((fp-state-word-p w) (return t))
                 ((or (is w #x7c000000 #x14000000) (is w #xfe000000 #xd6000000) (is w #xffe0001f #xd4000001)) (return nil)))))

(defun translate-block (pc count word)
  "Translate the block at the guest's pc, of at most count instructions; (funcall word k) is the k-th. Its code is
   the first **pos** words of **w**, to run at word **at** of the code area. Returns its instructions: it ends at a
   branch that is always taken, an SVC, or before an instruction left to kwemu (0 when that is the first)."
  (declare (type function word))
  (setf **pos** 0 **block-pc** pc **cold** '() **k** 0 **links** '())
  (add-imm +left+ +left+ 0)             ; the charge, once the block's length is known
  (put (logior #xb7f80000 +left+))     ; TBNZ x26, #63
  (later (lambda () (exit-at pc (exit-word +exit-budget+ :refund **n**))))
  ;; At the head, for a branch inside the block could skip it anywhere else
  (when (fp-ahead-p count word)
    (ldr-imm 3 +t0+ +st+ +misc-fp+)
    (cbz-x +t0+)
    (let ((back **pos**))
      (later (lambda ()
               (adr-back +t1+ back)
               (b-to-stub **stub-fp-load**)))))
  (let ((ended nil) (n 0))
    (loop while (and (not ended) (< n (min count +max-block+)))
          do (setf **k** n (aref **starts** n) **pos**)
             (case (emit-insn (funcall word n))
               (:next (incf n))
               (:end (incf n) (setf ended t))
               (t (return))))
    (setf **n** n)
    (when (plusp n)
      (setf (aref **w** 0) (logior #xd1000000 (ash n 10) (ash +left+ 5) +left+))
      (unless ended (jump-to (u64 (+ pc (* 4 n))) (u64 (+ pc (* 4 (1- n))))))
      (loop while **cold**
            do (destructuring-bind (branch . fn) (pop **cold**)
                 (patch branch **pos**)
                 (funcall (the function fn)))))
    n))

;;; ---- The code all blocks share ----

(defparameter *home-pairs* '((0 1) (2 3) (4 5) (6 7) (8 9) (10 11) (12 13) (14 15) (19 20) (21 22)))

(defun emit-entry ()
  "Called as a C function: (state, block's code, instructions) -> instructions left."
  (put #xd10303ff)                     ; SUB sp, sp, #192
  (loop for (a b) in '((19 20) (21 22) (23 24) (25 26) (27 28) (29 30)) for off from 0 by 16 do (stp-x a b 31 off))
  (loop for (a b) in '((8 9) (10 11) (12 13) (14 15)) for off from 96 by 16
        do (put (logior #x6d000000 (ash (ash off -3) 15) (ash b 10) (ash 31 5) a))) ; STP Da, Db
  (mov-reg +st+ 0) (mov-reg +t3+ 1) (mov-reg +left+ 2)
  (put #xd5033fdf)                     ; ISB: another thread may have written the code
  (ldr-imm 3 +t0+ +st+ +misc-vregs+)
  (loop for q from 0 below 32 by 2 do (ldp-q q (1+ q) +t0+ (* 16 q)))
  (ldr-imm 3 +t0+ +st+ +misc-nzcv+)
  (msr-nzcv +t0+)
  (add-imm +t0+ +st+ -256)
  (loop for (a b) in *home-pairs* do (ldp-x a b +t0+ (* 8 a)))
  (load-slot 23 23) (load-slot 30 30)
  (br +t3+))

(defun unless-equal (a b fn)
  "The code of fn, passed over when registers a and b are the same; a is lost."
  (eor-lsr a a b 0)
  (cbz-x a)
  (let ((at (1- **pos**))) (funcall fn) (patch at **pos**)))

(defconstant +fpcr-off+ -20 "From the guest's V registers, in struct kw_regs")
(defconstant +fpsr-off+ -16)

(defun emit-fp-load ()
  "The guest's FPCR and FPSR in place of the host's, which are kept; go on at t1. A write is dear: only of what differs.
   The flags stay as they are. +misc-fp+ is set before the first write: an interrupt's throw after it finds that there is
   something to put back (direct-run)."
  (mrs-fpcr +t0+)
  (str-imm 3 +t0+ +st+ +misc-host-fpcr+)
  (mrs-fpsr +t0+)
  (str-imm 3 +t0+ +st+ +misc-host-fpsr+)
  (mov-const +t2+ 1)
  (str-imm 3 +t2+ +st+ +misc-fp+)
  (ldr-imm 3 +t2+ +st+ +misc-vregs+)
  (ldur-w +t3+ +t2+ +fpsr-off+)
  (unless-equal +t0+ +t3+ (lambda () (msr-fpsr +t3+)))
  (ldr-imm 3 +t0+ +st+ +misc-host-fpcr+)
  (ldur-w +t3+ +t2+ +fpcr-off+)
  (mask-fpcr +t3+ +t3+)
  (unless-equal +t0+ +t3+ (lambda () (msr-fpcr +t3+)))
  (br +t1+))

(defun emit-exit ()
  "t0: an exit-word, t1: the guest's pc"
  (str-imm 3 +t0+ +st+ +misc-reason+)
  (str-imm 3 +t1+ +st+ +misc-pc+)
  (mrs-nzcv +t0+)
  (str-imm 3 +t0+ +st+ +misc-nzcv+)
  (add-imm +t0+ +st+ -256)
  (loop for (a b) in *home-pairs* do (stp-x a b +t0+ (* 8 a)))
  (store-slot 23 23) (store-slot 30 30)
  (ldr-imm 3 +t0+ +st+ +misc-vregs+)
  (loop for q from 0 below 32 by 2 do (stp-q q (1+ q) +t0+ (* 16 q)))
  ;; The guest's FPCR and FPSR go back to struct kw_regs, and the host's to their place, if emit-fp-load was there
  (ldr-imm 3 +t1+ +st+ +misc-fp+)
  (cbz-x +t1+)
  (let ((not-loaded (1- **pos**)))
    (mrs-fpcr +t1+)
    (stur-w +t1+ +t0+ +fpcr-off+)
    (ldr-imm 3 +t2+ +st+ +misc-host-fpcr+)
    (unless-equal +t1+ +t2+ (lambda () (msr-fpcr +t2+)))
    (mrs-fpsr +t1+)
    (stur-w +t1+ +t0+ +fpsr-off+)
    (ldr-imm 3 +t2+ +st+ +misc-host-fpsr+)
    (unless-equal +t1+ +t2+ (lambda () (msr-fpsr +t2+)))
    (str-imm 3 +zr+ +st+ +misc-fp+)
    (patch not-loaded **pos**))
  (mov-reg 0 +left+)
  (loop for (a b) in '((8 9) (10 11) (12 13) (14 15)) for off from 96 by 16
        do (put (logior #x6d400000 (ash (ash off -3) 15) (ash b 10) (ash 31 5) a)))
  (loop for (a b) in '((19 20) (21 22) (23 24) (25 26) (27 28) (29 30)) for off from 0 by 16 do (ldp-x a b 31 off))
  (put #x910303ff)                     ; ADD sp, sp, #192
  (put #xd65f03c0))                    ; RET

(defun jump-index (pc)
  "The jump cache's entry of a pc; the other way is at (logxor index 2^13)."
  (ldb (byte +jump-bits+ 2) (logxor pc (ash pc (- +jump-bits+)))))

(defun emit-dispatch (&optional link)
  "Go on at the guest's pc in t1. The flags stay as they are.
   link: a slot goes there (t1: its place in the state, in 8 bytes), and from now on straight to the block found. For :far,
   a link to another page, its address is noted for new-epoch, before anything is in it: an interrupt's throw between the
   two must not leave a link nobody undoes. With no room to note it, it stays as it is."
  (let ((exits '()))
    (labels ((leave (reason) (push (cons (1- **pos**) reason) exits))
             (set-link ()
               (let ((full nil))
                 (ldr-imm 3 +t2+ +st+ +misc-link-slot+)
                 (when (eq link :far)
                   (ldr-imm 3 +t3+ +st+ +misc-linked+)
                   (tbnz +t3+ +linked-bits+)
                   (setf full (1- **pos**))
                   (add-reg +t1+ +st+ +t3+ 3)
                   (add-imm +t1+ +t1+ (logandc2 +linked+ 4095))
                   (str-imm 3 +t2+ +t1+ (logand +linked+ 4095))
                   (add-imm +t3+ +t3+ 1)
                   (str-imm 3 +t3+ +st+ +misc-linked+))
                 (str-imm 3 +t0+ +t2+ 0)
                 (when full (patch full **pos**))))
             (way (second)
               (eor-lsr +t0+ +t1+ +t1+ +jump-bits+)
               (ubfx +t0+ +t0+ 2 +jump-bits+)
               (when second (put (logior #xd2400000 (ash (- 64 (1- +jump-bits+)) 16) (ash +t0+ 5) +t0+))) ; EOR #2^13
               (add-reg +t0+ +st+ +t0+ 4)
               (add-imm +t0+ +t0+ (logandc2 +jump+ 4095))
               (ldr-imm 3 +t3+ +t0+ (logand +jump+ 4095))
               (eor-lsr +t3+ +t3+ +t2+ 0)
               (cbnz-x +t3+)
               (1- **pos**))
             (hit ()
               (ldr-imm 3 +t0+ +t0+ (+ (logand +jump+ 4095) 8))
               (when link (set-link))
               (br +t0+)))
      (when link
        (add-reg +t2+ +st+ +t1+ 3)
        (str-imm 3 +t2+ +st+ +misc-link-slot+)
        (ldr-imm 3 +t1+ +t2+ 8))
      (ldr-imm 3 +t0+ +st+ +misc-irq+)
      (ldr-imm 2 +t0+ +t0+ 0)
      (cbnz-w +t0+)
      (leave +exit-irq+)
      ;; A pc of 2^48 or more, or not of a word, has no translation, and its tag could be another's
      (put (logior #x92000000 (ash 1 22) (ash 16 16) (ash 17 10) (ash +t1+ 5) +t0+)) ; AND #0xffff000000000003
      (cbnz-x +t0+)
      (leave +exit-lookup+)
      (ldr-imm 3 +t2+ +st+ +misc-epoch+)
      (eor-lsr +t2+ +t2+ +t1+ 0)
      (let ((miss (way nil)))
        (hit)
        (patch miss **pos**))
      (push (cons (way t) +exit-lookup+) exits)
      (hit)
      (loop for (branch . reason) in exits
            do (patch branch **pos**)
               (mov-const +t0+ reason)
               (b-to-stub **stub-exit**)))))
