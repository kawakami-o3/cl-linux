;;;; What keeps a fault of the translator (a64.lisp) from giving the guest the host: a block's machine code is checked
;;;; before it can run. After go-linux's internal/translate/verify.go.
;;;;
;;;; verify-block sees only the words, and follows every path through them with what each scratch register holds. It
;;;; refuses a block unless
;;;;  - its loads and stores are: the state's words listed in state-access; the interrupt word and the exclusive monitor,
;;;;    through their pointers there; and the guest's memory, in the page of a TLB entry (one for stores, for a store),
;;;;    at the address's offset in its page, once the entry's tag matched the pages of the access's first and last bytes.
;;;;    A processor that speculates past the match starts in a page some entry has, or in the empty entry's page 0, and
;;;;    ends at most 63 bytes past it. Atomics' addresses are aligned besides: at others the host's may fault;
;;;;  - it goes nowhere but to its own words, the stubs, and through a link slot of its own;
;;;;  - what the guest can see (its registers, memory and flags, the pc a block leaves at) is made of what came from there,
;;;;    and of constants: never a host address;
;;;;  - it names none of x18, x28, x29 and sp, never writes x25, and changes x26 only by the charge at its start and by
;;;;    giving some of it back. Every loop in it passes the charge, and no path gives all of it back;
;;;;  - it leaves for Lisp with a constant reason that Lisp knows, and with the refund that goes with it: at a miss with the pc too;
;;;;  - what goes by FPCR and FPSR, or writes them, runs only with the guest's in the host's (stub-fp-load), and nothing
;;;;    but FPCR's known bits is written there.
;;;; That the instructions do what the guest's do is not its business: the tests compare them with kwemu.
;;;; Trusted: the stubs, made once from fixed code; what Lisp puts in the TLB and the link slots; and, for SIMD and
;;;; floating point, a64.lisp's word on which instructions exist. None of those touches memory.
(in-package :cl-linux)

;;; ---- Values: what a scratch register holds, in a fixnum ----
;;; :unknown
;;; :guest at             a value of the guest's; at: the word that wrote it, for t0
;;; :last at k            t0 + k, for the t0 written at that word (also the guest's, as those up to :fpcr)
;;; :offset at            t0's offset in its page
;;; :index at             the TLB's set for t0
;;; :fpcr                 FPCR's known bits of something
;;; :set at, :tag at entry, :page at entry   the set's address, the tag of one of its four entries, its page
;;; :match at entry k     0 if the tag is that of t0 + k
;;; :checked at entry k   the page, once it was; :host at entry k: with t0's offset put in
;;; :aligned at entry k   :host's, moved down to a multiple of k + 1
;;; :irq :irq-word :fp-flag :monitor :monitor-size   what the state's words of these names hold or point at
;;; :code at              the address of a word of the block
;;; :link                 what a link slot holds; its index is where a constant is
;;; Beside each there is the constant it is, or -1. The control flow has no loops but through word 0, where nothing is
;;; known: so what the same word wrote was written at the same time.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *value-kinds*
    '(:unknown :guest :last :offset :index :fpcr :set :tag :page :match :checked :host :aligned :irq :irq-word :fp-flag :monitor
      :monitor-size :code :link))
  (defun kind-number (kind) (or (position kind *value-kinds*) (error "no kind of value: ~s" kind))))
(defconstant +guest+ (kind-number :guest))
(defmacro value (kind &key (at 0) (entry 0) (k 0))
  "entry: 1 for a store's, plus 2 for the second way's"
  `(the fixnum (logior ,(kind-number kind) (ash (the (integer 0 8191) ,at) 5) (ash (the (integer 0 3) ,entry) 18) (ash (the (integer 0 63) ,k) 20))))
(defmacro value-at (v) `(ldb (byte 13 5) ,v))
(defmacro value-entry (v) `(ldb (byte 2 18) ,v))
(defmacro value-k (v) `(ldb (byte 6 20) ,v))
(defmacro kind-p (v kind) `(= (ldb (byte 5 0) ,v) ,(kind-number kind)))
(defmacro guest-kind-p (v) `(<= ,(kind-number :guest) (ldb (byte 5 0) ,v) ,(kind-number :fpcr)))

(defun integer-fields (w)
  "The register fields of a data-processing instruction on general registers, as in copy-insn (rd rn rm ra), if it is
   one of ARMv8.0's, or a CRC32, that has no other effect than on them and the flags; else nil. Not the translator's
   tables: one that takes a field for another, or for none, is to be found here."
  (declare (type word w))
  (let ((sf (logbitp 31 w)) (n (logbitp 22 w)))
    (flet ((w-size-p (&rest bits) (or sf (notany (lambda (b) (logbitp b w)) bits)))) ; those that must be 0 for W registers
      (cond
        ((is w #x1f800000 #x11000000) (list (if (logbitp 29 w) :w :sp) :sp nil nil)) ; ADD, SUB (immediate)
        ((is w #x1f800000 #x12000000)   ; AND, ORR, EOR, ANDS (immediate)
         (and (w-size-p 22) (valid-bit-mask-p (if n 1 0) (bits w 15 10) (if sf 1 0))
              (list (if (= (bits w 30 29) 3) :w :sp) :r nil nil)))
        ((is w #x1f800000 #x12800000)   ; MOVN, MOVZ, MOVK
         (case (bits w 30 29) ((0 2) (and (w-size-p 22) '(:w nil nil nil))) (3 (and (w-size-p 22) '(:rw nil nil nil)))))
        ((is w #x1f800000 #x13000000)   ; SBFM, BFM, UBFM
         (and (eq sf n) (w-size-p 21 15) (case (bits w 30 29) ((0 2) '(:w :r nil nil)) (1 '(:rw :r nil nil)))))
        ((is w #x7fa00000 #x13800000) (and (eq sf n) (w-size-p 15) '(:w :r t nil))) ; EXTR
        ((is w #x1f000000 #x0a000000) (and (w-size-p 15) '(:w :r t nil)))           ; logical, a shifted register
        ((is w #x1f200000 #x0b000000) (and (w-size-p 15) (/= (bits w 23 22) 3) '(:w :r t nil))) ; ADD, SUB, the same
        ((is w #x1fe00000 #x0b200000) (and (<= (bits w 12 10) 4) (list (if (logbitp 29 w) :w :sp) :sp t nil))) ; extended
        ((is w #x1fe0fc00 #x1a000000) '(:w :r t nil))                              ; ADC, SBC
        ((is w #x3fe00410 #x3a400000) (list nil :r (not (logbitp 11 w)) nil))      ; CCMN, CCMP
        ((is w #x3fe00800 #x1a800000) '(:w :r t nil))                              ; CSEL and the like
        ((is w #x7fe0f800 #x1ac00800) '(:w :r t nil))                              ; UDIV, SDIV
        ((is w #x7fe0f000 #x1ac02000) '(:w :r t nil))                              ; LSLV, LSRV, ASRV, RORV
        ((is w #x7fe0e000 #x1ac04000) ; CRC32, CRC32C: of X only the form for 8 bytes
         (and (eq sf (= (bits w 11 10) 3)) (feature-p +isa-crc32+) '(:w :r t nil)))
        ((or (is w #x7ffff800 #x5ac00000) (is w #x7ffffc00 #x5ac00800)             ; RBIT, REV16, REV
             (is w #xfffffc00 #xdac00c00) (is w #x7ffff800 #x5ac01000))            ; REV of X, CLZ, CLS
         '(:w :r nil nil))
        ((or (is w #x7fe00000 #x1b000000) (is w #xff600000 #x9b200000)) '(:w :r t t)) ; MADD, MSUB, and of W to X
        ((is w #xff60fc00 #x9b407c00) '(:w :r t nil))))))                             ; SMULH, UMULH

(defun simd-fields (w)
  "The same for SIMD and floating point: general registers appear in two groups of them only."
  (declare (type word w))
  (cond
    ((is w #x7f20fc00 #x1e200000)       ; between a general register and a V one
     (let ((move (>= (bits w 18 16) 6)) (type (bits w 23 22)))
       (and (if move
                (if (= (bits w 20 19) 0) (and (<= type 1) (= type (bits w 31 31))) (is w #xfff80000 #x9ea80000))
                (fp-conversion w))
            (if (member (bits w 18 16) '(2 3 7)) '(nil :r nil nil) '(:w nil nil nil)))))
    ((or (fp-arithmetic-p w)
         (and (is w #xffa07c00 #x1e204000) (<= (bits w 20 15) 2)) ; FMOV, FABS, FNEG
         (is w #xffa00c00 #x1e200c00)                             ; FCSEL
         (is w #xffa01fe0 #x1e201000))                            ; FMOV (immediate)
     '(nil nil nil nil))
    ((simd-kind w)
     (if (is w #xbfe08400 #x0e000400)
         (case (bits w 14 11) ((1 3) '(nil :r nil nil)) ((5 7) '(:w nil nil nil)) (t '(nil nil nil nil)))
         '(nil nil nil nil)))))

(defun structure-form (w)
  "Of LD1 ... LD4, ST1 ... ST4 at t1, with no writeback: whether it is a load, and all of its bytes"
  (declare (type word w))
  (let ((load (logbitp 22 w)) (register (if (logbitp 30 w) 16 8)) (size (bits w 11 10)) (s (logbitp 12 w)))
    (flet ((form (bytes) (when bytes (values :structure load bytes t))))
      (cond ((/= (bits w 9 5) +t1+) nil)
            ((is w #xbfbf0000 #x0c000000) ; registers
             (form (case (bits w 15 12)
                     (#b0111 register) (#b1010 (* 2 register)) (#b0110 (* 3 register)) (#b0010 (* 4 register)) ; LD1, ST1
                     ((#b1000 #b0100 #b0000)    ; LD2, LD3, LD4: not of one element each
                      (unless (and (= register 8) (= size 3)) (* (- 4 (ash (bits w 15 12) -2)) register))))))
            ((is w #xbf9f0000 #x0d000000) ; elements
             (let ((elements (1+ (logior (ash (bits w 13 13) 1) (bits w 21 21)))))
               (form (case (bits w 15 14)
                       (#b00 elements)
                       (#b01 (when (evenp size) (* 2 elements)))
                       (#b10 (case size (0 (* 4 elements)) (1 (unless s (* 8 elements)))))
                       (#b11 (when (and load (not s)) (* elements (ash 1 size)))))))))))) ; LD1R ... LD4R

(defun access-form (w)
  "Of a load or store of the guest's memory at t1 + t2 or, for a pair, at t1: whether it is a load, the log2 of one
   register's bytes (for a structure, all of its bytes), whether the registers are V ones; nil for any other instruction."
  (declare (type word w))
  (let ((v (logbitp 26 w)) (size (bits w 31 30)))
    (cond ((is w #x3b3ffc00 (logior #x38206800 (ash +t2+ 16)))
           (let ((opc (bits w 23 22)))
             (cond ((not v) (unless (or (and (= size 3) (>= opc 2)) (and (= size 2) (= opc 3))) (values :one (/= opc 0) size nil)))
                   ((<= opc 1) (values :one (= opc 1) size t))
                   ((= size 0) (values :one (= opc 3) 4 t)))))
          ((is w #x3b800000 #x29000000)
           (let ((load (logbitp 22 w)))
             (cond (v (unless (= size 3) (values :pair load (+ 2 size) t)))
                   ((= size 1) (when load (values :pair t 2 nil))) ; LDPSW
                   ((/= size 3) (values :pair load (if (= size 2) 3 2) nil)))))
          ((/= (bits w 9 5) +t1+) nil)
          ((and (is w #x3fa07c00 #x08a07c00) (feature-p +isa-lse+)) (values :compare-and-swap nil size nil))
          ((and (is w #x3f200c00 #x38200000) (or (not (logbitp 15 w)) (= (bits w 14 12) 0)) (feature-p +isa-lse+)) ; LDADD ..., SWP
           (values :atomic nil size nil))
          (t (structure-form w)))))

;;; By word of the block. Kept from one to the next, as **w** is: made anew for each they would bring the collector on
(declaim (type (simple-array fixnum (8192)) **next** **other** **given-at** **order**) (type (simple-vector 8192) **fp-at**)
         (type (simple-array fixnum (65536)) **values-at**) (type (simple-array bit (8192)) **come-to** **done**))
(sb-ext:defglobal **next** (make-array 8192 :element-type 'fixnum))   ; where it goes: on, or -1
(sb-ext:defglobal **other** (make-array 8192 :element-type 'fixnum))  ; and by a branch, or -1
(sb-ext:defglobal **values-at** (make-array 65536 :element-type 'fixnum)) ; what t0 to t3 hold before it, and the constants
(sb-ext:defglobal **fp-at** (make-array 8192 :initial-element nil))   ; :own, the host's own FPCR is there; :guest, the guest's
;; The most of the charge that was given back; -1: straight from the test of the charge; -2: no path came there yet
(sb-ext:defglobal **given-at** (make-array 8192 :element-type 'fixnum))
(sb-ext:defglobal **order** (make-array 8192 :element-type 'fixnum)) ; the words that are reached, each before those it goes to
(sb-ext:defglobal **come-to** (make-array 8192 :element-type 'bit))
(sb-ext:defglobal **done** (make-array 8192 :element-type 'bit))

(defun verify-block (n &optional (count **pos**))
  "nil if the first count words of **w**, a block of n instructions to run at word **at** of the code area, are as the
   head of this file says; else (word reason)."
  (declare (type (integer 0 64) n) (type (integer 0 8192) count))
  (let ((w **w**) (cur (make-array 8 :element-type 'fixnum)) (fp nil) (given -1)
        (next **next**) (other **other**) (values-at **values-at**) (fp-at **fp-at**) (given-at **given-at**)
        (from count) (links-from (+ (ash +links+ -3) (* 2 **nlinks**))))
    (declare (type fixnum given links-from) (type (integer 0 8192) from) (dynamic-extent cur))
    (fill next -1 :end count)
    (fill other -1 :end count)
    (fill given-at -2 :end count)
    (labels
        ((refuse (i reason) (return-from verify-block (list i reason)))
         (target (i off) (let ((to (+ i off))) (if (< -1 to count) to (refuse i "a branch out of the block"))))
         (branch-off (i) (sext (bits (aref w i) 25 0) 26))
         (stub (i)
           "The stub a branch out of the block goes to"
           (let ((to (+ **at** i (branch-off i))))
             (cond ((= to **stub-exit**) :exit) ((= to **stub-dispatch**) :dispatch) ((= to **stub-fp-load**) :fp-load)
                   (t (refuse i "a branch out of the block")))))
         (inside-p (i) (< -1 (+ i (branch-off i)) count))
         (adr-target (i)
           "What an ADR of t1 at word i points at"
           (let ((x (aref w i)))
             (and (is x #xff00001f (logior #x10000000 +t1+))
                  (let ((to (+ i (sext (bits x 23 5) 19)))) (and (< -1 to count) to)))))

         ;; Control flow
         (find-successors (i)
           (let ((x (aref w i)))
             (flet ((on () (if (< (1+ i) count) (setf (aref next i) (1+ i)) (refuse i "it falls off the block's end"))))
               (cond ((is x #xfc000000 #x14000000)
                      (cond ((inside-p i) (setf (aref other i) (target i (branch-off i))))
                            ((eq (stub i) :fp-load) ; it comes back at t1
                             (setf (aref other i) (or (and (plusp i) (adr-target (1- i))) (refuse i "stub-fp-load with no way back"))))))
                     ((or (is x #xff000010 #x54000000) (is x #x7e000000 #x34000000))
                      (on) (setf (aref other i) (target i (sext (bits x 23 5) 19))))
                     ((is x #x7e000000 #x36000000)
                      (on) (setf (aref other i) (target i (sext (bits x 18 5) 14))))
                     ((= x (logior #xd61f0000 (ash +t0+ 5)))) ; through a link slot
                     (t (on))))))
         (sort-words ()
           "Every word the block's start leads to, each before those it goes to; a loop that misses word 0 has no such order."
           (let ((state **come-to**) (done **done**) (order **order**) (depth 1)) ; what is not done, from order's start
             (declare (type fixnum depth))
             (fill state 0 :end count)
             (fill done 0 :end count)
             (setf (aref state 0) 1 (aref order 0) 0)
             (find-successors 0)
             (loop while (plusp depth)
                   do (let* ((i (aref order (1- depth)))
                             (to (flet ((new-p (to)
                                          (and (plusp to)
                                               (cond ((= 0 (aref state to)))
                                                     ((= 0 (aref done to)) (refuse i "a loop that misses the charge"))))))
                                   (cond ((new-p (aref next i)) (aref next i)) ((new-p (aref other i)) (aref other i))))))
                        (cond (to (setf (aref state to) 1 (aref order depth) to)
                                  (incf depth)
                                  (find-successors to))
                              ;; What is done goes to the end, the last first: a word is in one of the two places
                              (t (setf (aref done i) 1)
                                 (decf depth)
                                 (setf (aref order (decf from)) i)))))))
         (flow (to)
           "What is known now holds before word to, or as much of it as another path there agrees with."
           (declare (type fixnum to))
           (when (and (= given -1) (not (is (aref w to) #xff80001e #xd2800010)) (not (is (aref w to) #xff80001e #xf2800010))
                      (not (and (is (aref w to) #xfc000000 #x14000000) (not (inside-p to)))))
             (refuse to "more than its exit runs after a charge that was too much"))
           (when (plusp to)             ; at word 0 nothing is ever known
             (if (= (aref given-at to) -2)
                 (progn (replace values-at cur :start1 (* 8 to))
                        (setf (aref fp-at to) fp (aref given-at to) given))
                 (progn
                   (dotimes (k 4)
                     (let* ((at (+ (* 8 to) k)) (old (aref values-at at)) (new (aref cur k)))
                       (unless (= old new) (setf (aref values-at at) (if (and (guest-kind-p old) (guest-kind-p new)) +guest+ 0)))
                       (unless (= (aref values-at (+ at 4)) (aref cur (+ k 4))) (setf (aref values-at (+ at 4)) -1))))
                   (unless (eq (aref fp-at to) fp) (setf (aref fp-at to) nil))
                   (unless (eq (= given -1) (= (aref given-at to) -1)) (refuse to "the exit of the charge's test in the block's way"))
                   (setf (aref given-at to) (max given (aref given-at to)))))))

         ;; Registers
         (scratch (g) (case g (#.+t0+ 0) (#.+t1+ 1) (#.+t2+ 2) (#.+t3+ 3)))
         (holds (g) (cond ((scratch g) (aref cur (scratch g))) ((home-p g) +guest+) (t 0)))
         (known (k) "The constant scratch register k is, or nil" (let ((c (aref cur (+ k 4)))) (and (>= c 0) c)))
         (need-guest (i g) (unless (or (= g 31) (guest-kind-p (holds g))) (refuse i "it takes what is not the guest's")))
         (set-value (i g v &optional (const -1))
           (declare (type fixnum v const))
           (cond ((scratch g) (setf (aref cur (scratch g)) v (aref cur (+ 4 (scratch g))) const))
                 ((not (home-p g)) (refuse i "a write of a register that is not a block's"))
                 ((not (guest-kind-p v)) (refuse i "what is not the guest's goes into its register"))))
         (set-guest (i g &optional (const -1))
           (unless (= g 31) (set-value i g (if (= g +t0+) (value :guest :at i) +guest+) (if (typep const 'fixnum) const -1))))
         (address () "The word that wrote t0, an address of the guest's; or nil"
           (let ((v (aref cur 0))) (and (kind-p v :guest) (plusp (value-at v)) (value-at v))))

         ;; Leaving
         (leave (i)
           "To Lisp, which takes the reason and the refund on trust, and the pc as the guest's word"
           (let* ((x (and (kind-p (aref cur 0) :guest) (known 0))) (pc (known 1)) (k (if pc (ash (- (the u64 pc) **block-pc**) -2) -1)))
             (declare (type (or null (and fixnum unsigned-byte)) x pc))
             (unless (and x (< x (ash 1 14))) (refuse i "an exit with no reason known"))
             (unless (guest-kind-p (aref cur 1)) (refuse i "a pc that is not the guest's"))
             (let ((back (bits x 9 3)) (rest (ash x -10)))
               (when (and (= given -1) (/= (bits x 2 0) +exit-budget+)) (refuse i "another exit after a charge that was too much"))
               (unless (case (bits x 2 0)
                         (#.+exit-budget+ (and (= rest 0) (= given -1) (= back n) (eql pc **block-pc**)))
                         ((#.+exit-irq+ #.+exit-syscall+) (and (= rest 0) (= back 0)))
                         ;; At instruction k, of which and of all after it nothing ran
                         (#.+exit-miss+ (and (<= (bits x 12 10) 6) (< -1 k n) (eql pc (+ **block-pc** (* 4 k))) (= back (- n k)) (<= given k))))
                 (refuse i "an exit Lisp would count wrongly")))))

         ;; Memory
         (state-access (i x)
           (let ((rt (bits x 4 0)))
             (cond
               ((is x #xffa00c00 #xf8000000) ; LDUR, STUR of X: a guest register that has no home
                (let* ((off (+ 256 (sext (bits x 20 12) 9))) (g (ash off -3)))
                  (unless (and (zerop (logand off 7)) (<= 0 g 31) (not (home-p g))) (refuse i "a place in the state that is no register's"))
                  (if (logbitp 22 x) (progn (when (= rt 31) (refuse i "a load into nothing")) (set-guest i rt)) (need-guest i rt))))
               ((is x #xffc00000 #xf9400000) ; LDR X
                (let ((v (case (ash (bits x 21 10) 3)
                           (#.+misc-tpidr+ (value :guest :at i)) (#.+misc-irq+ (value :irq)) (#.+misc-fp+ (value :fp-flag))
                           ((#.+misc-resv+ #.+misc-resv-size+)
                            (unless **monitor** (refuse i "the exclusive monitor, which was not found"))
                            (if (= (ash (bits x 21 10) 3) +misc-resv+) (value :monitor) (value :monitor-size)))
                           (t (refuse i "a load of the state that is not a block's")))))
                  (set-value i rt v)))
               ((and (is x #xffc00000 #xf9000000) (member (ash (bits x 21 10) 3) '(#.+misc-tpidr+ #.+misc-va+))) (need-guest i rt))
               (t (refuse i "an access of the state that is not a block's")))))
         (guest-access (i x kind load size v)
           (let* ((page (aref cur 1)) (rt (bits x 4 0)) (rt2 (bits x 14 10)) (bytes (if (eq kind :structure) size (ash 1 size))))
             (ecase kind
               (:one
                (unless (and (= (bits x 9 5) +t1+) (kind-p page :checked) (eql (value-at page) (address))
                             (= (aref cur 2) (value :offset :at (value-at page))))
                  (refuse i "an access at no address that was checked")))
               (:pair
                (let ((off (* bytes (bits x 21 15))))
                  (unless (and (= (bits x 9 5) +t1+) (kind-p page :host)) (refuse i "a pair at no address that was checked"))
                  (unless (or (= off 0) (and (not load) (not v) (= size 3) (= rt rt2 31))) (refuse i "a pair further on"))
                  (setf bytes (+ off (* 2 bytes)))))
               ((:structure :atomic :compare-and-swap)
                (unless (and (= (bits x 9 5) +t1+)
                             (if (or (eq kind :structure) (= bytes 1)) (kind-p page :host) (kind-p page :aligned)))
                  (refuse i "an access at no address that was checked, or aligned"))))
             (unless (eq (logbitp 0 (value-entry page)) (not load)) (refuse i "a TLB entry for another kind of access"))
             (unless (<= bytes (1+ (value-k page))) (refuse i "more bytes than were checked"))
             (when (and load (eq kind :pair) (= rt rt2)) (refuse i "a pair into one register"))
             (case kind
               (:atomic (need-guest i (bits x 20 16)) (set-guest i rt))
               (:compare-and-swap (need-guest i (bits x 20 16)) (need-guest i rt) (set-guest i (bits x 20 16))))
             (unless (or v (member kind '(:atomic :compare-and-swap)))
               (dolist (g (if (eq kind :pair) (list rt rt2) (list rt)))
                 (if load (set-guest i g) (need-guest i g))))))
         (through-pointer (i x)
           "At what a scratch register points at, with no offset. True if it is one of those"
           (let* ((base (holds (bits x 9 5))) (rt (bits x 4 0)) (size (kind-p base :monitor-size)) (monitor (kind-p base :monitor)))
             (case (logand x #xfffffc00)
               (#xb9400000 (cond ((kind-p base :irq) (set-value i rt (value :irq-word)) t) (size (set-guest i rt) t)))
               (#xb9000000 (when size (need-guest i rt) t))
               (#xf9400000 (when monitor (set-guest i rt) t))
               (#xf9000000 (when monitor (need-guest i rt) t)))))
         (tlb-step (i x)
           "A step of tlb-check or what follows it. True if it is one; else it may still be an instruction of the guest's"
           (let ((at (address)) (v1 (aref cur 1)) (v2 (aref cur 2)) (v3 (aref cur 3)))
             (flet ((into (k v) (setf (aref cur k) v (aref cur (+ k 4)) -1) t))
               (cond
                 ((and at (is x #xffff03ff (logior #x91000000 (ash +t0+ 5) +t2+))) (into 2 (value :last :at at :k (bits x 15 10)))) ; ADD t2, t0, #k: k < 64
                 ((and at (= x (logior #xd3400000 (ash 12 16) (ash (+ 11 +tlb-bits+) 10) (ash +t0+ 5) +t1+))) (into 1 (value :index :at at)))
                 ((and at (= x (logior #x92402c00 (ash +t0+ 5) +t2+))) (into 2 (value :offset :at at)))
                 ((and (kind-p v1 :index) (= x (logior #x8b000000 (ash +t1+ 16) (ash 6 10) (ash +st+ 5) +t1+)))
                  (into 1 (value :set :at (value-at v1))))
                 ((and (kind-p v1 :set) (is x #xffc07fff (logior #xa9400000 (ash +t1+ 10) (ash +t1+ 5) +t3+)))
                  (let ((entry (- (bits x 21 15) (ash +tlb+ -3))))
                    (unless (member entry '(0 2 4 6)) (refuse i "a load of a TLB set outside it"))
                    (into 3 (value :tag :at (value-at v1) :entry (ash entry -1)))
                    (into 1 (value :page :at (value-at v1) :entry (ash entry -1)))))
                 ((and (kind-p v3 :tag) (= x (logior #xca400000 (ash +t2+ 16) (ash 12 10) (ash +t3+ 5) +t3+)))
                  (unless (and (kind-p v2 :last) (= (value-at v2) (value-at v3))) (refuse i "a tag compared with no last byte's page"))
                  (into 3 (value :match :at (value-at v3) :entry (value-entry v3) :k (value-k v2))))
                 ((and (kind-p v1 :checked) (= x (logior #xb3402c00 (ash +t0+ 5) +t1+)))
                  (unless (eql (value-at v1) at) (refuse i "a page checked for another address"))
                  (into 1 (value :host :at at :entry (value-entry v1) :k (value-k v1))))
                 ((and (kind-p v1 :host) (is x #xffc003ff (logior #x92400000 (ash +t1+ 5) +t1+)))
                  (let ((scale (- 64 (bits x 21 16))))
                    (unless (and (<= 1 scale 6) (= (bits x 15 10) (- 63 scale))) (refuse i "a host's address changed"))
                    (into 1 (value :aligned :at (value-at v1) :entry (value-entry v1) :k (min (value-k v1) (1- (ash 1 scale)))))))))))
         (if-matched ()
           "The page's tag matched: it is checked. Which way it was in no longer matters"
           (let* ((match (aref cur 3)) (at (value-at match)) (entry (value-entry match)))
             (when (= (aref cur 1) (value :page :at at :entry entry))
               (setf (aref cur 1) (value :checked :at at :entry (logand entry 1) :k (value-k match))))))

         ;; One word: check it, change what is known, and pass that on
         (branch-on-zero (i x)
           (let* ((g (bits x 4 0)) (v (holds g)) (wide (logbitp 31 x)) (nonzero (logbitp 24 x)))
             (flet ((both (if-zero &optional (if-not #'identity))
                      ;; next is the way of what the branch does not branch on
                      (let ((saved-1 (aref cur 1)) (saved-fp fp))
                        (dolist (zero '(t nil))
                          (setf (aref cur 1) saved-1 fp saved-fp)
                          (if zero (funcall (the function if-zero)) (funcall (the function if-not) nil))
                          (flow (if (eq zero nonzero) (aref next i) (aref other i)))))))
               (cond ((and (kind-p v :match) wide) (both #'if-matched))
                     ((and (kind-p v :fp-flag) wide) (both (lambda () (setf fp :own)) (lambda (x) (declare (ignore x)) (setf fp :guest))))
                     (t (unless (and (kind-p v :irq-word) (not wide)) (need-guest i g))
                        (flow (aref next i))
                        (flow (aref other i)))))))
         (copied (i x)
           (let ((fields (if (is x #x0e000000 #x0e000000) (simd-fields x) (and (or (is x #x1c000000 #x10000000) (is x #x0e000000 #x0a000000)) (integer-fields x)))))
             (unless fields (refuse i "not an instruction of a block"))
             (destructuring-bind (rd rn rm ra) fields
               (let ((d (bits x 4 0)))
                 (when (or (and (eq rd :sp) (= d 31)) (and (eq rn :sp) (= (bits x 9 5) 31))) (refuse i "it names sp"))
                 (when rn (need-guest i (bits x 9 5)))
                 (when rm (need-guest i (bits x 20 16)))
                 (when ra (need-guest i (bits x 14 10)))
                 (when (eq rd :rw) (need-guest i d))
                 (when rd
                   (let ((shift (* 16 (bits x 22 21))) (old (and (scratch d) (known (scratch d)))))
                     (set-guest i d (cond ((is x #xff800000 #xd2800000) (ash (bits x 20 5) shift)) ; MOVZ, MOVK: constants
                                          ((and old (is x #xff800000 #xf2800000)) (dpb (bits x 20 5) (byte 16 shift) old))
                                          (t -1)))))))))
         (straight (i x)
           "A word that is no branch"
           (cond
             ((is x #xffc003ff (logior #x91000000 (ash +left+ 5) +left+)) ; some of the charge back
              (incf given (bits x 21 10))
              (unless (and (< given n) (plusp (bits x 21 10))) (refuse i "all of the charge given back")))
             ((is x #x9f000000 #x10000000)
              (set-value i +t1+ (value :code :at (or (adr-target i) (refuse i "an address that is not a block's")))))
             ((= x (logior #xf8607800 (ash +t1+ 16) (ash +st+ 5) +t0+)) ; a link slot
              (let ((index (known 1)))
                (unless (and index (<= links-from index) (< index (+ links-from (* 2 (length (the list **links**))))) (evenp (- index links-from)))
                  (refuse i "a link slot that is not the block's"))
                (set-value i +t0+ (value :link) index)))
             ((tlb-step i x))
             ((and (is x #x0a000000 #x08000000) (= (bits x 9 5) +st+)) (state-access i x))
             ((and (is x #x0a000000 #x08000000) (through-pointer i x)))
             ((is x #x0a000000 #x08000000)
              (multiple-value-bind (kind load size v) (access-form x)
                (unless kind (refuse i "not a load or store of a block"))
                (guest-access i x kind load size v)))
             ((is x #xffffffe0 #xd53b4200) (set-guest i (bits x 4 0)))  ; NZCV
             ((is x #xffffffe0 #xd51b4200) (need-guest i (bits x 4 0)))
             (t (when (and (fp-state-word-p x) (not (eq fp :guest))) (refuse i "floating point without the guest's FPCR"))
                (cond
                  ((is x #xffffffc0 #xd53b4400) (set-guest i (bits x 4 0))) ; FPCR, FPSR
                  ((is x #xffffffe0 #xd51b4420) (need-guest i (bits x 4 0)))
                  ((is x #xffffffe0 #xd51b4400)
                   (unless (kind-p (holds (bits x 4 0)) :fpcr) (refuse i "FPCR written with more than its known bits")))
                  ((is x #xfffffc1f (logior #x120a1000 +t2+)) (need-guest i (bits x 9 5)) (set-value i +t2+ (value :fpcr)))
                  (t (copied i x))))))
         (check-word (i)
           (let ((x (aref w i)))
             (cond
               ((is x #xfc000000 #x14000000)
                (if (inside-p i)
                    (flow (aref other i))
                    (ecase (stub i)
                      (:exit (leave i))
                      (:dispatch (when (= given -1) (refuse i "another exit after a charge that was too much"))
                                 (unless (guest-kind-p (aref cur 1)) (refuse i "a pc that is not the guest's")))
                      (:fp-load
                       (unless (= (aref cur 1) (value :code :at (aref other i))) (refuse i "stub-fp-load with no way back"))
                       (unless (eq fp :own) (refuse i "stub-fp-load where it may have been"))
                       (fill cur 0) (fill cur -1 :start 4)
                       (setf fp :guest)
                       (flow (aref other i))))))
               ((is x #xff000010 #x54000000) (flow (aref next i)) (flow (aref other i)))
               ((is x #x7e000000 #x34000000) (branch-on-zero i x))
               ((is x #x7e000000 #x36000000) (need-guest i (bits x 4 0)) (flow (aref next i)) (flow (aref other i)))
               ((= x (logior #xd61f0000 (ash +t0+ 5)))
                (unless (and (kind-p (aref cur 0) :link) (known 0) (eql (known 0) (known 1))) ; two unknown ones are not the same
                  (refuse i "a branch to no link slot's address")))
               (t (straight i x) (flow (aref next i)))))))
      (declare (dynamic-extent #'refuse))
      (when (or (< count 3) (< n 1)) (refuse 0 "no block"))
      (sort-words)
      (fill cur 0)
      (fill cur -1 :start 4)
      ;; The charge, and the way out when it was too much
      (unless (= (aref w 0) (logior #xd1000000 (ash n 10) (ash +left+ 5) +left+)) (refuse 0 "no charge of the block's instructions"))
      (unless (is (aref w 1) #xfff8001f (logior #xb7f80000 +left+)) (refuse 1 "no test of the charge"))
      (flow (aref other 1))
      (setf given 0)
      (flow (aref next 1))
      (loop for at of-type fixnum from from below count for i = (aref **order** at) do
        (when (> i 1)
          (replace cur values-at :start2 (* 8 i))
          (setf fp (aref fp-at i) given (aref given-at i))
          (check-word i))))))
