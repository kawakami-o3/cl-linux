;;;; :jit :direct, a prototype: kwemu's work done by machine code. In place of the kernel's kw_run (its interpreter of
;;;; the guest's aarch64 code), blocks of guest code run translated to the host's instructions (a64.lisp); what has no
;;;; translation, and every fault, is still kwemu's. A port of go-linux's internal/translate (cpu.go, state.go).
;;;;
;;;; Only on arm64, on macOS and Linux. No block's machine code runs before verify-block (verify.lisp) has checked it.
(in-package :cl-linux)

(defvar *direct-saved* '() "The kernel's functions that have ours in their place: (symbol function ours)")
(defvar *spare-direct-areas* '() "Areas that no machine uses: (bytes code state). One at most, as used memory stays theirs. With *kernels-lock* held")
;; Those of the process that saved a core are not this one's
(defun forget-direct-areas () (setf *spare-direct-areas* '()))
(pushnew 'forget-direct-areas sb-ext:*init-hooks*)
(defparameter *direct-code-bytes* (* 64 1024 1024) "The code area. Full, it is emptied and filled anew")

(defparameter *direct-links* +max-links+ "Slots for links. Taken, all starts over too")

(defconstant +page+ 4096)
(defconstant +threshold+ 4 "A block is translated the fourth time it is needed")
(defconstant +max-pages+ 8192 "Pages with translations, at most (12 KB of Lisp's heap each): then all start over")
(defconstant +max-page-blocks+ 4096 "Blocks of one page, at most, at all the addresses it was mapped at")
(defconstant +max-run+ (ash 1 16) "Instructions run before Lisp looks around (whether the machine was stopped)")

;;; struct kw_cpu and struct kw_regs (unkernel's include/kw_emu.h)
(defconstant +cpu-pgd+ 8)
(defconstant +cpu-irq+ 16)
(defconstant +cpu-budget+ 24)
(defconstant +cpu-icount+ 32)
(defconstant +cpu-event+ 40)
(defconstant +cpu-size+ 64)            ; what of it is public
(defconstant +cpu-all+ (* 9 1024 1024) "KW_CPU_SIZE: with what is kwemu's own")
(defconstant +regs-pc+ 256)
(defconstant +regs-nzcv+ 264)
(defconstant +regs-tpidr+ 280)
(defconstant +regs-v+ 288)
(defconstant +regs-size+ 800)
(defconstant +ev-budget+ 0)
(defconstant +ev-syscall+ 1)
(defconstant +ev-illegal+ 3)
(defconstant +ev-interrupt+ 6)

;;; What an access needs of its page table entry: R, W or X, and U, A (and D)
(defconstant +need-read+ #b01010010)
(defconstant +need-write+ #b11010100)
(defconstant +need-exec+ #b01011000)

(defstruct (code-block (:conc-name cb-) (:constructor make-code-block (pc n skip code next)))
  (pc 0 :type u64)
  (n 0 :type fixnum)                    ; instructions; 0: the first is kwemu's
  (skip 0 :type fixnum)                 ; then, how many it runs before the next translated one
  (code 0 :type u64)                    ; host address
  next)                                 ; the page mapped at another address: the block of the same place there
(defstruct (code-page (:conc-name cp-))
  (blocks (make-array 1024 :initial-element nil) :type simple-vector) ; by the instruction in the page
  (count 0 :type fixnum)                ; how many there are
  (copy (make-array 512 :element-type 'u64) :type (simple-array u64 (512))) ; what they were translated from
  (checked 0 :type fixnum))             ; the count of flushes the page was last compared at

(sb-ext:defglobal **kwemu** nil)        ; the kernel's own kw_run: the same for all machines

(defmacro count-direct (name &optional (n 1))
  `(let ((i ,(position name *direct-stat-names*)))
     (setf (aref **stats** i) (u64 (+ (aref **stats** i) ,n)))))

(defmacro st64 (off) `(sb-sys:sap-ref-64 **st** ,off))
(defmacro guest-reg (g) `(sb-sys:sap-ref-64 **st** (slot ,g)))
(defmacro r32 (a) `(sb-sys:sap-ref-32 (the sb-sys:system-area-pointer cl-linux.kernel::**mem**) ,a))
(defmacro r64 (a) `(sb-sys:sap-ref-64 (the sb-sys:system-area-pointer cl-linux.kernel::**mem**) ,a))
(defmacro mem-base () `(sb-sys:sap-int (the sb-sys:system-area-pointer cl-linux.kernel::**mem**)))

;;; ---- The code area ----

(defconstant +host-page+ 16384)

(defun map-code-area (bytes)
  "Memory that can be run, and written only by install-code: on macOS a thread may either write or run it, as it says itself."
  #+darwin (sb-posix:mmap nil bytes (logior sb-posix:prot-read sb-posix:prot-write sb-posix:prot-exec)
                          (logior sb-posix:map-private sb-posix:map-anon #x800) -1 0) ; MAP_JIT
  #-darwin (sb-posix:mmap nil bytes (logior sb-posix:prot-read sb-posix:prot-exec) (logior sb-posix:map-private sb-posix:map-anon) -1 0))

#-darwin
(defun call-with-writable-code (at bytes fn)
  "Call fn while the pages of these bytes of the code area can be written, and not run: nothing else runs the machine's code then, as
   its kernel's tasks run one at a time. With interrupts off: one could leave them like that."
  (let* ((page (sb-posix:getpagesize)) (start (logandc2 at (1- page))) (size (- (logandc2 (+ at bytes page -1) (1- page)) start)))
    (flet ((protect (what) (sb-posix:mprotect (sb-sys:int-sap start) size (logior sb-posix:prot-read what))))
      (protect sb-posix:prot-write)
      ;; What is there already is needed, whatever happens
      (unwind-protect (funcall fn) (protect sb-posix:prot-exec)))))

(defun/d install-code (n)
  "Copy the first n words of **w** to the code area's free end."
  (declare (type (integer 0 8192) n))
  #+(and arm64 darwin)
  (let* ((bytes (* 4 n)) (to (sb-sys:sap+ **code** (* 4 **code-pos**))) (w **w32**))
    (dotimes (i n) (setf (aref w i) (aref **w** i)))
    ;; While SBCL's jit_memcpy copies, this thread can run nothing in such memory. macOS was seen to let a signal's handler
    ;; run there all the same, and the copy go on after it, which a GC's stop needs. That an interrupt's function could run
    ;; there too, and throw, is not counted on
    (sb-sys:without-interrupts
      (sb-sys:with-pinned-objects (w)
        (sb-alien:alien-funcall (sb-alien:extern-alien "jit_memcpy"
                                                       (function sb-alien:void sb-sys:system-area-pointer
                                                                 sb-sys:system-area-pointer sb-alien:unsigned-long))
                                to (sb-sys:vector-sap w) bytes))
      (sb-alien:alien-funcall (sb-alien:extern-alien "sys_icache_invalidate"
                                                     (function sb-alien:void sb-sys:system-area-pointer sb-alien:unsigned-long))
                              to bytes)
      (incf **code-pos** n))
    (sb-sys:sap-int to))
  #+(and arm64 linux)
  (let* ((bytes (* 4 n)) (to (sb-sys:sap+ **code** (* 4 **code-pos**))) (w **w**))
    (sb-sys:without-interrupts
      (call-with-writable-code (sb-sys:sap-int to) bytes (lambda () (dotimes (i n) (setf (sb-sys:sap-ref-32 to (* 4 i)) (aref w i)))))
      (sb-alien:alien-funcall (sb-alien:extern-alien "os_flush_icache" (function sb-alien:void sb-sys:system-area-pointer sb-alien:unsigned-long))
                              to bytes)
      (incf **code-pos** n))
    (sb-sys:sap-int to))
  #-(and arm64 (or darwin linux))
  (progn %d (error "a64: ~d words for another host" n)))

(defun/d install-stubs-code ()
  (setf **code-pos** 0)
  (flet ((stub (fn)
           (setf **pos** 0 **at** **code-pos**)
           (funcall fn)
           (prog1 **code-pos** (install-code **pos**))))
    (setf **entry** (+ (sb-sys:sap-int **code**) (* 4 (stub #'emit-entry)))
          **stub-exit** (stub #'emit-exit)
          **stub-dispatch** (stub #'emit-dispatch)
          **stub-fp-load** (stub #'emit-fp-load)
          **link-near** (+ (sb-sys:sap-int **code**) (* 4 (stub (lambda () (emit-dispatch :near)))))
          **link-far** (+ (sb-sys:sap-int **code**) (* 4 (stub (lambda () (emit-dispatch :far)))))
          **stubs-end** **code-pos**)))

;;; ---- The caches of translated code: the TLB and the jump cache ----

(defun/d clear-set (i)
  "The pages go to 0, so that an access the processor starts past a check it mispredicted reads nothing."
  (declare (type (unsigned-byte 10) i))
  (let ((off (+ +tlb+ (* 64 i))))
    (loop for o of-type fixnum from off below (+ off 64) by 16
          do (setf (st64 o) +no-tag+ (st64 (+ o 8)) 0))))

(defun/d new-epoch ()
  "Empty the jump cache: no entry of an older epoch matches. After 2^16 the tags would come round. The links made
   through it to other pages go too."
  (dotimes (i (the (integer 0 #.(ash 1 +linked-bits+)) (st64 +misc-linked+)))
    (setf (sb-sys:sap-ref-64 (sb-sys:int-sap (st64 (+ +linked+ (* 8 i)))) 0) **link-far**))
  (setf (st64 +misc-linked+) 0)
  (let ((e (u64 (+ (st64 +misc-epoch+) (ash 1 48)))))
    (setf (st64 +misc-epoch+) e)
    (when (= e 0) (clear-jump)))
  (fill **cached** 0))
(defun/d clear-jump ()
  (loop for o of-type fixnum from +jump+ below (+ +jump+ (ash 16 +jump-bits+)) by 16
        do (setf (st64 o) +no-tag+ (st64 (+ o 8)) 0)))

(defun/d flush-all ()
  "After kw_set_pgd and kw_flush_tlb_all"
  (count-direct :flushes)
  (if (> **nfilled** 128)
      (dotimes (i 1024) (clear-set i))
      (dotimes (i **nfilled**) (clear-set (aref **filled** i))))
  (setf **nfilled** 0)
  (new-epoch)
  (incf **flushes**))

(defun/d flush-range (start end)
  "After kw_flush_tlb_range. Its pages' code is looked up again before it runs, and compared: a page unmapped here may be
   freed, filled anew by the kernel and mapped at a fault, with no flush."
  (declare (type u64 start end))
  (when (< start end)
    (let ((first (ash start -12)) (last (ash (1- end) -12)) (code nil))
      (if (>= (- last first) 1024)
          (flush-all)
          (progn
            (loop for vpn from first to last
                  do (let ((off (+ +tlb+ (* 64 (logand vpn 1023)))))
                       (loop for o of-type fixnum from off below (+ off 64) by 16
                             do (when (= (st64 o) vpn) (setf (st64 o) +no-tag+ (st64 (+ o 8)) 0))))
                     (when (= 1 (aref **cached** (logand vpn 65535))) (setf code t)))
            (when code (new-epoch))
            (incf **flushes**))))))

(defun/d set-tlb (vpn page write)
  "The first way of the set; what was there moves to the second."
  (declare (type (unsigned-byte 52) vpn) (type u64 page))
  (let* ((i (logand vpn 1023)) (o (+ +tlb+ (* 64 i) (if write 16 0))))
    (cond ((< **nfilled** 128) (setf (aref **filled** **nfilled**) i) (incf **nfilled**))
          (t (setf **nfilled** 129)))
    (let ((old (st64 o)))
      (unless (or (= old +no-tag+) (= old vpn))
        (setf (st64 (+ o 32)) old (st64 (+ o 40)) (st64 (+ o 8)))))
    (setf (st64 o) vpn (st64 (+ o 8)) page)))

(defun/d protect-page (lin)
  "The page now has translations: every store into it must come to Lisp, at whatever address it is mapped."
  (declare (type index lin))
  (let ((host (+ (mem-base) lin)))
    (loop for o of-type fixnum from (+ +tlb+ 16) below +jump+ by 32
          do (when (= (st64 (+ o 8)) host) (setf (st64 o) +no-tag+ (st64 (+ o 8)) 0)))))

(defun/d cache-block (b)
  "Let dispatch find a block with code. A tag is there only while its address is: a link made from an entry half written
   could stay."
  (let* ((pc (cb-pc b)) (i (jump-index pc)) (epoch (st64 +misc-epoch+)) (tag (logxor pc epoch))
         (one (+ +jump+ (* 16 i))) (two (+ +jump+ (* 16 (logxor i (ash 1 (1- +jump-bits+)))))))
    (declare (type u64 epoch tag) (type (unsigned-byte 14) i))
    (flet ((current (o) (and (/= (st64 o) +no-tag+) (= (ash (st64 o) -48) (ash epoch -48))))
           (set-entry (o tag code) (setf (st64 o) +no-tag+ (st64 (+ o 8)) code (st64 o) tag)))
      (setf (aref **cached** (logand (ash pc -12) 65535)) 1)
      (cond ((or (= (st64 one) tag) (= (st64 two) tag)))
            ((not (current one)) (set-entry one tag (cb-code b)))
            ((not (current two)) (set-entry two tag (cb-code b)))
            (t (set-entry two (st64 one) (st64 (+ one 8)))
               (set-entry one tag (cb-code b)))))))

;;; ---- The guest's page tables ----

(defun walk (cpu va need)
  "The page of va, as an offset in the guest's memory, as kwemu's walker finds it; nil when an access that needs those
   bits would fault, or when the tables or the page are not in the guest's memory (kwemu decides then). Every address
   used here comes from the guest: each is checked against its memory."
  (declare (type index cpu) (type u64 va) (type (unsigned-byte 8) need) (optimize speed))
  (when (/= 0 (ash va -48)) (return-from walk nil))
  (let ((base (r64 cpu)) (table (r64 (+ cpu +cpu-pgd+))) (ram **ram**))
    (declare (type u64 base table))
    (unless (and (< base ram) (zerop (logand base 4095))) (return-from walk nil))
    (loop for shift of-type (integer -9 39) in '(39 30 21 12)
          do (unless (< table ram) (return nil))
             (let ((a (+ base table (* 8 (logand 511 (ash va (- shift)))))))
               (declare (type index a))
               (unless (<= a (- ram 8)) (return nil))
               (let ((e (r64 a)))
                 (cond ((not (logtest e 1)) (return nil))
                       ((not (logtest e 14)) (setf table (ash (ldb (byte 44 10) e) 12))
                        (when (= shift 12) (return nil)))
                       ((/= shift 12) (return nil))
                       ((or (/= (logand e need) need) (= (logand e 6) 4)) (return nil))
                       (t (let ((page (ash (ldb (byte 44 10) e) 12)))
                            (declare (type u64 page))
                            (unless (< page ram) (return nil))
                            (let ((lin (+ base page)))
                              (return (if (<= lin (- ram +page+)) lin nil)))))))))))

(defun/d fetch-page (cpu pc)
  "The page of the code at pc. Walks are kept until a flush, but not those that found nothing: a page is mapped at
   its fault with no flush."
  (declare (type u64 pc))
  (if (/= 0 (ash pc -48))
      nil
      (let* ((vpn (ash pc -12)) (i (logand vpn 1023)))
        (if (and (= (aref **fetch-flushes** i) **flushes**) (= (aref **fetch-vpn** i) vpn))
            (aref **fetch-lin** i)
            (let ((lin (walk cpu pc +need-exec+)))
              (when lin
                ;; Mapped here since the last flush, maybe: the kernel may have written the page before, however lately
                ;; it was compared for another address
                (let ((p (page-at lin))) (when p (setf (cp-checked p) -1)))
                (setf (aref **fetch-vpn** i) vpn (aref **fetch-lin** i) lin (aref **fetch-flushes** i) **flushes**))
              lin)))))

;;; ---- Blocks ----

(defun page-at (lin) (declare (type index lin)) (svref **pages** (ash lin -12)))

(defun/d drop-page (lin)
  "Forget the translations of a page, the ways to them first."
  (declare (type index lin))
  (count-direct :dropped)
  (new-epoch)
  (when (page-at lin) (decf **npages**))
  (setf (svref **pages** (ash lin -12)) nil))

(defun same-as-translated-p (p lin)
  (declare (type code-page p) (type index lin) (optimize speed))
  (let ((copy (cp-copy p)))
    (dotimes (i 512 t) (unless (= (aref copy i) (r64 (+ lin (* 8 i)))) (return nil)))))

(defun/d current-page (lin)
  "The page's record, if it has translations and holds what they were made from. Compared once after each flush. Dispatch
   gets back only the block that is looked up: all of a page's would push out of the jump cache many that are in use."
  (let ((p (page-at lin)))
    (cond ((null p) nil)
          ((= (cp-checked p) **flushes**) p)
          ((not (same-as-translated-p p lin)) (drop-page lin) nil)
          (t (setf (cp-checked p) **flushes**) p))))

(defun/d lookup-block (cpu pc)
  "The block at pc, translated when it is wanted often enough; nil: kwemu runs what is there, or faults."
  (declare (type index cpu) (type u64 pc))
  (let ((lin (and (zerop (logand pc 3)) (fetch-page cpu pc))))
    (when lin
      (let* ((p (current-page lin)) (i (ash (logand pc 4095) -2))
             (b (and p (loop for b = (svref (cp-blocks p) i) then (cb-next b) while b
                             when (= (cb-pc b) pc) return b))))
        (cond (b (when (plusp (cb-n b)) (cache-block b)) b)
              ((let ((h (logand 8191 (logxor (ash pc -2) (ash pc -15)))))
                 (if (< (aref **entries** h) (1- +threshold+))
                     (incf (aref **entries** h))
                     (progn (setf (aref **entries** h) 0) nil)))
               nil)
              (t (make-block lin pc)))))))

(defun/d make-block (lin pc)
  (declare (type index lin) (type u64 pc))
  ;; A block of 64 instructions takes less than the 8192 words of **w**
  (when (or (> (* 4 (+ **code-pos** 8192)) **code-bytes**) (>= **npages** +max-pages+)
            (> (+ **nlinks** +max-block+ 1) *direct-links*))
    (reset-code))
  ;; The kernel may have written into the page since the copy was taken (more code read into it), with no flush. All of
  ;; a page's blocks must come from the one copy they are compared by
  (let ((p (page-at lin)))
    (when (and p (or (>= (cp-count p) +max-page-blocks+) (not (same-as-translated-p p lin)))) (drop-page lin)))
  (let* ((p (or (page-at lin)
                (let ((p (make-code-page :checked **flushes**)))
                  (dotimes (i 512) (setf (aref (cp-copy p) i) (r64 (+ lin (* 8 i)))))
                  (protect-page lin)
                  (incf **npages**)
                  (setf (svref **pages** (ash lin -12)) p))))
         (i (ash (logand pc 4095) -2)) (copy (cp-copy p)))
    (flet ((word (k) (let ((j (+ i k))) (ldb (byte 32 (if (oddp j) 32 0)) (aref copy (ash j -1))))))
      (setf **at** **code-pos**)
      (let* ((made (translate-block pc (- 1024 i) #'word)) (n (checked-block pc made)) (refused (< n made))
             (code (if (plusp n) (install-code **pos**) 0))
             ;; One that was refused may start with a branch, or go on with what has a translation: one at a time then
             (skip (cond ((plusp n) 0) (refused 1) (t (kwemu-stretch pc (- 1024 i) #'word))))
             (b (make-code-block pc n skip code (svref (cp-blocks p) i))))
        (when (plusp n) (take-links pc))
        (count-direct :blocks)
        (setf (svref (cp-blocks p) i) b)
        (incf (cp-count p))
        (when (plusp n) (cache-block b))
        b))))

(defun/d checked-block (pc n)
  "n, the instructions of the block just translated, or 0 if its machine code may not run: kwemu gets the block then.
   Never seen but in tests: it is a fault of the translator."
  (declare (type u64 pc) (type fixnum n))
  (let ((why (and (plusp n) (verify-block n))))
    (cond (why (count-direct :refused) (setf **refused** (cons pc why)) 0)
          (t n))))

(defun/d take-links (pc)
  "Give the links of the block just translated their slots, not linked yet."
  (declare (type u64 pc))
  (dolist (to (reverse (the list **links**)))
    (declare (type u64 to))
    (let ((slot (+ +links+ (* 16 **nlinks**))))
      (setf (st64 (+ slot 8)) to
            (st64 slot) (if (same-page-p to pc) **link-near** **link-far**))
      (incf **nlinks**))))

(defun/d kwemu-stretch (pc count word)
  "How many instructions from pc on kwemu runs at once: those without a translation, up to one that may store. One that
   may store runs alone: it may change the next."
  (declare (type function word))
  (when (may-store-p (funcall word 0)) (return-from kwemu-stretch 1))
  (loop for k from 1 below (min count +max-block+)
        for w = (funcall word k)
        do (setf **pos** 0 **block-pc** (+ pc (* 4 k)) **k** 0 **cold** '())
           (when (or (may-store-p w) (emit-insn w)) (return k))
        finally (return k)))

(defun/d reset-code ()
  "The code area is full: start over. It is taken for free last, when nothing leads to what is there."
  (count-direct :resets)
  (clear-jump)
  (new-epoch)
  (fill **pages** nil)
  (setf **npages** 0)
  (setf **code-pos** **stubs-end** **nlinks** 0))

;;; ---- What kwemu runs ----

(defun ic-ivau-p (w) (is w #xffffffe0 #xd50b7520))

(defun/d store-range (w)
  "The first address the instruction may write and the one past the last, from the guest's registers; nil if it writes
   nothing."
  (declare (type word w))
  (let ((base (guest-reg (bits w 9 5))) (simd (logbitp 26 w)))
    (flet ((x (g) (if (= g 31) 0 (guest-reg g)))
           (range (from bytes) (let ((from (u64 from))) (values from (+ from bytes)))))
      (cond
        ((is w #xffffffe0 #xd50b7420) (range (logandc2 (x (bits w 4 0)) 63) 64)) ; DC ZVA
        ((not (is w #x0a000000 #x08000000)) nil)
        ((is w #x3f000000 #x08000000)   ; exclusive, ordered, CAS
         ;; Bit 21: CAS, which stores, or a pair
         (unless (and (logbitp 22 w) (or (not (logbitp 21 w)) (and (not (logbitp 23 w)) (logbitp 31 w)))) (range base 16)))
        ((is w #xbe000000 #x0c000000) (unless (logbitp 22 w) (range base 64))) ; structures
        ((is w #x3b000000 #x18000000) nil)
        ((is w #x38000000 #x28000000)
         (unless (logbitp 22 w)
           (let* ((opc (bits w 31 30)) (scale (cond (simd (+ 2 opc)) ((= opc 2) 3) (t 2))))
             (range (if (= (bits w 25 23) 1) base (+ base (* (sext (bits w 21 15) 7) (ash 1 scale)))) (ash 2 scale)))))
        ((is w #x38000000 #x38000000)
         (let* ((opc (bits w 23 22)) (scale (if (and simd (>= opc 2)) 4 (bits w 31 30))))
           (cond ((and (not (logbitp 24 w)) (logbitp 21 w) (= (bits w 11 10) 0)) (range base 8)) ; atomic
                 ((if simd (oddp opc) (/= opc 0)) nil)
                 ((logbitp 24 w) (range (+ base (ash (bits w 21 10) scale)) (ash 1 scale)))
                 ((logbitp 21 w)
                  (let* ((v (x (bits w 20 16)))
                         (index (case (bits w 15 13) (2 (ldb (byte 32 0) v)) (6 (sext (ldb (byte 32 0) v) 32)) (t v))))
                    (range (+ base (ash index (if (logbitp 12 w) scale 0))) (ash 1 scale))))
                 ((= (bits w 11 10) 1) (range base (ash 1 scale)))
                 (t (range (+ base (sext (bits w 20 12) 9)) (ash 1 scale))))))))))

(defun may-store-p (w)
  "Whether the instruction may write memory, or says that code changed: kwemu runs none but as the first of a stretch,
   for what it writes is known only then."
  (or (ic-ivau-p w)
      (and (or (is w #x0a000000 #x08000000) (is w #xffffffe0 #xd50b7420)) (store-range w) t)))

(defun drop-written-code (cpu pc)
  "kwemu is about to run the instruction at pc: the translations of what it writes go."
  (let ((lin (and (zerop (logand pc 3)) (fetch-page cpu pc))))
    (when lin
      (let ((w (r32 (+ lin (logand pc 4095)))))
        (flet ((drop (page) (when (and page (page-at page)) (drop-page page))))
          (if (ic-ivau-p w)
              (unless (= (bits w 4 0) 31)
                (let ((va (guest-reg (bits w 4 0))))
                  (drop (or (walk cpu va +need-read+) (walk cpu va +need-exec+)))))
              (multiple-value-bind (from to) (store-range w)
                (when from
                  (drop (walk cpu from +need-write+))
                  (unless (= (ash from -12) (ash (1- to) -12))
                    (drop (walk cpu (u64 (1- to)) +need-write+)))))))))))

;;; ---- kw_run ----

(defun/d load-regs (regs)
  (declare (type index regs))
  (dotimes (g 32) (setf (guest-reg g) (r64 (+ regs (* 8 g)))))
  (setf (st64 +misc-nzcv+) (r32 (+ regs +regs-nzcv+))
        (st64 +misc-tpidr+) (r64 (+ regs +regs-tpidr+)))
  (r64 (+ regs +regs-pc+)))
(defun/d store-regs (regs pc)
  (declare (type index regs) (type u64 pc) (optimize speed))
  (dotimes (g 32) (setf (r64 (+ regs (* 8 g))) (guest-reg g)))
  (setf (r32 (+ regs +regs-nzcv+)) (logand (st64 +misc-nzcv+) #xf0000000)
        (r64 (+ regs +regs-tpidr+)) (st64 +misc-tpidr+)
        (r64 (+ regs +regs-pc+)) pc)
  nil)

(defun direct-event (cpu kind left)
  (declare (type index cpu))
  (setf (r64 (+ cpu +cpu-budget+)) left
        (r32 (+ cpu +cpu-event+)) kind
        (r32 (+ cpu 44)) 0 (r64 (+ cpu 48)) 0 (r64 (+ cpu 56)) 0)
  kind)

(defun/d direct-run (cpu regs)
  "kw_run(cpu, regs): run guest code from regs until an event, and answer its kind."
  ;; An interrupt's function may leave translated code by a throw, past its way out: the guest's FPCR would stay
  (let ((modes (sb-vm:floating-point-modes)))
    (unwind-protect (run-guest cpu regs)
      (unless (= 0 (st64 +misc-fp+))
        (sb-sys:without-interrupts
          (setf (sb-vm:floating-point-modes) modes
                (st64 +misc-fp+) 0))))))

(defun/d run-guest (cpu regs)
  (let ((cpu (u64 cpu)) (regs (u64 regs)) (left 0) (pc 0) (last-miss +no-tag+))
    (declare (type u64 left pc last-miss))
    (unless (and (<= cpu (- **ram** +cpu-size+)) (zerop (logand cpu 7))
                 (<= regs (- **ram** +regs-size+)) (zerop (logand regs 15)))
      (error "kw_run: struct kw_cpu at ~x and struct kw_regs at ~x are not in the guest's memory" cpu regs))
    (setf left (r64 (+ cpu +cpu-budget+)))
    (when (= left 0) (return-from run-guest (direct-event cpu +ev-budget+ 0)))
    (let ((irq (r64 (+ cpu +cpu-irq+))))
      (if (and (/= irq 0) (<= irq (- **ram** 4)) (zerop (logand irq 3)))
          (progn (when (/= 0 (r32 irq)) (return-from run-guest (direct-event cpu +ev-interrupt+ left)))
                 (setf (st64 +misc-irq+) (+ (mem-base) irq)))
          (setf (st64 +misc-irq+) (+ (sb-sys:sap-int **st**) +misc-zero+))))
    (when **monitor**
      (unless (<= (+ cpu (max **resv-off** **resv-size-off**)) (- **ram** 8)) (error "kw_run: struct kw_cpu at ~x is cut off" cpu))
      (setf (st64 +misc-resv+) (+ (mem-base) cpu **resv-off**) (st64 +misc-resv-size+) (+ (mem-base) cpu **resv-size-off**)))
    ;; The kernel sets it once, before it runs any program
    (setf **isa** (let ((off **isa-off**))
                    (if off
                        (progn (unless (<= (+ cpu off) (- **ram** 8)) (error "kw_run: struct kw_cpu at ~x is cut off" cpu))
                               (logand **host-isa** (r64 (+ cpu off))))
                        0)))
    (setf (st64 +misc-vregs+) (+ (mem-base) regs +regs-v+)
          pc (load-regs regs))
    (flet ((event (kind)
             (store-regs regs pc)
             (return-from run-guest (direct-event cpu kind left)))
           (kwemu (n)
             ;; Run n instructions there. Only the first may store
             (let ((n (min n left)))
               (store-regs regs pc)
               (drop-written-code cpu pc)
               (setf (r64 (+ cpu +cpu-budget+)) n)
               (let* ((ev (funcall (the function **kwemu**) cpu regs)) (ran (- n (r64 (+ cpu +cpu-budget+)))))
                 (count-direct :kwemu ran)
                 (count-direct :kwemu-calls)
                 (decf left ran)
                 (unless (and (= ev +ev-budget+) (= ran n))
                   (setf (r64 (+ cpu +cpu-budget+)) left)
                   (return-from run-guest ev)))
               (setf pc (load-regs regs)))))
      (loop
        (cl-linux.kernel::loop-check)
        (when (= left 0) (event +ev-budget+))
        (let ((b (lookup-block cpu pc)))
          (cond
            ((null b) (run-cold cpu pc #'kwemu))
            ((= (cb-n b) 0) (kwemu (cb-skip b)))
            (t
             (let* ((limit (min left +max-run+))
                    (rest (sb-alien:alien-funcall
                           (sb-alien:sap-alien (sb-sys:int-sap **entry**)
                                               (function (sb-alien:signed 64) sb-sys:system-area-pointer
                                                         (sb-alien:unsigned 64) (sb-alien:signed 64)))
                           **st** (cb-code b) limit))
                    (word (st64 +misc-reason+))
                    (ran (- limit (+ rest (ldb (byte 7 3) word)))))
               (declare (type (signed-byte 32) rest) (type (unsigned-byte 32) ran))
               (decf left ran)
               (setf (r64 (+ cpu +cpu-icount+)) (u64 (+ (r64 (+ cpu +cpu-icount+)) ran))
                     pc (st64 +misc-pc+))
               (count-direct :native ran)
               (ecase (ldb (byte 3 0) word)
                 (#.+exit-lookup+ (count-direct :lookups))
                 (#.+exit-budget+
                  ;; The block at pc is longer than what is left of the kernel's budget
                  (when (and (> left 0) (< left +max-block+)) (run-cold cpu pc #'kwemu)))
                 (#.+exit-irq+ (event +ev-interrupt+))
                 (#.+exit-syscall+ (event +ev-syscall+))
                 (#.+exit-miss+
                  (count-direct :misses)
                  ;; The same access again, though its entry was filled: never seen, but it would not end
                  (if (and (not (and (= ran 0) (= pc last-miss)))
                           (fill-tlb cpu (st64 +misc-va+) (ldb (byte 3 10) word) (logbitp 13 word)))
                      (setf last-miss pc)
                      (progn (setf last-miss +no-tag+)
                             (kwemu 1)))))))))))))

(defun fill-tlb (cpu va size write)
  "Put the page of an access in the TLB; nil when it is kwemu's: one of two pages, one not allowed, or a store into a
   page with translations."
  (declare (type u64 va))
  (when (<= (+ (logand va 4095) (ash 1 size)) +page+)
    (let ((lin (walk cpu va (if write +need-write+ +need-read+))))
      (when (and lin (not (and write (page-at lin))))
        (set-tlb (ash va -12) (+ (mem-base) lin) write)
        t))))

(defun run-cold (cpu pc kwemu)
  "Have kwemu run the code at pc up to its first branch or SVC, in stretches that end before each store. A store
   runs alone: it may change the code after it, which is read only then."
  (declare (type u64 pc) (type function kwemu))
  (let ((lin (and (zerop (logand pc 3)) (fetch-page cpu pc))))
    (if (null lin)
        (funcall kwemu 1)               ; it raises the event
        (let* ((off (logand pc 4095)) (n (min +max-block+ (ash (- 4096 off) -2))) (from 0))
          (flet ((word (k) (r32 (+ lin off (* 4 k)))))
            (loop while (< from n)
                  do (let ((to from) (alone (if (may-store-p (word from)) from n)))
                       (loop (when (branch-or-svc-p (word to)) (setf n (1+ to)))
                             (incf to)
                             (when (or (>= to n) (= to (1+ alone)) (may-store-p (word to))) (return)))
                       (funcall kwemu (- to from))
                       (setf from to))))))))

(defun branch-or-svc-p (w)
  (or (is w #x7c000000 #x14000000) (is w #x7c000000 #x34000000) (is w #xff000000 #x54000000)
      (is w #xfe000000 #xd6000000) (is w #xff000000 #xd4000000)))

;;; ---- The machine's start and end ----

(defun words-equal (start end step value among)
  "The offsets from start of the words of step (4 or 8) bytes that are value: of those among, or of all (:any)."
  (declare (type index start end) (type (member 4 8) step) (type u64 value) (optimize speed))
  (flet ((found (a) (declare (type index a)) (= value (if (= step 8) (r64 a) (r32 a)))))
    (if (eq among :any)
        (loop for a of-type index from start to (- end step) by step when (found a) collect (- a start))
        (remove-if-not (lambda (off) (declare (type index off)) (found (the index (+ start off)))) (the list among)))))

(defun call-with-kwemu (fn cpu-setup set-pgd run)
  "Call fn with the means to try kwemu before the kernel runs: struct kw_cpu's address, the end of its part that is kwemu's
   own, a struct kw_regs, a page of code, its address for the guest (one page of data is mapped after it), that page, and a
   function that runs one instruction there from the registers as they are and answers the event. Memory and globals are as
   before after it. nil when there is no room, or kwemu's place is not found."
  (declare (type function fn cpu-setup set-pgd run))
  (let* ((ram *ram-bytes*) (scratch-bytes (* 512 1024)) (scratch (- ram scratch-bytes)) (image (initial-memory-bytes))
         (globals (cl-linux.kernel::kernel-globals))
         (marker #x5a5a5a5a5000) (va #x2345678aa000) (tables scratch) (code (+ scratch #x4000)) (data (+ scratch #x5000))
         (regs (+ scratch #x6000)))
    (when (> image scratch) (return-from call-with-kwemu nil))
    (let ((saved (make-array (ash image -3) :element-type 'u64))
          (saved-scratch (make-array (ash scratch-bytes -3) :element-type 'u64)))
      (flet ((save (into at) (sb-sys:with-pinned-objects (into)
                               (sb-kernel:system-area-ub8-copy cl-linux.kernel::**mem** at (sb-sys:vector-sap into) 0 (* 8 (length into)))))
             (restore (from at) (sb-sys:with-pinned-objects (from)
                                  (sb-kernel:system-area-ub8-copy (sb-sys:vector-sap from) 0 cl-linux.kernel::**mem** at (* 8 (length from))))))
        (save saved 0)
        (save saved-scratch scratch)
        (unwind-protect
             (progn
               (setf (cl-linux.kernel::global-at 0) (- ram 4096))
               (funcall cpu-setup)
               ;; kw_set_pgd says where the kernel's struct kw_cpu is
               (funcall set-pgd marker)
               (let ((at (words-equal 0 image 8 marker :any)))
                 (when (and at (null (rest at)))
                   (let ((cpu (- (first at) +cpu-pgd+)))
                     (loop for shift in '(39 30 21 12) for table from tables by 4096
                           do (setf (r64 (+ table (* 8 (logand 511 (ash va (- shift))))))
                                    (if (= shift 12) (logior #b11011011 (ash (ash code -12) 10)) (logior 1 (ash (ash (+ table 4096) -12) 10)))))
                     (setf (r64 (+ tables (* 3 4096) (* 8 (logand 511 (1+ (ash va -12)))))) (logior #b11010111 (ash (ash data -12) 10))
                           (r64 cpu) 0 (r64 (+ cpu +cpu-irq+)) 0)
                     (funcall set-pgd tables)
                     (funcall fn cpu (min image (+ cpu +cpu-all+)) regs code va data
                              (lambda (at)
                                (setf (r64 (+ regs +regs-pc+)) (+ va (the (integer 0 4095) at))
                                      (r64 (+ cpu +cpu-budget+)) 1)
                                (logand (the integer (funcall run cpu regs)) #xffffffff)))))))
          (restore saved 0)
          (restore saved-scratch scratch)
          (setf (cl-linux.kernel::kernel-globals) globals))))))

(defun/d find-monitor (cpu end regs code va data run)
  "Find where kwemu keeps the exclusive monitor, in the part of struct kw_cpu that is its own: run a few exclusives of
   different addresses and sizes there, and look for the words that follow them. True if each was found, in one place
   only, and is all that an exclusive store goes by (with several CPUs it also goes by the value that was loaded).
   For call-with-kwemu."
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
      (setf **resv-off** (first addresses) **resv-size-off** (first sizes))
      t)))

(defparameter *isa-words*
  `((,+isa-aes+ #x4e284800 "AES") (,+isa-pmull+ #x0ee0e000 "PMULL") (,+isa-sha1+ #x5e280800 "SHA1") (,+isa-sha2+ #x5e282800 "SHA256")
    (,+isa-crc32+ #x1ac04000 "CRC32") (,+isa-lse+ #xb83f0020 "LSE") (,+isa-sha512+ #xcec08000 "SHA512") (,+isa-sha3+ #xce000000 "SHA3"))
  "Of each feature that is translated: its bit, an instruction that writes the register its last five bits name (LSE's adds
   0 to a word at X1), its name for macOS (host-isa has Linux's bits)")

(defun find-isa (cpu end regs code va run)
  "Where in struct kw_cpu kwemu keeps which optional instructions it runs (kw_set_isa), or nil: the one word whose bits
   turn each of them off. For call-with-kwemu, before anything ran: kwemu's working words are still 0."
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

(defun probe-kwemu (functions)
  "Find the exclusive monitor and what optional instructions there are. A kernel where one cannot be found runs too: what
   depends on it is kwemu's. functions answers the kernel's kw_cpu_setup, kw_set_pgd and kw_run."
  (declare (type function functions))
  (setf **monitor** nil **isa-off** nil)
  (handler-case
      (apply #'call-with-kwemu
             (lambda (cpu end regs code va data run)
               (setf **isa-off** (handler-case (find-isa cpu end regs code va run) (error () nil))
                     **monitor** (handler-case (find-monitor cpu end regs code va data run) (error () nil))))
             (funcall functions))
    (error () (setf **monitor** nil **isa-off** nil))))

(defun host-isa ()
  "The optional instructions that are translated and that this computer has"
  #+linux
  (let ((hwcap (sb-alien:alien-funcall (sb-alien:extern-alien "getauxval" (function sb-alien:unsigned-long sb-alien:unsigned-long)) 16))) ; AT_HWCAP
    (loop for (bit hwcap-bit) in `((,+isa-aes+ 3) (,+isa-pmull+ 4) (,+isa-sha1+ 5) (,+isa-sha2+ 6) (,+isa-crc32+ 7) (,+isa-lse+ 8) (,+isa-sha512+ 21)
                                   (,+isa-sha3+ 17))
          when (logbitp hwcap-bit hwcap) sum (ash 1 bit)))
  #-linux
  (flet ((has-p (name)
           (sb-alien:with-alien ((value (array sb-alien:unsigned-char 8)) (size sb-alien:unsigned-long 8))
             (and (= 0 (sb-alien:alien-funcall
                        (sb-alien:extern-alien "sysctlbyname" (function sb-alien:int sb-alien:c-string (* t) (* t) (* t) sb-alien:unsigned-long))
                        name (sb-alien:addr value) (sb-alien:addr size) (sb-sys:int-sap 0) 0))
                  (<= 1 size 8)
                  (= 1 (sb-alien:deref value 0))))))
    (loop for (bit nil name) in *isa-words*
          when (or (has-p (format nil "hw.optional.arm.FEAT_~a" name)) (and (= bit +isa-crc32+) (has-p "hw.optional.armv8_crc32")))
            sum (ash 1 bit))))

(defun stop-direct ()
  "Give the kernel its own functions back. Not while a machine runs that needs ours."
  ;; Only where ours still is: another kernel may have been loaded since, with functions of its own by these names
  (loop for (name fn ours) in *direct-saved* do (when (eq (fdefinition name) ours) (setf (fdefinition name) fn)))
  (setf *direct-saved* '()))

(defun kernel-function-index (name)
  (or (loop for i being the hash-keys of *names* using (hash-value v) when (string= v name) return i)
      (error 'linux-error :message (format nil "linux: the kernel has no function ~a" name))))

(defconstant +state-area-bytes+ (+ +host-page+ +state-end+))

(defun unmap-direct-areas (areas)
  (destructuring-bind (bytes code state) areas
    (sb-posix:munmap code bytes)
    (sb-posix:munmap (sb-sys:sap+ state (- +host-page+)) +state-area-bytes+)))

(defun make-direct-areas (bytes)
  (let ((state (sb-posix:mmap nil +state-area-bytes+ (logior sb-posix:prot-read sb-posix:prot-write)
                              (logior sb-posix:map-private sb-posix:map-anon) -1 0)))
    (list bytes
          (handler-bind ((error (lambda (e) (declare (ignore e)) (sb-posix:munmap state +state-area-bytes+))))
            (map-code-area bytes))
          (sb-sys:sap+ state +host-page+))))

(defun take-direct-areas ()
  "The present state gets an area for code and one that translated code runs on: a machine's before it, or new ones. Interrupts are
   off, or the areas would be nobody's."
  (let ((spare (sb-thread:with-mutex (*kernels-lock*) (pop *spare-direct-areas*))))
    ;; The size was changed since
    (when (and spare (/= (first spare) *direct-code-bytes*))
      (unmap-direct-areas (shiftf spare nil)))
    (setf **areas** (or spare (make-direct-areas *direct-code-bytes*))
          **code-bytes** (first **areas**) **code** (second **areas**) **st** (third **areas**))))

(defun start-direct ()
  "Once the boot's memory and functions are there."
  (when *direct*
    #-(and arm64 (or darwin linux)) (error 'linux-error :message "linux: :jit :direct needs an arm64 computer, with macOS or Linux")
    (let ((*d* (make-direct-state)))
      (replace-kernel-functions)
      (sb-sys:without-interrupts        ; or the areas would be nobody's (release-direct)
        (take-direct-areas)
        (setf *direct* *d*))
      (install-stubs-code)
      (setf **ram** *ram-bytes* **pages** (make-array (ceiling *ram-bytes* +page+) :initial-element nil)
            (st64 +misc-linked+) 0 (st64 +misc-epoch+) 0 (st64 +misc-fp+) 0 (st64 +misc-zero+) 0)
      (clear-jump)
      (flush-all)
      (fill **stats** 0)
      (setf **host-isa** (host-isa))
      (probe-kwemu (lambda () (mapcar #'kernel-own-function '("kw_cpu_setup" "kw_set_pgd" "kw_run")))))))

(defun forget-direct-areas-of-state ()
  (when (typep *direct* 'direct-state) (let ((*d* *direct*)) (setf **areas** nil))))

(defun release-direct ()
  "The machine has ended, and no thread runs its code: its areas are for the next one, if none are there. Its counts stay."
  (when (typep *direct* 'direct-state)
    (let ((*d* *direct*))
      (setf *direct* (direct-stats *d*))
      (when **areas**
        (unless (sb-thread:with-mutex (*kernels-lock*) (unless *spare-direct-areas* (push **areas** *spare-direct-areas*)))
          (unmap-direct-areas **areas**))))))

;;; ---- The kernel's functions that are replaced ----

(defun kernel-own-function (name)
  "The kernel's function, not what is in its place."
  (let* ((i (kernel-function-index name)) (fn (ensure-compiled i)) (saved (assoc (func-name i) *direct-saved*)))
    (if (and saved (eq fn (third saved))) (second saved) fn)))

(defmacro with-direct-machine ((own &rest args) &body body)
  "In place of the kernel's function own: body if this kernel's machine runs its guest's code here, with its state; else own."
  `(let ((d *direct*))
     (if d
         (let ((*d* d)) ,@body)
         (funcall (the function ,own) ,@args))))

(defun direct-hooks ()
  (list (cons "kw_run" (lambda (fn)
                         (setf **kwemu** fn)
                         (lambda (cpu regs) (with-direct-machine (fn cpu regs) (direct-run cpu regs)))))
        (cons "kw_set_pgd" (lambda (fn) (lambda (pgd) (with-direct-machine (fn pgd) (funcall fn pgd) (flush-all) 0))))
        (cons "kw_flush_tlb_all" (lambda (fn) (lambda () (with-direct-machine (fn) (funcall fn) (flush-all) 0))))
        (cons "kw_flush_tlb_range"
              (lambda (fn)
                (lambda (cpu start end)
                  (with-direct-machine (fn cpu start end) (funcall fn cpu start end) (flush-range (u64 start) (u64 end)) 0))))))

(defun replace-kernel-functions ()
  "Put ours in the place of the kernel's, where they are not: they stay there, for all machines, but are lost when the functions
   are loaded anew. Without them the kernel would interpret, and nothing would tell."
  (loop for (name . wrap) in (direct-hooks)
        ;; Loaded first: a stub would put the kernel's function back over ours, on its first call
        do (let* ((i (kernel-function-index name)) (fn (ensure-compiled i)) (symbol (func-name i)) (saved (assoc symbol *direct-saved*)))
             (unless (and saved (eq fn (third saved)))
               (let ((ours (funcall wrap fn)))
                 (setf *direct-saved* (cons (list symbol fn ours) (remove saved *direct-saved*))
                       (fdefinition symbol) ours))))))

(defun direct-stats (&optional (*d* *d*))
  "Counts; :monitor, whether exclusives are translated (find-monitor); :isa, the optional instructions that are, as bits of
   unkernel's KW_ISA_*, when the guest ran last."
  (append (loop for name in *direct-stat-names* for i from 0 append (list name (aref **stats** i)))
          (list :monitor **monitor** :isa **isa**)))
