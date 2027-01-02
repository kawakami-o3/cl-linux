;;;; wasm's atomic operations, of a module whose memory is shared (the kernel for several processors). All are sequentially
;;;; consistent: every thread sees them in one order.
;;;;
;;;; A value read is as wasm has it: unsigned, of the operation's width. An address counts from **mem** (ea). In wasm one that is not a
;;;; multiple of the width is a trap. Here that is not looked at: the processor does the operation all the same, or faults as for an address
;;;; outside the memory. To notify an address is never an error, as nobody can wait for a wrong one.

(in-package :cl-linux.kernel)

;;; A load and a store are one instruction on arm64, LDAR and STLR. SBCL has them in its assembler, for words of 32 and 64 bits, but makes
;;; no use of them that could be had from here. The kernel's barrier (smp_mb) is a store and a load of one word: with these
;;; it takes 1.0 ns, with SBCL's barriers 3.7 ns.
#+arm64
(macrolet
    ((define (bits)
       (let ((load (intern (format nil "%LDAR-~d" bits))) (store (intern (format nil "%STLR-~d" bits)))
             (word `(unsigned-byte ,bits)))
         (flet ((of-width (register) (if (= bits 32) `(sb-vm::32-bit-reg ,register) register)))
           `(progn
              ;; No attributes: they are neither left out nor moved
              (sb-c:defknown ,load (sb-sys:system-area-pointer (unsigned-byte 62)) ,word () :overwrite-fndb-silently t)
              (sb-c:defknown ,store (sb-sys:system-area-pointer (unsigned-byte 62) ,word) (values) () :overwrite-fndb-silently t)
              (sb-c:define-vop (,load)
                (:translate ,load)
                (:policy :fast-safe)
                (:args (memory :scs (sb-vm::sap-reg)) (address :scs (sb-vm::unsigned-reg)))
                (:arg-types sb-sys:system-area-pointer sb-vm::unsigned-num)
                (:temporary (:scs (sb-vm::unsigned-reg)) at)
                (:results (value :scs (sb-vm::unsigned-reg)))
                (:result-types sb-vm::unsigned-num)
                (:generator 2
                  (sb-assem:inst sb-arm64-asm::add at memory address)
                  (sb-assem:inst sb-arm64-asm::ldar ,(of-width 'value) at)))
              (sb-c:define-vop (,store)
                (:translate ,store)
                (:policy :fast-safe)
                (:args (memory :scs (sb-vm::sap-reg)) (address :scs (sb-vm::unsigned-reg)) (value :scs (sb-vm::unsigned-reg)))
                (:arg-types sb-sys:system-area-pointer sb-vm::unsigned-num sb-vm::unsigned-num)
                (:temporary (:scs (sb-vm::unsigned-reg)) at)
                (:generator 2
                  (sb-assem:inst sb-arm64-asm::add at memory address)
                  (sb-assem:inst sb-arm64-asm::stlr ,(of-width 'value) at))))))))
  (define 32)
  (define 64))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sap-ref-of (bits) (ecase bits (8 'sb-sys:sap-ref-8) (16 'sb-sys:sap-ref-16) (32 'sb-sys:sap-ref-32) (64 'sb-sys:sap-ref-64))))

(defmacro atomic.load (bits mem address)
  (if (and (member :arm64 *features*) (>= bits 32))
      `(,(if (= bits 32) '%ldar-32 '%ldar-64) ,mem ,address)
      ;; The barrier before it too: an earlier atomic store has to be seen by all first
      `(progn (sb-thread:barrier (:memory))
              (prog1 (,(sap-ref-of bits) ,mem ,address) (sb-thread:barrier (:read))))))

(defmacro atomic.store (bits mem address value)
  (if (and (member :arm64 *features*) (>= bits 32))
      `(,(if (= bits 32) '%stlr-32 '%stlr-64) ,mem ,address (ldb (byte ,bits 0) ,value))
      `(progn (sb-thread:barrier (:memory))
              (setf (,(sap-ref-of bits) ,mem ,address) (ldb (byte ,bits 0) ,value))
              (sb-thread:barrier (:memory)))))

(defmacro atomic.rmw (operation bits mem address value)
  "Store what operation (+, -, logand, logior, logxor, or :xchg) makes of the old value and value. Returns the old one."
  `(let ((address ,address) (value (ldb (byte ,bits 0) ,value)))
     (declare (type (unsigned-byte ,bits) value))
     ;; The processor may have one instruction for it, but not every arm64 does, and on macOS that is no faster while nobody else writes the word
     (loop (let ((old (,(sap-ref-of bits) ,mem address)))
             (when (= old (sb-ext:compare-and-swap (,(sap-ref-of bits) ,mem address) old
                                                   ,(if (eq operation :xchg) 'value `(ldb (byte ,bits 0) (,operation old value)))))
               (return old))))))

(defmacro atomic.cmpxchg (bits operand-bits mem address expected new)
  "Store new if the value is expected, of whose operand-bits all count. Returns the value there was."
  `(let ((address ,address) (expected (ldb (byte ,operand-bits 0) ,expected)) (new (ldb (byte ,bits 0) ,new)))
     (declare (type (unsigned-byte ,operand-bits) expected) (type (unsigned-byte ,bits) new))
     ,(let ((swap `(sb-ext:compare-and-swap (,(sap-ref-of bits) ,mem address) (ldb (byte ,bits 0) expected) new)))
        (if (= bits operand-bits)
            swap
            ;; No narrow value is equal to one with higher bits set
            `(if (< expected ,(ash 1 bits)) ,swap (atomic.load ,bits ,mem address))))))

(defmacro atomic.fence () '(sb-thread:barrier (:memory)))

;;; In host.lisp: they know the kernel's threads
(declaim (ftype (function ((member 32 64) (unsigned-byte 62) (signed-byte 64) (signed-byte 64)) (integer 0 2)) atomic-wait)
         (ftype (function ((unsigned-byte 62) (unsigned-byte 32)) (signed-byte 32)) atomic-notify)
         (ftype (function (fixnum (signed-byte 32) (signed-byte 32) (signed-byte 32)) (values)) memory-init)
         (notinline atomic-wait atomic-notify memory-init))
