;;;; Runtime helpers used by the generated code.
;;;; To keep the generated code short and readable, most operations expand into the macros here.
;;;; i32 is held as (signed-byte 32) and i64 as (signed-byte 64) (same as int32/int64 in the Go version).

(in-package :cl-linux.kernel)

(deftype i32 () '(signed-byte 32))
(deftype i64 () '(signed-byte 64))

;;; ---- The kernel's state ----
;;; The k of the kernel that this thread runs, or acts for. A translated function reads it once, at its start, into a
;;; variable of its own, %k (function-form): reading it takes a look at the thread's own values and then at the global one.
;;; Everywhere else %k is *k* itself, so that the names below mean the same in both.
(declaim (type k *k*))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *k* (make-k)))
(declaim (sb-ext:always-bound *k*))
(define-symbol-macro %k *k*)

(declaim (inline k-mem (setf k-mem)))
(defun k-mem (k) (declare (type k k)) (sb-sys:int-sap (k-base k)))
(defun (setf k-mem) (sap k)
  (declare (type k k) (type sb-sys:system-area-pointer sap))
  (setf (k-base k) (sb-sys:sap-int sap))
  sap)

(define-symbol-macro **mem** (k-mem %k))
(define-symbol-macro **table** (k-table %k))
(define-symbol-macro **types** (k-types %k))
(define-symbol-macro **stop** (k-stop %k))
(define-symbol-macro **mem-pages** (k-mem-pages %k))
(define-symbol-macro **max-pages** (k-max-pages %k))
(define-symbol-macro **imports** (k-imports %k))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +globals+ 16 "How many globals a k has room for")
  (defun global-slot (i)
    (unless (typep i `(integer 0 (,+globals+))) (error "cl-linux: a module with more than ~d globals" +globals+))
    (intern (format nil "K-G~d" i) :cl-linux.kernel)))
(defmacro global (i) "The wasm global i, a number." `(,(global-slot i) %k))
(macrolet ((define ()
             `(progn
                (defun global-at (i)
                  "As global, with an i that is computed."
                  (ecase i ,@(loop for i below +globals+ collect `(,i (global ,i)))))
                (defun (setf global-at) (value i)
                  (ecase i ,@(loop for i below +globals+ collect `(,i (setf (global ,i) value))))))))
  (define))
(defun kernel-globals ()
  "A vector of the values of all globals."
  (let ((v (make-array +globals+ :element-type '(signed-byte 64)))) (dotimes (i +globals+ v) (setf (aref v i) (global-at i)))))
(defun (setf kernel-globals) (values)
  (dotimes (i +globals+ values) (setf (global-at i) (aref values i))))

(define-condition wasm-trap (error)
  ((what :initarg :what :reader trap-what))
  (:report (lambda (c s) (format s "wasm trap: ~a" (trap-what c)))))

(declaim (ftype (function (t) nil) trap))
(defun trap (what) (error 'wasm-trap :what what))

;;; ---- Integer arithmetic ----
(defmacro w32 (x) `(sb-c::mask-signed-field 32 ,x))
(defmacro w64 (x) `(sb-c::mask-signed-field 64 ,x))
;;; logand, not ldb: the machine code is the same, and the compiler needs half the time
(defmacro u32 (x)
  ;; What only the low 32 bits of are wanted need not be cut to a signed i32 first (an address, mostly)
  (let ((op (and (consp x) (first x))))
    (case op
      (w32 `(logand #xffffffff ,(second x)))
      ((i32.add i32.sub i32.mul)
       `(logand #xffffffff (,(ecase op (i32.add '+) (i32.sub '-) (i32.mul '*)) ,@(rest x))))
      (t `(logand #xffffffff ,x)))))
(defmacro u64 (x) `(logand #xffffffffffffffff ,x))
(defmacro b (x) `(if ,x 1 0))

;;; ---- call_indirect ----
;;; The index is the guest's. Without the checks, one past the table would have any word called, and a function of another
;;; type could take 64 bits for an i32, and reach past the guest's memory with them.
(declaim (ftype (function (t t) nil) bad-table-call) (notinline bad-table-call))
(defun bad-table-call (i type)
  (let ((types **types**))
    (trap (cond ((>= i (length types)) (format nil "call_indirect past the table (~d)" i))
                ((zerop (aref types i)) (format nil "call_indirect to an empty table slot (~d)" i))
                (t (format nil "call_indirect to a function of another type (slot ~d has type ~d, not ~d)" i (aref types i) type))))))
(defmacro table-function (i type)
  "The function in slot i of the table, which has to be of this type (a type-number). Two reads, but a slot's type never changes."
  `(let ((i (u32 ,i)) (types **types**))
     (if (and (< i (length types)) (= (aref types i) ,type)) (svref **table** i) (bad-table-call i ,type))))

;;; ---- Arithmetic ----
(defmacro i32.add (a b) `(w32 (+ ,a ,b)))
(defmacro i32.sub (a b) `(w32 (- ,a ,b)))
(defmacro i32.mul (a b) `(w32 (* ,a ,b)))
;;; On unsigned words, cut to a word: SBCL then uses the machine's one instruction. Of signed ones it computes the
;;; bits above the word too, and drops them.
(defmacro i64.add (a b) `(w64 (u64 (+ (u64 ,a) (u64 ,b)))))
(defmacro i64.sub (a b) `(w64 (u64 (- (u64 ,a) (u64 ,b)))))
(defmacro i64.mul (a b) `(w64 (u64 (* (u64 ,a) (u64 ,b)))))

(defmacro i32.shl (a b) `(w32 (ash (u32 ,a) (logand ,b 31))))
(defmacro i32.shr_s (a b) `(ash ,a (- (logand ,b 31))))
(defmacro i32.shr_u (a b) `(w32 (ash (u32 ,a) (- (logand ,b 31)))))
(defmacro i64.shl (a b) `(w64 (u64 (ash (u64 ,a) (logand ,b 63)))))
(defmacro i64.shr_s (a b) `(ash ,a (- (logand ,b 63))))
(defmacro i64.shr_u (a b) `(w64 (ash (u64 ,a) (- (logand ,b 63)))))

;;; Rotations and bits-wide division are generated by macros (expanded only once, so a function is enough).
(defmacro defrot (name bits left)
  `(defmacro ,name (a b)
     `(let* ((u (ldb (byte ,',bits 0) ,a))
             (n ,(if ,left
                     `(logand ,b ,',(1- bits))
                     `(logand (- ,',bits (logand ,b ,',(1- bits))) ,',(1- bits)))))
        (declare (type (unsigned-byte ,',bits) u) (type (integer 0 ,',(1- bits)) n))
        (sb-c::mask-signed-field ,',bits
          (logior (ldb (byte ,',bits 0) (ash u n)) (ash u (- n ,',bits)))))))
(defrot i32.rotl 32 t) (defrot i32.rotr 32 nil)
(defrot i64.rotl 64 t) (defrot i64.rotr 64 nil)

(defmacro defdiv (name bits signed op)
  `(defmacro ,name (a b)
     `(let ((a ,a) (b ,b))
        (declare (type (signed-byte ,',bits) a b))
        (when (zerop b) (trap "integer divide by zero"))
        ,',(cond ((and signed (eq op 'truncate))
                  `(progn (when (and (= a ,(- (expt 2 (1- bits)))) (= b -1))
                            (trap "integer overflow"))
                          (sb-c::mask-signed-field ,bits (truncate a b))))
                 (signed `(rem a b))
                 (t `(sb-c::mask-signed-field ,bits
                       (,op (ldb (byte ,bits 0) a) (ldb (byte ,bits 0) b))))))))
(defdiv i32.div_s 32 t truncate) (defdiv i32.div_u 32 nil truncate)
(defdiv i32.rem_s 32 t rem) (defdiv i32.rem_u 32 nil rem)
(defdiv i64.div_s 64 t truncate) (defdiv i64.div_u 64 nil truncate)
(defdiv i64.rem_s 64 t rem) (defdiv i64.rem_u 64 nil rem)

;;; ---- Stopping running code ----
;;; Set when the machine stops (finish-kernel). The translated code looks at it where a loop goes back to its head,
;;; so a kernel that loops without entering the host (one whose memory a program corrupted, say) is stopped too:
;;; there the task unwinds as it does at its next entry into the host. A load and a branch: no count is kept, since
;;; stopping is all it is for (go-linux counts steps, for its step limit too).
(defmacro loop-check () '(when **stop** (cl-linux::check-alive)))

;;; ---- Floats ----
;;; Float traps are masked on the threads that run the kernel (wasm's floats are IEEE's, and never trap): these
;;; give wasm's results where Common Lisp's differ. NaN is asked of float-nan-p rather than of a comparison, which
;;; says what is meant and does not lean on how the compiler orders a comparison's operands.
(defmacro fmin (a b)
  `(let ((a ,a) (b ,b))
     (cond ((sb-ext:float-nan-p a) a) ((sb-ext:float-nan-p b) b)
           ((= a b) (if (minusp (float-sign a)) a b))   ; -0 is the smaller zero
           (t (min a b)))))
(defmacro fmax (a b)
  `(let ((a ,a) (b ,b))
     (cond ((sb-ext:float-nan-p a) a) ((sb-ext:float-nan-p b) b)
           ((= a b) (if (minusp (float-sign a)) b a))
           (t (max a b)))))
(defmacro fsqrt (a type)
  ;; sqrt of a negative float is a complex in Common Lisp, NaN in wasm
  (if (eq type 'double-float)
      `(sb-kernel:%sqrt ,a)
      `(coerce (sb-kernel:%sqrt (coerce ,a 'double-float)) 'single-float)))

(defun trunc-bounds (bits signed)
  "(values lo lo-inclusive hi min max): a float x converts to a bits-wide integer when lo < x (<= if inclusive) and
   x < hi; min and max are the integer's range."
  (cond ((and signed (= bits 32)) (values -2147483649d0 nil 2147483648d0 (- (expt 2 31)) (1- (expt 2 31))))
        ((= bits 32) (values -1d0 nil 4294967296d0 0 (1- (expt 2 32))))
        (signed (values -9.223372036854775808d18 t 9.223372036854775808d18 (- (expt 2 63)) (1- (expt 2 63))))
        (t (values -1d0 nil 1.8446744073709551616d19 0 (1- (expt 2 64))))))

(defmacro trunc-checked (x bits signed)
  "i32/i64.trunc_f32/f64_s/u: truncate, trapping on NaN and on a value out of range."
  (multiple-value-bind (lo incl hi) (trunc-bounds bits signed)
    `(let ((d (coerce ,x 'double-float)))
       (declare (double-float d))
       (cond ((sb-ext:float-nan-p d) (trap "invalid conversion to integer"))
             ((and (,(if incl '>= '>) d ,lo) (< d ,hi)) (,(if (= bits 32) 'w32 'w64) (truncate d)))
             (t (trap "integer overflow"))))))

(defmacro trunc-sat (x bits signed)
  "i32/i64.trunc_sat_f32/f64_s/u: truncate, NaN to 0 and a value out of range to the nearest end of the range."
  (multiple-value-bind (lo incl hi min max) (trunc-bounds bits signed)
    (let ((w (if (= bits 32) 'w32 'w64)))
      `(let ((d (coerce ,x 'double-float)))
         (declare (double-float d))
         (cond ((sb-ext:float-nan-p d) 0)
               ((,(if incl '< '<=) d ,lo) (,w ,min))
               ((>= d ,hi) (,w ,max))
               (t (,w (truncate d))))))))

(defmacro i32.clz (a) `(- 32 (integer-length (u32 ,a))))
(defmacro i64.clz (a) `(- 64 (integer-length (u64 ,a))))
(defmacro i32.ctz (a) `(let ((u (u32 ,a))) (if (zerop u) 32 (1- (integer-length (logand u (- u)))))))
(defmacro i64.ctz (a) `(let ((u (u64 ,a))) (if (zerop u) 64 (1- (integer-length (logand u (- u)))))))
(defmacro i32.popcnt (a) `(logcount (u32 ,a)))
(defmacro i64.popcnt (a) `(logcount (u64 ,a)))

;;; ---- Effective addresses and memory access ----
;;; ea = u32(addr) + offset. No check here: what is outside the guest's RAM is a guard that faults (init-memory).
(defmacro ea (addr off) (if (zerop off) `(u32 ,addr) `(+ (u32 ,addr) ,off)))

;;; ---- float (bits and values; wasm's results where Common Lisp's differ are under "Floats" above) ----
(defmacro f32<-bits (x) `(sb-kernel:make-single-float (w32 ,x)))
(defmacro f64<-bits (x) `(sb-kernel:make-double-float (ash ,x -32) (ldb (byte 32 0) ,x)))
(defmacro bits<-f32 (x) `(sb-kernel:single-float-bits ,x))
(defmacro bits<-f64 (x) `(w64 (logior (ash (sb-kernel:double-float-high-bits ,x) 32)
                                      (sb-kernel:double-float-low-bits ,x))))

;;; ---- Bulk memory ----
;;; Short ranges use an inline loop; long ones go to libc memset / memmove (which handles overlap correctly).
(declaim (ftype (function (sb-sys:system-area-pointer (unsigned-byte 8) (unsigned-byte 32)) (values)) %memset)
         (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer (unsigned-byte 32)) (values)) %memmove))
(defun %memset (p v n)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "memset" (function sb-sys:system-area-pointer sb-sys:system-area-pointer sb-alien:int sb-alien:unsigned-long))
   p v n)
  (values))
(defun %memmove (d s n)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "memmove" (function sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer sb-alien:unsigned-long))
   d s n)
  (values))

(defconstant +bulk-threshold+ 32)

(declaim (inline memory-fill memory-copy))
(defun memory-fill (d v n)
  (declare (type i32 d v n) (optimize speed (safety 0)))
  (let ((mem **mem**) (d (u32 d)) (n (u32 n)) (v (ldb (byte 8 0) v)))
    (if (< n +bulk-threshold+)
        (dotimes (i n) (setf (sb-sys:sap-ref-8 mem (+ d i)) v))
        (%memset (sb-sys:sap+ mem d) v n))))
(defun memory-copy (d s n)
  (declare (type i32 d s n) (optimize speed (safety 0)))
  (let ((mem **mem**) (d (u32 d)) (s (u32 s)) (n (u32 n)))
    (cond ((>= n +bulk-threshold+)
           (%memmove (sb-sys:sap+ mem d) (sb-sys:sap+ mem s) n))
          ((<= d s)
           (dotimes (i n) (setf (sb-sys:sap-ref-8 mem (+ d i)) (sb-sys:sap-ref-8 mem (+ s i)))))
          (t
           (loop for i from (1- n) downto 0
                 do (setf (sb-sys:sap-ref-8 mem (+ d i)) (sb-sys:sap-ref-8 mem (+ s i))))))))

(defun memory-grow (delta)
  (declare (type i32 delta))
  ;; Memory is already reserved at its maximum size, so just advance the page count. -1 if over the limit.
  (let* ((%k *k*) (old **mem-pages**))
    (if (or (minusp delta) (> (+ old delta) **max-pages**))
        -1
        (progn (setf **mem-pages** (+ old delta)) old))))

;;; ---- imports (host functions) ----
;;; The translator turns import function i into (host-call i args...). The host registers the bodies later.
(defmacro host-call (i &rest args)
  `(funcall (the function (svref **imports** ,i)) ,@args))
