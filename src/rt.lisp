;;;; 生成コードが使う実行時ヘルパー。
;;;; 生成コードを短く読みやすくするため、演算の多くはここのマクロに展開させる。
;;;; i32 は (signed-byte 32)、i64 は (signed-byte 64) で持つ (Go 版の int32/int64 と同じ)。

(in-package :cl-linux.kernel)

(deftype i32 () '(signed-byte 32))
(deftype i64 () '(signed-byte 64))

;;; 線形メモリの先頭。メモリは最大サイズ分を予約し、移動しない前提 (wasm2go と同じ)。
(sb-ext:defglobal **mem** (sb-sys:int-sap 0))
(declaim (type sb-sys:system-area-pointer **mem**))

;;; wasm のグローバル。整数型はすべて i64 の配列に入れる (アンボックスのまま置ける)。
(sb-ext:defglobal **globals** (make-array 16 :element-type '(signed-byte 64) :initial-element 0))
(declaim (type (simple-array (signed-byte 64) (16)) **globals**))

;;; call_indirect 用の関数テーブル。
(sb-ext:defglobal **table** (make-array 0))
(declaim (type simple-vector **table**))

(define-condition wasm-trap (error)
  ((what :initarg :what :reader trap-what))
  (:report (lambda (c s) (format s "wasm trap: ~a" (trap-what c)))))

(declaim (ftype (function (t) nil) trap))
(defun trap (what) (error 'wasm-trap :what what))

;;; ---- 整数演算 ----
(defmacro w32 (x) `(sb-c::mask-signed-field 32 ,x))
(defmacro w64 (x) `(sb-c::mask-signed-field 64 ,x))
(defmacro u32 (x) `(ldb (byte 32 0) ,x))
(defmacro u64 (x) `(ldb (byte 64 0) ,x))
(defmacro b (x) `(if ,x 1 0))

(defmacro i32.add (a b) `(w32 (+ ,a ,b)))
(defmacro i32.sub (a b) `(w32 (- ,a ,b)))
(defmacro i32.mul (a b) `(w32 (* ,a ,b)))
(defmacro i64.add (a b) `(w64 (+ ,a ,b)))
(defmacro i64.sub (a b) `(w64 (- ,a ,b)))
(defmacro i64.mul (a b) `(w64 (* ,a ,b)))

(defmacro i32.shl (a b) `(w32 (ash (u32 ,a) (logand ,b 31))))
(defmacro i32.shr_s (a b) `(ash ,a (- (logand ,b 31))))
(defmacro i32.shr_u (a b) `(w32 (ash (u32 ,a) (- (logand ,b 31)))))
(defmacro i64.shl (a b) `(w64 (ash (u64 ,a) (logand ,b 63))))
(defmacro i64.shr_s (a b) `(ash ,a (- (logand ,b 63))))
(defmacro i64.shr_u (a b) `(w64 (ash (u64 ,a) (- (logand ,b 63)))))

;;; 回転とビット幅 bits の除算はマクロで生成する (一度だけ展開されるので関数で十分)。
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

(defmacro i32.clz (a) `(- 32 (integer-length (u32 ,a))))
(defmacro i64.clz (a) `(- 64 (integer-length (u64 ,a))))
(defmacro i32.ctz (a) `(let ((u (u32 ,a))) (if (zerop u) 32 (1- (integer-length (logand u (- u)))))))
(defmacro i64.ctz (a) `(let ((u (u64 ,a))) (if (zerop u) 64 (1- (integer-length (logand u (- u)))))))
(defmacro i32.popcnt (a) `(logcount (u32 ,a)))
(defmacro i64.popcnt (a) `(logcount (u64 ,a)))

;;; ---- 実効アドレスとメモリアクセス ----
;;; ea = u32(addr) + offset。範囲チェックはしない (隔離はまだしていない)。
(defmacro ea (addr off) (if (zerop off) `(u32 ,addr) `(+ (u32 ,addr) ,off)))

;;; ---- float (カーネルではわずかしか使わない。NaN などの厳密な意味論は未対応) ----
(defmacro f32<-bits (x) `(sb-kernel:make-single-float (w32 ,x)))
(defmacro f64<-bits (x) `(sb-kernel:make-double-float (ash ,x -32) (ldb (byte 32 0) ,x)))
(defmacro bits<-f32 (x) `(sb-kernel:single-float-bits ,x))
(defmacro bits<-f64 (x) `(w64 (logior (ash (sb-kernel:double-float-high-bits ,x) 32)
                                      (sb-kernel:double-float-low-bits ,x))))

;;; ---- バルクメモリ ----
;;; 短いものはその場のループ、長いものは libc の memset / memmove (重なりを正しく扱う) に任せる。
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
  (let ((d (u32 d)) (n (u32 n)) (v (ldb (byte 8 0) v)))
    (if (< n +bulk-threshold+)
        (dotimes (i n) (setf (sb-sys:sap-ref-8 **mem** (+ d i)) v))
        (%memset (sb-sys:sap+ **mem** d) v n))))
(defun memory-copy (d s n)
  (declare (type i32 d s n) (optimize speed (safety 0)))
  (let ((d (u32 d)) (s (u32 s)) (n (u32 n)))
    (cond ((>= n +bulk-threshold+)
           (%memmove (sb-sys:sap+ **mem** d) (sb-sys:sap+ **mem** s) n))
          ((<= d s)
           (dotimes (i n) (setf (sb-sys:sap-ref-8 **mem** (+ d i)) (sb-sys:sap-ref-8 **mem** (+ s i)))))
          (t
           (loop for i from (1- n) downto 0
                 do (setf (sb-sys:sap-ref-8 **mem** (+ d i)) (sb-sys:sap-ref-8 **mem** (+ s i))))))))

(sb-ext:defglobal **mem-pages** 0)
(declaim (type fixnum **mem-pages**))
(sb-ext:defglobal **max-pages** 0)
(declaim (type fixnum **max-pages**))
(defun memory-grow (delta)
  (declare (type i32 delta))
  ;; メモリは最大サイズ分を予約済みなので、ページ数を進めるだけ。上限を超えたら -1。
  (let ((old **mem-pages**))
    (if (or (minusp delta) (> (+ old delta) **max-pages**))
        -1
        (progn (setf **mem-pages** (+ old delta)) old))))

;;; ---- import (ホスト関数) ----
;;; 翻訳器は import 関数 i を (host-call i args...) にする。中身は後でホスト側が登録する。
(sb-ext:defglobal **imports** (make-array 128 :initial-element nil))
(declaim (type simple-vector **imports**))
(defmacro host-call (i &rest args)
  `(funcall (the function (svref **imports** ,i)) ,@args))
