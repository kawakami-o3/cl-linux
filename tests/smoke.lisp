;;;; 起動前の健全性確認。カーネルの snprintf と sort を直接呼ぶ。
;;;; sbcl --load scripts/load.lisp --load tests/smoke.lisp
(in-package :cl-linux)

(defparameter *wasm* (default-wasm))
(defparameter *cache-dir* (default-cache))
(instantiate *wasm* *cache-dir*)

(defun fn (name)
  (let ((i (block nil (maphash (lambda (k v) (when (string= v name) (return k))) *names*))))
    (fdefinition (func-name i))))

(defun cstr (a) (let ((n (loop for k from 0 until (zerop (m8 (+ a k))) finally (return k)))) (mem-string a n)))

(let* ((base (* 200 1024 1024)))
  ;; スタックポインタ (global 0) を空き領域に置く
  (setf (aref cl-linux.kernel::**globals** 0) (+ base (* 8 1024 1024)))
  (mem-put (+ base 4096) (sb-ext:string-to-octets (format nil "n=%d s=%s x=%lx u=%u~c" (code-char 0))))
  (mem-put (+ base 8192) (sb-ext:string-to-octets (format nil "hello~c" (code-char 0))))
  ;; 可変長引数: int (4) / 8 に揃えた char* / long / unsigned int
  (let ((va (+ base 12288)))
    (setf (m32 va) (ldb (byte 32 0) -42)
          (m64 (+ va 8)) (+ base 8192)
          (m64 (+ va 16)) #xdeadbeef12
          (m32 (+ va 24)) 4000000000))
  (let ((n (funcall (fn "snprintf") base 256 (+ base 4096) (+ base 12288))))
    (format t "~&snprintf -> ~d ~s~%" n (cstr base)))
  ;; sort: int 配列を、テーブル経由の比較関数で並べる
  (let* ((arr (+ base 16384))
         (vals '(5 3 9 1 7 2 8)))
    (loop for v in vals for i from 0 do (setf (m32 (+ arr (* 4 i))) v))
    ;; gid_cmp (テーブル位置 605) は u32 を比べる。sort(base, num, size, cmp)
    (funcall (fn "sort") arr (length vals) 4 605)
    (format t "~&sort -> ~a~%" (loop for i below (length vals) collect (m32 (+ arr (* 4 i)))))))
