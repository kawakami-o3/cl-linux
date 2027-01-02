;;;; Sanity checks before booting. Calls the kernel's snprintf and sort directly.
;;;; sbcl --load scripts/load.lisp --load tests/smoke.lisp
(in-package :cl-linux)

(defparameter *wasm* (default-wasm))
(defparameter *cache-dir* (default-cache))
(use-new-state)
(instantiate *wasm* *cache-dir*)

(defvar *fails* 0)
(defun expect (name got want)
  (if (equalp got want)
      (format t "~&ok   ~a~%" name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want))))

(defun fn (name)
  (let ((i (block nil (maphash (lambda (k v) (when (string= v name) (return k))) *names*))))
    (fdefinition (func-name i))))

(defun cstr (a) (let ((n (loop for k from 0 until (zerop (m8 (+ a k))) finally (return k)))) (mem-string a n)))

(let* ((base (* 200 1024 1024)))
  ;; Put the stack pointer (global 0) in free space
  (setf (cl-linux.kernel::global-at 0) (+ base (* 8 1024 1024)))
  (mem-put (+ base 4096) (sb-ext:string-to-octets (format nil "n=%d s=%s x=%lx u=%u~c" (code-char 0))))
  (mem-put (+ base 8192) (sb-ext:string-to-octets (format nil "hello~c" (code-char 0))))
  ;; Variadic arguments: int (4) / char* aligned to 8 / long / unsigned int
  (let ((va (+ base 12288)))
    (setf (m32 va) (ldb (byte 32 0) -42)
          (m64 (+ va 8)) (+ base 8192)
          (m64 (+ va 16)) #xdeadbeef12
          (m32 (+ va 24)) 4000000000))
  (let ((n (funcall (fn "snprintf") base 256 (+ base 4096) (+ base 12288))))
    (expect "snprintf" (list n (cstr base)) '(39 "n=-42 s=hello x=deadbeef12 u=4000000000")))
  ;; sort: sort an int array with a comparison function called through the table
  (let* ((arr (+ base 16384))
         (vals '(5 3 9 1 7 2 8)))
    (loop for v in vals for i from 0 do (setf (m32 (+ arr (* 4 i))) v))
    ;; gid_cmp compares u32 values, and is called by its place in the table. sort(base, num, size, cmp)
    (funcall (fn "sort") arr (length vals) 4 (first (gethash (kernel-function-index "gid_cmp") *table-slots*)))
    (expect "sort" (loop for i below (length vals) collect (m32 (+ arr (* 4 i)))) '(1 2 3 5 7 8 9))))

(format t "~&~d failure(s)~%" *fails*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
