;;;; Measures compile time of the generated code.
;;;; sbcl --load scripts/load.lisp --load bench/bench-compile.lisp
(in-package :cl-linux)

(defparameter *wasm* (default-wasm))
(defvar *m* (read-module *wasm*))

(defun now () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun form-size (x) (if (consp x) (+ 1 (form-size (car x)) (form-size (cdr x))) 0))

;;; Whether to disable constraint propagation (CL_LINUX_CP=1 keeps it enabled)
(defparameter *cp* (equal (sb-ext:posix-getenv "CL_LINUX_CP") "1"))

(defun compile-one (f)
  "Translate and compile f, and return (seconds wasm-bytes form-size variable-count)."
  (let* ((form (translate-function *m* f))
         (t0 (now)))
    (let ((*error-output* (make-broadcast-stream)) (sb-c::*constraint-propagate* *cp*))
      (handler-bind ((warning #'muffle-warning))
        (funcall (compile nil `(lambda () ,form)))))
    (list (- (now) t0)
          (- (func-body-end f) (func-body-start f))
          (form-size form)
          0)))

(defun report (label rows)
  (let ((total (reduce #'+ rows :key #'first))
        (bytes (reduce #'+ rows :key #'second)))
    (format t "~&~a: ~d funcs, ~,2fs total, ~d wasm bytes, ~,1f µs/byte~%"
            label (length rows) total bytes (* 1d6 (/ total (max 1 bytes))))))

(let* ((funcs (sort (copy-seq (module-funcs *m*)) #'>
                    :key (lambda (f) (- (func-body-end f) (func-body-start f)))))
       (all-bytes (reduce #'+ funcs :key (lambda (f) (- (func-body-end f) (func-body-start f))))))
  (format t "~&total code bytes: ~d, constraint propagation ~a~%" all-bytes *cp*)
  ;; A random sample (with a fixed random seed). Huge functions are measured separately.
  (let* ((*random-state* (sb-ext:seed-random-state 42))
         (sample (loop repeat 300 collect (aref funcs (random (length funcs)))))
         (rows (mapcar #'compile-one sample))
         (sec (reduce #'+ rows :key #'first))
         (bytes (reduce #'+ rows :key #'second)))
    (report "random 300" rows)
    (format t "~&extrapolated by count: ~,1f min; by bytes (x ~,1f): ~,1f min~%"
            (/ (* sec (/ (length funcs) 300)) 60)
            (/ all-bytes bytes)
            (/ (* sec (/ all-bytes bytes)) 60))
    (finish-output)))
