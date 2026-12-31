;;;; Compares generated code quality and execution speed with and without constraint propagation.
;;;; sbcl --load scripts/load.lisp --load bench/bench-runtime.lisp
(require :sb-posix)
(in-package :cl-linux)

(defparameter *wasm* (default-wasm))
(setf *m* (read-module *wasm*))
(setf *names* (function-names *m*))
(defun find-fn (name) (loop for k being the hash-keys of *names* using (hash-value v) when (string= v name) return k))
(defun fn-struct (name) (aref (module-funcs *m*) (- (find-fn name) (module-num-imported-funcs *m*))))

(defun compile-fn (name cp)
  "Translate and compile function name, and return the function object (defined under another name)."
  (let ((form (translate-function *m* (fn-struct name))))
    (let ((*error-output* (make-broadcast-stream)) (sb-c::*constraint-propagate* cp))
      (handler-bind ((warning #'muffle-warning))
        (compile nil `(lambda ,@(cddr form)))))))

(defun disasm-stats (fun)
  (let ((text (with-output-to-string (s) (let ((*standard-output* s)) (disassemble fun)))))
    (flet ((count-of (needle) (loop with start = 0 for p = (search needle text :start2 start)
                                    while p count t do (setf start (1+ p)))))
      (list :lines (count #\Newline text)
            :generic (count-of "GENERIC-")
            :alloc (count-of "ALLOC-TRAMP")))))

(use-new-state)
(let ((sap (sb-posix:mmap nil (* 64 1024 1024) (logior sb-posix:prot-read sb-posix:prot-write)
                          (logior sb-posix:map-private sb-posix:map-anon) -1 0)))
  (setf cl-linux.kernel::**mem** sap))

;; Two 1MB strings (differing only at the end)
(defconstant +n+ (* 1024 1024))
(dotimes (i +n+)
  (setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (+ #x100000 i)) (+ 97 (mod i 26))
        (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (+ #x300000 i)) (+ 97 (mod i 26))))
(setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (+ #x100000 +n+)) 0
      (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (+ #x300000 +n+)) 0
      (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (+ #x300000 (1- +n+))) 0)

(defun bench (label thunk reps)
  (funcall thunk)
  (let ((b0 (sb-ext:get-bytes-consed)) (t0 (get-internal-real-time)) r)
    (dotimes (i reps) (setf r (funcall thunk)))
    (let ((sec (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1d0)))
      (format t "  ~a: result ~a, ~,2f ns/byte, ~d bytes consed/call~%" label r
              (/ (* 1d9 sec) (* reps +n+)) (round (- (sb-ext:get-bytes-consed) b0) reps)))))

(dolist (cp '(t nil))
  (format t "~&constraint propagation ~a~%" cp)
  (format t "  shrink_node disassembly: ~s~%" (disasm-stats (compile-fn "shrink_node" cp)))
  (let ((strlen (compile-fn "strlen" cp)) (memcmp (compile-fn "memcmp" cp)))
    (format t "  strlen disassembly: ~s~%" (disasm-stats strlen))
    (format t "  memcmp disassembly: ~s~%" (disasm-stats memcmp))
    (bench "strlen 1MB" (lambda () (funcall strlen #x100000)) 50)
    (bench "memcmp 1MB" (lambda () (funcall memcmp #x100000 #x300000 +n+)) 50)))
