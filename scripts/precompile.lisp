;;;; Compile large functions into the cache ahead of time (split across multiple processes).
;;;; PRECOMPILE_WORKER=k PRECOMPILE_WORKERS=n PRECOMPILE_MIN_BYTES=b
;;;;   sbcl --load scripts/load.lisp --load scripts/precompile.lisp
(in-package :cl-linux)

(defun env-int (name default)
  (let ((s (sb-ext:posix-getenv name))) (if s (parse-integer s) default)))

(setf *m* (read-module (default-wasm))
      *names* (function-names *m*)
      *cache* (default-cache))
(ensure-directories-exist *cache*)

(let* ((k (env-int "PRECOMPILE_WORKER" 0))
       (n (env-int "PRECOMPILE_WORKERS" 1))
       (min-bytes (env-int "PRECOMPILE_MIN_BYTES" 0))
       (skip (sb-ext:posix-getenv "PRECOMPILE_SKIP"))
       ;; PRECOMPILE_LIST: a file with one function index per line. If given, only those are compiled
       (only (let ((p (sb-ext:posix-getenv "PRECOMPILE_LIST")))
               (when p (with-open-file (s p) (loop for l = (read-line s nil) while l collect (parse-integer l))))))
       (funcs (sort (remove-if (lambda (f) (or (< (- (func-body-end f) (func-body-start f)) min-bytes)
                                               (and only (not (member (func-index f) only)))
                                               (equal (fname-of (func-index f)) skip)))
                               (coerce (module-funcs *m*) 'list))
                    #'> :key (lambda (f) (- (func-body-end f) (func-body-start f)))))
       (*random-state* (make-random-state t)))
  (loop for f in funcs for j from 0
        when (= (mod j n) k)
          do (let ((i (func-index f)))
               (unless (probe-file (format nil "~aF~d.fasl" *cache* i))
                 (let ((sec (compile-to-cache i)))
                   (format t "~&~a ~d bytes ~,1fs~%" (fname-of i) (- (func-body-end f) (func-body-start f)) sec)
                   (finish-output))))))
