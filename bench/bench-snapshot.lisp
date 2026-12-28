;;;; What a snapshot costs and saves (go-linux's BenchmarkSnapshot and BenchmarkRestoreToFirstExec): the time from starting a
;;;; machine, or restoring one, until its first `true` has ended; that of machine-snapshot; and those of writing a snapshot to a
;;;; file ($TMPDIR) and reading it. Medians of BENCH_N rounds (default 5), after a first one that is not counted. BENCH_JIT is none
;;;; (default), t or direct.
;;;; sbcl --core kernel.core --non-interactive --load bench/bench-snapshot.lisp
(in-package :cl-linux)

(defun median (times) (nth (floor (length times) 2) (sort (copy-list times) #'<)))

(let* ((rounds (1+ (parse-integer (or (sb-ext:posix-getenv "BENCH_N") "5"))))
       (jit (cdr (assoc (or (sb-ext:posix-getenv "BENCH_JIT") "none") '(("none") ("t" . t) ("direct" . :direct)) :test #'string=)))
       (file (format nil "~a/bench-~d.snapshot" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")) (sb-posix:getpid)))
       (times (make-hash-table :test 'equal)) (size 0))
  (flet ((timed (what fn)
           (let ((t0 (get-internal-real-time)))
             (multiple-value-prog1 (funcall fn)
               (push (/ (- (get-internal-real-time) t0) (/ internal-time-units-per-second 1000.0)) (gethash what times)))))
         (first-exec (m) (machine-exec m '("true")) m))
    (unwind-protect
         (dotimes (i rounds)
           (let* ((m (timed "boot to the first exec" (lambda () (first-exec (new-machine :jit jit)))))
                  (s (unwind-protect (timed "snapshot" (lambda () (machine-snapshot m :timeout 60))) (machine-close m))))
             (setf size (timed "write the file" (lambda () (write-snapshot s file :if-exists :supersede))))
             (snapshot-close s))
           (closing (s (timed "read the file" (lambda () (read-snapshot file))) snapshot-close)
             (machine-close (timed "restore to the first exec" (lambda () (first-exec (restore-machine s :jit jit)))))))
      (ignore-errors (delete-file file))))
  (loop for what in '("boot to the first exec" "restore to the first exec" "snapshot" "write the file" "read the file")
        do (format t "~26a ~7,1f ms~%" what (median (butlast (gethash what times)))))
  (format t "~26a ~7,1f MB~%" "the file's size" (/ size 1e6)))
