;;;; Same measurement as go-linux's BenchmarkHostProgram: what a host program costs a machine. boot is a machine
;;;; with one, from new-machine to the result of its first run and its close; run is one exec of a program that
;;;; returns at once; the others are one exec of a program that makes requests to the guest's kernel: stat 1000 of
;;;; them, file 16 MiB written to a file of the guest in 64 KiB pieces, and the same to its standard output, which is
;;;; a pipe another guest program reads (pipe) or /dev/null (null). Each is run PROGRAM_BENCH_N times (default 5) after one warm-up run.
;;;; sbcl --core kernel.core --non-interactive --load bench/bench-program.lisp
(in-package :cl-linux)

(defun bench-write (to)
  (let ((piece (make-array (* 64 1024) :element-type '(unsigned-byte 8))))
    (loop repeat (/ (* 16 1024 1024) (length piece)) do (guest-file-write to piece))))

(defparameter *works*
  (list (cons "run" (lambda (p) (declare (ignore p))))
        (cons "stat" (lambda (p) (loop repeat 1000 do (process-stat p "/etc/passwd"))))
        (cons "file" (lambda (p)
                       (let ((f (process-open-file p "/tmp/written" (logior +o-wronly+ +o-create+ +o-trunc+) #o644)))
                         (bench-write f)
                         (guest-file-close f))))
        (cons "stdout" (lambda (p) (bench-write (process-stdout p))))))

(defparameter *programs*
  (list (make-program :path "/usr/bin/hosted"
                      :run (lambda (p) (funcall (cdr (assoc (second (process-args p)) *works* :test #'string=)) p) 0))))

(defun bench-exec (m args)
  (let ((r (machine-exec m args :timeout 600)))
    (unless (zerop (exec-result-exit-code r))
      (error "~a: exit code ~d: ~a" args (exec-result-exit-code r) (exec-result-stderr r)))))

(defun report (name times)
  (format t "~&host program ~a: ~,2f ms/op (~d runs:~{ ~,2f~} ms)~%"
          name (* 1000 (/ (reduce #'+ times) (length times))) (length times) (mapcar (lambda (x) (* 1000 x)) times))
  (finish-output))

(defun timed (fn) (let ((t0 (now-seconds))) (funcall fn) (- (now-seconds) t0)))

(let ((n (parse-integer (or (sb-ext:posix-getenv "PROGRAM_BENCH_N") "5"))))
  (flet ((boot-once ()
           (let ((m (new-machine :programs *programs*)))
             (unwind-protect (bench-exec m '("hosted" "run")) (machine-close m)))))
    (boot-once)
    (report "boot" (loop repeat n collect (timed #'boot-once))))
  (let ((m (new-machine :programs *programs*)))
    (unwind-protect
         (loop for (name . script) in '(("run" . "hosted run") ("stat" . "hosted stat") ("file" . "hosted file")
                                        ("pipe" . "hosted stdout | cat > /dev/null") ("null" . "hosted stdout > /dev/null"))
               do (let ((args (if (find-if (lambda (c) (find c "|>")) script)
                                  (list "sh" "-c" script)
                                  (uiop:split-string script))))
                    (bench-exec m args)
                    (report name (loop repeat n collect (timed (lambda () (bench-exec m args)))))))
      (machine-close m))))
(finish-output)
(sb-ext:exit :code 0 :abort t)
