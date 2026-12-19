;;;; Same measurement as go-linux's BenchmarkExec: run `true` repeatedly on a started machine (the BOOT_DISKS
;;;; image). The average over EXEC_BENCH_N runs (default 200). Like go-linux's BenchmarkBootToFirstExec, it
;;;; also reports the average of EXEC_BENCH_BOOTS rounds (default 10) of booting, getting the result of the
;;;; first true, and stopping.
;;;; sbcl --core kernel.core --non-interactive --load bench/bench-exec.lisp
(in-package :cl-linux)
(let ((spec (sb-ext:posix-getenv "BOOT_DISKS")))
  (when (and spec (plusp (length spec))) (attach-disks spec)))
(instantiate (default-wasm) (default-cache))
(setf *console* (make-broadcast-stream))
;; BootToFirstExec: boot -> first true -> stop, averaged over EXEC_BENCH_BOOTS rounds (default 10) (go-linux's
;; New..Close)
(let ((boots (parse-integer (or (sb-ext:posix-getenv "EXEC_BENCH_BOOTS") "10"))) (t0 (now-seconds)))
  (dotimes (i boots)
    (unless (zerop i)
      (instantiate (default-wasm) (default-cache))
      (setf *console* (make-broadcast-stream)))
    (start-machine)
    (exec '("true"))
    (stop-machine))
  (format t "~&boot to first exec: ~,1f ms/op (~d boots)~%" (/ (* 1000 (- (now-seconds) t0)) boots) boots))
(instantiate (default-wasm) (default-cache))
(setf *console* (make-broadcast-stream))
(start-machine)
(exec '("true"))
(let* ((n (parse-integer (or (sb-ext:posix-getenv "EXEC_BENCH_N") "200")))
       (t0 (now-seconds)) (th0 *threads-created*))
  (dotimes (i n) (exec '("true")))
  (format t "~&exec true: ~,3f ms/op (~d runs, ~d kernel threads created)~%"
          (/ (* 1000 (- (now-seconds) t0)) n) n (- *threads-created* th0)))
(finish-output)
(sb-ext:exit :code 0 :abort t)
