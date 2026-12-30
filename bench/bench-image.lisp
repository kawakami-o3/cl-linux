;;;; Same measurements as go-linux's BenchmarkMachineOnAnImage and BenchmarkBootWithMountAndNetwork. image: a machine on a
;;;; container's image (BENCH_IMAGE, a file that cl-linux save made), from new-machine to the result of its first `true` and its
;;;; close, and one exec of `true` on a running machine. mount and network: the same start on the base system, with a mounted
;;;; host directory, or with a network that permits anything; no other host is contacted.
;;;; Averages and medians of BENCH_N rounds (default 10; 20 times as many execs), after a first one that is not counted.
;;;; BENCH_IMAGE=alpine.img sbcl --core kernel.core --non-interactive --load bench/bench-image.lisp
(in-package :cl-linux)

(defun measure (name rounds fn)
  (funcall fn)
  (let ((times (loop repeat rounds
                     collect (let ((t0 (get-internal-real-time)))
                               (funcall fn)
                               (/ (* 1000d0 (- (get-internal-real-time) t0)) internal-time-units-per-second)))))
    (format t "~&~12a ~8,2f ms (median ~,2f, ~d rounds)~%" name (/ (reduce #'+ times) rounds)
            (nth (floor rounds 2) (sort (copy-list times) #'<)) rounds)
    (finish-output)))

(defun run-true (m)
  (unless (zerop (exec-result-exit-code (machine-exec m '("true")))) (error "true failed")))

(let ((rounds (parse-integer (or (sb-ext:posix-getenv "BENCH_N") "10"))) (image (sb-ext:posix-getenv "BENCH_IMAGE")))
  (flet ((start (name &rest options)
           (measure name rounds (lambda () (let ((m (apply #'new-machine options)))
                                         (unwind-protect (run-true m) (machine-close m)))))))
    (start "boot")
    (when image
      (start "image boot" :image image)
      (with-machine (m :image image) (measure "image exec" (* 20 rounds) (lambda () (run-true m)))))
    (let ((dir (open-host-dir (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))))
      (unwind-protect (start "mount" :mounts (list (make-mount :path "/mnt/host" :fs dir)))
        (host-dir-close dir)))
    (start "network" :network t)))
