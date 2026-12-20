;;;; Same measurement as go-linux's BenchmarkMountedFile: the guest reads and writes one 64 MiB file of a mounted
;;;; host directory, 1 MiB at a time. The read is of a file the guest has no pages of (drop_caches first). Each is
;;;; run MOUNT_BENCH_N times (default 3) after one warm-up run, and the average is reported.
;;;; sbcl --core kernel.core --non-interactive --load bench/bench-mount.lisp
(in-package :cl-linux)

(defconstant +transfer-bytes+ (* 64 1024 1024))

(defun bench-run (m script)
  (let ((r (machine-exec m (list "sh" "-c" script) :timeout 600)))
    (unless (zerop (exec-result-exit-code r))
      (error "~a: exit code ~d: ~a" script (exec-result-exit-code r) (exec-result-stderr r)))))

(let* ((root (format nil "~a/bench-mount-~d" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp"))
                     (sb-posix:getpid)))
       (n (parse-integer (or (sb-ext:posix-getenv "MOUNT_BENCH_N") "3"))))
  (ensure-directories-exist (concatenate 'string root "/"))
  (with-open-file (out (concatenate 'string root "/in") :direction :output :element-type '(unsigned-byte 8)
                                                         :if-exists :supersede)
    (write-sequence (make-array +transfer-bytes+ :element-type '(unsigned-byte 8) :initial-element 0) out))
  (let* ((dir (open-host-dir root))
         (m (new-machine :mounts (list (make-mount :path "/mnt/host" :fs dir)))))
    (unwind-protect
         (flet ((measure (name script)
                  (bench-run m script)    ; warm-up: the kernel's functions for it are compiled
                  (let ((times (loop repeat n
                                     collect (let ((t0 (now-seconds))) (bench-run m script) (- (now-seconds) t0)))))
                    (let ((s (/ (reduce #'+ times) n)))
                      (format t "~&mounted file ~a: ~,1f ms/op, ~,1f MB/s (~d runs:~{ ~,0f~} ms)~%"
                              name (* 1000 s) (/ +transfer-bytes+ s 1d6) n (mapcar (lambda (x) (* 1000 x)) times))
                      (finish-output)))))
           (measure "read" "echo 3 > /proc/sys/vm/drop_caches; dd if=/mnt/host/in of=/dev/null bs=1M 2>/dev/null")
           (measure "write" "dd if=/dev/zero of=/mnt/host/out bs=1M count=64 2>/dev/null"))
      (machine-close m)
      (host-dir-close dir)
      (uiop:delete-directory-tree (pathname (concatenate 'string root "/")) :validate t))))
(finish-output)
(sb-ext:exit :code 0 :abort t)
