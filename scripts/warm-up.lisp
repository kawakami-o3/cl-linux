;;;; Run machines with four processors, so that the functions these call are compiled and in the cache (ci-setup.sh). Exit code 1 unless the
;;;; last machine has all four. UNKERNEL_WASM has to name the kernel for several.
(in-package :cl-linux)

(setf *processors* 4)
(loop for last in '(nil nil t)
      do (let ((there (with-machine (m)
                        (machine-run m '("sh" "-c" "for i in 1 2 3 4 5 6 7 8; do (seq 20000 | sort -n | tail -1; ps) > /dev/null & done; wait; nproc") :output :string))))
           (format t "~&processors: ~a~%" there)
           (when (and last (/= 4 (parse-integer there :junk-allowed t))) (sb-ext:exit :code 1 :abort t))))
