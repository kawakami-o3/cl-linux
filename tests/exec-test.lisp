;;;; Integration test: start the kernel in the background and run programs in the guest. Same checks as
;;;; go-linux's internal/kernel/session_test.go and TestImageBootsWithItsDefaultUser. There is one kernel per
;;;; process, so it is restarted for each group of cases:
;;;;   EXEC_TEST=base  (the base system: go-linux's TestProgramsRunOnPipesInTheBaseSystem)
;;;;   EXEC_TEST=image BOOT_DISKS=alpine.erofs  (go-linux's TestDistroImageBootsAndRunsPrograms)
;;;; sbcl --core kernel.core --non-interactive --load tests/exec-test.lisp
(in-package :cl-linux)

(defvar *fails* 0)
(defun expect (name got want)
  (if (equalp got want)
      (format t "~&ok   ~a~%" name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want)))
  (finish-output))

(defparameter *wasm* (default-wasm))
(defparameter *cache-dir* (default-cache))
(defun next-kernel ()
  (use-new-state)
  (let ((spec (sb-ext:posix-getenv "BOOT_DISKS")))
    (when (and spec (plusp (length spec))) (attach-disks spec)))
  (instantiate *wasm* *cache-dir*))
(next-kernel)
;; Console output goes to a file (kept apart from the test output)
(setf *console* (open (format nil "~a/exec-test-console.log" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
                      :direction :output :if-exists :supersede))
(start-machine)

(defmacro timed (name &body body)
  `(let ((t0 (now-seconds)))
     (multiple-value-prog1 (progn ,@body)
       (format t "~&     (~a: ~,2fs)~%" ,name (- (now-seconds) t0)))))

(let ((which (or (sb-ext:posix-getenv "EXEC_TEST") "base")))
  (handler-case
      (cond
        ((string= which "base")
         ;; TestProgramsRunOnPipesInTheBaseSystem
         (multiple-value-bind (o e st) (timed "first exec (includes boot)" (exec '("sh" "-c" "echo out; echo err >&2; exit 3")))
           (expect "stdout, stderr and exit 3" (list o e st) (list (format nil "out~%") (format nil "err~%") '(:signaled nil :code 3))))
         (multiple-value-bind (o e st) (timed "sha256sum" (exec '("sha256sum") :stdin "hello"))
           (declare (ignore e))
           (expect "sha256sum of stdin" (list o (getf st :code))
                   (list (format nil "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824  -~%") 0)))
         (expect "env and cwd" (exec '("sh" "-c" "echo $GREETING in $PWD") :env '("GREETING=hi") :dir "/tmp") (format nil "hi in /tmp~%"))
         (multiple-value-bind (o e st) (exec '("sh" "-c" "kill -TERM $$"))
           (declare (ignore o e))
           (expect "killed by SIGTERM" st '(:signaled t :code 15)))
         ;; TestLargeStreamsPassBothWays
         (let ((input (with-output-to-string (s) (dotimes (i 65536) (write-string "0123456789abcdef" s)))))
           (multiple-value-bind (o e st) (timed "1MiB through cat" (exec '("cat") :stdin input))
             (declare (ignore e))
             (expect "1MiB through cat" (list (length o) (string= o input) (getf st :code)) (list (length input) t 0)))))
        ((string= which "image")
         ;; TestDistroImageBootsAndRunsPrograms
         (multiple-value-bind (o e st) (timed "first exec (includes boot)"
                                         (exec '("sh" "-c" "cat /etc/alpine-release; id -un; touch /root-is-writable 2>&1; mount | grep -c ' / type overlay'") :user "root"))
           (declare (ignore e))
           (let ((lines (with-input-from-string (s (string-trim '(#\Newline) o)) (loop for l = (read-line s nil) while l collect l))))
             (expect "alpine release, root, overlay root" (list (getf st :code) (length lines) (and (first lines) (eql 0 (search "3." (first lines)))) (second lines) (third lines))
                     '(0 3 t "root" "1"))))
         (expect "default user" (exec '("id" "-un")) (format nil "user~%"))
         ;; TestImageBootsWithItsDefaultUser
         (expect "default user and distribution" (exec '("sh" "-c" "id -un; . /etc/os-release; echo $ID")) (format nil "user~%alpine~%"))
         (expect "write to the root file system as root"
                 (multiple-value-list (exec '("sh" "-c" "echo changed > /etc/go-linux-test && cat /etc/go-linux-test") :user "root"))
                 (list (format nil "changed~%") "" '(:signaled nil :code 0)))))
    (error (e) (incf *fails*) (format t "~&FAIL ~a~%" e)))
  ;; Raised in the implementation review
  (handler-case
      (progn
        (expect "a program that exits without reading its stdin"
                (third (multiple-value-list (exec '("true") :stdin (make-string (* 1024 1024) :initial-element #\x))))
                '(:signaled nil :code 0))
        (expect "run-timeout ends a program that does not exit"
                (handler-case (progn (exec '("sleep" "30") :run-timeout 1) :ran) (session-error (e) (session-error-kind e)))
                :timeout)
        (expect "the machine still runs programs after a timeout" (exec '("echo" "still")) (format nil "still~%")))
    (error (e) (incf *fails*) (format t "~&FAIL ~a~%" e)))
  ;; After stopping, exec fails without waiting
  (stop-machine)
  (expect "exec after the machine stopped fails"
          (handler-case (progn (exec '("true") :timeout 5) :ran) (error () :failed)) :failed)
  ;; Another machine can be started in the same process (go-linux restarts for each test)
  (handler-case
      (progn
        (next-kernel)
        (setf *console* (make-broadcast-stream))
        (start-machine)
        (expect "a second machine in the same process" (exec '("echo" "again")) (format nil "again~%"))
        (stop-machine))
    (error (e) (incf *fails*) (format t "~&FAIL second machine: ~a~%" e))))

(format t "~&~d failure(s)~%" *fails*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
