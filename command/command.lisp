;;;; The command: programs of a guest, the guest's console, and which function does what.
(in-package :cl-linux/command)

(defun machine-options (options)
  (list :image (getf options :image) :memory-bytes (* 1024 1024 (getf options :memory 0)) :network (network options)))

(defun console (argv)
  (multiple-value-bind (options rest) (read-options argv '(:image :memory :timeout :allow :allow-private))
    (when rest (usage))
    (let* ((machine (machine-options options))
           (why (progn (check-kernel :guest-end nil) (compile-first) (apply #'run-console :timeout (getf options :timeout) machine))))
      (case (first why) ((:panic :error) 1) (:timeout 124) (t 0)))))

(defun program (argv)
  (multiple-value-bind (options program) (read-options argv '(:image :memory :user :timeout :allow :allow-private :terminal))
    ;; A program run by hand has no time limit: it ends when its user ends it
    (when (or (null program) (and (getf options :terminal) (getf options :timeout))) (usage))
    (let ((user (getf options :user)) (machine (machine-options options)))
      (check-kernel :guest-end (container-image-p (getf options :image)))
      (compile-first)
      (with-machine (m :image (getf machine :image) :memory-bytes (getf machine :memory-bytes) :network (getf machine :network) :user user)
        (if (getf options :terminal)
            (machine-shell m :program program :user user :terminal t)
            (let ((r (machine-exec m program :timeout (getf options :timeout))))
              (write-string (exec-result-stdout r))
              (write-string (exec-result-stderr r) *error-output*)
              (finish-output) (finish-output *error-output*)
              (if (plusp (exec-result-signal r))
                  (+ 128 (exec-result-signal r))
                  (exec-result-exit-code r))))))))

(defun end-at-signals ()
  "Have Ctrl-C and SIGTERM end this process as SBCL's own SIGTERM does, which leaves what runs in order, but with 128 and the signal's number.
   Call this in the thread that runs the command."
  (dolist (number (list sb-unix:sigint sb-unix:sigterm))
    (let ((code (+ 128 number)) (here sb-thread:*current-thread*))
      (sb-sys:enable-interrupt number (lambda (&rest what)
                                        (declare (ignore what))
                                        ;; The system may give the signal to any thread. One that runs the kernel, and ended the process
                                        ;; itself, would wait for ever for others that wait for it
                                        (if (eq here sb-thread:*current-thread*)
                                            (sb-ext:exit :code code)
                                            (sb-thread:interrupt-thread here (lambda () (sb-ext:exit :code code)))))))))

(defun run (argv)
  "Do what argv says: the exit code, and whether this process is to end with it at once, as threads may be left that do not end."
  (let ((image-command (cdr (assoc (first argv) '(("run" . run-image) ("pull" . pull) ("images" . images) ("rmi" . rmi) ("save" . save) ("fetch" . fetch))
                                   :test #'equal))))
    (cond ((eq image-command 'run-image) (values (catch 'leave (run-image (rest argv))) t))
          (image-command (values (call-with-signals (lambda () (funcall image-command (rest argv)))) t))
          ((equal (first argv) "bundle") (values (catch 'leave (failing-with 1 (lambda () (bundle (rest argv))))) t))
          (t (end-at-signals)
             (catch 'leave
               (handler-case (if (equal (first argv) "console") (console (rest argv)) (program argv))
                 ;; Any error, not only a linux-error: a kernel that is not there is one of files
                 (error (e) (complain e) 1)))))))

(defun main (&rest argv)
  (multiple-value-bind (code at-once) (run argv)
    (uiop:quit code (not at-once))))
