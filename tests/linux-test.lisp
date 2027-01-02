;;;; Tests of the public API: the same checks as go-linux's linux_test.go, cmd_errors_test.go, signal_test.go,
;;;; the parts of machine_errors_test.go and image_test.go on the base system, mount_test.go, program_test.go,
;;;; process_test.go, process_errors_test.go, fs_test.go, fs_links_test.go and oci/machine_test.go (of images, snapshots
;;;; and the network, what there is so far). Each test boots its own machine and closes it; those of "many" have several.
;;;;
;;;;   UNKERNEL_WASM=... GO_LINUX_GUEST_END=.../guest.linux-arm64 \
;;;;     sbcl --non-interactive --load scripts/load.lisp --load tests/linux-test.lisp
;;;;
;;;; LINUX_TEST picks tests by name (comma-separated, e.g. "exec,copy"); unset runs them all.
;;;; LINUX_TEST_JIT=direct runs the machines with :jit :direct (leave "jit" out then: it is about the other JIT).
;;;; TEST_CPUS gives the machines so many processors, with UNKERNEL_WASM naming unkernel's kernel for several.
;;;; LINUX_TEST_IMAGE names a distribution image (go-linux's testdata/alpine.erofs) for
;;;; TestImageBootsWithItsDefaultUser; unset skips it. The kernel's console goes to $TMPDIR/linux-test-console.log.
(in-package :cl-linux)

(let ((cpus (sb-ext:posix-getenv "TEST_CPUS"))) (when (plusp (length cpus)) (setf *processors* (parse-integer cpus))))

(defvar *fails* 0)
(defvar *checks* 0)
(defvar *skipped* 0 "Tests that cannot be run here")

(defun told (value)
  "value as text of one line, cut if it is long."
  (let ((text (let ((*print-length* 50) (*print-level* 5) (*print-pretty* nil)) (prin1-to-string value))))
    (with-output-to-string (out)
      (loop for c across text repeat 2000
            do (case c (#\Newline (write-string "\\n" out)) (#\Return (write-string "\\r" out)) (t (write-char c out))))
      (when (> (length text) 2000) (format out "... (~d characters)" (length text))))))

(defmacro check (name form)
  "Count whether form is true. Where it compares two values, a failure tells both: it may not come again soon."
  (let ((got (gensym "GOT")) (want (gensym "WANT"))
        (compared (and (consp form) (member (first form) '(string= equal equalp eql =)) (= (length form) 3))))
    `(let (,@(when compared (list got want)))
       (incf *checks*)
       (handler-case (if ,(if compared `(,(first form) (setf ,got ,(second form)) (setf ,want ,(third form))) form)
                         (format t "~&ok   ~a~%" ,name)
                         (progn (incf *fails*)
                                (format t "~&FAIL ~a~%" ,name)
                                ,@(when compared `((format t "~&FAIL   ~a~%FAIL   is not ~a~%" (told ,got) (told ,want))))))
         (error (e) (incf *fails*) (format t "~&FAIL ~a: ~a~%" ,name e)))
       (finish-output))))

(defmacro failure (form)
  "The condition form signals, or nil."
  `(handler-case (progn ,form nil) (error (e) e)))

(defun str (octets) (from-utf8 octets))
(defun nl (&rest lines) (format nil "~{~a~%~}" lines))

(defparameter *console-log*
  (open (format nil "~a/linux-test-console.log" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
        :direction :output :if-exists :supersede))

(defvar *network* nil "The network of the machines the tests start")
(defun boot-machine (&rest args &key (memory-bytes (* 128 1024 1024)) &allow-other-keys)
  ;; The caller's arguments first: with apply, the first occurrence of a keyword wins.
  (apply #'new-machine (append args (list :memory-bytes memory-bytes :console *console-log* :network *network*)
                               (when (equal (sb-posix:getenv "LINUX_TEST_JIT") "direct") '(:jit :direct)))))

(defmacro with-test-machine ((m &rest args) &body body)
  `(let ((,m (boot-machine ,@args)) (start (now-seconds)))
     (unwind-protect (progn ,@body)
       (note-processors ,m (- (now-seconds) start))
       (machine-close ,m))))

(defvar *fewer* '() "How many processors the machines had that had time enough, if not all: Linux goes on without one that does not start")
(defun note-processors (m seconds)
  (let ((there (length (ks-cpus (machine-state m)))))
    (when (and (> seconds 5) (< there *processors*) (null (ks-result (machine-state m)))) (push there *fewer*))))

(defun result-is (r stdout stderr code)
  "r is the result stdout, stderr and exit code code, with no signal (strings compared case-sensitively)."
  (and (string= (exec-result-stdout r) stdout) (string= (exec-result-stderr r) stderr)
       (= (exec-result-exit-code r) code) (zerop (exec-result-signal r))))

(defun run-to-string (c)
  "Run c with its stdout collected; the output as a string."
  (let ((out (make-obuf)))
    (setf (cmd-stdout c) (obuf-sink out))
    (cmd-run c)
    (obuf-string out)))

(defparameter *selected*
  (let ((s (sb-ext:posix-getenv "LINUX_TEST")))
    (when (and s (plusp (length s)))
      (loop with start = 0 for p = (position #\, s :start start)
            collect (string-trim " " (subseq s start p)) while p do (setf start (1+ p))))))

(defvar *groups* '() "The groups there are")
(defmacro deftest (name key &body body)
  `(progn
     (pushnew ,key *groups* :test #'string=)
     (defun ,name () ,@body)
     (when (or (null *selected*) (member ,key *selected* :test #'string=))
       (format t "~&--- ~a~%" ',name)
       (handler-case (,name)
         (error (e)
           (if (not-yet-p ',name e)
               (progn (incf *skipped*) (format t "~&skip ~a: ~a~%" ',name e))
               (progn (incf *fails*) (format t "~&FAIL ~a stopped: ~a~%" ',name e))))))))

(defun not-yet-p (name e)
  "Whether the error e of the test of this name says what a machine with several processors cannot do yet. Of the groups that
   tests/run.sh runs with several, these need it."
  (and (> *processors* 1) (typep e 'linux-error)
       (search "a machine with several processors cannot be saved yet" (princ-to-string e))
       (member name '(test-image-in-a-file test-snapshot-of-a-machine-on-an-image test-restored-image-machine-has-its-own-mounts-and-programs
                      test-restore-finds-all-mounts test-machines-of-one-snapshot test-a-restored-machine-joins-a-network))
       t))

(defun jits ()
  "Those that work here, and with this kernel."
  (unless *m* (load-module (default-wasm)))
  (remove-if-not (lambda (jit) (or (null jit) (jit-kernel-p jit))) (if (member :arm64 *features*) '(nil t :direct) '(nil t))))

(defmacro deftest-direct (name &body body)
  "A test of :jit :direct."
  #+arm64 `(deftest ,name "direct"
             (if (member :direct (jits)) (progn ,@body) (progn (incf *skipped*) (format t "~&skip ~a: :jit :direct is not for this kernel~%" ',name))))
  #-arm64 `(deftest ,name "direct" (progn ',body (incf *skipped*) (format t "~&skip ~a: :jit :direct needs arm64~%" ',name))))

;;; ---- signal_test.go ----

(deftest test-parse-signal "signal"
  (loop for (text want) in '(("TERM" 15) ("SIGTERM" 15) ("sigterm" 15) ("15" 15)
                             ("SIGRTMIN" nil) ("0" nil) ("65" nil) ("" nil) ("KIL" nil))
        do (let ((got (handler-case (parse-signal text) (linux-error () nil))))
             (check (format nil "ParseSignal ~s" text) (eql got want))))
  (check "SIGUSR1 is named SIGUSR1" (string= (signal-string 10) "SIGUSR1"))
  (check "signal 40" (string= (signal-string 40) "signal 40")))

;;; ---- machine_errors_test.go: what New refuses, before any machine boots ----

(defun temp-file (name size)
  (let ((path (format nil "~a/linux-test-~d-~a" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp"))
                      (sb-posix:getpid) name)))
    (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (make-array size :element-type '(unsigned-byte 8) :initial-element 0) out))
    path))

(deftest test-new-keeps-the-kernel-in-a-part-of-its-cache "new"
  (let ((directory (sb-posix:mkdtemp (format nil "~acache-XXXXXX" (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-test-machine (m :cache directory)
             (check "a machine runs with a cache of its own" (string= (machine-run m '("echo" "hi") :output :string) (format nil "hi~%")))
             (check "in a part of it" (equal *cache* (cache-in directory (default-wasm)))))
           (with-test-machine (m) (check "the next has the usual one" (equal *cache* (default-cache)))))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory) :validate t :if-does-not-exist :ignore))))

(deftest test-new-refuses-what-the-kernel-cannot-run "new"
  ;; go-linux's memoryImage is an image in memory; here the same sizes are files.
  (loop for (name args) in `(("a megabyte of memory" (:memory-bytes ,(* 1024 1024)))
                             ("an image of 1000 bytes" (:image ,(temp-file "1000" 1000)))
                             ("an image of no bytes at all" (:image ,(temp-file "0" 0))))
        do (let ((m nil))
             (check (format nil "New refuses ~a" name)
                    (handler-case (progn (setf m (apply #'boot-machine args)) nil)
                      (linux-error () t)))
             (when m (machine-close m)))))

(deftest test-open-image-file-of-a-missing-file "new"
  (check "OpenImageFile of a missing file is not-exist"
         (error-is (failure (open-image-file "/no/such/dir/absent.erofs")) :not-exist)))

;;; ---- linux_test.go ----

(deftest test-exec-returns-output-and-exit-code "exec"
  (with-test-machine (m)
    (let ((r (machine-exec m '("uname" "-sm"))))
      (check "uname -sm" (result-is r (nl "Linux aarch64") "" 0)))
    (let ((r (machine-exec m '("sh" "-c" "echo oops >&2; exit 7"))))
      (check "a failing program" (result-is r "" (nl "oops") 7)))
    (let ((r (machine-exec m '("sh" "-c" "kill -KILL $$"))))
      (check "a killed program is -1 and SIGKILL"
             (and (= (exec-result-exit-code r) -1) (= (exec-result-signal r) 9))))
    (check "a program that does not exist is an error" (failure (machine-exec m '("no-such-program"))))))

(deftest test-address-randomization "exec"
  (loop for (randomize want) in '((nil "0") (t "2"))
        do (with-test-machine (m :randomize-addresses randomize)
             (check (format nil "RandomizeAddresses ~a" randomize)
                    (string= (exec-result-stdout (machine-exec m '("cat" "/proc/sys/kernel/randomize_va_space")))
                             (nl want))))))

(deftest test-process-policy-and-command-overrides "exec"
  (with-test-machine (m :env '("COLOR=red" "SHAPE=round") :work-dir "/tmp")
    (check "the policy's environment"
           (string= (exec-result-stdout (machine-exec m '("sh" "-c" "echo $COLOR $SHAPE $PWD ${HOST_SECRET:-unset}")))
                    (nl "red round /tmp unset")))
    (let ((c (machine-command m "sh" "-c" "echo $COLOR $SHAPE $PWD; cat")))
      (setf (cmd-env c) '("COLOR=blue") (cmd-dir c) "/" (cmd-stdin c) (nl "from stdin"))
      (check "the command's overrides" (string= (run-to-string c) (nl "blue round /" "from stdin"))))
    (let ((e (failure (cmd-run (machine-command m "false")))))
      (check "Run of false is an exit-error with code 1" (and (typep e 'exit-error) (= (exit-error-code e) 1))))))

(deftest test-host-environment-is-not-passed-on "exec"
  (sb-posix:setenv "GO_LINUX_HOST_SECRET" "leaked" 1)
  (unwind-protect
       (with-test-machine (m)
         (check "the guest's environment has no host variable"
                (not (search "GO_LINUX_HOST_SECRET" (exec-result-stdout (machine-exec m '("env")))))))
    (sb-posix:unsetenv "GO_LINUX_HOST_SECRET")))

(deftest test-timeout-hangs-the-program-up "exec"
  (with-test-machine (m :exec-timeout 3)
    (machine-exec m '("true"))
    (let* ((start (now-seconds))
           (e (failure (machine-exec m '("sh" "-c" "while :; do :; done")))))
      (check "a busy program under a 3s timeout is a deadline error" (error-is e :deadline))
      (check "the timeout takes effect within 30s" (< (- (now-seconds) start) 30)))
    (check "the hung-up program is gone"
           (string= (exec-result-stdout (machine-exec m '("sh" "-c" "sleep 0.2; ps | grep -c '[w]hile :'")))
                    (nl "0")))))

(deftest test-output-limit "exec"
  (with-test-machine (m :max-exec-output-bytes 1000)
    (let ((r (machine-exec m '("sh" "-c" "head -c 600 /dev/zero | tr '\\0' a; head -c 300 /dev/zero | tr '\\0' b >&2"))))
      (check "within the limit" (and (= (length (exec-result-stdout r)) 600) (= (length (exec-result-stderr r)) 300))))
    (let ((e (failure (machine-exec m '("sh" "-c" "yes")))))
      (check "endless output is output-limit" (typep e 'output-limit))
      (when (typep e 'output-limit)
        (let ((r (output-limit-result e)))
          (check "exactly 1000 bytes collected"
                 (= (+ (length (exec-result-stdout r)) (length (exec-result-stderr r))) 1000)))))))

(deftest test-stopped-machine-refuses-programs "stop"
  (let ((m (boot-machine)))
    (machine-exec m '("true"))
    (machine-close m)
    (check "Exec after Close is stopped" (error-is (failure (machine-exec m '("true"))) :stopped))
    (check "a second Close is fine" (null (machine-close m)))))

(deftest test-guest-power-off-ends-running-programs "stop"
  (with-test-machine (m :user "root")
    (check "a program that powers the guest off is stopped"
           (error-is (failure (machine-exec m '("sh" "-c" "sleep 0.1; poweroff -f") :timeout 60)) :stopped))
    (check "Exec after the guest powered off is stopped"
           (error-is (failure (machine-exec m '("true") :timeout 60)) :stopped))))

(deftest test-image-boots-with-its-default-user "image"
  (let ((path (sb-ext:posix-getenv "LINUX_TEST_IMAGE")))
    (if (not (and path (plusp (length path))))
        (progn (incf *skipped*) (format t "~&skip TestImageBootsWithItsDefaultUser: LINUX_TEST_IMAGE is unset~%"))
        (with-test-machine (m :image (open-image-file path))
          (check "default user and distribution"
                 (string= (exec-result-stdout (machine-exec m '("sh" "-c" "id -un; . /etc/os-release; echo $ID")))
                          (nl "user" "alpine")))
          (let ((c (machine-command m "sh" "-c" "echo changed > /etc/go-linux-test && cat /etc/go-linux-test")))
            (setf (cmd-user c) "root")
            (check "a write to the root file system" (string= (run-to-string c) (nl "changed"))))))))

(deftest test-cmd-outputs-and-pipes-as-os-exec "cmd"
  (with-test-machine (m)
    (check "Output" (string= (str (cmd-output (machine-command m "sh" "-c" "echo out; echo err >&2"))) (nl "out")))
    (let ((e (failure (cmd-output (machine-command m "sh" "-c" "echo why >&2; exit 3")))))
      (check "Output of a failing program"
             (and (typep e 'exit-error) (= (exit-error-code e) 3)
                  (string= (str (exit-error-stderr e)) (nl "why"))
                  (string= (princ-to-string e) "exit status 3"))))
    (let ((both (str (cmd-combined-output (machine-command m "sh" "-c" "echo one; echo two >&2")))))
      (check "CombinedOutput" (and (search (nl "one") both) (search (nl "two") both))))
    (let ((c (machine-command m "tr" "a-z" "A-Z")))
      (check "String" (string= (cmd-string c) "tr a-z A-Z"))
      (let ((in (cmd-stdin-pipe c)) (out (cmd-stdout-pipe c)))
        (cmd-start c)
        (bpipe-write in (utf8 (nl "through pipes")))
        (bpipe-close-write in)
        (let ((got (str (bpipe-read-all out))))
          (check "pipes" (and (null (cmd-wait c)) (string= got (nl "THROUGH PIPES")))))))
    (check "StdoutPipe of a fresh Cmd" (cmd-stdout-pipe (machine-command m "true")))
    (let ((set (machine-command m "true")))
      (setf (cmd-stdout set) (lambda (d s e) (declare (ignore d s e))))
      (check "StdoutPipe with Stdout set fails" (failure (cmd-stdout-pipe set))))))

;;; ---- cmd_errors_test.go ----

(deftest test-cmd-refuses-misuse "cmd"
  (with-test-machine (m)
    (flet ((command (stdin stdout stderr)
             (let ((c (machine-command m "true")))
               (setf (cmd-stdin c) stdin (cmd-stdout c) stdout (cmd-stderr c) stderr)
               c))
           (discard () (lambda (d s e) (declare (ignore d s e)))))
      (loop for (name thunk) in
            (list (list "Output with Stdout set" (lambda () (cmd-output (command nil (discard) nil))))
                  (list "CombinedOutput with Stdout set" (lambda () (cmd-combined-output (command nil (discard) nil))))
                  (list "CombinedOutput with Stderr set" (lambda () (cmd-combined-output (command nil nil (discard)))))
                  (list "StdinPipe with Stdin set" (lambda () (cmd-stdin-pipe (command "" nil nil))))
                  (list "StdoutPipe with Stdout set" (lambda () (cmd-stdout-pipe (command nil (discard) nil))))
                  (list "StderrPipe with Stderr set" (lambda () (cmd-stderr-pipe (command nil nil (discard))))))
            do (check (format nil "~a fails" name) (failure (funcall thunk)))))
    (let ((unstarted (machine-command m "true")))
      (loop for (name thunk) in (list (list "Wait" (lambda () (cmd-wait unstarted)))
                                      (list "Signal" (lambda () (cmd-signal unstarted 15)))
                                      (list "Stop" (lambda () (cmd-stop unstarted)))
                                      (list "Resize" (lambda () (cmd-resize unstarted 24 80))))
            do (check (format nil "~a before Start fails" name) (failure (funcall thunk)))))
    (let ((started (machine-command m "true")))
      (cmd-start started)
      (loop for (name thunk) in (list (list "Start" (lambda () (cmd-start started)))
                                      (list "StdinPipe" (lambda () (cmd-stdin-pipe started)))
                                      (list "StdoutPipe" (lambda () (cmd-stdout-pipe started)))
                                      (list "StderrPipe" (lambda () (cmd-stderr-pipe started)))
                                      (list "Resize without a terminal" (lambda () (cmd-resize started 24 80)))
                                      (list "a signal without a name" (lambda () (cmd-signal started 40))))
            do (check (format nil "~a of a started Cmd fails" name) (failure (funcall thunk))))
      (check "the started program" (null (cmd-wait started))))))

(deftest test-cmd-stderr-pipe "cmd"
  (with-test-machine (m)
    (let* ((c (machine-command m "sh" "-c" "echo to stdout; echo to stderr >&2"))
           (err (cmd-stderr-pipe c)))
      (cmd-start c)
      (check "the standard error" (string= (str (bpipe-read-all err)) (nl "to stderr")))
      (check "the program" (null (cmd-wait c))))))

(deftest test-exit-error-names-the-signal "cmd"
  (with-test-machine (m)
    (let ((e (failure (cmd-run (machine-command m "sh" "-c" "kill -KILL $$")))))
      (check "a killed program"
             (and (typep e 'exit-error) (= (exit-error-code e) -1) (= (exit-error-signal e) 9)
                  (string= (princ-to-string e) "signal: SIGKILL"))))))

(deftest test-stdin-pipe-closed-at-the-end-is-no-failure "cmd"
  (with-test-machine (m)
    (let ((exited (machine-command m "sh" "-c" "exit 3")))
      (cmd-stdin-pipe exited)
      (cmd-start exited)
      (dotimes (i 2)
        (let ((e (failure (cmd-wait exited))))
          (check (format nil "Wait ~d of a program that exited with 3" (1+ i))
                 (and (typep e 'exit-error) (= (exit-error-code e) 3))))))
    (let ((stopped (machine-command m "sleep" "30")))
      (cmd-stdin-pipe stopped)
      (cmd-start stopped)
      (let* ((waited (spawn (lambda () (failure (cmd-wait stopped)))))
             (stop (failure (cmd-stop stopped)))
             (wait (join waited)))
        (loop for (name e) in (list (list "Stop" stop) (list "Wait" wait))
              do (check (format nil "~a of a stopped program is its end by SIGTERM" name)
                        (and (typep e 'exit-error) (= (exit-error-signal e) 15))))))))

(deftest test-command-too-long-is-e2big "cmd"
  (with-test-machine (m)
    (check "a command of 70000 bytes is E2BIG"
           (error-is (failure (cmd-run (machine-command m "echo" (make-string 70000 :initial-element #\a)))) :e2big))))

;;; ---- machine_errors_test.go: failures of the machine ----

(deftest test-kernel-panic-stops-the-machine "stop"
  (with-test-machine (m)
    (let ((crash (machine-command m "sh" "-c" "echo c > /proc/sysrq-trigger")))
      (setf (cmd-user crash) "root")
      (check "a program that crashes the kernel is stopped" (error-is (failure (cmd-run crash :timeout 120)) :stopped)))
    (check "Exec after the panic is stopped" (error-is (failure (machine-exec m '("true"))) :stopped))))

(deftest test-closed-machine-refuses-its-services "stop"
  (let ((archive nil) (machines nil))
    (let ((unbooted (boot-machine)))
      (machine-close unbooted) (push unbooted machines))
    (let ((fresh (boot-machine)))
      (machine-exec fresh '("true")) (machine-close fresh) (push fresh machines))
    (let ((used (boot-machine)))
      (setf archive (machine-copy-from used "/etc/passwd"))
      (machine-close used) (push used machines))
    (loop for m in (reverse machines) for name in '("unbooted" "fresh" "used")
          do (loop for (service thunk) in
                   ;; Bounded, as go-linux's two minutes: a refusal that waited for the guest would wait for ever.
                   (list (list "Exec" (lambda () (machine-exec m '("true") :timeout 120)))
                         (list "CopyTo" (lambda () (machine-copy-to m "/tmp" archive :timeout 120)))
                         (list "CopyFrom" (lambda () (machine-copy-from m "/etc/passwd" :timeout 120))))
                   do (check (format nil "~a of a closed ~a machine is stopped" service name)
                             (error-is (failure (funcall thunk)) :stopped))))))

;;; ---- machine_errors_test.go and image_test.go: copying ----

(deftest test-copy-refuses-what-is-no-path "copy"
  (with-test-machine (m)
    (loop for (name want) in (list (list "" :not-exist)
                                   (list (format nil "/tmp/a~cb" (code-char 0)) :invalid)
                                   (list (concatenate 'string "/" (make-string 5000 :initial-element #\a)) :enametoolong))
          do (check (format nil "CopyTo of ~a" want) (error-is (failure (machine-copy-to m name #())) want))
             (check (format nil "CopyFrom of ~a" want) (error-is (failure (machine-copy-from m name)) want)))))

(deftest test-copy-error-number-is-the-exit-code-above-its-base "copy"
  (with-test-machine (m)
    (machine-copy-from m "/etc/passwd")
    (loop for (end want) in '(("exit 1" nil) ("exit 2" nil) ("exit 64" nil) ("exit 255" nil) ("kill -9 $$" nil)
                              ("exit 66" :enoent) ("exit 77" :eacces))
          do (let ((replace (machine-command m "sh" "-c" "rm -f \"$1\" && cat > \"$1\" && chmod 755 \"$1\""
                                             "sh" "/usr/lib/go-linux/copy")))
               (setf (cmd-stdin replace) (format nil "#!/bin/sh~%echo failed >&2~%~a~%" end))
               (cmd-run replace))
             (let ((e (failure (machine-copy-from m "/etc/passwd"))))
               (check (format nil "a copy end that ends with ~s" end)
                      (and (typep e 'copy-error) (string= (copy-error-said e) "failed")
                           (string= (copy-error-path e) "/etc/passwd")
                           (if want
                               (error-is (linux-error-cause e) want)
                               (typep (linux-error-cause e) 'exit-error))))))))

(define-condition broken-source (error) ())

(deftest test-copy-to-reports-the-archives-read-error "copy"
  (with-test-machine (m)
    (let* ((whole (tar-write (list (tar-file "a" "a" #o644))))
           ;; The first entry without the archive's end: what the guest read looks whole.
           (first (subseq whole 0 (- (length whole) 1024)))
           (pos 0)
           (broken (make-condition 'broken-source))
           (source (lambda (buf start end)
                     (if (< pos (length first))
                         (let ((n (min (- end start) (- (length first) pos))))
                           (replace buf first :start1 start :start2 pos :end2 (+ pos n))
                           (incf pos n)
                           n)
                         (error broken)))))
      (check "a copy of an archive that broke after its first entry fails with its error"
             (error-is (failure (machine-copy-to m "/tmp/in" source)) broken)))))

(defun names-of (m name)
  (mapcar #'te-name (tar-read (machine-copy-from m name))))

(deftest test-copy-carries-files-in-and-out "copy"
  (with-test-machine (m)
    (machine-copy-to m "/opt/made/here"
                     (tar-write (list (tar-dir "conf/" #o750)
                                      (tar-file "conf/app.ini" (nl "key = value") #o640 :uid 1000 :gid 1000)
                                      (tar-file "conf/run.sh" (nl "#!/bin/sh" "echo ran") #o4755)
                                      (tar-symlink "conf/current" "app.ini")
                                      (tar-hardlink "conf/same" "conf/app.ini")
                                      ;; Where a directory on the way is missing, and a path that tries to leave.
                                      (tar-file "deep/er/file" (nl "deep") #o644)
                                      (tar-file "../../outside" (nl "stays inside") #o644))))
    (let ((c (machine-command m "sh" "-c" "cd /opt/made/here && stat -c '%n %a %u:%g %h' conf conf/app.ini conf/run.sh conf/same deep/er/file outside
				readlink conf/current; cat conf/current outside; conf/run.sh; [ -e /outside ] || echo absent"))
          (out (make-obuf)))
      (setf (cmd-user c) "root" (cmd-stdout c) (obuf-sink out) (cmd-stderr c) (obuf-sink out))
      (cmd-run c)
      (check "the files copied in"
             (string= (obuf-string out)
                      (nl "conf 750 0:0 2" "conf/app.ini 640 1000:1000 2" "conf/run.sh 4755 0:0 1"
                          "conf/same 640 1000:1000 2" "deep/er/file 644 0:0 1" "outside 644 0:0 1"
                          "app.ini" "key = value" "stays inside" "ran" "absent"))))
    ;; Out again: a tree under its own name, and one file.
    (let ((listed (sort (mapcar (lambda (e) (format nil "~a ~o ~d:~d ~s ~s" (te-name e) (te-mode e) (te-uid e) (te-gid e)
                                                    (te-linkname e) (str (or (te-content e) #()))))
                                (tar-read (machine-copy-from m "/opt/made/here/conf")))
                        #'string<)))
      (check "the tree copied out"
             (equal listed (list (format nil "conf/ 750 0:0 ~s ~s" "" "")
                                 (format nil "conf/app.ini 640 1000:1000 ~s ~s" "" (nl "key = value"))
                                 (format nil "conf/current 777 0:0 ~s ~s" "app.ini" "")
                                 (format nil "conf/run.sh 4755 0:0 ~s ~s" "" (nl "#!/bin/sh" "echo ran"))
                                 (format nil "conf/same 640 1000:1000 ~s ~s" "" (nl "key = value"))))))
    (check "one file copied out" (equal (names-of m "/opt/made/here/deep/er/file") '("file")))
    ;; As docker cp's: a path that ends in "/." is the directory's contents under ".", and one that ends in "/" or
    ;; "/." is the directory a link at its end leads to, under the name asked.
    (let ((link (machine-command m "busybox" "ln" "-s" "/opt/made/here/deep" "/opt/made/linked")))
      (setf (cmd-user link) "root")
      (cmd-run link))
    (loop for (name want) in '(("/opt/made/here/deep/." ("./" "./er/" "./er/file"))
                               ("/opt/made/linked/" ("linked/" "linked/er/" "linked/er/file"))
                               ("/opt/made/linked/." ("./" "./er/" "./er/file"))
                               ("/opt/made/linked" ("linked")))
          do (check (format nil "copying out ~a" name)
                    (equal (sort (copy-list (names-of m name)) #'string<) want)))
    ;; The root, whose /proc is an empty directory, as docker's.
    (loop for (name want) in '(("/" ("." "opt/made/linked" "proc/")) ("/." ("./" "./opt/made/linked" "./proc/")))
          do (let ((got (names-of m name)))
               (check (format nil "copying out ~a has ~{~a~^, ~}" name want)
                      (every (lambda (entry) (or (member entry got :test #'string=)
                                                 (member (concatenate 'string entry "/") got :test #'string=)))
                             want))
               (check (format nil "copying out ~a has no /proc files" name)
                      (notany (lambda (entry) (search "proc/self" entry)) got))))
    ;; A file the kernel makes up as it is read, whose size says nothing of it, is all there.
    (let ((version (first (tar-read (machine-copy-from m "/proc/version")))))
      (check "/proc/version copied out"
             (and version (string= (te-name version) "version")
                  (eql 0 (search "Linux version " (str (te-content version)))))))
    (check "copying out a file's /. is ENOTDIR"
           (error-is (failure (machine-copy-from m "/opt/made/here/deep/er/file/.")) :enotdir))
    (check "copying out what is not there is not-exist"
           (error-is (failure (machine-copy-from m "/no/such/file")) :not-exist))
    (let ((e (failure (machine-copy-to m "/opt" "not an archive"))))
      (check "copying in what is no archive is a failure without an error number"
             (and (typep e 'copy-error) (typep (linux-error-cause e) 'exit-error))))))

;;; ---- image_test.go: TestProgramOnATerminal (the base system) ----

(defun wait-for (seconds test)
  (loop repeat (* 100 seconds) do (let ((v (funcall test))) (when v (return v))) (sleep 0.01)))

(defun wait-for-text (buf text limit)
  (loop with deadline = (+ (now-seconds) limit)
        while (< (now-seconds) deadline)
        do (when (search text (obuf-string buf)) (return t))
           (sleep 0.01)))

(defvar *looks* nil "In the kernel's n_tty_read: how often it has waited for what is on its way")
(deftest test-last-output-on-a-terminal "terminal"
  ;; A reader that found nothing and then the other end closed took that for the end, though there was output on its way by then. Here
  ;; what brings it is late, and who waits for it does not: but for a second time in one read, which has to be there
  (jits)                                ; the kernel is loaded
  (let* ((wait (kernel-function-index "tty_buffer_flush_work")) (name (func-name wait)) (short '()) (seconds (list 0)))
    (flet ((change (function wrapper)   ; in this kernel's tables, by which it is called: each processor has its own
             (let* ((i (kernel-function-index function)) (f (ensure-compiled i)))
               (dolist (cpu (ks-cpus (current-state)))
                 (dolist (slot (gethash i *table-slots*))
                   (setf (svref (cl-linux.kernel::k-table cpu) slot) (lambda (&rest args) (funcall wrapper f args))))))))
      (ensure-compiled wait)
      (ensure-compiled (kernel-function-index "msleep"))
      (sb-int:encapsulate name 'test (lambda (f &rest args)
                                       (when (and *looks* (= (incf *looks*) 2)) (sb-ext:atomic-incf (car seconds)) (apply f args))))
      (unwind-protect
           (with-test-machine (m)
             (loop repeat 1500 until (= *processors* (length (ks-cpus (machine-state m)))) do (sleep 0.02))
             (with-state ((machine-state m))
               (change "n_tty_read" (lambda (f args) (let ((*looks* 0)) (apply f args))))
               (change "flush_to_ldisc" (lambda (f args) (funcall (func-name (kernel-function-index "msleep")) 20) (apply f args))))
             (loop repeat 20
                   do (let ((c (machine-command m "echo" "last")))
                        (setf (cmd-terminal c) (make-terminal))
                        (let ((got (run-to-string c))) (unless (search "last" got) (push got short))))))
        (sb-int:unencapsulate name 'test)))
    (check (format nil "the last output of 20 programs is there~@[, not ~d~]~@[ (the first: ~s)~]" (and short (length short)) (first short))
           (null short))
    (check "and it was late" (plusp (car seconds)))))

(deftest test-program-on-a-terminal "terminal"
  (with-test-machine (m)
    ;; What a program sees of its terminal.
    (let ((c (machine-command m "sh" "-c" "[ -t 0 ] && [ -t 1 ] && [ -t 2 ] && echo \"a terminal of $(stty size) for $TERM\"; echo to stderr >&2")))
      (setf (cmd-terminal c) (make-terminal :rows 40 :cols 132 :term "vt100"))
      ;; A terminal ends its lines with a carriage return too, and has one stream for output and errors.
      (check "a program on a terminal"
             (string= (run-to-string c)
                      (format nil "a terminal of 40 132 for vt100~c~%to stderr~c~%" #\Return #\Return))))
    ;; An interactive shell: it has job control, hears of a new window size, and its foreground program is
    ;; interrupted by the terminal's interrupt key.
    (let ((shell (machine-command m "sh"))
          (keys (make-bpipe))
          (screen (make-obuf)))
      (setf (cmd-terminal shell) (make-terminal) (cmd-stdin shell) keys (cmd-stdout shell) (obuf-sink screen))
      (cmd-start shell)
      (flet ((type-line (line until)
               ;; As go-linux's typeLine, the first line the screen does not show ends the test: the shell is
               ;; then out of step with what follows.
               (bpipe-write keys (utf8 line))
               (check (format nil "after ~s the terminal shows ~s" line until) (wait-for-text screen until 10))
               (unless (search until (obuf-string screen))
                 (cmd-signal shell +sigkill+)
                 (error "the terminal shows ~s" (obuf-string screen)))))
        (type-line (nl "stty size; echo first-done") (format nil "24 80~c~%first-done" #\Return))
        (cmd-resize shell 50 100)
        (type-line (nl "stty size; echo second-done") (format nil "50 100~c~%second-done" #\Return))
        ;; The key is typed once the shell has let go of the terminal for its program, which the program's own
        ;; first output shows.
        (type-line (nl "sh -c 'echo now-running; exec sleep 1000'") (format nil "~%now-running"))
        (type-line (string (code-char 3)) "^C")
        (type-line (nl "echo interrupted-with-$?") "interrupted-with-130")
        (type-line (nl "exit 7") "exit 7"))
      (let ((e (failure (cmd-wait shell :timeout 30))))
        (check "the shell's end" (and (typep e 'exit-error) (= (exit-error-code e) 7))))
      (bpipe-close-write keys)
      (check "the shell has job control" (not (search "job control" (obuf-string screen)))))))

;;; ---- mount_test.go, hostdir_test.go, machine_errors_test.go: mounts ----

(defvar *temp-dirs* nil)

(defun temp-dir (name)
  "A new empty directory, removed when the tests end."
  (let ((path (format nil "~a/linux-test-~d-~a-~d/" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp"))
                      (sb-posix:getpid) name (length *temp-dirs*))))
    (ensure-directories-exist path)
    (push path *temp-dirs*)
    (string-right-trim "/" path)))

(defun host-file (dir name content &optional (perm #o644))
  (let ((path (format nil "~a/~a" dir name)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string content out))
    (sb-posix:chmod path perm)
    path))

(defun host-content (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      (from-utf8 v))))

(defun host-names (dir)
  "The names in a host directory."
  (sort (mapcar (lambda (p) (car (last (pathname-directory (uiop:ensure-directory-pathname p)))))
                (append (uiop:directory-files (uiop:ensure-directory-pathname dir))
                        (uiop:subdirectories (uiop:ensure-directory-pathname dir))))
        #'string<))

(defun sh (m script)
  "Run a shell script in the guest: its standard output; a check fails unless it exits with code 0."
  (let ((r (machine-exec m (list "sh" "-c" script) :timeout 300)))
    (unless (zerop (exec-result-exit-code r))
      (incf *fails*)
      (format t "~&FAIL ~a: exit code ~d, stderr ~s~%" script (exec-result-exit-code r) (exec-result-stderr r)))
    (exec-result-stdout r)))

(defmacro with-test-host-dir ((d path) &body body)
  `(let ((,d (open-host-dir ,path)))
     (unwind-protect (progn ,@body) (host-dir-close ,d))))

;;; A read-only file system in memory, as fstest.MapFS: names to (data . mode) or (:dir . mode); the directories of
;;; a name are there without being named.
(defclass map-fs () ((files :initarg :files :accessor map-files)))

(defun map-fs (&rest names-and-contents)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (name content) on names-and-contents by #'cddr
          do (setf (gethash name h) (cons (utf8 content) #o644)))
    (make-instance 'map-fs :files h)))

(defun map-dir-p (fs name)
  (or (string= name ".")
      (let ((e (gethash name (map-files fs)))) (and e (eq (car e) :dir)))
      (loop for k being the hash-keys of (map-files fs)
            thereis (and (> (length k) (length name)) (string= name k :end2 (length name))
                         (char= (char k (length name)) #\/)))))

(defmethod fs-stat ((fs map-fs) name)
  (let ((e (gethash name (map-files fs))))
    (cond ((and e (not (eq (car e) :dir)))
           (make-file-info :name name :type :file :mode (cdr e) :size (length (car e))))
          ((map-dir-p fs name) (make-file-info :name name :type :directory :mode #o755))
          (t (fs-error :enoent)))))

(defmethod fs-read-dir ((fs map-fs) name)
  (unless (map-dir-p fs name) (fs-error :enoent))
  (let ((prefix (if (string= name ".") "" (concatenate 'string name "/"))) (seen nil))
    (loop for k being the hash-keys of (map-files fs)
          do (when (and (> (length k) (length prefix)) (string= prefix k :end2 (length prefix)))
               (let* ((rest (subseq k (length prefix))) (child (subseq rest 0 (position #\/ rest))))
                 (pushnew child seen :test #'string=))))
    (mapcar (lambda (child) (fs-stat fs (concatenate 'string prefix child))) seen)))

(defmethod fs-open-file ((fs map-fs) name)
  (let ((e (gethash name (map-files fs))))
    (cond ((and e (not (eq (car e) :dir))) (copy-seq (car e)))
          ((map-dir-p fs name) (fs-error :eisdir))
          (t (fs-error :enoent)))))

;;; A writable one, as the test's memFS: only the standard methods Mount.FS documents.
(defclass mem-fs (map-fs) ((lock :initform (sb-thread:make-mutex :name "mem-fs") :reader mem-lock)))

(defmacro with-mem ((fs) &body body) `(sb-thread:with-mutex ((mem-lock ,fs)) ,@body))

(defmethod fs-stat ((fs mem-fs) name) (with-mem (fs) (call-next-method)))
(defmethod fs-read-dir ((fs mem-fs) name) (with-mem (fs) (call-next-method)))
(defmethod fs-open-file ((fs mem-fs) name) (with-mem (fs) (call-next-method)))
(defmethod fs-write-file ((fs mem-fs) name octets perm)
  (with-mem (fs) (setf (gethash name (map-files fs)) (cons (copy-seq octets) perm))))
(defmethod fs-mkdir ((fs mem-fs) name perm)
  (with-mem (fs) (setf (gethash name (map-files fs)) (cons :dir perm))))
(defmethod fs-remove ((fs mem-fs) name) (with-mem (fs) (remhash name (map-files fs))))
(defmethod fs-rename ((fs mem-fs) old new)
  (with-mem (fs)
    (let ((moved nil))
      (maphash (lambda (k v)
                 (when (or (string= k old)
                           (and (> (length k) (length old)) (string= old k :end2 (length old))
                                (char= (char k (length old)) #\/)))
                   (push (cons k v) moved)))
               (map-files fs))
      (loop for (k . v) in moved
            do (remhash k (map-files fs))
               (setf (gethash (concatenate 'string new (subseq k (length old))) (map-files fs)) v)))))

(defun mem-read (fs name)
  (with-mem (fs) (let ((e (gethash name (map-files fs)))) (if (and e (not (eq (car e) :dir))) (str (car e)) ""))))

(deftest test-host-dir-mount-reads-and-writes-the-host-directory "mount"
  (let ((root (temp-dir "rw")))
    (host-file root "hello.txt" (nl "from the host"))
    (ensure-directories-exist (format nil "~a/sub/" root))
    (with-test-host-dir (d root)
      (with-test-machine (m :mounts (list (make-mount :path "/mnt/host" :fs d)))
        (check "the guest reads the host's file" (string= (sh m "cat /mnt/host/hello.txt") (nl "from the host")))
        (check "the guest lists the directory" (string= (sh m "ls /mnt/host") (nl "hello.txt" "sub")))
        (sh m "cd /mnt/host &&
		echo from the guest > sub/new.txt &&
		echo more >> sub/new.txt &&
		mkdir -p deep/er &&
		mv hello.txt deep/er/moved.txt &&
		ln -s moved.txt deep/er/link &&
		chmod 600 sub/new.txt &&
		cat deep/er/link")
        (check "the host sees the guest's file" (string= (host-content (format nil "~a/sub/new.txt" root)) (nl "from the guest" "more")))
        (check "the host sees the guest's mode"
               (= (logand #o777 (sb-posix:stat-mode (sb-posix:stat (format nil "~a/sub/new.txt" root)))) #o600))
        (check "the renamed file" (string= (host-content (format nil "~a/deep/er/moved.txt" root)) (nl "from the host")))
        (check "the link's target" (string= (sb-posix:readlink (format nil "~a/deep/er/link" root)) "moved.txt"))
        (sh m "rm -r /mnt/host/deep /mnt/host/sub")
        (check "after rm -r the host directory is empty" (null (host-names root)))
        ;; A large file crosses many messages in both directions.
        (sh m "dd if=/dev/urandom of=/tmp/big bs=1024 count=3000 2>/dev/null && cp /tmp/big /mnt/host/big && cmp /tmp/big /mnt/host/big")
        (check "the large file on the host" (= (sb-posix:stat-size (sb-posix:stat (format nil "~a/big" root))) (* 3000 1024)))))))

(deftest test-appends-to-a-mounted-file "mount"
  ;; Faults of the kernel, corrected in src/fix.lisp. They need a file of more than a page that ends within one.
  (let ((root (temp-dir "append")))
    (with-test-host-dir (d root)
      (with-test-machine (m :mounts (list (make-mount :path "/h" :fs d)))
        (flet ((contents (append)
                 (sh m (format nil "cd /h; rm -f f; head -c 5000 /dev/zero | tr '\\0' a > f; cat f > /dev/null; ~a; tr -d a < f | tr '\\0' 0" append))))
          (check "what is appended is read at once" (string= (contents "echo one >> f") (nl "one")))
          (check "by two writes of one open file" (string= (contents "{ echo one; cat f > /dev/null; echo two; } >> f") (nl "one" "two")))
          (check "past the end of the last page"
                 (string= (contents "dd if=/dev/zero bs=9000 count=1 2>/dev/null | tr '\\0' b > /tmp/b; dd if=/tmp/b bs=9000 2>/dev/null >> f")
                          (make-string 9000 :initial-element #\b)))
          (check "a file that was open for reading sees it"
                 (string= (sh m "cd /h; rm -f f; head -c 5000 /dev/zero > f; (exec 4< f; cat <&4 > /dev/null; echo one >> f; cat <&4)") (nl "one")))
          (check "a write that does not append" (string= (contents "printf bb | dd of=f bs=1 seek=4999 conv=notrunc 2>/dev/null") "bb")))
        (check "programs that append at the same time keep each other's lines"
               (string= (sh m "cd /h; for w in 1 2 3 4; do (i=0; while [ $i -lt 100 ]; do echo $w $i; i=$((i+1)); done >> log) & done; wait
                               sort log | uniq | wc -l; wc -l < log")
                        (nl "400" "400")))
        ;; Each line opens the file anew, which looks at its attributes while the others write
        (check "also if they open the file for each line"
               (string= (sh m "cd /h; for w in 1 2 3 4; do (i=0; while [ $i -lt 400 ]; do echo $w $i >> log2; i=$((i+1)); done) & done; wait; sort log2 | uniq | wc -l")
                        (nl "1600")))
        (check "nobody who reads the file meanwhile gets zeros"
               (string= (sh m "cd /h; head -c 5000 /dev/zero | tr '\\0' a > r
                               for w in 1 2; do (while [ ! -e stop ]; do [ $(cat r | tr -dc '\\0' | wc -c) = 0 ] || echo seen >> zeros; done) & done
                               i=0; bad=0; while [ $i -lt 150 ]; do echo one >> r; [ $(cat r | tr -dc '\\0' | wc -c) = 0 ] || bad=$((bad+1)); i=$((i+1)); done
                               : > stop; wait; [ ! -e zeros ] || wc -l < zeros; echo $bad")
                        (nl "0")))
        (check "the host has them too" (= (count #\Newline (host-content (format nil "~a/log" root))) 400))))))

(deftest test-a-mounted-file-grows-on-the-host "mount"
  (let ((root (temp-dir "grow")))
    (with-test-host-dir (d root)
      (with-test-machine (m :mounts (list (make-mount :path "/h" :fs d)))
        (loop for (size more) in '((5000 10) (4096 10) (100 9000) (5000 200000)) for name = (format nil "f~d-~d" size more)
              do (host-file root name (make-string size :initial-element #\a))
                 (sh m (format nil "cat /h/~a > /dev/null" name))
                 (with-open-file (s (format nil "~a/~a" root name) :direction :output :if-exists :append)
                   (write-string (make-string more :initial-element #\b) s)))
        ;; The guest trusts what it knows of a file for a second
        (sleep 1.3)
        (loop for (size more) in '((5000 10) (4096 10) (100 9000) (5000 200000)) for name = (format nil "f~d-~d" size more)
              do (check (format nil "a file of ~d bytes that grew by ~d" size more)
                        (string= (sh m (format nil "tr -dc b < /h/~a | wc -c; wc -c < /h/~a" name name))
                                 (nl (format nil "~d" more) (format nil "~d" (+ size more))))))))))

(deftest test-host-dir-mount-keeps-the-guest-inside-the-directory "mount"
  (let* ((outside (temp-dir "outside"))
         (root (format nil "~a/shared" outside)))
    (host-file outside "secret" "host secret")
    (ensure-directories-exist (format nil "~a/" root))
    ;; Links out of the directory, made on the host and by the guest.
    (sb-posix:symlink (format nil "~a/secret" outside) (format nil "~a/absolute" root))
    (sb-posix:symlink ".." (format nil "~a/up" root))
    (with-test-host-dir (d root)
      (with-test-machine (m :mounts (list (make-mount :path "/mnt/host" :fs d)))
        (dolist (script '("cat /mnt/host/absolute" "cat /mnt/host/up/secret" "cat /mnt/host/../secret"
                          "ln -s ../secret /mnt/host/mine && cat /mnt/host/mine"))
          (let ((r (machine-exec m (list "sh" "-c" script) :timeout 120)))
            (check (format nil "~a does not reach the host's file" script)
                   (and (/= 0 (exec-result-exit-code r)) (not (search "host secret" (exec-result-stdout r)))))))))))

(deftest test-read-only-mount-refuses-changes "mount"
  (let ((root (temp-dir "ro")))
    (host-file root "file" "kept")
    (with-test-host-dir (d root)
      (with-test-machine (m :mounts (list (make-mount :path "/ro" :fs d :read-only t)))
        (check "the guest reads" (string= (sh m "cat /ro/file") "kept"))
        (dolist (script '("echo x > /ro/file" "echo x > /ro/new" "rm /ro/file" "mkdir /ro/dir" "mv /ro/file /ro/other"))
          (check (format nil "~a fails on a read-only mount" script)
                 (/= 0 (exec-result-exit-code (machine-exec m (list "sh" "-c" script) :timeout 120)))))))
    (check "the host file is kept" (string= (host-content (format nil "~a/file" root)) "kept"))
    (check "the host directory is unchanged" (equal (host-names root) '("file")))))

(deftest test-iofs-mount-is-read-only-without-write-methods "mount"
  (with-test-machine (m :mounts (list (make-mount :path "/data" :fs (map-fs "a.txt" (nl "alpha") "dir/b.txt" (nl "beta")))))
    (check "the guest sees the file system"
           (string= (sh m "cat /data/a.txt /data/dir/b.txt && ls /data") (nl "alpha" "beta" "a.txt" "dir")))
    (let ((r (machine-exec m '("sh" "-c" "echo x > /data/new") :timeout 120)))
      (check "a write fails as read-only"
             (and (/= 0 (exec-result-exit-code r)) (search "Read-only" (exec-result-stderr r)))))))

(deftest test-iofs-mount-writes-through-standard-methods "mount"
  (let ((fs (make-instance 'mem-fs :files (make-hash-table :test 'equal))))
    (fs-write-file fs "seed.txt" (utf8 (nl "seed")) #o644)
    (with-test-machine (m :mounts (list (make-mount :path "/work" :fs fs)))
      (sh m "cd /work &&
		echo one > out.txt && echo two >> out.txt &&
		echo more >> seed.txt &&
		mkdir d && mv out.txt d/moved.txt &&
		dd if=/dev/urandom of=/tmp/big bs=1024 count=600 2>/dev/null && cp /tmp/big big && cmp /tmp/big big")
      (check "the moved file" (string= (mem-read fs "d/moved.txt") (nl "one" "two")))
      (check "the appended file" (string= (mem-read fs "seed.txt") (nl "seed" "more")))
      (check "the large file" (= (length (with-mem (fs) (car (gethash "big" (map-files fs))))) (* 600 1024)))
      ;; A file renamed while the guest has it open keeps its new name.
      (sh m "cd /work && exec 3> held.txt && echo a >&3 && mv held.txt renamed.txt && echo b >&3 && exec 3>&- && test ! -e held.txt")
      (check "a file renamed while open" (string= (mem-read fs "renamed.txt") (nl "a" "b")))
      (sh m "rm /work/renamed.txt && test ! -e /work/renamed.txt"))))

(deftest test-mount-policy-is-validated-before-boot "mount"
  (let ((fs (map-fs)))
    (loop for (name mounts) in (list (list "relative path" (list (make-mount :path "mnt" :fs fs)))
                                     (list "root" (list (make-mount :path "/" :fs fs)))
                                     (list "no fs" (list (make-mount :path "/mnt")))
                                     (list "twice" (list (make-mount :path "/mnt" :fs fs) (make-mount :path "/mnt/" :fs fs))))
          do (let ((m nil))
               (check (format nil "New refuses ~a" name)
                      (handler-case (progn (setf m (boot-machine :mounts mounts)) nil)
                        (linux-error () t)))
               (when m (machine-close m))))))

(deftest test-new-reports-a-mount-the-guest-cannot-make "mount"
  ;; A file of the base system, where no directory can be.
  (let ((m nil))
    (let ((e (handler-case (progn (setf m (boot-machine :mounts (list (make-mount :path "/etc/passwd" :fs (map-fs))))) nil)
               (linux-error (e) e))))
      (when m (machine-close m))
      (check "a mount at a file fails New with the tool's exit"
             (and e (loop for c = e then (linux-error-cause c) while c
                          thereis (and (typep c 'exit-error) (/= 0 (exit-error-code c)))))))))

(deftest test-host-dir-is-an-fs-of-its-directory "mount"
  (let ((root (temp-dir "iofs")))
    (ensure-directories-exist (format nil "~a/sub/" root))
    (host-file root "sub/file" (nl "on the host"))
    (with-test-host-dir (d root)
      ;; In place of fstest.TestFS: what fs-stat, fs-read-dir and fs-open-file say of each name agrees.
      (let ((top (fs-read-dir d ".")) (sub (fs-read-dir d "sub")) (file (fs-stat d "sub/file")))
        (check "the root lists sub as a directory"
               (equal (mapcar (lambda (i) (list (file-info-name i) (file-info-type i))) top) '(("sub" :directory))))
        (check "sub lists file" (equal (mapcar #'file-info-name sub) '("file")))
        (check "the listing and stat agree"
               (equalp (list (file-info-type (first sub)) (file-info-size (first sub)) (file-info-mode (first sub)))
                       (list (file-info-type file) (file-info-size file) (file-info-mode file))))
        (check "the content and the size agree"
               (let ((content (with-open-stream (in (fs-open-file d "sub/file"))
                                (let ((v (make-array 64 :element-type '(unsigned-byte 8))))
                                  (subseq v 0 (read-sequence v in))))))
                 (and (string= (str content) (nl "on the host")) (= (length content) (file-info-size file)))))
        (check "stat of the directory" (eq (file-info-type (fs-stat d "sub")) :directory))
        (check "a name that is not an io/fs name is refused" (failure (fs-stat d "/sub")))))
    (check "a directory that is not there cannot be opened"
           (error-is (failure (open-host-dir (format nil "~a/absent" root))) :not-exist))))

(defmacro failure-or-value (form)
  "The value of form, or the condition it signals."
  `(handler-case ,form (error (e) e)))

;;; ---- program_test.go, process_test.go, process_errors_test.go: host programs ----

(defun hosted-program (run)
  "The list of one host program at /usr/bin/hosted."
  (list (make-program :path "/usr/bin/hosted" :run run)))

(defun say (p fmt &rest args)
  "Write to the host program's standard output."
  (guest-file-write (process-stdout p) (apply #'format nil fmt args)))

(defun output (m script)
  "Run a shell script in the guest as root: its standard output; a check fails unless it exits with code 0."
  (let* ((c (machine-command m "sh" "-c" script)) (out (make-obuf)) (err (make-obuf)))
    (setf (cmd-user c) "root" (cmd-stdout c) (obuf-sink out) (cmd-stderr c) (obuf-sink err))
    (handler-case (cmd-run c :timeout 300)
      (error (e)
        (incf *fails*)
        (format t "~&FAIL ~a: ~a, stderr ~s~%" script e (obuf-string err))))
    (obuf-string out)))

(defun hosted (fn)
  "Boot a machine whose host program calls fn with its process and run it as root: its standard output. A
   condition fn signals is a failure the test is told of."
  (with-test-machine (m :programs (hosted-program (lambda (p) (funcall fn p) 0)))
    (output m "hosted")))

(defun exec-sh (m script) (machine-exec m (list "sh" "-c" script) :timeout 300))

(deftest test-host-program-runs-as-a-guest-process "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (let ((color (loop for kv in (process-env p)
                                                   when (and (> (length kv) 6) (string= kv "COLOR=" :end1 6))
                                                     return (subseq kv 6))))
                                  (say p "args=~s dir=~a color=~a~%" (process-args p) (process-dir p) color)
                                  (guest-file-write (process-stderr p)
                                                    (format nil "input=~s~%" (str (guest-file-read-all (process-stdin p)))))
                                  7))))
    (let ((r (exec-sh m "cd /tmp && echo from a pipe | COLOR=red hosted one 'two words' 2>err; echo code=$?; cat err")))
      (check "a host program run by a shell"
             (result-is r (format nil "args=(\"hosted\" \"one\" \"two words\") dir=/tmp color=red~%code=7~%input=\"from a pipe~%\"~%") "" 0)))
    (let* ((c (machine-command m "/usr/bin/hosted")) (out (make-obuf)) (err (make-obuf)))
      (setf (cmd-stdin c) (utf8 "typed") (cmd-stdout c) (obuf-sink out) (cmd-stderr c) (obuf-sink err))
      (let ((e (failure (cmd-run c))))
        (check "exit of the host program run by a Cmd" (and (typep e 'exit-error) (= (exit-error-code e) 7))))
      (check "a host program run by a Cmd"
             (and (eql 0 (search "args=(\"/usr/bin/hosted\") " (obuf-string out)))
                  (string= (obuf-string err) (format nil "input=\"typed\"~%")))))))

(deftest test-host-program-works-on-the-guests-files "program"
  (with-test-machine (m :programs
                   (hosted-program
                    (lambda (p)
                      (process-mkdir p "work" #o755)
                      (let ((f (process-open-file p "work/data" (logior +o-rdwr+ +o-create+ +o-excl+) #o644))
                            (part (make-array 4 :element-type '(unsigned-byte 8))))
                        (guest-file-write f "0123456789")
                        (guest-file-write-at f "AB" 4)
                        (guest-file-seek f -3 :end)
                        (let ((tail (str (guest-file-read-all f))))
                          (guest-file-read-at f part 2)
                          (guest-file-truncate f 8)
                          (let ((info (guest-file-stat f)))
                            (guest-file-close f)
                            (unless (and (string= tail "789") (string= (str part) "23AB") (= (guest-stat-size info) 8)
                                         (eq (guest-stat-type info) :file))
                              (error "tail ~s, part ~s, info ~s" tail (str part) info)))))
                      (unless (error-is (failure (process-open-file p "work/data" (logior +o-wronly+ +o-create+ +o-excl+) #o644))
                                        :exist)
                        (error "exclusive create of a file that exists"))
                      (process-symlink p "data" "work/link")
                      (process-link p "work/data" "work/twin")
                      (process-rename p "work/twin" "/tmp/work/moved")
                      (let ((target (process-readlink p "work/link"))
                            (through (process-stat p "work/link"))
                            (link (process-lstat p "work/link")))
                        (unless (and (string= target "data") (eq (guest-stat-type through) :file)
                                     (eq (guest-stat-type link) :symlink) (= (guest-stat-nlink through) 2))
                          (error "link to ~s, through it ~s, itself ~s" target through link)))
                      (let ((when 981173106))   ; 2001-02-03 04:05:06 UTC
                        (process-chtimes p "work/data" nil when)
                        (unless (= (guest-stat-mtime (process-stat p "work/data")) when) (error "modification time")))
                      (let* ((dir (process-open p "/tmp/work"))
                             (names (sort (mapcar (lambda (e)
                                                    (format nil "~a:~(~a~):~d" (dir-entry-name e) (dir-entry-type e)
                                                            (guest-stat-size (dir-entry-info e))))
                                                  (guest-file-read-dir dir))
                                          #'string<)))
                        (unless (equal names '("data:file:8" "link:symlink:4" "moved:file:8")) (error "entries ~s" names))
                        (when (guest-file-read-dir dir 1) (error "entries past the end"))
                        (guest-file-close dir))
                      (unless (error-is (failure (process-remove p "work")) :enotempty) (error "remove of a full directory"))
                      (unless (error-is (failure (process-unlink p "work")) :eisdir) (error "unlink of a directory"))
                      (unless (error-is (failure (process-rmdir p "work/data")) :enotdir) (error "rmdir of a file"))
                      (unless (error-is (failure (process-open-file p "work/link" (logior +o-rdonly+ +o-nofollow+))) :eloop)
                        (error "open of a link not to be followed"))
                      (dolist (name '("work/data" "work/link" "work/moved" "work")) (process-remove p name))
                      (unless (error-is (failure (process-stat p "work")) :not-exist) (error "stat of the removed directory"))
                      0)))
    (check "the host program changed the guest's files and left /tmp empty" (string= (output m "cd /tmp && hosted && ls -A /tmp") ""))))

(deftest test-host-program-reads-a-large-directory-and-file "program"
  (with-test-machine (m :programs
                   (hosted-program
                    (lambda (p)
                      (let ((dir (process-open p "/tmp/many")) (count 0))
                        (loop for entries = (guest-file-read-dir dir 100) while entries do (incf count (length entries)))
                        (let* ((f (process-open p "/tmp/big")) (size (length (guest-file-read-all f)))
                               (out (process-open-file p "/tmp/copy" (logior +o-wronly+ +o-create+) #o644))
                               (data (make-array (* 7 (ash 1 19)) :element-type '(unsigned-byte 8))))
                          (dotimes (i (length data)) (setf (aref data i) (+ 97 (mod i 7))))
                          (guest-file-write out data)
                          (say p "~d entries, ~d bytes~%" count size)))
                      0)))
    (check "a large directory and file"
           (string= (output m "mkdir /tmp/many && cd /tmp/many && for i in $(seq 3000); do : > \"a-rather-long-name-of-a-file-number-$i\"; done
		dd if=/dev/zero of=/tmp/big bs=1M count=3 2>/dev/null; hosted; wc -c < /tmp/copy; tail -c 7 /tmp/copy")
                    (format nil "3000 entries, 3145728 bytes~%3670016~%abcdefg")))))

(deftest test-host-program-has-the-permissions-of-its-process "program"
  (let ((path (sb-ext:posix-getenv "LINUX_TEST_IMAGE")))
    (if (not (and path (plusp (length path))))
        (progn (incf *skipped*) (format t "~&skip TestHostProgramHasThePermissionsOfItsProcess: LINUX_TEST_IMAGE is unset~%"))
        (with-test-machine (m :image (open-image-file path)
                         :programs (hosted-program
                                    (lambda (p)
                                      (let ((create (failure (process-open-file p "/etc/owned-by-root" (logior +o-wronly+ +o-create+) #o644)))
                                            (secret (failure (process-open p "/etc/shadow"))))
                                        (say p "uid:~d create:~a read:~a~%" (process-uid p)
                                             (error-is create :permission) (error-is secret :permission))
                                        0))))
          (check "as the default user" (string= (sh m "id -u; hosted") (nl "1000" "uid:1000 create:T read:T")))
          (check "as root" (string= (output m "hosted && ls /etc/owned-by-root")
                                    (nl "uid:0 create:NIL read:NIL" "/etc/owned-by-root")))))))

(deftest test-killed-host-program-is-cancelled "program"
  (let ((started (sb-thread:make-semaphore)) (ended nil) (done (sb-thread:make-semaphore)))
    (with-test-machine (m :programs (hosted-program
                                (lambda (p)
                                  (sb-thread:signal-semaphore started)
                                  (process-wait-gone p)
                                  (setf ended (failure (guest-file-write (process-stdout p) "late")))
                                  (sb-thread:signal-semaphore done)
                                  0)))
      (let ((exec (spawn (lambda () (failure (machine-exec m '("hosted") :timeout 3))))))
        (sb-thread:wait-on-semaphore started)
        (check "the exec of the program past its deadline" (error-is (join exec) :deadline))
        (check "the host program was cancelled" (sb-thread:wait-on-semaphore done :timeout 30))
        (check "a write of a program whose process is gone" (error-is ended :gone))))))

(deftest test-closed-machine-cancels-its-host-programs "program"
  (let* ((started (sb-thread:make-semaphore)) (ended (sb-thread:make-semaphore))
         (m (boot-machine :programs (hosted-program
                                     (lambda (p)
                                       (sb-thread:signal-semaphore started)
                                       (process-wait-gone p)
                                       (sb-thread:signal-semaphore ended)
                                       0)))))
    (let ((exec (spawn (lambda () (failure (machine-exec m '("hosted")))))))
      (sb-thread:wait-on-semaphore started)
      (machine-close m)
      (check "the host program does not outlive its machine" (sb-thread:wait-on-semaphore ended :timeout 30))
      (check "the exec of the program is stopped" (error-is (join exec) :stopped)))))

(deftest test-max-host-programs "program"
  (let ((release (sb-thread:make-semaphore)) (running (sb-thread:make-semaphore)))
    (with-test-machine (m :max-host-programs 2
                     :programs (hosted-program
                                (lambda (p)
                                  (declare (ignore p))
                                  (sb-thread:signal-semaphore running)
                                  (sb-thread:wait-on-semaphore release)
                                  0)))
      (let ((runs (loop repeat 2 collect (spawn (lambda () (machine-exec m '("hosted") :timeout 120))))))
        (sb-thread:wait-on-semaphore running :n 2)
        (let ((r (machine-exec m '("hosted") :timeout 120)))
          (check "a host program over the limit"
                 (and (= (exec-result-exit-code r) 126) (search "MaxHostPrograms" (exec-result-stderr r)))))
        (sb-thread:signal-semaphore release 2)
        (dolist (f runs) (check "a host program within the limit" (= 0 (exec-result-exit-code (join f))))))
      (sb-thread:signal-semaphore release 1)
      (check "a host program after the others ended" (= 0 (exec-result-exit-code (machine-exec m '("hosted") :timeout 120)))))))

(deftest test-file-that-is-no-host-program "program"
  (with-test-machine (m :programs (hosted-program (lambda (p) (declare (ignore p)) 0)))
    (dolist (script '("printf '\\177go-linux-program\\n/usr/bin/other\\n' > /tmp/own; chmod +x /tmp/own; /tmp/own"
                      "{ printf '\\177go-linux-program\\n'; dd if=/dev/zero bs=1k count=64 2>/dev/null; } > /tmp/large; chmod +x /tmp/large; /tmp/large"))
      (let ((r (exec-sh m script)))
        (check (format nil "~a is refused" script)
               (and (= (exec-result-exit-code r) 126)
                    (search "not a program of this machine's host" (exec-result-stderr r))))))
    (check "a copy of the program's file is the program" (string= (sh m "cp /usr/bin/hosted /tmp/copy && /tmp/copy && echo ran") (nl "ran")))))

(deftest test-program-file-replaces-what-is-at-its-path "program"
  (with-test-machine (m :programs (list (make-program :path "/bin/hostname" :run (lambda (p) (say p "from the host~%") 0))
                                   (make-program :path "/opt/tools/bin/deep" :run (lambda (p) (declare (ignore p)) 3))))
    (check "programs at an existing path and in a new directory"
           (string= (sh m "hostname; busybox true && echo busybox works; /opt/tools/bin/deep; echo $?")
                    (nl "from the host" "busybox works" "3")))))

(deftest test-host-program-runs-wherever-its-process-has-its-root "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (say p "dir=~a inside:~a outside:~a~%" (process-dir p)
                                     (not (failure (process-stat p "/only-here")))
                                     (not (failure (process-stat p "/usr/bin/hosted"))))
                                0)))
    (check "a host program in a chroot"
           (string= (output m "mkdir /tmp/root && cp /usr/bin/hosted /tmp/root/hosted && touch /tmp/root/only-here && chroot /tmp/root /hosted")
                    (nl "dir=/ inside:T outside:NIL")))))

(deftest test-program-policy-is-validated-before-boot "program"
  (let ((run (lambda (p) (declare (ignore p)) 0)))
    (loop for (name programs) in (list (list "a relative path" (list (make-program :path "bin/tool" :run run)))
                                       (list "the root" (list (make-program :path "/" :run run)))
                                       (list "no run" (list (make-program :path "/bin/tool")))
                                       (list "a path twice" (list (make-program :path "/bin/tool" :run run)
                                                                  (make-program :path "/bin/../bin/tool" :run run))))
          do (let ((m nil))
               (check (format nil "New refuses ~a" name)
                      (handler-case (progn (setf m (boot-machine :programs programs)) nil)
                        (linux-error () t)))
               (when m (machine-close m))))))

(deftest test-host-program-that-signals-exits-with-70 "program"
  ;; CL only: a run that signals ends its process with code 70 and the condition on its standard error.
  (with-test-machine (m :programs (hosted-program (lambda (p) (declare (ignore p)) (error "broken on purpose"))))
    (let ((r (machine-exec m '("hosted") :timeout 120)))
      (check "the exit code and the message"
             (and (= (exec-result-exit-code r) 70) (search "/usr/bin/hosted: broken on purpose" (exec-result-stderr r)))))
    (check "the machine serves programs after it" (= 70 (exec-result-exit-code (machine-exec m '("hosted") :timeout 120))))))

(deftest test-host-program-sets-modes-and-owners "program"
  (let ((got (hosted (lambda (p)
                       (flet ((show (name)
                                (let ((st (process-lstat p name)))
                                  (say p "~a ~(~a~) ~o ~d:~d~%" name (guest-stat-type st) (guest-stat-perm st)
                                       (guest-stat-uid st) (guest-stat-gid st)))))
                         (process-chdir p "/tmp")
                         (say p "umask ~4,'0o~%" (process-umask p #o027))
                         (let ((private (process-open-file p "private" (logior +o-wronly+ +o-create+ +o-excl+) #o600))
                               (shared (process-open-file p "shared" (logior +o-wronly+ +o-create+ +o-excl+) #o666)))
                           (process-mkdir p "dir" #o1777)
                           (mapc #'show '("private" "shared" "dir"))
                           ;; The owner first: the kernel drops the setuid bit of a file whose owner changes.
                           (process-chown p "private" 123 456)
                           (process-chmod p "private" #o4755)
                           (guest-file-chmod shared #o604)
                           (guest-file-chown shared -1 7)
                           (process-symlink p "dir" "link")
                           (process-lchown p "link" 5 6)
                           (process-chown p "link" 8 -1)
                           (mapc #'show '("private" "shared" "dir" "link"))
                           (unless (error-is (failure (process-chmod p "absent" #o600)) :not-exist) (error "chmod of an absent file"))
                           (guest-file-close private)
                           (guest-file-close shared)))))))
    (check "modes and owners"
           (string= got (nl "umask 0022" "private file 600 0:0" "shared file 640 0:0" "dir directory 1750 0:0"
                            "private file 4755 123:456" "shared file 604 0:7" "dir directory 1750 8:0" "link symlink 777 5:6")))))

(deftest test-host-program-knows-who-its-process-is "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (say p "pid:~a parent:~d uid:~d gid:~d~%"
                                     (string= (process-readlink p "/proc/self") (princ-to-string (process-pid p)))
                                     (process-parent-pid p) (process-uid p) (process-gid p))
                                0)))
    (let* ((got (output m "hosted > /tmp/out; echo \"parent:$$\" | cat - /tmp/out"))
           (nl1 (position #\Newline got)))
      (check "as root, started by the shell"
             (and nl1 (string= (subseq got (1+ nl1))
                               (format nil "pid:T ~a uid:0 gid:0~%" (subseq got 0 nl1))))))))

(deftest test-host-program-changes-its-working-directory "program"
  (check "the working directory and its children"
         (string= (hosted (lambda (p)
                            (process-mkdir p "/tmp/work" #o755)
                            (process-chdir p "/tmp/work")
                            (let ((dir (process-dir p))
                                  (f (process-open-file p "here" (logior +o-wronly+ +o-create+) #o644)))
                              (child-wait (process-start p '("ls" "/tmp/work")))
                              (child-wait (process-start p '("pwd")))
                              (say p "dir=~a~%" dir)
                              (unless (error-is (failure (process-chdir p "/tmp/absent")) :not-exist) (error "chdir to an absent directory"))
                              (guest-file-close f))))
                  (nl "here" "/tmp/work" "dir=/tmp/work"))))

(deftest test-host-program-starts-guest-programs "program"
  (check "children"
         (string= (hosted (lambda (p)
                            (let ((out (process-stdout p)))
                              (multiple-value-bind (in-read in-write) (process-pipe p)
                                (multiple-value-bind (out-read out-write) (process-pipe p)
                                  (let ((child (process-start p '("sh" "-c" "tr a-z A-Z; echo \"$GREETING from $PWD\"; echo to stderr >&2; exit 3")
                                                              :env '("PATH=/usr/bin:/bin" "GREETING=hello") :dir "/tmp"
                                                              :stdin in-read :stdout out-write :stderr out)))
                                    (guest-file-close in-read)
                                    (guest-file-close out-write)
                                    (guest-file-write in-write (nl "piped in"))
                                    (guest-file-close in-write)
                                    (let ((said (str (guest-file-read-all out-read)))
                                          (e (failure (child-wait child))))
                                      (say p "~aexit code ~d~%" said (exit-error-code e)))
                                    (unless (error-is (failure (child-wait child)) :echild) (error "second wait")))))
                              (let ((sleeper (process-start p '("sleep" "1000"))))
                                (process-stat p (format nil "/proc/~d" (child-pid sleeper)))
                                (child-signal sleeper "TERM")
                                (say p "signal ~d~%" (exit-error-signal (failure (child-wait sleeper)))))
                              (say p "absent: ~a~%" (error-is (failure (process-start p '("no-such-program"))) :not-exist))
                              (say p "not executable: ~a~%" (error-is (failure (process-start p '("/etc/passwd"))) :permission))
                              (say p "nothing: ~a~%" (error-is (failure (process-start p '())) :not-exist)))))
                  (nl "to stderr" "PIPED IN" "hello from /tmp" "exit code 3" "signal 15" "absent: T" "not executable: T" "nothing: T"))))

(deftest test-host-program-starts-a-host-program "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (if (rest (process-args p))
                                    (progn (say p "inner ~a~%" (second (process-args p))) 5)
                                    (let ((e (failure (child-wait (process-start p '("/usr/bin/hosted" "called"))))))
                                      (say p "outer saw ~a~%" e)
                                      0)))))
    (check "a host program started by a host program" (string= (output m "hosted") (nl "inner called" "outer saw exit status 5")))))

(deftest test-host-program-waits-without-holding-up-its-other-operations "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (let ((input (spawn (lambda () (str (guest-file-read-all (process-stdin p)))))))
                                  ;; While the read waits for input that has not come, the other operations go on.
                                  (dotimes (i 50) (process-stat p "/"))
                                  (say p "ready~%")
                                  (say p "input=~a~%" (join input))
                                  0))))
    (let* ((c (machine-command m "hosted"))
           (stdin (cmd-stdin-pipe c)) (stdout (cmd-stdout-pipe c))
           (line (make-array 6 :element-type '(unsigned-byte 8))))
      (cmd-start c)
      (let ((got 0))
        (loop while (< got 6) do (let ((n (bpipe-read-some stdout line got 6))) (when (zerop n) (return)) (incf got n))))
      ;; Only now does the read get its input.
      (bpipe-write stdin (utf8 "typed late"))
      (bpipe-close-write stdin)
      (let ((rest (str (bpipe-read-all stdout))))
        (cmd-wait c)
        (check "a read that waits beside other operations"
               (string= (concatenate 'string (str line) rest) (nl "ready" "input=typed late")))))))

(deftest test-host-program-dials-through-the-guest "program"
  ;; In place of TestHostProgramDialsThroughTheGuestsNetwork (no guest network yet): the guest's loopback and a
  ;; unix path with nothing listening.
  (check "connections the guest makes"
         (string= (hosted (lambda (p)
                            (let ((server (process-start p '("sh" "-c" "echo hello from the guest | nc -l -p 9999"))))
                              (let ((conn (loop repeat 100
                                                thereis (handler-case (process-dial p "tcp" "127.0.0.1:9999" :timeout 5)
                                                          (linux-error () (sleep 0.05) nil)))))
                                (say p "~a" (str (guest-file-read-all conn)))
                                (guest-file-close conn))
                              (child-wait server)
                              (say p "no listener: ~a~%" (error-is (failure (process-dial p "unix" "/tmp/absent")) :not-exist))
                              (say p "unknown network: ~a~%" (and (failure (process-dial p "no-such-network" "x")) t)))))
                  (nl "hello from the guest" "no listener: T" "unknown network: T"))))

(deftest test-host-program-gets-the-kernels-errors "program"
  (check "errors of the guest's kernel"
         (string= (hosted (lambda (p)
                            (let ((file (process-open-file p "/tmp/file" (logior +o-wronly+ +o-create+) #o644))
                                  (buf (make-array 8 :element-type '(unsigned-byte 8))))
                              (say p "readlink of a file: ~a~%" (error-is (failure (process-readlink p "/tmp/file")) :einval))
                              (say p "read of a file open for writing: ~a~%" (error-is (failure (guest-file-read file buf)) :ebadf))
                              (say p "read at an offset: ~a~%" (error-is (failure (guest-file-read-at file buf 0)) :ebadf))
                              (say p "entries of a file: ~a~%" (error-is (failure (guest-file-read-dir file)) :enotdir))
                              (say p "seek in a pipe: ~a~%" (error-is (failure (guest-file-seek (process-stdin p) 0)) :espipe))
                              (guest-file-close file)
                              (say p "write to a closed file: ~a~%" (error-is (failure (guest-file-write file "late")) :closed))
                              (say p "stat of a closed file: ~a~%" (error-is (failure (guest-file-stat file)) :closed))
                              (say p "a path too long: ~a~%"
                                   (error-is (failure (process-stat p (with-output-to-string (s) (dotimes (i 3000) (write-string "a/" s)))))
                                             :enametoolong)))))
                  (nl "readlink of a file: T" "read of a file open for writing: T" "read at an offset: T"
                      "entries of a file: T" "seek in a pipe: T" "write to a closed file: T" "stat of a closed file: T"
                      "a path too long: T"))))

(deftest test-host-program-has-many-requests-waiting "program"
  (check "many waiting reads"
         (string= (hosted (lambda (p)
                            (let* ((pipes (loop repeat 20 collect (multiple-value-list (process-pipe p))))
                                   (reads (loop for (r) in pipes for i from 0
                                                collect (let ((r r) (i i))
                                                          (spawn (lambda () (format nil "~d:~a" i (str (guest-file-read-all r)))))))))
                              ;; While they wait the process still answers.
                              (process-stat p "/")
                              (loop for i from 19 downto 0
                                    do (let ((w (second (nth i pipes))))
                                         (guest-file-write w (format nil "for ~d" i))
                                         (guest-file-close w)))
                              (loop for f in reads for i from 0
                                    do (unless (string= (join f) (format nil "~d:for ~d" i i)) (error "read ~d" i)))
                              (say p "all read~%"))))
                  (nl "all read"))))

(deftest test-host-program-gets-errors-of-what-it-asks "program"
  (check "the errors"
         (string= (hosted (lambda (p)
                            (process-mkdir p "/tmp/dir" #o755)
                            (let ((child (process-start p '("/bin/true"))))
                              (child-wait child)
                              (child-wait (process-start p '("/bin/mkfifo" "/tmp/fifo")))
                              (let ((no-reader (failure (process-open-file p "/tmp/fifo" (logior +o-wronly+ +o-nonblock+))))
                                    (dial (failure (process-dial p "tcp" (format nil "127.0.0.1:1~c" (code-char 0)) :timeout 1)))
                                    (big (make-string (ash 2 20) :initial-element #\a))
                                    (nul (code-char 0)))
                                (loop for (what e want)
                                        in (list (list "a pipe without a reader" no-reader 6)
                                                 (list "stat of an empty path" (failure (process-stat p "")) :not-exist)
                                                 (list "stat of a path with a NUL" (failure (process-stat p (format nil "/tmp~c" nul))) :invalid)
                                                 (list "stat of a path too long" (failure (process-stat p (make-string 5000 :initial-element #\a))) :enametoolong)
                                                 (list "mkdir where a directory is" (failure (process-mkdir p "/tmp/dir" #o755)) :exist)
                                                 (list "rename of a missing file" (failure (process-rename p "/tmp/absent" "/tmp/other")) :not-exist)
                                                 (list "rename to an empty path" (failure (process-rename p "/tmp/dir" "")) :not-exist)
                                                 (list "link from a path with a NUL" (failure (process-link p (format nil "/tmp/dir~c" nul) "/tmp/other")) :invalid)
                                                 (list "symlink to a path with a NUL" (failure (process-symlink p (format nil "/tmp~c" nul) "/tmp/link")) :invalid)
                                                 (list "symlink at an empty path" (failure (process-symlink p "/tmp" "")) :not-exist)
                                                 (list "symlink where a directory is" (failure (process-symlink p "/tmp" "/tmp/dir")) :exist)
                                                 (list "symlink to a target too long" (failure (process-symlink p (make-string 5000 :initial-element #\a) "/tmp/long")) :enametoolong)
                                                 (list "start with arguments larger than a request" (failure (process-start p (list "/bin/echo" big))) :e2big)
                                                 (list "dial of an address larger than a request" (failure (process-dial p "tcp" (concatenate 'string big ":1"))) :e2big)
                                                 (list "stat after the refusals" (failure (process-stat p "/tmp/absent")) :not-exist)
                                                 (list "dial of an address with a NUL" dial :einval)
                                                 (list "start of a program with a NUL" (failure (process-start p (list "/bin/echo" (format nil "a~cb" nul)))) :invalid)
                                                 (list "start in a directory with a NUL" (failure (process-start p '("/bin/true") :dir (format nil "/~c" nul))) :invalid)
                                                 (list "signal to a child already waited for" (failure (child-signal child 15)) :esrch))
                                      do (unless (if (integerp want)
                                                     (loop for c = e then (linux-error-cause c) while c
                                                           thereis (and (typep c 'errno) (= (errno-number c) want)
                                                                        (string= (princ-to-string c) "Linux error 6")))
                                                     (error-is e want))
                                           (say p "~a: ~a~%" what e)))))
                            (say p "done~%")))
                  (nl "done"))))

(deftest test-host-program-syncs-files-and-changes-a-links-times "program"
  (check "sync, a link's times, a removed working directory"
         (string= (hosted (lambda (p)
                            (let ((file (process-open-file p "/tmp/file" (logior +o-wronly+ +o-create+) #o644))
                                  (mtime 1100000000))
                              (guest-file-write file (nl "synced"))
                              (guest-file-sync file)
                              (guest-file-close file)
                              (process-symlink p "file" "/tmp/link")
                              (process-lchtimes p "/tmp/link" nil mtime)
                              (let ((link (process-lstat p "/tmp/link")) (target (process-stat p "/tmp/link")))
                                (process-mkdir p "/tmp/gone" #o755)
                                (process-chdir p "/tmp/gone")
                                (process-remove p "/tmp/gone")
                                (say p "~a link:~a target:~a removed:~a~%" (guest-file-name file)
                                     (= (guest-stat-mtime link) mtime) (= (guest-stat-mtime target) mtime)
                                     (error-is (failure (process-dir p)) :not-exist))))))
                  (nl "/tmp/file link:T target:NIL removed:T"))))

(deftest test-host-program-reads-every-kind-of-file "program"
  (with-test-machine (m :programs (hosted-program
                              (lambda (p)
                                (let* ((dir (process-open p "/tmp/kinds")) (entries (guest-file-read-dir dir)))
                                  (process-remove p "/tmp/kinds/removed")
                                  (dolist (e entries)
                                    (let ((info (failure-or-value (dir-entry-info e))))
                                      (if (string= (dir-entry-name e) "removed")
                                          (unless (error-is info :not-exist) (error "info of a removed entry: ~a" info))
                                          (say p "~a ~(~a ~a~)~%" (dir-entry-name e) (dir-entry-type e) (guest-stat-type info)))))
                                  (guest-file-close dir))
                                0)))
    (check "the kinds of files"
           (string= (output m "mkdir /tmp/kinds && cd /tmp/kinds && mkfifo fifo && mknod block b 7 0 && mknod char c 1 3 && touch removed && hosted | sort")
                    (nl "block block-device block-device" "char char-device char-device" "fifo fifo fifo")))))

(deftest test-process-is-gone-when-its-program-returns "program"
  (let ((kept nil))
    (with-test-machine (m :programs (hosted-program (lambda (p) (setf kept p) 0)))
      (check "the host program" (= 0 (exec-result-exit-code (machine-exec m '("hosted") :timeout 120))))
      (check "the process is gone" (process-wait-gone kept :timeout 30))
      (loop for (name e) in (list (list "dir" (failure (process-dir kept)))
                                  (list "umask" (failure (process-umask kept #o022)))
                                  (list "pipe" (failure (process-pipe kept)))
                                  (list "stat" (failure (process-stat kept "/")))
                                  (list "start" (failure (process-start kept '("/bin/true"))))
                                  (list "dial" (failure (process-dial kept "tcp" "127.0.0.1:1"))))
            do (check (format nil "~a of a gone process" name) (error-is e :gone))))))

;;; ---- fs_test.go, fs_links_test.go: machine-fs ----

(defmacro with-fs ((f m) &body body)
  `(let ((,f (machine-fs ,m :timeout 120)))
     (unwind-protect (progn ,@body) (guest-fs-close ,f))))

(deftest test-fs-reads-and-writes-the-guests-files "fs"
  (with-test-machine (m)
    (with-fs (f m)
      (fs-mkdir f "tmp/from-host" #o755)
      (fs-write-file f "tmp/from-host/greeting" (utf8 (nl "hello from Lisp")) #o644)
      (check "the guest reads"
             (string= (sh m "cat /tmp/from-host/greeting; echo made by the guest > /tmp/from-guest; mkdir -p /tmp/tree/sub; echo a > /tmp/tree/a; echo b > /tmp/tree/sub/b; ln -s a /tmp/tree/to-a")
                      (nl "hello from Lisp")))
      (check "the host reads" (string= (str (fs-open-file f "tmp/from-guest")) (nl "made by the guest")))
      ;; In place of fstest.TestFS
      (check "the tree's entries"
             (equal (mapcar (lambda (i) (list (file-info-name i) (file-info-type i))) (fs-read-dir f "tmp/tree"))
                    '(("a" :file) ("sub" :directory) ("to-a" :symlink))))
      (check "the listing and stat agree"
             (equalp (fs-stat f "tmp/tree/a") (find "a" (fs-read-dir f "tmp/tree") :key #'file-info-name :test #'string=)))
      (check "sub/b" (string= (str (fs-open-file f "tmp/tree/sub/b")) (nl "b")))
      (check "read-link" (string= (fs-read-link f "tmp/tree/to-a") "a"))
      (check "stat of a link is the link" (eq (file-info-type (fs-stat f "tmp/tree/to-a")) :symlink))
      (check "guest-fs-stat follows it" (eq (guest-stat-type (guest-fs-stat f "tmp/tree/to-a")) :file))
      (fs-rename f "tmp/from-guest" "tmp/renamed")
      (fs-remove f "tmp/renamed")
      (check "a removed file is gone" (/= 0 (exec-result-exit-code (exec-sh m "ls /tmp/renamed /tmp/from-guest"))))
      (check "a missing file" (error-is (failure (fs-open-file f "tmp/missing")) :not-exist))
      (let ((e (failure (fs-stat f "tmp/missing"))))
        (check "a missing file's error names it" (and (typep e 'path-error) (string= (path-error-path e) "tmp/missing"))))
      (check "a rooted name" (error-is (failure (fs-open-file f "/etc/passwd")) :invalid))
      (check "the guest-fs's program file is gone from the guest"
             (/= 0 (exec-result-exit-code (exec-sh m "ls -a / | grep go-linux-fs")))))))

(deftest test-fs-close "fs"
  ;; The closes of TestFSCloseAndMount; test-a-machine-mounts-anothers-files has its mount
  (with-test-machine (m)
    (sh m "echo shared > /tmp/note")
    (let ((f (machine-fs m :timeout 120)))
      (check "read before close" (string= (str (fs-open-file f "tmp/note")) (nl "shared")))
      (guest-fs-close f)
      (guest-fs-close f)
      (check "after close" (error-is (failure (fs-open-file f "tmp/note")) :gone)))))

(deftest test-fs-refuses-what-is-no-io-fs-name "fs"
  (with-test-machine (m)
    (with-fs (f m)
      (dolist (bad '("/etc/passwd" "tmp/../etc/passwd"))
        (loop for (name e) in (list (list "stat" (failure (fs-stat f bad)))
                                    (list "guest-fs-stat" (failure (guest-fs-stat f bad)))
                                    (list "read-link" (failure (fs-read-link f bad)))
                                    (list "read-dir" (failure (fs-read-dir f bad)))
                                    (list "open-file" (failure (fs-open-file f bad)))
                                    (list "write-file" (failure (fs-write-file f bad (utf8 "") #o644)))
                                    (list "mkdir" (failure (fs-mkdir f bad #o755)))
                                    (list "remove" (failure (fs-remove f bad)))
                                    (list "rename from" (failure (fs-rename f bad "tmp/to")))
                                    (list "rename to" (failure (fs-rename f "tmp" bad)))
                                    (list "symlink at" (failure (fs-symlink f "tmp" bad)))
                                    (list "link from" (failure (fs-link f bad "tmp/to")))
                                    (list "link to" (failure (fs-link f "etc/passwd" bad)))
                                    (list "chmod" (failure (fs-chmod f bad #o644)))
                                    (list "chtimes" (failure (fs-chtimes f bad 0 0))))
              do (check (format nil "~a of ~s" name bad) (error-is e :invalid)))))))

(deftest test-fs-makes-links-and-changes-modes-and-times "fs"
  ;; The machine also serves a host program: the guest-fs's process and the program's are served side by side.
  (with-test-machine (m :programs (hosted-program (lambda (p) (declare (ignore p)) 3)))
    (with-fs (f m)
      (fs-write-file f "tmp/file" (utf8 (nl "content")) #o644)
      (fs-mkdir f "tmp/dir" #o755)
      (fs-write-file f "tmp/dir/entry" (utf8 "") #o644)
      (fs-symlink f "file" "tmp/link")
      (fs-symlink f "absent" "tmp/dangling")
      (fs-link f "tmp/file" "tmp/second")
      (fs-chmod f "tmp/file" #o600)
      (let ((atime 1000000000) (mtime (+ 1200000000 1/2000000)))
        (fs-chtimes f "tmp/second" atime mtime)
        (check "the guest sees"
               (string= (output m "stat -c '%h %a %X %Y' /tmp/file; readlink /tmp/link; cat /tmp/link; hosted; echo $?")
                        (nl "2 600 1000000000 1200000000" "file" "content" "3")))
        (let ((st (guest-fs-stat f "tmp/link")))
          (check "stat through the link" (and (= (guest-stat-mtime st) mtime) (= (guest-stat-perm st) #o600))))
        (loop for (name e want)
                in (list (list "symlink where a file is" (failure (fs-symlink f "file" "tmp/second")) :exist)
                         (list "link of a missing file" (failure (fs-link f "tmp/absent" "tmp/third")) :not-exist)
                         (list "chmod of a missing file" (failure (fs-chmod f "tmp/absent" #o644)) :not-exist)
                         (list "chtimes of a missing file" (failure (fs-chtimes f "tmp/absent" atime mtime)) :not-exist)
                         (list "read-dir of a missing dir" (failure (fs-read-dir f "tmp/absent")) :not-exist)
                         (list "write-file in a missing dir" (failure (fs-write-file f "tmp/absent/file" (utf8 "") #o644)) :not-exist)
                         (list "mkdir where a directory is" (failure (fs-mkdir f "tmp" #o755)) :exist)
                         (list "rename of a missing file" (failure (fs-rename f "tmp/absent" "tmp/other")) :not-exist)
                         (list "remove of a directory with entries" (failure (fs-remove f "tmp/dir")) :enotempty)
                         (list "stat of a missing file" (failure (fs-stat f "tmp/absent")) :not-exist)
                         (list "read-link of what is no link" (failure (fs-read-link f "tmp/file")) :einval)
                         (list "open-file of a missing file" (failure (fs-open-file f "tmp/absent")) :not-exist)
                         (list "remove of a missing file" (failure (fs-remove f "tmp/absent")) :not-exist)
                         (list "link where a file is" (failure (fs-link f "tmp/file" "tmp/second")) :exist)
                         (list "stat through a link to absent" (failure (guest-fs-stat f "tmp/dangling")) :not-exist))
              do (check name (error-is e want)))
        (let ((e (failure (fs-chmod f "tmp/absent" #o644))))
          (check "the error of chmod names the io/fs name" (and (typep e 'path-error) (string= (path-error-path e) "tmp/absent"))))))))

(deftest test-dir-entries-outlive-their-directory "fs"
  ;; TestFSDirEntriesOutliveTheirDirectory, through the process: the entries of a closed directory are described by
  ;; their path, whatever its descriptor has become since.
  (with-test-machine (m)
    (with-fs (f m)
      (let ((p (guest-fs-process f)))
        (fs-mkdir f "tmp/d" #o755) (fs-write-file f "tmp/d/f" (utf8 "abc") #o644)
        (fs-mkdir f "tmp/e" #o755) (fs-write-file f "tmp/e/f" (utf8 "abcdef") #o644)
        (let* ((dir (process-open p "/tmp/d")) (entries (guest-file-read-dir dir)))
          (guest-file-close dir)
          (let ((other (process-open p "/tmp/e")))
            (let ((info (dir-entry-info (first entries))))
              (check "tmp/d/f described after its directory was closed"
                     (and (string= (guest-stat-name info) "f") (= (guest-stat-size info) 3))))
            (guest-file-close other)))))))

(deftest test-host-program-dir-entries-of-a-path-through-a-link "fs"
  (let ((got (hosted (lambda (p)
                       (dolist (dir '("/tmp/a" "/tmp/a/real" "/tmp/a/real/sub" "/tmp/b")) (process-mkdir p dir #o755))
                       (let ((file (process-open-file p "/tmp/a/real/file" (logior +o-wronly+ +o-create+) #o644)))
                         (guest-file-write file "sixsix")
                         (guest-file-close file))
                       (process-symlink p "/tmp/a/real/sub" "/tmp/b/link")
                       (let* ((dir (process-open p "/tmp/b/link/..")) (entries (guest-file-read-dir dir)))
                         (guest-file-close dir)
                         (dolist (e entries)
                           (let ((info (dir-entry-info e)))
                             (say p "~a ~a ~d~%" (guest-stat-name info) (eq (guest-stat-type info) :directory)
                                  (if (eq (guest-stat-type info) :directory) 0 (guest-stat-size info))))))))))
    (check "the entries of /tmp/b/link/.."
           (equal (sort (remove "" (uiop:split-string got :separator '(#\Newline)) :test #'string=) #'string<)
                  '("file NIL 6" "sub T 0")))))

(deftest test-host-program-closed-file-and-open-directory "fs"
  (check "the entries of a directory opened by a relative name"
         (string= (hosted (lambda (p)
                            (dolist (dir '("/tmp/a" "/tmp/a/sub")) (process-mkdir p dir #o755))
                            (let ((file (process-open-file p "/tmp/a/sub/f" (logior +o-wronly+ +o-create+) #o644)))
                              (guest-file-write file "five!")
                              (guest-file-close file)
                              (unless (error-is (failure (guest-file-write file "x")) :closed) (error "a write to a closed file"))
                              (unless (error-is (failure (guest-file-close file)) :closed) (error "a second close")))
                            (process-chdir p "/tmp/a")
                            (let ((dir (process-open p "sub")))
                              (process-chdir p "/")
                              (dolist (e (guest-file-read-dir dir))
                                (let ((info (dir-entry-info e)))
                                  (say p "~a ~d~%" (guest-stat-name info) (guest-stat-size info))))
                              (guest-file-close dir))))
                  (nl "f 5"))))

(deftest test-fs-name-that-starts-with-a-dot "fs"
  (with-test-machine (m)
    (with-fs (f m)
      (fs-write-file f ".dotted" (utf8 (nl "dot")) #o644)
      (check "what the guest has at /.dotted" (string= (sh m "cat /.dotted; if [ -e /dotted ]; then echo wrong; fi") (nl "dot")))
      (check "a read of .dotted" (string= (str (fs-open-file f ".dotted")) (nl "dot"))))))

(deftest test-host-program-closed-standard-file "fs"
  (check "the file that took the closed standard error's descriptor"
         (string= (hosted (lambda (p)
                            (process-mkdir p "/tmp/dir" #o755)
                            (dolist (name '("/tmp/dir/a" "/tmp/dir/b"))
                              (guest-file-close (process-open-file p name (logior +o-wronly+ +o-create+) #o644)))
                            (let ((dir (process-open p "/tmp/dir")))
                              (guest-file-read-dir dir 1)
                              (guest-file-close dir)
                              (unless (error-is (failure (guest-file-read-dir dir 1)) :closed) (error "entries of a closed directory")))
                            (guest-file-close (process-stderr p))
                            (let ((other (process-open-file p "/tmp/other" (logior +o-wronly+ +o-create+) #o644)))
                              (unless (error-is (failure (guest-file-write (process-stderr p) (nl "to stderr"))) :closed)
                                (error "a write to a closed standard error"))
                              (guest-file-close other))
                            (say p "~s~%" (str (guest-file-read-all (process-open p "/tmp/other"))))))
                  (nl "\"\""))))

(deftest test-host-program-cannot-give-a-child-another-processs-file "fs"
  (let ((others nil) (ready (sb-thread:make-semaphore)))
    (with-test-machine (m :programs (hosted-program
                                (lambda (p)
                                  (sb-thread:wait-on-semaphore ready)
                                  (say p "~a~%" (error-is (failure (process-start p '("/bin/true") :stdout others)) :ebadf))
                                  0)))
      (with-fs (f m)
        (setf others (process-open (guest-fs-process f) "/etc/passwd"))
        (sb-thread:signal-semaphore ready)
        (check "start with a file of another process is EBADF" (string= (output m "hosted") (nl "T")))
        (guest-file-close others)))))

(deftest test-guest-file-stream "fs"
  ;; CL only: a guest-file as a Lisp stream, in both directions and in characters and bytes.
  (check "format to stdout, read-line from stdin"
         (with-test-machine (m :programs (hosted-program
                                     (lambda (p)
                                       (let ((in (guest-file-stream (process-stdin p)))
                                             (out (guest-file-stream (process-stdout p))))
                                         (loop for line = (read-line in nil) while line
                                               do (format out "<~a>~%" (string-upcase line)))
                                         (write-byte 33 out)
                                         (finish-output out))
                                       0)))
           (string= (sh m "printf 'one\\nzwei ü\\n' | hosted") (format nil "<ONE>~%<ZWEI Ü>~%!"))))
  (check "UTF-8 in read-sequence, bad bytes, and a peeked character read again as bytes"
         (with-test-machine (m :programs (hosted-program
                                     (lambda (p)
                                       (let* ((in (guest-file-stream (process-stdin p)))
                                              (out (guest-file-stream (process-stdout p)))
                                              (text (make-string 3)))
                                         (read-sequence text in)
                                         (format out "~a|" text)
                                         (format out "~x|" (map 'list #'char-code (list (read-char in) (read-char in))))
                                         (read-char in)
                                         (peek-char nil in)
                                         (format out "~x|~a" (read-byte in) (read-line in))
                                         (finish-output out))
                                       0)))
           ;; "aüb", a lone continuation byte, a lead byte cut short by "x", then "éz": é is peeked and its first byte
           ;; read, so the line is its lone second byte and "z"
           (string= (sh m "printf 'a\\303\\274b\\200\\303x\\303\\251z\\n' | hosted")
                    (format nil "aüb|(FFFD FFFD)|C3|~az" (code-char #xfffd))))))

;;; ---- The Lisp-shaped layer (CL only) ----

(deftest test-octet-stream "api"
  ;; On bpipes, without a machine
  (let* ((p (make-bpipe)) (w (make-bpipe-stream p :direction :output)) (r (make-bpipe-stream p :direction :input)))
    (format w "zwei ü~%")
    (write-byte 7 w)
    (check "nothing is sent before finish-output" (not (listen r)))
    (close w)
    (check "close sends what was buffered" (string= (read-line r) "zwei ü"))
    (check "a byte after the line" (eql (read-byte r) 7))
    (check "then the end" (eq (read-char r nil :eof) :eof))
    (check "a closed stream is closed" (not (open-stream-p w)))
    (check "closing twice is nothing" (close w))
    (check "writing to it fails" (typep (failure (write-char #\a w)) 'stream-error)))
  (let* ((p (make-bpipe)) (r (make-bpipe-stream p :direction :input)))
    (bpipe-write p (sb-ext:string-to-octets "aéb" :external-format :utf-8))
    (bpipe-close-write p)
    (check "read-char decodes UTF-8" (char= (progn (read-char r) (peek-char nil r)) #\é))
    (let ((rest (make-array 3 :element-type '(unsigned-byte 8))))
      (check "a peeked character is read again as its bytes"
             (and (= (read-sequence rest r) 3) (equalp rest #(#xc3 #xa9 98))))))
  (let* ((p (make-bpipe)) (r (make-bpipe-stream p :direction :input)))
    (bpipe-write p (coerce #(255 65) '(vector (unsigned-byte 8))))
    (check "a bad byte reads as U+FFFD" (char= (peek-char nil r) (code-char #xfffd)))
    (check "and, peeked, is read again as the byte it was" (eql (read-byte r) 255))
    (check "read-char-no-hang: nothing yet" (progn (read-char r) (null (read-char-no-hang r nil :none))))
    (bpipe-close-write p)
    (check "read-char-no-hang: the end" (eq (read-char-no-hang r nil :eof) :eof)))
  (let* ((p (make-bpipe)) (w (make-bpipe-stream p :direction :output)))
    (write-sequence '(1 2 3) w)
    (close w)
    (check "write-sequence of a list" (equalp (bpipe-read-all p) #(1 2 3))))
  (check "a UTF-8 character cut at the end of the output is written as U+FFFD"
         (string= (with-output-to-string (out)
                    (multiple-value-bind (sink finish) (text-sink out)
                      (funcall sink (coerce #(65 #xe3 #x81) '(vector (unsigned-byte 8))) 0 3)
                      (funcall finish)))
                  (format nil "A~a" (code-char #xfffd))))
  (let ((p (make-bpipe)))
    (check "input and output directions"
           (let ((r (make-bpipe-stream p :direction :input)) (w (make-bpipe-stream p :direction :output)))
             (and (input-stream-p r) (not (output-stream-p r)) (output-stream-p w) (not (input-stream-p w)))))))

(deftest test-machine-run "api"
  (with-machine (m :memory-bytes (* 128 1024 1024) :console *console-log*)
    (check "machine-run returns output, error output and code"
           (equal (multiple-value-list (machine-run m '("sh" "-c" "echo out; echo err >&2")
                                                    :output :string :error-output :string))
                  (list (format nil "out~%") (format nil "err~%") 0)))
    (check ":lines and :input"
           (equal (machine-run m '("sort") :input (format nil "b~%a~%") :output :lines) '("a" "b")))
    (check ":input from a character stream and :output to one"
           (string= (with-output-to-string (out)
                      (with-input-from-string (in (format nil "grüß~%"))
                        (machine-run m '("cat") :input in :output out)))
                    (format nil "grüß~%")))
    (check "error-output :output to a stream: each output decoded on its own"
           (let ((text (with-output-to-string (out)
                         (machine-run m '("sh" "-c" "printf '\\303'; printf 'é' >&2; printf '\\274'")
                                      :output out :error-output :output))))
             ;; the ü of standard output, cut in two, is not mixed with the é of standard error
             (and (find #\é text) (find #\ü text) (not (find (code-char #xfffd) text)))))
    (check "error-output :output (the two pipes' order between them is not kept)"
           (member (machine-run m '("sh" "-c" "echo a; echo b >&2") :output :string :error-output :output)
                   (list (format nil "a~%b~%") (format nil "b~%a~%")) :test #'string=))
    (let ((e (failure (machine-run m '("sh" "-c" "echo why >&2; exit 3")))))
      (check "a nonzero status signals exit-error with the start of standard error"
             (and (typep e 'exit-error) (= (exit-error-code e) 3)
                  (string= (from-utf8 (exit-error-stderr e)) (format nil "why~%")))))
    (check "continue returns the values all the same"
           (equal (multiple-value-list
                   (handler-bind ((exit-error #'continue))
                     (machine-run m '("sh" "-c" "echo x; exit 3") :output :string)))
                  (list (format nil "x~%") nil 3)))
    (check "use-value returns the value given"
           (eq (handler-bind ((exit-error (lambda (e) (use-value :instead e))))
                 (machine-run m '("false")))
               :instead))
    (check "retry runs it again"
           (let ((tries 0))
             (equal (handler-bind ((exit-error (lambda (e) (when (< (incf tries) 3) (invoke-restart (find-restart 'retry e))))))
                      (machine-run m '("sh" "-c" "echo n >> /tmp/tries; [ $(wc -l < /tmp/tries) -ge 3 ]")))
                    nil)))
    (check "no retry for a stream's input"
           (handler-bind ((exit-error (lambda (e) (if (find-restart 'retry e) (use-value :retry e) (use-value :none e)))))
             (eq (with-input-from-string (in "") (machine-run m '("false") :input in)) :none)))
    (check ":ignore-error-status"
           (= (nth-value 2 (machine-run m '("sh" "-c" "exit 4") :ignore-error-status t)) 4))
    (check "cmd-stdout-stream and cmd-stdin-stream"
           (let* ((c (machine-command m "sh" "-c" "while read l; do echo \"<$l>\"; done"))
                  (in (cmd-stdin-stream c)) (out (cmd-stdout-stream c)))
             (cmd-start c)
             (format in "one~%") (finish-output in)
             (prog1 (string= (read-line out) "<one>")
               (format in "two~%") (close in)
               (cmd-wait c))))
    (check "closing the stdout stream early drops the rest, and the program is not killed"
           (let* ((c (machine-command m "sh" "-c" "seq 1 200000; exit 5"))
                  (out (cmd-stdout-stream c)))
             (cmd-start c)
             (read-line out)
             (close out)
             (let ((e (failure (cmd-wait c))))
               (and (typep e 'exit-error) (= (exit-error-code e) 5)))))
    (check "print-object"
           (let ((c (machine-command m "true")))
             (and (search "running" (prin1-to-string m))
                  (search "not started" (prin1-to-string c))
                  (progn (cmd-run c) (search "exited 0" (prin1-to-string c)))))))
  (check "with-machine closes the machine on a non-local exit"
         (let ((kept nil))
           (catch 'out (with-machine (m :memory-bytes (* 128 1024 1024)) (setf kept m) (throw 'out nil)))
           (machine-stopped-p kept))))

(deftest test-with-guest-file "api"
  (check "with-guest-file and with-open-guest-file, closed by body or not"
         (with-machine (m :memory-bytes (* 128 1024 1024)
                          :programs (hosted-program
                                     (lambda (p)
                                       (with-open-guest-file (s p "/tmp/f" (logior +o-wronly+ +o-create+) #o644)
                                         (format s "via stream~%"))
                                       (with-guest-file (f p "/tmp/f")
                                         (guest-file-write (process-stdout p) (guest-file-read-all f))
                                         (guest-file-close f))
                                       0)))
           (string= (sh m "hosted") (format nil "via stream~%")))))

;;; ---- image_test.go, dial_addresses_test.go, machine_errors_test.go: Dial, WaitFor and Publish ----

(defun serve-in-guest (m port)
  "A server in the guest at 127.0.0.1:port that answers each connection's line with \"guest heard: \" and the line."
  (machine-run m (list "sh" "-c" (format nil "nc -lk -p ~d -e sh -c 'read line; echo \"guest heard: $line\"' &
while ! nc -z 127.0.0.1 ~d 2>/dev/null; do sleep 0.05; done" port port))
               :user "root"))

(defun host-connect (port &key (protocol :tcp))
  (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type (if (eq protocol :tcp) :stream :datagram)
                                                      :protocol protocol)))
    (sb-bsd-sockets:socket-connect s #(127 0 0 1) port)
    s))

(defun host-receive-all (s)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buf (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop (multiple-value-bind (b n) (sb-bsd-sockets:socket-receive s buf nil)
            (declare (ignore b))
            (when (or (null n) (zerop n)) (return))
            (loop for i below n do (vector-push-extend (aref buf i) out))))
    (sb-ext:octets-to-string (coerce out '(simple-array (unsigned-byte 8) (*))) :external-format :utf-8)))

(defun host-ask (port line)
  "Send line to the host's port and read the answer to its end."
  (let ((s (host-connect port)))
    (unwind-protect
         (let ((data (sb-ext:string-to-octets (format nil "~a~%" line) :external-format :utf-8)))
           (sb-bsd-sockets:socket-send s data (length data))
           (host-receive-all s))
      (sb-bsd-sockets:socket-close s))))

(defun host-port-takes-connections-p (port)
  (handler-case (progn (sb-bsd-sockets:socket-close (host-connect port)) t)
    (error () nil)))

(deftest test-dial-reaches-a-server-of-the-guest "connect"
  (with-test-machine (m)
    (serve-in-guest m 7000)
    (check "three connections, each answered"
           (loop repeat 3
                 always (with-guest-connection (c m "tcp" "127.0.0.1:7000")
                          (format c "hello from the host~%")
                          (finish-output c)
                          (string= (read-line c) "guest heard: hello from the host"))))
    (check "where nothing listens the guest's kernel refuses"
           (error-is (failure (machine-dial m "tcp" "127.0.0.1:7001")) :econnrefused))
    (check "a unix path where nothing listens does not exist"
           (error-is (failure (machine-dial m "unix" "/tmp/no-such-socket")) :not-exist))
    (check "a time limit that is over ends the connecting"
           (typep (failure (machine-dial m "tcp" "127.0.0.1:7000" :timeout 0)) 'deadline-exceeded))
    (check "a network that is neither streams nor datagrams is refused"
           (typep (failure (machine-dial m "ip" "127.0.0.1")) 'linux-error))
    (check "a read that waits ends at its time limit"
           (with-guest-connection (c m "tcp" "127.0.0.1:7000")
             (guest-connection-set-timeout c :read 0.05)
             (typep (failure (read-byte c)) 'deadline-exceeded)))
    (check "close-write: the guest gets the end of its input, and the host still reads"
           (progn
             ;; One connection only: waited for in /proc/net/tcp (port 9001), not by connecting
             (machine-run m '("sh" "-c" "nc -l -p 9001 -e sh -c 'cat; echo done' &
until busybox grep -q ':2329 00000000:0000 0A' /proc/net/tcp; do sleep 0.01; done") :user "root")
             (with-guest-connection (c m "tcp" "127.0.0.1:9001")
               (format c "one~%")
               (guest-connection-close-write c)
               (and (string= (read-line c) "one") (string= (read-line c) "done") (eq (read-line c nil :eof) :eof)))))
    (check "print-object of a connection"
           (with-guest-connection (c m "tcp" "127.0.0.1:7000")
             (search "tcp 127.0.0.1:7000" (prin1-to-string c))))))

(deftest test-dial-carries-datagrams "connect"
  (with-test-machine (m)
    (machine-run m '("sh" "-c" "ntpd -n -l > /dev/null 2>&1 & sleep 0.3") :user "root")
    (flet ((ask (send receive)
             (let ((request (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
               (setf (aref request 0) (logior (ash 4 3) 3))
               (funcall send request)
               (let ((answer (funcall receive)))
                 (and answer (= (length answer) 48) (= (logand (aref answer 0) 7) 4))))))
      (check "a datagram connection to the guest's time server"
             (with-guest-connection (c m "udp" "127.0.0.1:123")
               (guest-connection-set-timeout c :read 10)
               (loop repeat 3 always (ask (lambda (r) (datagram-send c r)) (lambda () (datagram-receive c))))))
      (check "through a published udp address, from several senders"
             (with-published-port (p m "udp" "127.0.0.1:0" "127.0.0.1:123")
               (let ((results (mapcar #'join
                                      (loop repeat 4
                                            collect (spawn
                                                     (lambda ()
                                                       (let ((s (host-connect (published-port-port p) :protocol :udp))
                                                             (buf (make-array 1500 :element-type '(unsigned-byte 8))))
                                                         (unwind-protect
                                                              (loop repeat 3
                                                                    always (ask (lambda (r) (sb-bsd-sockets:socket-send s r (length r)))
                                                                                (lambda ()
                                                                                  (when (sb-sys:wait-until-fd-usable
                                                                                         (sb-bsd-sockets:socket-file-descriptor s) :input 10)
                                                                                    (multiple-value-bind (b n) (sb-bsd-sockets:socket-receive s buf nil)
                                                                                      (declare (ignore b))
                                                                                      (subseq buf 0 n))))))
                                                           (sb-bsd-sockets:socket-close s)))))))))
                 (every #'identity results))))
      (check "publishing a network that is neither tcp nor udp fails"
             (typep (failure (machine-publish m "sctp" "127.0.0.1:0" "127.0.0.1:123")) 'linux-error)))))

(deftest test-wait-for "connect"
  (with-test-machine (m)
    (check "waits for a server started later"
           (let ((waiting (spawn (lambda () (machine-wait-for m "tcp" "127.0.0.1:7100" :timeout 60)))))
             (sleep 0.3)
             (serve-in-guest m 7100)
             (eq (join waiting) t)))
    (check "ends at its time limit"
           (typep (failure (machine-wait-for m "tcp" "127.0.0.1:7101" :timeout 0.3)) 'deadline-exceeded))
    (machine-close m)
    (check "a machine that has stopped: machine-stopped"
           (and (error-is (failure (machine-wait-for m "tcp" "127.0.0.1:80" :timeout 5)) :stopped)
                (error-is (failure (machine-dial m "tcp" "127.0.0.1:80")) :stopped)
                (error-is (failure (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:80")) :stopped)))))

(deftest test-publish "connect"
  (with-test-machine (m)
    (serve-in-guest m 7000)
    (let* ((p (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:7000")) (port (published-port-port p)))
      (check "port 0 is a free port" (plusp port))
      (check "several connections at once, each with its own answer"
             (every #'identity
                    (mapcar #'join
                            (loop for i below 8
                                  collect (let ((i i))
                                            (spawn (lambda ()
                                                     (let ((line (format nil "connection ~d" i)))
                                                       (string= (host-ask port line)
                                                                (format nil "guest heard: ~a~%" line))))))))))
      (let ((empty (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:7001")))
        (check "a published address with no server in the guest takes the connection and ends it"
               (let ((s (host-connect (published-port-port empty))))
                 (unwind-protect (string= (host-receive-all s) "") (sb-bsd-sockets:socket-close s)))))
      (check "print-object of a published port" (search "-> 127.0.0.1:7000" (prin1-to-string p)))
      (let ((other (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:7000")))
        (published-port-close other)
        (check "a closed port takes no connections" (not (host-port-takes-connections-p (published-port-port other)))))
      (check "an address it cannot listen on"
             (and (typep (failure (machine-publish m "tcp" "127.0.0.1:99999" "127.0.0.1:7000")) 'linux-error)
                  (typep (failure (machine-publish m "tcp" (format nil "127.0.0.1:~d" port) "127.0.0.1:7000"))
                         'linux-error)))
      (machine-close m)
      (check "the machine's close is the address's"
             (not (host-port-takes-connections-p port))))))

(deftest test-a-closed-port-is-free-at-once "connect"
  (with-test-machine (m)
    (dolist (network '("tcp" "udp"))
      (let ((first (machine-publish m network "127.0.0.1:0" "127.0.0.1:9000")) (failed 0))
        (published-port-close first)
        (let ((address (format nil "127.0.0.1:~d" (published-port-port first))))
          ;; The pause lets the serving thread begin to wait for what comes
          (dotimes (i 20) (handler-case (let ((p (machine-publish m network address "127.0.0.1:9000"))) (sleep 0.03) (published-port-close p))
                            (linux-error () (incf failed)))))
        (check (format nil "~a: a port closed is free for another (~d of 20 were not)" network failed) (zerop failed))))))

(deftest test-published-port-shutdown "connect"
  (with-test-machine (m)
    (let ((p (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:9000")))
      (machine-run m '("sh" "-c" "nc -l -p 9000 -e sh -c 'echo hello; read line; sleep 1; echo \"heard: $line\"' &
until busybox grep -q ':2328 00000000:0000 0A' /proc/net/tcp; do sleep 0.01; done"))
      (let* ((s (host-connect (published-port-port p)))
             (greeting (make-array 6 :element-type '(unsigned-byte 8))))
        (sb-bsd-sockets:socket-receive s greeting nil :waitall t)
        (let ((line (sb-ext:string-to-octets (format nil "through the port~%"))))
          (sb-bsd-sockets:socket-send s line (length line)))
        (let ((answered (spawn (lambda () (host-receive-all s)))))
          (published-port-shutdown p :timeout 60)
          (machine-close m)
          (check "shutdown of a port closed already" (null (published-port-shutdown p :timeout 1)))
          (check "what the guest sent before the machine closed"
                 (string= (join answered) (format nil "heard: through the port~%")))
          (sb-bsd-sockets:socket-close s)))))
  (with-test-machine (m)
    (let ((p (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:9000")))
      (machine-run m '("sh" "-c" "nc -l -p 9000 -e sh -c 'echo hello; sleep 1000' &
until busybox grep -q ':2328 00000000:0000 0A' /proc/net/tcp; do sleep 0.01; done"))
      (let ((s (host-connect (published-port-port p)))
            (greeting (make-array 6 :element-type '(unsigned-byte 8))))
        (sb-bsd-sockets:socket-receive s greeting nil :waitall t)
        (check "shutdown waits no longer than its time limit for a guest's side that does not end"
               (typep (failure (published-port-shutdown p :timeout 0.3)) 'deadline-exceeded))
        (sb-bsd-sockets:socket-close s)))))

;;; ---- robustness (M4) ----

(defun heap-mib () (sb-ext:gc :full t) (/ (sb-kernel:dynamic-usage) 1048576.0))
(defun open-fds () (loop for fd below 1024 count (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd))))

(deftest test-machines-leave-nothing-behind "robust"
  (dotimes (i 3) (with-test-machine (m) (machine-run m '("true"))))
  ;; The heap first: its full GC also closes what earlier tests left to finalizers, before the fds are counted
  (let* ((heap (heap-mib)) (threads (length (sb-thread:list-all-threads))) (created *threads-created*)
         (fds (open-fds)) (n 40))
    (dotimes (i n) (with-test-machine (m) (machine-run m '("true"))))
    ;; The pool grows only when more tasks run at once than ever before: a few, not one a machine
    (check "no thread is left (the kernel's are reused)"
           (and (<= (length (sb-thread:list-all-threads)) (+ threads 8)) (<= (- *threads-created* created) 8)))
    (let* ((after (heap-mib)) (grown (/ (- after heap) n)) (now (open-fds)))
      (check (format nil "no file descriptor is left (~d, then ~d)" fds now) (<= now fds))
      ;; The leak this guards against was 0.13 MiB a machine. Now and then the collector keeps what one machine left (3 MiB), as
      ;; something on a stack looks like its address; a leak grows with the next machines too
      (when (>= grown 0.05)
        (dotimes (i n) (with-test-machine (m) (machine-run m '("true"))))
        (setf grown (/ (- (heap-mib) after) n)))
      (check (format nil "the heap does not grow with each machine (~,3f MiB a machine)" grown) (< grown 0.05)))
    (check "a closed machine's memory is a guard: touching it faults"
           ;; The read's value is used, or the compiler drops the read
           (typep (failure (print (sb-sys:sap-ref-8 (first *spare-memory*) 16) (make-broadcast-stream))) 'sb-sys:memory-fault-error))))

(deftest test-guest-floats-never-trap "robust"
  (with-test-machine (m)
    (let ((out (machine-run m '("awk" "BEGIN{x=-1; print sqrt(x), log(0), -log(0), 1e308*10, 0*log(0)}") :output :string)))
      (check "NaN and the infinities are values in the guest" (and (search "inf" out) (search "nan" out)))
      (check "and the machine goes on" (string= (machine-run m '("echo" "alive") :output :string) (format nil "alive~%"))))))

(defmacro with-floats-masked (&body body)
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow) ,@body))

(deftest test-float-conversions "robust"
  (with-floats-masked
    ;; A NaN built from its bits: SBCL folds (- inf inf) of constants into a broken float
    (let* ((inf sb-ext:double-float-positive-infinity) (nan (sb-kernel:make-double-float -524288 0)))
      (macrolet ((tr (x bits signed) `(handler-case (cl-linux.kernel::trunc-checked ,x ,bits ,signed)
                                         (cl-linux.kernel::wasm-trap (e) (cl-linux.kernel::trap-what e))))
                 (sat (x bits signed) `(cl-linux.kernel::trunc-sat ,x ,bits ,signed)))
        (check "trunc in range, toward zero"
               (equal (list (tr -1.9d0 32 t) (tr 2147483647.9d0 32 t) (tr 4294967295.5d0 32 nil) (tr -0.9d0 32 nil)
                            (tr 3.5f0 64 t) (tr -9.223372036854775808d18 64 t))
                      (list -1 2147483647 -1 0 3 (- (expt 2 63)))))
        (check "trunc out of range traps"
               (every (lambda (r) (equal r "integer overflow"))
                      (list (tr 2147483648d0 32 t) (tr -2147483649d0 32 t) (tr -1d0 32 nil) (tr 4294967296d0 32 nil)
                            (tr 9.223372036854775808d18 64 t) (tr -1d0 64 nil) (tr inf 64 t) (tr (- inf) 32 t))))
        (check "trunc of NaN traps" (equal (tr nan 32 t) "invalid conversion to integer"))
        (check "trunc_sat saturates, and NaN is 0"
               (equal (list (sat 1d10 32 t) (sat -1d10 32 t) (sat 1d10 32 nil) (sat -5d0 32 nil) (sat nan 64 t)
                            (sat inf 64 t) (sat (- inf) 64 t) (sat 1d30 64 nil) (sat 2.5f0 32 t))
                      (list 2147483647 -2147483648 -1 0 0 (1- (expt 2 63)) (- (expt 2 63)) -1 2)))
        (check "min and max as wasm's (NaN wins, -0 is below +0)"
               (let ((a (cl-linux.kernel::fmin nan 1d0)) (b (cl-linux.kernel::fmax 1d0 nan)))
                 (and (sb-ext:float-nan-p a) (sb-ext:float-nan-p b)
                      (minusp (float-sign (cl-linux.kernel::fmin 0d0 -0d0)))
                      (plusp (float-sign (cl-linux.kernel::fmax -0d0 0d0))))))
        (check "sqrt of a negative is NaN" (sb-ext:float-nan-p (cl-linux.kernel::fsqrt -1d0 double-float)))))))

(deftest test-runaway-kernel-code-is-stopped "robust"
  (with-test-machine (m)
    (machine-run m '("true"))
    ;; A kernel task that loops without entering the host, as a corrupted kernel might: in the shape of the
    ;; translated code, a loop whose way back to its head looks at the stop
    (let ((looping (sb-thread:make-semaphore)))
      (with-state ((machine-state m))
        (spawn-task (make-task :id -7)
                    (lambda ()
                      (sb-thread:signal-semaphore looping)
                      (let ((n 0)) (tagbody again (incf n) (cl-linux.kernel::loop-check) (go again))))))
      (sb-thread:wait-on-semaphore looping)
      (let ((t0 (get-internal-real-time)))
        (machine-close m)
        (check "machine-close stops it, and the next machine can start"
               (and (< (- (get-internal-real-time) t0) (* 5 internal-time-units-per-second))
                    (zerop (ks-busy-workers (machine-state m)))
                    (with-test-machine (m2) (string= (machine-run m2 '("echo" "next") :output :string)
                                                     (format nil "next~%")))))))))

(deftest test-garbage-collection-stays-short "robust"
  ;; On arm64 each collection clears what is free of every thread's stack: tasks with large ones made it take seconds
  (with-test-machine (m)
    (machine-run m '("true"))
    (sb-ext:gc)
    (let ((times (loop repeat 5 collect (let ((t0 (get-internal-run-time)))
                                          (sb-ext:gc)
                                          (/ (- (get-internal-run-time) t0) (float internal-time-units-per-second))))))
      (check (format nil "a collection with a machine running takes little CPU time~{ ~,3f~}" times)
             (< (reduce #'min times) 0.1)))))

(deftest test-kernel-faults-stop-the-machine-not-the-process "robust"
  (with-test-machine (m)
    (machine-run m '("true"))
    (with-state ((machine-state m)) (spawn-task (make-task :id -8) (lambda () (labels ((deeper (n) (1+ (deeper (1+ n))))) (deeper 0)))))
    (check "a recursion with no end: the machine stops with an error"
           (loop repeat 500 until (machine-stopped-p m) do (sleep 0.02)
                 finally (return (eq (first (machine-result m)) :error)))))
  (with-test-machine (m)
    (machine-run m '("true"))
    (with-state ((machine-state m)) (spawn-task (make-task :id -9) (lambda () (m32 (+ *ram-bytes* 4096)))))
    (check "an access outside the guest's RAM: a trap, and the machine stops"
           (loop repeat 500 until (machine-stopped-p m) do (sleep 0.02)
                 finally (return (equal (machine-result m) '(:error "wasm trap: out of bounds memory access")))))))

;;; What fails on the way to the machine's end must not keep it from ending, nor the next machine from starting.

(define-condition untellable (error) () (:report (lambda (c s) (declare (ignore c s)) (error "this cannot be told"))))
(defclass full-stream (sb-gray:fundamental-character-output-stream) () (:documentation "Writing to it takes memory that is not there."))
(defmethod sb-gray:stream-write-char ((s full-stream) c) (declare (ignore c)) (error 'storage-condition))
(defmethod sb-gray:stream-line-column ((s full-stream)) nil)

(defmacro with-errors-to ((stream) &body body)
  "Run body while every thread's *error-output* is stream."
  (let ((old (gensym "OLD")))
    `(let ((,old (sb-ext:symbol-global-value '*error-output*)))
       (unwind-protect (progn (setf (sb-ext:symbol-global-value '*error-output*) ,stream) ,@body)
         (setf (sb-ext:symbol-global-value '*error-output*) ,old)))))

(defmacro with-changed ((name function) &body body)
  "Run body while function is called instead of name's, with that and its arguments."
  `(unwind-protect (progn (sb-int:encapsulate ',name 'test ,function) ,@body)
     (sb-int:unencapsulate ',name 'test)))

(defun result-soon (m)
  (loop repeat 250 until (machine-stopped-p m) do (sleep 0.02))
  (machine-result m))

(defun check-next-machine (what)
  (check (format nil "~a: the next machine starts at once" what)
         (let ((t0 (get-internal-real-time)))
           (and (equal (failure (with-test-machine (m)
                                  (unless (string= (machine-run m '("echo" "next") :output :string) (format nil "next~%"))
                                    (error "not what it says"))))
                       nil)
                (< (- (get-internal-real-time) t0) (* 9 internal-time-units-per-second))))))

(deftest test-failures-are-told-or-not-but-end-the-machine "robust"
  (loop for (what error stream reason)
          in (list (list "a closed *error-output*" (lambda () (error "made up"))
                         (let ((s (make-string-output-stream))) (close s) s) "made up")
                   (list "an *error-output* without memory" (lambda () (error "made up")) (make-instance 'full-stream) "made up")
                   (list "no stack and a closed *error-output*" (lambda () (error 'sb-kernel::control-stack-exhausted))
                         (let ((s (make-string-output-stream))) (close s) s) "exhausted")
                   (list "an error that cannot be printed" (lambda () (error 'untellable)) (make-string-output-stream) "UNTELLABLE"))
        do (with-test-machine (m)
             (machine-run m '("true"))
             (with-errors-to (stream)
               (with-state ((machine-state m)) (spawn-task (make-task :id -10) error))
               (let ((r (result-soon m)))
                 (check (format nil "~a: the machine ends, and says why" what)
                        (and (eq (first r) :error) (search reason (second r) :test #'char-equal) t))
                 (when (eq what "an error that cannot be printed")
                   (with-state ((machine-state m)) (wait-workers-idle))
                   (let ((said (get-output-stream-string stream)))
                     (check "its type and where it was are written" (and (search "UNTELLABLE" said) (search "panic text" said) t)))))))
           (check-next-machine what)))

(deftest test-no-more-threads "robust"
  (labels ((busy () "How many threads run a task of a kernel." (reduce #'+ (running-kernels) :key #'ks-busy-workers))
           (without-idle (function)
             (kernel-busy-p)
             ;; A thread is idle a moment after its task has ended
             (loop repeat 500 until (= (length *idle*) *threads-created*) do (sleep 0.01))
           (let ((idle (sb-thread:with-mutex (*idle-lock*) (shiftf *idle* nil))))
             (unwind-protect (funcall function)
               (sb-thread:with-mutex (*idle-lock*) (setf *idle* (append idle *idle*))))))
         (without-threads (after function)
           "Call function while no thread can be made for a kernel task but the first after ones."
           (let ((lock (sb-thread:make-mutex)))
             (without-idle
              (lambda ()
                (with-changed (sb-thread:make-thread
                               (lambda (f &rest args)
                                 (if (and (equal (getf (rest args) :name) "kernel task")
                                          (minusp (sb-thread:with-mutex (lock) (decf after))))
                                     (error "Could not create new OS thread.")
                                     (apply f args))))
                  (funcall function)))))))
    (without-threads 0 (lambda ()
                         (let ((e (failure (machine-close (boot-machine)))))
                           (check "no thread for the kernel: a linux-error that says so"
                                  (and (typep e 'linux-error) (search "OS thread" (princ-to-string e)) t)))))
    (check "nothing is counted as running" (zerop (busy)))
    (check-next-machine "no thread for the kernel")
    (with-errors-to ((make-broadcast-stream))
      (without-threads 12 (lambda ()
                            (with-test-machine (m)
                              (failure (machine-run m '("true")))
                              (check "no thread for a later task: the machine ends with an error"
                                     (eq (first (result-soon m)) :error))))))
    (check "nothing is counted as running then" (zerop (busy)))
    (check-next-machine "no thread for a later task")
    ;; As a user's C-c, or a timeout, that comes while the kernel's thread is made
    (let ((interrupted nil))
      (without-idle
       (lambda ()
         (with-changed (sb-thread:make-thread
                        (lambda (f &rest args)
                          (prog1 (apply f args)
                            (when (and (not interrupted) (equal (getf (rest args) :name) "kernel task"))
                              (setf interrupted t)
                              (sb-thread:interrupt-thread sb-thread:*current-thread* (lambda () (throw 'enough nil)))))))
           (let ((m (catch 'enough (boot-machine))))
             (check "left as the kernel's thread is made: no machine" (null m))
             (when m (machine-close m))))))
      (check "it was left there, and nothing is counted as running" (and interrupted (null (kernel-busy-p)) (zerop (busy)))))
    (check-next-machine "left as the kernel's thread is made")))

(deftest test-the-end-is-reached-whatever-fails "robust"
  (let ((said (make-string-output-stream)))
    (with-test-machine (m)
      (machine-run m '("true"))
      (let ((*stop-hooks* (list* (lambda () (error "a hook fails")) (lambda () (error 'storage-condition)) *stop-hooks*))
            (*error-output* said))
        (machine-close m))
      (check "steps of the end that fail: the tasks end" (zerop (ks-busy-workers (machine-state m))))
      (check "and the failure is written" (search "a hook fails" (get-output-stream-string said))))
    (check-next-machine "steps of the end that fail"))
  ;; A task that has just seen that the machine runs, when another thread stops it, and then gives way to another task
  (with-test-machine (m)
    (machine-run m '("true"))
    (let ((task (with-state ((machine-state m)) (make-task :id -11))) (looked nil))
      (with-changed (check-alive (lambda (f)
                                   (funcall f)
                                   (when (and (eq *self* task) (not looked))
                                     (setf looked t)
                                     (finish-kernel (list :stopped)))))
        (with-state ((machine-state m)) (spawn-task task (lambda () (host-switch-to -11 -12 1 0))))
        (result-soon m)
        (check "stopped as a task gives way: no task sleeps for ever" (and (with-state ((machine-state m)) (wait-workers-idle 3)) looked)))
      ;; For the tests after this one, if it did
      (sb-thread:signal-semaphore (task-sem task))))
  (check-next-machine "stopped as a task gives way"))

(deftest test-random-comes-from-the-system "robust"
  (with-test-machine (m)
    (check "the guest reads random bytes"
           (let ((a (machine-run m '("sh" "-c" "head -c 16 /dev/urandom | od -An -tx1") :output :string))
                 (b (machine-run m '("sh" "-c" "head -c 16 /dev/urandom | od -An -tx1") :output :string)))
             (and (> (length a) 30) (string/= a b))))))

;;; ---- kwemu's JIT (M5) ----

(defparameter *jit-workloads*
  ;; go-linux's jit_test.go: programs whose output depends only on themselves
  '(("shell arithmetic" "i=0; s=0; while [ $i -lt 20000 ]; do s=$(( (s * 31 + i) % 1000003 )); i=$((i+1)); done; echo $s")
    ("sort" "seq 1 30000 | awk '{ print ($1 * 7919) % 100003 }' | sort -n | md5sum")
    ("sha256" "dd if=/dev/zero bs=64k count=64 2>/dev/null | tr '\\0' 'a' | sha256sum")
    ("awk" "awk 'BEGIN { s = 0; for (i = 0; i < 100000; i++) { s = (s + i * i) % 2147483647; if (i % 10 == 0) x = x i % 10 } print s, length(x) }'")
    ("gzip" "seq 1 50000 | gzip -c | gzip -dc | md5sum; seq 1 50000 | gzip -c | wc -c")
    ("text" "seq 1 20000 | sed 's/1/one/g' | grep -c one; seq 1 5000 | tr '0-9' 'a-j' | sort -r | head -3 | od -c | md5sum")
    ("files" "mkdir -p /tmp/d && i=0; while [ $i -lt 200 ]; do echo $i > /tmp/d/f$i; i=$((i+1)); done; cat /tmp/d/* | sort -n | tail -1; ls /tmp/d | wc -l; rm -r /tmp/d")))

(defun run-jit-workloads (m)
  (loop for (nil script) in *jit-workloads* collect (machine-run m (list "sh" "-c" script) :output :string)))

(defun forget-jit-memo ()
  "As a new process would start: nothing compiled in memory."
  (sb-thread:with-mutex (*jit-lock*)
    (clrhash *jit-memo*)
    (setf (fill-pointer *jit-memo-order*) 0)))

(defun jit-fasls (dir)
  (remove-if-not (lambda (p) (= (length (pathname-name p)) 32)) (directory (concatenate 'string dir "*.fasl"))))

(defun jit-prints-what-the-interpreter-does ()
  (let ((plain (with-test-machine (m) (run-jit-workloads m))))
    (with-test-machine (m :jit t)
      ;; Twice: the second run is the one that meets the compiled code
      (let* ((first (run-jit-workloads m)) (second (run-jit-workloads m)) (stats (machine-jit-stats m)))
        (loop for (name) in *jit-workloads* for p in plain for a in first for b in second
              do (check (format nil "~a: the same with the JIT" name) (and (string= p a) (string= p b))))
        (check (format nil "modules were compiled and installed ~s" stats)
               (and (plusp (getf stats :compiled)) (plusp (getf stats :installed)) (zerop (getf stats :refused))))
        (check "compiled modules are kept on disk" (jit-fasls *jit-cache-dir*))))
    ;; As a later process finds them: the memo emptied, the disk's fasls are what is left
    (forget-jit-memo)
    (with-test-machine (m :jit t)
      (let ((again (run-jit-workloads m)) (stats (machine-jit-stats m)))
        (check "the same with modules loaded from disk" (equal plain again))
        (check (format nil "modules were loaded from disk ~s" stats) (plusp (getf stats :disk-hits)))))))

(deftest test-jit-prints-what-the-interpreter-does "jit"
  ;; A cache of its own, empty, so that the modules are compiled here and not found. Set, not bound: the
  ;; compiling threads read it
  (let ((dir (format nil "~acl-linux-jit-test-~d/" (uiop:temporary-directory) (sb-posix:getpid))))
    (setf *jit-cache-dir* dir)
    (forget-jit-memo)
    (unwind-protect (jit-prints-what-the-interpreter-does)
      (setf *jit-cache-dir* nil)
      ;; The compiles running when the machine ended still write there
      (loop repeat 600
            until (sb-thread:with-mutex (*jit-lock*) (null *jit-in-hand*)) do (sleep 0.1))
      (uiop:delete-directory-tree (pathname dir) :validate t :if-does-not-exist :ignore)))
  (with-test-machine (m)
    (check "without :jit, kwemu is offered none" (zerop (getf (machine-jit-stats m) :requests)))))

(deftest-direct test-direct-prints-what-the-interpreter-does
  (let ((plain (with-test-machine (m :jit nil) (run-jit-workloads m))))
    (with-test-machine (m :jit :direct)
      (loop for (name) in *jit-workloads* for p in plain for d in (run-jit-workloads m)
            do (check (format nil "~a: the same with :jit :direct" name) (string= p d)))
      (let ((stats (machine-jit-stats m)))
        (check (format nil "nearly all of it ran translated ~s" stats)
               (> (getf stats :native) (* 50 (getf stats :kwemu))))
        (check "none of its machine code was refused" (= 0 (getf stats :refused)))))
    (with-test-machine (m :jit nil)
      (check "the machine after it has the kernel's interpreter again"
             (and (string= (output m "echo ok") (nl "ok")) (null (ks-direct (machine-state m))) (null (getf (machine-jit-stats m) :native)))))))

(deftest-direct test-machines-with-each-jit-in-turn
  (let ((areas nil))
    (flet ((ran (jit)
             (let (closed)
               (with-test-machine (m :jit jit)
                 (check (format nil ":jit ~(~s~): it works" jit) (string= (output m "i=0; while [ $i -lt 3000 ]; do i=$((i+1)); done; echo $i") (nl "3000")))
                 (setf closed m)
                 (when (eq jit :direct) (check "it has the areas" (null *spare-direct-areas*))))
               (let ((stats (machine-jit-stats closed)))
                 (check "in its own way, as is told once it is closed"
                        (ecase jit
                          (:direct (and (plusp (getf stats :native)) (listp (ks-direct (machine-state closed)))))
                          ((t) (and (plusp (getf stats :requests)) (null (getf stats :native))))
                          ((nil) (and (eql 0 (getf stats :requests)) (null (getf stats :native)))))))
               (cond ((null areas) (setf areas (copy-list *spare-direct-areas*)) (check "its areas are free then" (= 1 (length areas))))
                     (t (check "the same areas are free" (equal areas *spare-direct-areas*)))))))
      (mapc #'ran '(:direct nil :direct t :direct))
      ;; As when compile-kernel or another cache loads the functions
      (loop for (name fn) in *direct-saved* do (setf (fdefinition name) fn))
      (ran :direct)
      (flet ((fails (name)
               (sb-int:encapsulate name 'test (lambda (f &rest args) (declare (ignore f args)) (error "made up")))
               (unwind-protect (check (format nil "~(~a~) fails: no machine, and the areas are free" name)
                                      (and (typep (failure (boot-machine :jit :direct)) 'error) (equal areas *spare-direct-areas*)))
                 (sb-int:unencapsulate name 'test))))
        (mapc #'fails '(install-stubs-code host-isa start-machine)))
      (ran :direct))))

;; The kernel's own parameter for it, which turns an instruction off while it boots
(deftest-direct test-direct-translates-what-the-kernel-turned-on
  (flet ((features (m) (uiop:split-string (string-trim '(#\Newline) (machine-run m '("sh" "-c" "grep -m1 Features /proc/cpuinfo") :output :string)) :separator " "))
         (isa (m) (getf (machine-jit-stats m) :isa)))
    ;; The second: ours are in the places of the kernel's functions already
    (with-test-machine (m :jit :direct) (output m "true"))
    (with-test-machine (m :jit :direct)
      (check "the monitor was found" (getf (machine-jit-stats m) :monitor))
      (check "AES, CRC32 and atomics are there" (subsetp '("aes" "crc32" "atomics") (features m) :test #'string=))
      (check "and translated" (and (logbitp +isa-aes+ (isa m)) (logbitp +isa-crc32+ (isa m)) (logbitp +isa-lse+ (isa m)))))
    (sb-int:encapsulate 'custom-bytes 'without-aes
                        (lambda (f name)
                          (let ((bytes (funcall f name)))
                            (if (string= name "unkernel.cmdline") (concatenate '(vector (unsigned-byte 8)) bytes (map 'vector #'char-code " kw.isa=-aes,-lse")) bytes))))
    (unwind-protect
         (with-test-machine (m :jit :direct)
           (let ((features (features m)))
             (check "without AES and atomics, the others are" (and (not (intersection '("aes" "atomics") features :test #'string=)) (member "crc32" features :test #'string=))))
           (check "and translated, and those are not" (and (not (logbitp +isa-aes+ (isa m))) (not (logbitp +isa-lse+ (isa m))) (logbitp +isa-crc32+ (isa m)))))
      (sb-int:unencapsulate 'custom-bytes 'without-aes))))

(defun wasm-module (body &optional more)
  "A module of the form kwemu's JIT makes, f's body (after its locals) the octets body. more: sections before the exports."
  (let ((code (append '(0) body '(#x0b))))
    (coerce (append '(0 #x61 #x73 #x6d 1 0 0 0)
                    '(1 9 1 #x60 4 #x7e #x7e #x7e #x7e 1 #x7e)                      ; (i64 i64 i64 i64) -> i64
                    '(2 15 1 3 #x65 #x6e #x76 6 #x6d #x65 #x6d #x6f #x72 #x79 2 0 0) ; env.memory, 32-bit
                    '(3 2 1 0) more
                    '(7 5 1 1 #x66 0 0)                                              ; export f
                    (list 10 (+ 2 (length code)) 1 (length code)) code)
            '(vector (unsigned-byte 8)))))

(deftest test-jit-refuses-what-reaches-the-kernel "jit"
  (loop for (what body) in '(("to read a global" (#x23 0)) ("to set a global" (#x20 0 #x24 0 #x20 0)) ("a call" (#x20 0 #x20 0 #x20 0 #x20 0 #x10 0))
                             ("a call by the table" (#x20 0 #x20 0 #x20 0 #x20 0 #x41 0 #x11 0 0))
                             ("the memory's size" (#x3f 0 #xac)) ("to grow it" (#x41 1 #x40 0 #xac)))
        for module = (wasm-module body '(4 4 1 #x70 0 1 6 6 1 #x7e 1 #x42 0 #x0b)) ; a table and a global
        ;; Such modules are translated without an error: it is the check that refuses them
        do (check (format nil "refused: ~a" what)
                  (and (null (jit-module-form module))
                       (let ((m (read-module-octets module))) (null (jit-form-safe-p (cddr (translate-function m (aref (module-funcs m) 0)))))))))
  (check "one that has a table and a global and leaves them alone is not" (jit-module-form (wasm-module '(#x20 1) '(4 4 1 #x70 0 1 6 6 1 #x7e 1 #x42 0 #x0b)))))

(deftest test-jit-takes-every-instruction "jit"
  (let ((push-of '((:i32 #x20 0 #xa7) (:i64 #x20 1) (:f32 #x20 0 #xa7 #xbe) (:f64 #x20 1 #xbf)))
        (to-i64 '((:i32 #xad) (:i64) (:f32 #xbc #xad) (:f64 #xbd)))
        (inputs '((#x45 :i32) (#x46 #x4f :i32) (#x50 #x5a :i64) (#x5b #x60 :f32) (#x61 #x66 :f64) (#x67 #x78 :i32) (#x79 #x8a :i64)
                  (#x8b #x98 :f32) (#x99 #xa6 :f64) (#xa7 :i64) (#xa8 #xa9 :f32) (#xaa #xab :f64) (#xac #xad :i32) (#xae #xaf :f32) (#xb0 #xb1 :f64)
                  (#xb2 #xb3 :i32) (#xb4 #xb5 :i64) (#xb6 :f64) (#xb7 #xb8 :i32) (#xb9 #xba :i64) (#xbb #xbc :f32) (#xbd :f64) (#xbe :i32) (#xbf :i64)
                  (#xc0 #xc1 :i32) (#xc2 #xc4 :i64)))
        (refused '()) (n 0))
    (labels ((input (op) (loop for (from . rest) in inputs when (<= from op (if (rest rest) (first rest) from)) return (first (last rest))))
             (of (type) (rest (assoc type push-of)))
             (try (what type &rest code)
               (incf n)
               (let ((form (jit-module-form (wasm-module (append (apply #'append code) (rest (assoc type to-i64)))))))
                 (unless (and form (jit-compile-form form)) (push what refused)))))
      (loop for op being the hash-keys of *binops* using (hash-value (type . nil))
            do (try op type (of (input op)) (of (input op)) (list op)))
      (loop for op being the hash-keys of *unops* using (hash-value (type . nil)) do (try op type (of (input op)) (list op)))
      (loop for (op type) in *loads* do (try op type (of :i32) (list op 0 8)))
      (loop for (op) in *stores* for type in '(:i32 :i64 :f32 :f64 :i32 :i32 :i64 :i64 :i64) do (try op :i64 (of :i32) (of type) (list op 0 8) (of :i64)))
      (dotimes (i 8) (try (list :sat i) (if (< i 4) :i32 :i64) (of (if (member i '(0 1 4 5)) :f32 :f64)) (list #xfc i)))
      (try :constants :f64 '(#x43 0 0 0 63 #xbb #x44 0 0 0 0 0 0 0 63 #xa0))
      (try :select :i64 (of :i64) '(#x42 1) (of :i32) '(#x1b))
      (try :copy-and-fill :i64 (of :i32) (of :i32) (of :i32) '(#xfc 10 0 0) (of :i32) (of :i32) (of :i32) '(#xfc 11 0) (of :i64))
      (try :branches :i64 '(#x02 #x40 #x20 0 #xa7 #x0e 1 0 0 #x0b #x03 #x40 #x20 0 #xa7 #x0d 0 #x0b #x20 0 #xa7 #x04 #x7e #x20 1 #x05 #x20 2 #x0b))
      (try :return :i64 (of :i64) '(#x0f)) (try :unreachable :i64 '(#x00)))
    (check (format nil "~d modules of an instruction each are taken~@[, not these: ~a~]" n refused) (and (> n 140) (null refused)))))

(deftest test-jit-puts-the-collector-back "jit"
  (let ((before (sb-ext:bytes-consed-between-gcs)))
    (setf (sb-ext:bytes-consed-between-gcs) (* 4 before)
          *jit-saved-nursery* (cons before (sb-ext:bytes-consed-between-gcs)))
    ;; The next collection is due after less than the difference
    (sb-sys:without-gcing
      (setf (sb-alien:extern-alien "auto_gc_trigger" sb-alien:unsigned-long) 1000)
      (with-state ((new-kernel-state)) (stop-jit)))
    (check "as it was" (= before (sb-ext:bytes-consed-between-gcs)))
    (let ((a (new-kernel-state)) (b (new-kernel-state)))
      (dolist (k (list a b)) (with-state (k) (setf *jit* t) (start-jit)))
      (check "raised while machines have a JIT" (< before (sb-ext:bytes-consed-between-gcs)))
      (with-state (a) (stop-jit) (stop-jit))
      (check "one of two ended: still" (< before (sb-ext:bytes-consed-between-gcs)))
      (with-state (b) (stop-jit))
      (check "both: as it was" (= before (sb-ext:bytes-consed-between-gcs))))))

(deftest test-jit-jobs-are-of-their-machine "jit"
  (flet ((state ()
           (let ((k (new-kernel-state)))
             (with-state (k)
               (setf cl-linux.kernel::**table** (make-array 2000 :initial-element 'none)
                     cl-linux.kernel::**types** (make-array 2000 :element-type '(unsigned-byte 32) :initial-element +jit-type+)
                     *jit-open* t
                     (gethash 1999 *jit-slots*) (make-jit-slot :stub 'stub :gen 1)))
             k))
         (held (k) (with-state (k) (svref cl-linux.kernel::**table** 1999)))
         (queued (k) (with-state (k) (getf (jit-stats) :pending))))
    (let* ((a (state)) (b (state)) (form (jit-module-form (wasm-module '(#x20 1)))) (going (sb-thread:make-semaphore)) (go-on (sb-thread:make-semaphore)))
      (flet ((job (k) (make-jit-job form "test" 1999 1 k)))
        ;; With the lock, so that no thread takes them meanwhile; what is called here has another to take
        (sb-thread:with-mutex (*jit-lock*)
          (dolist (k (list a b a)) (vector-push-extend (job k) *jit-queue*))
          (let ((*jit-lock* (sb-thread:make-mutex)))
            (check "each counts its own" (equal '(2 1) (list (queued a) (queued b))))
            (with-state (a) (stop-jit))
            (check "one that ends takes its own away" (equal '(0 1) (list (queued a) (queued b))))
            (with-state (b) (stop-jit)))))
      ;; One is being compiled when its machine ends, with another's of the same slot
      (let ((a (state)) (b (state)))
        (sb-int:encapsulate 'jit-compile-job 'test
                            (lambda (f form key) (declare (ignore f form key)) (sb-thread:signal-semaphore going) (sb-thread:wait-on-semaphore go-on :timeout 20) 'compiled))
        (unwind-protect
             (progn
               (sb-thread:with-mutex (*jit-lock*)
                 (vector-push-extend (make-jit-job form "test-a" 1999 1 a) *jit-queue*)
                 (ensure-jit-workers)
                 (sb-thread:condition-broadcast *jit-ready*))
               (check "it is compiled" (sb-thread:wait-on-semaphore going :timeout 20))
               (with-state (a) (stop-jit))
               (sb-thread:with-mutex (*jit-lock*)
                 (vector-push-extend (make-jit-job form "test-b" 1999 1 b) *jit-queue*)
                 (sb-thread:condition-broadcast *jit-ready*))
               (sb-thread:signal-semaphore go-on 2)
               (check "the other's goes into its table" (wait-for 20 (lambda () (eq 'compiled (held b)))))
               (check "and nothing into that of the one that ended"
                      (and (wait-for 20 (lambda () (plusp (with-state (a) (getf (jit-stats) :stale))))) (eq 'none (held a)))))
          (sb-int:unencapsulate 'jit-compile-job 'test)
          (with-state (b) (stop-jit))
          (sb-thread:with-mutex (*jit-lock*) (remhash "test-a" *jit-memo*) (remhash "test-b" *jit-memo*)))))))

(defun jit-stubs-of-the-kernel ()
  "The slots of the table that hold kwemu's stubs, found by their code: each writes its number below cpu and returns jl << 8. A list of
   (slot . number), in the slots' order."
  (loop for slot below (length cl-linux.kernel::**types**)
        for fi = (gethash slot *slot-funcs*)
        for f = (and fi (find fi (module-funcs *m*) :key #'func-index))
        for code = (and f (< (- (func-body-end f) (func-body-start f)) 24) (subseq (module-bytes *m*) (func-body-start f) (func-body-end f)))
        when (and code (eql 0 (search #(#x20 1 #xa7 #x41) code)) (eql (- (length code) 6) (search #(#x20 3 #x42 8 #x86 #x0b) code)))
          collect (cons slot (loop for i from 4 for b = (aref code i) for shift from 0 by 7 sum (ash (logand b 127) shift) while (logtest b 128)))))

(deftest test-no-jit-with-shared-memory "jit"
  (let* ((jits (remove nil (jits))) (limits (memory-limits)) (before (limits-shared limits)))
    (unwind-protect
         (progn (setf (limits-shared limits) t)
                (check "a kernel for several processors has no JIT" (and jits (notany #'jit-kernel-p jits)))
                (check "and a machine with one is refused, not made"
                       (handler-case (progn (machine-close (new-machine :jit (first jits))) nil)
                         (linux-error (e) (search "one for several processors" (princ-to-string e))))))
      (setf (limits-shared limits) before))))

(deftest test-jit-takes-only-modules-of-its-form "jit"
  (let ((form (jit-module-form (wasm-module '(#x20 1)))))            ; local.get 1
    (check "a module of kwemu's form compiles, and runs" (and form (= (funcall (jit-compile-form form) 1 22 3 4) 22)))
    (let ((path (format nil "~ajit-test-~d.fasl" (uiop:temporary-directory) (sb-posix:getpid))))
      (unwind-protect
           (let ((fn (jit-compile-to-disk form path)))
             (check "it compiles to a fasl, which gives it back"
                    (and fn (= (funcall fn 1 22 3 4) 22) (= (funcall (load-jit-fasl path) 1 23 3 4) 23))))
        (when (probe-file path) (delete-file path)))))
  (check "a damaged fasl is not loaded, and is no error"
         (let ((path (format nil "~ajit-bad-~d.fasl" (uiop:temporary-directory) (sb-posix:getpid))))
           (unwind-protect
                (progn (with-open-file (s path :direction :output :if-exists :supersede) (write-string "junk" s))
                       (null (load-jit-fasl path)))
             (delete-file path))))
  (check "a call is refused: its index would name a kernel function"
         (null (jit-module-form (wasm-module '(#x20 0 #x20 0 #x20 0 #x20 0 #x10 0)))))
  (check "bytes that are no module are refused, not an error"
         (null (handler-case (jit-module-form (make-array 40 :element-type '(unsigned-byte 8) :initial-element 7))
                 (error () nil))))
  (with-test-machine (m :jit t)
    (machine-run m '("true"))
   (with-state ((machine-state m))
    (let* ((n (length cl-linux.kernel::**table**)) (slot (1- n))
           (stubs (jit-stubs-of-the-kernel)) (first (car (first stubs))))
      (check (format nil "kwemu's stubs, ~d by the kernel's code, are the table's last functions" (length stubs))
             (and (equal (mapcar #'car stubs) (loop for s from first below n collect s))
                  (equal (sort (mapcar #'cdr stubs) #'<) (loop for i below (length stubs) collect i))))
      (check "their slots are taken, and no others"
             (and (every #'jit-slot-usable-p (mapcar #'car stubs)) (not (jit-slot-usable-p (1- first))) (not (jit-slot-usable-p n))))
      (let ((types cl-linux.kernel::**types**))
        (check "the table's types are its functions'"
               (and (= n (length types))
                    (loop for s below n for fi = (gethash s *slot-funcs*)
                          always (= (aref types s) (if fi (type-number (func-type-of *m* fi)) 0)))))
        ;; The types are all machines'. Not the slot used below: a compile of this may end late
        (let ((slot (- n 2)) (other (copy-seq types)) (module (wasm-module '(#x20 1))) (at 4096))
          (setf (aref other slot) (1+ +jit-type+))
          (flet ((answer (types &optional (slot slot))
                   ;; The guest's memory as it was after
                   (let ((was (copy-out at (length module))) (held (svref cl-linux.kernel::**table** slot)))
                     (unwind-protect
                          (progn (setf cl-linux.kernel::**types** types)
                                 (mem-put at module)
                                 (list (jit-host-compile at (length module) slot 0) (eq held (svref cl-linux.kernel::**table** slot))))
                       (mem-put at was)
                       (jit-host-free slot)))))
            (unwind-protect
                 (progn
                   (check "a slot of another type gets no module, and keeps what it has" (equal '(-1 t) (answer other)))
                   (check "nor does one that is not kwemu's" (equal '(-1 t) (answer types (1- first))))
                   (check "the same module is taken for one of kwemu's" (= +jit-slow+ (first (answer types)))))
              (setf cl-linux.kernel::**types** types)))))
      (let ((stub (jit-slot-stub-of slot)))
        (setf (svref cl-linux.kernel::**table** slot) #'identity
              (gethash slot *jit-slots*) (make-jit-slot :stub stub))
        (jit-host-free slot)
        (check "a free puts back kwemu's stub, compiled (not the stub that compiles itself on its first call)"
               (and (eq (svref cl-linux.kernel::**table** slot) stub)
                    (gethash (gethash slot *slot-funcs*) *compiled*))))))))

;;; ---- console (M3) ----

(defclass collecting-octet-stream (octet-stream)
  ((got :initform (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :reader collected)
   (lock :initform (sb-thread:make-mutex :name "collect") :reader collect-lock)))

(defmethod octet-sink-write ((s collecting-octet-stream) buf start end)
  (sb-thread:with-mutex ((collect-lock s))
    (loop for i from start below end do (vector-push-extend (aref buf i) (collected s)))))

(defun collected-string (s)
  (sb-thread:with-mutex ((collect-lock s))
    (sb-ext:octets-to-string (coerce (collected s) '(simple-array (unsigned-byte 8) (*)))
                             :external-format '(:utf-8 :replacement #\ufffd))))

(defun wait-until (fn &optional (seconds 30))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        until (funcall fn)
        do (when (> (get-internal-real-time) deadline) (return nil)) (sleep 0.02)
        finally (return t)))

(deftest test-machine-shell-on-streams "console"
  (with-test-machine (m)
    (let ((out (make-string-output-stream)))
      (let ((code (let ((*standard-input* (make-string-input-stream (format nil "echo a-$((1+2))~%echo é >&2~%exit 3~%")))
                        (*standard-output* out))
                    (machine-shell m))))
        (check "the exit code of the program" (eql code 3))
        (check "what it wrote, on *standard-output*" (let ((s (get-output-stream-string out)))
                                                       (and (search "a-3" s) (search "é" s))))))
    (let ((out (make-string-output-stream)))
      (check "the end of the input ends the program's input"
             (eql 0 (let ((*standard-input* (make-string-input-stream (format nil "echo b~%")))
                          (*standard-output* out))
                      (machine-shell m :program '("cat")))))
      (check "cat wrote back the line" (string= (get-output-stream-string out) (format nil "echo b~%"))))
    (check "the program and its user"
           (let ((out (make-string-output-stream)))
             (let ((*standard-input* (make-string-input-stream ""))
                   (*standard-output* out))
               (machine-shell m :program '("sh" "-c" "id -u; pwd") :user "root" :directory "/tmp"))
             (string= (get-output-stream-string out) (format nil "0~%/tmp~%"))))
    (check "no terminal for it on streams"
           (let ((out (make-string-output-stream)))
             (let ((*standard-input* (make-string-input-stream ""))
                   (*standard-output* out))
               (machine-shell m :program '("sh" "-c" "tty || true")))
             (search "not a tty" (get-output-stream-string out))))))

(deftest test-machine-console-input "console"
  (let ((console (make-instance 'collecting-octet-stream :direction :output)))
    (with-test-machine (m :console console)
      (machine-console-input m (format nil "echo hi-$((6*7)) ü~%"))
      (check "the console's shell reads what is typed"
             (wait-until (lambda () (search "hi-42 ü" (collected-string console)))))
      (check "a byte stream gets the console's bytes as they are (a terminal's escape sequences too)"
             (find 27 (sb-thread:with-mutex ((collect-lock console)) (copy-seq (collected console)))))
      (machine-console-input m (sb-ext:string-to-octets (format nil "echo octets~%")))
      (check "octets too" (wait-until (lambda () (search (format nil "~%octets") (collected-string console)))))
      (machine-close m)
      (check "a machine that has stopped"
             (error-is (failure (machine-console-input m "x")) :stopped)))))

;;; On a terminal: another Lisp of this core, under a pty, typed at as a person would

(defvar *temp-files* nil)

(defun pty-lisp (forms &key (pty t))
  "Start this Lisp's core under a pseudo-terminal, or with pty nil on pipes, loading cl-linux and running forms. nil where no
   pty can be opened (some sandboxes and CI runners refuse them)."
  (let ((script (format nil "~a/pty-~d.lisp" (uiop:temporary-directory) (random 1000000000))))
    (push script *temp-files*)
    (with-open-file (out script :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (let ((*package* (find-package :cl-linux)))
          (format out "(in-package :cl-linux)~%~{~s~%~}" forms))))
    (handler-case
        (let ((p (sb-ext:run-program sb-ext:*runtime-pathname*
                                     (list "--core" (namestring sb-ext:*core-pathname*) "--noinform"
                                           "--non-interactive" "--load"
                                           (namestring (merge-pathnames "scripts/load.lisp" (asdf:system-source-directory "cl-linux")))
                                           "--load" script)
                                     :pty pty :input (if pty t :stream) :output (if pty t :stream) :error :output
                                     :wait nil :environment (cons "TERM=xterm-test"
                                                        (remove-if (lambda (e) (and (>= (length e) 5) (string= "TERM=" e :end2 5)))
                                                                   (sb-ext:posix-environ))))))
          (and (or (not pty) (sb-ext:process-pty p)) (sb-ext:process-alive-p p) p))
      (error () nil))))

(defun pty-done (p)
  (when (sb-ext:process-alive-p p) (sb-ext:process-kill p 9) (sb-ext:process-wait p))
  (sb-ext:process-close p))

(defun pty-type (p text) (let ((pty (sb-ext:process-pty p))) (write-string text pty) (finish-output pty)))

(defun pty-expect (p text &optional (seconds 120))
  "Read the pty until text has come; all read so far, or nil at the time limit or the end. The guest's line editor
   asks the terminal where the cursor is (ESC [6n) and waits for the answer: it is given, as a terminal would."
  (let ((pty (sb-ext:process-pty p)) (seen (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (ask (format nil "~c[6n" (code-char 27))))
    (flet ((ends-with (tail) (let ((n (length seen)) (k (length tail)))
                               (and (>= n k) (string= tail seen :start2 (- n k))))))
      (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
            do (when (> (get-internal-real-time) deadline) (return nil))
               ;; Linux tells the end of a pty by an error, whichever asks first
               (if (handler-case (listen pty) (stream-error () (return nil)))
                   (let ((c (handler-case (read-char-no-hang pty nil :eof) (stream-error () :eof))))
                     (cond ((eq c :eof) (return nil))
                           (c (vector-push-extend c seen)
                              (when (ends-with ask) (pty-type p (format nil "~c[1;1R" (code-char 27))))
                              (when (ends-with text) (return (coerce seen 'simple-string))))))
                   (sleep 0.02))))))

(defun pty-finish (p &optional (seconds 60))
  "The exit code of p, waiting up to seconds (then it is killed: nil)."
  (loop repeat (* seconds 50) while (sb-ext:process-alive-p p) do (sleep 0.02))
  (if (sb-ext:process-alive-p p)
      (progn (sb-ext:process-kill p 9) (sb-ext:process-wait p) nil)
      (sb-ext:process-exit-code p)))

(deftest test-machine-shell-on-a-terminal "console"
  (let ((p (pty-lisp `((let ((m (new-machine :memory-bytes ,(* 128 1024 1024))))
                         (sb-posix:ioctl 0 #+darwin #x80087467 #-darwin #x5414
                                         (sb-alien:sap-alien (sb-alien:alien-sap
                                                              (let ((w (sb-alien:make-alien (sb-alien:unsigned 16) 4)))
                                                                (setf (sb-alien:deref w 0) 31 (sb-alien:deref w 1) 101
                                                                      (sb-alien:deref w 2) 0 (sb-alien:deref w 3) 0)
                                                                w))
                                                             (* t)))
                         (format t "~&ready~%") (finish-output)
                         (let ((code (machine-shell m)))
                           (format t "~&shell-ended ~d~%" code) (finish-output)
                           (format t "~&escaped ~d~%line1~%line2~%" (machine-shell m)) (finish-output)
                           (machine-close m)
                           (sb-ext:exit :code 0 :abort t)))))))
    (if (null p)
        (progn (incf *skipped*) (format t "~&skip ~a: no pseudo-terminal can be opened here~%" 'test-machine-shell-on-a-terminal))
        (unwind-protect
             (progn
               (check "the child Lisp starts" (pty-expect p "ready" 300))
               (pty-type p (format nil "stty size; tty; echo $TERM~c" #\Return))
               (check "the guest's terminal: this one's size and TERM, a terminal of its own"
                      (let ((seen (pty-expect p "xterm-test")))
                        (and seen (search "31 101" seen) (search "/dev/pts/" seen))))
               ;; Typed as a person would: each line once the prompt is there (the guest's line editor asks the
               ;; terminal where the cursor is, and takes what comes next as the answer)
               (pty-expect p "# " 30)
               (pty-type p (format nil "cat > /dev/null~c" #\Return))
               (pty-expect p (format nil "/dev/null~c~%" #\Return) 30)
               (sleep 0.5)
               (pty-type p (string (code-char 3)))
               (check "Ctrl-C goes to the guest's program, not to this Lisp"
                      (and (pty-expect p "# " 30)
                           (progn (pty-type p (format nil "echo after-$((2*3))~c" #\Return))
                                  (pty-expect p "after-6" 30))))
               (pty-expect p "# " 30)
               (pty-type p (format nil "exit 5~c" #\Return))
               (check "the exit code" (pty-expect p "shell-ended 5" 60))
               (pty-expect p "# " 60)
               (pty-type p (format nil "sleep 1000~c" #\Return))
               (pty-expect p (format nil "1000~c~%" #\Return) 30)
               (sleep 0.3)
               (pty-type p (string (code-char 29)))
               (check "Ctrl-] kills a program that does not end" (pty-expect p "escaped 137" 60))
               (check "the terminal is put back: a newline returns the carriage again"
                      (pty-expect p (format nil "line1~c~%line2" #\Return) 30))
               (check "the Lisp ends" (eql 0 (pty-finish p))))
          (pty-done p)))))

(deftest test-run-console-on-a-terminal "console"
  (let ((p (pty-lisp `((format t "~&ready~%") (finish-output)
                       (let ((why (run-console :memory-bytes ,(* 128 1024 1024) :timeout 300)))
                         (format t "~&console-ended ~(~a~)~%" (first why)) (finish-output)
                         (sb-ext:exit :code 0 :abort t))))))
    (if (null p)
        (progn (incf *skipped*) (format t "~&skip ~a: no pseudo-terminal can be opened here~%" 'test-run-console-on-a-terminal))
        (unwind-protect
             (progn
               (check "the console's shell prompts" (pty-expect p "# " 300))
               (pty-type p (format nil "echo hi-$((6*7))~c" #\Return))
               (check "what is typed reaches it" (pty-expect p "hi-42" 60))
               (pty-type p (string (code-char 29)))
               (check "Ctrl-] leaves" (pty-expect p "console-ended escape" 60))
               (check "and the Lisp goes on" (eql 0 (pty-finish p))))
          (pty-done p)))))

;;; ---- The network ----

(defmacro losing-dhcp (n &body body)
  "Run body with the first n DHCP messages of the guest lost; how many there were."
  `(let ((seen 0))
     (sb-int:encapsulate 'handle-dhcp 'losing (lambda (f &rest args) (if (<= (incf seen) ,n) nil (apply f args))))
     (unwind-protect (progn ,@body) (sb-int:unencapsulate 'handle-dhcp 'losing))
     seen))

(defparameter *address* "ip -4 -o addr show dev eth0 | sed 's/.*inet \\([^ ]*\\).*/\\1/'")

(deftest test-network-is-configured-and-pings "net"
  (let ((*network* (make-network)))
    (with-test-machine (m)
      (check "the address" (string= (output m *address*) (nl "10.0.2.15/24")))
      (check "the route" (search "default via 10.0.2.2 dev eth0" (output m "ip route")))
      (check "the name server" (search "nameserver 10.0.2.3" (output m "cat /etc/resolv.conf")))
      (loop for ip in '("10.0.2.2" "10.0.2.3")
            do (check (format nil "ping ~a" ip) (search "1 packets received" (output m (format nil "ping -c 1 -W 10 ~a" ip)))))
      (check "a ping with a payload" (search "3 packets received" (output m "ping -c 3 -i 0.1 -s 1400 -W 10 10.0.2.2")))
      (check "a ping elsewhere is prohibited"
             ;; and says so: the guest counts the ICMP messages of a destination unreachable
             (let ((r (output m "ping -c 1 -W 2 93.184.216.34; awk '/^Icmp:/ && !h { split($0, n); h = 1; next }
                                 /^Icmp:/ { for (i in n) if (n[i] == \"InDestUnreachs\") print \"unreachable\", $i }' /proc/net/snmp")))
               (and (search "0 packets received" r) (search (nl "unreachable 1") r)))))))

(deftest test-run-console-does-not-wait-for-the-network "net"
  ;; As when the kernel is new: its network takes far longer than the console's user waits
  (flet ((console (wait key text &rest args)
           "What the console said of its end, whether it had a network, whether a thread is left; and whether it wrote text."
           (let ((p (pty-lisp `((setf *network-wait* ,wait)
                                (sb-thread:make-thread (lambda () (sleep 100) (sb-ext:exit :code 1 :abort t))) ; a limit of the test's own
                                (let* ((net nil) (start (now-seconds)))
                                  (sb-int:encapsulate 'wait-for-network 'test (lambda (f m) (setf net (and (machine-net m) t)) (funcall f m)))
                                  (let ((why (run-console :memory-bytes ,(* 128 1024 1024) :network '("a.test") ,@args)))
                                    (format t "~&console-ended (~(~s~) ~d ~a ~a)~%" (first why) (round (- (now-seconds) start)) net
                                            (and (find "console network" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal) t))
                                    (finish-output)
                                    (sb-ext:exit :code 0 :abort t))))
                              :pty nil))
                 (said nil))
             (unwind-protect
                  (progn
                    (when key (write-char key (sb-ext:process-input p)) (finish-output (sb-ext:process-input p)))
                    (loop for line = (read-line (sb-ext:process-output p) nil) while line
                          for at = (search "console-ended " line)
                          do (when (and text (search text line)) (setf said t))
                          when at return (append (read-from-string line nil nil :start (+ at 14)) (list said))))
               (pty-done p)))))
    (let ((time (console "sleep 100" nil nil :timeout 3)) (key (console "sleep 100" (code-char 29) nil :timeout 60)) (failed (console "echo no-lease-today >&2; exit 1" nil "no-lease-today" :timeout 8)))
      (check (format nil "the time limit counts: ~s" time) (and (eq (first time) :timeout) (<= 3 (second time) 20) (equal (cddr time) '(t nil nil))))
      (check (format nil "Ctrl-] leaves: ~s" key) (and (eq (first key) :escape) (<= (second key) 20)))
      (check (format nil "a network that fails is said, and the console goes on: ~s" failed) (and (eq (first failed) :timeout) (equal (cddr failed) '(t nil t)))))))

(defvar *asked* nil "The names a test's resolver was asked for, on threads of the pool")
(defvar *asked-lock* (sb-thread:make-mutex))
(defun network-threads () (count "network" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal))

(deftest test-guest-looks-names-up "net"
  (let* ((asked nil) (state nil)
         (*resolve-host* (lambda (name) (sb-thread:with-mutex (*asked-lock*) (push name *asked*))
                           (cond ((string= name "two.example.com") (list #x5db8d822 #xcb007107))
                                 ((string= name "broken.example.com") (error "no server")))))
         (*network* '("*.example.com" "*.internal.test")))
    (setf *asked* nil)
    (with-test-machine (m)
      (setf state (machine-state m))
      (flet ((nslookup (name) (output m (format nil "nslookup ~a 2>&1; echo status $?" name))))
        (let ((r (nslookup "TWO.example.com")))
          (check "a name that is allowed" (and (search "93.184.216.34" r) (search "203.0.113.7" r) (search (nl "status 0") r))))
        (check "one that does not exist" (search "NXDOMAIN" (nslookup "none.example.com")))
        (check "one that is not allowed looks the same" (search "NXDOMAIN" (nslookup "secret.test")))
        (check "the host's resolver failed" (search "SERVFAIL" (nslookup "broken.example.com")))
        (check "through the C library"
               (let ((r (output m "ping -c 1 -W 1 two.example.com 2>&1; ping -c 1 -W 1 secret.test 2>&1; true")))
                 (and (or (search "(93.184.216.34)" r) (search "(203.0.113.7)" r)) (search "bad address 'secret.test'" r)))))
      (setf asked (remove-duplicates *asked* :test #'string=))
      (check "the host was asked for the allowed names alone"
             (equal (sort asked #'string<) '("broken.example.com" "none.example.com" "two.example.com")))
      (check "their addresses are known by them" (equal (address-names (net-resolved (machine-net m)) #xcb007107) '("two.example.com")))
      (check "one thread carries it" (= (network-threads) 1)))
    (check "which ends with the machine" (and (zerop (network-threads)) (null (ks-net state))))))

(deftest test-network-ends-while-a-lookup-waits "net"
  (let* ((gate (sb-thread:make-semaphore)) (reached (sb-thread:make-semaphore)) (done (sb-thread:make-semaphore))
         (*network* t)
         (m (let ((*resolve-host* (lambda (name) (declare (ignore name)) (sb-thread:signal-semaphore reached) (sb-thread:wait-on-semaphore gate)
                                    (sb-thread:signal-semaphore done) (list 1))))
              (boot-machine)))
         (net (machine-net m)))
    (cmd-start (machine-command m "nslookup" "slow.test"))
    (check "the lookup is under way" (sb-thread:wait-on-semaphore reached :timeout 30))
    (let ((start (now-seconds)))
      (machine-close m)
      (check "the machine closes without waiting for it" (< (- (now-seconds) start) 4)))
    (let ((*resolve-host* (lambda (name) (declare (ignore name)) (list #x5db8d822))))
      (with-test-machine (m)
        (sb-thread:signal-semaphore gate 10)
        (check "the lookup ends once the next machine runs" (sb-thread:wait-on-semaphore done :timeout 30))
        (check "which it does not reach" (search "93.184.216.34" (output m "nslookup slow.test")))
        (check "nor the ended one" (and (null (net-in net)) (not (eq net (machine-net m)))))))))

(deftest test-network-ends-with-a-machine-that-ends-itself "net"
  (let* ((*network* (make-network)) (m (boot-machine)) (net (machine-net m)))
    (failure (machine-exec m '("sh" "-c" "poweroff -f") :timeout 60))
    (check "the machine stops" (wait-for 30 (lambda () (machine-stopped-p m))))
    (check "and its network, without machine-close" (wait-for 10 (lambda () (zerop (network-threads)))))
    (check "which leaves no pipe" (null (net-wake-in net)))
    (machine-close m)
    (check "machine-close clears it" (null (ks-net (machine-state m))))))

(defun loopback-server (serve)
  "A server on this host's loopback that calls serve with each connection's stream, on a thread of its own: its port, and a
   function that ends it."
  (let* ((s (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)) (open t))
    (sb-bsd-sockets:socket-bind s #(127 0 0 1) 0) (sb-bsd-sockets:socket-listen s 50)
    (let ((port (nth-value 1 (sb-bsd-sockets:socket-name s))))
      (sb-thread:make-thread
       (lambda ()
         (loop (let ((c (ignore-errors (sb-bsd-sockets:socket-accept s))))
                 (unless (and c open) (when c (sb-bsd-sockets:socket-close c)) (sb-bsd-sockets:socket-close s) (return))
                 (sb-thread:make-thread
                  (lambda () (unwind-protect
                                  (ignore-errors (funcall serve (sb-bsd-sockets:socket-make-stream c :input t :output t :element-type '(unsigned-byte 8) :buffering :full)))
                               (ignore-errors (sb-bsd-sockets:socket-close c)))))))))
      (values port
              (lambda () (setf open nil)
                (let ((c (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
                  (ignore-errors (sb-bsd-sockets:socket-connect c #(127 0 0 1) port)) (sb-bsd-sockets:socket-close c)))))))
(defmacro with-loopback-server ((port serve) &body body)
  (let ((end (gensym)))
    `(multiple-value-bind (,port ,end) (loopback-server ,serve) (unwind-protect (progn ,@body) (funcall ,end)))))
(defun read-request (stream)
  "The lines of an HTTP request, as one string."
  (let ((all (make-string-output-stream)))
    (loop with line = 0 for b = (read-byte stream nil) while b
          do (write-char (code-char b) all)
             (case b (13) (10 (when (zerop line) (return)) (setf line 0)) (t (incf line))))
    (get-output-stream-string all)))
(defun respond (stream body)
  (write-sequence (map 'octets #'char-code (format nil "HTTP/1.0 200 OK~c~cContent-Length: ~d~c~c~c~c" #\Return #\Newline (length body) #\Return #\Newline #\Return #\Newline)) stream)
  (write-sequence body stream) (finish-output stream))
(defun some-bytes (n) (let ((b (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n b) (setf (aref b i) (logand (logxor (* i 31) (ash i -7)) 255)))))
(defun md5 (octets) (format nil "~(~{~2,'0x~}~)" (coerce (sb-md5:md5sum-sequence octets) 'list)))
(defun count-lines (what text) (loop with at = 0 for i = (search what text :start2 at) while i count t do (setf at (1+ i))))
(defun count-fds () (loop for fd below 1000 count (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd))))
(defun network-connections (m) (hash-table-count (net-tcps (machine-net m))))
(defparameter *example* (lambda (name) (when (search "example.com" name) (list (if (search "inside" name) #x0a000001 #x5db8d822)))) "A resolver")

(deftest test-guest-connects-where-it-may "net"
  (let ((went nil) (requests nil))
    (with-loopback-server (port (lambda (s) (push (read-request s) requests) (respond s (map 'octets #'char-code "welcome"))))
      (let ((*resolve-host* *example*)
            (*net-route* (lambda (ip p) (push (list ip p) went) (values #x7f000001 port)))
            (*network* (lambda (d) (and (destination-matches-p d "www.example.com" "inside.example.com") (member (destination-port d) '(nil 80 8080))))))
        (with-test-machine (m)
          (flet ((get-url (url) (output m (format nil "wget -T 20 -qO- ~a 2>&1; echo status $?" url))))
            (check "an address it did not look up" (search "refused" (get-url "http://93.184.216.34/")))
            (check "a name it may not reach" (search "bad address" (get-url "http://EVIL.example.com/")))
            (check "a name it may" (string= (get-url "http://www.example.com/") (nl "welcomestatus 0")))
            (check "in other letters, on another port" (string= (get-url "http://WWW.Example.COM.:8080/x") (nl "welcomestatus 0")))
            (check "a port it may not" (search "refused" (get-url "http://www.example.com:443/")))
            (check "a name of a private address" (search "refused" (get-url "http://inside.example.com/")))
            (check "went to the allowed ones alone" (equal (reverse went) '((#x5db8d822 80) (#x5db8d822 8080))))
            (check "and came there" (and (= (length requests) 2) (search "GET /x " (first requests)))))
          (check "no connection is left" (wait-for 5 (lambda () (zerop (network-connections m))))))))))

(deftest test-guest-transfers "net"
  (let* ((down (some-bytes 16000000)) (sum (md5 down)) (got nil) (lock (sb-thread:make-mutex))
         (*network* '("93.184.216.34")))
    (with-loopback-server (port (lambda (s)
                                  (let ((what (read-byte s)))
                                    (ecase (code-char what)
                                      (#\d (write-sequence down s) (finish-output s))
                                      (#\e (loop (write-sequence down s)))
                                      ;; All of it, then a word back: the guest has ended its side alone
                                      (#\u (let* ((b (make-array 20000000 :element-type '(unsigned-byte 8))) (n (read-sequence b s)))
                                             (sb-thread:with-mutex (lock) (push (md5 (subseq b 0 n)) got))
                                             (write-sequence (map 'octets #'char-code (format nil "got ~d" n)) s) (finish-output s)))))))
      (let ((*net-route* (lambda (ip p) (declare (ignore ip p)) (values #x7f000001 port))))
        (with-test-machine (m)
          (check "16 MB from a remote" (search sum (output m "echo -n d | nc 93.184.216.34 80 | md5sum")))
          (check "16 MB to it, and its answer after the guest's end"
                 (let ((r (output m "dd if=/dev/urandom of=/tmp/u bs=1000000 count=16 2>/dev/null; md5sum < /tmp/u; (echo -n u; cat /tmp/u) | nc 93.184.216.34 80")))
                   (and (search "got 16000000" r) (eql 0 (search (first got) r)))))
          (check "eight at once" (= 8 (count-lines sum (output m "for i in 1 2 3 4 5 6 7 8; do (echo -n d | nc 93.184.216.34 80 | md5sum) & done; wait"))))
          (check "one that comes to four that never end gets its share"
                 (search "[got 1000]" (output m "for i in 1 2 3 4; do (echo -n e | nc 93.184.216.34 80 > /dev/null) & done; sleep 0.5
                                                 r=$(head -c 1000 /dev/zero | (echo -n u; cat) | timeout 10 nc 93.184.216.34 80); killall nc; echo \"[$r]\"")))
          (check "no connection is left" (wait-for 5 (lambda () (zerop (network-connections m))))))))))

(defun only-example (d) (destination-matches-p d "www.example.com:80"))
(deftest test-network-argument "net"
  (with-loopback-server (port (lambda (s) (read-request s) (respond s (map 'octets #'char-code "welcome"))))
    (let ((*resolve-host* *example*) (*net-route* (lambda (ip p) (declare (ignore ip p)) (values #x7f000001 port))))
      (flet ((reached (network)
               (with-machine (m :network network :memory-bytes (* 128 1024 1024))
                 (list (machine-run m '("sh" "-c" "ls /sys/class/net | tr '\\n' ' '") :output :string)
                       (loop for url in '("http://www.example.com/" "http://www.example.com:81/" "http://inside.example.com/")
                             collect (string= "welcome" (machine-run m (list "sh" "-c" (format nil "wget -T 20 -qO- ~a 2>/dev/null; true" url)) :output :string)))))))
        (check "none" (equal (reached nil) '("lo " (nil nil nil))))
        (check "nothing" (equal (reached (make-network)) '("eth0 lo " (nil nil nil))))
        (check "patterns with ports" (equal (reached '("www.example.com:80" "inside.example.com")) '("eth0 lo " (t nil nil))))
        (check "a function's name" (equal (reached 'only-example) '("eth0 lo " (t nil nil))))
        (check "anything but internal networks" (equal (reached t) '("eth0 lo " (t t nil))))
        (check "those, too" (equal (reached (make-network :allow t :private '("inside.example.com"))) '("eth0 lo " (t t t))))))))

(deftest test-connect-to-a-lisp-function "net"
  (let ((*resolve-host* *example*) (heard nil) (big (some-bytes 3000000)))
    (flet ((serve (s)
             (setf heard (loop for line = (string-right-trim '(#\Return) (read-line s)) until (string= line "") collect line))
             (format s "HTTP/1.0 200 OK~c~%~c~%" #\Return #\Return)
             (if (search "/big" (first heard)) (write-sequence big s) (write-string "from Lisp" s))))
      (with-test-machine (m :network (make-network :allow '("www.example.com:80") :connect (constantly #'serve)))
        (check "wget gets what a function says" (string= "from Lisp" (output m "wget -qO- http://www.example.com/")))
        (check "which hears the request" (and (search "GET / " (first heard)) (member "Host: www.example.com" heard :test #'string-equal)))
        (check "much of it" (string= (output m "wget -qO- http://www.example.com/big | wc -c") (nl "3000000"))))
      (let ((count nil))
        (with-test-machine (m :network (make-network :allow '("192.0.2.1:7000")
                                                     :connect (constantly (lambda (s)
                                                                            (guest-connection-set-timeout s :read 60 :write 60)
                                                                            (write-line "enough" s) (guest-connection-close-write s)
                                                                            (setf count (loop while (read-byte s nil) count t))))))
          (check "one that ended its side gets the rest of what the guest sends"
                 (and (string= (nl "enough") (output m "(sleep 0.5; head -c 1000000 /dev/zero) | nc 192.0.2.1 7000"))
                      (wait-for 5 (lambda () (eql count 1000000)))))))
      (with-test-machine (m :network (make-network :allow '("only.test:80" "two.test:81") :hosts '(("only.test" "192.0.2.1") ("two.test" "192.0.2.2"))
                                                   :connect (lambda (d) (and (equal (destination-names d) '("only.test")) #'serve))))
        (check "at a name that is only here" (string= "from Lisp" (output m "wget -qO- http://only.test/")))
        (check "which it asked for" (member "Host: only.test" heard :test #'string-equal))
        (check "not on another port, nor at another name"
               (string= "" (output m "for u in only.test:81 two.test:81; do wget -T 20 -qO- http://$u/ 2>/dev/null && echo yes; done; true")))))))

(deftest test-guest-datagrams "net"
  (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)) (open t) (fds nil) (sizes nil))
    (sb-bsd-sockets:socket-bind s #(127 0 0 1) 0)
    (let* ((port (nth-value 1 (sb-bsd-sockets:socket-name s)))
           (*resolve-host* *example*) (*network* '("www.example.com"))
           ;; Port 7 has a server that says it back; port 9 nobody
           (*net-route* (lambda (ip p) (declare (ignore ip)) (values #x7f000001 (if (= p 7) port 1))))
           (server (sb-thread:make-thread
                    (lambda ()
                      (loop (multiple-value-bind (b n ip p) (sb-bsd-sockets:socket-receive s (make-array 2000 :element-type '(unsigned-byte 8)) nil :element-type '(unsigned-byte 8))
                              (unless open (return))
                              (push n sizes)
                              (sb-bsd-sockets:socket-send s (subseq b 0 n) nil :address (list ip p))))))))
      (unwind-protect
           (progn
             (setf fds (count-fds))
             (with-test-machine (m)
               (flet ((say (host port text) (output m (format nil "echo ~a | nc -u -w 2 ~a ~d 2>&1; true" text host port))))
                 (check "there and back" (search "hello" (say "www.example.com" 7 "hello")))
                 (check "one flow for it" (= 1 (hash-table-count (net-flows (machine-net m)))))
                 ;; In one write: nc sends what it reads at once
                 (check "as much as a datagram takes" (progn (output m "dd if=/dev/zero bs=1472 count=1 2>/dev/null | nc -u -w 1 93.184.216.34 7 | wc -c") (member 1472 sizes)))
                 (check "nobody there: told at once" (let ((start (now-seconds))) (output m "echo x | nc -u -w 20 93.184.216.34 9; true") (< (- (now-seconds) start) 10)))
                 (let ((n (length sizes)))
                   (check "not allowed: told at once" (let ((start (now-seconds))) (output m "echo x | nc -u -w 20 93.184.216.35 7; true") (< (- (now-seconds) start) 10)))
                   (check "and does not get there" (= n (length sizes))))))
             (check "no fd is left" (wait-for 10 (lambda () (<= (count-fds) fds)))))
        (setf open nil)
        (let ((c (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
          (sb-bsd-sockets:socket-send c (make-array 1 :element-type '(unsigned-byte 8)) nil :address (list #(127 0 0 1) port)) (sb-bsd-sockets:socket-close c))
        (sb-thread:join-thread server :timeout 5 :default nil)
        (sb-bsd-sockets:socket-close s)))))

(deftest test-machine-ends-amid-connections "net"
  (let ((ends (make-array 0 :adjustable t :fill-pointer t)) (block (some-bytes 1000000)) (*network* '("93.184.216.34")))
    (with-loopback-server (port (lambda (s) (vector-push-extend (handler-case (loop (write-sequence block s) (finish-output s)) (error () :cut)) ends)))
      (let ((*net-route* (lambda (ip p) (declare (ignore ip)) (values #x7f000001 (if (= p 80) port 1)))) (fds (count-fds)))
        (loop for (how end) in (list (list "machine-close" #'machine-close)
                                     (list "power off" (lambda (m) (failure (machine-exec m '("sh" "-c" "poweroff -f") :timeout 60)) (wait-for 30 (lambda () (zerop (network-threads)))) (machine-close m))))
              for n from 1
              do (let ((m (boot-machine)))
                   (cmd-start (machine-command m "sh" "-c" "nc 93.184.216.34 80 > /dev/null < /dev/zero"))
                   (check "the guest is busy" (wait-for 20 (lambda () (plusp (network-connections m)))))
                   (sleep 0.2) (funcall end m)
                   (check (format nil "~a: the remote sees the connection end" how) (wait-for 10 (lambda () (= n (length ends)))))))
        (check "no fd is left" (wait-for 10 (lambda () (<= (count-fds) fds))))
        (let ((asked (sb-thread:make-semaphore)) (gate (sb-thread:make-semaphore)))
          (let* ((*network* (lambda (d) (declare (ignore d)) (sb-thread:signal-semaphore asked) (sb-thread:wait-on-semaphore gate) t)) (m (boot-machine)))
            (cmd-start (machine-command m "nc" "93.184.216.34" "80"))
            (check "the predicate is asked" (sb-thread:wait-on-semaphore asked :timeout 20))
            (let ((start (now-seconds))) (machine-close m) (check "the machine does not wait for it" (< (- (now-seconds) start) 4))))
          (with-test-machine (m)
            (sb-thread:signal-semaphore gate) (sleep 0.1)
            (check "its answer connects nothing, and the next machine connects" (and (zerop (network-connections m)) (string= (output m "nc 93.184.216.34 80 < /dev/null | head -c 5 | wc -c") (nl "5"))))
            (check "a port nobody listens at" (search "refused" (output m "wget -O- http://93.184.216.34:81/ 2>&1; true")))))))))

(deftest test-bad-network-boots-nothing "net"
  (check "a bad pattern" (typep (failure (new-machine :network '("*."))) 'linux-error))
  (check "no thread to be had"
         (let ((*network* (make-network)))
           (sb-int:encapsulate 'net-start 'test (lambda (f net) (declare (ignore f net)) (error "no thread")))
           (unwind-protect (let ((e (failure (new-machine :network *network*)))) (and (typep e 'linux-error) (search "linux: network: no thread" (princ-to-string e))))
             (sb-int:unencapsulate 'net-start 'test))))
  (check "no machine is left that seems to run" (and (null (kernel-busy-p)) (zerop (network-threads))))
  (with-test-machine (m) (check "the next one starts" (string= (output m "echo ok") (nl "ok")))))

(deftest test-no-jit-with-a-kwemu-it-does-not-know "robust"
  (jits)                                ; the kernel is loaded
  (let ((threads (length (sb-thread:list-all-threads))))
    (with-changed (kwemu-abi (lambda (f) (declare (ignore f)) 99))
      (loop for jit in (if (limits-shared (memory-limits)) '() '(t #+arm64 :direct)) ; else there is none to refuse
            for e = (failure (boot-machine :jit jit))
            do (check (format nil ":jit ~(~s~) is refused" jit) (and (typep e 'linux-error) (search "interface 99" (princ-to-string e)) t))
               (check "and nothing is left" (and (null (kernel-busy-p)) (<= (length (sb-thread:list-all-threads)) threads))))
      (with-test-machine (m :jit nil) (check "without one it runs" (string= (output m "echo ok") (nl "ok")))))
    ;; One that :jit t is written for and :direct is not, or not with this kernel
    #+arm64
    (when (jit-kernel-p t)
      (flet ((refused-p (text)
               (let ((e (failure (boot-machine :jit :direct))))
                 (and (typep e 'linux-error) (search text (princ-to-string e)) (search "take :jit t" (princ-to-string e)) t))))
        (let ((*direct-abis* '(3)))
          (check ":direct alone is refused, and the other named" (refused-p "not 3)")))
        (dolist (gone *direct-functions*)
          (with-changed (kernel-has-p (lambda (f name) (and (string/= name gone) (funcall f name))))
            (check (format nil "so it is with a kernel that has no ~a" gone) (refused-p "a build that cl-linux does not know)"))))))))

(deftest test-an-ended-machine-does-not-reach-the-next "robust"
  ;; It is left as it is, with what its user still has of it, and another one runs
  (let* ((*network* (make-network)) (old (boot-machine :jit (jit-kernel-p t))) (sink (make-obuf)) (cat (machine-command old "cat")) (in (cmd-stdin-pipe cat)) (net (machine-net old)))
    (setf (cmd-stdout cat) (obuf-sink sink))
    (cmd-start cat) (bpipe-write in (utf8 "for the old one"))
    (failure (machine-exec old '("sh" "-c" "poweroff -f") :timeout 60))
    (check "it stops by itself" (wait-for 30 (lambda () (machine-stopped-p old))))
    (let ((how (machine-result old)) (requests (getf (machine-jit-stats old) :requests)))
      (with-test-machine (m :jit (jit-kernel-p t))
        (output m "true")
        (let ((sessions (ks-sessions (machine-state m))))
          (check "its programs have ended" (typep (failure (cmd-wait cat :timeout 20)) 'machine-stopped))
          (check "to signal one reaches nothing of the next one's"
                 (progn (failure (cmd-signal cat +sigkill+)) (equal sessions (ks-sessions (machine-state m)))))
          (check "nor started" (typep (failure (machine-exec old '("touch" "/tmp/reached"))) 'machine-stopped))
          (check "nor typed on its console" (typep (failure (machine-console-input old (nl "touch /tmp/reached"))) 'machine-stopped))
          (check "nor can it be saved" (typep (failure (machine-snapshot old)) 'machine-stopped))
          (check "the kernel cannot be loaded anew under the one that runs" (typep (failure (load-kernel)) 'linux-error))
          (check "nor connected to" (typep (failure (machine-dial old "tcp" "127.0.0.1:1")) 'linux-error))
          (let ((raised '()))
            (with-changed (raise-irqs (lambda (f bits) (push (current-state) raised) (funcall f bits)))
              (loop while (net-to-guest net) do (pop (net-to-guest net)))
              (setf (net-count net) 0)
              (net-deliver net (list (make-octets 14))))
            (check "a frame for it does not interrupt the next one" (not (member (machine-state m) raised))))
          (check "its JIT is counted for itself" (and (eql requests (getf (machine-jit-stats old) :requests)) (null (ks-jit-open (machine-state old)))))
          (check "how it ended is still told" (equal how (machine-result old)))
          (check "and that it has" (search "stopped" (princ-to-string old)))
          (machine-close old)
          (check "closing it leaves the next as it is" (and (equal sessions (ks-sessions (machine-state m))) (null (machine-result m)) (equal how (machine-result old)))))
        (check "which runs on" (string= (output m "test -e /tmp/reached || echo untouched; i=0; while [ $i -lt 20000 ]; do i=$((i+1)); done; echo $i") (nl "untouched" "20000")))
        (when (jit-kernel-p t) (check "and has its JIT" (plusp (getf (machine-jit-stats m) :installed))))))))

(deftest test-what-a-machine-held-is-given-back "robust"
  (with-test-machine (m) (output m "true"))
  (let* ((image (format nil "~a/disk.img" (temp-dir "held"))) (before nil)
         ;; Not all open files: a collection meanwhile closes some that earlier tests left
         (held (lambda ()
                 (let ((ino (sb-posix:stat-ino (sb-posix:stat image))))
                   (list (loop for fd below 1000 count (eql ino (ignore-errors (sb-posix:stat-ino (sb-posix:fstat fd))))) (length *spare-memory*))))))
    (with-open-file (s image :direction :output :element-type '(unsigned-byte 8)) (write-sequence (make-octets 65536) s))
    (setf before (funcall held))
    (check "no reservation is taken" (and (zerop (first before)) (plusp (second before)) (null (running-kernels))))
    (with-test-machine (m :image image)
      (check "a machine has it, and its disk" (equal (funcall held) (list 1 (1- (second before))))))
    (check "closed, it gives back both" (equal (funcall held) before))
    (flet ((fails (what name)
             (check (format nil "~a: no machine" what)
                    (typep (unwind-protect (progn (sb-int:encapsulate name 'test (lambda (f &rest args) (declare (ignore f args)) (error "made up")))
                                                  (failure (boot-machine :image image)))
                             (sb-int:unencapsulate name 'test))
                           'error))
             (check "and nothing is held" (equal (funcall held) before))))
      (check "an image that is not there" (typep (failure (boot-machine :image "/nonexistent.img")) 'linux-error))
      (check "and nothing is held" (equal (funcall held) before))
      (fails "the devices fail" 'init-devices)
      (fails "the start fails" 'start-machine)
      (let ((*network* (make-network))) (fails "the network fails" 'net-start)))
    ;; The start is interrupted once the kernel runs, and so is giving back what it had
    (unwind-protect
         (progn (sb-int:encapsulate 'start-machine 'test (lambda (f &rest args) (apply f args) (throw 'left nil)))
                (sb-int:encapsulate 'net-close 'test (lambda (f net) (funcall f net) (throw 'left nil)))
                (let ((*network* (make-network))) (catch 'left (boot-machine :image image))))
      (sb-int:unencapsulate 'start-machine 'test)
      (sb-int:unencapsulate 'net-close 'test))
    (check "left twice, no kernel runs and nothing is held" (and (null (kernel-busy-p)) (equal (funcall held) before)))
    (let ((m (boot-machine :image image)))
      (failure (machine-exec m '("sh" "-c" "poweroff -f") :timeout 60))
      (check "one that ends by itself and is left" (wait-for 30 (lambda () (machine-stopped-p m))))
      (check "it has given back both" (wait-for 10 (lambda () (equal (funcall held) before))))
      (with-test-machine (m2) (check "the next has the reservation, and the disk is closed" (equal (funcall held) (list 0 (1- (second before))))))
      (machine-close m)
      (check "closed after that one, it gives nothing back twice" (equal (funcall held) before)))))

(deftest test-no-network-unless-asked-for "net"
  (with-test-machine (m)
    (check "lo alone" (string= (output m "ls /sys/class/net") (nl "lo")))))

(deftest test-network-gets-a-second-round-of-dhcp "net"
  (let ((*network* (make-network)) (image (sb-ext:posix-getenv "LINUX_TEST_IMAGE")))
    (loop for (what args) in `(("the base system" ())
                               ;; Its boot configures the network another way, and tells no one of a failure
                               ,@(when (and image (plusp (length image))) `(("a distribution" (:image ,image)))))
          do (check (format nil "~a: three messages lost, the fourth is answered" what)
                    (< 3 (losing-dhcp 3
                           (let ((m (apply #'boot-machine args)))
                             (unwind-protect (unless (string= (output m *address*) (nl "10.0.2.15/24")) (error "no address"))
                               (machine-close m)))))))
    (losing-dhcp 1000000
      (let ((e (failure (machine-close (boot-machine)))))
        (check "without an answer New fails, and says why"
               (and (typep e 'linux-error) (string= (princ-to-string e) "linux: network: no DHCP lease on eth0")))))
    (with-test-machine (m)
      (check "the next machine has a network" (string= (output m *address*) (nl "10.0.2.15/24"))))))

;;; ---- Snapshots: snapshot_test.go and snapshot_file_test.go, and program_test.go's of restored machines. Where go-linux's tests
;;; run the saved machine and the restored ones side by side, these run them one after another; side by side: "many" ----

(defun restore-test-machine (s &rest args)
  (apply #'restore-machine s (append args (list :console *console-log*)
                                     (when (equal (sb-posix:getenv "LINUX_TEST_JIT") "direct") '(:jit :direct)))))

(defmacro with-restored-test-machine ((m s &rest args) &body body)
  `(let ((,m (restore-test-machine ,s ,@args)))
     (unwind-protect (progn ,@body) (machine-close ,m))))

(defmacro with-saved ((s m boot-args &body saved) &body body)
  "Run body with s bound to the snapshot that saved, run with the machine m, returns; m is closed then."
  `(let ((,s (with-test-machine (,m ,@boot-args) ,@saved)))
     (unwind-protect (progn ,@body) (snapshot-close ,s))))

(defun snapshot-in-the-end (m &rest args)
  "A busy machine may refuse: it then runs on, and is asked again."
  (loop for tries from 1
        do (handler-case (return (apply #'machine-snapshot m args))
             (snapshot-blocked (e) (when (= tries 6) (error e))))))

(defparameter *ticking* "n=0; while :; do n=$((n+1)); echo $n > /tmp/next; mv /tmp/next /tmp/tick; sleep 0.01; done")
(defparameter *still-ticking* "a=$(cat /tmp/tick); for i in $(seq 500); do [ $(cat /tmp/tick) -gt $a ] && { echo ticking; exit; }; sleep 0.02; done; echo stuck")

(deftest test-snapshot-right-after-new "snapshot"
  (with-saved (s m () (machine-snapshot m))
    (check "the machine's memory" (= (snapshot-memory-bytes s) (* 128 1024 1024)))
    (check "most of it is left out" (< (area-bytes (snapshot-area s)) (* 32 1024 1024)))
    (with-restored-test-machine (m s)
      (check "the restored machine runs programs" (string= (output m "echo up") (nl "up"))))))

(deftest test-restored-machines-diverge "snapshot"
  (with-saved (s m () (output m "echo template > /tmp/state; cut -d. -f1 /proc/uptime > /tmp/up; dd if=/dev/urandom of=/tmp/random bs=16 count=1 2>/dev/null")
                      (prog1 (machine-snapshot m)
                        (output m "echo original > /tmp/state")
                        (check "the saved machine runs on" (string= (output m "cat /tmp/state") (nl "original")))))
    (let ((randoms (loop for who in '("a" "b")
                         collect (with-restored-test-machine (m s :env (list (format nil "WHO=~a" who)))
                                   (check (format nil "~a starts from the snapshot" who)
                                          (string= (output m "cat /tmp/state; echo $WHO > /tmp/state; cat /tmp/state") (nl "template" who)))
                                   (check "its clock goes on" (string= (output m "[ $(cut -d. -f1 /proc/uptime) -ge $(cat /tmp/up) ] && echo on") (nl "on")))
                                   (check "its date is the host's"
                                          (< (abs (- (parse-integer (output m "date +%s") :junk-allowed t) (floor (realtime-ns) 1000000000))) 3))
                                   (output m "od -An -tx1 -N16 /dev/urandom")))))
      (check "no two draw the same random numbers" (string/= (first randoms) (second randoms))))
    (let ((next (with-restored-test-machine (m s) (output m "echo again > /tmp/state") (machine-snapshot m))))
      (unwind-protect (with-restored-test-machine (m next)
                        (check "a restored machine's snapshot" (string= (output m "cat /tmp/state") (nl "again"))))
        (snapshot-close next)))))

(deftest test-snapshot-keeps-background-programs-and-ends-commands "snapshot"
  (with-saved (s m ()
                 (output m (format nil "setsid sh -c '~a' >/dev/null 2>&1 & while [ ! -s /tmp/tick ]; do sleep 0.01; done" *ticking*))
                 (let ((held (machine-command m "sh" "-c" "echo $$ > /tmp/held; exec sleep 600")))
                   (cmd-start held)
                   (output m "while [ ! -s /tmp/held ]; do sleep 0.01; done")
                   (prog1 (machine-snapshot m)
                     (check "the saved machine's Cmd runs on" (string= (output m "kill -0 $(cat /tmp/held) && echo alive") (nl "alive")))
                     (check "its other program too" (string= (output m *still-ticking*) (nl "ticking")))
                     (cmd-signal held 15)
                     (let ((e (failure (cmd-wait held)))) (check "and its Cmd controls it" (and (typep e 'exit-error) (= 15 (exit-error-signal e))))))))
    (with-restored-test-machine (m s)
      (check "the background program goes on" (string= (output m *still-ticking*) (nl "ticking")))
      (check "the Cmd's program has ended"
             (string= (output m "for i in $(seq 100); do kill -0 $(cat /tmp/held) 2>/dev/null || { echo ended; exit; }; sleep 0.05; done; echo alive")
                      (nl "ended"))))))

(deftest test-snapshot-after-the-guest-end-was-used "snapshot"
  (flet ((use (m what)
           (machine-copy-to m "/tmp" (tar-write (list (tar-file "copied" what #o644))))
           (with-machine-fs (fs m) (check (format nil "the file system from the host: ~a" what) (= (length what) (guest-stat-size (guest-fs-stat fs "tmp/copied")))))))
    (with-saved (s m () (use m "one")
                        (with-machine-fs (fs m) (guest-fs-stat fs "tmp") (prog1 (machine-snapshot m)
                                                                            (check "an open one is still good" (guest-fs-stat fs "tmp/copied")))))
      (with-restored-test-machine (m s)
        (check "what was copied is there" (string= (output m "cat /tmp/copied") "one"))
        (use m "three")))))

(deftest test-restored-machine-follows-its-own-network "snapshot"
  (flet ((answering (text) (make-network :allow '("192.0.2.1:7000") :connect (constantly (lambda (s) (write-line text s))))))
    (let ((fetch "nc 192.0.2.1 7000 < /dev/null 2>&1 || echo failed") (closed nil))
      (with-saved (s m (:network (answering "first")) (check "the saved machine's" (string= (output m fetch) (nl "first"))) (machine-snapshot m))
        (with-restored-test-machine (m s :network (answering "second"))
          (check "the restored one's own" (string= (output m fetch) (nl "second"))))
        (with-restored-test-machine (m s)
          (let ((start (now-seconds)))
            (check "without one nothing is reached" (search "failed" (output m fetch)))
            (check "which it hears at once" (< (- (now-seconds) start) 2)))
          (setf closed (machine-snapshot m))))
      (unwind-protect (with-restored-test-machine (m closed :network (answering "third"))
                        (check "and one restored from that one can have one" (string= (output m fetch) (nl "third"))))
        (snapshot-close closed)))))

(deftest test-restore-refuses-what-does-not-fit "snapshot"
  (with-saved (s m (:memory-bytes 134217000) (machine-snapshot m))
    (let ((image (temp-file "image" 4096)))
      (push image *temp-files*)
      (loop for (what part . args) in `(("another memory size" "bytes of memory" :memory-bytes ,(* 512 1024 1024))
                                        ("a network it had not" "without a network" :network t)
                                        ("an image it had not" "no image" :image ,image)
                                        ("a bad network" "pattern" :network ("*.")))
            do (let ((e (failure (machine-close (apply #'restore-test-machine s args)))))
                 (check what (and (typep e 'linux-error) (search part (princ-to-string e)))))))
    (check "the same size, not a multiple of a page" (with-restored-test-machine (m s :memory-bytes 134217000) (string= (output m "echo up") (nl "up"))))
    (let ((other (copy-structure s)))
      (setf (snapshot-kernel other) "another")
      (check "another kernel" (search "another kernel" (princ-to-string (failure (restore-test-machine other))))))
    (snapshot-close s)
    (snapshot-close s)
    (check "a closed snapshot" (search "closed" (princ-to-string (failure (restore-test-machine s)))))))

(deftest test-machine-that-cannot-be-started "snapshot"
  (with-saved (s m () (machine-snapshot m))
    (flet ((failing (fn) (sb-int:encapsulate 'start-machine 'test (lambda (f &rest args) (declare (ignore f args)) (error "no thread")))
             (unwind-protect (failure (funcall fn)) (sb-int:unencapsulate 'start-machine 'test))))
      (check "restoring fails" (search "no thread" (princ-to-string (failing (lambda () (restore-test-machine s))))))
      (check "booting fails" (search "no thread" (princ-to-string (failing #'boot-machine)))))
    (with-restored-test-machine (m s) (check "the next one starts" (string= (output m "echo up") (nl "up"))))))

(deftest test-snapshot-of-another-process "snapshot"
  (with-saved (s m () (machine-snapshot m))
    ;; What starting a saved core does; that a save that failed does not
    (check "a failed save leaves it alone" (progn (mapc #'funcall sb-ext:*save-hooks*) (area-usable-p (snapshot-area s))))
    (let ((*areas-process* *areas-process*))
      (forget-areas)
      (check "is refused" (search "another process" (princ-to-string (failure (restore-test-machine s)))))
      (snapshot-close s))
    (setf (area-freed (snapshot-area s)) nil)))

(deftest test-snapshot-of-an-image-machine "snapshot"
  (let ((path (sb-ext:posix-getenv "LINUX_TEST_IMAGE")))
    (if (not (and path (plusp (length path))))
        (progn (incf *skipped*) (format t "~&skip test-snapshot-of-an-image-machine: LINUX_TEST_IMAGE is unset~%"))
        (with-saved (s m (:image path) (output m "echo installed > /usr/share/marker") (machine-snapshot m))
          (with-restored-test-machine (m s :image (open-image-file path))
            (check "goes on over the same image"
                   (string= (exec-result-stdout (machine-exec m '("sh" "-c" "cat /usr/share/marker; id -un; . /etc/os-release; echo $ID; ls /usr/bin | md5sum | wc -l")))
                            (nl "installed" "user" "alpine" "1"))))
          (check "not without it" (search "has to be given" (princ-to-string (failure (restore-test-machine s)))))))))

(deftest test-snapshot-refuses-a-writable-disk "snapshot"
  (let ((path (sb-ext:posix-getenv "LINUX_TEST_IMAGE")) (disk (temp-file "disk" 4096)))
    (push disk *temp-files*)
    (when (and path (plusp (length path)))
      (with-test-machine (m :image (format nil "~a,~a:rw" path disk))
        (check "a writable disk" (search "writable disk" (princ-to-string (failure (machine-snapshot m)))))))))

(defun dir-with (name &rest files)
  "A new directory with files, names and texts in turn; its path."
  (let ((path (temp-dir name)))
    (loop for (file text) on files by #'cddr
          do (host-file path file text))
    path))

(deftest test-restored-machine-has-its-own-mounts "snapshot"
  (let* ((first (dir-with "first" "name" (nl "first"))) (second (dir-with "second" "name" (nl "second"))) (third (dir-with "third" "hello" (nl "hello")))
         (new "/new"))
    (with-test-host-dir (d1 first)
      (with-test-host-dir (d2 second)
        (with-test-host-dir (d3 third)
          (with-saved (s m (:mounts (list (make-mount :path "/work" :fs d1) (make-mount :path "/gone" :fs d1) (make-mount :path "/gone/deep" :fs d3)))
                         ;; A program that sits in the mount and holds a file of it open
                         (output m "cd /work && setsid sh -c 'exec 3<name; while :; do cat name > /dev/null; echo $? > /tmp/next; mv /tmp/next /tmp/held; sleep 0.05; done' >/dev/null 2>&1 & while [ ! -s /tmp/held ]; do sleep 0.01; done")
                         (check "a program that works in it" (string= (output m "cat /tmp/held") (nl "0")))
                         (prog1 (machine-snapshot m)
                           (check "the saved machine keeps its mounts" (string= (output m "cat /work/name /gone/name /gone/deep/hello") (nl "first" "first" "hello")))))
            (with-restored-test-machine (m s :mounts (list (make-mount :path "/work" :fs d2) (make-mount :path "/data" :fs d3 :read-only t)))
              (check "the restored machine's" (string= (output m "cat /work/name /data/hello") (nl "second" "hello")))
              (check "and no others" (string= (output m "echo written > /work/new; ls /gone | wc -l; grep -c ' 9p ' /proc/mounts") (nl "0" "2")))
              (check "the program that worked in the old one gets errors"
                     (string= (output m "for i in $(seq 200); do [ $(cat /tmp/held) = 0 ] || { echo errors; exit; }; sleep 0.05; done; echo none") (nl "errors")))
              (check "a write goes to its directory" (and (probe-file (concatenate 'string second new)) (not (probe-file (concatenate 'string first new)))))
              ;; A snapshot of this one names this one's mounts. The guest has undone one itself: that is no failure
              (output m "umount /data")
              (let ((next (machine-snapshot m)))
                (machine-close m)
                (unwind-protect
                     (with-restored-test-machine (m next)
                       (check "none are given: none are there" (string= (output m "grep -c ' 9p ' /proc/mounts; ls /work | wc -l") (nl "0" "0"))))
                  (snapshot-close next))))))))))

(deftest test-restored-machine-has-its-own-programs "snapshot"
  (let* ((started (sb-thread:make-semaphore))
         (saying (lambda (path text) (make-program :path path :run (lambda (p) (say p "~a~%" text) 0)))))
    (flet ((ls (m) (output m "ls /usr/lib/go-linux/hostprog /proc/sys/fs/binfmt_misc/go-linux 2>/dev/null; true")))
      (with-saved (s m (:programs (list (funcall saying "/usr/bin/kept" "old kept") (funcall saying "/usr/bin/dropped" "old dropped") (funcall saying "/usr/bin/replaced" "old replaced")
                                        (make-program :path "/usr/bin/waits" :run (lambda (p) (sb-thread:signal-semaphore started) (process-wait-gone p) 0))))
                     ;; The guest puts a file of its own where one program was, and one runs while the snapshot is taken
                     (output m (format nil "rm /usr/bin/replaced; printf '#!/bin/sh\\necho the guest own\\n' > /usr/bin/replaced; chmod 755 /usr/bin/replaced; (waits; echo waits=$? > /tmp/waits) >/dev/null 2>&1 &"))
                     (sb-thread:wait-on-semaphore started)
                     (prog1 (machine-snapshot m)
                       (check "the saved machine goes on with its own" (string= (output m "kept; dropped; ls /tmp/waits 2>/dev/null; true") (nl "old kept" "old dropped")))))
        (with-restored-test-machine (m s :programs (list (funcall saying "/usr/bin/kept" "new kept") (funcall saying "/usr/bin/added" "new added")) :max-host-programs 3)
          (check "the restored machine's"
                 (string= (output m "kept; added; replaced; dropped 2>/dev/null; echo dropped=$?; while [ ! -s /tmp/waits ]; do sleep 0.1; done; cat /tmp/waits")
                          (nl "new kept" "new added" "the guest own" "dropped=127" "waits=126"))))
        (with-restored-test-machine (m s)
          (check "restored without programs" (string= (output m "kept 2>/dev/null; echo $?; ls /usr/bin/kept /usr/bin/replaced 2>/dev/null; true") (nl "127" "/usr/bin/replaced")))
          (check "nor has it the guest's end" (string= (ls m) ""))
          ;; Which is put there again when it is needed
          (with-machine-fs (fs m) (check "until it is asked for" (guest-fs-stat fs "tmp/waits"))))))))

(deftest test-restore-over-what-the-guest-made-of-the-saved-mounts "snapshot"
  (let ((dir (dir-with "path" "name" (nl "text"))) (run (lambda (p) (say p "hosted~%") 0)))
    (with-test-host-dir (d dir)
      (flet ((mounts (&rest paths) (loop for path in paths collect (make-mount :path path :fs d))))
        ;; The first is where programs are looked for; the others have a mount of the guest's on top, and are gone
        (with-saved (s m (:mounts (mounts "/usr/local/bin" "/work" "/bound" "/undone" "/with space's"))
                       (output m "mount -t tmpfs none /work; mount --bind /bound /bound; umount /undone") (machine-snapshot m))
          (with-restored-test-machine (m s :mounts (mounts "/usr/local/bin" "/work" "/bound" "/undone" "/with space's"))
            (check "the same again" (string= (output m "cat /usr/local/bin/name /work/name /bound/name /undone/name \"/with space's/name\"; grep -c ' 9p ' /proc/mounts")
                                             (nl "text" "text" "text" "text" "text" "5"))))
          (with-restored-test-machine (m s)
            (check "none of them" (string= (output m "grep -c -e ' 9p ' -e ' /work ' /proc/mounts; true") (nl "0")))))
        ;; Where programs were: a pipe, and what a new mount hides
        (with-saved (s m (:programs (list (make-program :path "/usr/bin/pipe" :run run) (make-program :path "/opt/tools/hidden" :run run)))
                       (output m "rm /usr/bin/pipe; mkfifo /usr/bin/pipe") (machine-snapshot m))
          (let ((start (now-seconds)))
            (with-restored-test-machine (m s :mounts (mounts "/opt/tools"))
              (check "a pipe is not read" (< (- (now-seconds) start) 20))
              (check "and is left" (string= (output m "[ -p /usr/bin/pipe ] && echo pipe; umount /opt/tools; ls /opt/tools | wc -l") (nl "pipe" "0"))))))
        ;; A program in a directory of the host that both machines mount
        (with-saved (s m (:mounts (mounts "/work") :programs (list (make-program :path "/work/shared" :run run))) (output m "/work/shared") (machine-snapshot m))
          (check "its file is the host's" (probe-file (format nil "~a/shared" dir)))
          (with-restored-test-machine (m s :mounts (mounts "/work"))
            (check "from which it is taken away" (string= (output m "ls /work") (nl "name")))))))))

(deftest test-snapshot-while-a-mount-does-not-answer "snapshot"
  (let ((asked (sb-thread:make-semaphore)) (go (sb-thread:make-semaphore)))
    (with-test-host-dir (d (dir-with "slow" "name" (nl "text")))
      (with-test-machine (m :mounts (list (make-mount :path "/work" :fs d)))
        (sb-int:encapsulate 'p9-handle 'test (lambda (f &rest args) (sb-thread:signal-semaphore asked) (sb-thread:wait-on-semaphore go :timeout 20) (apply f args)))
        (unwind-protect
             (let ((c (machine-command m "cat" "/work/name")))
               (cmd-start c)
               (sb-thread:wait-on-semaphore asked)
               (let ((e (failure (machine-snapshot m)))) (check "the program that waits is named" (and (typep e 'snapshot-blocked) (string= "cat" (snapshot-blocked-task e) :end2 3)))))
          (sb-int:unencapsulate 'p9-handle 'test)
          (sb-thread:signal-semaphore go 100))
        (check "the machine runs on" (string= (output m "cat /work/name") (nl "text")))
        (snapshot-close (snapshot-in-the-end m))))))

(deftest test-restore-with-mounts-that-fail "snapshot"
  (let ((dir (dir-with "failing" "name" (nl "text"))))
    (with-test-host-dir (d dir)
      (with-saved (s m (:mounts (list (make-mount :path "/work" :fs d))) (output m "echo file > /tmp/file") (machine-snapshot m))
        (check "a bad one, before anything starts" (typep (failure (restore-test-machine s :mounts (list (make-mount :path "relative" :fs d)))) 'linux-error))
        (check "a bad program" (typep (failure (restore-test-machine s :programs (list (make-program :path "bin/tool" :run #'identity)))) 'linux-error))
        (let ((e (failure (restore-test-machine s :mounts (list (make-mount :path "/tmp/file" :fs d))))))
          (check "one the guest cannot make" (and (typep e 'linux-error) (search "mount /tmp/file" (princ-to-string e)))))
        (check "the machine is closed then" (null (running-kernels)))
        (with-restored-test-machine (m s :mounts (list (make-mount :path "/work" :fs d)))
          (check "the next is good" (string= (output m "cat /work/name /tmp/file") (nl "text" "file"))))))))

(deftest test-snapshot-of-a-stopped-machine "snapshot"
  (let ((m (boot-machine))) (output m "true") (machine-close m)
    (check "a closed one" (typep (failure (machine-snapshot m)) 'machine-stopped)))
  ;; It stops while the snapshot is waited for: by the kernel, held up by a program that does not come to rest
  (flet ((close-amid (m delay)
           "Ask for a snapshot, and close m delay seconds after the kernel was asked: the snapshot or the condition."
           (let* ((asked (sb-thread:make-semaphore))
                  (closer (spawn (lambda () (sb-thread:wait-on-semaphore asked) (when (plusp delay) (sleep delay)) (machine-close m)))))
             (sb-int:encapsulate 'raise-irqs 'test (lambda (f bits) (funcall f bits) (when (logtest bits (ash 1 +irq-snapshot+)) (sb-thread:signal-semaphore asked))))
             (unwind-protect (prog1 (handler-case (machine-snapshot m :timeout 20) (error (e) e))
                               (sb-thread:signal-semaphore asked) ; had it failed before it asked
                               (join closer))
               (sb-int:unencapsulate 'raise-irqs 'test)))))
    (let ((m (boot-machine)))
      (output m "setsid sh -c 'echo $$ > /tmp/stopped; kill -STOP $$' >/dev/null 2>&1 & sleep 0.2")
      (check "one closed meanwhile" (typep (close-amid m 0.2) 'machine-stopped)))
    (loop for delay in '(0 0 0.001 0.002 0.003 0.004 0.006 0.01)
          ;; Every other one with an image, which is read for the snapshot and closed with the machine
          for image = nil then (if image nil (sb-ext:posix-getenv "LINUX_TEST_IMAGE"))
          do (let ((m (apply #'boot-machine (and image (list :image image)))))
               (output m "true")
               (let ((r (close-amid m delay)))
                 (check (format nil "closed ~d ms into it: ~(~a~)" (* 1000 delay) (type-of r)) (typep r '(or snapshot machine-stopped)))
                 (when (snapshot-p r) (snapshot-close r)))))))

(deftest test-snapshot-blocked-by-a-stopped-program "snapshot"
  (with-saved (s m ()
                 (output m "setsid sh -c 'echo $$ > /tmp/stopped; kill -STOP $$' >/dev/null 2>&1 & sleep 0.2")
                 (let ((e (failure (machine-snapshot m))))
                   (check "says which" (and (typep e 'snapshot-blocked) (string= (snapshot-blocked-task e) "sh" :end1 2) (search "sh" (princ-to-string e)))))
                 (output m "kill -CONT $(cat /tmp/stopped); sleep 0.1")
                 (machine-snapshot m))
    (with-restored-test-machine (m s) (check "and can be saved later" (string= (output m "echo up") (nl "up"))))))

(deftest test-snapshots-of-a-busy-machine "snapshot"
  (let ((last nil) (lock (sb-thread:make-mutex)) (d (open-host-dir (temp-dir "busy"))))
    (with-test-machine (m :mounts (list (make-mount :path "/work" :fs d)))
      (output m "for job in 'while :; do :; done' 'while :; do seq 1 2000 | sort -rn | tail -n 1 > /tmp/piping && mv /tmp/piping /tmp/piped; done' 'n=0; while :; do n=$((n+1)); echo $n > /work/next && mv /work/next /work/count; done' 'while :; do sleep 0.01; done'; do
                   setsid sh -c \"$job\" >/dev/null 2>&1 & done; while [ ! -s /tmp/piped ] || [ ! -s /work/count ]; do sleep 0.01; done")
      (let* ((stop nil)
             (beside (spawn (lambda () (loop until stop always (string= (output m "seq 1 500 | wc -l") (nl "500"))))))
             (takers (loop repeat 3
                           collect (spawn (lambda ()
                                            (handler-case
                                                (loop repeat 3
                                                      do (let* ((s (snapshot-in-the-end m :timeout 60))
                                                                (before (sb-thread:with-mutex (lock) (shiftf last s))))
                                                           (when before (snapshot-close before)))
                                                      finally (return t))
                                              (error (e) e)))))))
        (check "three threads take three each" (equal (mapcar #'join takers) '(t t t)))
        (setf stop t)
        (check "programs ran beside them" (join beside)))
      (check "the one that writes the mount went on"
             (string= (output m "a=$(cat /work/count); for i in $(seq 1500); do [ $(cat /work/count) -gt $a ] && { echo running; exit; }; sleep 0.02; done; echo stuck") (nl "running")))
      (check "the machine went on" (string= (output m "rm /tmp/piped; for i in $(seq 1500); do [ -s /tmp/piped ] && { cat /tmp/piped; exit; }; sleep 0.02; done; echo stuck") (nl "1"))))
    (unwind-protect
         (with-restored-test-machine (m last)
           (check "and so does the restored one" (string= (output m "rm -f /tmp/piped; for i in $(seq 1500); do [ -s /tmp/piped ] && { cat /tmp/piped; exit; }; sleep 0.02; done; echo stuck") (nl "1"))))
      (snapshot-close last)
      (host-dir-close d))))

(deftest test-abandoned-snapshot-leaves-the-machine-usable "snapshot"
  (with-saved (s m ()
                 (output m "true")
                 (loop for wait in '(0 0 0 0.00005 0.0005 0.002 0.004 0.006 0.008)
                       do (let* ((e nil) (s (handler-case (machine-snapshot m :timeout wait) (error (c) (setf e c) nil))))
                            (check (format nil "a time-out of ~f ms" (* 1000 wait)) (or s (typep e 'deadline-exceeded)))
                            (when s (snapshot-close s))))
                 (check "left by a throw" (eq :left (catch 'out (sb-int:encapsulate 'raise-irqs 'test (lambda (f bits)
                                                                                             (funcall f bits)
                                                                                             (when (logtest bits (ash 1 +irq-snapshot+)) (throw 'out :left))))
                                                      (unwind-protect (machine-snapshot m) (sb-int:unencapsulate 'raise-irqs 'test)))))
                 (check "nothing is asked for any more" (null (ks-snapshot-request (machine-state m))))
                 (let ((e (progn (sb-int:encapsulate 'map-area 'test (lambda (f bytes) (declare (ignore f bytes)) (error "no memory")))
                                 (unwind-protect (failure (machine-snapshot m)) (sb-int:unencapsulate 'map-area 'test)))))
                   (check "no memory for it" (and (typep e 'linux-error) (search "no memory" (princ-to-string e)))))
                 (snapshot-in-the-end m))
    (with-restored-test-machine (m s) (check "the next is good" (string= (output m "echo up") (nl "up"))))))

(defun octets-of-file (path &optional (start 0) end)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (- (or end (file-length in)) start) :element-type '(unsigned-byte 8))))
      (file-position in start)
      (read-sequence v in)
      v)))

(defun file-of-octets (path &rest parts)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (dolist (part parts path) (write-sequence (if (stringp part) (utf8 part) part) out))))

(defun lisp-restoring (path forms)
  "What forms, a string, print in another Lisp process, where s is the snapshot in the file path."
  (let ((script (format nil "~a/restoring.lisp" (temp-dir "script"))))
    (with-open-file (out script :direction :output)
      (format out "(load ~s) (in-package :cl-linux) (with-snapshot-file (s ~s) ~a) (finish-output) (sb-ext:exit :abort t)"
              (namestring (merge-pathnames "scripts/load.lisp" (uiop:getcwd))) path forms))
    (with-output-to-string (out)
      (sb-ext:run-program sb-ext:*runtime-pathname* (list "--core" (namestring sb-ext:*core-pathname*) "--noinform" "--no-userinit" "--non-interactive" "--load" script)
                          :output out :error out))))

(deftest test-guest-reads-an-image "erofs"
  ;; go-linux's erofs_test.go: want has a line for each file, what the guest's tools say of it
  (let* ((path (format nil "~a/image.erofs" (temp-dir "erofs"))) (mtime 1700000000) (want nil) (size nil)
         (root (make-node :mode #o40755 :mtime mtime :entries (make-hash-table :test 'equal))))
    (labels ((octets-with (n) (let ((v (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n v) (setf (aref v i) (ldb (byte 8 0) (+ (* i 7) n))))))
             (md5 (octets) (hex-digest (sb-md5:md5sum-sequence octets)))
             (dir (parts)
               (let ((d root))
                 (dolist (part parts d)
                   (setf d (car (or (gethash part (nd-entries d))
                                    (setf (gethash part (nd-entries d)) (list (make-node :mode #o40755 :mtime mtime :entries (make-hash-table :test 'equal))))))))))
             (put (path n fmt &rest args)
               (let ((parts (member-parts path)))
                 (setf (nd-mtime n) mtime (gethash (first (last parts)) (nd-entries (dir (butlast parts)))) (list n))
                 (push (format nil "~a ~?" (from-utf8 (to-latin-1 path)) fmt args) want)
                 n)))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
        (with-erofs-writer (w out (temp-dir "rests"))
          (flet ((file (path content &key (mode #o644) (uid 0) (gid 0) xattrs)
                   (let ((octets (if (stringp content) (to-latin-1 content) content)))
                     (put path (store-content w (make-node :mode (logior #o100000 mode) :uid uid :gid gid :xattrs (kept-xattrs xattrs)) (octets-source octets) (length octets))
                          "~(~x~) ~d:~d ~d ~a" (logior #o100000 mode) uid gid (length octets) (md5 octets)))))
            (dolist (n '(0 1 4031 4032 4033 4095 4096 4097 8192 100000 1048576)) (file (format nil "/sizes/~d" n) (octets-with n)))
            (dolist (n '(0 100 3900 3990 4000 4032 8086 8096))
              (file (format nil "/attributes/~d" n) (octets-with n)
                    :xattrs (list (cons "user.note" (utf8 "a note")) (cons "security.capability" (coerce '(1 0 0 2 0 32 0 0 0 0 0 0 0 0 0 0 0 0 0 0) 'octets)) (cons "other.dropped" (utf8 "x")))))
            (file "/modes/setuid" "x" :mode #o4755 :uid 1000 :gid 100)
            (file "/modes/private" "secret" :mode #o600 :uid 70000 :gid 80000)
            (setf (nd-mode (dir '("modes" "sticky"))) #o41777)
            (dotimes (i 400) (file (format nil "/many/~3,'0d-~a" i (make-string 40 :initial-element #\n)) (format nil "file ~d" i)))
            (dolist (name (list "!bang" "-dash" ".hidden" "..dots" "slashless" "~tilde" "UPPER" "lower" (from-latin-1 (utf8 (coerce '(#\名 #\前) 'string)))))
              (file (format nil "/names/~a" name) name))
            (let ((twice (file "/links/first" "shared")))
              (setf (gethash "second" (nd-entries (dir '("links" "elsewhere")))) (list twice))
              (push (format nil "/links/elsewhere/second ~(~x~) 0:0 6 ~a" #o100644 (md5 (utf8 "shared"))) want))
            (loop for (name target) in `(("short" "../sizes/1") ("dangling" "/nowhere") ("long" ,(format nil "~{~a~}end" (loop repeat 2040 collect "d/"))))
                  do (put (format nil "/symlinks/~a" name) (make-node :mode #o120777 :target target) "a1ff 0:0 ~d ~a" (length target) (md5 (utf8 target))))
            (put "/special/null" (make-node :mode #o20666 :major 1 :minor 3) "21b6 0:0 0 1,3")
            (put "/special/disk" (make-node :mode #o60660 :gid 6 :major 259 :minor 70000) "61b0 0:6 0 103,11170")
            (put "/special/fifo" (make-node :mode #o10644) "11a4 0:0 0 fifo")
            (put "/special/socket" (make-node :mode #o140755) "c1ed 0:0 0 socket")
            (dir '("empty"))
            (file "/a/b/c/d/e/f/deep" "deep")
            (setf size (finish-erofs w root :label "test-image" :uuid (octets-with 16))))))
      (check "the image's size" (= size (sb-posix:stat-size (sb-posix:stat path))))
      (with-test-machine (m :image path :user "root")
        (let* ((lines (uiop:split-string (string-right-trim '(#\Newline) (output m "mkdir /image && mount -t erofs -o ro /dev/wda /image && cd /image || exit 1
find . -mindepth 1 | while IFS= read -r f; do
	p=${f#.}
	if [ -L \"$f\" ]; then echo \"$p $(stat -c '%f %u:%g %s' \"$f\") $(readlink -n \"$f\" | md5sum | cut -d' ' -f1)\"
	elif [ -f \"$f\" ]; then echo \"$p $(stat -c '%f %u:%g %s' \"$f\") $(md5sum < \"$f\" | cut -d' ' -f1)\"
	elif [ -c \"$f\" ] || [ -b \"$f\" ]; then echo \"$p $(stat -c '%f %u:%g %s %t,%T' \"$f\")\"
	elif [ -p \"$f\" ]; then echo \"$p $(stat -c '%f %u:%g %s' \"$f\") fifo\"
	elif [ -S \"$f\" ]; then echo \"$p $(stat -c '%f %u:%g %s' \"$f\") socket\"
	fi
done
echo summary: $(stat -c '%h' . many links/first links/elsewhere/second empty) $(stat -c '%Y' sizes/1) $(stat -c '%f' modes/sticky) $(ls -a many | wc -l) $(cat links/elsewhere/second) $(ls empty | wc -l) $(cat a/b/c/d/e/f/deep) $(cd a/b/c/d/e/f/.. && pwd)"))
                                          :separator '(#\Newline)))
               (summary (first (last lines))) (got (butlast lines)))
          (check "what the guest makes of the image" (null (set-exclusive-or got want :test #'string=)))
          (check "counts of links, a time, a mode, names" (string= summary "summary: 12 2 2 2 2 1700000000 43ff 402 shared 0 deep /image/a/b/c/d/e"))
          (dolist (n '(0 3990 8096))
            (let ((e (first (tar-read (machine-copy-from m (format nil "/image/attributes/~d" n))))))
              (check (format nil "extended attributes beside ~d octets" n)
                     (equalp (sort (te-xattrs e) #'string< :key #'car)
                             (list (cons "security.capability" (coerce '(1 0 0 2 0 32 0 0 0 0 0 0 0 0 0 0 0 0 0 0) 'octets)) (cons "user.note" (utf8 "a note")))))))
          (check "nothing is said against it" (string= (output m "dmesg | grep -i 'erofs.*\\(err\\|corrupt\\|bogus\\)' || echo quiet") (nl "quiet"))))))))

;;; ---- container.lisp: machines on containers' images (go-linux's oci/machine_test.go and image_test.go) ----

(defvar *busybox* nil)
(defun busybox ()
  "The kernel's own BusyBox, which needs no other file."
  (or *busybox*
      (setf *busybox* (with-test-machine (m) (te-content (first (tar-read (machine-copy-from m "/run/kw-lower/bin/busybox"))))))))

(defun tools ()
  (list* (tar-dir "bin/" #o755) (tar-file "bin/busybox" (busybox) #o755)
         (loop for name in '("sh" "cat" "ls" "id" "env" "pwd" "echo" "stat" "readlink" "sleep" "true" "touch" "nc" "tr" "stty" "nslookup" "hostname"
                             "mkdir" "rm" "wget" "sort")
               collect (tar-symlink (format nil "bin/~a" name) "busybox"))))

(defun owned (e uid gid) (setf (te-uid e) uid (te-gid e) gid) e)
(defun xattrs (e &rest names-and-values) (setf (te-xattrs e) (loop for (n v) on names-and-values by #'cddr collect (cons n (if (stringp v) (utf8 v) v)))) e)

(defun image-of (config &rest layers)
  "The path of a new container's image of layers, lists of tar entries."
  (let ((path (format nil "~a/image" (temp-dir "container"))) (n (length *temp-dirs*)))
    (write-image-file path config (map 'octets (lambda (i) (ldb (byte 8 (* 8 (mod i 4))) n)) (loop for i below 16 collect i))
                      (lambda (lay) (dolist (l layers) (funcall lay (octets-source (tar-write l))))))
    path))

(defvar *test-image* nil)
(defun test-image ()
  (or *test-image*
      (setf *test-image*
            (image-of (make-image-config :user "app" :env '("GREETING=hello" "PATH=/bin" "SHARED=image") :entrypoint '("/bin/sh" "-c")
                                         :cmd '("echo default arguments") :directory "/work/made")
                      (append (tools)
                              (list (tar-dir "etc/" #o755)
                                    (tar-file "etc/passwd" (nl "root:x:0:0:root:/root:/bin/sh" "app:x:1000:1000:app:/home/app:/bin/sh"
                                                               "4242:x:7:7:named like a number:/:/bin/sh") #o644)
                                    (tar-file "etc/group" (nl "root:x:0:" "app:x:1000:" "extra:x:2000:app,other" "staff:x:50:") #o644)
                                    (owned (tar-dir "home/app/" #o750) 1000 1000)
                                    (tar-file "data/keep" (nl "from the first layer") #o644) (tar-file "data/replaced" (nl "old") #o644)
                                    (tar-file "data/removed" (nl "gone") #o644) (tar-file "data/dir/inside" (nl "x") #o644)
                                    (tar-file "emptied/old1" (nl "x") #o644) (tar-file "emptied/sub/old2" (nl "x") #o644)
                                    (tar-symlink "link" "data") (tar-hardlink "data/second-name" "data/keep")
                                    (tar-file "secret" (nl "for root") #o600)))
                      (list (tar-file "data/replaced" (nl "new") #o644) (tar-file "data/.wh.removed" "" #o644)
                            (tar-file "link/added-through-link" (nl "y") #o644)
                            (tar-dir "emptied/" #o755) (tar-file "emptied/new" (nl "z") #o644) (tar-file "emptied/.wh..wh..opq" "" #o644)
                            (tar-file "data/dir/inside/deeper" (nl "now a directory") #o644))))))

(defun small-image (&rest entries) (image-of (make-image-config :env '("PATH=/bin")) (append (tools) entries)))

(defun check-says (what m script want)
  (check what (string= (sh m script) want)))

(deftest test-machine-runs-an-images-programs "container"
  (let ((config (image-file-config (test-image))))
    (check "what the image says"
           (equal (list (image-config-entrypoint config) (image-config-cmd config) (image-config-user config) (image-config-directory config) (image-config-stop-signal config))
                  '(("/bin/sh" "-c") ("echo default arguments") "app" "/work/made" nil))))
  (with-test-machine (m :image (test-image))
    (check-says "the image's user, groups, home, directory, made for it, and environment" m
                "echo \"$(id -u):$(id -g) $(id -G) $HOME $(pwd) $GREETING $PATH\"; stat -c '%U %a' ."
                (nl "1000:1000 1000 2000 /home/app /work/made hello /bin" "app 755"))
    (check-says "the files of its layers, laid over each other" m
                "cd /; cat data/keep data/replaced data/second-name data/added-through-link data/dir/inside/deeper
ls data emptied; readlink link; stat -c %h data/keep; cat secret 2>&1 || true"
                (nl "from the first layer" "new" "from the first layer" "y" "now a directory" "data:" "added-through-link" "dir" "keep" "replaced" "second-name" ""
                    "emptied:" "new" "data" "2" "cat: can't open 'secret': Permission denied"))
    (check-says "proc, sys, dev and tmp" m "cat /proc/self/comm; ls -d /sys/kernel /dev/null /tmp; stat -c %a /tmp; echo out > /dev/null"
                (nl "cat" "/dev/null" "/sys/kernel" "/tmp" "1777"))
    (check "its own program" (string= (run-to-string (machine-entrypoint m)) (nl "default arguments")))
    (check "with other arguments" (string= (run-to-string (machine-entrypoint m "echo given $0 $SHARED")) (nl "given /bin/sh image")))
    (check "machine-run" (string= (machine-run m '("cat") :input "through" :output :string) "through"))
    (let ((c (machine-command m "sh" "-c" "[ -t 0 ] && [ -t 1 ] && echo \"$(stty size) $TERM\"")))
      (setf (cmd-terminal c) (make-terminal :rows 40 :cols 132))
      (check "a terminal" (string= (run-to-string c) (format nil "40 132 xterm-256color~c~%" #\Return)))
      (setf c (machine-command m "sh" "-c" "echo \"$TERM\"") (cmd-terminal c) (make-terminal :term "vt100"))
      (check "of a kind" (string= (run-to-string c) (format nil "vt100~c~%" #\Return)))
      (setf c (machine-command m "sh" "-c" "echo \"$TERM\"") (cmd-terminal c) (make-terminal :term "vt100") (cmd-env c) '("TERM=mine"))
      (check "or of the Cmd's" (string= (run-to-string c) (format nil "mine~c~%" #\Return))))))

(deftest test-policy-and-command-override-an-images-configuration "container"
  (with-test-machine (m :image (test-image) :env '("SHARED=policy" "ADDED=by the policy") :work-dir "/data" :user "root")
    (let ((show "echo \"$(id -u):$(id -g) $(id -G) $(pwd) $SHARED $ADDED $GREETING $HOME\""))
      (check-says "under the policy" m show (nl "0:0 0 /data policy by the policy hello /root"))
      (loop for (user want) in '(("app" "1000:1000 1000 2000 / command by the policy hello /home/app") ("app:staff" "1000:50 50 / command by the policy hello /home/app")
                                 ("1000:2000" "1000:2000 2000 / command by the policy hello /home/app") ("4242" "7:7 7 / command by the policy hello /")
                                 ("12345" "12345:0 0 / command by the policy hello /") ("12345:extra" "12345:2000 2000 / command by the policy hello /"))
            do (let ((c (machine-command m "sh" "-c" show)))
                 (setf (cmd-user c) user (cmd-dir c) "/" (cmd-env c) '("SHARED=command"))
                 (check (format nil "as ~a" user) (string= (run-to-string c) (nl want))))))
    (loop for (what user args code says) in '(("a user the image does not have" "nobody" ("id") 126 "the image has no user nobody")
                                              ("a group the image does not have" "app:nogroup" ("id") 126 "the image has no group nogroup")
                                              ("a program the image does not have" nil ("no-such-program") 127 "no-such-program: no such file or directory")
                                              ("a file that is no program" nil ("/etc/passwd") 126 "/etc/passwd: permission denied"))
          do (let ((c (apply #'machine-command m args)) (err (make-obuf)))
               (setf (cmd-user c) user (cmd-stderr c) (obuf-sink err))
               (let ((e (failure (cmd-run c)))) (check what (and (typep e 'exit-error) (= code (exit-error-code e)) (search says (obuf-string err)))))))
    (check "a NUL in an argument" (error-is (failure (machine-exec m (list "echo" (format nil "a~cb" (code-char 0))))) :einval))
    (let ((e (failure (machine-exec m (list "echo" (make-string 70000 :initial-element #\a))))))
      (check "arguments too long" (and (error-is e :e2big) (search "cannot run \"echo\"" (princ-to-string e)))))))

(deftest test-machines-of-one-image-keep-their-own-changes "container"
  (with-test-machine (m :image (open-image-file (test-image)) :user "root" :work-dir "/")
    (check-says "the machine that changes its files" m "echo changed > data/keep && rm data/replaced && mkdir made && echo x > made/file; cat data/keep; ls data made"
                (nl "changed" "data:" "added-through-link" "dir" "keep" "second-name" "" "made:" "file")))
  (with-test-machine (m :image (test-image) :user "root" :work-dir "/")
    (check-says "another machine of the image" m "cat data/keep data/replaced; ls -d made 2>&1 || true"
                (nl "from the first layer" "new" "ls: made: No such file or directory"))))

(deftest test-image-without-shell-or-users "container"
  (with-test-machine (m :image (image-of (make-image-config :entrypoint '("/busybox" "echo") :cmd '("from" "the" "image") :user "1234:5678")
                                         (list (tar-file "busybox" (busybox) #o755))))
    (check "the image's program" (string= (run-to-string (machine-entrypoint m)) (nl "from the image")))
    (check "a program of the image"
           (string= (exec-result-stdout (machine-exec m '("/busybox" "sh" "-c" "/busybox id -u; /busybox id -g; echo \"$HOME $PATH\"; /busybox pwd")))
                    (nl "1234" "5678" "/ /usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin" "/"))))
  (with-test-machine (m :image (small-image))
    (check "an image that names no program" (search "names no program" (princ-to-string (failure (machine-entrypoint m)))))
    (check "but with arguments there is one" (string= (run-to-string (machine-entrypoint m "echo" "x")) (nl "x"))))
  (with-test-machine (m)
    (check "a machine without an image" (search "no container's image" (princ-to-string (failure (machine-entrypoint m "true")))))))

(deftest test-images-processes-are-its-own "container"
  (with-test-machine (m :image (test-image) :user "root")
    (let* ((got (sh m "sleep 100 & i=0; until [ \"$(cat /proc/$!/comm)\" = sleep ]; do i=$((i+1)); [ $i -lt 5000 ] || exit 3; done
for p in /proc/[0-9]*; do cat $p/comm; done | sort | tr '\\n' ' '; kill %1
echo; kill -9 -1 2>/dev/null; echo survived"))
           (lines (uiop:split-string got :separator '(#\Newline))) (names (remove "" (uiop:split-string (first lines)) :test #'string=)))
      (check "an image's program sees the image's processes" (and (subsetp names '("init" "sh" "sleep" "cat" "sort" "tr") :test #'string=) (subsetp '("init" "sleep") names :test #'string=)))
      (check "and signals no others" (equal (rest lines) '("survived" ""))))
    (check-says "after that" m "echo still running programs" (nl "still running programs"))
    (check "a program cut short" (typep (failure (machine-exec m '("sh" "-c" "sleep 1000") :timeout 0.5)) 'deadline-exceeded))
    (dolist (sig '(15 10 12 1 9))
      (check (format nil "a program that ended by ~a" (signal-string sig))
             (= sig (exec-result-signal (machine-exec m (list "sh" "-c" (format nil "kill -~d $$" sig)))))))
    (sh m "(sleep 0.2 &) ; true")
    (sleep 1)
    (check "no ended processes stay" (not (search "sleep" (sh m "for p in /proc/[0-9]*; do cat $p/comm; done"))))))

(deftest test-images-program-is-killed-and-signalled "container"
  (with-test-machine (m :image (test-image) :user "root")
    (let ((c (machine-command m "sh" "-c" "trap \"\" HUP TERM INT; echo $$ > /tmp/stubborn; echo started; while :; do sleep 1; done")) (out (make-obuf)))
      (setf (cmd-stdout c) (obuf-sink out))
      (cmd-start c)
      (check "a program starts" (wait-until (lambda () (string= (obuf-string out) (nl "started")))))
      (cmd-signal c +sigterm+)
      (check-says "a signal it ignores" m "sleep 0.3; kill -0 $(cat /tmp/stubborn) && echo runs" (nl "runs"))
      (cmd-signal c +sigkill+)
      (check "it is killed" (let ((e (failure (cmd-wait c :timeout 30)))) (and (typep e 'exit-error) (= +sigkill+ (exit-error-signal e)))))
      (check "in the image too" (wait-until (lambda () (string= "" (sh m "kill -0 $(cat /tmp/stubborn) 2>/dev/null && echo runs; true"))))))
    (check "a signal it handles" (result-is (machine-exec m '("sh" "-c" "trap 'echo asked to end; exit 3' TERM; kill -TERM $$; sleep 5")) (nl "asked to end") "" 3))))

(deftest test-images-files-keep-their-attributes "container"
  ;; CAP_NET_BIND_SERVICE, permitted and effective, in the kernel's form (vfs_cap_data, version 2)
  (let ((capability (coerce '(1 0 0 2 0 4 0 0 0 0 0 0 0 0 0 0 0 0 0 0) 'octets)))
    (with-test-machine (m :image (small-image (xattrs (tar-file "noted" "x" #o644) "user.note" "kept" "other.space" "x") (xattrs (tar-dir "labelled/" #o755) "trusted.label" "a directory's")
                                              (xattrs (tar-file "caps/busybox" (busybox) #o755) "security.capability" capability)) :user "1000")
      (flet ((attributes (name) (te-xattrs (first (tar-read (machine-copy-from m name))))))
        (check "attributes" (equalp (list (attributes "/noted") (attributes "/labelled") (attributes "/caps/busybox"))
                                    (list (list (cons "user.note" (utf8 "kept"))) (list (cons "trusted.label" (utf8 "a directory's"))) (list (cons "security.capability" capability)))))
        (check "a capability of a file" (not (search "denied" (sh m "/bin/busybox timeout 1 /caps/busybox nc -l -p 80 2>&1; true"))))
        (check "and without it" (search "denied" (sh m "/bin/busybox timeout 1 /bin/busybox nc -l -p 80 2>&1; true")))
        (machine-copy-to m "/tmp/in" (tar-write (list (xattrs (tar-file "copied" "y" #o644) "trusted.origin" "the host"))))
        (check "attributes of a file copied in" (equalp (attributes "/tmp/in/copied") (list (cons "trusted.origin" (utf8 "the host")))))))))

(deftest test-image-without-a-network-finds-its-own-name-and-no-other "container"
  (with-test-machine (m :image (test-image) :network nil)
    (let ((t0 (get-internal-real-time)))
      (check-says "names without a network" m
                  "name=$(hostname); [ \"$name\" = \"$(cat /etc/hostname)\" ] && while read address known; do [ \"$known\" != \"$name\" ] || echo \"own name at $address\"; done < /etc/hosts
nslookup nowhere.test > /dev/null 2>&1 || echo \"no such name\""
                  (nl "own name at 127.0.0.1" "no such name"))
      (check "at once" (< (- (get-internal-real-time) t0) (* 5 internal-time-units-per-second))))))

(deftest test-image-with-mounts-programs-and-network "container"
  (let ((host (temp-dir "shared")))
    (host-file host "from-host" (nl "the host's file"))
    (with-loopback-server (port (lambda (s) (read-request s) (respond s (utf8 (nl "over the network")))))
     (let ((*resolve-host* *example*))
      (with-test-host-dir (shared host)
        (with-test-machine (m :image (test-image) :mounts (list (make-mount :path "/data/shared" :fs shared) (make-mount :path "/made/for/it" :fs shared :read-only t))
                              :programs (list (make-program :path "/bin/hosted"
                                                            :run (lambda (p)
                                                                   (let ((f (process-open p "/data/keep")))
                                                                     (guest-file-write (process-stdout p) (guest-file-read-all f))
                                                                     (guest-file-close f))
                                                                   (say p "uid ~d in ~a~%" (process-uid p) (process-dir p))
                                                                   0)))
                              :network (make-network :allow '("www.example.com") :connect (lambda (d) (declare (ignore d)) (format nil "127.0.0.1:~d" port))))
          (check-says "a mount, a host program and the network" m
                      "cat /data/shared/from-host && echo \"from the image\" > /data/shared/from-guest
hosted
wget -T 20 -qO- http://www.example.com/
[ -s /etc/resolv.conf ] && echo name servers; echo x 2>/dev/null > /made/for/it/y || cat /made/for/it/from-host"
                      (nl "the host's file" "from the first layer" "uid 1000 in /work/made" "over the network" "name servers" "the host's file"))
          (check "the file written to the mount" (string= (host-content (format nil "~a/from-guest" host)) (nl "from the image")))))))))

(deftest test-publish-reaches-a-server-of-an-image "container"
  (with-test-machine (m :image (test-image))
    (let ((server (machine-entrypoint m "exec nc -lk -p 8080 -e sh -c 'read line; echo \"$(id -un) heard: $line\"'")))
      (cmd-start server)
      (machine-wait-for m "tcp" "127.0.0.1:8080" :timeout 60)
      (with-published-port (p m "tcp" "127.0.0.1:0" "127.0.0.1:8080")
        (check "the image's server" (equal (host-ask (published-port-port p) "over the published address") (nl "app heard: over the published address"))))
      (cmd-signal server +sigkill+))))

(deftest test-copy-in-an-image "container"
  (with-test-machine (m :image (test-image))
    (machine-copy-to m "/opt/made/here" (tar-write (list (tar-dir "conf/" #o750) (owned (tar-file "conf/app.ini" (nl "key = value") #o640) 1000 1000)
                                                         (tar-file "conf/run.sh" (nl "#!/bin/sh" "echo ran") #o4755) (tar-symlink "conf/current" "app.ini")
                                                         (tar-file "../../outside" (nl "stays inside") #o644))))
    (check "files copied in"
           (string= (output m "cd /opt/made/here && stat -c '%n %a %u:%g %h' conf conf/app.ini conf/run.sh outside
readlink conf/current; cat conf/current outside; conf/run.sh; [ -e /outside ] || echo absent")
                    (nl "conf 750 0:0 2" "conf/app.ini 640 1000:1000 1" "conf/run.sh 4755 0:0 1" "outside 644 0:0 1" "app.ini" "key = value" "stays inside" "ran" "absent")))
    (check "and out" (equal (mapcar #'te-name (tar-read (machine-copy-from m "/data/dir"))) '("dir/" "dir/inside/" "dir/inside/deeper")))))

(deftest test-fs-of-an-image "container"
  (with-test-machine (m :image (test-image))
    (with-fs (fs m)
      (with-test-machine (other :mounts (list (make-mount :path "/mnt" :fs (guest-fs-sub fs "data"))))
        (check "another machine reads and writes it" (string= (output other "cat /mnt/keep; echo more >> /mnt/keep; echo new > /mnt/new") (nl "from the first layer")))
        (check-says "and it is there" m "cat /data/keep /data/new" (nl "from the first layer" "more" "new"))
        (fs-remove fs "data/new")
        (fs-write-file fs "data/keep" (utf8 (nl "from the first layer")) #o644))
      (check "a file" (string= (from-utf8 (fs-open-file fs "data/keep")) (nl "from the first layer")))
      (fs-write-file fs "data/written" (utf8 "w") #o644)
      (check-says "written" m "cat /data/written; ls -a / | tr '\\n' ' '" (format nil "w. .. bin data dev emptied etc home link proc secret sys tmp work "))
      (let ((p (guest-fs-process fs)) (open '()))
        (unwind-protect
             (check "5000 open files" (progn (dotimes (i 5000 t) (push (process-open p "/etc/passwd") open))))
          (dolist (f open) (guest-file-close f)))))))

(deftest test-image-whose-links-lead-out "container"
  ;; The kernel's own file system has these paths too, and must not be changed through them
  (let ((host (temp-dir "links")) (run (lambda (p) (say p "hosted~%") 0)))
    (host-file host "from-host" (nl "the host's file"))
    (with-test-host-dir (shared host)
      (with-test-machine (m :image (small-image (tar-symlink "data" "/etc") (tar-dir "run/" #o755) (tar-symlink "var/run" "/run") (tar-symlink "sys" "/usr") (tar-symlink "tmp" "/var/tmp")
                                                (tar-dir "usr/etc/" #o755) (tar-file "usr/etc/passwd" (nl "root:x:0:0:root:/r:/bin/sh" "me:x:5:5::/m:/bin/sh") #o644) (tar-symlink "etc" "usr/etc")
                                                (tar-symlink "usr/etc/hostname" "/etc/passwd") (tar-symlink "usr/etc/resolv.conf" "../run/nowhere/resolv.conf")
                                                (tar-symlink "up" "../../../etc/./") (tar-symlink "bin/taken" "/bin/busybox"))
                            :mounts (list (make-mount :path "/var/run/shared" :fs shared))
                            :programs (list (make-program :path "/data/evil" :run run) (make-program :path "/up/upper" :run run) (make-program :path "/bin/taken" :run run)))
        (check-says "programs and mounts are where the image's links lead" m
                    "/usr/etc/evil; /etc/upper; taken; cat /run/shared/from-host; id -u me; echo still busybox | cat; stat -c %a /var/tmp; ls -d /sys/kernel; readlink /sys || echo no link"
                    (nl "hosted" "hosted" "hosted" "the host's file" "5" "still busybox" "1777" "/sys/kernel" "no link"))
        (check "the machine's files are its own" (string= (sh m "[ \"$(cat /etc/hostname)\" = \"$(hostname)\" ] && [ ! -L /etc/hostname ] && echo yes") (nl "yes")))
        (check "the kernel's own files are as they were"
               (null (failure (run-system m '("sh" "-c" "[ ! -e /etc/evil ] && [ ! -e /etc/upper ] && [ ! -e /run/shared ] && grep -q root: /etc/passwd"))))))
      ;; What the guest end's init opens in /etc has to be the image's too
      (dolist (to '("/usr/lib/go-linux" "dev" "/proc/x" "/sys/kernel" "/"))
        (with-test-machine (m :image (small-image (tar-symlink "etc" to)) :network nil)
          (check-says (format nil "/etc is a link to ~a" to) m "cat /etc/resolv.conf | sort | head -c 1 | cat > /dev/null; ls /etc/hostname /etc/hosts /etc/resolv.conf; nslookup nowhere.test > /dev/null 2>&1 || echo no such name"
                      (nl "/etc/hostname" "/etc/hosts" "/etc/resolv.conf" "no such name"))
          (check "and nothing of it is elsewhere" (null (failure (run-system m '("sh" "-c" "for f in resolv.conf hosts hostname; do [ ! -e /usr/lib/go-linux/$f ] && [ ! -e /dev/$f ] || exit 1; done")))))))
      (let ((image (small-image (tar-symlink "data" "/dev"))))
        (check "a program at a link to the devices"
               (search "leads to /dev" (princ-to-string (failure (with-test-machine (m :image image :programs (list (make-program :path "/data/null" :run run))))))))
        (check "a mount there" (search "leads to /dev" (princ-to-string (failure (with-test-machine (m :image image :mounts (list (make-mount :path "/data/m" :fs shared)))))))))
      (with-test-machine (m :image (small-image (owned (tar-dir "./" #o750) 0 5) (make-tar-entry :name "etc/resolv.conf" :typeflag #\6 :mode #o644) (make-tar-entry :name "etc/hostname" :typeflag #\3 :mode #o644 :devmajor 1 :devminor 3)
                                                (tar-file "etc/hosts" "1.2.3.4 one" #o644))
                            :programs (list (make-program :path (format nil "/bin/q~%") :run run) (make-program :path "/top" :run run)))
        (check-says "files that are none are replaced, hosts is added to, and the root's mode kept" m
                    "[ -f /etc/hostname ] && [ ! -p /etc/resolv.conf ] && echo files; { read a; read b; echo \"$a\"; } < /etc/hosts; stat -c '%a %g' /; q='/bin/q
'; [ -x \"$q\" ] && [ ! -e /bin/q ] && echo named; /top"
                    (nl "files" "1.2.3.4 one" "750 5" "named" "hosted")))
      (let ((why (princ-to-string (failure (with-test-machine (m :image (small-image (tar-symlink "a" "b") (tar-symlink "b" "a")) :mounts (list (make-mount :path "/a/x" :fs shared))))))))
        (check "a mount through a loop" (search "too many levels" why)))
      (let ((why (princ-to-string (failure (with-test-machine (m :image (small-image (tar-symlink "a" "/")) :mounts (list (make-mount :path "/a" :fs shared))))))))
        (check "a mount over the root" (search "cannot replace the root" why))))))

(defun health-image (&rest test) (image-of (make-image-config :env '("PATH=/bin") :health-test test) (tools)))
(defun killed-p (c) (let ((e (failure (cmd-wait c :timeout 60)))) (and (typep e 'exit-error) (= +sigkill+ (exit-error-signal e)))))
(defun started (m &rest args) "A Cmd of m whose program has written its first line."
  (let ((c (apply #'machine-command m args)) (out (make-obuf)))
    (setf (cmd-stdout c) (obuf-sink out))
    (cmd-start c)
    (unless (wait-until (lambda () (find #\Newline (obuf-string out)))) (error "~s has not started" args))
    c))

(deftest test-images-configuration-of-its-program "lifecycle"
  (with-test-machine (m :image (image-of (make-image-config :env '("PATH=/bin") :entrypoint '("/bin/sh" "-c" "trap 'echo stopped by INT > /tmp/stopped; exit 0' INT
while [ ! -e /tmp/go ]; do sleep 0.05; done; touch /tmp/ready; nc -lk -p 9000 -e echo served &
while :; do sleep 0.1; done")
                                                            :stop-signal +sigint+ :health-test '("CMD-SHELL" "test -e /tmp/ready") :health-interval 30 :health-retries 3)
                                         (tools)))
    (let ((program (machine-entrypoint m)))
      (cmd-start program)
      (check "the health check before the program is ready" (typep (failure (machine-wait-healthy m :timeout 0.1)) 'deadline-exceeded))
      (sh m "touch /tmp/go")
      (check "and after" (eq t (machine-wait-healthy m :timeout 60)))
      (machine-wait-for m "tcp" "127.0.0.1:9000" :timeout 60)
      (check "its server" (let ((s (machine-dial m "tcp" "127.0.0.1:9000" :timeout 60))) (unwind-protect (string= (read-line s) "served") (close s))))
      (check "stopped with the image's signal it ends itself" (null (cmd-stop program :timeout 60)))
      (check-says "as it does then" m "cat /tmp/stopped" (nl "stopped by INT")))
    (let ((e (failure (cmd-stop (started m "sh" "-c" "trap '' INT; echo started; while :; do sleep 0.1; done") :timeout 0.3))))
      (check "one that takes no notice is killed" (and (typep e 'exit-error) (= +sigkill+ (exit-error-signal e)))))))

;; A deadline that comes between two steps leaves no time for the next one, which is no other error
(deftest test-deadlines-at-any-moment "stop"
  (with-test-machine (m)
    (let ((c (machine-command m "sleep" "1000")))
      (cmd-start c)
      (check "no time to stop" (let ((e (failure (cmd-stop c :timeout 0)))) (and (typep e 'exit-error) (member (exit-error-signal e) (list +sigterm+ +sigkill+))))))
    (let ((c (machine-command m "sleep" "1000")))
      (cmd-start c)
      (check "no time to wait" (typep (failure (cmd-wait c :timeout 0)) 'deadline-exceeded)))
    (let ((c (machine-command m "sh" "-c" "exit 3")) (stop nil))
      (cmd-start c)
      (wait-done (cmd-process c) 60)
      (let ((others (loop repeat 3 collect (sb-thread:make-thread (lambda () (loop until stop do (wait-done (cmd-process c) 1)))))))
        (check "no time, but an end that others see too" (loop repeat 2000 always (typep (failure (cmd-wait c :timeout 0)) 'exit-error)))
        (setf stop t) (mapc #'sb-thread:join-thread others)))
    (check "more time than there is" (loop for tm in (list 1d18 (expt 10 30) 1d300) always (zerop (exec-result-exit-code (machine-exec m '("true") :timeout tm)))))
    (check "any time at all"
           (loop for i below 400
                 for e = (failure (machine-exec m '("sleep" "1000") :timeout (/ (mod (* i 37) 400) 10000)))
                 always (or (typep e 'deadline-exceeded) (progn (format t "~&got ~s: ~a~%" (type-of e) e) nil))))))

;; A signal sent as the input is waits behind what the program does not read
(deftest test-signals-reach-a-program-that-does-not-read "stop"
  (flet ((octets-of (n &optional (what 65)) (make-array n :element-type '(unsigned-byte 8) :initial-element what))
         (signaled (e signal) (and (typep e 'exit-error) (= signal (exit-error-signal e))))
         (sent (c n) (wait-until (lambda () (>= (sp-sent (cmd-process c)) n)))))
    (with-test-machine (m)
      ;; The first fits, the second is taken by the guest, the third keeps its writer waiting
      (loop for n in (list +pipe-room+ 100000 2000000)
            do (let ((c (machine-command m "sleep" "1000")))
                 (setf (cmd-stdin c) (octets-of n))
                 (cmd-start c)
                 (sent c (min n 300000))
                 (check (format nil "~:d octets unread: it is stopped" n) (signaled (failure (cmd-stop c :timeout 60)) +sigterm+))))
      (let ((c (machine-command m "sh" "-c" "trap '' TERM; echo started; while :; do sleep 0.1; done")) (out (make-obuf)))
        (setf (cmd-stdin c) (octets-of 2000000) (cmd-stdout c) (obuf-sink out))
        (cmd-start c)
        (wait-until (lambda () (find #\Newline (obuf-string out))))
        (sent c 300000)
        (check "and killed if it takes no notice" (signaled (failure (cmd-stop c :timeout 0.5)) +sigkill+)))
      (let ((c (machine-command m "sh" "-c" "n=0; trap 'n=$((n+1)); echo got $n' USR1; trap 'exit 7' TERM; echo started; while :; do sleep 0.05; done")) (out (make-obuf)))
        (setf (cmd-stdin c) (octets-of 2000000) (cmd-stdout c) (obuf-sink out))
        (cmd-start c)
        (wait-until (lambda () (find #\Newline (obuf-string out))))
        (sent c 300000)
        (cmd-signal c 10)
        (wait-until (lambda () (search "got 1" (obuf-string out))))
        (check "one arrives once, and the next too"
               (let ((e (failure (cmd-stop c :timeout 60)))) (and (typep e 'exit-error) (= 7 (exit-error-code e)) (string= (obuf-string out) (nl "started" "got 1"))))))
      ;; More than what fits, but all of it was read: sent as the input is
      (let ((c (machine-command m "sh" "-c" "head -c 100000 | wc -c; exec sleep 1000")) (out (make-obuf)))
        (setf (cmd-stdin c) (octets-of 100000) (cmd-stdout c) (obuf-sink out))
        (cmd-start c)
        (wait-until (lambda () (find #\Newline (obuf-string out))))
        (check "one that read it all" (and (session-signal (cmd-process c) "CONT") (signaled (failure (cmd-stop c :timeout 60)) +sigterm+) (string= (obuf-string out) (nl "100000"))))
        (check "after its end a signal fails, as with less input" (typep (failure (cmd-signal c +sigterm+)) 'linux-error)))
      ;; What is said to fit does, however it is written
      (loop for size in '(1 7 2049 4095 4097 32768)
            do (let* ((c (machine-command m "sleep" "1000")) (p (progn (cmd-stdin-pipe c) (cmd-start c) (cmd-process c))))
                 (loop with left = +pipe-room+ while (plusp left) do (let ((n (min size left))) (session-write p (octets-of n)) (decf left n)))
                 (check (format nil "a pipe's room in pieces of ~d" size) (and (session-signal p "TERM") (wait-done p 30)))
                 (failure (cmd-wait c))))
      (loop for (what octet n) in `(("a line" 65 ,+terminal-room+) ("empty lines" 10 ,+terminal-room+) ("more than its room" 10 100000))
            do (let ((c (machine-command m "sleep" "1000")))
                 (setf (cmd-terminal c) (make-terminal :rows 24 :cols 80) (cmd-stdin c) (octets-of n octet) (cmd-stdout c) (constantly nil))
                 (cmd-start c)
                 (sent c n)
                 (check (format nil "on a terminal, ~a" what) (signaled (failure (cmd-stop c :timeout 60)) +sigterm+)))))
    (with-test-machine (m)
      ;; The other way: not by a program that the machine's user can replace, and to the session's own program alone
      (sh m "mkdir -p /usr/local/bin; printf '#!/bin/false\\n' > /usr/local/bin/sh; chmod 755 /usr/local/bin/sh")
      (let* ((c (machine-command m "/bin/sh" "-c" "sleep 1000 & echo $!; wait")) (out (make-obuf)))
        (setf (cmd-stdin c) (octets-of 100000) (cmd-stdout c) (obuf-sink out))
        (cmd-start c)
        (wait-until (lambda () (find #\Newline (obuf-string out))))
        (sent c 100000)
        (let* ((p (cmd-process c)) (pid (sp-pid p)) (child (parse-integer (obuf-string out))))
          (check "it would wait behind the input" (null (session-signal p "TERM")))
          (setf (sp-pid p) child)
          (cmd-signal c +sigkill+)
          (check "a process that is no session's own gets none" (zerop (exec-result-exit-code (machine-exec m (list "kill" "-0" (princ-to-string child))))))
          (setf (sp-pid p) 99999)
          (check "nor is it an error if there is no such process" (null (cmd-signal c +sigkill+)))
          (setf (sp-pid p) pid)
          (sb-int:encapsulate 'dial-machine 'broken (lambda (f &rest args) (declare (ignore f args)) (error 'session-error :message "no more processes")))
          (unwind-protect (check "a guest that cannot send it is a linux-error" (typep (failure (cmd-signal c +sigterm+)) 'linux-error))
            (sb-int:unencapsulate 'dial-machine 'broken))
          (check "its own gets it" (signaled (failure (cmd-stop c :timeout 60)) +sigterm+)))))
    (with-test-machine (m :image (small-image))
      (let ((c (machine-command m "sleep" "1000")))
        (setf (cmd-stdin c) (octets-of 2000000))
        (cmd-start c)
        (sent c 300000)
        (check "an image's program" (signaled (failure (cmd-stop c :timeout 60)) +sigterm+))))))

;; Nor does a size of the terminal arrive behind such input
(deftest test-sizes-reach-a-program-that-does-not-read "stop"
  (let ((script "PATH=/bin:/usr/bin; trap 'echo \"size $(stty size)\"' WINCH; trap 'head -n 1999 >/dev/null; echo taken' USR1; stty -echo; echo ready; while :; do sleep 0.05; done"))
    (labels ((shows (out text) (wait-until (lambda () (search text (obuf-string out)))))
             (lines (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 10))
             (start (m)
               (let ((c (machine-command m "sh" "-c" script)) (out (make-obuf)))
                 (setf (cmd-terminal c) (make-terminal :rows 24 :cols 80) (cmd-stdout c) (obuf-sink out))
                 (cmd-stdin-pipe c)
                 (cmd-start c)
                 (check "it is ready" (shows out "ready"))
                 (values c out)))
             (heard (out from rows cols) (wait-until (lambda () (search (format nil "size ~d ~d" rows cols) (obuf-string out) :start2 from))))
             (sized (c out rows cols) (let ((from (length (obuf-string out)))) (cmd-resize c rows cols) (heard out from rows cols)))
             (size (m c) (sh m (format nil "/run/kw-lower/bin/stty -F /dev/pts/~d size" (sp-pts (cmd-process c)))))
             (fill-up (c n) (sb-thread:make-thread (lambda () (ignore-errors (bpipe-write (cmd-own-stdin c) (lines n)))))
                             (wait-until (lambda () (>= (sp-sent (cmd-process c)) (min n 300000)))))
             (stop (c) (failure (cmd-stop c :timeout 5))))
      (with-test-machine (m)
        ;; Not by a program that the machine's user can replace
        (sh m "mkdir -p /usr/local/bin; printf '#!/bin/false\\n' > /usr/local/bin/stty; chmod 755 /usr/local/bin/stty")
        (check "stty is another" (plusp (exec-result-exit-code (machine-exec m '("sh" "-c" "stty -F /dev/ptmx size")))))
        (multiple-value-bind (other other-out) (start m)
          (multiple-value-bind (c out) (start m)
            (check "the terminals are two" (/= (sp-pts (cmd-process c)) (sp-pts (cmd-process other))))
            (check "a size as the input is sent" (sized c out 30 90))
            (fill-up c 100000)
            (check "it would wait behind the input" (null (session-resize (cmd-process c) 31 91)))
            (check "one of a program that does not read" (sized c out 32 92))
            (check "and the size before it again" (sized c out 30 90))
            (check "calls at once leave one of their sizes"
                   (let ((threads (loop for i from 1 to 4 collect (let ((i i)) (sb-thread:make-thread (lambda () (cmd-resize c (+ 100 i) (+ 200 i))))))))
                     (mapc #'sb-thread:join-thread threads)
                     (let ((size (size m c)))
                       (loop for i from 1 to 4 thereis (string= size (nl (format nil "~d ~d" (+ 100 i) (+ 200 i))))))))
            (check "a size of 0 is an error" (typep (failure (cmd-resize c 0 0)) 'linux-error))
            (let* ((p (cmd-process c)) (pid (sp-pid p)) (before (size m c)))
              (setf (sp-pid p) 1)
              (check "a process that is no session's own is let alone" (null (cmd-resize c 33 93)))
              (setf (sp-pid p) pid)
              (check "its size is as it was" (string= (size m c) before))
              (sb-int:encapsulate 'dial-machine 'broken (lambda (f &rest args) (declare (ignore f args)) (error 'session-error :message "no more processes")))
              (unwind-protect (check "a guest that cannot do it is a linux-error" (typep (failure (cmd-resize c 34 94)) 'linux-error))
                (sb-int:unencapsulate 'dial-machine 'broken)))
            (check "the other's size is as it was" (string= (size m other) (nl "24 80")))
            (stop c)
            (check "after its end a size fails" (typep (failure (cmd-resize c 24 80)) 'linux-error)))
          (check "the other has heard of none" (not (search "size" (obuf-string other-out))))
          (stop other))
        ;; From another session, then as the input is
        (multiple-value-bind (c out) (start m)
          (check "a size at first" (sized c out 25 81))
          (fill-up c 6000)
          (check "a size while it does not read" (sized c out 40 100))
          (sh m (format nil "for i in 1 2; do kill -USR1 ~d; sleep 0.5; done" (sp-pid (cmd-process c))))
          (check "it has read" (wait-until (lambda () (let ((first (search "taken" (obuf-string out)))) (and first (search "taken" (obuf-string out) :start2 (1+ first)))))))
          (let ((from (length (obuf-string out))))
            (check "then one is sent as the input is" (session-resize (cmd-process c) 25 81))
          (check "and is not taken for the size it had" (heard out from 25 81)))
          (stop c))
        ;; A writer that waits
        (multiple-value-bind (c out) (start m)
          (fill-up c 2000000)
          (check "a size while a writer waits" (sized c out 41 101))
          (stop c)))
      (with-test-machine (m :image (small-image))
        (multiple-value-bind (c out) (start m)
          (fill-up c 100000)
          (check "an image's program" (sized c out 42 102))
          (stop c))))))

(deftest test-stop-signals-reach-an-images-program "lifecycle"
  (with-test-machine (m :image (small-image))
    (let ((config (machine-image-config m)) (script "trap 'echo HUP; exit' HUP; trap 'echo INT; exit' INT; trap 'echo QUIT; exit' QUIT; trap 'echo USR1; exit' USR1; trap 'echo USR2; exit' USR2
trap 'echo ALRM; exit' ALRM; trap 'echo TERM; exit' TERM; trap 'echo CONT; exit' CONT; trap 'echo WINCH; exit' WINCH; echo ready; while :; do sleep 0.05; done"))
      (loop for (named got) in '((1 "HUP") (2 "INT") (3 "QUIT") (10 "USR1") (12 "USR2") (14 "ALRM") (15 "TERM") (18 "CONT") (28 "WINCH") (nil "TERM") (6 "TERM") (37 "TERM"))
            do (setf (image-config-stop-signal config) named)
               (let ((c (machine-command m "sh" "-c" script)) (out (make-obuf)))
                 (setf (cmd-stdout c) (obuf-sink out))
                 (cmd-start c)
                 (wait-until (lambda () (find #\Newline (obuf-string out))))
                 (let ((e (failure (cmd-stop c :timeout 20))))
                   (check (format nil "an image that names ~a" named) (and (null e) (string= (obuf-string out) (nl "ready" got)))))))
      (setf (image-config-stop-signal config) +sigkill+)
      (let ((e (failure (cmd-stop (started m "sh" "-c" "trap '' TERM; echo started; while :; do sleep 0.1; done")))))
        (check "SIGKILL" (and (typep e 'exit-error) (= +sigkill+ (exit-error-signal e))))))))

(deftest test-health-checks "lifecycle"
  (with-test-machine (m :image (health-image "CMD" "/bin/sh" "-c" "test -e /tmp/ready"))
    (let ((e (failure (machine-wait-healthy m :timeout 0)))) (check "a check that fails, without time" (typep e 'deadline-exceeded)))
    ;; Long enough for a busy computer to run the check once
    (let ((e (failure (machine-wait-healthy m :timeout 10))))
      (check (format nil "the last failure is the cause (~a; ~a)" e (and (typep e 'linux-error) (linux-error-cause e))) (and (typep e 'deadline-exceeded) (typep (linux-error-cause e) 'exit-error))))
    (sh m "touch /tmp/ready")
    (check "one that succeeds" (eq t (machine-wait-healthy m)))
    (machine-close m)
    (check "of a closed machine" (typep (failure (machine-wait-healthy m)) 'machine-stopped))
    (check "whose programs are not killed either" (typep (failure (machine-kill-image-programs m)) 'machine-stopped)))
  (loop for (what said . test) in '(("no command" "no known form" "CMD-SHELL") ("two commands" "no known form" "CMD-SHELL" "a" "b") ("no program" "no known form" "CMD") ("another form" "no known form" "TCP" "80")
                                    ("NONE" "has no health check" "NONE") ("none" "has no health check")
                                    ("a program that is not there" "no-such-check: no such file" "CMD" "no-such-check") ("a command that is not there" "no-such-check: not found" "CMD-SHELL" "no-such-check"))
        do (with-test-machine (m :image (apply #'health-image test))
             (let ((e (failure (machine-wait-healthy m :timeout 60))))
               (check (format nil "a check of ~a" what) (and (search said (princ-to-string e)) (not (typep e 'deadline-exceeded)) (eq (typep e 'no-health-check) (and (search "has no" said) t)))))))
  (with-test-machine (m) (check "a machine without an image" (typep (failure (machine-wait-healthy m)) 'no-health-check)))
  (with-test-machine (m :image (health-image "CMD-SHELL" "exit 127"))
    (check "a check that says so itself" (search "cannot be run: exit status 127" (princ-to-string (failure (machine-wait-healthy m :timeout 60))))))
  (with-test-machine (m :image (health-image "CMD-SHELL" "[ -e /tmp/tried ] || { touch /tmp/tried; exec sleep 1000; }") :exec-timeout 1)
    (check "a try that hangs is ended by the machine's limit" (eq t (machine-wait-healthy m :timeout 60)))))

(deftest test-kill-image-programs "lifecycle"
  (with-test-machine (m :image (test-image) :programs (list (make-program :path "/bin/hosted" :run (lambda (p) (say p "started~%") (guest-file-read-all (process-stdin p)) 0))))
    (let ((long (machine-command m "sleep" "1000")) (hosted (machine-command m "hosted")) (out (make-obuf)))
      (setf (cmd-stdin hosted) (make-bpipe) (cmd-stdout hosted) (obuf-sink out))
      (cmd-start long) (cmd-start hosted)
      (check "a host program runs" (wait-until (lambda () (string= (obuf-string out) (nl "started")))))
      (sh m "sleep 2000 > /dev/null 2>&1 &")
      (with-fs (fs m)
        (machine-kill-image-programs m)
        (check "a file system from the host outlives it" (plusp (length (fs-open-file fs "etc/passwd")))))
      (check "a Cmd's program is killed" (killed-p long))
      (check "a host program" (killed-p hosted))
      (check "one left behind" (not (search "sleep" (sh m "for p in /proc/[0-9]*; do cat $p/comm; done")))))
    ;; Right after cmd-start, the image's first process may not have started it yet
    (check "programs that were just started"
           (loop repeat 10
                 always (let ((cs (loop repeat 3 collect (cmd-start (machine-command m "sleep" "1000")))))
                          (machine-kill-image-programs m :timeout 60)
                          (every #'killed-p cs))))
    (check "nor is what they start left"
           (loop repeat 15
                 always (let ((cs (loop repeat 3 collect (cmd-start (machine-command m "sh" "-c" "sleep 4321 & sleep 4321 & sleep 4321 & wait")))))
                          (machine-kill-image-programs m :timeout 60)
                          (and (every #'killed-p cs) (not (search "sleep" (sh m "for p in /proc/[0-9]*; do cat $p/comm; done 2>/dev/null; true")))))))
    (check "no ended program is kept" (progn (sh m "true") (<= (length (machine-image-programs m)) 1)))
    (check "without time" (typep (failure (machine-kill-image-programs m :timeout 0)) 'deadline-exceeded))
    (check-says "programs run after it as before" m "echo after" (nl "after")))
  (with-test-machine (m)
    (let ((c (started m "sh" "-c" "echo started; exec sleep 1000")))
      (check "a machine without an image has none" (null (machine-kill-image-programs m)))
      (check "its programs run on" (not (sp-finished (cmd-process c))))
      (cmd-signal c +sigkill+))))

(defun run-from-host (text) (lambda (p) (say p "~a ~d~%" text (process-uid p)) 0))

(deftest test-snapshot-of-a-machine-on-an-image "lifecycle"
  (with-saved (s m (:image (test-image) :user "root" :work-dir "/")
                 (sh m "echo before the snapshot > /data/made; (while :; do sleep 0.05; touch /tmp/ticked; done) > /dev/null 2>&1 &")
                 (prog1 (machine-snapshot m)
                   (check-says "the saved machine runs on" m "cat /data/made; echo after > /data/made" (nl "before the snapshot"))))
    (dolist (image (list (test-image) (open-image-file (test-image))))
      (with-restored-test-machine (m s :image image :user "root" :work-dir "/")
        (check-says "the image's root with the changes made" m "cat /data/made /data/keep; id -u; echo $GREETING" (nl "before the snapshot" "from the first layer" "0" "hello"))
        (check-says "a program left behind goes on" m "rm -f /tmp/ticked; for i in $(/bin/busybox seq 200); do [ -e /tmp/ticked ] && break; sleep 0.05; done; [ -e /tmp/ticked ] && echo ticks" (nl "ticks"))
        (machine-kill-image-programs m)
        (check-says "until it is killed" m "rm -f /tmp/ticked; sleep 0.5; [ -e /tmp/ticked ] || echo quiet" (nl "quiet"))
        (check "what the image says of its program" (string= (run-to-string (machine-entrypoint m)) (nl "default arguments")))
        (with-fs (fs m) (check "its files from the host" (string= (from-utf8 (fs-open-file fs "data/made")) (nl "before the snapshot"))))))
    (let ((path (format nil "~a/saved" (temp-dir "container-snapshot"))))
      (write-snapshot s path)
      (let ((read (read-snapshot path)))
        (unwind-protect (with-restored-test-machine (m read :image (test-image)) (check-says "from a file" m "cat /data/made" (nl "before the snapshot")))
          (snapshot-close read))))
    (loop for (what said . args) in `(("another image" "another image" :image ,(small-image)) ("without its image" "has to be given"))
          do (check what (search said (princ-to-string (failure (machine-close (apply #'restore-test-machine s args)))))))))

(deftest test-restored-image-machine-has-its-own-mounts-and-programs "lifecycle"
  ;; Through links that lead to paths the kernel's own file system has too
  (let ((one (temp-dir "one")) (two (temp-dir "two"))
        (image (small-image (tar-dir "run/" #o755) (tar-symlink "var/run" "/run") (tar-dir "usr/etc/" #o755) (tar-symlink "data" "/usr/etc")))
        (mounts "/bin/busybox grep -c ' 9p ' /proc/mounts; ls /run/shared /run/shared/inner 2>&1; true"))
    (host-file one "from-one" "1") (host-file two "from-two" "2")
    (sb-posix:mkdir (format nil "~a/inner" one) #o755)
    (with-test-host-dir (first-dir one)
      (with-test-host-dir (second-dir two)
        (with-saved (s m (:image image :mounts (list (make-mount :path "/var/run/shared" :fs first-dir) (make-mount :path "/var/run/shared/inner" :fs second-dir))
                          :programs (list (make-program :path "/data/kept" :run (run-from-host "old")) (make-program :path "/data/gone" :run (run-from-host "old"))
                                          (make-program :path "/data/changed" :run (run-from-host "old"))))
                       (check-says "the saved machine" m "/usr/etc/kept; ls /run/shared; ls /run/shared/inner" (nl "old 0" "from-one" "inner" "from-two"))
                       (sh m "rm /data/changed; echo mine > /data/changed")
                       (machine-snapshot m))
          (with-restored-test-machine (m s :image image)
            (check-says "without mounts and programs" m (format nil "~a; ls /data" mounts) (nl "0" "ls: /run/shared/inner: No such file or directory" "/run/shared:" "changed"))
            (check-says "a file the image's programs put there stays" m "cat /data/changed" (nl "mine"))
            (check "a program and a copy after that" (progn (machine-copy-to m "/data" (tar-write (list (tar-file "copied" "c" #o644)))) (string= (sh m "cat /usr/etc/copied") "c"))))
          (with-restored-test-machine (m s :image image :mounts (list (make-mount :path "/var/run/shared" :fs second-dir)) :programs (list (make-program :path "/data/kept" :run (run-from-host "new"))))
            (check-says "with its own" m "/usr/etc/kept; ls /run/shared /data; /bin/busybox grep -c ' 9p ' /proc/mounts" (nl "new 0" "/data:" "changed" "kept" "" "/run/shared:" "from-two" "1"))
            (run-system m '("sh" "-c" "[ ! -e /run/shared ] && [ ! -e /usr/etc ] && [ ! -e /etc/kept ]"))
            ;; An image's program may make other links of the directories of what is to be taken away
            (sh m "rm /data /var/run; /bin/busybox ln -s /dev /data; /bin/busybox ln -s / /var/run")
            (let ((next (machine-snapshot m)))
              (machine-close m)
              (unwind-protect
                   (with-restored-test-machine (m next :image image)
                     (check-says "after links were changed" m "/bin/busybox grep ' 9p ' /proc/mounts; echo out > /dev/null; ls -d /dev/null /proc/self/comm /sys/kernel; echo runs" (nl "/dev/null" "/proc/self/comm" "/sys/kernel" "runs")))
                (snapshot-close next)))))))))

;; Links in one mount that lead to another, and links that the guest has changed since
(deftest test-restore-finds-all-mounts "lifecycle"
  (let ((one (temp-dir "linking")) (two (temp-dir "linked")))
    (sb-posix:symlink "/tmp" (format nil "~a/l" one)) (host-file two "from-two" "2")
    (with-test-host-dir (first-dir one)
      (with-test-host-dir (second-dir two)
        (dolist (image (list nil (small-image (tar-file "etc/passwd" (nl "root:x:0:0:root:/:/bin/sh") #o644) (tar-dir "real/" #o755) (tar-dir "cache/" #o755) (tar-symlink "data" "/real"))))
          (let ((mounts (list (make-mount :path "/a" :fs first-dir) (make-mount :path "/a/l/m" :fs second-dir) (make-mount :path "/data/m" :fs second-dir)))
                (boot (and image (list :image image :user "root"))) (as (if image "in an image" "in the kernel's own files")))
            (let ((s (let ((m (apply #'boot-machine :mounts mounts boot)))
                       (unwind-protect
                            (progn (output m "ls /tmp/m > /tmp/seen")
                                   (when image
                                     (output m "rm /data; /bin/busybox ln -s /cache /data; mkdir -p /cache/m; /bin/busybox mount -t tmpfs tmpfs /cache/m; echo own > /cache/m/file"))
                                   (check (format nil "~a: the saved machine" as) (string= (output m "cat /tmp/seen") (nl "from-two")))
                                   (machine-snapshot m))
                         (machine-close m)))))
              (unwind-protect
                   (progn
                     (let ((m (apply #'restore-test-machine s boot)))
                       (unwind-protect (progn (check (format nil "~a: no mount is left" as) (string= (output m "while read -r a b c d; do [ $c != 9p ] || echo $b; done < /proc/mounts; ls /tmp/m") ""))
                                              (when image (check "and the guest's own is not taken" (string= (output m "cat /cache/m/file") (nl "own")))))
                         (machine-close m)))
                     (let ((m (apply #'restore-test-machine s :mounts (butlast mounts) boot)))
                       (unwind-protect (check (format nil "~a: the same mounts again" as) (string= (output m "ls /tmp/m") (nl "from-two")))
                         (machine-close m))))
                (snapshot-close s)))))))))

(deftest test-image-files-that-are-refused "container"
  (let* ((whole (octets-of-file (small-image))) (dir (temp-dir "refused")) (path (format nil "~a/an,image:rw" dir)) (size nil))
    (flet ((put (octets) (with-open-file (out (native-file path) :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede) (write-sequence octets out)))
           (why (image) (princ-to-string (failure (with-test-machine (m :image image))))))
      (put whole)
      (with-test-machine (m :image (open-image-file path)) (check "an image-file of any name" (string= (sh m "echo ran") (nl "ran"))))
      (with-open-file (in (native-file path) :element-type '(unsigned-byte 8)) (setf size (erofs-size (sb-sys:fd-stream-fd in))))
      (check "the lines are behind the file system" (string= (from-utf8 (subseq whole size)) (nl "cl-linux image 1" "env PATH=/bin" "end")))
      (loop for (what said . octets) in `(("without its lines" "ends early" . ,(subseq whole 0 size)) ("cut short" "ends early" . ,(subseq whole 0 (- size 4096)))
                                          ("without the last line" "ends early" . ,(subseq whole 0 (- (length whole) 4)))
                                          ("with more" "not as cl-linux writes it" . ,(concatenate 'octets whole (utf8 "x")))
                                          ("of another version" "another version" . ,(let ((v (copy-seq whole))) (setf (aref v (+ size 15)) 50) v))
                                          ("with something else" "not cl-linux's" . ,(let ((v (copy-seq whole))) (setf (aref v size) 0) v)))
            do (put octets)
               (check (format nil "an image ~a" what) (search said (why (open-image-file path))))
               (check (format nil "nor is its configuration read: ~a" what) (search said (princ-to-string (failure (image-file-config (open-image-file path)))))))
      (let ((good (small-image)))
        (check "to be written" (search "neither written to" (why (format nil "~a:rw" good))))
        (check "told before a console" (and (container-image-p good) (container-image-p (open-image-file good)) (container-image-p (format nil "~a,~a" (temp-file "disk" 4096) good))
                                            (not (container-image-p (temp-file "disk" 4096))) (not (container-image-p "/a,,/b")) (not (container-image-p ""))))
        (check "with another disk" (search "neither written to" (why (format nil "~a,~a" good (temp-file "disk" 4096)))))
        (check "or behind another" (search "neither written to" (why (format nil "~a,~a" (temp-file "disk" 4096) good))))))
    (check "a file that is no container's image" (null (image-file-config (temp-file "disk" 4096))))
    (check "a missing file" (failure (image-file-config "/no/such/image")))))


(deftest test-image-in-a-file "container"
  (let* ((other (small-image)) (whole (octets-of-file other)) (start 777) (path (format nil "~a/program" (temp-dir "part")))
         (junk (make-array 5000 :element-type '(unsigned-byte 8) :initial-element 255)))
    (with-open-file (out (native-file path) :direction :output :element-type '(unsigned-byte 8))
      (write-sequence junk out :end start) (write-sequence whole out) (write-sequence junk out))
    (let ((part (open-image-file path :start start :size (length whole))))
      (check "its configuration" (equalp (image-file-config part) (image-file-config other)))
      (check "one octet too many" (search "not as cl-linux writes it" (princ-to-string (failure (with-test-machine (m :image (open-image-file path :start start :size (1+ (length whole)))))))))
      (check "more than there is" (search "octets, not" (princ-to-string (failure (open-image-file path :start start :size (+ (length whole) 5001))))))
      (check "only one of the two" (search "needs both" (princ-to-string (failure (open-image-file path :start start)))))
      (let ((snapshot (with-test-machine (m :image part)
                        (check "a machine on it" (string= (sh m "cat /bin/* > /dev/null; echo ran") (nl "ran")))
                        (machine-snapshot m :timeout 30))))
        (unwind-protect
             (let ((m (restore-test-machine snapshot :image other)))
               (unwind-protect (check "it is the same image as a file of its own" (string= (sh m "echo on") (nl "on")))
                 (machine-close m)))
          (snapshot-close snapshot))))))

(deftest test-a-kernel-of-this-program "container"
  (let ((variables '("UNKERNEL_WASM" "GO_LINUX_GUEST_END")) (was '()) (path *m-path*) (wasm (default-wasm)) (image (small-image)))
    (setf was (mapcar #'sb-posix:getenv variables))
    (unwind-protect
         (let ((n 0))
           (check "the functions it has" (<= 3000 (load-kernel :before-each (lambda () (incf n)))))
           (check "told meanwhile" (plusp n))
           (setf *guest-end-bytes* (and *guest-end-bytes* (copy-seq *guest-end-bytes*)))
           (mapc #'sb-posix:unsetenv variables)
           (check "an image without the variables" (string= (with-test-machine (m :image image) (sh m "echo ran")) (nl "ran")))
           (check "and once more" (built-in-kernel-p))
           (check "loading it twice" (plusp (load-kernel))))
      (loop for v in variables for value in was do (when value (sb-posix:setenv v value 1)))
      (setf *built-in-kernel* nil *m-path* (or path wasm)))))

(deftest test-the-guests-end-is-missing "copy"
  (let ((variables '("GO_LINUX_GUEST_END" "XDG_CACHE_HOME")) (was '()) (bytes (guest-end-bytes)))
    (setf was (mapcar #'sb-posix:getenv variables))
    (with-test-machine (m)
      (sh m "true")
      (unwind-protect
           (flet ((offered (fn)
                    "Whether fn lets its caller fetch what is missing, and then goes on."
                    (setf *guest-end-bytes* nil)
                    (let ((asked nil))
                      (handler-bind ((part-missing (lambda (e) (when (find-restart 'fetch-parts e) (setf asked t) (setf *guest-end-bytes* bytes) (invoke-restart 'fetch-parts)))))
                        (sb-int:encapsulate 'fetch-missing 'test (lambda (f) (declare (ignore f)) (sb-posix:setenv "GO_LINUX_GUEST_END" (first was) 1)))
                        (unwind-protect (funcall fn) (sb-int:unencapsulate 'fetch-missing 'test) (sb-posix:unsetenv "GO_LINUX_GUEST_END")))
                      asked)))
             (sb-posix:unsetenv "GO_LINUX_GUEST_END")
             (sb-posix:setenv "XDG_CACHE_HOME" (temp-dir "empty") 1)
             ;; Each catches errors of its own on the way, or has a time limit
             (check "a published port" (offered (lambda () (published-port-close (machine-publish m "tcp" "127.0.0.1:0" "127.0.0.1:80")))))
             (let ((refused nil))                  ; not by check in there, which takes errors too
               (check "a connection" (offered (lambda ()
                                                (setf refused (block nil (handler-bind ((linux-error (lambda (e) (unless (typep e 'part-missing) (return t)))))
                                                                           (machine-dial m "tcp" "127.0.0.1:9") nil))))))
               (check "which goes on, and is refused" refused))
             (check "waiting for a server" (offered (lambda () (handler-case (machine-wait-for m "tcp" "127.0.0.1:9" :timeout 1) (deadline-exceeded () nil)))))
             (check "the file system" (offered (lambda () (guest-fs-close (machine-fs m :timeout 60)))))
             (check "a copy" (offered (lambda () (machine-copy-from m "/etc/passwd"))))
             (setf *guest-end-bytes* nil)
             (check "without a handler it is an error that says what to do" (search "fetch-parts" (princ-to-string (failure (machine-fs m))))))
        (setf *guest-end-bytes* bytes)
        (loop for v in variables for value in was do (if value (sb-posix:setenv v value 1) (sb-posix:unsetenv v)))))))

(deftest test-snapshot-files "snapfile"
  (let* ((dir (temp-dir "files")) (file (format nil "~a/a [1]*.snap" dir))
         (jit (and (equal (sb-posix:getenv "LINUX_TEST_JIT") "direct") :direct)) (written nil))
    (flet ((names () (sort (loop for f in (uiop:directory-files (uiop:ensure-directory-pathname dir)) collect (file-namestring f)) #'string<))
           (mode (path) (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))))
      (with-saved (s m () (output m (format nil "echo kept > /tmp/state; setsid sh -c '~a' >/dev/null 2>&1 & while [ ! -s /tmp/tick ]; do sleep 0.01; done" *ticking*))
                          (machine-snapshot m))
        (setf written (write-snapshot s file))
        (check "the file's size" (= written (sb-posix:stat-size (sb-posix:stat file))))
        (check "only its user may read it" (= (mode file) #o600))
        (check "it is alone there" (= 1 (length (names))))
        (check "it is not written over" (search "exists" (princ-to-string (failure (write-snapshot s file)))))
        (sb-posix:chmod file #o644)
        (check "unless asked" (= written (write-snapshot s file :if-exists :supersede)))
        (check "and then only its user may read it" (= (mode file) #o600))
        ;; Failures leave nothing
        (check "no such directory" (typep (failure (write-snapshot s (format nil "~a/none/x" dir))) 'linux-error))
        (check "a directory" (typep (failure (write-snapshot s dir :if-exists :supersede)) 'linux-error))
        (sb-int:encapsulate 'write-snapshot-octets 'test (lambda (f s stream) (write-byte 1 stream) (throw 'out (progn f s :left))))
        (unwind-protect (check "left by a throw" (eq :left (catch 'out (write-snapshot s (format nil "~a/other" dir)))))
          (sb-int:unencapsulate 'write-snapshot-octets 'test))
        (let ((late (format nil "~a/late" dir)))
          (sb-int:encapsulate 'write-snapshot-octets 'test (lambda (f s stream) (declare (ignore f s stream)) (host-file dir "late" "another's") 1))
          (unwind-protect (check "a file that came meanwhile" (search "exists" (princ-to-string (failure (write-snapshot s late)))))
            (sb-int:unencapsulate 'write-snapshot-octets 'test))
          (check "is left as it is" (string= (from-utf8 (octets-of-file late)) "another's"))
          (delete-file late))
        (let ((pipe (format nil "~a/pipe" dir)) (link (format nil "~a/link" dir)))
          (sb-posix:mkfifo pipe #o600)
          (check "a pipe is not replaced" (search "no regular file" (princ-to-string (failure (write-snapshot s pipe :if-exists :supersede)))))
          (sb-posix:unlink pipe)
          (sb-posix:symlink file link)
          (sb-posix:truncate file 5)
          (check "what a link leads to is" (= written (write-snapshot s link :if-exists :supersede) (sb-posix:stat-size (sb-posix:lstat file))))
          (check "not the link" (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat link))))
          (sb-posix:unlink link)
          (sb-posix:symlink "nowhere" link)
          (check "a link to nothing" (typep (failure (write-snapshot s link :if-exists :supersede)) 'linux-error))
          (sb-posix:unlink link))
        (let ((*default-pathname-defaults* #p"sub/") (cwd (sb-posix:getcwd)))
          (unwind-protect
               (progn
                 (sb-posix:chdir dir) (sb-posix:mkdir "sub" #o700) (sb-posix:mkdir "sub/sub" #o700)
                 (host-file (format nil "~a/sub/sub" dir) "r" "another's")
                 (write-snapshot s "r")
                 (write-snapshot s "r" :if-exists :supersede)
                 (snapshot-close (read-snapshot "r"))
                 (check "relative defaults are added once" (and (= written (sb-posix:stat-size (sb-posix:stat "sub/r"))) (= 9 (sb-posix:stat-size (sb-posix:stat "sub/sub/r"))))))
            (sb-posix:chdir cwd)))
        (let ((unlinked (format nil "~a/unlinked" dir)))
          (sb-int:encapsulate 'link-file 'test (lambda (f from to) (declare (ignore f from to)) nil))
          (unwind-protect
               (progn (check "without links" (= written (write-snapshot s unlinked)))
                      (sb-int:encapsulate 'write-snapshot-octets 'test (lambda (f s stream) (declare (ignore f s stream)) (host-file dir "late" "another's") 1))
                      (check "a file that came meanwhile is seen there too" (search "exists" (princ-to-string (failure (write-snapshot s (format nil "~a/late" dir)))))))
            (sb-int:unencapsulate 'link-file 'test)
            (sb-int:unencapsulate 'write-snapshot-octets 'test))
          (sb-posix:unlink unlinked) (sb-posix:unlink (format nil "~a/late" dir)))
        (check "a name with a NUL" (search "name" (princ-to-string (failure (write-snapshot s (format nil "~a/a~cb" dir (code-char 0)))))))
        ;; A stream whose reader has gone
        (multiple-value-bind (in out) (sb-posix:pipe)
          (sb-posix:close in)
          (let ((stream (sb-sys:make-fd-stream out :output t :element-type '(unsigned-byte 8) :buffering :full)))
            (check "a stream that fails" (typep (failure (write-snapshot s stream)) 'linux-error))
            (ignore-errors (close stream :abort t))))
        (check "a stream of characters" (typep (failure (with-output-to-string (o) (write-snapshot s o))) 'linux-error))
        (let ((*default-pathname-defaults* (pathname (format nil "~a/defaults.lisp" dir))))
          (write-snapshot s "relative")
          (check "a relative path, without a type of the defaults" (path-taken-p (format nil "~a/relative" dir)))
          (snapshot-close (read-snapshot "relative"))
          (check "and is written over" (= written (write-snapshot s "relative" :if-exists :supersede)))
          (sb-posix:unlink (format nil "~a/relative" dir)))
        (check "nothing is left of those" (= 1 (length (names))))
        ;; A stream: what is before and after is the caller's
        (let ((both (format nil "~a/both" dir)))
          (with-open-file (out both :direction :output :element-type '(unsigned-byte 8))
            (write-byte 7 out)
            (check "a stream" (= written (write-snapshot s out) (write-snapshot s out)))
            (write-byte 8 out))
          (with-open-file (in both :element-type '(unsigned-byte 8))
            (check "read from one, no further than its end"
                   (and (= 7 (read-byte in)) (progn (snapshot-close (read-snapshot in)) t) (progn (snapshot-close (read-snapshot in)) t) (= 8 (read-byte in)))))
          (delete-file (sb-ext:parse-native-namestring both)))
        (snapshot-close s)
        (check "a closed one" (search "closed" (princ-to-string (failure (write-snapshot s file :if-exists :supersede)))))
        (check "whose file stays as it was" (= written (sb-posix:stat-size (sb-posix:stat file)))))
      (with-snapshot-file (s (sb-ext:parse-native-namestring file))
        (check "the same memory" (= (snapshot-memory-bytes s) (* 128 1024 1024)))
        (check "written again it is the same" (let ((again (format nil "~a/again" dir)))
                                                (write-snapshot s again)
                                                (prog1 (equalp (octets-of-file (sb-ext:parse-native-namestring file)) (octets-of-file again)) (delete-file again))))
        (loop repeat 2 do (with-restored-test-machine (m s)
                            (check "restored from it" (string= (output m (format nil "cat /tmp/state; ~a" *still-ticking*)) (nl "kept" "ticking"))))))
      (let ((said (lisp-restoring file (format nil "(with-restored-machine (m s :jit ~s) (format t \"~~&said ~~a\" (machine-run m '(\"sh\" \"-c\" ~s) :output :string)))"
                                               jit (format nil "cat /tmp/state; ~a" *still-ticking*)))))
        (check "restored in another process" (search (format nil "said kept~%ticking") said))))))

(deftest test-snapshot-file-of-a-machine-with-everything "snapfile"
  (let* ((image (sb-ext:posix-getenv "LINUX_TEST_IMAGE")) (file (format nil "~a/all" (temp-dir "files")))
         (odd (format nil "/mnt/a b%41~ané日" #\Newline)) (run (lambda (p) (say p "hosted~%") 0)))
    (with-test-host-dir (d (dir-with "all" "name" (nl "text")))
      (flet ((mounts () (list (make-mount :path "/work" :fs d) (make-mount :path odd :fs d) (make-mount :path "/work2" :fs d)))
             (programs () (list (make-program :path "/usr/bin/hosted" :run run) (make-program :path (concatenate 'string "/opt/" (subseq odd 5)) :run run))))
        (with-saved (s m (:network (make-network) :image (and image (plusp (length image)) image) :mounts (mounts) :programs (programs)) (machine-snapshot m))
          (write-snapshot s file)
          (with-snapshot-file (read file)
            (check "all of it comes back"
                   (loop for slot in '(memory-bytes kernel clock cid max-packet next-port network image mounts programs runs)
                         always (equal (slot-value s slot) (slot-value read slot))))
            (with-restored-test-machine (m read :image (and image (plusp (length image)) image) :mounts (mounts) :programs (programs))
              (check "and is restored" (string= (output m "hosted; cat /work/name; cat /mnt/*/name") (nl "hosted" "text" "text"))))))))))

(deftest test-read-snapshot-refuses-broken-files "snapfile"
  (let* ((dir (temp-dir "broken")) (good (format nil "~a/good" dir)) (bad (format nil "~a/bad" dir)) header table-start runs)
    (with-saved (s m () (machine-snapshot m)) (setf runs (length (snapshot-runs s)) header (snapshot-header s)) (write-snapshot s good))
    (setf table-start (length header))
    (let ((table (octets-of-file good table-start (+ table-start (* 8 runs)))) (whole (octets-of-file good)))
      (labels ((refused (what part &rest parts)
                 (apply #'file-of-octets bad parts)
                 (let ((e (failure (snapshot-close (read-snapshot bad)))))
                   (check what (and (typep e 'linux-error) (search part (princ-to-string e))))))
               (changed (from to)
                 (let ((at (search from header))) (assert at) (concatenate 'string (subseq header 0 at) to (subseq header (+ at (length from))))))
               (u32s (&rest numbers)
                 (let ((v (make-array (* 4 (length numbers)) :element-type '(unsigned-byte 8))))
                   (loop for n in numbers for i from 0 by 4 do (dotimes (k 4) (setf (aref v (+ i k)) (ldb (byte 8 (* 8 k)) n))))
                   v))
               (runs-of (&rest numbers) (concatenate 'string (subseq header 0 (search "runs " header)) (format nil "runs ~d~%" (/ (length numbers) 2)))))
        (refused "an empty file" "not a snapshot" "")
        (refused "another file" "not a snapshot" (format nil "#!/bin/sh~%echo this is not a snapshot~%"))
        (refused "another form" "form" (changed "snapshot 1" "snapshot 2") table)
        (refused "a file cut in its memory" "ends early" (subseq whole 0 (floor (length whole) 2)))
        (refused "without its last octet" "ends early" (subseq whole 0 (1- (length whole))))
        (refused "one cut in its table" "ends early" header (subseq table 0 12))
        (refused "one cut in its header" "ends early" (subseq header 0 60))
        (refused "one that goes on" "follows" whole "x")
        (refused "a header without end" "too long" (format nil "~a~%kernel " *snapshot-magic*) (make-array (+ 100 +max-snapshot-header+) :element-type '(unsigned-byte 8) :initial-element 97))
        (loop for (what part from to)
                in `(("another memory size" "memory-bytes" "memory-bytes 134217728" "memory-bytes 134217729")
                     ("a terabyte of memory" "memory-bytes" "memory-bytes 134217728" "memory-bytes 1099511627776")
                     ("a number that is none" "memory-bytes" "memory-bytes 134217728" "memory-bytes -1")
                     ("a number of no digits" "memory-bytes" "memory-bytes 134217728" "memory-bytes ")
                     ("a clock beyond all time" "clock" "clock " "clock 9999999999999999")
                     ("a port in use by others" "next-port" "next-port 4" "next-port ")
                     ("a line that is missing" "no network" ,(format nil "network no~%") "")
                     ("a line twice" "no cid" "cid " ,(format nil "clock 1~%cid "))
                     ("neither yes nor no" "network" "network no" "network maybe")
                     ("an image without a digest" "image" "image none" "image 4096")
                     ("an image with a bad one" "image" "image none" "image 4096 ../../x")
                     ("a mount that is not absolute" "mount" ,(format nil "image none~%") ,(format nil "image none~%mount mnt~%"))
                     ("a mount that is not clean" "mount" ,(format nil "image none~%") ,(format nil "image none~%mount /a/../b~%"))
                     ("a path with half an octet" "path" ,(format nil "image none~%") ,(format nil "image none~%mount /a%4~%"))
                     ("a path of no text" "path" ,(format nil "image none~%") ,(format nil "image none~%mount /a%FF~%"))
                     ("a program that is the root" "program" ,(format nil "image none~%") ,(format nil "image none~%program /~%"))
                     ("mounts after programs" "no runs" ,(format nil "image none~%") ,(format nil "image none~%program /a~%mount /b~%"))
                     ("no pages" "runs" ,(format nil "runs ~d" runs) "runs 0")
                     ("more runs than pages" "runs" ,(format nil "runs ~d" runs) "runs 32769"))
              do (refused what part (changed from to) table))
        (loop for (what . numbers) in '(("a run of nothing" 5 0) ("one beyond the memory" 32767 2) ("one far beyond" 1 4294967295)
                                        ("runs in the wrong order" 9 1 5 1) ("runs over one another" 5 3 7 1))
              do (refused what "the pages" (apply #'runs-of numbers) (apply #'u32s numbers) (make-array 32768 :element-type '(unsigned-byte 8))))
        (file-of-octets bad (runs-of 5 1 32767 1) (u32s 5 1 32767 1) (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 255))
        (check "a run up to the memory's end is right" (progn (snapshot-close (read-snapshot bad)) t))
        (check "a missing file" (typep (failure (read-snapshot (format nil "~a/none" dir))) 'linux-error))
        (check "the good one is" (progn (snapshot-close (read-snapshot good)) t))
        ;; Whole, but nothing a kernel could go on from: that machine is lost, not this process
        (file-of-octets bad (runs-of 5 1) (u32s 5 1) (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 255))
        (with-snapshot-file (s bad)
          (let ((m (restore-test-machine s)))
            (check "a kernel of nonsense runs nothing, which a time-out tells"
                   (typep (failure (machine-exec m '("true") :timeout 2)) '(or machine-stopped deadline-exceeded)))
            (machine-close m)))
        (with-snapshot-file (s good) (with-restored-test-machine (m s) (check "and the next one runs" (string= (output m "echo up") (nl "up")))))))))

(deftest test-snapshot-and-the-jits "snapshot"
  (let ((sum "i=0; while [ $i -lt 3000 ]; do i=$((i+1)); echo $((i*7919%65536)); done | sort -n | md5sum")
        (jits (remove-if-not (lambda (jit) (member jit (jits))) (if (equal (sb-posix:getenv "LINUX_TEST_JIT") "direct") '(:direct nil t) '(nil t)))))
    (dolist (from jits)
      (let (want)
        (with-saved (s m (:jit from) (setf want (output m sum))
                         (output m (format nil "setsid sh -c '~a' >/dev/null 2>&1 & while [ ! -s /tmp/tick ]; do sleep 0.01; done" *ticking*))
                         (snapshot-in-the-end m))
          (dolist (to jits)
            (with-restored-test-machine (m s :jit to)
              (check (format nil "saved with ~s, restored with ~s" from to) (and (string= (output m sum) want) (string= (output m *still-ticking*) (nl "ticking"))))
              (when to
                (check "which works there" (plusp (getf (machine-jit-stats m) (if (eq to :direct) :native :requests))))))))))))

;;; ---- Several machines at the same time ----

(defun writable (path) (format nil "~a:rw" path))
(sb-ext:defglobal **compiles** '())

(defun at-once (&rest functions)
  "Call the functions, each on a thread of its own, and return what they return, in their order; an error is returned too."
  (mapcar #'sb-thread:join-thread
          (loop for f in functions
                collect (let ((f f)) (sb-thread:make-thread (lambda () (handler-case (funcall f) (error (e) e))) :name "test")))))

(defmacro with-machines ((machines &rest boots) &body body)
  "Run body with the list of what boots, argument lists of boot-machine, give: started at once."
  `(let ((,machines (apply #'at-once (mapcar (lambda (args) (lambda () (apply #'boot-machine args))) (list ,@boots)))))
     (unwind-protect (progn (dolist (m ,machines) (when (typep m 'condition) (error m))) ,@body)
       (apply #'at-once (mapcar (lambda (m) (lambda () (unless (typep m 'condition) (machine-close m)))) ,machines)))))

(defun tell (in line) (bpipe-write in (utf8 (nl line))))
(defun answer (out line)
  "What comes from the pipe out, up to as many octets as line has with its end."
  (let* ((buf (make-octets (1+ (length line)))) (n 0))
    (loop while (< n (length buf))
          do (let ((k (bpipe-read-some out buf n))) (if (and k (plusp k)) (incf n k) (return))))
    (str (subseq buf 0 n))))

(deftest test-machines-run-at-the-same-time "many"
  (let ((work "echo $NAME > /tmp/name; i=0; while [ $i -lt 3000 ]; do i=$((i+1)); echo $((i*7919%65536)); done | sort -n | md5sum; cat /tmp/name; ls /tmp"))
    (dolist (kinds (append (mapcar (lambda (jit) (list jit jit)) (jits)) (list (append (jits) (jits)))))
      (with-machines (machines (list :jit (first kinds) :env '("NAME=m0")) (list :jit (second kinds) :env '("NAME=m1"))
                               (list :jit (or (third kinds) nil) :env '("NAME=m2")))
        (let* ((alone (output (first machines) work))
               (sum (subseq alone 0 (position #\Newline alone)))
               (outs (apply #'at-once (mapcar (lambda (m) (lambda () (output m work))) machines))))
          (check (format nil "~s: each computes what it should, with its own environment and files" kinds)
                 (equal outs (loop for i below 3 collect (nl sum (format nil "m~d" i) "name"))))
          ;; A program of each that runs all the time, and is spoken to in turn
          (let* ((cats (mapcar (lambda (m) (machine-command m "cat")) machines))
                 (ins (mapcar #'cmd-stdin-pipe cats)) (outs (mapcar #'cmd-stdout-pipe cats)))
            (mapc #'cmd-start cats)
            (check "programs of each run side by side"
                   (loop for round below 5
                         always (loop for in in ins for out in outs for i from 0
                                      always (let ((line (format nil "~d.~d" round i)))
                                               (tell in line) (string= (nl line) (answer out line))))))
            (machine-close (first machines))
            (check "one is closed: its program ends" (typep (failure (cmd-wait (first cats) :timeout 20)) 'machine-stopped))
            (check "and those of the others go on"
                   (loop for in in (rest ins) for out in (rest outs)
                         always (progn (tell in "still") (string= (nl "still") (answer out "still")))))
            (check "as the machines do" (equal (apply #'at-once (mapcar (lambda (m) (lambda () (output m "cat /tmp/name"))) (rest machines)))
                                               (list (nl "m1") (nl "m2"))))
            (check "nothing reaches another through the closed one"
                   (and (typep (failure (machine-exec (first machines) '("touch" "/tmp/reached"))) 'machine-stopped)
                        (equal (apply #'at-once (mapcar (lambda (m) (lambda () (output m "ls /tmp"))) (rest machines))) (list (nl "name") (nl "name"))))))))
      (check "and all have given back what they held" (null (running-kernels))))))

(deftest test-a-machine-that-ends-by-itself-beside-another "many"
  (let* ((dir (temp-dir "ends")) (image (format nil "~a/disk.img" dir)))
    (with-open-file (s image :direction :output :element-type '(unsigned-byte 8)) (write-sequence (make-octets 65536) s))
    (flet ((opened () (let ((ino (sb-posix:stat-ino (sb-posix:stat image))))
                        (loop for fd below 1000 count (eql ino (ignore-errors (sb-posix:stat-ino (sb-posix:fstat fd))))))))
      (with-machines (machines '() (list :image (writable image)))
        (destructuring-bind (stays panics) machines
          (output panics "true")
          (check "both run, one with a disk" (and (= 2 (length (running-kernels))) (= 1 (opened))))
          (let ((crash (machine-command panics "sh" "-c" "echo c > /proc/sysrq-trigger")))
            (setf (cmd-user crash) "root")
            (failure (cmd-run crash :timeout 60)))
          (check "one panics" (eq :panic (first (result-soon panics))))
          (check "it gives back what it held, though nobody closes it" (wait-for 10 (lambda () (and (= 1 (length (running-kernels))) (zerop (opened))))))
          (check "its disk is free for the next, to write to" (with-test-machine (m :image (writable image)) (string= (output m "echo up") (nl "up"))))
          (check "the other runs on" (string= (output stays "echo on") (nl "on"))))))))

(deftest test-a-disk-is-written-by-one-machine "many"
  (let ((image (format nil "~a/disk.img" (temp-dir "shared"))))
    (with-open-file (s image :direction :output :element-type '(unsigned-byte 8)) (write-sequence (make-octets 65536) s))
    (with-test-machine (m :image image)
      (check "two may read it" (with-test-machine (m2 :image image) (string= (output m2 "echo up") (nl "up"))))
      (check "one that would write to it is refused" (search "another running machine's" (princ-to-string (failure (boot-machine :image (writable image)))))))
    (with-test-machine (m :image (writable image))
      (check "as is any while one writes" (typep (failure (boot-machine :image image)) 'linux-error))
      (check "which goes on" (string= (output m "echo on") (nl "on"))))))

(deftest test-machines-share-one-kernel "many"
  (let* ((dir (temp-dir "kernel")) (copy (format nil "~a/copy.wasm" dir)) (other (format nil "~a/other.wasm" dir)) (cache *cache*)
         (octets (file-octets (default-wasm))))
    (flet ((file (path &rest more)
             (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)) (write-sequence octets s) (write-sequence more s))))
      (file copy)
      (file other 0 2 1 120)            ; an empty custom section more
      (with-test-machine (m)
        (check "the same under another name will do" (with-test-machine (m2 :wasm copy) (string= (output m2 "echo up") (nl "up"))))
        (let ((e (failure (boot-machine :wasm other))))
          (check "another is refused, and both are named" (and (typep e 'linux-error) (search other (princ-to-string e)) (search (princ-to-string *m-path*) (princ-to-string e)) t)))
        (check "a file that is not there too" (typep (failure (boot-machine :wasm (format nil "~a/none.wasm" dir))) 'linux-error))
        (setf cache *cache*)
        (check "another cache is not used meanwhile" (with-test-machine (m2 :cache dir) (and (string= (output m2 "echo up") (nl "up")) (equal cache *cache*))))
        (check "the kernel cannot be loaded anew" (typep (failure (load-kernel)) 'linux-error))
        (check "the first one runs on" (string= (output m "echo on") (nl "on")))))))

(deftest test-machines-compile-functions-at-the-same-time "many"
  ;; Some that every boot calls are not there, nor in the cache
  (let ((gone (loop for i in (first-function-indices) for k from 0 when (zerop (mod k 20)) collect i)) (dir (temp-dir "compile")))
    (check "no machine runs" (null (kernel-busy-p)))
    (mapc #'unload gone)
    (with-changed (compile-to-cache (lambda (f i) (push i **compiles**) (funcall f i))) ; one at a time
      (setf **compiles** '())
      (with-machines (machines (list :cache dir) (list :cache dir) (list :cache dir))
        (check "machines that need the same functions all boot"
               (equal (apply #'at-once (mapcar (lambda (m) (lambda () (output m "echo up"))) machines)) (loop repeat 3 collect (nl "up"))))
        (check "each function was compiled once"
               (and (intersection gone **compiles**) (= (length **compiles**) (length (remove-duplicates **compiles**)))))))
    (mapc #'ensure-compiled gone)))

(deftest test-each-table-has-the-compiled-functions "many"
  (with-test-machine (m) (output m "true"))
  (let* ((slot (1- (limits-min (second (first (module-tables *m*)))))) (i (gethash slot *slot-funcs*)) (a (new-kernel-state)) (b (new-kernel-state)) (c (new-kernel-state)))
    (unload i)
    (dolist (k (list a b c)) (with-state (k) (init-table)))
    (flet ((held (k) (svref (cl-linux.kernel::k-table (ks-cpu0 k)) slot)))
      (with-state (a) (ensure-compiled i))
      (check "who has one compiled has it in its table" (eq (held a) (fdefinition (func-name i))))
      (check "another has its stub yet" (not (eq (held b) (held a))))
      (with-state (b) (ensure-compiled i))
      (check "until it asks" (eq (held b) (held a)))
      (setf (svref (cl-linux.kernel::k-table (ks-cpu0 c)) slot) #'identity)
      (with-state (c) (ensure-compiled i))
      (check "what the JIT has put there stays" (eq (held c) #'identity)))))

(deftest test-closing-one-machine-holds-up-no-other "many"
  (let ((stuck (sb-thread:make-semaphore)) (m (boot-machine)) (spare nil))
    (output m "true")
    (with-state ((machine-state m))
      (spawn-task (make-task :id -12) (lambda () (sb-thread:wait-on-semaphore stuck))))
    (let* ((t0 (get-internal-real-time)) (took nil)
           (closing (sb-thread:make-thread (lambda () (machine-close m) (setf took (- (get-internal-real-time) t0))))))
      (wait-for 5 (lambda () (machine-stopped-p m)))
      (check "while one waits for its tasks another starts, runs and is closed"
             (and (with-test-machine (m2) (string= (output m2 "echo up") (nl "up"))) (null took)))
      (sb-thread:join-thread closing)
      (check "it waits for ten seconds" (< 9 (/ took internal-time-units-per-second) 13))
      (check "and still holds its memory" (and (ks-mem-mapped (machine-state m)) (= 1 (length (running-kernels)))))
      (check "closing it again does not wait" (let ((t0 (get-internal-real-time))) (machine-close m) (< (- (get-internal-real-time) t0) internal-time-units-per-second)))
      (setf spare (length *spare-memory*))
      (sb-thread:signal-semaphore stuck)
      (check "its last task gives it back" (wait-for 5 (lambda () (and (null (running-kernels)) (= (1+ spare) (length *spare-memory*)))))))))

(deftest test-a-machine-is-closed-by-several "many"
  (let ((m (boot-machine)) (closed 0) (spare 0))
    (output m "true")
    (setf spare (length *spare-memory*))
    (add-machine-closer m (lambda () (incf closed)))
    (check "no one fails, and all find it ended"
           (equal '(t t t t) (apply #'at-once (loop repeat 4 collect (lambda () (machine-close m) (null (running-kernels)))))))
    (check "it is given back once" (and (= closed 1) (= (length *spare-memory*) (1+ spare))))))

(deftest test-machines-come-and-go "many"
  (flet ((fds () (loop for fd below 1000 count (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd)))) (jit (i) (nth (mod i (length (jits))) (jits))))
    (sb-ext:gc :full t) (sleep 0.2)
    (let ((before (fds)) (threads nil))
      (flet ((round-of ()
               (apply #'at-once (loop for k below 4
                                      collect (let ((k k))
                                                (lambda ()
                                                  (loop for i below 4
                                                        always (with-test-machine (m :jit (jit (+ i k))) (string= (output m (format nil "echo ~d.~d" k i)) (nl (format nil "~d.~d" k i)))))))))))
        (check "four at a time, one after another" (equal '(t t t t) (round-of)))
        (setf threads (length (sb-thread:list-all-threads)))
        (check "and again" (equal '(t t t t) (round-of)))
        (check "no more threads are made for them" (<= (length (sb-thread:list-all-threads)) (+ threads 15)))
        (check "nothing is held" (and (null (running-kernels)) (<= (length *spare-direct-areas*) 1) (<= (length *spare-memory*) 5)))
        ;; A module that is still being compiled has files open
        (wait-for 60 (lambda () (sb-thread:with-mutex (*jit-lock*) (null *jit-in-hand*))))
        (sb-ext:gc :full t) (sleep 0.2)
        (check "nor files" (<= (fds) before))
        (check "nor is the collector changed" (null *jit-saved-nursery*))))))

(deftest test-machines-of-one-snapshot "many"
  (with-test-machine (m)
    (output m "echo saved > /tmp/state")
    (let ((s (snapshot-in-the-end m)))
      (unwind-protect
           (let ((restored (apply #'at-once (loop repeat 3 collect (lambda () (restore-test-machine s))))))
             (unwind-protect
                  (let ((all (cons m restored)))
                    (check "the saved one and three from it have its files, and then their own"
                           (equal (apply #'at-once (loop for x in all for i from 0
                                                         collect (let ((x x) (i i)) (lambda () (output x (format nil "cat /tmp/state; echo ~d >> /tmp/state; sleep 0.3; cat /tmp/state" i))))))
                                  (loop for i below 4 collect (nl "saved" "saved" (princ-to-string i))))))
               (dolist (r restored) (unless (typep r 'condition) (machine-close r)))))
        (snapshot-close s)))
    (check "it runs on" (string= (output m "echo on") (nl "on")))))

(deftest test-a-host-program-uses-another-machine "many"
  (with-test-machine (inner)
    (let ((run (lambda (p) (say p "~a" (output inner (format nil "echo ~a; hostname -i 2>/dev/null | wc -l" (second (process-args p))))) 0)))
      (with-test-machine (outer :programs (list (make-program :path "/usr/bin/there" :run run)))
        (check "it runs there, and answers here" (string= (output outer "there word | head -1; echo here") (nl "word" "here")))
        (check "several at once" (string= (output outer "for i in 1 2 3; do there $i | head -1 > /tmp/o$i & done; wait; cat /tmp/o1 /tmp/o2 /tmp/o3") (nl "1" "2" "3")))))))

;; A user's own type that hands on to a guest-fs
(defclass wrapped-fs () ((of :initarg :of :reader wrapped-of)))
(defmethod fs-stat ((f wrapped-fs) name) (fs-stat (wrapped-of f) name))
(defmethod fs-read-dir ((f wrapped-fs) name) (fs-read-dir (wrapped-of f) name))
(defmethod fs-open-file ((f wrapped-fs) name) (fs-open-file (wrapped-of f) name))
(defmethod fs-write-file ((f wrapped-fs) name octets perm) (fs-write-file (wrapped-of f) name octets perm))

(defun process-stopped (m fs)
  "Stop the guest process of fs: it answers nothing more."
  (sh m (format nil "kill -STOP ~d" (process-pid (guest-fs-process fs)))))

(deftest test-a-machine-mounts-anothers-files "many"
  ;; TestFSCloseAndMount, and what a mount that can be written does
  (with-test-machine (a)
    (sh a "echo shared > /tmp/note; echo other > /root-note; ln -s tmp /up; mkfifo /tmp/fifo; printf x > \"/tmp/$(printf 'bad\\377')\"
           mkdir /tmp/inner; mount -t tmpfs none /tmp/inner; for i in 1 2 3 4 5 6; do echo inner $i > /tmp/inner/$i; echo outer $i > /tmp/o$i; done
           ln -s \"$(printf 'to\\377')\" /tmp/badlink; seq 400000 > /tmp/big")
    (let* ((fs (machine-fs a :timeout 120)) (sub (guest-fs-sub fs "tmp")))
      (with-test-machine (b :mounts (list (make-mount :path "/mnt/source" :fs sub) (make-mount :path "/mnt/all" :fs fs)
                                          (make-mount :path "/mnt/link" :fs (guest-fs-sub fs "up"))
                                          (make-mount :path "/mnt/ro" :fs sub :read-only t)
                                          ;; Through the fs-* methods alone
                                          (make-mount :path "/mnt/wrapped" :fs (make-instance 'wrapped-fs :of (guest-fs-sub fs "up")))))
        (check "the other machine reads" (string= (output b "cat /mnt/source/note /mnt/all/tmp/note /mnt/link/note /mnt/ro/note /mnt/wrapped/note") (nl "shared" "shared" "shared" "shared" "shared")))
        (check "files of several file systems are told apart"
               (string= (output b "cd /mnt/all; cat root-note tmp/o[1-6] tmp/inner/[1-6]; ls tmp/inner | tr '\\n' ' '; cd /mnt/wrapped; cat o1 inner/1")
                        (output a "cd /; cat root-note tmp/o[1-6] tmp/inner/[1-6]; echo '1 2 3 4 5 6 ' | tr -d '\\n'; cat /tmp/o1 /tmp/inner/1")))
        (check "a listing leaves out names that are not UTF-8" (string= (output b "ls /mnt/source | tr '\\n' ' '") "badlink big fifo inner note o1 o2 o3 o4 o5 o6 "))
        (check "a link's target that is not UTF-8 is refused" (string= (output b "readlink /mnt/source/badlink || echo no") (nl "no")))
        (check "a FIFO cannot be opened, and holds up nothing"
               (string= (output b "cat /mnt/source/fifo 2>/dev/null || echo no; echo x 2>/dev/null > /mnt/source/fifo || echo no; cat /mnt/source/note") (nl "no" "no" "shared")))
        (check "a big file, read" (string= (output b "md5sum < /mnt/source/big") (output a "md5sum < /tmp/big")))
        (sh b "seq 300000 > /tmp/w; cp /tmp/w /mnt/source/w; cmp /tmp/w /mnt/source/w")
        (check "and written" (string= (output b "md5sum < /tmp/w") (output a "md5sum < /tmp/w")))
        (sh b "cd /mnt/source; umask 000; echo one > new; echo two >> new; chmod 4640 new; echo > open; mkdir -m 1777 d; mkdir d/e; touch -d @1000000 d; mv new d/new; ln d/new d/hard; ln -s new d/soft; rm note
               printf 0123456789 > cut; truncate -s 4 cut; printf X | dd of=cut bs=1 seek=2 conv=notrunc 2>/dev/null; rmdir d/e; ! rmdir d 2>/dev/null; ! rm inner 2>/dev/null")
        (check "changes"
               (string= (output a "cd /tmp; cat d/soft cut; echo; stat -c '%a %h %u' d/new; stat -c %a open d; readlink d/soft; ls d | tr '\\n' ' '; ls note 2>/dev/null; stat -c %Y d")
                        (nl "one" "two" "01X3" "640 2 0" "666" "777" "new" (format nil "hard new soft ~a" (string-right-trim '(#\Newline) (output a "stat -c %Y /tmp/d"))))))
        (sh b "touch -d @1000000 /mnt/source/d /mnt/link")
        (check "times" (string= (output a "stat -c %Y /tmp/d /tmp") (nl "1000000" "1000000")))
        (check "a file renamed and removed while it is open" (string= (output b "cd /mnt/source; exec 3<>held; echo a >&3; mv held kept; echo b >&3; cat kept; rm kept; echo c >&3; exec 3>&-; ls kept 2>/dev/null; echo on") (nl "a" "b" "on")))
        (check "what the other adds elsewhere in an open file stays"
               (progn (sh a "printf aaaaaaaaaa > /tmp/both")
                      (sh b "exec 3<>/mnt/source/both; printf B >&3; sleep 0.2; exec 3>&-")
                      (sh a "printf ccc | dd of=/tmp/both bs=1 seek=7 conv=notrunc 2>/dev/null")
                      (sh b "printf B | dd of=/mnt/source/both bs=1 seek=3 conv=notrunc 2>/dev/null")
                      (string= (output a "cat /tmp/both") "BaaBaaaccc")))
        (check "read-only" (string= (output b "echo x 2>/dev/null > /mnt/ro/x || echo no; rm /mnt/ro/big 2>/dev/null || echo no") (nl "no" "no")))
        (check "through the fs-* methods a file can be made" (string= (output b "echo w > /mnt/wrapped/made; cat /mnt/source/made") (nl "w")))
        (check "a directory that is not there cannot be mounted" (typep (failure (boot-machine :mounts (list (make-mount :path "/m" :fs (guest-fs-sub fs "none"))))) 'linux-error))
        (check "nor can a name be that is none" (error-is (failure (guest-fs-sub fs "/tmp")) :invalid))
        (guest-fs-close sub)
        (check "after close" (error-is (failure (fs-open-file fs "tmp/big")) :gone))
        (check "the mounts fail, and the machine goes on" (string= (output b "cat /mnt/source/o1 2>/dev/null || echo no; echo x 2>/dev/null > /mnt/source/o2 || echo no") (nl "no" "no")))
        (check "a closed one cannot be mounted" (typep (failure (boot-machine :mounts (list (make-mount :path "/m" :fs fs)))) 'linux-error))))))

(deftest test-a-mounted-machine-ends "many"
  (flet ((reading (a how)
           "B has the file open and waits for A, whose process does not answer, as A ends."
           (let ((fs (machine-fs a :timeout 120)))
             (with-test-machine (b :mounts (list (make-mount :path "/mnt/a" :fs fs)))
               (sh b "cat /mnt/a/etc/passwd > /dev/null")
               (process-stopped a fs)
               (let ((waiting (sb-thread:make-thread (lambda () (output b "ls /mnt/a/usr 2>/dev/null || echo failed")))))
                 (sleep 0.5)
                 (check "it waits" (sb-thread:thread-alive-p waiting))
                 (check "and the rest goes on" (string= (output b "echo on") (nl "on")))
                 (funcall how a)
                 (check "it fails as the other ends" (equal (sb-thread:join-thread waiting :timeout 30 :default :waits) (nl "failed")))
                 (check "and the machine goes on" (string= (output b "echo on") (nl "on"))))))))
    (with-test-machine (a) (reading a #'machine-close))
    (with-test-machine (a) (reading a (lambda (a)
                                         (let ((crash (machine-command a "sh" "-c" "echo c > /proc/sysrq-trigger")))
                                           (setf (cmd-user crash) "root")
                                           (check "it panics" (error-is (failure (cmd-run crash)) :stopped)))))))
  (with-test-machine (a)
    (let ((fs (machine-fs a :timeout 120)) (b (boot-machine)))
      (machine-close b)
      (setf b (boot-machine :mounts (list (make-mount :path "/mnt/a" :fs fs))))
      (process-stopped a fs)
      (sb-thread:make-thread (lambda () (ignore-errors (machine-exec b '("ls" "/mnt/a/usr")))))
      (sleep 0.3)
      (let ((start (get-internal-real-time)))
        (machine-close b)
        (check "the one that mounts can be closed while it waits" (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))))))

(deftest test-close-a-file-system-that-takes-nothing "many"
  ;; Its process is stopped, and a write fills the connection to it
  (with-test-machine (a)
    (let ((fs (machine-fs a :timeout 120)))
      (with-test-machine (b :mounts (list (make-mount :path "/mnt/a" :fs (guest-fs-sub fs "tmp"))))
        (sh b "echo > /mnt/a/f")
        (process-stopped a fs)
        (let ((writing (sb-thread:make-thread (lambda () (output b "dd if=/dev/zero of=/mnt/a/f bs=128k count=40 2>/dev/null || echo failed"))))
              (big (sb-thread:make-thread (lambda () (failure (fs-write-file fs "tmp/g" (make-array 20000000 :element-type '(unsigned-byte 8)) #o644))))))
          (sleep 1)
          (let ((closing (sb-thread:make-thread (lambda () (guest-fs-close fs) :closed))))
            (check "what waits for it fails once it is closed" (equal (sb-thread:join-thread writing :timeout 30 :default :waits) (nl "failed")))
            (check "a large write too" (error-is (sb-thread:join-thread big :timeout 30 :default nil) :gone))
            (sh a (format nil "kill -CONT ~d" (process-pid (guest-fs-process fs))))
            (check "and the close returns when it goes on" (eq :closed (sb-thread:join-thread closing :timeout 30 :default :waits)))))))))

;;; ---- network_test.go: networks of machines ----

(defun found (m name)
  "The addresses name has for m."
  (remove "" (split-at #\Newline (output m (format nil "nslookup ~a | awk '/^Address/ && !/:53$/ {print $NF}' | sort" name))) :test #'string=))

(defun told-by (m host &optional (port 7000)) (output m (format nil "echo from $(hostname) | nc -w 5 ~a ~d 2>/dev/null; true" host port)))

(defun machine-conns (m) (hash-table-count (vsock-host-conns (ks-vsock (machine-state m)))))

(deftest test-machines-of-a-network-reach-each-other-by-name "join"
  (let ((n (make-machine-network)))
    (with-machines (machines (list :join n :name "db") (list :join n :name "app"))
      (destructuring-bind (db app) machines
        (serve-in-guest db 7000) (serve-in-guest app 7000)
        (loop for (from to want) in `((,app "db" "app") (,db "app" "db") (,app "app" "app") (,app "DB" "app") (,app "db." "app"))
              do (check (format nil "to ~a from ~a" to want) (string= (told-by from to) (nl (format nil "guest heard: from ~a" want)))))
        (check "a port nobody listens at is refused" (search "refused" (output app "wget -O- http://db:7001/ 2>&1; true")))
        (check "a name that is no machine's" (string= (told-by app "other") ""))
        (check "nor does it lead elsewhere" (string= (told-by app "93.184.216.34" 80) ""))
        (with-test-machine (alone) (check "a machine that is not on it finds none" (string= (told-by alone "db") "")))
        (machine-close db)
        (check "one that was closed has left" (and (null (found app "db")) (string= (told-by app "db") "")))
        (with-test-machine (again :join n :name "db")
          (serve-in-guest again 7000)
          (check "and another can take its name" (string= (told-by app "db") (nl "guest heard: from app")))
          (machine-close db)
          (check "which it keeps when the first is closed again" (= 1 (length (found app "db")))))))
    (check "all have left" (null (machine-network-peers n)))))

(deftest test-aliases-name-machines-of-a-network "join"
  (let ((n (make-machine-network)))
    (with-machines (machines (list :join n :name "web-1" :aliases '("web" "my_web.local")))
      (with-machines (more (list :join n :name "web-2" :aliases '("web" "app")) (list :join n :name "app"))
        (destructuring-bind (first second app) (append machines more)
          (serve-in-guest first 7000)
          (let* ((one (found app "web-1")) (two (found app "web-2")) (both (sort (append one two) #'string<)))
            (check "their own names" (and (= 1 (length one)) (= 1 (length two))))
            (check "the alias the two share" (equal (found app "web") both))
            (check "an alias of one" (equal (found app "MY_WEB.local") one))
            (check "a machine's name comes before another's alias" (let ((a (found app "app"))) (and (= 1 (length a)) (not (equal a two)))))
            (check "a connection by an alias" (string= (told-by app "my_web.local") (nl "guest heard: from app")))
            (machine-network-disconnect n first)
            (check "off the network, it is found by none of its names" (and (equal (found app "web") two) (null (found app "web-1")) (null (found app "my_web.local"))))
            (check "nor at its address" (string= (told-by app (first one)) ""))
            (serve-in-guest app 7000)
            (check "but it finds the others" (string= (told-by first "app") (nl "guest heard: from web-1")))
            (machine-network-connect n first)
            (check "and back on it" (equal (found app "web-1") one))
            (with-test-machine (none) (check "one that is not on the network" (typep (failure (machine-network-disconnect n none)) 'linux-error)))
            (with-test-machine (later :join n :name "later" :aliases '("web") :disconnected t)
              (check "one that joins disconnected" (and (null (found app "later")) (= 2 (length (found app "web")))))
              (machine-network-connect n later)
              (check "until it is connected" (= 3 (length (found app "web")))))
            (machine-close first)
            (check "an alias leaves with its machine" (equal (found app "web") two))
            (machine-close second)
            (check "and with the last one" (null (found app "web")))))))))

(deftest test-servers-of-the-process-on-a-network "join"
  (let* ((n (make-machine-network)) (asked nil) (api (machine-network-serve n "api:8080" (lambda (s) (read-line s) (format s "api answers ~a~%" (guest-connection-from s)))))
         (rules (make-network :allow (lambda (d) (push d asked) nil))))
    (with-test-machine (app :join n :name "App" :aliases '("front") :network rules)
      (check "a machine reaches it" (string= (told-by app "api" 8080) (nl "api answers App")))
      (check "another port is refused" (search "refused" (output app "wget -O- http://api:8081/ 2>&1; true")))
      (check "the rules are not asked" (null asked))
      (check "a machine cannot take its name" (typep (failure (new-machine :join n :name "api")) 'linux-error))
      (check "nor it a machine's" (typep (failure (machine-network-serve n "app:9000" #'identity)) 'linux-error))
      (serve-in-guest app 7000)
      (dolist (name '("app" "APP" "front"))
        (with-open-stream (c (machine-network-dial n "tcp" (format nil "~a:7000" name) :timeout 20))
          (format c "from the process~%") (finish-output c)
          (check (format nil "this process reaches the machine as ~a" name) (string= (read-line c) "guest heard: from the process"))))
      (check "nobody listens there" (error-is (failure (machine-network-dial n "tcp" "app:7001" :timeout 20)) :econnrefused))
      (sh app "nc -u -l -p 7002 -e cat & sleep 0.5")
      (with-open-stream (c (machine-network-dial n "udp" "app:7002" :timeout 20))
        (guest-connection-set-timeout c :read 20)
        (datagram-send c (utf8 "datagram"))
        (check "by datagrams too" (equalp (datagram-receive c) (utf8 "datagram"))))
      (machine-network-disconnect n app)
      (check "a machine off the network is not found" (typep (failure (machine-network-dial n "tcp" "app:7000")) 'linux-error))
      (check "but finds the server" (string= (told-by app "api" 8080) (nl "api answers App")))
      (machine-network-connect n app)
      (network-server-close api)
      (check "its name leaves with it" (and (null (found app "api")) (string= (told-by app "api" 8080) "")))
      ;; TestServerOfTheProcessSeesTheEndOfARequest
      (with-network-server (upper n "upper:7" (lambda (s) (let ((in (read-line s))) (guest-connection-set-timeout s :read 60 :write 60) (write-string (string-upcase in) s))))
        (check "it reads to the end, and answers" (string= (output app "printf 'whole request' | nc upper 7") "WHOLE REQUEST"))
        (with-open-stream (c (machine-network-dial n "tcp" "upper:7"))
          (write-string "from lisp" c) (guest-connection-close-write c)
          (check "this process too" (string= (read-line c) "FROM LISP")))))
    (check "all have left" (null (machine-network-peers n)))))

(deftest test-names-of-a-network "join"
  ;; TestNamesOfANetworkAreDockers, TestNetworkNamesAreValidatedBeforeBoot
  (let ((n (make-machine-network)))
    (dolist (name '("my_app-db-1" "db.local"))
      (with-test-machine (m :join n :name name)
        (check (format nil "a machine named ~a" name) (string= (output m (format nil "hostname; nslookup ~a > /dev/null && echo found" name)) (nl name "found")))))
    (with-test-machine (m :join n :name "taken")
      (let ((threads (length (running-kernels))))
        (loop for (what . args) in `(("a name that is taken" :join ,n :name "Taken") ("no name" :join ,n) ("a name with a space" :join ,n :name "a b")
                                     ("a long name" :join ,n :name ,(make-string 64 :initial-element #\a)) ("a name that starts odd" :join ,n :name "-a")
                                     ("a name without a network" :name "lonely") ("an alias with a space" :join ,n :name "spaced" :aliases ("a b"))
                                     ("an empty alias" :join ,n :name "empty" :aliases ("")) ("aliases without a network" :aliases ("lonely"))
                                     ("disconnected from no network" :disconnected t) ("rules in place of a network" :join ,(make-network) :name "a")
                                     ("a name that is a number" :join ,n :name "10"))
              do (check (format nil "~a is refused" what) (typep (failure (apply #'new-machine args)) 'linux-error)))
        (check "none was started, and no name is taken" (and (= threads (length (running-kernels))) (= 1 (length (machine-network-peers n)))))))
    (check "a machine that cannot start has left"
           (and (typep (failure (boot-machine :join n :name "a" :image "/no/such/image")) 'linux-error)
                (typep (failure (boot-machine :join n :name "a" :mounts (list (make-mount :path "/m" :fs (make-instance 'standard-object))))) 'error)
                (null (machine-network-peers n))))))

(deftest test-a-network-of-machines-and-the-rules "join"
  ;; TestMachineOnANetworkReachesNoAddressOfTheRangeWithoutAMember, and that the rules say nothing of the machines
  (let* ((n (make-machine-network)) (asked nil) (lock (sb-thread:make-mutex))
         (rules (make-network :hosts '(("service.test" "192.0.2.1")) :private t
                                  :allow (lambda (d) (sb-thread:with-mutex (lock) (push (connection-string d) asked)) t)
                                  :connect (lambda (d) (sb-thread:with-mutex (lock) (push (connection-string d) asked)) (lambda (s) (write-line "outside" s))))))
    (with-machines (machines (list :join n :name "box" :network rules) (list :join n :name "other"))
      (let ((box (first machines)))
        (serve-in-guest (second machines) 7000)
        (check "a machine is reached" (string= (told-by box "other") (nl "guest heard: from box")))
        (check "an address nobody has is not" (string= (told-by box "198.18.255.254" 80) ""))
        (check "nor by datagrams, and at once" (let ((start (now-seconds))) (output box "echo x | nc -u -w 20 198.18.0.2 7000; true") (< (- (now-seconds) start) 10)))
        (check "and nobody was asked" (null asked))
        (check "what is outside goes as the rules say" (string= (told-by box "service.test" 80) (nl "outside")))
        (check (format nil "which were asked: ~s" asked) (= 3 (length asked)))))))

(defmacro with-carried ((list) &body body)
  "Run body with list the vsock connections that carried one between machines meanwhile."
  (let ((lock (gensym "LOCK")))
    `(let ((,list nil) (,lock (sb-thread:make-mutex)))
       (sb-int:encapsulate 'carry-to-machine 'test (lambda (f s served v tell) (sb-thread:with-mutex (,lock) (push v ,list)) (funcall f s served v tell)))
       (unwind-protect (progn ,@body) (sb-int:unencapsulate 'carry-to-machine 'test)))))

(deftest test-connections-between-machines "join"
  (with-carried (carried)
    (let ((n (make-machine-network)) (fds (count-fds)))
      (with-machines (machines (list :join n :name "a") (list :join n :name "b"))
        (destructuring-bind (a b) machines
          ;; The first connections start the guest's end that takes them
          ;; A server each: one nc has next to no room for connections that wait for it
          (sh a "for i in $(seq 40); do nc -lk -p $((7100+i)) -e sh -c 'read l; echo \"heard $l\"' & done")
          (machine-wait-for a "tcp" "127.0.0.1:7140" :timeout 30)
          (output a "killall forward")
          (check "40 at once" (string= (output b "for i in $(seq 40); do (echo $i | nc a $((7100+i)) > /tmp/r$i) & done; wait; cat /tmp/r* | sort -u | wc -l; rm /tmp/r*") (nl "40")))
          (sh a "seq 1000000 > /tmp/big; nc -lk -p 7001 -e sh -c 'exec 3<&0; md5sum <&3 >> /tmp/sums & cat /tmp/big; wait' &")
          (machine-wait-for a "tcp" "127.0.0.1:7001" :timeout 30)
          (sh a "sleep 0.5; : > /tmp/sums")
          (check "much, both ways at the same time, and the one's end before the other's"
                 (string= (output b "seq 900000 > /tmp/mine; nc a 7001 < /tmp/mine | md5sum") (output a "md5sum < /tmp/big")))
          (check "it all got there" (wait-for 20 (lambda () (string= (output a "cat /tmp/sums") (output b "md5sum < /tmp/mine")))))
          ;; A server that says what it has to at once, and reads what it gets only later
          (sh a "nc -l -p 7002 -e sh -c 'echo early; exec >/dev/null; sleep 11; wc -c > /tmp/late' &")
          (sh b "sleep 0.5; head -c 300000 /dev/zero | nc a 7002 > /tmp/early")
          (check "what was sent to a slow reader gets there" (and (wait-for 30 (lambda () (string= (output a "cat /tmp/late 2>/dev/null; true") (nl "300000")))) (string= (output b "cat /tmp/early") (nl "early"))))
          (flet ((quiet () (wait-for 20 (lambda () (and (zerop (net-carrying (machine-net b))) (zerop (network-connections b)))))))
            (check "nothing is left of them" (quiet))
            ;; That would be a reset, which a program that has all it wants does not notice
            (check "no orderly end was taken for a break" (and (>= (length carried) 42) (notany #'vc-torn carried)))
            (sh b "for i in $(seq 100); do echo $i | nc a 7101; done | wc -l")
            (check "nor of a hundred more" (and (quiet) (>= (length carried) 142) (notany #'vc-torn carried)))
            ;; The one's program dies
            (sh a "nc -l -p 7003 -e sh -c 'cat > /dev/null; echo over > /tmp/over' &")
            (sh b "sleep 0.5; (sleep 100 | nc a 7003) & sleep 1; killall -9 nc sleep")
            (check "a server hears that its client was killed" (wait-for 20 (lambda () (string= (output a "cat /tmp/over 2>/dev/null; true") (nl "over")))))
            (check "and nothing is left" (quiet)))))
      (check "no fd is left" (wait-for 20 (lambda () (<= (count-fds) fds)))))))

(defun broken-off (m host port)
  "A program of m that reads from host's port; a function that waits for what it says at the end."
  (let ((c (machine-command m "sh" "-c" (format nil "nc ~a ~d -e sh -c 'cat > /tmp/got; echo $? >&2' < /dev/null 2>&1; true" host port))) (out (make-obuf)))
    (setf (cmd-stdout c) (obuf-sink out) (cmd-user c) "root")
    (cmd-start c)
    (values (lambda () (cmd-wait c :timeout 40) (obuf-string out)) c)))

(defun ended-by (m script)
  (let ((c (machine-command m "sh" "-c" script)))
    (setf (cmd-user c) "root")
    (failure (cmd-run c :timeout 60))
    (check (format nil "~a ends the machine" script) (wait-for 30 (lambda () (machine-stopped-p m))))))

(deftest test-a-machine-ends-amid-connections-to-another "join"
  (let ((n (make-machine-network)) (fds (count-fds)))
    (loop for (how end) in (list (list "machine-close" #'machine-close)
                                 (list "power off" (lambda (m) (ended-by m "poweroff -f")))
                                 (list "panic" (lambda (m) (ended-by m "echo c > /proc/sysrq-trigger")))
                                 (list "its guest's end is killed" (lambda (m) (output m "killall -9 forward"))))
          do (with-machines (machines (list :join n :name "a") (list :join n :name "b"))
               (destructuring-bind (a b) machines
                 (sh a "nc -l -p 7000 -e sh -c 'echo part; sleep 1000' & sleep 0.5")
                 (let ((said (broken-off b "a" 7000)))
                   (check (format nil "~a: what came before got there" how) (wait-for 20 (lambda () (string= (output b "cat /tmp/got 2>/dev/null; true") (nl "part")))))
                   (funcall end a)
                   (let ((s (funcall said))) (check (format nil "~a: the other sees it break off: ~s" how s) (search "reset" s)))
                   (check (format nil "~a: and goes on" how) (string= (output b "echo on") (nl "on")))
                   (check (format nil "~a: nothing is left" how) (wait-for 20 (lambda () (zerop (net-carrying (machine-net b))))))))))
    ;; The other has said all when it ends, and this one only waits
    (with-machines (machines (list :join n :name "a") (list :join n :name "b"))
      (destructuring-bind (a b) machines
        (sh a "nc -l -p 7000 -e echo part & sleep 0.5")
        (sh b "(sleep 1000 | nc a 7000 > /tmp/got 2> /dev/null &) ; sleep 1")
        (check "one way has ended, and the other goes on" (and (string= (output b "cat /tmp/got") (nl "part")) (= 1 (net-carrying (machine-net b)))))
        (machine-close a)
        (check "it is let go as the machine ends" (wait-for 20 (lambda () (and (zerop (net-carrying (machine-net b))) (zerop (network-connections b))))))))
    ;; The one that connected ends, having said all, while the other says nothing and takes nothing
    (with-machines (machines (list :join n :name "a") (list :join n :name "b"))
      (destructuring-bind (a b) machines
        (sh a "nc -l -p 7000 -e sleep 1000 & nc -l -p 7001 -e sleep 1000 & sleep 0.5")
        (sh b "(echo all | nc a 7000 & head -c 3000000 /dev/zero | nc a 7001 &) > /dev/null 2>&1; sleep 1")
        (let ((net (machine-net b)) (before (machine-conns a)))
          (check "two connections" (= 2 (net-carrying net)))
          (machine-close b)
          (check "the one that waits for an answer is let go" (wait-for 20 (lambda () (zerop (net-carrying net)))))
          (check "on the other machine too" (wait-for 20 (lambda () (<= (machine-conns a) (- before 2))))))))
    (check "no fd is left" (wait-for 20 (lambda () (<= (count-fds) fds))))))

(deftest test-servers-of-the-process-and-their-connections "join"
  (let ((n (make-machine-network)) (fds (count-fds)) (ended (sb-thread:make-semaphore)) (begun (sb-thread:make-semaphore)) (how nil))
    (with-test-machine (m :join n :name "m")
      (with-network-server (s n "lisp:1" (lambda (s) (write-line (read-line s) s)))
        (check "40 at once" (string= (output m "for i in $(seq 40); do (echo $i | nc lisp 1 > /tmp/r$i) & done; wait; cat /tmp/r* | sort -u | wc -l; rm /tmp/r*") (nl "40"))))
      (with-network-server (s n "lisp:1" (lambda (s) (let ((buf (make-octets 65536))) (loop for k = (read-sequence buf s) do (write-sequence buf s :end k) until (< k 65536)))))
        (check "much, there and back" (string= (output m "seq 300000 > /tmp/mine; nc lisp 1 < /tmp/mine | md5sum") (output m "md5sum < /tmp/mine"))))
      (flet ((wait-there (s) (write-line "part" s) (finish-output s) (sb-thread:signal-semaphore begun)
               (unwind-protect (handler-case (setf how (read-line s nil :end)) (error (e) (setf how (type-of e)) (error e))) (sb-thread:signal-semaphore ended))))
        (with-network-server (s n "lisp:1" (lambda (s) (write-line "part" s) (finish-output s) (sleep 1) (close s :abort t)))
          (let ((said (funcall (broken-off m "lisp" 1)))) (check (format nil "a break is one to the guest: ~s" said) (search "reset" said))))
        (with-network-server (s n "lisp:1" (lambda (s) (unwind-protect (handler-case (loop (write-line "more" s)) (error (e) (setf how (type-of e)) (error e))) (sb-thread:signal-semaphore ended))))
          (output m "(nc lisp 1 > /dev/null 2>&1 &); sleep 0.5; killall -9 nc")
          (check "a function hears that its client was killed" (and (sb-thread:wait-on-semaphore ended :timeout 20) (eq how 'connection-closed))))
        (let ((s (machine-network-serve n "lisp:1" #'wait-there)))
          (sh m "(sleep 100 | nc lisp 1 > /dev/null 2>&1 &); true")
          (check "a function runs" (sb-thread:wait-on-semaphore begun :timeout 20))
          (network-server-close s)
          (check "and goes on without its server" (not (sb-thread:wait-on-semaphore ended :timeout 0.5))))
        (machine-close m)
        (check "until the machine is closed" (sb-thread:wait-on-semaphore ended :timeout 20))
        (check (format nil "which is no end: ~s" how) (eq how 'connection-closed))))
    (check "no fd is left" (wait-for 20 (lambda () (<= (count-fds) fds))))))

(deftest test-a-connection-to-a-machine-that-takes-its-time "join"
  (let ((n (make-machine-network)) (asked (sb-thread:make-semaphore)) (gate (sb-thread:make-semaphore)))
    (with-machines (machines (list :join n :name "a") (list :join n :name "b"))
      (destructuring-bind (a b) machines
        (serve-in-guest a 7000)
        (check "once" (string= (told-by b "a") (nl "guest heard: from b")))
        (sb-int:encapsulate 'machine-dial 'test (lambda (f &rest args) (sb-thread:signal-semaphore asked) (sb-thread:wait-on-semaphore gate) (apply f args)))
        (unwind-protect
             (let ((net (machine-net b)) (before (machine-conns a)))
               (sh b "(nc a 7000 > /dev/null 2>&1 &); sleep 0.3; killall -9 nc")
               (check "its program gave up meanwhile" (sb-thread:wait-on-semaphore asked :timeout 10))
               (check "another name is answered meanwhile" (= 1 (length (found b "a"))))
               (sb-thread:signal-semaphore gate)
               (sh b "(nc a 7000 > /dev/null 2>&1 &); sleep 0.3")
               (check "the machine ends meanwhile" (sb-thread:wait-on-semaphore asked :timeout 10))
               (machine-close b)
               (sb-thread:signal-semaphore gate 100)
               (check "nothing is left of either" (wait-for 20 (lambda () (and (zerop (net-carrying net)) (<= (machine-conns a) before))))))
          (sb-int:unencapsulate 'machine-dial 'test)))))
  (let ((n (make-machine-network)))
    (with-test-machine (b :join n :name "b")
      (let ((a nil) (starting (sb-thread:make-thread (lambda () (boot-machine :join n :name "a")))))
        (unwind-protect
             (progn
               ;; Found from its start on: a connection waits for it to boot, and is refused as nobody listens
               (check "a machine that starts is found" (wait-for 30 (lambda () (found b "a"))))
               (check "and refuses" (search "refused" (output b "wget -O- http://a:7000/ 2>&1; true"))))
          (setf a (sb-thread:join-thread starting))
          (machine-close a))))))

(deftest test-a-restored-machine-joins-a-network "join"
  (let ((n (make-machine-network)))
    (with-test-machine (m :join n :name "first")
      (serve-in-guest m 7000)
      (let ((s (snapshot-in-the-end m)))
        (unwind-protect
             (let ((seen :none))
               (sb-int:encapsulate 'name-machine 'test (lambda (f m deadline) (setf seen (named-addresses n "second")) (funcall f m deadline)))
               (unwind-protect
                    (with-restored-test-machine (r s :join n :name "second")
                      (check "it is not found before it is ready" (null seen))
                      (check "its name" (string= (output r "hostname") (nl "second")))
                      (check "its server, found by the other" (string= (told-by m "second") (nl "guest heard: from first")))
                      (check "and the other way" (string= (told-by r "first") (nl "guest heard: from second"))))
                 (sb-int:unencapsulate 'name-machine 'test))
               (check "a name that is taken" (typep (failure (restore-test-machine s :join n :name "first")) 'linux-error)))
          (snapshot-close s))))
    (with-test-machine (m)
      (let ((s (snapshot-in-the-end m)))
        (unwind-protect (check "one without a network cannot join" (typep (failure (restore-test-machine s :join n :name "third")) 'linux-error))
          (snapshot-close s))))
    (check "all have left" (null (machine-network-peers n)))))

(deftest test-jits-of-several-machines "jit"
  (let ((dir (format nil "~a/" (temp-dir "jits"))))
    (setf *jit-cache-dir* dir)
    (forget-jit-memo)
    (unwind-protect
         (with-machines (machines '(:jit t) '(:jit t) '(:jit t))
           (apply #'at-once (mapcar (lambda (m) (lambda () (output m "i=0; while [ $i -lt 20000 ]; do i=$((i+1)); done"))) machines))
           ;; More than a minute on a computer with few processors. Until then there is a file more than what is counted: it is written first
           (check "all is compiled in the end"
                  (wait-for 400 (lambda () (and (every (lambda (m) (zerop (getf (machine-jit-stats m) :pending))) machines)
                                                (sb-thread:with-mutex (*jit-lock*) (null *jit-in-hand*))))))
           (flet ((sum (name) (reduce #'+ machines :key (lambda (m) (getf (machine-jit-stats m) name)))))
             (wait-for 5 (lambda () (= (sum :compiled) (length (jit-fasls dir))))) ; the last one is counted a little later
             (let ((stats (mapcar #'machine-jit-stats machines)))
               (check "each has modules" (every (lambda (s) (plusp (getf s :installed))) stats))
               (check "no module is compiled twice" (= (sum :compiled) (length (jit-fasls dir))))
               (check "what one had compiled the others take" (plusp (sum :memo-hits))))))
      (setf *jit-cache-dir* nil)))
  ;; The queue
  (let ((a (new-kernel-state)) (b (new-kernel-state)) (*jit-queue* (make-array 0 :adjustable t :fill-pointer t)) (*jit-machines* '()) (*jit-in-hand* '()) (*jit-limit* 2))
    (flet ((job (key k) (vector-push-extend (make-jit-job '(lambda ()) key 1999 1 k) *jit-queue*)) (full-p (k) (with-state (k) (jit-queue-full-p))))
      (setf *jit-machines* (list a b))
      (dotimes (i *jit-queue-limit*) (job "x" a))
      (check "one with its share waiting is refused more, another is not" (and (full-p a) (not (full-p b))))
      (setf *jit-machines* (loop repeat 24 collect b))
      (dotimes (i 32) (job "x" b))
      (check "with many machines the shares are smaller" (full-p b))
      (setf (fill-pointer *jit-queue*) 0 *jit-in-hand* (list "x"))
      (job "x" a) (job "y" b)
      (check "what is being compiled is not taken a second time" (and (equal "y" (jit-job-key (next-jit-job))) (null (next-jit-job)) (= 1 (length *jit-queue*))))
      (setf *jit-in-hand* '())
      (check "but then" (equal "x" (jit-job-key (next-jit-job))))))
  ;; A machine that ends while its module is being read
  (with-test-machine (m :jit t)
    (output m "true")
    (with-state ((machine-state m))
      (let* ((table cl-linux.kernel::**table**) (slot (1- (length table))) (before nil))
        (with-changed (jit-module-form (lambda (f bytes) (declare (ignore f bytes)) (stop-jit) (setf before (svref table slot)) '(lambda ())))
          (check "its module is refused" (= -1 (jit-host-compile 4096 100 slot 0))))
        (check "and nothing is left of it" (and (eq before (svref table slot)) (zerop (getf (jit-stats) :pending)) (zerop (hash-table-count *jit-slots*))))))))

;;; ---- Several processors (go-linux's internal/kernel/smp_test.go). Without TEST_CPUS there is one ----

(deftest test-processors-run-programs-at-once "cpus"
  (with-test-machine (m)
    (check "the guest has as many as it was given"
           (equal (format nil "~d~%0~[~:;-~:*~d~]~%" *processors* (1- *processors*)) (output m "nproc; cat /sys/devices/system/cpu/online")))
    (let ((times (output m (format nil "stat() { grep '^cpu[0-9]' /proc/stat | while read -r cpu user rest; do echo $user; done; }
before=$(stat)
for j in $(seq ~d); do (i=0; while [ $i -lt ~d ]; do i=$((i+1)); done) & done; wait
echo $before; stat" *processors*
                                   ;; Long enough for the ticks that are counted
                                   (if (equal (sb-posix:getenv "LINUX_TEST_JIT") "direct") 30000 3000)))))
      (with-input-from-string (in times)
        (let ((before (loop repeat *processors* collect (read in nil -1))) (after (loop repeat *processors* collect (read in nil -1))))
          (check (format nil "and each runs some of as many busy programs: ~s, then ~s" before after) (every #'< before after)))))))

(deftest test-machine-closed-at-any-moment "cpus"
  ;; While its processors start, and while programs run on all of them
  (loop for i below 12
        do (let* ((m (boot-machine)) (state (machine-state m)) (start nil)
                  (c (machine-command m "sh" "-c" "for k in 1 2 3 4; do (while :; do echo $k | cat >/dev/null; done) & done; while :; do /bin/true; done")))
             (when (oddp i) (cmd-start c))
             (sleep (* i 0.06))
             (check (format nil "close ~d: it ran" i) (null (ks-result state)))
             (setf start (now-seconds))
             (machine-close m)
             (check (format nil "close ~d: in time, and nothing is left" i)
                    (and (< (- (now-seconds) start) 9) (zerop (ks-busy-workers state)) (null (ks-mem-mapped state)))))))

;; go-linux's TestCrossCPUInstructionsHold: what an instruction does for the other processors (tools/smpguest)
(defun guest-program (directory)
  "The Go program in directory for the guest, as octets, or nil if there is no go command."
  (let* ((out (format nil "~a/program" (temp-dir "go")))
         (p (handler-case
                (sb-ext:run-program "/usr/bin/env" (list "GO111MODULE=off" "GOTOOLCHAIN=local" "GOOS=linux" "GOARCH=arm64" "CGO_ENABLED=0" "GOFLAGS="
                                                         "go" "build" "-trimpath" "-ldflags=-s -w" "-o" out ".")
                                    :directory directory :output *standard-output* :error :output)
              (error () nil))))
    (case (if p (sb-ext:process-exit-code p) 127)
      (0 (with-open-file (in out :element-type '(unsigned-byte 8))
           (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence octets in) octets)))
      (127 nil)                         ; env finds no go
      (t (error "go could not build ~a" directory)))))

(deftest test-instructions-hold-across-processors "cpus"
  (let ((program (and (> *processors* 1)
                      (guest-program (format nil "~a../tools/smpguest/" (directory-namestring (or *load-truename* *default-pathname-defaults*)))))))
    (cond ((= *processors* 1))          ; nothing goes on at the same time
          ((null program) (incf *skipped*) (format t "~&skip: no go command to build the guest's program~%"))
          (t (with-test-machine (m)
               (multiple-value-bind (out err code)
                   ;; A lock that is none may also leave it running for ever
                   (handler-case (machine-run m '("sh" "-c" "cat > /tmp/smpguest && chmod +x /tmp/smpguest && /tmp/smpguest") :timeout 120
                                                :input program :output :string :error-output :string :ignore-error-status t)
                     (deadline-exceeded () (values "" "it did not end" nil)))
                 (check (format nil "every update arrives, and no order is broken: ~s ~s" out err)
                        (and (eql code 0) (equal out (nl (format nil "ok ~d" *processors*)))))))))))

(deftest test-appends-while-another-processor-asks-for-the-size "cpus"
  ;; fix-sizes in src/fix.lisp: what the server said of a file's size was set after a write on another processor had changed it. The
  ;; moment before it is set is made longer here; otherwise it took no round of many
  (jits)                                ; the kernel is loaded
  (when (> *processors* 1)
    (let ((root (temp-dir "sizes")) (set-sizes (func-name (kernel-function-index "v9fs_stat2inode_dotl"))) (called (list 0)))
      (with-test-host-dir (d root)
        (with-test-machine (m :mounts (list (make-mount :path "/h" :fs d)))
          (sb-int:encapsulate set-sizes 'test (lambda (f &rest arguments) (unless (zerop (logand 2 (third arguments))) (sb-ext:atomic-incf (car called))) (sleep 0.002) (apply f arguments)))
          (unwind-protect
               (loop for i below 6
                     do (check (format nil "round ~d: no line is lost" i)
                               (string= (sh m "cd /h; rm -f f stop; : > f
for s in 1 2 3; do (while [ ! -e stop ]; do stat -c %s f f f f f f f f; done) > /dev/null & done
for w in 1 2; do (i=0; while [ $i -lt 200 ]; do echo $w$i >> f; i=$((i+1)); done) & eval w$w=$!; done
wait $w1 $w2; : > stop; wait; tr -d '\\0' < f | grep -c .")
                                        (nl "400"))))
            (sb-int:unencapsulate set-sizes 'test))
          (check (format nil "the size was asked for meanwhile, ~d times" (car called)) (<= 12 (car called))))))))

(dolist (f *temp-files*) (ignore-errors (delete-file f)))
(dolist (dir *temp-dirs*) (ignore-errors (uiop:delete-directory-tree (pathname dir) :validate t)))

;; This thread and those of the pool never had one: whoever asks for it there took it for a machine's (state-test.lisp)
(check "nothing was written to the state that is nobody's"
       (and (nobodys-state-untouched-p) (nobodys-direct-state-untouched-p)))

(when (> *processors* 1)
  (check (format nil "all machines had ~d processors~@[, not ~{~d~^, ~}~]" *processors* *fewer*) (null *fewer*))
  ;; Linux started it, and did not wait any longer
  (finish-output *console-log*)
  (let ((late (with-open-file (in (pathname *console-log*) :external-format :latin-1)
                (loop for line = (read-line in nil) while line when (search "did not come up" line) collect (string-trim '(#\Return) line)))))
    (check (format nil "and each came up in time~@[, not ~{~a~^; ~}~]" late) (null late))))

;; One that is not would pass, with nothing run
(let ((unknown (set-difference *selected* *groups* :test #'string=)))
  (when unknown (check (format nil "LINUX_TEST names groups that are there, not ~{~a~^, ~}" unknown) nil)))

(format t "~&linux: ~d/~d passed~:[~*~;, ~d tests skipped~]~%" (- *checks* *fails*) *checks* (plusp *skipped*) *skipped*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
