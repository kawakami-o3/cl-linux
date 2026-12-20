;;;; Tests of the public API: the same checks as go-linux's linux_test.go, cmd_errors_test.go, signal_test.go,
;;;; and the parts of machine_errors_test.go and image_test.go on the base system (no network, mounts, host
;;;; programs, FS or OCI images yet). Each test boots its own machine and closes it: one runs at a time.
;;;;
;;;;   UNKERNEL_WASM=... GO_LINUX_GUEST_END=.../guest.linux-arm64 \
;;;;     sbcl --non-interactive --load scripts/load.lisp --load tests/linux-test.lisp
;;;;
;;;; LINUX_TEST picks tests by name (comma-separated, e.g. "exec,copy"); unset runs them all.
;;;; LINUX_TEST_IMAGE names a distribution image (go-linux's testdata/alpine.erofs) for
;;;; TestImageBootsWithItsDefaultUser; unset skips it. The kernel's console goes to $TMPDIR/linux-test-console.log.
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (if ,form
                            (format t "~&ok   ~a~%" ,name)
                            (progn (incf *fails*) (format t "~&FAIL ~a~%" ,name)))
            (error (e) (incf *fails*) (format t "~&FAIL ~a: ~a~%" ,name e)))
          (finish-output)))

(defmacro failure (form)
  "The condition form signals, or nil."
  `(handler-case (progn ,form nil) (error (e) e)))

(defun str (octets) (from-utf8 octets))
(defun nl (&rest lines) (format nil "~{~a~%~}" lines))

(defparameter *console-log*
  (open (format nil "~a/linux-test-console.log" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
        :direction :output :if-exists :supersede))

(defun boot-machine (&rest args &key (memory-bytes (* 128 1024 1024)) &allow-other-keys)
  ;; The caller's arguments first: with apply, the first occurrence of a keyword wins.
  (apply #'new-machine (append args (list :memory-bytes memory-bytes :console *console-log*))))

(defmacro with-machine ((m &rest args) &body body)
  `(let ((,m (boot-machine ,@args)))
     (unwind-protect (progn ,@body) (machine-close ,m))))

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

(defmacro deftest (name key &body body)
  `(progn
     (defun ,name () ,@body)
     (when (or (null *selected*) (member ,key *selected* :test #'string=))
       (format t "~&--- ~a~%" ',name)
       (handler-case (,name)
         (error (e) (incf *fails*) (format t "~&FAIL ~a stopped: ~a~%" ',name e))))))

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
  (with-machine (m)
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
        do (with-machine (m :randomize-addresses randomize)
             (check (format nil "RandomizeAddresses ~a" randomize)
                    (string= (exec-result-stdout (machine-exec m '("cat" "/proc/sys/kernel/randomize_va_space")))
                             (nl want))))))

(deftest test-process-policy-and-command-overrides "exec"
  (with-machine (m :env '("COLOR=red" "SHAPE=round") :work-dir "/tmp")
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
       (with-machine (m)
         (check "the guest's environment has no host variable"
                (not (search "GO_LINUX_HOST_SECRET" (exec-result-stdout (machine-exec m '("env")))))))
    (sb-posix:unsetenv "GO_LINUX_HOST_SECRET")))

(deftest test-timeout-hangs-the-program-up "exec"
  (with-machine (m :exec-timeout 3)
    (machine-exec m '("true"))
    (let* ((start (now-seconds))
           (e (failure (machine-exec m '("sh" "-c" "while :; do :; done")))))
      (check "a busy program under a 3s timeout is a deadline error" (error-is e :deadline))
      (check "the timeout takes effect within 30s" (< (- (now-seconds) start) 30)))
    (check "the hung-up program is gone"
           (string= (exec-result-stdout (machine-exec m '("sh" "-c" "sleep 0.2; ps | grep -c '[w]hile :'")))
                    (nl "0")))))

(deftest test-output-limit "exec"
  (with-machine (m :max-exec-output-bytes 1000)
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
  (with-machine (m :user "root")
    (check "a program that powers the guest off is stopped"
           (error-is (failure (machine-exec m '("sh" "-c" "sleep 0.1; poweroff -f") :timeout 60)) :stopped))
    (check "Exec after the guest powered off is stopped"
           (error-is (failure (machine-exec m '("true") :timeout 60)) :stopped))))

(deftest test-image-boots-with-its-default-user "image"
  (let ((path (sb-ext:posix-getenv "LINUX_TEST_IMAGE")))
    (if (not (and path (plusp (length path))))
        (format t "~&skip TestImageBootsWithItsDefaultUser: LINUX_TEST_IMAGE is unset~%")
        (with-machine (m :image (open-image-file path))
          (check "default user and distribution"
                 (string= (exec-result-stdout (machine-exec m '("sh" "-c" "id -un; . /etc/os-release; echo $ID")))
                          (nl "user" "alpine")))
          (let ((c (machine-command m "sh" "-c" "echo changed > /etc/go-linux-test && cat /etc/go-linux-test")))
            (setf (cmd-user c) "root")
            (check "a write to the root file system" (string= (run-to-string c) (nl "changed"))))))))

(deftest test-cmd-outputs-and-pipes-as-os-exec "cmd"
  (with-machine (m)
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
  (with-machine (m)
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
  (with-machine (m)
    (let* ((c (machine-command m "sh" "-c" "echo to stdout; echo to stderr >&2"))
           (err (cmd-stderr-pipe c)))
      (cmd-start c)
      (check "the standard error" (string= (str (bpipe-read-all err)) (nl "to stderr")))
      (check "the program" (null (cmd-wait c))))))

(deftest test-exit-error-names-the-signal "cmd"
  (with-machine (m)
    (let ((e (failure (cmd-run (machine-command m "sh" "-c" "kill -KILL $$")))))
      (check "a killed program"
             (and (typep e 'exit-error) (= (exit-error-code e) -1) (= (exit-error-signal e) 9)
                  (string= (princ-to-string e) "signal: SIGKILL"))))))

(deftest test-stdin-pipe-closed-at-the-end-is-no-failure "cmd"
  (with-machine (m)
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
  (with-machine (m)
    (check "a command of 70000 bytes is E2BIG"
           (error-is (failure (cmd-run (machine-command m "echo" (make-string 70000 :initial-element #\a)))) :e2big))))

;;; ---- machine_errors_test.go: failures of the machine ----

(deftest test-kernel-panic-stops-the-machine "stop"
  (with-machine (m)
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
  (with-machine (m)
    (loop for (name want) in (list (list "" :not-exist)
                                   (list (format nil "/tmp/a~cb" (code-char 0)) :invalid)
                                   (list (concatenate 'string "/" (make-string 5000 :initial-element #\a)) :enametoolong))
          do (check (format nil "CopyTo of ~a" want) (error-is (failure (machine-copy-to m name #())) want))
             (check (format nil "CopyFrom of ~a" want) (error-is (failure (machine-copy-from m name)) want)))))

(deftest test-copy-error-number-is-the-exit-code-above-its-base "copy"
  (with-machine (m)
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
  (with-machine (m)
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
  (with-machine (m)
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

(defun wait-for (buf text limit)
  (loop with deadline = (+ (now-seconds) limit)
        while (< (now-seconds) deadline)
        do (when (search text (obuf-string buf)) (return t))
           (sleep 0.01)))

(deftest test-program-on-a-terminal "terminal"
  (with-machine (m)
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
               (check (format nil "after ~s the terminal shows ~s" line until) (wait-for screen until 10))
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

(defmacro with-host-dir ((d path) &body body)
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
    (with-host-dir (d root)
      (with-machine (m :mounts (list (make-mount :path "/mnt/host" :fs d)))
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

(deftest test-host-dir-mount-keeps-the-guest-inside-the-directory "mount"
  (let* ((outside (temp-dir "outside"))
         (root (format nil "~a/shared" outside)))
    (host-file outside "secret" "host secret")
    (ensure-directories-exist (format nil "~a/" root))
    ;; Links out of the directory, made on the host and by the guest.
    (sb-posix:symlink (format nil "~a/secret" outside) (format nil "~a/absolute" root))
    (sb-posix:symlink ".." (format nil "~a/up" root))
    (with-host-dir (d root)
      (with-machine (m :mounts (list (make-mount :path "/mnt/host" :fs d)))
        (dolist (script '("cat /mnt/host/absolute" "cat /mnt/host/up/secret" "cat /mnt/host/../secret"
                          "ln -s ../secret /mnt/host/mine && cat /mnt/host/mine"))
          (let ((r (machine-exec m (list "sh" "-c" script) :timeout 120)))
            (check (format nil "~a does not reach the host's file" script)
                   (and (/= 0 (exec-result-exit-code r)) (not (search "host secret" (exec-result-stdout r)))))))))))

(deftest test-read-only-mount-refuses-changes "mount"
  (let ((root (temp-dir "ro")))
    (host-file root "file" "kept")
    (with-host-dir (d root)
      (with-machine (m :mounts (list (make-mount :path "/ro" :fs d :read-only t)))
        (check "the guest reads" (string= (sh m "cat /ro/file") "kept"))
        (dolist (script '("echo x > /ro/file" "echo x > /ro/new" "rm /ro/file" "mkdir /ro/dir" "mv /ro/file /ro/other"))
          (check (format nil "~a fails on a read-only mount" script)
                 (/= 0 (exec-result-exit-code (machine-exec m (list "sh" "-c" script) :timeout 120)))))))
    (check "the host file is kept" (string= (host-content (format nil "~a/file" root)) "kept"))
    (check "the host directory is unchanged" (equal (host-names root) '("file")))))

(deftest test-iofs-mount-is-read-only-without-write-methods "mount"
  (with-machine (m :mounts (list (make-mount :path "/data" :fs (map-fs "a.txt" (nl "alpha") "dir/b.txt" (nl "beta")))))
    (check "the guest sees the file system"
           (string= (sh m "cat /data/a.txt /data/dir/b.txt && ls /data") (nl "alpha" "beta" "a.txt" "dir")))
    (let ((r (machine-exec m '("sh" "-c" "echo x > /data/new") :timeout 120)))
      (check "a write fails as read-only"
             (and (/= 0 (exec-result-exit-code r)) (search "Read-only" (exec-result-stderr r)))))))

(deftest test-iofs-mount-writes-through-standard-methods "mount"
  (let ((fs (make-instance 'mem-fs :files (make-hash-table :test 'equal))))
    (fs-write-file fs "seed.txt" (utf8 (nl "seed")) #o644)
    (with-machine (m :mounts (list (make-mount :path "/work" :fs fs)))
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
    (with-host-dir (d root)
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

(dolist (dir *temp-dirs*) (ignore-errors (uiop:delete-directory-tree (pathname dir) :validate t)))

(format t "~&linux: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
