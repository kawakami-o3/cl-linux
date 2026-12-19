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

(format t "~&linux: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
