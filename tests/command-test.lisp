;;;; Tests of the command cl-linux: its options, and roswell/cl-linux.ros run as a process, with a stand-in for ros, as a shell runs it (the
;;;; cases of go-linux's cmd/golinux tests, and more). Needs what tests/oci-test.lisp needs.
;;;;   sbcl --non-interactive --load scripts/load.lisp --eval '(asdf:load-system "cl-linux/oci")' --load tests/command-test.lisp
;;;; COMMAND_TEST=unit leaves out what runs machines.
(in-package :cl-linux)
(asdf:load-system "cl-linux/command")

(defvar *fails* 0)
(defvar *checks* 0)
(defvar *lock* (sb-thread:make-mutex :name "checks"))
(defun expect (name got want)
  (sb-thread:with-mutex (*lock*)
    (incf *checks*)
    (if (equalp got want)
        (format t "~&ok   ~a~%" name)
        (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want)))
    (finish-output)))

(defun to (address &key (port 443) names) (make-destination :protocol :tcp :address address :port port :names names))
(defun permits (network d) (network-permits-p network d))
(defparameter *public* "93.184.216.34")

;;; ---- Options ----

(defun sort-pairs (plist) (sort (loop for (k v) on plist by #'cddr collect (list k v)) #'string< :key #'first))
(flet ((of (fn &rest args)
         (let* ((said (make-string-output-stream)) (value (let ((*error-output* said)) (catch 'cl-linux/command::leave (apply fn args)))))
           (if (eql value 2) (list 2 (plusp (length (get-output-stream-string said)))) value)))
       (options (&rest argv) (multiple-value-list (cl-linux/command::read-options argv '(:env :terminal :interactive :memory :entrypoint :publish)))))
  (loop for (argv want) in '((("-e" "A=1" "-eB=2" "-e=C=3" "--env" "D=4" "--env=E=5" "i") ((:env ("A=1" "B=2" "C=3" "D=4" "E=5")) ("i")))
                             (("-it" "i" "-t") ((:interactive t :terminal t) ("i" "-t"))) (("-tie" "A=1" "i") ((:terminal t :interactive t :env ("A=1")) ("i")))
                             (("-p8080:80" "i") ((:publish ("8080:80")) ("i"))) (("-m64" "--entrypoint=" "i") ((:memory 64 :entrypoint "") ("i")))
                             (("-t" "--" "-i") ((:terminal t) ("-i"))) (("" "-i") (nil ("" "-i"))))
        do (expect (format nil "options ~s" argv) (let ((got (apply #'options argv))) (list (sort-pairs (first got)) (second got))) (list (sort-pairs (first want)) (second want))))
  (loop for argv in '(("-") ("-x") ("-tx" "i") ("--tty=1") ("--env") ("-e") ("-m" "1g") ("-m" "") ("--nothing" "i") ("-u" "me" "i"))
        do (expect (format nil "no options: ~s" argv) (of (lambda () (apply #'options argv))) '(2 t)))
  (loop for (spec want) in '(("8080:80" ("tcp" "127.0.0.1:8080" "127.0.0.1:80")) ("0:80/udp" ("udp" "127.0.0.1:0" "127.0.0.1:80")) ("0.0.0.0:53:53/tcp" ("tcp" "0.0.0.0:53" "127.0.0.1:53"))
                             ("localhost:1:65535" ("tcp" "localhost:1" "127.0.0.1:65535")) ("80" (2 t)) ("" (2 t)) (":80" (2 t)) ("80:" (2 t)) ("80:0" (2 t)) ("65536:80" (2 t)) ("80:65536" (2 t))
                             ("80:80/sctp" (2 t)) (":80:80" (2 t)) ("[::1]:80:80" (2 t)) ("a.test:80:80" (2 t)) ("1.2.3.256:80:80" (2 t)) ("-1:80" (2 t)) ("+1:80" (2 t)))
        do (expect (format nil "-p ~a" spec) (of #'cl-linux/command::parse-port spec) want))
  (let ((here (string-right-trim "/" (sb-posix:getcwd))))
    (loop for (spec want) in `(("/a:/b" ("/a" "/b" nil)) ("/a:/b:ro" ("/a" "/b" t)) ("/a:/b:rw" ("/a" "/b" nil)) (".:/b" (,(format nil "~a/." here) "/b" nil)) ("..:/b" (,(format nil "~a/.." here) "/b" nil))
                               ("./a[1]:/b" (,(format nil "~a/./a[1]" here) "/b" nil)) ("name:/b" (2 t)) ("/a" (2 t)) ("/a:b" (2 t)) (":/b" (2 t)) ("" (2 t)) ("/a:/b:z" (2 t)) ("/a:/b:ro:x" (2 t)) (".a:/b" (2 t)))
          do (expect (format nil "-v ~a" spec) (of #'cl-linux/command::parse-volume spec) want)))
  (sb-posix:setenv "COMMAND_TEST_SET" "its value" 1)
  (expect "-e" (of #'cl-linux/command::parse-env '("A=1" "COMMAND_TEST_SET" "COMMAND_TEST_UNSET" "B=" "C=a=b")) '("A=1" "COMMAND_TEST_SET=its value" "B=" "C=a=b"))
  (expect "-e without a name" (of #'cl-linux/command::parse-env '("=1")) '(2 t)))

(flet ((said (&rest argv) (let ((*error-output* (make-broadcast-stream))) (cl-linux/command:run argv))))
  (loop for argv in '(() ("x") ("-o" "") ("-o") ("-t" "i") ("-o" "f" "-t") ("-o" "f" "-p" "80" "i") ("-o" "f" "-v" "x" "i") ("-o" "f" "-e" "" "i") ("-o" "f" "--allow" ":1" "i")
                      ("-o" "f" "--jit" "off" "i") ("-o" "f" "--entrypoint" "" "i") ("-o" "/" "i") ("-o" "f" "--user"))
        do (expect (format nil "wrong: bundle ~{~s~^ ~}" argv) (apply #'said "bundle" argv) 2)))

(let ((*built-in-kernel* nil) (*m-path* "a file") (variable (sb-posix:getenv "CL_LINUX_CACHE")) (wasm (default-wasm)))
  (flet ((own () (let ((d (default-cache wasm))) (and (search (format nil "-sbcl-~a/" (lisp-implementation-version)) d) t))))
    (unwind-protect
         (progn
           (sb-posix:unsetenv "CL_LINUX_CACHE")
           (expect "the usual cache is this SBCL's" (own) t)
           (sb-posix:setenv "CL_LINUX_CACHE" "/some/where" 1)
           (let ((d (default-cache wasm)))
             (expect "CL_LINUX_CACHE: a place of its own there" (list (own) (search "/some/where/" d)) '(t 0))
             (expect "which a cache in it is" (cache-in d wasm) d)
             (expect "another for another layout of the state, translator and kernel"
                     (list (equal d (let ((cl-linux.kernel::*k-layout* "0")) (default-cache wasm))) (equal d (let ((*translator-version* "0")) (default-cache wasm)))
                           (equal d (default-cache (namestring *load-truename*))))
                     '(nil nil nil))
             (expect "a cache of any form" (mapcar (lambda (c) (let ((in (cache-in c wasm))) (subseq in 0 (search (kernel-digest wasm) in)))) '("a/b" "a/b/" #p"a/b/" "" "/"))
                     '("a/b/" "a/b/" "a/b/" "./" "/"))
             (when *m*
               (let ((*m-path* "/gone.wasm"))
                 (expect "of the kernel that is loaded, whatever its file is now" (search (module-digest) (default-cache "/gone.wasm")) (length "/some/where/")))))
           (when *m*
             (setf *built-in-kernel* t *m-path* wasm)
             (expect "a program's own kernel has a place of its own there" (list (own) (search "/some/where/" (default-cache wasm))) '(t 0))))
      (if variable (sb-posix:setenv "CL_LINUX_CACHE" variable 1) (sb-posix:unsetenv "CL_LINUX_CACHE")))))

(flet ((command (name &rest args) (apply (find-symbol name :cl-linux/command) args))
       (quietly (f) (let* ((*error-output* (make-string-output-stream)) (code (funcall f))) (list code (get-output-stream-string *error-output*)))))
  (let ((n (command "NETWORK" '(:allow ("a.test:443") :allow-private ("192.168.1.10:5432")))))
    (expect "--allow and --allow-private"
            (list (permits n (to *public* :names '("a.test"))) (permits n (to *public* :names '("a.test") :port 80)) (permits n (to "192.168.1.10" :port 5432)) (permits n (to "192.168.1.10" :port 22))
                  (permits n (to "192.168.1.11" :names '("a.test"))))
            '(t nil t nil nil)))
  (expect "neither: no network" (command "NETWORK" '(:memory 1)) nil)
  (expect "options, and what is after them"
          (multiple-value-list (command "READ-OPTIONS" '("--allow" "a" "--memory" "64" "--allow" "b" "--" "--allow" "c") '(:allow :memory)))
          '((:memory 64 :allow ("a" "b")) ("--allow" "c")))
  (expect "a program's own options" (nth-value 1 (command "READ-OPTIONS" '("ls" "--allow") '(:allow))) '("ls" "--allow"))
  (loop for (argv said) in '((("--allow") "usage:") (("--allow" "a.test") "usage:") (("--memory" "x" "true") "usage:") (("--timeout" "-1" "true") "usage:") (("--no-such" "x" "true") "usage:")
                             (("-t" "--timeout" "3" "sh") "usage:") (("console" "--user" "x") "usage:") (("console" "ls") "usage:") (() "usage:")
                             (("--allow" "a..b" "true") "\"a..b\" is not a pattern") (("--allow" "192.168.1.1" "true") "--allow-private")
                             (("--allow-private" "127.0.0.1:80" "true") "never reaches") (("console" "--allow" "*.") "is not a pattern"))
        do (destructuring-bind (code text) (quietly (lambda () (command "RUN" argv)))
             (expect (format nil "wrong: ~s" argv) (list code (and (search said text) t)) '(2 t))))
  ;; What the library is asked to do, and the exit code
  (let ((asked nil) (stopped '(:halt)) (code 5) (signal 0))
    (flet ((note (name) (lambda (f &rest args) (declare (ignore f)) (push (cons name (mapcar (lambda (a) (if (network-p a) (length (network-allow a)) a)) args)) asked)))
           (plist (name args) (rest (find name args :key #'first))))
      (macrolet ((standing-in ((&rest names) &body body)
                   `(unwind-protect (progn ,@(loop for (n value) in names collect `(let ((note (note ',n))) (sb-int:encapsulate ',n 'test (lambda (f &rest args) (apply note f args) ,value)))) ,@body)
                      ,@(loop for (n) in names collect `(sb-int:unencapsulate ',n 'test)))))
        (standing-in ((new-machine :m) (machine-close nil) (machine-shell 7) (run-console stopped)
                      (machine-exec (make-exec-result :exit-code code :signal signal :stdout "out" :stderr "err")))
          (let* ((out (make-string-output-stream))
                 (r (let ((*standard-output* out)) (quietly (lambda () (command "RUN" '("--image" "i" "--memory" "64" "--user" "u" "--timeout" "9" "--allow" "a.test" "ls" "-l"))))))
                 (new (plist 'new-machine asked)))
            (expect "a program" (list r (get-output-stream-string out)) '((5 "err") "out"))
            (expect "its machine" (list (getf new :image) (getf new :memory-bytes) (getf new :user) (getf new :network) (plist 'machine-exec asked) (plist 'machine-close asked))
                    (list "i" (* 64 1024 1024) "u" 1 '(:m ("ls" "-l") :timeout 9) '(:m))))
          (setf signal 9 asked nil)
          (expect "one that a signal ended" (first (let ((*standard-output* (make-broadcast-stream))) (quietly (lambda () (command "RUN" '("ls")))))) 137)
          (expect "no network without --allow" (getf (plist 'new-machine asked) :network :none) nil)
          (setf asked nil)
          (expect "a terminal" (list (command "RUN" '("-t" "--user" "u" "sh")) (plist 'machine-shell asked)) '(7 (:m :program ("sh") :user "u" :terminal t)))
          (setf asked nil)
          (expect "the console" (let ((code (command "RUN" '("console" "--image" "i" "--memory" "64" "--timeout" "9" "--allow" "a.test" "--allow-private" "10.0.0.1"))) (a (plist 'run-console asked)))
                                  (list code (getf a :image) (getf a :memory-bytes) (getf a :timeout) (getf a :network))) (list 0 "i" (* 64 1024 1024) 9 2))
          (expect "how it ends" (loop for why in '((:timeout) (:panic "x") (:error) (:escape)) do (setf stopped why) collect (command "RUN" '("console"))) '(124 1 1 0))
          (setf stopped '(:timeout))
          (expect "main's exit code" (block quit (sb-ext:without-package-locks (sb-int:encapsulate 'uiop:quit 'test (lambda (f &optional c &rest r) (declare (ignore f r)) (return-from quit c))))
                                       (unwind-protect (command "MAIN" "console") (sb-int:unencapsulate 'uiop:quit 'test))) 124)))))
  (expect "an error that is not a linux-error" (first (quietly (lambda () (let ((*m-path* nil)) (let ((kernel (sb-posix:getenv "UNKERNEL_WASM"))) (sb-posix:setenv "UNKERNEL_WASM" "/nowhere/to.wasm" 1) (unwind-protect (command "RUN" '("true")) (sb-posix:setenv "UNKERNEL_WASM" kernel 1))))))) 1))

;;; ---- The kernel and the guest's end, if they are missing ----
(let ((home (format nil "~a/command-fetch-~a" (string-right-trim "/" (or (sb-posix:getenv "TMPDIR") "/tmp")) (random-hex 6)))
      (was (loop for v in '("XDG_CACHE_HOME" "UNKERNEL_WASM" "GO_LINUX_GUEST_END") collect (cons v (sb-posix:getenv v))))
      (terminal t) (fetched 0) (*built-in-kernel* nil) (*guest-end-bytes* nil))
  (flet ((answered (input &rest argv)
           "The exit code, whether anything was fetched, and what was said."
           (setf fetched 0)
           (let* ((errors (make-string-output-stream))
                  (code (let ((*error-output* errors) (*standard-output* (make-broadcast-stream)) (*standard-input* (make-string-input-stream input))) (funcall (find-symbol "RUN" :cl-linux/command) argv))))
             (list code fetched (get-output-stream-string errors))))
         (shows (texts r) (loop for s in texts collect (and (search s (third r)) t))))
    (unwind-protect
         (progn
           (sb-posix:setenv "XDG_CACHE_HOME" home 1) (sb-posix:unsetenv "UNKERNEL_WASM") (sb-posix:unsetenv "GO_LINUX_GUEST_END")
           ;; Nothing is fetched here: fetch-test does, from a server of its own
           (sb-int:encapsulate 'fetch-missing 'test (lambda (f) (declare (ignore f)) (incf fetched) (lerror "linux: as if it had failed")))
           (sb-int:encapsulate 'fd-terminal-p 'test (lambda (f fd) (declare (ignore f fd)) terminal))
           (loop for (argv code) in '((("true") 1) (("console") 1) (("run" "x/y") 125) (("bundle" "-o" "none" "x/y") 1) (("fetch") 1))
                 do (let ((no (apply #'answered (format nil "n~%") argv)) (none (apply #'answered "" argv)) (yes (apply #'answered (format nil "y~%") argv)))
                      (expect (format nil "~{~a~^ ~}: asked, no, no answer, and yes" argv) (list (subseq no 0 2) (subseq none 0 2) (subseq yes 0 2)) `((,code 0) (,code 0) (,code 1)))
                      (expect (format nil "~{~a~^ ~}: what is shown first" argv) (shows (append (loop for p in *parts* collect (part-url p)) '("10.8 MB" "2.7 MB" "GPL-2.0-only" "MIT") (list home)) no) '(t t t t t t t)))
                    (setf terminal nil)
                    (let ((r (apply #'answered (format nil "y~%") argv)))
                      (expect (format nil "~{~a~^ ~}: without a terminal a y is no answer" argv) (list (first r) (second r) (shows '("cl-linux fetch -y") r)) `(,code 0 (t))))
                    (setf terminal t))
           (setf terminal nil)
           (expect "fetch -y does not ask, but says what" (let ((r (answered "" "fetch" "-y"))) (list (first r) (second r) (shows '("unkernel-up.wasm" "[y/N]") r))) '(1 1 (t nil)))
           (expect "fetch takes nothing else" (first (answered "" "fetch" "x")) 2)
           (sb-posix:setenv "UNKERNEL_WASM" "/nowhere/k" 1) (sb-posix:setenv "GO_LINUX_GUEST_END" "/nowhere/g" 1)
           (expect "fetch fails if the user's own file is not there, and fetches none" (subseq (answered "" "fetch" "-y") 0 2) '(1 0))
           (let ((own (sb-ext:native-namestring *load-truename*)))
             (sb-posix:setenv "UNKERNEL_WASM" own 1) (sb-posix:setenv "GO_LINUX_GUEST_END" own 1)
             (expect "with the user's own files there is nothing to fetch" (subseq (answered "" "fetch") 0 2) '(0 0)))
           (sb-posix:unsetenv "UNKERNEL_WASM") (sb-posix:unsetenv "GO_LINUX_GUEST_END")
           (expect "nor with both in this program" (let* ((names '(*built-in-kernel* *m-path* *guest-end-bytes*)) (were (mapcar #'sb-ext:symbol-global-value names)))
                                                     ;; Not by let, which the command's own thread does not see
                                                     (loop for n in names for v in (list t "k" (utf8 "g")) do (setf (sb-ext:symbol-global-value n) v))
                                                     (unwind-protect (subseq (answered "" "fetch") 0 2)
                                                       (loop for n in names for v in were do (setf (sb-ext:symbol-global-value n) v))))
                   '(0 0))
           (sb-posix:setenv "UNKERNEL_WASM" "/nowhere/k" 1) (sb-posix:setenv "GO_LINUX_GUEST_END" "/nowhere/g" 1)
           (expect "one that is not there is an error, not fetched" (let ((r (answered (format nil "y~%") "run" "x/y"))) (list (first r) (second r) (shows '("/nowhere/k" "UNKERNEL_WASM") r))) '(125 0 (t t))))
      (sb-int:unencapsulate 'fetch-missing 'test)
      (sb-int:unencapsulate 'fd-terminal-p 'test)
      (loop for (v . value) in was do (if value (sb-posix:setenv v value 1) (sb-posix:unsetenv v)))
      (sb-ext:run-program "/bin/rm" (list "-r" home)))))

;;; ---- As a process ----
(defparameter *dir* (format nil "~a/command-test-~a" (string-right-trim "/" (or (sb-posix:getenv "TMPDIR") "/tmp")) (random-hex 6)))
(defparameter *ros* (sb-ext:native-namestring (truename (merge-pathnames "../roswell/cl-linux.ros" *load-truename*))))
(defun in-dir (name) (format nil "~a/~a" *dir* name))
(defun write-file (name content)
  (let ((path (in-dir name)))
    (ensure-directories-exist (sb-ext:parse-native-namestring path))
    (with-open-file (out (sb-ext:parse-native-namestring path) :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede) (write-sequence (if (stringp content) (utf8 content) content) out))
    path))
(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v)))

(defvar *cache*)

(defun set-up ()
  "A program ros that does what the script asks of Roswell's, with the systems that this process has."
  (sb-posix:mkdir *dir* #o700)
  (write-file "bin/ros" (format nil "#!/bin/sh~%[ \"$1 $2\" = '-Q --' ] || exit 99~%[ \"$(sed -n 4p \"$3\")\" = 'exec ros -Q -- $0 \"$@\"' ] || { echo 'the fourth line is not as Roswell needs it' >&2; exit 98; }~%shift 2~%exec '~a' --core '~a' --noinform --end-runtime-options --no-sysinit --no-userinit --disable-debugger --load '~a' --end-toplevel-options \"$@\"~%"
                                sb-ext:*runtime-pathname* sb-ext:*core-pathname* (in-dir "roswell.lisp")))
  (sb-posix:chmod (in-dir "bin/ros") #o755)
  (write-file "roswell.lisp"
              (format nil "(require :asdf)
(setf asdf:*central-registry* (list ~{~s~^ ~}))
(defpackage :ros (:use :cl) (:export #:ensure-asdf))
(defun ros:ensure-asdf ())
(let ((arguments (rest sb-ext:*posix-argv*)) (*package* *package*))
  (with-open-file (in (first arguments))
    ;; As Roswell does: what the shell does is a comment, but for the first line
    (read-line in)
    (loop for form = (read in nil in) until (eq form in) do (eval form)))
  (apply (find-symbol \"MAIN\" *package*) (rest arguments)))
"
                      (remove-duplicates (loop for s in (asdf:already-loaded-systems)
                                               for d = (ignore-errors (asdf:system-source-directory s)) when d collect (sb-ext:native-namestring d))
                                         :test #'string=)))
  ;; An image with a shell, as docker save writes it
  (let ((busybox (with-machine (m) (te-content (first (tar-read (machine-copy-from m "/run/kw-lower/bin/busybox")))))))
    (write-file "image.tar"
                (tar-write
                 (list (tar-file "manifest.json" (utf8 "[{\"Config\":\"config.json\",\"RepoTags\":[\"t:1\"],\"Layers\":[\"layer.tar\"]}]") #o644)
                       (tar-file "config.json" (utf8 "{\"os\":\"linux\",\"architecture\":\"arm64\",\"config\":{\"Env\":[\"PATH=/bin\"],\"Entrypoint\":[\"/bin/sh\",\"-c\"],\"Cmd\":[\"echo default arguments\"]}}") #o644)
                       (tar-file "layer.tar"
                                 (tar-write (list* (tar-dir "bin/" #o755) (tar-dir "tmp/" #o777) (tar-dir "etc/" #o755) (tar-file "bin/busybox" busybox #o755)
                                                   (tar-file "etc/passwd" (utf8 (format nil "root:x:0:0::/:/bin/sh~%")) #o644)
                                                   (loop for name in '("sh" "cat" "sleep" "echo" "pwd" "id" "nc" "grep" "awk" "touch" "stty" "yes") collect (tar-symlink (format nil "bin/~a" name) "busybox"))))
                                 #o644)))))
  (setf *cache* (in-dir "cache/cl-linux/images"))
  (cl-linux/oci:load-image (in-dir "image.tar") :cache-directory *cache*)
  ;; As if it had been pulled
  (let ((id (cl-linux/oci:cache-entry-id (first (cl-linux/oci:list-images :cache-directory *cache*)))))
    (cl-linux/oci::remember *cache* (cl-linux/oci::parse-reference "127.0.0.1:1/shell:1") "127.0.0.1:1/shell:1" id)
    id))
(defparameter *shell* "127.0.0.1:1/shell:1")

(defun environment (changes)
  (let ((changes (remove-duplicates (append changes (list (format nil "PATH=~a:/usr/bin:/bin" (in-dir "bin")) (format nil "XDG_CACHE_HOME=~a" (in-dir "cache"))))
                                    :key (lambda (c) (subseq c 0 (position #\= c))) :test #'string= :from-end t)))
    (append changes (remove-if (lambda (v) (find-if (lambda (c) (uiop:string-prefix-p (subseq c 0 (1+ (position #\= c))) v)) changes)) (sb-ext:posix-environ)))))

(defun start (arguments &key input (output :stream) (error (in-dir (format nil "error-~a" (random-hex 6)))) environment (directory *dir*) (program *ros*))
  "The command, started: the process and the file of its errors."
  (values (sb-ext:run-program program arguments :wait nil :input input :output output :error error :if-error-exists :supersede :if-output-exists :supersede
                                                :directory directory :environment (environment environment))
          error))

(defun ended (p &optional (seconds 40))
  "The exit code of p; :late if it has not ended in time."
  (loop with until = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        while (sb-ext:process-alive-p p)
        do (when (> (get-internal-real-time) until) (sb-ext:process-kill p 9) (return-from ended :late)) (sleep 0.02))
  (sb-ext:process-exit-code p))

(defun call (arguments &rest options)
  "The exit code, output and errors of the command."
  (multiple-value-bind (p errors) (apply #'start arguments options)
    (let ((output (with-output-to-string (s) (loop for c = (read-char (sb-ext:process-output p) nil) while c do (write-char c s)))))
      (list (ended p) output (from-utf8 (file-octets errors))))))

(defun seconds-of (fn) (let ((start (get-internal-real-time))) (list (funcall fn) (/ (- (get-internal-real-time) start) 1.0 internal-time-units-per-second))))

(defun signalled (arguments signals &rest options &key (ready "ready") (pause 0.5) &allow-other-keys)
  "Start the command, wait for the line ready of its output, send it each of signals: its exit code, the rest of its output, and the seconds that it took from the first."
  (remf options :ready) (remf options :pause)
  (multiple-value-bind (p errors) (apply #'start arguments options)
    (declare (ignorable errors))
    (when ready (unless (equal ready (read-line (sb-ext:process-output p) nil)) (return-from signalled (list :not-ready (from-utf8 (file-octets errors))))))
    (destructuring-bind (code seconds)
        (seconds-of (lambda () (loop for (s . more) on signals do (sb-ext:process-kill p s) (when more (sleep pause))) (ended p)))
      (list code seconds p errors))))

(defun rest-of-output (p) (with-output-to-string (s) (loop for c = (read-char (sb-ext:process-output p) nil) while c do (write-char c s))))
(defun lines (&rest lines) (format nil "~{~a~%~}" lines))

(defvar *cases* '())
(defmacro defcase (name &body body) `(push (cons ,name (lambda () ,@body)) *cases*))

(defcase "input and output"
  (expect "a program's input, output and errors, and what -e, -w and -u say"
          (call (list "run" "-i" "-e" "ADDED=by the flag" "-w" "/tmp" "-u" "root" *shell* "read line; echo \"got $line as $(id -un) in $(pwd) with $ADDED\"; echo to stderr >&2; exit 3")
                :input (write-file "typed" (lines "typed")))
          (list 3 (lines "got typed as root in /tmp with by the flag") (lines "to stderr"))))

(defcase "ends"
  (loop for (name arguments want)
          in `(("the image's own arguments, of an archive" (,(in-dir "image.tar")) (0 ,(lines "default arguments") ""))
               ("--entrypoint" ("--entrypoint" "echo" ,*shell* "a" "b") (0 ,(lines "a b") ""))
               ("--entrypoint without arguments leaves out the image's" ("--entrypoint" "echo" ,*shell*) (0 ,(lines "") ""))
               ("an exit code, with a network" ("--allow" "example.com:443" "--allow" "*" ,*shell* "exit 7") (7 "" ""))
               ("a signal" (,*shell* "kill -TERM $$") (143 "" ""))
               ("options after the image are the program's" ("--entrypoint" "echo" ,*shell* "-e" "--" "x") (0 ,(lines "-- x") "")))
        do (expect name (call (list* "run" arguments)) want)))

(defcase "binary input and output"
  (let ((octets (make-array 5000000 :element-type '(unsigned-byte 8))) (state (sb-ext:seed-random-state 7)))
    (dotimes (i (length octets)) (setf (aref octets i) (random 256 state)))
    (let ((p (start (list "run" *shell* "cat") :input (write-file "octets" octets) :output (in-dir "octets-back"))))
      (expect "5 MB through a program, from a file and to one" (list (ended p) (equalp octets (file-octets (in-dir "octets-back")))) '(0 t))))
  (expect "input that has ended" (call (list "run" *shell* "cat; echo end") :input nil) (list 0 (lines "end") ""))
  ;; Its input stays open
  (let ((p (start (list "run" *shell* "echo done") :input :stream)))
    (expect "a program that ends before its input" (list (ended p) (rest-of-output p)) (list 0 (lines "done")))))

(defcase "mounts"
  (if (not (host-dirs-p))
      (dolist (command '(("run" 125) ("bundle" 1 "-o" "never-made")))
       (let ((r (call `(,(first command) ,@(cddr command) "-v" "./made-too-early:/data" "127.0.0.1:1/nothing:1"))))
        (expect "without host directories -v is refused before anything else" (list (first r) (and (search "-v works on macOS only" (third r)) t) (probe-file (in-dir "made-too-early"))) (list (second command) t nil))))
      (progn
        (write-file "shared[1]/note" (lines "from the host"))
        (expect "-v, :ro and -m"
                (call (list "run" "-u" "root" "-m" "128" "-v" "./shared[1]:/mnt/shared:ro" "-v" (format nil "~a:/mnt/written" (in-dir "made/by/it")) *shell*
                            "cat /mnt/shared/note; touch /mnt/shared/new 2>/dev/null || echo read-only; echo written > /mnt/written/out
      awk '/^MemTotal:/ { print ($2 > 128 * 1024) ? \"more\" : \"128 MiB or less\" }' /proc/meminfo"))
                (list 0 (lines "from the host" "read-only" "128 MiB or less") ""))
        (expect "what the program wrote to the host" (from-utf8 (file-octets (in-dir "made/by/it/out"))) (lines "written")))))

(defcase "ports"
  (multiple-value-bind (p errors)
      (start (list "run" "-p" "0:9000" *shell* "nc -l -p 9000 -e sh -c 'read line; echo \"heard: $line\"' &
i=0; until grep -q ':2328 00000000:0000 0A' /proc/net/tcp; do i=$((i+1)); [ $i -lt 300 ] || exit 3; sleep 0.1; done
echo listening; wait"))
    (expect "a server listens" (read-line (sb-ext:process-output p) nil) "listening")
    (let* ((told (from-utf8 (file-octets errors))) (prefix "cl-linux: tcp 127.0.0.1:") (port (parse-integer told :start (length prefix) :junk-allowed t)))
      (expect "what run tells of the port" told (format nil "~a~d -> 127.0.0.1:9000~%" prefix port))
      (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
        (sb-bsd-sockets:socket-connect s #(127 0 0 1) port)
        (let ((stream (sb-bsd-sockets:socket-make-stream s :input t :output t)))
          (write-line "through the port" stream) (finish-output stream)
          (expect "the program's server" (read-line stream nil) "heard: through the port")
          (close stream))))
    (expect "its end" (ended p) 0)))

(defcase "a terminal"
  (expect "-t without one on this side" (call (list "run" "-t" *shell* "stty size; echo to stderr >&2; echo $TERM; exit 4") :environment '("TERM=vt100"))
          (list 4 (format nil "24 80~c~%to stderr~c~%vt100~c~%" #\Return #\Return #\Return) "")))

(defcase "refusals"
  (write-file "a-file" "")
  (let ((taken (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)) (n 0))
    (sb-bsd-sockets:socket-bind taken #(127 0 0 1) 0) (sb-bsd-sockets:socket-listen taken 1)
    (loop for (name code . arguments)
            in `(("no image" 2 "-t") ("an --allow that is no rule" 2 "--allow" ":443" ,*shell*) ("a -v without a path" 2 "-v" "relative" ,*shell*) ("a -p without the host's port" 2 "-p" "80" ,*shell*)
                 ,@(when (host-dirs-p) `(("a -v of a file" 125 "-v" "./a-file:/data" ,*shell*) ("a -v of one path twice" 125 "-v" ".:/data" "-v" ".:/data" ,*shell*)))
                 ("a -p that is taken" 125 "-p" ,(format nil "~d:80" (nth-value 1 (sb-bsd-sockets:socket-name taken))) ,*shell*)
                 ("an image that is not there" 125 "127.0.0.1:1/nothing:1") ("an id that is not there" 125 "sha256:0123456789ab") ("a file system without an image" 125 ,(sb-posix:getenv "LINUX_TEST_IMAGE"))
                 ("no program" 125 "--entrypoint" "" ,*shell*))
          do (incf n)
             (destructuring-bind (got output said) (call (list* "run" arguments))
               (expect (format nil "refused: ~a" name) (list got output (plusp (length said)) (search "debugger" said)) (list code "" t nil))))
    (expect "a kernel that is not there" (first (call (list "run" *shell*) :environment '("UNKERNEL_WASM=/nowhere/to.wasm"))) 125)
    (sb-bsd-sockets:socket-close taken)))

(defcase "a program without an image"
  (expect "as before" (call '("--memory" "64" "--" "sh" "-c" "echo out; echo err >&2; exit 5")) (list 5 (lines "out") (lines "err")))
  (expect "without a kernel: nobody is asked, and nothing is fetched"
          (let ((r (call '("true") :environment (list "UNKERNEL_WASM=" "GO_LINUX_GUEST_END=" (format nil "XDG_CACHE_HOME=~a" (in-dir "nothing")))))) (list (first r) (second r) (and (search "cl-linux fetch -y" (third r)) t)))
          '(1 "" t))
  (expect "one called as a command" (let ((r (call '("--" "rmi")))) (list (first r) (and (search "rmi" (third r)) (not (search "usage" (third r)))))) '(1 t)))

(defcase "signals"
  (loop for (signal name) in '((2 "an interrupt") (15 "SIGTERM"))
        do (destructuring-bind (code seconds &optional p errors) (signalled (list "run" *shell* "trap 'echo stopping; exit 9' TERM; echo ready; while :; do sleep 0.1; done") (list signal))
             (expect name (list code (< seconds 5) (and p (rest-of-output p)) (and errors (from-utf8 (file-octets errors)))) (list 9 t (lines "stopping") "")))))

;; What runs without an image's program ends itself: its machine too
(defcase "signals of the console"
  (loop for (signal name want) in '((2 "an interrupt" 130) (15 "SIGTERM" 143))
        do (multiple-value-bind (p errors) (start '("console" "--memory" "64"))
             (loop for c = (read-char (sb-ext:process-output p) nil) until (member c '(nil #\#)))
             (sb-ext:process-kill p signal)
             (expect name (list (ended p 10) (from-utf8 (file-octets errors))) (list want "")))))

(defcase "a second signal"
  (destructuring-bind (code seconds &rest more) (signalled (list "run" *shell* "trap 'echo stopping' TERM; echo ready; while :; do sleep 0.1; done") '(2 2))
    (declare (ignore more))
    (expect "kills" (list code (< seconds 6)) '(137 t))))

(defcase "a program that does not end"
  (destructuring-bind (code seconds &rest more) (signalled (list "run" *shell* "trap '' TERM; echo ready; while :; do sleep 0.1; done") '(15))
    (declare (ignore more))
    (expect "is killed after ten seconds" (list code (< 9 seconds 16)) '(137 t))))

(defcase "input that is not read"
  (loop for (what script signals want) in '(("a signal ends a program that does not read its input" "echo ready; while :; do sleep 0.1; done" (15) 143)
                                            ("a second one ends it too if the first does not" "trap '' TERM; echo ready; while :; do sleep 0.1; done" (2 2) 137))
        do (destructuring-bind (code seconds &rest more) (signalled (list "run" *shell* script) signals :input "/dev/zero" :pause 1)
             (declare (ignore more))
             (expect what (list code (< seconds 7)) (list want t)))))

(defcase "output that is not read"
  (destructuring-bind (code seconds &rest more) (signalled (list "run" *shell* "echo ready; exec yes") '(15) :pause 1)
    (declare (ignore more))
    (expect "a signal ends a program whose output nobody reads" (list code (< seconds 9)) '(143 t))))

(defcase "a third signal"
  (destructuring-bind (code seconds &rest more) (signalled (list "run" *shell* "trap '' TERM; echo ready; exec yes") '(2 2 2) :pause 0.4)
    (declare (ignore more))
    ;; The second alone would take two seconds more, and give 137
    (expect "ends at once" (list code (< seconds 2)) '(130 t))))

(defcase "signals to a terminal's program"
  (destructuring-bind (code seconds &optional p errors) (signalled (list "run" "-t" *shell* "trap 'echo stopping; exit 9' TERM; echo ready; while :; do sleep 0.1; done") '(15) :ready (format nil "ready~c" #\Return))
    (declare (ignore errors))
    (expect "are the image's stop signal" (list code (< seconds 5) (and p (rest-of-output p))) (list 9 t (format nil "stopping~c~%" #\Return))))
  (destructuring-bind (code seconds &rest more) (signalled (list "run" "-t" *shell* "trap '' TERM; echo ready; exec yes") '(15 15) :pause 1 :ready (format nil "ready~c" #\Return))
    (declare (ignore more))
    (expect "end one whose output nobody reads" (list code (< seconds 9)) '(137 t))))

(defcase "output whose reader has gone"
  (let ((p (start (list "run" *shell* "echo first; while echo more; do sleep 0.1; done"))))
    (read-line (sb-ext:process-output p))
    (close (sb-ext:process-output p))
    (expect "ends the program" (ended p 15) 141))
  (let ((p (sb-ext:run-program "/bin/sh" (list "-c" (format nil "'~a' run ~a 'while echo more; do :; done' 2>'~a' | head -n 1" *ros* *shell* (in-dir "head-errors")))
                               :output nil :wait nil :environment (environment '()))))
    (expect "without a word" (list (ended p 20) (from-utf8 (file-octets (in-dir "head-errors")))) '(0 ""))))

(defcase "closed standard streams"
  (expect "is an empty one"
          (call (list "-c" (format nil "exec '~a' run ~a 'cat; echo end' <&-" *ros* *shell*)) :program "/bin/sh") (list 0 (lines "end") ""))
  (let ((p (start (list "-c" (format nil "exec '~a' run ~a 'echo out; exit 6' >&-" *ros* *shell*)) :program "/bin/sh")))
    (expect "closed output is dropped" (ended p) 6)))

(defun silent-registry (fn)
  "Call fn with the address of a server that takes connections and never answers."
  (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-bind s #(127 0 0 1) 0) (sb-bsd-sockets:socket-listen s 5)
    (unwind-protect (funcall fn s (format nil "127.0.0.1:~d" (nth-value 1 (sb-bsd-sockets:socket-name s)))) (sb-bsd-sockets:socket-close s))))

(defun bare (program &rest arguments)
  "The exit code, output and errors of program, without this process's environment and in another directory."
  (ensure-directories-exist (in-dir "elsewhere/"))
  (call (list* "-i" "HOME=/var/empty" "PASSED=now" (format nil "XDG_CACHE_HOME=~a" (in-dir "cache")) (format nil "TMPDIR=~a" *dir*) program arguments)
        :program "/usr/bin/env" :directory (in-dir "elsewhere/")))
(defun leftovers () (loop for f in (uiop:run-program (list "/usr/bin/find" *dir* "-name" "*.tmp" "-o" "-name" "cl-linux-*") :output :lines) collect f))

(defcase "an executable of an image"
  (ensure-directories-exist (sb-ext:parse-native-namestring (in-dir "b [1]*/")))
  (let ((app (in-dir "b [1]*/app")))
    (expect "bundle" (call (append '("bundle" "-o" "b [1]*/app" "-e" "GIVEN=then" "-e" "PASSED") (when (host-dirs-p) '("-v" "./there:/data")) (list "--" *shell* "read line; echo \"$line $GIVEN $PASSED\"; [ ! -d /data ] || echo written > /data/f; exit 5"))
                           :environment '("PASSED=then"))
            '(0 "" ""))
    (expect "who may run it" (logand #o777 (sb-posix:stat-mode (sb-posix:stat app))) (logandc2 #o777 (cl-linux/oci::umask)))
    (expect "no directory of this computer was made for it" (probe-file (in-dir "there")) nil)
    (let ((p (start (list "-i" "HOME=/var/empty" "PASSED=now" app) :program "/usr/bin/env" :input (write-file "typed-2" (lines "typed")) :directory (progn (ensure-directories-exist (in-dir "at/")) (in-dir "at/")))))
      (expect "its own program, where nothing can be cached" (list (ended p) (rest-of-output p)) (list 5 (lines "typed then now"))))
    (when (host-dirs-p) (expect "a directory where it was started" (from-utf8 (file-octets (in-dir "at/there/f"))) (lines "written")))
    (expect "other arguments, none of them SBCL's" (bare app "echo \"$@\"" "sh" "--version" "--end-runtime-options" "--help" "é") (list 0 (lines "--version --end-runtime-options --help é") ""))
    (expect "arguments that are no text" (let ((r (call (list "-c" (format nil "exec '~a' echo \"$(printf '\\377\\376')\"" app)) :program "/bin/sh"))) (list (first r) (second r))) '(2 ""))
    (let ((odd (in-dir "a\\b?/"))) ; a backslash
      (sb-posix:mkdir odd #o700)
      (sb-posix:rename app (format nil "~ax" odd))
      (expect "in a directory of any name" (bare (format nil "~ax" odd) "echo ran") (list 0 (lines "ran") ""))
      (sb-posix:rename (format nil "~ax" odd) app))
    (expect "a cache of something else" (call (list "echo ran") :program app :environment (list (format nil "CL_LINUX_CACHE=~a" (in-dir "shared[1]")) "UNKERNEL_WASM=/nowhere/to.wasm")) (list 0 (lines "ran") ""))
    (sb-posix:symlink app (in-dir "bin/linked-app"))
    (expect "by a link in PATH" (call (list "-c" "linked-app 'echo ran'") :program "/bin/sh") (list 0 (lines "ran") ""))
    (expect "a signal" (first (signalled (list "trap 'exit 9' TERM; echo ready; while :; do sleep 0.1; done") '(15) :program app)) 9)
    (expect "closed input" (call (list "-c" (format nil "exec '~a' 'cat; echo end' <&-" app)) :program "/bin/sh") (list 0 (lines "end") ""))
    (expect "output whose reader has gone" (second (call (list "-c" (format nil "{ '~a' yes; echo $? >&2; } 2>'~a' | head -1" app (in-dir "yes-code"))) :program "/bin/sh")) (lines "y"))
    (expect "its code" (from-utf8 (file-octets (in-dir "yes-code"))) (lines "141"))))

(defcase "an executable of the command"
  (let ((command (in-dir "command")))
    (expect "bundle without an image" (call (list "bundle" "-o" command)) '(0 "" ""))
    (expect "a program" (bare command "sh" "-c" "echo ran; exit 3") (list 3 (lines "ran") ""))
    (expect "run" (bare command "run" *shell* "echo ran; exit 4") (list 4 (lines "ran") ""))
    (expect "images" (let ((r (bare command "images"))) (list (first r) (and (search *shell* (second r)) t) (third r))) '(0 t ""))
    (expect "wrong usage" (first (bare command "--no-such")) 2)
    (write-file "nested" "was there before")
    (expect "bundle by the executable, over a file" (bare command "bundle" "-o" (in-dir "nested") *shell* "echo nested") '(0 "" ""))
    (expect "what that made" (bare (in-dir "nested")) (list 0 (lines "nested") ""))
    (sb-posix:unlink command)
    (expect "it needs nothing of what made it" (bare (in-dir "nested") "exit 6") (list 6 "" ""))))

(defcase "bundles that are not made"
  (expect "an image that is not there" (first (call (list "bundle" "-o" "none" "127.0.0.1:1/nothing:1"))) 1)
  (expect "a directory that is not there" (first (call (list "bundle" "-o" "no/such/file" *shell*))) 1)
  (expect "a kernel that is not there" (first (call (list "bundle" "-o" "none" *shell*) :environment '("UNKERNEL_WASM=/nowhere/to.wasm"))) 1)
  ;; In places of its own, as others make temporary files too, and with a cache that lacks some functions
  (ensure-directories-exist (in-dir "signals/tmp/"))
  (flet ((there (pattern) (directory (in-dir (format nil "signals/~a" pattern)) :resolve-symlinks nil))
         (saving () (loop for f in (directory (in-dir "signals/cl-linux-*.tmp")) thereis (plusp (sb-posix:stat-size (sb-posix:stat f))))))
    (loop for (when reached signal code)
            in `(("begins" ,(lambda () (there "cl-linux-*.tmp")) 2 130) ("runs a machine" ,(lambda () (there "tmp/cl-linux-*/")) 15 143) ("saves" ,#'saving 1 129))
          do (let ((p (start (list "bundle" "-o" "signals/none" *shell*) :environment (list (format nil "TMPDIR=~a" (in-dir "signals/tmp"))))))
               (loop repeat 4000 until (funcall reached) do (sleep 0.005))
               (sb-ext:process-kill p signal)
               (expect (format nil "signal ~d as it ~a" signal when) (ended p) code)
               (expect "nothing is left" (list (there "*.*") (there "tmp/*/") (there "tmp/*.*")) (list (there "tmp/") nil nil))))))

(defcase "a JIT in an executable"
  (expect "bundle --jit on" (call (list "bundle" "-o" "with-jit" "--jit" "on" *shell* "echo ran")) '(0 "" ""))
  (expect "it ends as its program does" (loop repeat 5 collect (first (bare (in-dir "with-jit")))) '(0 0 0 0 0)))

(defcase "a kernel's function where nothing can be cached"
  (let ((i (loop for f across (module-funcs *m*) for i = (func-index f)
                 when (and (not (gethash i *compiled*)) (< 100 (- (func-body-end f) (func-body-start f)) 300)) return i))
        (*cache* "/var/empty/none/") (*cache-closed* t))
    (expect "is compiled" (and (functionp (ensure-compiled i)) (gethash i *compiled*)) t)))

(defcase "a signal while an image is pulled"
  (loop for (command signal code) in '(("pull" 15 143) ("run" 2 130))
        do (silent-registry (lambda (s address)
                              (let ((p (start (list command (format nil "~a/x:1" address)))) (c nil))
                                (setf c (sb-bsd-sockets:socket-accept s))
                                (expect (format nil "~a, signal ~d" command signal)
                                        (destructuring-bind (got seconds) (seconds-of (lambda () (sb-ext:process-kill p signal) (ended p))) (list got (< seconds 7))) (list code t))
                                ;; curl has ended with it
                                (expect "the connection is closed" (let ((stream (sb-bsd-sockets:socket-make-stream c :input t :timeout 5)))
                                                                     (prog1 (handler-case (loop while (read-line stream nil) finally (return t)) (error () :open)) (close stream))) t))))))

(defcase "images"
  ;; A cache of its own, as others run images of the other's
  (let ((environment (list (format nil "XDG_CACHE_HOME=~a" (in-dir "cache2")))) (tar (in-dir "image.tar")))
    (flet ((c (&rest arguments) (call arguments :environment environment)))
      (expect "no images" (c "images") (list 0 (format nil "~12a  ~12@a  ~16a  REFERENCES~%" "ID" "SIZE" "CONVERTED") ""))
      (destructuring-bind (code output errors) (c "pull" tar)
        (let* ((id (subseq output (+ 2 (length tar)) (+ 14 (length tar)))))
          (expect "pull an archive" (list code (search (format nil "~a: " tar) output) errors) '(0 0 ""))
          (cl-linux/oci::remember (in-dir "cache2/cl-linux/images") (cl-linux/oci::parse-reference "127.0.0.1:1/b:1") "127.0.0.1:1/b:1"
                                  (cl-linux/oci:cache-entry-id (first (cl-linux/oci:list-images :cache-directory (in-dir "cache2/cl-linux/images")))))
          (let ((line (second (uiop:split-string (second (c "images")) :separator '(#\Newline)))))
            (expect "images" (list (search id line) (and (search "MiB" line) t) (uiop:string-suffix-p line "  127.0.0.1:1/b:1")) '(0 t t)))
          (expect "run by the id" (c "run" id) (list 0 (lines "default arguments") ""))
          (expect "save" (c "save" "-o" (in-dir "saved.erofs") "127.0.0.1:1/b:1") '(0 "" ""))
          (expect "who may read it" (logand #o777 (sb-posix:stat-mode (sb-posix:stat (in-dir "saved.erofs")))) (logandc2 #o666 (cl-linux/oci::umask)))
          (expect "save over it, by a path" (c "save" "-o" "saved.erofs" "./saved.erofs") '(0 "" ""))
          (expect "run what was saved" (c "run" (in-dir "saved.erofs")) (list 0 (lines "default arguments") ""))
          (expect "save needs -o" (first (c "save" "127.0.0.1:1/b:1")) 2)
          (expect "pull asks the registry, though the cache has it" (first (c "pull" "127.0.0.1:1/b:1")) 1)
          (let ((file (cl-linux/oci::cached-file (in-dir "cache2/cl-linux/images") (cl-linux/oci:cache-entry-id (first (cl-linux/oci:list-images :cache-directory (in-dir "cache2/cl-linux/images")))))))
            (write-file (subseq file (1+ (length *dir*))) "damaged")
            (expect "a damaged one is said to be, by its id" (let ((r (c "run" id))) (list (first r) (and (search "damaged" (third r)) t))) '(125 t))
            (expect "and pulled again by its name" (let ((r (c "run" "127.0.0.1:1/b:1"))) (list (first r) (search "damaged" (third r)))) '(125 nil)))
          (expect "rmi goes on after one that is not there" (let ((r (c "rmi" "127.0.0.1:1/nothing:1" "127.0.0.1:1/b:1"))) (list (first r) (second r))) (list 1 (lines "removed 127.0.0.1:1/b:1")))
          (expect "none is left" (length (uiop:split-string (string-trim '(#\Newline) (second (c "images"))) :separator '(#\Newline))) 1))))))

(defcase "a directory with an image's name"
  (ensure-directories-exist (in-dir "in/shell/"))
  (ensure-directories-exist (in-dir "in/layout/"))
  (write-file "in/layout/index.json" "{}")
  (let ((*default-pathname-defaults* (parse-namestring (in-dir "in/"))))
    (expect "is no path; a layout, a file and what is written as one are"
            (mapcar (lambda (n) (and (cl-linux/oci::source-path n) t)) '("shell" "layout" "./shell" "../in" "." ".." "/x" "redis:7" "a/b")) '(nil t t t t t t nil nil))))

(unless (equal (sb-posix:getenv "COMMAND_TEST") "unit")
  (set-up)
  (let ((waiting (reverse *cases*)) (only (sb-posix:getenv "COMMAND_TEST_CASE")))
    (when only (setf waiting (remove only waiting :key #'car :test-not #'search)))
    ;; A few at a time: each is mostly the start of a machine
    (mapc #'sb-thread:join-thread
          (loop repeat 4
                collect (sb-thread:make-thread
                         (lambda ()
                           (loop for case = (sb-thread:with-mutex (*lock*) (pop waiting)) while case
                                 do (handler-case (funcall (cdr case)) (error (e) (expect (format nil "~a: ~a" (car case) e) :error nil)))))))))
  (sb-ext:run-program "/bin/rm" (list "-r" *dir*)))

(format t "~&command: ~d/~d passed~:[, without those of mounts~;~]~%" (- *checks* *fails*) *checks* (host-dirs-p))
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
