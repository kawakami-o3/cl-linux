;;;; The commands of containers' images: run, pull, images, rmi and save.
;;;;
;;;; Each runs on a thread of its own (run on two, one after the other: see run-image), and the one that called only waits for it and for signals. A signal's handler runs in the midst of
;;;; whatever thread it stops, where hardly anything is safe to do, so it only notes the signal. What a signal asks for may block, as
;;;; the guest has to answer, so it is done on other threads still.
(in-package :cl-linux/command)

;;; ---- Signals ----

(defstruct job
  "A command that runs. stop: a function of 1 or 2, how often a signal has asked its program to end, that does not wait; nil while there is no
   program. code: the program's exit code, once it has one."
  (stop nil) (code nil))
(defvar *job*)

(defvar *signals* (list '()) "Its first: the signals that have come, the latest first")

(defun check-signals ()
  "Leave the command if a signal has come."
  (when (car *signals*) (leave (+ 128 (first (car *signals*))))))

(defun note-signals (&rest more)
  (dolist (number (list* sb-unix:sigint sb-unix:sigterm more))
    (let ((number number))
      (sb-sys:enable-interrupt number (lambda (&rest what) (declare (ignore what)) (sb-ext:atomic-push number (car *signals*)))))))

(defun thread (name fn)
  "A thread that runs fn and whose errors are nobody's concern."
  (sb-thread:make-thread (lambda () (handler-case (funcall fn) (error () nil))) :name name))

(defun joined (thread seconds)
  "Whether thread ends within seconds, and what it returned: nil if it was made to end."
  (flet ((result (&rest timeout) (values (apply #'sb-thread:join-thread thread :default 'none timeout))))
    (let ((value (result :timeout seconds)))
      (cond ((not (eq value 'none)) (values t value))
            ((sb-thread:thread-alive-p thread) (values nil nil))
            ;; It has ended since the wait did, or without a value
            (t (let ((value (result))) (values t (if (eq value 'none) nil value))))))))

(defun call-with-signals (fn)
  "Call fn on a thread, with *job* bound: the exit code that it returns, or that of the signal which ended it."
  (setf (car *signals*) '())
  (note-signals)
  (let* ((job (make-job)) (saved (and (fd-terminal-p 0) (ignore-errors (sb-posix:tcgetattr 0)))) (asked 0)
         (input *standard-input*) (output *standard-output*) (errors *error-output*)
         (worker (sb-thread:make-thread
                  (lambda ()
                    (let ((*job* job) (*standard-input* input) (*standard-output* output) (*error-output* errors) (*package* (find-package :cl-user)))
                      (catch 'leave (failing-with 1 fn))))
                  :name "cl-linux command")))
    (unwind-protect
         (loop
           (multiple-value-bind (ended code) (joined worker 0.05)
             (when ended (return (or code 1))))
           (let ((signals (car *signals*)))
             (when (> (length signals) asked)
               (let ((code (+ 128 (elt signals (- (length signals) asked 1)))))
                 (incf asked)
                 (cond ((job-code job) (return (job-code job)))
                       ((null (job-stop job))
                        ;; What it has begun to write goes, and curl ends, as it is unwound
                        (ignore-errors (sb-thread:terminate-thread worker))
                        (loop repeat 50 until (or (joined worker 0.1) (> (length (car *signals*)) asked)))
                        (return code))
                       ((<= asked 2) (funcall (job-stop job) asked))
                       (t (return code)))))))
      ;; A thread that is left waiting for the program does not do it
      (when (and *raw-terminal* saved) (ignore-errors (sb-posix:tcsetattr 0 sb-posix:tcsanow saved))))))

(defun broken-pipe-p (e)
  "Whether e is that nobody reads this process's output any more."
  (let ((broken (sb-int:strerror sb-posix:epipe)))
    (or (and (typep e 'stream-error) (member (ignore-errors (sb-sys:fd-stream-fd (stream-error-stream e))) '(1 2)) (search broken (princ-to-string e)))
        (and (typep e 'linux-error)
             (loop for fd in '(1 2) thereis (search (format nil "write to file descriptor ~d: ~a" fd broken) (princ-to-string e)))))))

(defun failing-with (code fn)
  "Call fn: what it returns, or if it fails code, with what went wrong said; 141 without a word, as of SIGPIPE, if its reader has gone."
  (handler-case (prog1 (funcall fn) (finish-output))
    ;; storage-condition: a heap without room for an image
    ((or error storage-condition) (e) (cond ((broken-pipe-p e) 141) (t (complain e) code)))))

;;; ---- cl-linux/oci ----

(defun load-system (name)
  ;; #+quicklisp would be of when this file was compiled
  (if (find-package :ql) (uiop:symbol-call :ql :quickload name :silent t) (asdf:load-system name)))

(defvar *oci-loaded* nil "Remembered, as an executable (bundle.lisp) runs where ASDF finds no system")

(defun load-oci ()
  (unless (or *oci-loaded* (and (find-package :cl-linux/oci) (asdf:component-loaded-p "cl-linux/oci")))
    ;; What a compiler says is no part of a program's output
    (let ((*standard-output* *error-output*))
      (load-system "cl-linux/oci")
      (when (asdf:find-system "zstd-pure" nil) (load-system "cl-linux/oci-zstd"))))
  (setf *oci-loaded* t))

(defun oci (name &rest args)
  "Call cl-linux/oci's function name. It is loaded only now, so that programs without an image of a container need no libraries."
  (load-oci)
  (apply #'uiop:symbol-call :cl-linux/oci name args))

(defun mebibytes (octets) (format nil "~,1f MiB" (/ octets 1048576.0)))

(defun pull (argv)
  (multiple-value-bind (options images) (read-options argv '())
    (declare (ignore options))
    (unless images (usage))
    (dolist (name images 0)
      (let* ((image (oci :fetch-image name)) (path (image-file-path image)) (file (subseq path (1+ (position #\/ path :from-end t)))))
        (format t "~a: ~a~a~%" name
                ;; The cache's file has the image's id for a name; one that save made has any
                (if (and (> (length file) 64) (char= #\. (char file 64)) (every (lambda (c) (digit-char-p c 16)) (subseq file 0 64)))
                    (format nil "~a, " (subseq file 0 12)) "")
                (mebibytes (image-file-size image)))
        (finish-output)))))

(defun images (argv)
  (when argv (usage))
  (let ((entries (oci :list-images)))
    (flet ((of (name entry) (uiop:symbol-call :cl-linux/oci name entry)))
      (format t "~12a  ~12@a  ~16a  ~a~%" "ID" "SIZE" "CONVERTED" "REFERENCES")
      (dolist (e entries 0)
        (multiple-value-bind (second minute hour day month year) (decode-universal-time (of :cache-entry-converted e))
          (declare (ignore second))
          (format t "~a  ~12@a  ~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d  ~:[-~;~:*~{~a~^, ~}~]~%" (subseq (of :cache-entry-id e) 0 12)
                  (mebibytes (of :cache-entry-size e)) year month day hour minute (of :cache-entry-names e)))))))

(defun rmi (argv)
  (multiple-value-bind (options images) (read-options argv '())
    (declare (ignore options))
    (unless images (usage))
    (let ((code 0))
      (dolist (name images code)
        (handler-case (progn (oci :remove-image name) (format t "removed ~a~%" name))
          (linux-error (e) (complain e) (setf code 1)))))))

(defun save (argv)
  (multiple-value-bind (options images) (read-options argv '(:output))
    (let ((file (getf options :output)))
      (when (or (null file) (string= file "") (/= 1 (length images))) (usage))
      (oci :save-image (oci :ensure-image (first images)) file :if-exists :supersede)
      0)))

;;; ---- run ----

(defconstant +grace+ 10 "Seconds that a program has to end after a signal, and that what is left to send to published ports has")
(defconstant +last-words+ 2 "Seconds that a program's output has to be read, once the program has ended and a signal has come")
(defconstant +dying+ 3 "Seconds after which a killed program whose end is not heard of counts as ended")

(defun program-arguments (m options args)
  "The program that runs, a Cmd: the image's, or --entrypoint, which leaves the image's own arguments out too."
  (let ((entrypoint (getf options :entrypoint)))
    (if entrypoint
        (apply #'machine-command m (or (if (string= entrypoint "") args (cons entrypoint args))
                                       (lerror "linux: --entrypoint \"\" leaves no program to run: give one after IMAGE")))
        (apply #'machine-entrypoint m args))))

(defun read-input (buffer start end)
  "Octets of this process's standard input: how many, 0 at its end."
  (loop
    (multiple-value-bind (n err) (sb-sys:with-pinned-objects (buffer) (sb-unix:unix-read 0 (sb-sys:sap+ (sb-sys:vector-sap buffer) start) (- end start)))
      (cond (n (return n))
            ((eql err sb-unix:eintr))
            ;; Made non-blocking by another process that shares it
            ((eql err sb-unix:ewouldblock) (sb-sys:wait-until-fd-usable 0 :input))
            (t (lerror "linux: read standard input: ~a" (sb-int:strerror err)))))))

(defun now () (/ (get-internal-real-time) internal-time-units-per-second))

(defstruct ending "How a program is being ended: since when a signal has asked for it, and since when it is killed." asked killed)

(defun stopper (m c ending)
  "The job-stop of the program c, which may be about to start: a signal waits for that."
  (labels ((send (signal)
             (loop until (cmd-process c) do (sleep 0.01))
             (cmd-signal c signal))
           (kill ()
           (unless (ending-killed ending)
             (setf (ending-killed ending) (now))
             ;; The image's other programs end with it
             (thread "kill the image's programs" (lambda () (machine-kill-image-programs m :timeout +grace+)))
             (thread "kill the program" (lambda () (send +sigkill+))))))
    (lambda (times)
      (unless (ending-asked ending) (setf (ending-asked ending) (now)))
      (cond ((= times 1)
             (thread "stop the program" (lambda () (send (stop-signal m))))
             (thread "stop the program in the end" (lambda () (sleep +grace+) (kill))))
            (t (kill))))))

(defun program-code (process)
  "The exit code of a program that has ended."
  (destructuring-bind (&key signaled code) (session-wait process) (if signaled (+ 128 code) code)))

(defun wait-for-program (m c wait)
  "Call wait, which starts c and returns its exit code once its output has been written: that code. Signals end it, and then neither its end nor
   a reader of its output is waited for without limit."
  (let ((ending (make-ending)) (ended nil)
        (waiter (sb-thread:make-thread (lambda () (handler-case (funcall wait) (error (e) e))) :name "wait for the program")))
    (setf (job-stop *job*) (stopper m c ending))
    (loop
      (multiple-value-bind (done code) (joined waiter 0.1)
        (when done (if (typep code 'condition) (error code) (return code))))
      (when (ending-asked ending)
        (when (and (null ended) (cmd-process c) (sp-finished (cmd-process c))) (setf ended (now)))
        (cond ((and ended (> (- (now) (max ended (ending-asked ending))) +last-words+)) (return (program-code (cmd-process c))))
              ((and (ending-killed ending) (> (- (now) (ending-killed ending)) (+ +dying+ (if ended +last-words+ 0)))) (return (+ 128 +sigkill+))))))))

(defun publish (m ports)
  (loop for (network host guest) in ports
        collect (let ((p (machine-publish m network host guest)))
                  (format *error-output* "cl-linux: ~a ~a:~d -> ~a~%" network (published-port-host p) (published-port-port p) guest)
                  (finish-output *error-output*)
                  p)))

(defun finish-ports (m ports)
  "Let what the program sent before its end reach those who are connected."
  (when ports
    (let ((until (+ (now) +grace+)))
      (flet ((attempt (what fn)
               (handler-case (funcall fn (max 0.01 (- until (now)))) (error (e) (complain (format nil "~a: ~a" what e))))))
        ;; What it has left running ends first, and with it its connections
        (attempt "end the image's other programs" (lambda (seconds) (machine-kill-image-programs m :timeout seconds)))
        (dolist (p ports)
          (attempt (format nil "the published port ~a:~d: not all that was sent has been taken" (published-port-host p) (published-port-port p))
                   (lambda (seconds) (published-port-shutdown p :timeout seconds))))))))

(defun check-volumes (volumes)
  "An error if there are some where they cannot be: before an image is pulled."
  (when (and volumes (not (host-dirs-p))) (error 'no-host-dirs :message "linux: -v works on macOS only")))

(defun call-with-mounts (fn volumes)
  (let ((directories '()))
    (unwind-protect
         (funcall fn (loop for (host guest read-only) in volumes
                           collect (let ((path (sb-ext:parse-native-namestring host nil *default-pathname-defaults* :as-directory t)))
                                     (ensure-directories-exist path)
                                     (push (open-host-dir path) directories)
                                     (make-mount :path guest :fs (first directories) :read-only read-only))))
      (mapc #'host-dir-close directories))))

(defparameter *run-options* '(:publish :volume :env :directory :user :memory :entrypoint :terminal :interactive :allow :allow-private :jit))

(defun jit-option (options)
  (let ((jit (getf options :jit)))
    (cond ((null jit) nil) ((string= jit "on") t) ((string= jit "direct") :direct) (t (misuse "--jit ~a: want on or direct" jit)))))

(defun ask-to-fetch (missing)
  "Fetch the parts that are missing if the user, on this terminal, wants them; an error if not."
  (unless (and (fd-terminal-p 0) (fd-terminal-p 2))
    (lerror "linux: missing: ~{~a~^ and ~}: cl-linux fetch says what it is, and gets it (without a terminal: cl-linux fetch -y)" (mapcar #'part-what missing)))
  (check-can-fetch)
  (describe-missing *error-output* missing)
  (format *error-output* "Fetch? [y/N] ")
  (finish-output *error-output*)
  (unless (member (string-trim " " (or (read-line *standard-input* nil) "")) '("y" "yes") :test #'string-equal)
    (lerror "linux: nothing was fetched"))
  (fetch-missing))

(defun check-kernel (&key (guest-end t))
  "See to it that there is a kernel and, with guest-end, the guest's end, asking whether to fetch them: before an image is pulled for nothing,
   and before a machine starts."
  (let ((needed (remove-if #'part-loaded-p (cons (find-part :kernel) (when guest-end (list (find-part :guest-end)))))))
    ;; What is asked about is all that is missing, so that it is asked once
    (when (notevery #'part-there needed) (ask-to-fetch (missing-parts)))
    (check-own-files needed))
  (when guest-end (guest-end-bytes)))

(defun fetch (argv)
  "The command fetch."
  (multiple-value-bind (options rest) (read-options argv '(:yes))
    (when rest (usage))
    (check-own-files *parts*)
    (let ((missing (missing-parts)))
      (cond ((null missing))
            ((getf options :yes) (check-can-fetch) (describe-missing *error-output* missing) (fetch-missing))
            (t (ask-to-fetch missing)))
      (dolist (p *parts* 0)
        (format t "~a: ~a~%" (part-what p) (let ((file (part-there p)))
                                             (cond ((part-loaded-p p) "in this program")
                                                   ((pathnamep file) (sb-ext:native-namestring file))
                                                   (t (format nil "~a (~a)" file (part-variable p))))))))))

(defun run-image (argv &optional own-image)
  "The command run, on the main thread. own-image: a function that returns the image, whatever name argv has for it."
  (let* ((program nil) (code (call-with-signals (lambda ()
                                                  (let ((it (image-program argv own-image)))
                                                    (cond ((functionp it) (setf program it) 0)
                                                          (t it)))))))
    (cond ((null program) code)
          (t (compile-first)
             (call-with-signals program)))))

(defun compile-first ()
  "Have the kernel compiled, if it never was: in forks, so while this process has one thread, and once it is known that a machine will run."
  (check-signals)
  ;; Whatever is wrong is told when the machine starts
  (handler-case (compile-kernel :check #'check-signals)
    (error () nil))
  (check-signals))

(defun image-program (argv own-image)
  "A function to call to run what argv says, once all that can be wrong with it is known and the image is there; or an exit code."
  (multiple-value-bind (options rest) (read-options argv (if own-image (cons :output *run-options*) *run-options*))
    (unless rest (usage))
    (let ((name (first rest)) (args (rest rest)) (ports (mapcar #'parse-port (getf options :publish)))
          (volumes (mapcar #'parse-volume (getf options :volume))) (env (parse-env (getf options :env))) (network (network options))
          (jit (jit-option options)))
      (failing-with 125
        (lambda ()
          (check-volumes volumes)
          (check-kernel)
          (let ((image (if own-image (funcall own-image) (oci :ensure-image name))))
            (lambda ()
              (failing-with 125
                (lambda ()
                  (call-with-mounts
                   (lambda (mounts)
                     (with-machine (m :image image :memory-bytes (* 1024 1024 (getf options :memory 512)) :env env :work-dir (getf options :directory)
                                      :user (getf options :user) :mounts mounts :network network :jit jit)
                       (run-program m options args ports)))
                   volumes))))))))))

(defun run-program (m options args ports)
  "Run the image's program on this process's standard input and output: its exit code."
  (let* ((c (program-arguments m options args)) (ports (publish m ports))
         (code (if (getf options :terminal)
                   (wait-for-program m c (lambda () (shell-on-terminal c 29)))
                   (progn
                     (setf (cmd-stdin c) #'read-input
                           (cmd-stdout c) (lambda (octets start end) (write-fd 1 octets start end))
                           (cmd-stderr c) (lambda (octets start end) (write-fd 2 octets start end)))
                     (wait-for-program m c (lambda () (cmd-start c) (exit-code-of c)))))))
    (setf (job-code *job*) code)
    (finish-ports m ports)
    code))
