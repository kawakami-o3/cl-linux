;;;; The two files that cl-linux needs and does not contain, its parts: the kernel, and go-linux's program in the guest. They are the
;;;; user's (an environment variable names a file), or are fetched from where their makers publish them, once the user has agreed.
;;;; Nothing here connects to the outside before that.
(in-package :cl-linux)

(defstruct part
  name                                  ; :kernel or :guest-end
  what variable                         ; the variable names the user's own file
  from file license source url size sha256 md5) ; file: its name in the cache, with its version. md5: to see damage of it there

(defparameter *parts*
  (list (make-part :name :kernel :what "the kernel" :variable "UNKERNEL_WASM"
                   ;; What is known of it by its MD5 has to be there for another one too (docs/development.md)
                   :from "unkernel base-v270102-4e37c25's unkernel-up.wasm" :file "unkernel-up-base-v270102-4e37c25.wasm"
                   :license "GPL-2.0-only (Linux, and BusyBox)" :source "https://github.com/pithings/unkernel"
                   :url "https://github.com/pithings/unkernel/releases/download/base-v270102-4e37c25/unkernel-up.wasm"
                   :size 13425404 :sha256 "9f4ed02212592378fdf57ef98b8ffe426207a11af9f88e72bb8f0b9e10cba6c3" :md5 "6e46b60e8f7012786c4c6af92385f59c")
        (make-part :name :guest-end :what "the guest's end" :variable "GO_LINUX_GUEST_END"
                   :from "go-linux v0.2.0's guest.linux-arm64" :file "go-linux-guest-v0.2.0.linux-arm64"
                   :license "MIT (Go's own library in it: BSD-3-Clause)" :source "https://github.com/goccy/go-linux"
                   :url "https://raw.githubusercontent.com/goccy/go-linux/v0.2.0/internal/hostprog/guest.linux-arm64"
                   :size 2687102 :sha256 "010fbe764571c6a17c9d9f57e1660b07794489e4f2675a079ff331dda8c813a1" :md5 "3d83a0ea1ff8d8b3ae574934d540e5cb")))

(define-condition part-missing (linux-error) ()
  (:documentation "A file that cl-linux does not contain is not there. The restart fetch-parts fetches it and goes on."))

;;; ---- Where they are ----

(defun user-cache-directory (name)
  "The native name of the part of the user's cache for name, without a slash at its end."
  (let ((base (sb-ext:posix-getenv "XDG_CACHE_HOME")))
    ;; Not by uiop:xdg-cache-home, which takes a [ in it for a pattern. The variable counts only if it is absolute
    (format nil "~a/cl-linux/~a" (if (and base (plusp (length base)) (char= #\/ (char base 0)))
                                     (string-right-trim "/" base)
                                     (format nil "~a.cache" (sb-ext:native-namestring (user-homedir-pathname))))
            name)))

(defun find-part (name) (find name *parts* :key #'part-name))

(defun part-native (part) (format nil "~a/~a" (user-cache-directory "parts") (part-file part)))

(defun part-there (part)
  "The user's own file as the variable names it, whether it is there or not; or the pathname of the one fetched; or nil."
  (let ((own (sb-ext:posix-getenv (part-variable part))) (native (part-native part)))
    (cond ((plusp (length own)) own)
          ;; It got its name once it had been checked
          ((eql (part-size part) (ignore-errors (sb-posix:stat-size (sb-posix:stat native)))) (native-file native)))))

(defun part-loaded-p (part)
  "Whether this program has the part in it, and needs no file of it."
  (ecase (part-name part) (:kernel (and *built-in-kernel* *m-path* t)) (:guest-end (and *guest-end-bytes* t))))

(defun missing-parts () (remove-if (lambda (p) (or (part-loaded-p p) (part-there p))) *parts*))

(defun check-own-files (parts)
  "An error if a variable names a file that is not there, for one of parts: it is the user's to put right, and nothing is fetched in its place."
  (dolist (p parts)
    (let ((file (and (not (part-loaded-p p)) (part-there p))))
      (when (and (stringp file) (not (ignore-errors (sb-posix:stat file)))) (lerror "linux: ~a ~a is not there (~a)" (part-what p) file (part-variable p))))))

(defun check-fetched (part file digest)
  "An error if file is the part as it was fetched, and has been damaged since. Its MD5 is enough for that: SHA-256 told what came."
  (when (and (pathnamep file) (part-md5 part) (equal (sb-ext:native-namestring file) (part-native part)) (string/= digest (part-md5 part)))
    (lerror "linux: ~a is damaged: delete it, and fetch it again" (part-native part))))

(defun need-part (name)
  "The file of a part. part-missing without one, with the restart fetch-parts: call this where no lock is held, no time limit runs and no
   handler takes the error for one of its own."
  (let ((part (find-part name)))
    (loop
      (let ((there (part-there part)))
        (when there (return there)))
      (restart-case (error 'part-missing
                           :message (format nil "linux: ~a is not there: call (cl-linux:fetch-parts), run cl-linux fetch, or set ~a to your own file"
                                            (part-what part) (part-variable part)))
        (fetch-parts ()
          :report (lambda (s)
                    (format s "Fetch~{ ~a~^, and~}, and go on." (loop for p in (missing-parts) collect (format nil "~a (~a, ~a, from ~a)" (part-what p) (megabytes p) (part-license p) (part-url p)))))
          (describe-missing *error-output* (missing-parts))
          (fetch-missing))))))

(defun default-wasm ()
  "The kernel (unkernel's wasm): what load-kernel has made this program's, or the file that the UNKERNEL_WASM environment variable names, or
   the one that fetch-parts has fetched. part-missing if there is none."
  (if (and *built-in-kernel* *m-path*) *m-path* (need-part :kernel)))

;;; ---- Fetching ----

(defun megabytes (part) (format nil "~,1f MB" (/ (part-size part) 1e6)))

(defun describe-missing (stream parts)
  "Say what would be fetched, and what that means."
  (format stream "~&cl-linux does not contain all it needs. Missing:~%")
  (dolist (p parts)
    (format stream "- ~a: ~a, ~a, ~a; its source: ~a~%  ~a~%" (part-what p) (part-from p) (megabytes p) (part-license p) (part-source p) (part-url p)))
  (format stream "They are fetched by curl from GitHub, checked (SHA-256), and kept in ~a~%" (user-cache-directory "parts")))

(defun find-program (&rest names)
  "The first of names that PATH has."
  (dolist (name names)
    (dolist (directory (uiop:split-string (or (sb-ext:posix-getenv "PATH") "") :separator ":"))
      (let ((file (format nil "~a/~a" directory name)))
        (when (and (plusp (length directory)) (ignore-errors (sb-posix:access file sb-posix:x-ok) t))
          (return-from find-program name))))))

(defun check-can-fetch ()
  "An error if what fetching takes is not there. Before the user is asked."
  (unless (find-program "curl") (lerror "linux: fetching needs the program curl"))
  (unless (find-program "sha256sum" "shasum") (lerror "linux: fetching needs the program sha256sum or shasum, to check what comes"))
  (let ((directory (user-cache-directory "parts")))
    (handler-case
        (progn (ensure-directories-exist (sb-ext:parse-native-namestring directory nil *default-pathname-defaults* :as-directory t) :mode #o700)
               (sb-posix:access directory (logior sb-posix:w-ok sb-posix:x-ok)))
      (error (e) (error 'linux-error :cause e :message (format nil "linux: ~a cannot be written to: ~a" directory e))))))

(defun call-with-program (fn program arguments)
  "Call fn with the process of program, whose standard input, output and errors are streams. It is killed if it still runs then."
  (let ((process nil))
    (unwind-protect
         (progn (sb-sys:without-interrupts
                  (setf process (sb-ext:run-program program arguments :search t :wait nil :input :stream :output :stream :error :stream :external-format :latin-1)))
                (funcall fn process))
      (when process
        (sb-sys:without-interrupts
          ;; It does not get the terminal's Ctrl-C, as it is in a process group of its own
          (when (sb-ext:process-alive-p process) (ignore-errors (sb-ext:process-kill process 9)))
          (sb-ext:process-wait process)
          (ignore-errors (close (sb-ext:process-input process) :abort t))
          (ignore-errors (sb-ext:process-close process)))))))

(defun without-users (text)
  "text without the name and password that a URL in it, a proxy's, may have."
  (let* ((start (search "://" text)) (end (position #\@ text :from-end t)))
    (cond ((and start end (< start end)) (format nil "~a://...~a" (subseq text 0 start) (subseq text end)))
          ;; A proxy may be written without one. Its password can have any character in it
          ((and end (not start)) (format nil "~a...~a" (subseq text 0 (let ((quote (position #\' text :end end))) (if quote (1+ quote) 0))) (subseq text end)))
          (t text))))

(defun sha256-of (octets)
  (let ((program (find-program "sha256sum" "shasum")))
    (call-with-program (lambda (process)
                         (handler-case (write-sequence octets (sb-ext:process-input process)) (stream-error () nil))
                         (ignore-errors (close (sb-ext:process-input process)))
                         (let* ((line (or (read-line (sb-ext:process-output process) nil) "")) (sum (string-downcase (subseq line 0 (position #\Space line)))))
                           (sb-ext:process-wait process)
                           (unless (and (eql 0 (sb-ext:process-exit-code process)) (= 64 (length sum))) (lerror "linux: ~a did not work" program))
                           sum))
                       program (if (string= program "shasum") '("-a" "256") '()))))

(defvar *fetch-protocols* "=https" "What curl may use, also where it is sent on to")

(defun download (url size)
  "The octets at url, which have to be size. Nothing of this computer's is sent but what any request has."
  (call-with-program
   (lambda (process)
     (let* ((octets (make-array (1+ size) :element-type '(unsigned-byte 8))) ; one more, to see that there is no more
            (n (read-sequence octets (sb-ext:process-output process))))
       (when (> n size) (lerror "linux: ~a has more than the ~:d octets it should have" url size))
       (sb-ext:process-wait process)
       (unless (and (eq :exited (sb-ext:process-status process)) (eql 0 (sb-ext:process-exit-code process)))
         (lerror "linux: ~a was not fetched: ~a" url
                 (let ((line (ignore-errors (read-line (sb-ext:process-error process) nil)))) (if line (without-users (remove-if-not #'graphic-char-p line)) "curl was ended"))))
       (unless (= n size) (lerror "linux: ~a has ~:d octets, not the ~:d it should have" url n size))
       (subseq octets 0 size)))
   "curl" (list "-q" "--silent" "--show-error" "--fail" "--globoff" "--location" "--max-redirs" "5" "--proto" *fetch-protocols* "--proto-redir" *fetch-protocols*
                "--connect-timeout" "30" "--speed-time" "60" "--speed-limit" "1024" "--user-agent" "cl-linux" url)))

(defun fetch-part (part)
  "Fetch a part. It is under its name only once it is known to be the right one."
  (let ((octets (download (part-url part) (part-size part))))
    (unless (string= (sha256-of octets) (part-sha256 part))
      (lerror "linux: what ~a has is not the file it should be (its SHA-256 differs): it was not kept" (part-url part)))
    (with-new-file (stream directory) ("keep what was fetched" (part-native part) :supersede) (write-sequence octets stream))))

(defun fetch-missing ()
  "Fetch the parts that are not there, which the user has agreed to."
  (check-can-fetch)
  (dolist (p (missing-parts))
    (format *error-output* "~&fetching ~a (~a)...~%" (part-what p) (megabytes p))
    (finish-output *error-output*)
    (fetch-part p)))

(defun someone-there-p (stream)
  "Whether a question on stream can be answered by a person: not if it is read from a file or a pipe, whose y would be meant for another."
  (typecase stream
    (synonym-stream (someone-there-p (symbol-value (synonym-stream-symbol stream))))
    (two-way-stream (someone-there-p (two-way-stream-input-stream stream)))
    (sb-sys:fd-stream (interactive-stream-p stream))
    ;; An editor's
    (t t)))

(defun fetch-parts (&key (ask t))
  "Fetch the files that cl-linux needs and does not contain, unless they are there or the variables UNKERNEL_WASM and GO_LINUX_GUEST_END name
   the user's own: the Linux kernel (GPL-2.0-only) and go-linux's program in the guest (MIT), from GitHub, into the user's cache. What and from
   where is said before, and asked on *query-io* unless ask is nil. Returns whether all are there then: nil if the answer is no. A linux-error
   if one cannot be fetched or is not the file it should be, or a variable names a file that is not there; part-missing if nobody can be asked."
  (check-own-files *parts*)
  (let ((missing (missing-parts)))
    (when missing
      (check-can-fetch)
      (when (and ask (not (someone-there-p *query-io*)))
        (error 'part-missing :message (format nil "linux: missing: ~{~a~^ and ~}, and nobody can be asked whether to fetch: (cl-linux:fetch-parts :ask nil) does not ask"
                                              (mapcar #'part-what missing))))
      (describe-missing (if ask *query-io* *error-output*) missing)
      (when (and ask (not (handler-case (y-or-n-p "Fetch them?") (end-of-file () nil)))) (return-from fetch-parts nil))
      (fetch-missing))
    t))
