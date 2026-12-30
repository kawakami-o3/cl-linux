;;;; bundle: an executable that has the kernel in it, and a container's image or not.
;;;;
;;;; The file is what sb-ext:save-lisp-and-die makes, SBCL's runtime and a core, with the image behind it. SBCL finds the core by the file's last
;;;; 16 octets, the core's position and a magic number, so those are written once more behind the image. The image is read where it is, never as a
;;;; whole: its size does not count for the heap.
;;;;
;;;; Saving ends the process that does it, so that is a fork of this one, which puts the parts together and cleans up. A process can be forked
;;;; only while it has one thread: this command runs on the main one, unlike the others.
(in-package :cl-linux/command)

(defconstant +core-mark+ 16 "The octets at the end of an executable that tell where its core begins")

;;; ---- The executable's start ----

(defvar *kept-streams* '() "Streams whose descriptors must not be closed as garbage")

(defun plug-standard-streams ()
  "Open what is closed of the standard streams: the next files that are opened would take their places, and a guest read or write those."
  (flet ((plug (fd)
           (let ((null (sb-posix:open "/dev/null" sb-posix:o-rdwr)))
             (unless (= null fd) (sb-posix:dup2 null fd) (sb-posix:close null)))))
    (dotimes (fd 3) (unless (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd)) (plug fd)))
    ;; SBCL has opened the terminal by now, in the first of those places
    (let ((tty sb-sys:*tty*))
      (when (and (typep tty 'sb-sys:fd-stream) (<= (sb-sys:fd-stream-fd tty) 2))
        (push tty *kept-streams*)
        (setf sb-sys:*tty* (make-two-way-stream sb-sys:*stdin* sb-sys:*stdout*))
        (plug (sb-sys:fd-stream-fd tty))))))

(defun own-image (size)
  "The image of size octets in the executable that runs."
  (let* ((path (sb-ext:native-namestring sb-ext:*runtime-pathname*)) (whole (sb-posix:stat-size (sb-posix:stat path))))
    (open-image-file path :start (- whole +core-mark+ size) :size size)))

(defun directory-for-temporaries () (let ((d (sb-ext:posix-getenv "TMPDIR"))) (if (member d '(nil "") :test #'equal) "/tmp" (string-right-trim "/" d))))

(defun start (options args size)
  "The executable's program: the command, or if size is given its own image's, with the options and arguments it was made with."
  (plug-standard-streams)
  (setf *random-state* (make-random-state t) (car *signals*) '()) ; the saved state is the same at every start
  ;; Not the program without them: that may be another than was meant
  (unless sb-ext:*posix-argv* (complain "the arguments are not UTF-8") (uiop:quit 2 nil))
  (let ((*package* (find-package :cl-user)) (argv (rest sb-ext:*posix-argv*)))
    (if size
        (uiop:quit (call-with-signals (lambda () (run-image (append options '("image") (or argv args)) (lambda () (own-image size))))) nil)
        (apply #'main argv))))

;;; ---- Making it ----

(defun check-signals ()
  "Leave the command if a signal has come."
  (when (car *signals*) (leave (+ 128 (first (car *signals*))))))

(defun call-in-child (what fn)
  "Call fn in a fork of this process, and wait for its end; an error if that is not one with 0, which fn returning means."
  (finish-output) (finish-output *error-output*)
  (let ((pid (sb-posix:fork)))
    (when (zerop pid)
      ;; It must never unwind: this process's cleaning up is not its own
      (let ((code 1))
        (unwind-protect
             (handler-case (progn (dolist (s (list sb-unix:sigint sb-unix:sigterm sb-unix:sighup)) (sb-sys:enable-interrupt s :default))
                                  (funcall fn)
                                  (setf code 0))
               (serious-condition (e) (complain e)))
          (sb-ext:exit :code code :abort t))))
    (let ((ended nil))
      (unwind-protect
           (loop
             (multiple-value-bind (done status) (sb-posix:waitpid pid sb-posix:wnohang)
               (when (= done pid)
                 (setf ended t)
                 ;; A Ctrl-C reaches both
                 (unless (eql status 0) (sleep 0.1) (check-signals) (lerror "linux: bundle: ~a failed" what))
                 (return)))
             (check-signals)
             (sleep 0.05))
        (unless ended
          (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
          (ignore-errors (sb-posix:waitpid pid 0))
          ;; What it was compiling (compile-to-cache)
          (ignore-errors (mapc #'delete-file (directory (format nil "~aF*.~d-*.*" (default-cache) pid) :resolve-symlinks nil))))))))

(defun warm-up (options image directory)
  "Run a machine as the executable will, for the kernel's functions that it needs to be compiled and in the cache. directory: an empty one to mount."
  (flet ((try (mounts)
           (with-machine (m :image image :memory-bytes (* 1024 1024 (getf options :memory 512)) :mounts mounts
                            :network (if image (network options) t) :jit (jit-option options))
             ;; An image need not have a shell
             (ignore-errors
              (machine-exec m (list "sh" "-c" "cd /tmp && echo a | cat > cl-linux.$$ && ls -l / > /dev/null; rm -f cl-linux.$$
if cd /mnt; then echo a > f; cat f; ls -l; mkdir d; mv f d; rm -r d; fi") :timeout 60)))))
    (let ((fs (open-host-dir directory)))
      (unwind-protect (handler-case (try (list (make-mount :path "/mnt" :fs fs)))
                        ;; Mounts need macOS
                        (error () (try '())))
        (host-dir-close fs)))))

(defun warm-up-in-child (options image)
  (let ((directory (sb-posix:mkdtemp (format nil "~a/cl-linux-XXXXXX" (directory-for-temporaries)))))
    (unwind-protect (call-in-child "a first run" (lambda () (warm-up options image directory)))
      (uiop:delete-directory-tree (sb-ext:parse-native-namestring directory nil *default-pathname-defaults* :as-directory t) :validate t))))

(defun save-core (file options args size)
  "Make this process, and nothing else, the executable file. It does not return."
  (let ((null (sb-posix:open "/dev/null" sb-posix:o-wronly))) (sb-posix:dup2 null 1)) ; SBCL tells what it saves
  (sb-ext:disable-debugger)
  (apply #'sb-ext:save-lisp-and-die (sb-ext:parse-native-namestring file) :executable t :save-runtime-options t
         :toplevel (lambda () (start options args size))
         (when (member :sb-core-compression *features*) '(:compression 9))))

(defun append-image (file fd start size)
  "Put the size octets of fd from start behind the executable file, in front of a copy of its mark."
  (with-open-file (out (sb-ext:parse-native-namestring file) :direction :io :if-exists :overwrite :element-type '(unsigned-byte 8))
    ;; save-lisp-and-die lets everybody read and run it, whatever the umask
    (let ((mask (sb-posix:umask #o77))) (sb-posix:umask mask) (sb-posix:fchmod (sb-sys:fd-stream-fd out) (logandc2 #o777 mask)))
    (let* ((end (file-length out)) (mark (make-array +core-mark+ :element-type '(unsigned-byte 8))) (buffer (make-array 1048576 :element-type '(unsigned-byte 8))))
      (flet ((word (at) (loop for i below 8 sum (ash (aref mark (+ at i)) (* 8 i)))))
        (when (> end +core-mark+)
          (file-position out (- end +core-mark+))
          (read-sequence mark out))
        ;; "SBCL" as a number; the core begins where the runtime ends
        (unless (and (= (word 8) #x5342434c) (< 0 (word 0) end)) (lerror "linux: bundle: this SBCL's executables are not as those cl-linux knows"))
        (when size
          (file-position out end)
          (sb-posix:lseek fd start sb-posix:seek-set)
          (loop with left = size while (plusp left)
                do (check-signals)
                   (let ((n (sb-sys:with-pinned-objects (buffer) (sb-posix:read fd (sb-sys:vector-sap buffer) (min left (length buffer))))))
                     (when (zerop n) (lerror "linux: bundle: the image ends early"))
                     (write-sequence buffer out :end n)
                     (decf left n)))
          (write-sequence mark out))))))

(defun make-bundle (file options option-argv args image)
  ;; Beside file, under a name that is not longer than one can be
  (let ((temporary (format nil "~acl-linux-~d.tmp" (subseq file 0 (1+ (or (position #\/ file :from-end t) -1))) (sb-posix:getpid))) (fd nil) (made nil) (size (and image (image-file-size image))))
    (unwind-protect
         (progn
           ;; First of all, as the rest takes long
           (handler-case (sb-posix:close (sb-posix:open temporary (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly) #o700))
             (sb-posix:syscall-error (e) (lerror "linux: bundle: ~a: ~a" file (sb-int:strerror (sb-posix:syscall-errno e)))))
           (setf made t)
           ;; Open from now on: the cache may let go of the file meanwhile
           (when image (setf fd (sb-posix:open (image-file-path image) sb-posix:o-rdonly)))
           (warm-up-in-child options image)
           (load-kernel :jit (eq t (jit-option options)) :before-each #'check-signals)
           (check-signals)
           (call-in-child "saving" (lambda () (save-core temporary option-argv args size)))
           (append-image temporary fd (or (and image (image-file-start image)) 0) size)
           (check-signals)
           (sb-posix:rename temporary file)
           (setf made nil))
      (when fd (sb-posix:close fd))
      (when made (ignore-errors (sb-posix:unlink temporary))))))

(defun bundle (argv)
  (multiple-value-bind (options rest) (read-options argv (cons :output *run-options*))
    (let ((file (getf options :output)) (image nil) (option-argv (ldiff argv rest)))
      (when (or (null file) (string= file "") (and (null rest) (cddr options))) (usage))
      ;; What is wrong is told now, not when the executable runs
      (mapc #'parse-port (getf options :publish)) (mapc #'parse-volume (getf options :volume)) (parse-env (getf options :env))
      (network options) (jit-option options)
      (when (and (equal (getf options :entrypoint) "") (null (rest rest))) (misuse "--entrypoint \"\" leaves no program to run: give one after IMAGE"))
      (when (ignore-errors (= sb-posix:s-ifdir (logand sb-posix:s-ifmt (sb-posix:stat-mode (sb-posix:stat file))))) (misuse "-o ~a: it is a directory" file))
      (let ((code (call-with-signals (lambda ()
                                       (check-kernel)
                                       (load-oci)
                                       (when rest (setf image (oci :ensure-image (first rest))))
                                       0))))
        (unless (eql code 0) (leave code)))
      (note-signals sb-unix:sighup)
      (make-bundle file options option-argv (rest rest) image)
      0)))
