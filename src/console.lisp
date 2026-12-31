;;;; Working with a machine by hand: machine-shell runs a program of the guest on this Lisp's terminal (with a
;;;; terminal of its own in the guest, as go-linux's golinux run -t) or, without one, on the REPL's streams, a line at
;;;; a time; run-console boots the kernel on this terminal (golinux console); machine-console-input types on the
;;;; kernel's console.

(in-package :cl-linux)

;;; ---- This process's terminal ----

(defun fd-terminal-p (fd) (eql 1 (sb-unix:unix-isatty fd)))

(defun stdin-stream-p (s)
  "Whether s reads this process's file descriptor 0 (and not, say, an editor's REPL stream)."
  (loop (typecase s
          (synonym-stream (setf s (symbol-value (synonym-stream-symbol s))))
          (two-way-stream (setf s (two-way-stream-input-stream s)))
          (sb-sys:fd-stream (return (eql (sb-sys:fd-stream-fd s) 0)))
          (t (return nil)))))

(defun this-terminal-p ()
  "Whether this Lisp talks with a terminal: its file descriptors 0 and 1 are one, and *standard-input* reads 0."
  (and (fd-terminal-p 0) (fd-terminal-p 1) (stdin-stream-p *standard-input*)))

(defun call-with-raw-terminal (fd fn)
  "Call fn with the terminal of fd in the mode in which every key goes to the reader as it is typed, unechoed and
   without meaning to this side (the guest's terminal gives keys their meaning), and put it back however fn is left.
   fd that is no terminal is left as it is."
  (let ((saved (and (fd-terminal-p fd) (ignore-errors (sb-posix:tcgetattr fd)))))
    (if (null saved)
        (funcall fn)
        (let ((raw (sb-posix:tcgetattr fd)))
          (setf (sb-posix:termios-iflag raw)
                (logandc2 (sb-posix:termios-iflag raw)
                          (logior sb-posix:ignbrk sb-posix:brkint sb-posix:parmrk sb-posix:istrip sb-posix:inlcr
                                  sb-posix:igncr sb-posix:icrnl sb-posix:ixon))
                (sb-posix:termios-oflag raw) (logandc2 (sb-posix:termios-oflag raw) sb-posix:opost)
                (sb-posix:termios-lflag raw)
                (logandc2 (sb-posix:termios-lflag raw)
                          (logior sb-posix:echo sb-posix:echonl sb-posix:icanon sb-posix:isig sb-posix:iexten))
                (sb-posix:termios-cflag raw)
                (logior (logandc2 (sb-posix:termios-cflag raw) (logior sb-posix:csize sb-posix:parenb)) sb-posix:cs8))
          (let ((cc (sb-posix:termios-cc raw)))
            (setf (aref cc sb-posix:vmin) 1 (aref cc sb-posix:vtime) 0))
          ;; What Lisp holds back goes out before: with OPOST off, a newline no longer returns the carriage
          (finish-output *standard-output*) (finish-output *error-output*)
          ;; TCSANOW, not TCSAFLUSH: keys typed already are kept for the guest
          (sb-posix:tcsetattr fd sb-posix:tcsanow raw)
          (unwind-protect (progn (setf *raw-terminal* t) (funcall fn)) ; set, not bound: other threads write to the terminal
            (setf *raw-terminal* nil)
            (ignore-errors (sb-posix:tcsetattr fd sb-posix:tcsanow saved)))))))

(defmacro with-raw-terminal ((&optional (fd 0)) &body body)
  `(call-with-raw-terminal ,fd (lambda () ,@body)))

(defconstant +tiocgwinsz+ #+darwin #x40087468 #-darwin #x5413)

(defun terminal-size (&optional (fd 0))
  "(values rows cols) of the terminal of fd, or nil (no terminal, or one that tells no size). ioctl is variadic:
   sb-posix's call passes it rightly where a foreign call of fixed arguments would not."
  (sb-alien:with-alien ((size (array (sb-alien:unsigned 16) 4)))
    (when (ignore-errors (sb-posix:ioctl fd +tiocgwinsz+ (sb-alien:sap-alien (sb-alien:alien-sap size) (* t))) t)
      (let ((rows (sb-alien:deref size 0)) (cols (sb-alien:deref size 1)))
        (when (and (plusp rows) (plusp cols)) (values rows cols))))))

(defun take-typeahead ()
  "What this Lisp's standard input has read from file descriptor 0 already and not given out (typed after the
   form that called us), as octets: a reader of fd 0 would never see it. Only from a terminal: from a pipe, the
   read could wait for the rest of a character, and bytes that are no text would be changed."
  (let ((chars (and (fd-terminal-p 0) (stdin-stream-p *standard-input*)
                    (loop for c = (read-char-no-hang sb-sys:*stdin* nil nil) while c collect c))))
    (and chars (utf8 (coerce chars 'string)))))

(defun write-fd (fd data start end)
  "Write data[start,end) to fd, all of it."
  (sb-sys:with-pinned-objects (data)
    (loop while (< start end)
          do (multiple-value-bind (n err) (sb-unix:unix-write fd data start (- end start))
               (cond (n (incf start n))
                     ((eql err sb-unix:eintr))
                     ;; fd 1 made non-blocking by another process that shares it
                     ((eql err sb-unix:ewouldblock) (sb-sys:wait-until-fd-usable fd :output))
                     (t (error 'linux-error :message (format nil "write to file descriptor ~d: ~a" fd
                                                             (sb-int:strerror err)))))))))

(defun pump-fd (fd until put &key (escape nil))
  "On a thread of its own: read what comes on fd and give it to put (octets), until (funcall until) is true, fd
   ends (put gets nil) or the escape byte comes (put gets :escape). Returns the thread."
  (sb-thread:make-thread
   (lambda ()
     (let ((buf (make-array 4096 :element-type '(unsigned-byte 8))))
       (loop until (funcall until)
             do (when (sb-sys:wait-until-fd-usable fd :input 0.1)
                  (multiple-value-bind (n err) (sb-sys:with-pinned-objects (buf) (sb-unix:unix-read fd (sb-sys:vector-sap buf) (length buf)))
                    (cond ((and (null n) (eql err sb-unix:eintr)))
                          ((or (null n) (zerop n)) (funcall put nil) (return))
                          (t (let ((at (and escape (position escape buf :end n))))
                               (when (and at (plusp at)) (funcall put (subseq buf 0 at)))
                               (when at (funcall put :escape) (return))
                               (funcall put (subseq buf 0 n))))))))))
   :name (format nil "input from fd ~d" fd)))

(defclass fd-octet-stream (octet-stream)
  ((fd :initarg :fd :reader fd-octet-stream-fd)
   (gone :initform nil :accessor fd-octet-stream-gone))
  (:documentation "Bytes written to a file descriptor of this process (for a machine's console on the terminal).
   Once the reader has gone (a pipe's, as cl-linux console | head), the rest is dropped: the machine goes on."))

(defmethod octet-sink-write ((s fd-octet-stream) buf start end)
  (unless (fd-octet-stream-gone s)
    (handler-case (write-fd (fd-octet-stream-fd s) buf start end)
      (linux-error () (setf (fd-octet-stream-gone s) t)))))

;;; ---- machine-shell ----

(defun exit-code-of (c)
  "Wait for c's end: its exit code (128 and the signal's number for a signal)."
  (handler-case (progn (cmd-wait c) 0)
    (exit-error (e) (if (plusp (exit-error-signal e)) (+ 128 (exit-error-signal e)) (exit-error-code e)))))

(defmacro waiting-for-program ((c) &body cleanup)
  "Wait for c's exit code; then (however the wait is left) run cleanup. If the wait is left before the program has
   ended (an abort, an interrupt from the editor, an error), the program is killed first: nobody is there to talk
   to it."
  (let ((code (gensym "CODE")) (finished (gensym "FINISHED")))
    `(let ((,finished nil) (,code nil))
       (unwind-protect (progn (setf ,code (exit-code-of ,c) ,finished t) ,code)
         (unless ,finished (ignore-errors (cmd-signal ,c +sigkill+)))
         ,@cleanup))))

(defun resolved-stream (s)
  "The stream s reads from: synonym streams followed (in this thread, whose bindings an editor's REPL sets) and
   two-way streams' input sides."
  (loop (typecase s
          (synonym-stream (setf s (symbol-value (synonym-stream-symbol s))))
          (two-way-stream (setf s (two-way-stream-input-stream s)))
          (t (return s)))))

(defun shell-on-terminal (c escape)
  (let ((in (make-bpipe)) (done nil) (escaped nil))
    (multiple-value-bind (rows cols) (terminal-size)
      (setf (cmd-terminal c) (make-terminal :rows (or rows 0) :cols (or cols 0)
                                            :term (or (sb-ext:posix-getenv "TERM") "xterm"))))
    (setf (cmd-stdin c) in
          (cmd-stdout c) (lambda (d s e) (write-fd 1 d s e))
          (cmd-stderr c) (lambda (d s e) (write-fd 2 d s e)))
    (let ((typeahead (take-typeahead)))
      (when typeahead (bpipe-write in typeahead)))
    (with-raw-terminal (0)
      (cmd-start c)
      (let ((pump (pump-fd 0 (lambda () done)
                           (lambda (data)
                             (case data
                               ((nil) (bpipe-close-write in))
                               ;; The way out when the program does not end: it is killed
                               (:escape (setf escaped t) (ignore-errors (cmd-signal c +sigkill+)))
                               (t (ignore-errors (bpipe-write in data)))))
                           :escape escape))
            ;; The window's size is looked at every quarter second, not taken from SIGWINCH: a Lisp signal handler
            ;; runs in whichever thread the signal stops, where hardly anything is safe to do
            (sizes (sb-thread:make-thread
                    (lambda ()
                      (let ((last (multiple-value-list (terminal-size))))
                        (loop until done
                              do (sleep 0.25)
                                 (let ((now (multiple-value-list (terminal-size))))
                                   (when (and (first now) (not (equal now last)))
                                     ;; After a failure it is not known what the size is
                                     (setf last (and (ignore-errors (cmd-resize c (first now) (second now)) t) now))
                                     (unless (or last done) (sleep 1)))))))
                    :name "machine-shell window size")))
        (let ((code (waiting-for-program (c)
                      (setf done t)
                      (sb-thread:join-thread pump :default nil)
                      ;; It may wait for a guest that does nothing any more
                      (sb-thread:join-thread sizes :default nil :timeout 5)
                      ;; The copy of standard input waits on in until it ends
                      (bpipe-close-write in))))
          (if escaped (+ 128 +sigkill+) code))))))

(defun shell-on-streams (c)
  (let* ((in (make-bpipe)) (input (resolved-stream *standard-input*)) (done nil)
         (fd (and (typep input 'sb-sys:fd-stream) (sb-sys:fd-stream-fd input)))
         (lock (sb-thread:make-mutex :name "machine-shell output")))
    (multiple-value-bind (out finish-out) (text-sink *standard-output*)
      (multiple-value-bind (err finish-err) (text-sink *standard-output*)
        (setf (cmd-stdin c) in
              (cmd-stdout c) (lambda (d s e) (sb-thread:with-mutex (lock) (funcall out d s e)))
              (cmd-stderr c) (lambda (d s e) (sb-thread:with-mutex (lock) (funcall err d s e))))
        (cmd-start c)
        ;; The lines are read on a thread of their own. An editor's REPL stream (SLIME's, Sly's) gets its input only
        ;; while a read is waiting on it, so that read waits, and is stopped once the program has ended. A file
        ;; descriptor's stream is read only when it has something, and never stopped in the middle of a read (that
        ;; would lose what its buffer holds).
        (let ((reader (sb-thread:make-thread
                       (lambda ()
                         (unwind-protect
                              (loop until done
                                    do (when (or (null fd) (listen input) (sb-sys:wait-until-fd-usable fd :input 0.1))
                                         (multiple-value-bind (line missing-newline) (read-line input nil nil)
                                           (unless line (return))
                                           (unless (ignore-errors
                                                    (bpipe-write in (utf8 (if missing-newline line (format nil "~a~%" line))))
                                                    t)
                                             (return)))))
                           (bpipe-close-write in)))
                       :name "machine-shell input")))
          (waiting-for-program (c)
            (setf done t)
            (unless fd
              (when (sb-thread:thread-alive-p reader)
                (ignore-errors (sb-thread:terminate-thread reader))))
            (sb-thread:join-thread reader :default nil :timeout (if fd 5 1))
            (bpipe-close-write in)
            (sb-thread:with-mutex (lock) (funcall finish-out) (funcall finish-err))))))))

(defun machine-shell (m &key (program '("sh")) user env directory (terminal :auto) (escape 29))
  "Run a program of the guest (sh by default) by hand, and return its exit code (128 and the signal's number if a
   signal ended it). On a terminal (terminal :auto and this Lisp's input and output are a terminal, or terminal t),
   the program gets a terminal of its own in the guest, of this one's size and TERM, and this terminal passes every
   key on as it is typed (Ctrl-C too) until the program ends (exit or Ctrl-D in a shell); the escape byte (29:
   Ctrl-], as telnet's; nil for none) kills it. Otherwise (an editor's REPL, a pipe) the program reads the lines of
   *standard-input* and writes to *standard-output*; the end of the input ends its input. If the call is left
   before the program has ended (an abort, an error), the program is killed."
  (let ((c (apply #'machine-command m program)))
    (setf (cmd-user c) user (cmd-env c) env (cmd-dir c) directory)
    (if (if (eq terminal :auto) (this-terminal-p) terminal)
        (shell-on-terminal c escape)
        (shell-on-streams c))))

;;; ---- The kernel's console ----

(defun machine-console-input (m data)
  "Type data (a string, as UTF-8, or octets) on the machine's console: the shell of the console reads it. What the
   console writes goes to new-machine's console."
  (check-live m)
  (let ((octets (if (stringp data) (utf8 data) (coerce data '(simple-array (unsigned-byte 8) (*))))))
    (with-state ((machine-state m)) (queue-input octets)))
  nil)

(defun network-waiter (m)
  "A thread that sees to the guest's network (wait-for-network) while the terminal is in use, and says so if it fails."
  (sb-thread:make-thread
   (lambda ()
     (handler-case (wait-for-network m)
       (error (e) (unless (machine-stopped-p m) (say-line "~a" e)))))
   :name "console network"))

(defun run-console (&key image (memory-bytes 0) network timeout (escape 29) (report t))
  "Boot a machine on this process's terminal, as go-linux's golinux console: its console writes to standard output
   (file descriptor 1), and what is typed goes to the console's shell (the terminal is raw: every key goes to the
   guest, Ctrl-C and Ctrl-Z too). Returns, with the machine closed, once the guest powers off (poweroff -f), after
   timeout seconds or at the escape byte (29: Ctrl-], as telnet's); the end of the input (a pipe's) is not the end.
   The value says which: (:escape), (:timeout) or how the machine stopped (machine-result's form: (:halt ...),
   (:panic ...)). report writes it to *error-output*. In an editor's REPL, whose streams are not this process's
   file descriptors, it signals an error: use machine-shell or machine-console-input there. network is new-machine's."
  (unless (stdin-stream-p *standard-input*)
    (error 'linux-error :message "linux: run-console needs this process's own terminal (*standard-input* reads something else): use machine-shell or machine-console-input"))
  ;; Its shell is of the kernel's own file system, not of the image
  (when (and image (container-image-p image))
    (lerror "linux: run-console cannot run a container's image: use machine-shell"))
  (finish-output *standard-output*)
  (let* ((out (make-instance 'fd-octet-stream :fd 1 :direction :output))
         (deadline (deadline-from timeout))
         (m (let ((*wait-for-network* nil)) (new-machine :image image :memory-bytes memory-bytes :network network :console out)))
         (waiter nil) (why nil) (lock (sb-thread:make-mutex :name "console")))
    (unwind-protect
         (with-raw-terminal (0)
           (when (machine-net m) (setf waiter (network-waiter m)))
           (let ((typeahead (take-typeahead)))
             (when typeahead (ignore-errors (machine-console-input m typeahead))))
           (let ((pump (pump-fd 0 (lambda () (sb-thread:with-mutex (lock) why))
                                (lambda (data)
                                  (case data
                                    ;; As go-linux's: the end of the input is not the console's end
                                    ((nil))
                                    (:escape (sb-thread:with-mutex (lock) (setf why (or why '(:escape)))))
                                    (t (ignore-errors (machine-console-input m data)))))
                                :escape escape)))
             (unwind-protect
                  (loop until (sb-thread:with-mutex (lock) why)
                        do (cond ((machine-stopped-p m)
                                  (sb-thread:with-mutex (lock) (setf why (or why (machine-result m)))))
                                 ((past-p deadline) (sb-thread:with-mutex (lock) (setf why (or why '(:timeout)))))
                                 (t (sleep 0.05))))
               (sb-thread:with-mutex (lock) (setf why (or why '(:aborted))))
               (sb-thread:join-thread pump :default nil))))
      (machine-close m)
      (when waiter (sb-thread:join-thread waiter :default nil))
      ;; Left in the middle of the guest's output: plain characters and a shown cursor again
      (when (fd-terminal-p 1)
        (let ((reset (sb-ext:string-to-octets (format nil "~c[0m~c[?25h" (code-char 27) (code-char 27)))))
          (ignore-errors (write-fd 1 reset 0 (length reset))))))
    (when report
      (format *error-output* "~&cl-linux: the console ended: ~(~{~a~^ ~}~)~%" why)
      (finish-output *error-output*))
    why))
