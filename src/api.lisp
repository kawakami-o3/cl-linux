;;;; The Lisp-shaped layer over the go-linux-shaped API: with-* forms that close what they open, machine-run in the
;;;; shape of uiop:run-program (with restarts for a program's exit status), a Cmd's standard streams as Lisp streams,
;;;; and print-object for the library's objects. Nothing here replaces the functions below it.

(in-package :cl-linux)

;;; ---- with-* ----

(defmacro closing ((var form close) &body body)
  "Bind var to form, run body, and call close on var however body is left. When body is left by a non-local exit (a
   condition being handled, a throw, a return-from), a failure of close is dropped, so that it does not hide what
   left body: as with-open-file, which aborts then. Declarations at the start of body are about var."
  (let ((done (gensym "DONE"))
        (decls (loop while (and (consp (first body)) (eq (first (first body)) 'declare)) collect (pop body))))
    `(let ((,var ,form) (,done nil))
       ,@decls
       (unwind-protect (multiple-value-prog1 (progn ,@body) (setf ,done t))
         (if ,done (,close ,var) (ignore-errors (,close ,var)))))))

(defmacro with-machine ((m &rest new-machine-args) &body body)
  "Run body with m bound to a new machine (new-machine's arguments), and close the machine however body is left."
  `(closing (,m (new-machine ,@new-machine-args) machine-close) ,@body))

(defmacro with-snapshot ((s m &rest machine-snapshot-args) &body body)
  "Run body with s bound to a snapshot of machine m (machine-snapshot), and close the snapshot however body is left."
  `(closing (,s (machine-snapshot ,m ,@machine-snapshot-args) snapshot-close) ,@body))

(defmacro with-snapshot-file ((s source) &body body)
  "Run body with s bound to the snapshot read from source (read-snapshot), and close the snapshot however body is left."
  `(closing (,s (read-snapshot ,source) snapshot-close) ,@body))

(defmacro with-restored-machine ((m snapshot &rest restore-machine-args) &body body)
  "Run body with m bound to a machine restored from snapshot (restore-machine), and close the machine however body is left."
  `(closing (,m (restore-machine ,snapshot ,@restore-machine-args) machine-close) ,@body))

(defmacro with-host-dir ((d path) &body body)
  "Run body with d bound to the host directory path (a string or a pathname) opened by open-host-dir, and close it
   however body is left."
  `(closing (,d (open-host-dir ,path) host-dir-close) ,@body))

(defmacro with-machine-fs ((fs m &rest args) &body body)
  "Run body with fs bound to the machine's file system (machine-fs), and close it however body is left."
  `(closing (,fs (machine-fs ,m ,@args) guest-fs-close) ,@body))

(defun close-guest-file-once (f)
  "Close f unless it was closed: the one that marks it closed asks the guest (guest-file-close's compare-and-swap)."
  (handler-case (guest-file-close f)
    (path-error (e) (unless (error-is e :closed) (error e)))))

(defun open-guest-file (process path open-args)
  (if open-args (apply #'process-open-file process path open-args) (process-open process path)))

(defmacro with-guest-file ((f process path &rest open-args) &body body)
  "Run body with f bound to the guest file path opened by process (process-open-file's flags and perm, or
   process-open's read-only open when none are given), and close it however body is left, unless body closed it."
  `(closing (,f (open-guest-file ,process ,path (list ,@open-args)) close-guest-file-once) ,@body))

(defmacro with-open-guest-file ((s process path &rest open-args) &body body)
  "As with-guest-file, with s bound to a stream on the file (guest-file-stream): what was written to the stream is
   sent, and the file closed, however body is left."
  (let ((f (gensym "F")))
    `(closing (,f (open-guest-file ,process ,path (list ,@open-args)) close-guest-file-once)
       (closing (,s (guest-file-stream ,f) close) ,@body))))

(defmacro with-guest-connection ((c m network address &rest args) &body body)
  "Run body with c bound to a connection to address of the guest (machine-dial's arguments), and close it however
   body is left."
  `(closing (,c (machine-dial ,m ,network ,address ,@args) close) ,@body))

(defmacro with-network-server ((s n address function) &body body)
  "Run body with s bound to a server on the network of machines n (machine-network-serve), and take it off the network however body is
   left. Calls of function that were begun go on."
  `(closing (,s (machine-network-serve ,n ,address ,function) network-server-close) ,@body))

(defmacro with-published-port ((p m network host-address guest-address) &body body)
  "Run body with p bound to an address of the guest published on the host (machine-publish), and stop listening
   however body is left."
  `(closing (,p (machine-publish ,m ,network ,host-address ,guest-address) published-port-close) ,@body))

;;; ---- A Cmd's standard streams ----

(defun cmd-stdin-stream (c)
  "A stream to the program's standard input (write bytes or characters; close it to end the input). Call before
   the Cmd starts. What is written is buffered: finish-output sends it, as to a program that answers each line."
  (make-bpipe-stream (cmd-stdin-pipe c) :direction :output))

(defun cmd-stdout-stream (c)
  "A stream from the program's standard output (read bytes or characters, read-line...). Call before the Cmd
   starts. Output that is not read holds up the program once 256 KiB waits, and cmd-wait with it: read it to its end,
   or close the stream to drop the rest. What arrived stays readable after cmd-wait."
  (make-bpipe-stream (cmd-stdout-pipe c) :direction :input))

(defun cmd-stderr-stream (c)
  "A stream from the program's standard error, as cmd-stdout-stream."
  (make-bpipe-stream (cmd-stderr-pipe c) :direction :input))

;;; ---- machine-run ----

(defun character-stream-p (s)
  (and (streamp s) (not (typep s 'octet-stream)) (subtypep (stream-element-type s) 'character)))

(defun text-source (stream)
  "A source (buf start end -> count) reading a character stream as UTF-8: what is there, once a character is (an
   interactive stream's line goes to the program when it is typed)."
  (let ((chars (make-string 8192)) (pending (make-array 0 :element-type '(unsigned-byte 8))) (at 0))
    (lambda (buf start end)
      (when (= at (length pending))
        (let ((n 0))
          (let ((c (read-char stream nil)))
            (when c
              (setf (char chars 0) c n 1)
              (loop while (< n (length chars))
                    do (let ((c (read-char-no-hang stream nil)))
                         (unless c (return))
                         (setf (char chars n) c)
                         (incf n)))))
          (setf pending (utf8 (subseq chars 0 n)) at 0)))
      (let ((n (min (- end start) (- (length pending) at))))
        (replace buf pending :start1 start :start2 at :end2 (+ at n))
        (incf at n)
        n))))

(defun text-sink (stream)
  "A sink (data start end) writing UTF-8 to a character stream, and a function that writes what it holds back: a
   character cut between two pieces is written once its last byte comes, or as U+FFFD by the second function."
  (let ((tail (make-array 0 :element-type '(unsigned-byte 8))))
    (flet ((put (bytes)
             (write-string (sb-ext:octets-to-string (coerce bytes '(simple-array (unsigned-byte 8) (*)))
                                                    :external-format '(:utf-8 :replacement #\ufffd))
                           stream)
             (force-output stream)))
      (values (lambda (d s e)
                (let* ((bytes (concatenate '(vector (unsigned-byte 8)) tail (subseq d s e)))
                       (cut (utf8-complete-end bytes)))
                  (setf tail (subseq bytes cut))
                  (put (subseq bytes 0 cut))))
              (lambda ()
                (when (plusp (length tail))
                  (put (shiftf tail (make-array 0 :element-type '(unsigned-byte 8))))))))))

(defun utf8-complete-end (bytes)
  "Where bytes stop being whole UTF-8 characters: before a lead byte whose sequence is cut short at the end."
  (let ((n (length bytes)))
    (loop for back from 1 to (min 3 n)
          do (let ((b (aref bytes (- n back))))
               (cond ((< b #x80) (return-from utf8-complete-end n))
                     ((>= b #xc0)
                      (let ((len (cond ((< b #xe0) 2) ((< b #xf0) 3) (t 4))))
                        (return-from utf8-complete-end (if (> len back) (- n back) n)))))))
    n))

(defun run-destination (spec lock limited)
  "An output spec of machine-run -> (values sink collect finish): sink gets the output (nil drops it), collect makes
   the value returned from what sink got, finish writes what sink holds back once the output has ended. A stream is
   written under lock (both outputs may go to one stream, from two threads); what is collected counts against the
   output budget (limited)."
  (case spec
    ((:string :lines :octets)
     (let ((b (make-obuf)))
       (values (funcall limited (obuf-sink b))
               (lambda ()
                 (ecase spec
                   (:octets (obuf-octets b))
                   (:string (obuf-string b))
                   (:lines (with-input-from-string (in (obuf-string b))
                             (loop for line = (read-line in nil) while line collect line)))))
               (constantly nil))))
    ((nil) (values nil (constantly nil) (constantly nil)))
    (t (let ((stream (if (eq spec t) *standard-output* spec)))
         (check-type stream stream)
         (multiple-value-bind (write finish)
             (if (character-stream-p stream) (text-sink stream) (values (sink-writer stream) (constantly nil)))
           (values (lambda (d s e) (sb-thread:with-recursive-lock (lock) (funcall write d s e)))
                   (constantly nil)
                   (lambda () (sb-thread:with-recursive-lock (lock) (funcall finish)))))))))

(defun machine-run (m args &key input output error-output ignore-error-status timeout directory env user)
  "Run the program args (a list: its name, then its arguments) in the guest to its end, in the shape of
   uiop:run-program. Returns (values output error-output exit-code).

   input is what the program reads: a string (as UTF-8), octets, or a stream (characters are sent as UTF-8);
   nil gives it no input. output and error-output say where its output goes: :string, :lines (a list of its
   lines) or :octets to return it, a stream to write it to (t: the *standard-output* of the caller, not a file
   descriptor as with uiop; a stream of characters gets UTF-8 decoded, so give a file opened with :element-type
   (unsigned-byte 8) for the bytes as they are), nil to drop it; error-output :output sends it where output goes. directory, env (a
   list of \"NAME=value\") and user are those of machine-command's Cmd.

   A program that ends with another exit code than 0 (code -1 for a signal, which the exit-error names) signals
   exit-error, unless ignore-error-status, with these restarts: continue returns the values all the same,
   use-value returns the one value given instead, and retry runs the program again (when input is nil, a string or
   octets: a stream cannot be read twice). The exit-error has the start of standard error when error-output drops it.
   Past timeout or the machine's exec-timeout, the program is killed and deadline-exceeded is signaled. What is
   returned (not what goes to a stream) counts against the machine's max-exec-output-bytes: past it, the program is
   killed and output-limit is signaled."
  (loop
    (let ((c (apply #'machine-command m args))
          (lock (sb-thread:make-mutex :name "machine-run output")))
      (setf (cmd-dir c) directory (cmd-env c) env (cmd-user c) user
            (cmd-stdin c) (if (character-stream-p input) (text-source input) input))
      (multiple-value-bind (limited over-p) (output-budget (machine-max-output m))
        (multiple-value-bind (out-sink out-value out-finish) (run-destination output lock limited)
          (multiple-value-bind (err-sink err-value err-finish)
              (cond ((not (eq error-output :output)) (run-destination error-output lock limited))
                    ;; A stream gets a writer of its own for each output (each holds back its own cut character)
                    ((or (streamp output) (eq output t)) (run-destination output lock limited))
                    (t (values out-sink (constantly nil) (constantly nil))))
            (let ((first-err (and (null err-sink) (make-obuf))))
              (when first-err
                ;; Kept for the exit-error, as cmd-output does
                (setf err-sink (lambda (d s e)
                                 (let ((room (- 32768 (length (obuf-bytes first-err)))))
                                   (when (plusp room) (obuf-add first-err d s (min e (+ s room))))))))
              (setf (cmd-stdout c) (or out-sink (lambda (d s e) (declare (ignore d s e))))
                    (cmd-stderr c) err-sink)
              (let ((failure (unwind-protect
                                  (handler-case (progn (cmd-run c :timeout timeout) nil)
                                    (exit-error (e) e)
                                    (error (e) (if (funcall over-p) nil (error e))))
                               (funcall out-finish)
                               (funcall err-finish))))
                (when (funcall over-p)
                  (error 'output-limit
                         :result (make-exec-result
                                  :stdout (let ((v (ignore-errors (funcall out-value)))) (if (stringp v) v ""))
                                  :stderr "" :exit-code -1)))
                (let ((code (if failure (exit-error-code failure) 0))
                      (out (funcall out-value)) (err (funcall err-value)))
                  (when (or (null failure) ignore-error-status)
                    (return (values out err code)))
                  (when first-err (setf (exit-error-stderr failure) (obuf-octets first-err)))
                  (restart-case (error failure)
                    (continue ()
                      :report "Return the program's output and exit status all the same."
                      (return (values out err code)))
                    (use-value (value)
                      :report "Return a value given instead."
                      :interactive (lambda () (format *query-io* "Value (evaluated): ") (list (eval (read *query-io*))))
                      (return value))
                    (retry ()
                      :report "Run the program again."
                      :test (lambda (c)
                              (declare (ignore c))
                              (or (null input) (stringp input) (typep input '(vector (unsigned-byte 8)))))
                      nil)))))))))))

;;; ---- print-object ----

(defmacro printing ((object stream) &body body)
  "Print object as #<TYPE ... {address}>, the ... by body; if body fails (an object half made, or broken), with
   nothing in its place: printing in the debugger must not fail."
  `(print-unreadable-object (,object ,stream :type t :identity t)
     (handler-case (progn ,@body) (error () nil))))

(defun shortened (text &optional (max 40))
  (if (> (length text) max) (concatenate 'string (subseq text 0 (- max 3)) "...") text))

(defmethod print-object ((m machine) stream)
  (printing (m stream)
    (format stream "~:[running~;stopped~]" (or (machine-closed m) (machine-result m)))))

(defmethod print-object ((c cmd) stream)
  (printing (c stream)
    (let ((p (cmd-process c)))
      (format stream "~s ~a" (shortened (cmd-string c))
              (cond ((null p) "not started")
                    ((not (sp-finished p)) "running")
                    (t (let ((st (sp-status p)))
                         (cond ((null st) "ended")
                               ((getf st :signaled) (format nil "killed by ~a" (signal-string (getf st :code))))
                               (t (format nil "exited ~d" (getf st :code)))))))))))

(defmethod print-object ((p process) stream)
  (printing (p stream)
    (format stream "~d ~s" (process-pid p) (shortened (or (first (process-args p)) "")))))

(defmethod print-object ((f guest-file) stream)
  (printing (f stream)
    (format stream "~s~:[~; closed~]" (shortened (guest-file-name f)) (guest-file-closed f))))

(defmethod print-object ((fs guest-fs) stream)
  (printing (fs stream)
    (format stream "~:[open~;closed~]" (guest-fs-closed fs))))

(defmethod print-object ((c guest-connection) stream)
  (printing (c stream)
    (format stream "~a ~a~:[ closed~;~]" (guest-connection-network c) (guest-connection-address c) (open-stream-p c))))

(defmethod print-object ((p published-port) stream)
  (printing (p stream)
    (format stream "~a ~a:~d -> ~a~:[~; closed~]" (published-port-network p) (published-port-host p)
            (published-port-port p) (published-port-guest p) (published-port-closed p))))

(defmethod print-object ((c child) stream)
  (printing (c stream)
    (format stream "~d" (child-pid c))))
