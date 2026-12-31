;;;; Sessions: have the guest's session service (kwtty, vsock port 1022) run programs. Same protocol as
;;;; go-linux's internal/session. One connection is one program. Here programs run with pipes.
;;;;
;;;; Frame (both directions): type u8, flags u8 (bit 0: critical; an unknown type is a failure instead of
;;;; being skipped), payload length u16, payload. Integers are little-endian. A connection is anything with
;;;; three functions: read, write and close (conn-ops). Either a vsock connection or a fake for tests will do.
(in-package :cl-linux)

(defconstant +session-port+ 1022)
(defconstant +frame-header-size+ 4)
(defconstant +max-frame-payload+ #xffff)
(defconstant +flag-critical+ 1)
;; Host->guest: OPEN DATA RESIZE SIGNAL EOF. Guest->host: OPENED DATA EXIT ERROR STDERR
(defconstant +f-open+ 1) (defconstant +f-opened+ 1) (defconstant +f-data+ 2) (defconstant +f-resize+ 3)
(defconstant +f-exit+ 4) (defconstant +f-error+ 5) (defconstant +f-signal+ 6) (defconstant +f-eof+ 7)
(defconstant +f-stderr+ 8)
(defconstant +protocol-version+ 1)
(defconstant +opt-critical+ #x80)
(defconstant +opt-term+ 1) (defconstant +opt-env+ 2) (defconstant +opt-arg+ 3) (defconstant +opt-cwd+ 4)
(defconstant +opt-pipes+ 5) (defconstant +opt-user+ 7)
(defconstant +feature-pipes+ 1 "OPENED features: can run with pipes")
(defconstant +feature-user+ 4 "OPENED features: honors USER")
(defconstant +exited-by-signal+ 1)
(defconstant +pipe-capacity+ (* 256 1024))
;;; What a program can be sent and need not read: the rest may wait in the guest, and all that is sent after it. A pipe there has 16
;;; pages (unless the program makes it smaller), of which small writes can leave almost half unused; a terminal keeps 4096 bytes.
(defconstant +pipe-room+ 32768)
(defconstant +terminal-room+ 4096)

;;; kind: :protocol (the guest refused or broke the protocol; go-linux's ProtocolError), :eof (the connection
;;; ended), :unexpected-eof (ended in the middle of a frame), :too-long (does not fit in a frame), :closed
;;; (after Close)
(define-condition session-error (error)
  ((message :initarg :message :reader session-error-message)
   (kind :initarg :kind :initform :protocol :reader session-error-kind))
  (:report (lambda (c s) (format s "session: ~a" (session-error-message c)))))
(define-condition session-too-long (session-error) () (:default-initargs :kind :too-long))
(define-condition session-closed (session-error) () (:default-initargs :message "closed" :kind :closed))

(defun session-fail (fmt &rest args) (error 'session-error :message (apply #'format nil fmt args)))

;;; Connection: read (buf start end -> number read, 0 at the end), write (octets), close, and taken (seconds -> whether the other end has
;;; received all that was written, or does in that time), which may be missing
(defstruct conn-ops read write close taken)

(defun vsock-conn-ops (c)
  (make-conn-ops :read (lambda (buf start end) (vsock-read c buf :start start :end end))
                 :write (lambda (data) (vsock-write c data))
                 :taken (lambda (timeout) (vsock-taken-p c timeout))
                 :close (lambda () (handler-case (vsock-close c) (vsock-error () nil)))))

(defun conn-read-full (conn n)
  "Read n bytes. Returns :eof if it ends before reading a single byte, :unexpected-eof if it ends partway."
  (let ((buf (make-array n :element-type '(unsigned-byte 8))) (got 0))
    (loop while (< got n)
          do (let ((k (funcall (conn-ops-read conn) buf got n)))
               (when (zerop k) (return-from conn-read-full (if (zerop got) :eof :unexpected-eof)))
               (incf got k)))
    buf))

;;; ---- Output stream (pipe) ----
;;; Carries one output stream from the frame reader to the user. Buffers up to +pipe-capacity+: when full, the
;;; frame reader stops, the guest stops on the connection credit, and the program waits on its own write (like
;;; a real pipe).

(defstruct (spipe (:constructor make-spipe ()))
  (lock (sb-thread:make-mutex :name "session pipe"))
  (q (sb-thread:make-waitqueue))
  (chunks nil) (size 0) (done nil) (err nil))

(defun spipe-write (p data)
  (sb-thread:with-mutex ((spipe-lock p))
    (let ((start 0))
      (loop while (and (< start (length data)) (not (spipe-done p)))
            do (let ((room (- +pipe-capacity+ (spipe-size p))))
                 (if (<= room 0)
                     (sb-thread:condition-wait (spipe-q p) (spipe-lock p))
                     (let ((n (min room (- (length data) start))))
                       (setf (spipe-chunks p) (nconc (spipe-chunks p) (list (subseq data start (+ start n)))))
                       (incf (spipe-size p) n) (incf start n)
                       (sb-thread:condition-broadcast (spipe-q p)))))))))

(defun spipe-close (p err)
  "End the stream. Buffered data can still be read; after that the reader gets err (nil means end). Keeps the
   first reason."
  (sb-thread:with-mutex ((spipe-lock p))
    (unless (spipe-done p) (setf (spipe-done p) t (spipe-err p) err))
    (sb-thread:condition-broadcast (spipe-q p))))

(defun spipe-read (p)
  "Return the next chunk, or nil at the end. If it ended with a failure, signal that condition."
  (sb-thread:with-mutex ((spipe-lock p))
    (loop until (spipe-chunks p)
          do (when (spipe-done p)
               (if (spipe-err p) (error (spipe-err p)) (return-from spipe-read nil)))
             (sb-thread:condition-wait (spipe-q p) (spipe-lock p)))
    (let ((c (pop (spipe-chunks p))))
      (decf (spipe-size p) (length c))
      (sb-thread:condition-broadcast (spipe-q p))
      c)))

(defun spipe-read-all (p)
  (let ((parts (loop for c = (spipe-read p) while c collect c)))
    (apply #'concatenate 'octets parts)))

;;; ---- Process ----

(defstruct (sprocess (:conc-name sp-))
  conn (pid 0) (pts 0)                  ; pts: the number of its terminal, if it has one
  state                                 ; its kernel's (kernel-state)
  (sent 0) (room +pipe-room+)           ; octets of standard input, counted before they are written
  (write-lock (sb-thread:make-mutex :name "session write"))
  (stdout (make-spipe)) (stderr (make-spipe))
  (done (sb-thread:make-semaphore)) (finished nil)
  (status nil) (err nil))

(defun frame-bytes (typ payload &optional (start 0) (end (length payload)))
  (let ((n (- end start)))
    (when (> n +max-frame-payload+)
      (error 'session-too-long :message (format nil "a payload of ~d bytes" n)))
    (let ((f (make-array (+ +frame-header-size+ n) :element-type '(unsigned-byte 8))))
      (setf (aref f 0) typ (aref f 1) +flag-critical+)
      (le-set f 2 2 n)
      (replace f payload :start1 +frame-header-size+ :start2 start :end2 end)
      f)))

(defun sp-write-frame (p typ payload &optional (start 0) (end (length payload)))
  (let ((f (frame-bytes typ payload start end)))
    (sb-thread:with-mutex ((sp-write-lock p))
      (when (= typ +f-data+) (incf (sp-sent p) (- end start)))
      (funcall (conn-ops-write (sp-conn p)) f))))

(defun known-from-guest-p (typ) (member typ (list +f-opened+ +f-data+ +f-exit+ +f-error+ +f-stderr+)))

(defun read-frame (conn)
  "(values type payload). :eof if the connection ended before a frame. A failure if it ended in the middle of
   a frame."
  (let ((head (conn-read-full conn +frame-header-size+)))
    (when (eq head :eof) (return-from read-frame :eof))
    (when (eq head :unexpected-eof) (error 'session-error :kind :unexpected-eof :message "a frame cut short"))
    (let ((payload (conn-read-full conn (le-ref head 2 2))))
      ;; Ending before the payload is the end of the connection, like Go's io.ReadFull
      (when (eq payload :eof) (return-from read-frame :eof))
      (when (symbolp payload) (error 'session-error :kind :unexpected-eof :message "a frame cut short"))
      ;; The caller skips unknown types. Fail if critical
      (when (and (logtest (aref head 1) +flag-critical+) (not (known-from-guest-p (aref head 0))))
        (session-fail "the guest sent a critical frame of unknown type ~d" (aref head 0)))
      (values (aref head 0) payload))))

(defun utf8 (s) (sb-ext:string-to-octets s :external-format :utf-8))

(defun session-start (conn args &key env dir (user "") terminal (state (current-state)))
  "Open a session on conn and run args. From here on, conn belongs to the process. terminal is (rows cols
   term) or nil (pipes); state is the kernel-state of the kernel that conn leads to."
  (flet ((give-up (c) (ignore-errors (funcall (conn-ops-close conn))) (error c)))
    (when (null args) (give-up (make-condition 'session-error :message "no program to run")))
    (let ((open (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (flet ((u8 (x) (vector-push-extend x open))
             (u16 (x) (vector-push-extend (ldb (byte 8 0) x) open) (vector-push-extend (ldb (byte 8 8) x) open)))
        ;; OPEN: version, window size (characters and pixels; ignored for pipes)
        (u16 +protocol-version+)
        (u16 (if terminal (first terminal) 0)) (u16 (if terminal (second terminal) 0)) (u16 0) (u16 0)
        (flet ((option (tag value)
                 (let ((v (utf8 value)))
                   (when (> (length v) +max-frame-payload+)
                     (give-up (make-condition 'session-too-long :message (format nil "an option of ~d bytes" (length v)))))
                   (u8 tag) (u16 (length v)) (loop for b across v do (u8 b)))))
          (cond ((null terminal) (option (logior +opt-pipes+ +opt-critical+) ""))
                ((and (third terminal) (plusp (length (third terminal)))) (option +opt-term+ (third terminal))))
          (option (logior +opt-user+ +opt-critical+) user)
          (dolist (kv env) (option (logior +opt-env+ +opt-critical+) kv))
          (dolist (a args) (option (logior +opt-arg+ +opt-critical+) a))
          (when (and dir (plusp (length dir))) (option (logior +opt-cwd+ +opt-critical+) dir))))
      (let ((p (make-sprocess :conn conn :state state :room (if terminal +terminal-room+ +pipe-room+))))
        (handler-case (sp-write-frame p +f-open+ (coerce open 'octets))
          (error (e) (give-up e)))
        (multiple-value-bind (typ payload) (handler-case (read-frame conn) (error (e) (give-up e)))
          (cond ((eq typ :eof)
                 (give-up (make-condition 'session-error :kind :eof :message "waiting for the guest to open the session: the connection ended")))
                ((= typ +f-opened+))
                ((= typ +f-error+) (give-up (make-condition 'session-error :message (sb-ext:octets-to-string payload :external-format :utf-8))))
                (t (give-up (make-condition 'session-error :message (format nil "the guest answered OPEN with a frame of type ~d" typ)))))
          (when (< (length payload) 14)
            (give-up (make-condition 'session-error :message "the guest's OPENED frame is short")))
          (let ((features (le-ref payload 2 4)))
            (unless (and (logtest features +feature-pipes+) (logtest features +feature-user+))
              (give-up (make-condition 'session-error :message "the guest's session service cannot run programs on pipes as a given user"))))
          (setf (sp-pid p) (le-ref payload 6 4) (sp-pts p) (le-ref payload 10 4)))
        (remember-session p)
        (spawn (lambda () (sp-receive p)))
        p))))

(defun sp-receive (p)
  "Read guest frames until the program ends or the connection ends."
  (let ((err (handler-case (sp-receive-frames p) (error (e) e))))
    (setf (sp-err p) err)
    (spipe-close (sp-stdout p) err)
    (spipe-close (sp-stderr p) err)
    (ignore-errors (funcall (conn-ops-close (sp-conn p))))
    (setf (sp-finished p) t)
    (forget-session p)
    (sb-thread:signal-semaphore (sp-done p))))

(defun sp-receive-frames (p)
  (loop
    (multiple-value-bind (typ payload) (read-frame (sp-conn p))
      (cond ((eq typ :eof) (session-fail "the connection ended before the program's exit status"))
            ((= typ +f-data+) (spipe-write (sp-stdout p) payload))
            ((= typ +f-stderr+) (spipe-write (sp-stderr p) payload))
            ((= typ +f-exit+)
             (when (< (length payload) 2) (session-fail "the guest's EXIT frame is short"))
             (setf (sp-status p) (list :signaled (= (aref payload 0) +exited-by-signal+) :code (aref payload 1)))
             (return nil))
            ((= typ +f-error+) (session-fail "~a" (sb-ext:octets-to-string payload :external-format :utf-8)))))))

(defun session-write (p data)
  "Send to the program's standard input (split into frames under 64KiB)."
  (loop with start = 0 while (< start (length data))
        do (let ((n (min (- (length data) start) +max-frame-payload+)))
             (sp-write-frame p +f-data+ data start (+ start n))
             (incf start n)))
  (length data))

(defun session-close-stdin (p)
  "Close standard input. Does nothing if the program has already ended (wait reports a broken session)."
  (ignore-errors (sp-write-frame p +f-eof+ (make-array 0 :element-type '(unsigned-byte 8)))))

(defvar *signal-patience* 0.1 "Seconds that a signal or a size waits for a program to read its input, before it is sent another way")

(defun sp-write-past-input (p f)
  "Send the frame f, which is not input. nil if it is not sent, as it would not arrive: the guest reads no further while the program
   does not read its standard input."
  (let ((until (+ (now-seconds) *signal-patience*)))
    (labels ((fits () (or (<= (sp-sent p) (sp-room p)) (sp-finished p)))
             (taken () (let ((taken (conn-ops-taken (sp-conn p))))
                         (and taken (funcall taken (max 0 (- until (now-seconds)))))))
             ;; The guest receives nothing while it has input that the program does not take: so if it receives a frame of nothing after
             ;; all the rest, it has none
             (reads-on () (and (taken)
                               (progn (funcall (conn-ops-write (sp-conn p)) (frame-bytes +f-data+ (make-array 0 :element-type '(unsigned-byte 8))))
                                      (taken)))))
      (loop
        ;; A writer that waits for the program may have the lock
        (sb-thread:with-mutex ((sp-write-lock p) :timeout 0.01)
          (return (when (or (fits) (reads-on))
                    (funcall (conn-ops-write (sp-conn p)) f)
                    t)))
        (when (and (not (fits)) (>= (now-seconds) until)) (return nil))))))

(defun session-signal (p name)
  "Send a signal by name (without SIG, e.g. TERM). The guest ignores unknown names. nil if it is not sent, as it would not arrive."
  (sp-write-past-input p (frame-bytes +f-signal+ (utf8 name))))

(defun session-resize (p rows cols)
  "Send the size of the program's terminal. nil if it is not sent, as it would not arrive."
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    (le-set v 0 2 rows) (le-set v 2 2 cols)
    (sp-write-past-input p (frame-bytes +f-resize+ v))))

(defun wait-done (p &optional timeout)
  "Wait for receiving to finish. Any number of threads may wait (on wakeup it re-signals for the next waiter).
   nil on timeout."
  ;; Looked at first: while another thread that waits has the semaphore, it seems not to be done
  (or (sp-finished p)
      (when (wait-semaphore (sp-done p) timeout)
        (sb-thread:signal-semaphore (sp-done p))
        t)))

(defun session-wait (p &key timeout)
  "Wait for the program to end and return (:signaled boolean :code number). If the session broke, signal that
   condition. A session-error of kind :timeout if it does not end within timeout seconds."
  (unless (wait-done p timeout)
    (error 'session-error :kind :timeout :message "the program did not exit in time"))
  (when (sp-err p) (error (sp-err p)))
  (sp-status p))

(defun session-close (p)
  "Cut the session: a program that is still running receives SIGHUP."
  (ignore-errors (funcall (conn-ops-close (sp-conn p))))
  (spipe-close (sp-stdout p) (make-condition 'session-closed))
  (spipe-close (sp-stderr p) (make-condition 'session-closed))
  (wait-done p))

;;; Running sessions. Close their outputs when the kernel stops (so the receiving thread does not stay stuck
;;; on unread output; vsock connections are closed when the kernel stops, and receiving ends there)
(defun remember-session (p)
  (with-state ((sp-state p)) (sb-thread:with-mutex (*sessions-lock*) (push p *sessions*))))
(defun forget-session (p)
  (with-state ((sp-state p)) (sb-thread:with-mutex (*sessions-lock*) (setf *sessions* (delete p *sessions*)))))
(defun close-sessions-on-stop ()
  (dolist (p (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*)))
    (spipe-close (sp-stdout p) (make-condition 'session-closed))
    (spipe-close (sp-stderr p) (make-condition 'session-closed))))
(pushnew 'close-sessions-on-stop *stop-hooks*)

;;; ---- Running on the machine (go-linux's dialSession and Exec) ----

(defun dial-session (state &key (timeout 60))
  "Connect to the session service of the kernel that state is of. If it is not up yet (connection refused), retry every 2ms."
  (with-state (state)
    (let ((until (+ (now-seconds) timeout)))
      (when *result* (session-fail "the machine stopped: ~s" *result*))
      (loop
        (handler-case (return (vsock-dial *vsock* +session-port+ :timeout (max 0.001 (- until (now-seconds)))))
          (vsock-error (e)
            (case (vsock-error-kind e)
              (:refused (when *result* (session-fail "the machine stopped: ~s" *result*))
                        (when (>= (now-seconds) until) (error e))
                        (sleep 0.002))
              (:closed (session-fail "the machine stopped: ~s" *result*))
              (t (error e)))))))))

(defun exec (args &key env dir (user "") stdin (timeout 60) run-timeout binary)
  "Run args in the guest of the kernel whose state is the present one and return (values stdout stderr exit-status). Output is strings (UTF-8). stdin is a
   string or bytes. timeout covers connecting to the service; run-timeout (seconds, nil means no limit) covers
   until the program ends. If binary is true, output is returned as bytes. Output is read on separate threads
   from the start (unread output stalls the stream). Standard input is also written on a separate thread, and
   failing to write it is ignored (same as go-linux's Cmd; a program that ends without reading all its input
   is not a failure)."
  (let ((p (session-start (vsock-conn-ops (dial-session (current-state) :timeout timeout)) args :env env :dir dir :user user :state (current-state)))
        (done nil))
    (unwind-protect
         (let ((out (spawn (lambda () (handler-case (spipe-read-all (sp-stdout p)) (error (e) e)))))
               (err (spawn (lambda () (handler-case (spipe-read-all (sp-stderr p)) (error (e) e))))))
           (spawn (lambda ()
                    (ignore-errors
                     (when stdin (session-write p (if (stringp stdin) (utf8 stdin) (coerce stdin 'octets)))))
                    (session-close-stdin p)))
           (let ((status (session-wait p :timeout run-timeout))
                 (o (join out)) (e (join err)))
             (when (typep o 'condition) (error o))
             (when (typep e 'condition) (error e))
             (setf done t)
             (if binary
                 (values o e status)
                 (values (sb-ext:octets-to-string o :external-format '(:utf-8 :replacement #\?))
                         (sb-ext:octets-to-string e :external-format '(:utf-8 :replacement #\?))
                         status))))
      ;; On a failure or timeout partway, cut the session (a running program receives SIGHUP)
      (unless done (session-close p)))))
