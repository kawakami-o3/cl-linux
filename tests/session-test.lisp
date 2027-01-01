;;;; Unit tests for sessions. Same cases as go-linux's internal/session/session_test.go. The connection is a
;;;; fake (like net.Pipe: closing one end makes the other read the end, and writes fail).
;;;; sbcl --non-interactive --load scripts/load.lisp --load tests/session-test.lisp
(in-package :cl-linux)
(use-new-state)                         ; the sessions remember their kernel's

(defvar *fails* 0)
(defun expect (name got want)
  (if (equalp got want)
      (format t "~&ok   ~a~%" name)
      (progn (incf *fails*) (format t "~&FAIL ~a: ~s, want ~s~%" name got want)))
  (finish-output))

;;; A one-way byte stream
(defstruct (bstream (:constructor make-bstream ()))
  (lock (sb-thread:make-mutex)) (q (sb-thread:make-waitqueue))
  (buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)) (closed nil))

(defun bs-write (s data)
  (sb-thread:with-mutex ((bstream-lock s))
    (when (bstream-closed s) (error "closed pipe"))
    (loop for b across data do (vector-push-extend b (bstream-buf s)))
    (sb-thread:condition-broadcast (bstream-q s))))

(defun bs-read (s buf start end)
  (sb-thread:with-mutex ((bstream-lock s))
    (loop while (and (zerop (length (bstream-buf s))) (not (bstream-closed s)))
          do (sb-thread:condition-wait (bstream-q s) (bstream-lock s)))
    (let ((n (min (- end start) (length (bstream-buf s)))))
      (replace buf (bstream-buf s) :start1 start :end2 n)
      (let ((rest (subseq (bstream-buf s) n)))
        (setf (fill-pointer (bstream-buf s)) 0)
        (loop for b across rest do (vector-push-extend b (bstream-buf s))))
      n)))

(defun bs-close (s)
  (sb-thread:with-mutex ((bstream-lock s))
    (setf (bstream-closed s) t)
    (sb-thread:condition-broadcast (bstream-q s))))

(defun conn-pair ()
  "(values host-end guest-end). Closing either ends both directions."
  (let ((h2g (make-bstream)) (g2h (make-bstream)))
    (flet ((end (in out)
             (make-conn-ops :read (lambda (buf s e) (bs-read in buf s e))
                            :write (lambda (d) (bs-write out d))
                            :close (lambda () (bs-close in) (bs-close out)))))
      (values (end g2h h2g) (end h2g g2h)))))

;;; Fake guest
(defun g-send (g typ flags payload)
  (handler-case (progn (funcall (conn-ops-write g) (concatenate 'octets (vector typ flags (ldb (byte 8 0) (length payload)) (ldb (byte 8 8) (length payload))) payload)) t)
    (error () nil)))
(defun g-receive (g)
  (multiple-value-bind (typ payload) (read-frame-raw g) (values typ payload)))
(defun read-frame-raw (g)
  (let ((head (conn-read-full g 4)))
    (if (symbolp head) (values nil nil)
        (let ((p (conn-read-full g (le-ref head 2 2)))) (values (aref head 0) p)))))
(defun g-hang-up (g) (funcall (conn-ops-close g)))
(defun g-open (g) (eql (g-receive g) +f-open+))
(defun opened-payload (features pid)
  (let ((v (make-array 14 :element-type '(unsigned-byte 8) :initial-element 0)))
    (le-set v 0 2 1) (le-set v 2 4 features) (le-set v 6 4 pid) (le-set v 10 4 (+ pid 1000)) v))
(defun g-opened (g pid) (and (g-open g) (g-send g +f-opened+ 0 (opened-payload (logior +feature-pipes+ +feature-user+) pid))))
(defun g-hung-up-p (g)
  "Whether the host hung up: reading from the guest end returns the end."
  (zerop (funcall (conn-ops-read g) (make-array 1 :element-type '(unsigned-byte 8)) 0 1)))

(defun start-with (args guest &rest keys)
  "(values process-or-condition guest-thread)"
  (multiple-value-bind (host g) (conn-pair)
    (let ((th (sb-thread:make-thread (lambda () (funcall guest g)))))
      (values (handler-case (apply #'session-start host args keys) (error (e) e)) th))))

(defun kind (x) (if (typep x 'session-error) (session-error-kind x) (if (typep x 'condition) :other :ok)))
(defun bytes (s) (sb-ext:string-to-octets s :external-format :latin-1))
(defun text (b) (sb-ext:octets-to-string b :external-format :latin-1))
(defparameter *program* '("true"))

;;; TestStartRefusesACommandWithoutAProgram
(multiple-value-bind (host g) (conn-pair)
  (expect "a command without a program is refused" (kind (handler-case (session-start host nil) (error (e) e))) :protocol)
  (expect "and the connection is hung up" (g-hung-up-p g) t))

;;; TestStartRefusesACommandTooLongForItsFrames
(dolist (c (list (list "an option too long" '("env") (list (concatenate 'string "HUGE=" (make-string #x10000 :initial-element #\x))))
                 (list "an OPEN too long" (list "echo" (make-string 40000 :initial-element #\a) (make-string 40000 :initial-element #\b)) nil)))
  (let ((hung nil))
    (multiple-value-bind (r th) (start-with (second c) (lambda (g) (setf hung (g-hung-up-p g))) :env (third c))
      (sb-thread:join-thread th)
      (expect (format nil "~a: too long, hung up" (first c)) (list (kind r) hung) '(:too-long t)))))

;;; TestStartFailsWhenTheGuestDoesNotOpenTheSession
(dolist (c (list (list "the connection ends" (lambda (g) (g-open g) (g-hang-up g)) :eof)
                 (list "a frame cut short" (lambda (g) (g-open g) (funcall (conn-ops-write g) (coerce '(1 0 14 0 1 2) 'octets)) (g-hang-up g)) :unexpected-eof)
                 (list "a refusal" (lambda (g) (g-open g) (g-send g +f-error+ 0 (bytes "no such user"))) :protocol)
                 (list "another frame" (lambda (g) (g-open g) (g-send g +f-data+ 0 (bytes "hi"))) :protocol)
                 (list "a critical frame of an unknown type" (lambda (g) (g-open g) (g-send g 42 +flag-critical+ (bytes ""))) :protocol)
                 (list "a short OPENED" (lambda (g) (g-open g) (g-send g +f-opened+ 0 (make-array 13 :element-type '(unsigned-byte 8) :initial-element 0))) :protocol)
                 (list "no pipes" (lambda (g) (g-open g) (g-send g +f-opened+ 0 (opened-payload +feature-user+ 7))) :protocol)
                 (list "no user" (lambda (g) (g-open g) (g-send g +f-opened+ 0 (opened-payload +feature-pipes+ 7))) :protocol)))
  (let ((hung nil))
    (multiple-value-bind (r th) (start-with *program* (lambda (g) (funcall (second c) g) (setf hung (g-hung-up-p g))))
      (sb-thread:join-thread th)
      (expect (format nil "start fails: ~a, and hangs up" (first c)) (list (kind r) hung) (list (third c) t)))))

;;; TestRefusalIsAProtocolError
(let ((r (start-with *program* (lambda (g) (g-open g) (g-send g +f-error+ 0 (bytes "no such user"))))))
  (expect "a refusal carries the guest's text" (list (kind r) (and (typep r 'session-error) (session-error-message r))) '(:protocol "no such user")))

;;; TestUnknownFramesArePassedOverUnlessCritical
(let ((p (start-with *program* (lambda (g)
                                 (when (g-opened g 7)
                                   (g-send g 42 0 (bytes "from a later protocol"))
                                   (g-send g +f-data+ +flag-critical+ (bytes "out"))
                                   (g-send g +f-stderr+ 0 (bytes "err"))
                                   (g-send g +f-exit+ +flag-critical+ (coerce #(0 3) 'octets)))))))
  (expect "PID" (sp-pid p) 7)
  (expect "terminal" (sp-pts p) 1007)
  (expect "unknown frames are passed over"
          (list (text (spipe-read-all (sp-stdout p))) (text (spipe-read-all (sp-stderr p))) (session-wait p))
          '("out" "err" (:signaled nil :code 3))))
(let ((p (start-with *program* (lambda (g) (when (g-opened g 8) (g-send g 43 +flag-critical+ (bytes "")))))))
  (expect "a critical frame of an unknown type breaks the session" (kind (handler-case (session-wait p) (error (e) e))) :protocol))

;;; TestBrokenSessionIsReportedByWait
(dolist (c (list (list "the connection ends" #'g-hang-up nil)
                 (list "a short EXIT" (lambda (g) (g-send g +f-exit+ 0 (coerce #(0) 'octets))) nil)
                 (list "an ERROR" (lambda (g) (g-send g +f-error+ 0 (bytes "out of memory"))) "out of memory")))
  (let* ((p (start-with *program* (lambda (g) (when (g-opened g 9) (funcall (second c) g)))))
         (w (handler-case (session-wait p) (error (e) e)))
         (o (handler-case (spipe-read (sp-stdout p)) (error (e) e))))
    (expect (format nil "broken session (~a) is reported by wait and stdout" (first c))
            (list (kind w) (or (null (third c)) (equal (session-error-message w) (third c))) (kind o))
            '(:protocol t :protocol))))

;;; TestInputAndSignalsReachTheGuest
(let* ((frames nil)
       (got (sb-thread:make-semaphore))
       (p (start-with *program*
                      (lambda (g)
                        (when (g-opened g 10)
                          (loop (multiple-value-bind (typ payload) (g-receive g)
                                  (unless typ (return))
                                  (push (list typ (length payload) (cond ((= typ +f-data+) "") ((= typ +f-resize+) (coerce payload 'list)) (t (text payload)))) frames)
                                  (when (= typ +f-eof+) (return))))
                          (setf frames (nreverse frames))
                          (sb-thread:signal-semaphore got)
                          (g-send g +f-exit+ 0 (coerce #(0 0) 'octets)))))))
  (expect "a signal" (session-signal p "TERM") t)
  (expect "a size" (session-resize p 300 80) t)
  (expect "write" (session-write p (make-array (+ #x10000 10) :element-type '(unsigned-byte 8) :initial-element 0)) (+ #x10000 10))
  (expect "a signal that would wait behind it is not sent" (session-signal p "INT") nil)
  (expect "nor a size" (session-resize p 24 80) nil)
  (session-close-stdin p)
  (sb-thread:wait-on-semaphore got :timeout 10)
  (expect "frames the guest got" frames (list (list +f-signal+ 4 "TERM") (list +f-resize+ 8 '(44 1 80 0 0 0 0 0)) (list +f-data+ #xffff "") (list +f-data+ 11 "") (list +f-eof+ 0 "")))
  (expect "wait" (session-wait p) '(:signaled nil :code 0)))

;;; TestSendingFailsWhenItCannot
(let ((p (start-with *program* (lambda (g) (when (g-opened g 11) (g-send g +f-exit+ 0 (coerce #(0 0) 'octets)))))))
  (expect "signal name longer than a frame" (kind (handler-case (session-signal p (make-string #x10000 :initial-element #\X)) (error (e) e))) :too-long)
  (expect "wait" (session-wait p) '(:signaled nil :code 0))
  (expect "write after the exit fails" (handler-case (progn (session-write p (bytes "late")) :written) (error () :failed)) :failed))

(format t "~&~d failure(s)~%" *fails*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
