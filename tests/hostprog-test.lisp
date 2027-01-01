;;;; Tests for the host programs' session (hostprog.lisp): the same checks as go-linux's
;;;; internal/hostprog/hostprog_test.go, against a pretend guest end over in-memory pipes (no machine).
;;;;   GO_LINUX_GUEST_END=.../guest.linux-arm64 \
;;;;     sbcl --non-interactive --load scripts/load.lisp --load tests/hostprog-test.lisp
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *count* 0)
(defmacro check (name form)
  `(progn (incf *count*)
          (handler-case (if ,form (format t "ok   ~a~%" ,name) (progn (incf *fails*) (format t "FAIL ~a~%" ,name)))
            (error (e) (incf *fails*) (format t "FAIL ~a: ~a~%" ,name e)))
          (finish-output)))

(defmacro failure (form) `(handler-case (progn ,form nil) (error (e) e)))

;;; The other end of a connection: what the guest's end, or a guest process that pretends to be it, sends and
;;; receives. Two pipes, one each way; closing either end ends both directions, as Go's net.Pipe does.

(defstruct (fake-guest (:conc-name fg-)) to-host to-guest reader)

(defun connect ()
  "A pretend guest and the host's end of its connection."
  (let* ((to-host (make-bpipe)) (to-guest (make-bpipe))
         (g (make-fake-guest :to-host to-host :to-guest to-guest)))
    (flet ((end () (bpipe-close-write to-host) (bpipe-close-write to-guest)))
      (setf (fg-reader g) (make-hp-reader (make-hp-conn (lambda (b s e) (handler-case (bpipe-read-some to-guest b s e)
                                                                             (closed-pipe () 0)))
                                                         nil #'end)))
      (values g (make-hp-conn (lambda (b s e) (handler-case (bpipe-read-some to-host b s e) (closed-pipe () 0)))
                              (lambda (b s e) (bpipe-write to-guest b s e))
                              #'end)))))

(defun g-close (g) (bpipe-close-write (fg-to-host g)) (bpipe-close-write (fg-to-guest g)))

(defun frame (op id payload)
  (let ((payload (coerce payload 'octets)))
    (concatenate 'octets (le-bytes 4 op) (le-bytes 4 id) (le-bytes 4 (length payload)) payload)))

(defun g-write (g bytes) (ignore-errors (bpipe-write (fg-to-host g) bytes)))
(defun g-send (g op id payload) (g-write g (frame op id payload)))

(defun g-receive (g)
  "The session's next frame: (values op id payload)."
  (multiple-value-bind (op id size) (hp-read-header (fg-reader g))
    (multiple-value-bind (v s e) (hp-read-payload (fg-reader g) size)
      (values op id (subseq v s e)))))

(defun start-payload (file args env)
  (enc-strings (enc-strings (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-string (enc +hp-version+) file)
                                                                                 40) 1) 1000) 1001) 100) 101)
                            args) env))

(defun accepted ()
  "A session whose guest sent a Start."
  (multiple-value-bind (g conn) (connect)
    (g-send g +hp-start+ 0 (start-payload "file" '("tool") nil))
    (values g (hp-accept conn))))

(defun bytes (&rest parts)
  "Octets of strings (UTF-8) and octet vectors, one after another."
  (apply #'concatenate 'octets (mapcar (lambda (p) (if (stringp p) (utf8 p) (coerce p 'octets))) parts)))

(defun request (s op &rest keys)
  "hp-request's result as an octet vector and its errno, or the condition it signals."
  (handler-case (multiple-value-bind (v start end errno) (apply #'hp-request s op (make-enc) keys)
                  (values (if v (subseq v start end) #()) errno))
    (error (e) e)))

(defun done-within (s seconds)
  (loop repeat (* seconds 100) until (sb-thread:with-mutex ((hs-lock s)) (hs-done s)) do (sleep 0.01))
  (sb-thread:with-mutex ((hs-lock s)) (hs-done s)))

;;; TestSessionFromStartToExit
(multiple-value-bind (g conn) (connect)
  (g-send g +hp-start+ 0 (start-payload "the file" '("tool" "arg") '("A=1")))
  (let ((s (hp-accept conn)))
    (check "the start" (and (string= (hs-file s) "the file") (equal (hs-args s) '("tool" "arg")) (equal (hs-env s) '("A=1"))))
    (check "who the process is" (equal (list (hs-pid s) (hs-ppid s) (hs-uid s) (hs-euid s) (hs-gid s) (hs-egid s))
                                       '(40 1 1000 1001 100 101)))
    (hp-serve s)
    (spawn (lambda ()
             ;; A reply with a result, then one with an error number.
             (multiple-value-bind (op id payload) (g-receive g)
               (unless (and (= op +hp-read+) (equalp payload #(7))) (format t "FAIL request: ~d ~a~%" op payload))
               (g-send g +hp-reply+ id (bytes #(0 0 0 0) "data")))
             (multiple-value-bind (op id) (g-receive g)
               (declare (ignore op))
               (g-send g +hp-reply+ id #(2 0 0 0)))))
    (multiple-value-bind (v start end errno) (hp-request s +hp-read+ (coerce #(7) 'octets))
      (check "a request" (and (zerop errno) (string= (from-utf8 v start end) "data"))))
    (multiple-value-bind (v start end errno) (hp-request s +hp-read+ (make-enc))
      (declare (ignore v start end))
      (check "a failed request" (= errno 2)))
    (let ((exited (spawn (lambda () (hp-exit s 3 "bye")))))
      (multiple-value-bind (op id payload) (g-receive g)
        (declare (ignore id))
        (check "exit" (and (= op +hp-exit+) (= (le-uint payload 0 4) 3) (string= (from-utf8 payload 4) "bye"))))
      (check "exit returns" (null (join exited :timeout 10))))))

;;; TestRequestsAreAnsweredInAnyOrder
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (spawn (lambda ()
           ;; Every request is taken before any is answered, and the answers go out last request first.
           (let ((asked (loop repeat 8 collect (multiple-value-bind (op id payload) (g-receive g)
                                                 (declare (ignore op))
                                                 (cons id payload)))))
             (dolist (a (reverse asked)) (g-send g +hp-reply+ (car a) (bytes #(0 0 0 0) (cdr a)))))))
  (let ((answers (loop for i below 8
                       collect (let ((i i))
                                 (spawn (lambda ()
                                          (multiple-value-bind (v start end) (hp-request s +hp-read+ (make-enc) :data (bytes (vector i)))
                                            (equalp (subseq v start end) (vector i)))))))))
    (check "each request gets its own answer" (every (lambda (f) (join f :timeout 10)) answers))))

;;; TestRequestFailsOnceTheGuestIsGone
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (spawn (lambda () (g-receive g) (g-close g)))
  (check "a request to a guest that left" (typep (request s +hp-read+) 'process-gone))
  (check "the session ends" (done-within s 10))
  (check "a request after the session ended" (typep (request s +hp-read+) 'process-gone)))

;;; TestAcceptRefusesWhatIsNotAStart
(let ((huge (frame +hp-start+ 0 #()))
      (lying (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-u32 (enc-string (enc +hp-version+) "file") 40) 1) 0) 0) 0) 0)
                      (ash 1 30)))
      (wrong-version (coerce (start-payload "file" '("tool") nil) 'octets)))
  (replace huge (le-bytes 4 (1+ +hp-max-frame+)) :start1 8)
  (replace wrong-version (le-bytes 4 (1+ +hp-version+)))
  (loop for (name sent) in (list (list "another operation" (frame +hp-reply+ 0 #()))
                                 (list "a frame beyond the limit" huge)
                                 (list "an empty start" (frame +hp-start+ 0 #()))
                                 (list "a cut start" (frame +hp-start+ 0 (subseq (coerce (start-payload "file" '("tool") nil) 'octets) 0 20)))
                                 (list "a lying string count" (frame +hp-start+ 0 lying))
                                 (list "another version" (frame +hp-start+ 0 wrong-version)))
        do (multiple-value-bind (g conn) (connect)
             (g-write g sent)
             (g-close g)
             (check (format nil "~a is refused" name) (typep (failure (hp-accept conn)) 'hostprog-error)))))

;;; TestFrameMemoryFollowsWhatArrives
(multiple-value-bind (g conn) (connect)
  ;; A guest that announces a large frame and sends little of it is refused when it leaves.
  (let ((header (frame +hp-start+ 0 #())))
    (replace header (le-bytes 4 +hp-max-frame+) :start1 8)
    (g-write g header)
    (g-write g (make-array (* 200 1024) :element-type '(unsigned-byte 8)))
    (g-close g)
    (let ((e (failure (hp-accept conn))))
      (check "a frame cut after part of its payload" (and e (search "unexpected EOF" (princ-to-string e)))))))

;;; TestRepliesToNoRequestEndTheSession
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (dotimes (id 3) (g-send g +hp-reply+ id #(0 0 0 0)))
  (check "replies nobody asked for end the session" (done-within s 10)))

;;; TestRequestLargerThanAFrameIsRefused
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (multiple-value-bind (v start end errno)
      (hp-request s +hp-read+ (make-array +hp-max-frame+ :element-type '(unsigned-byte 8)) :data (bytes #(1)))
    (declare (ignore v start end))
    (check "a request of a frame and a byte is E2BIG, not sent" (= errno (errno-value :e2big))))
  (spawn (lambda () (multiple-value-bind (op id) (g-receive g)
                      (declare (ignore op))
                      (g-send g +hp-reply+ id (bytes #(0 0 0 0) "next")))))
  (multiple-value-bind (result errno) (request s +hp-read+)
    (check "the request after" (and (eql errno 0) (string= (from-utf8 result) "next")))))

;;; TestReplyWithoutItsErrorNumber
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (spawn (lambda () (multiple-value-bind (op id) (g-receive g)
                      (declare (ignore op))
                      (g-send g +hp-reply+ id #(0 0)))))
  (check "a reply of two bytes ends the session" (typep (request s +hp-read+) 'process-gone)))

;;; TestResultIsReadIntoTheRequestsMemory
(multiple-value-bind (g s) (accepted)
  (hp-serve s)
  (spawn (lambda ()
           (dolist (result '("fits" "does not fit here"))
             (multiple-value-bind (op id) (g-receive g)
               (declare (ignore op))
               (g-send g +hp-reply+ id (bytes #(0 0 0 0) result))))))
  (let ((array (make-array 64 :element-type '(unsigned-byte 8))))
    (multiple-value-bind (v start end) (hp-request s +hp-read+ (make-enc) :into array :into-start 2 :into-end 10)
      (check "a result that fits is in the memory given"
             (and (eq v array) (= start 2) (string= (from-utf8 v start end) "fits"))))
    ;; A guest that answers with more than was asked for is given memory of its answer's size.
    (multiple-value-bind (v start end) (hp-request s +hp-read+ (make-enc) :into array :into-start 2 :into-end 10)
      (check "a result that does not fit" (and (not (eq v array)) (string= (from-utf8 v start end) "does not fit here"))))
    (check "nothing written behind the memory given" (every #'zerop (subseq array 10)))))

;;; TestGuestIsAnExecutableForTheGuest
(let ((g (ignore-errors (guest-end-bytes))))
  (if (null g)
      (format t "skip the guest's end: it is missing (GO_LINUX_GUEST_END, or fetch-parts)~%")
      ;; ELF, 64-bit, little-endian, an executable for AArch64 (machine 183)
      (check "the guest's end is a 64-bit little-endian ELF file for AArch64"
             (and (> (length g) 20) (equalp (subseq g 0 4) #(127 69 76 70)) (= (aref g 4) 2) (= (aref g 5) 1)
                  (= (le-uint g 18 2) 183)))))

;;; CL only: the wire's numbers that the guest's end decodes
(check "AT_FDCWD, KeepTime and a negative offset on the wire"
       (and (= +hp-current-dir+ (ldb (byte 32 0) -100)) (= +hp-keep-time+ (- (expt 2 64) 2))
            (equalp (coerce (enc-u64 (make-enc) (ldb (byte 64 0) -3)) 'list) '(253 255 255 255 255 255 255 255))))

(format t "~&hostprog: ~d/~d passed~%" (- *count* *fails*) *count*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
