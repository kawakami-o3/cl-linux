;;;; Tests of the state that each kernel has for itself (src/kernel-state.lisp). No kernel is booted.
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/state-test.lisp
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (unless ok (incf *fails*))
  (format t "~&~:[FAIL~;ok  ~] ~a~%" ok name))

(defun failed-p (fn) "Whether fn signals an error." (handler-case (progn (funcall fn) nil) (error () t)))

;;; ---- Threads of no kernel ----
(check "at first there is no state" (eq cl-linux.kernel::*k* *nobodys-state*))
(check "nothing of it is set" (nobodys-state-untouched-p))
(loop for (what fn) in (list (list "raising an interrupt" (lambda () (raise-irqs 1)))
                             (list "ending the kernel" (lambda () (finish-kernel '(:stopped))))
                             (list "stopping it" #'stop-machine)
                             (list "typing" (lambda () (queue-input (make-octets 1))))
                             (list "a packet for the guest" (lambda () (vsock-deliver (make-octets 44))))
                             (list "a frame for the guest" (lambda () (net-dev-rx-len)))
                             (list "a network that is nobody's" (lambda () (net-deliver (make-net) (list (make-octets 14)))))
                             (list "waiting for the tasks" (lambda () (wait-workers-idle 0)))
                             (list "making a task" (lambda () (spawn-task (make-task :id 1) (lambda ()))))
                             (list "a session" (lambda () (dial-session (current-state))))
                             (list "a program" (lambda () (exec '("true") :timeout 1)))
                             (list "closing the disks" #'close-disks)
                             (list "giving the memory back" #'release-memory)
                             (list "instantiating" (lambda () (instantiate "none" "none")))
                             (list "reading the guest's memory" (lambda () (print (m32 4096) (make-broadcast-stream))))
                             (list "writing it" (lambda () (setf (m32 #xfffffff0) 1)))
                             (list "and its last address" (lambda () (print (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (1- (ash 1 33))) (make-broadcast-stream)))))
      do (check (format nil "without a state, ~a is an error" what) (failed-p fn)))
(check "and has set nothing" (nobodys-state-untouched-p))
(check "nor counted a task" (null (kernel-busy-p)))

(check "a write there is found" (unwind-protect (progn (setf cl-linux.kernel::**stop** t) (not (nobodys-state-untouched-p))) (setf cl-linux.kernel::**stop** nil)))
(check "nor in that of :jit :direct" (nobodys-direct-state-untouched-p))
(check "a write there is found, and one into an array"
       (flet ((found-p (write undo) (funcall write) (prog1 (not (nobodys-direct-state-untouched-p)) (funcall undo))))
         (and (found-p (lambda () (incf **pos**)) (lambda () (decf **pos**)))
              (found-p (lambda () (setf (aref **w** 7) 1)) (lambda () (setf (aref **w** 7) 0)))
              (nobodys-direct-state-untouched-p))))
(check "it can be printed" (search "nobody" (princ-to-string *nobodys-state*)))

;;; ---- Each has its own ----
(let ((a (new-kernel-state)) (b (new-kernel-state)))
  (check "no two slots of two states are one object, but for what never changes"
         (loop for name in (remove '*made-in* *state-names*)
               for (va vb) = (loop for k in (list a b) collect (with-state (k) (eval name)))
               always (or (not (eq va vb)) (typep va '(or number null (string 0) stream (simple-vector 0))))))
  (with-state (a)
    (queue-input (make-octets 3))
    (check "with-state chooses" (and (= 3 (input-queued)) (zerop (with-state (b) (input-queued))) (= 3 (input-queued))))
    (check "a thread made in it does not have it" (eq *nobodys-state* (sb-thread:join-thread (sb-thread:make-thread (lambda () cl-linux.kernel::*k*)))))
    (check "nor has a job of the pool" (eq *nobodys-state* (join (spawn (lambda () cl-linux.kernel::*k*))))))
  (let ((net (with-state (a) (setf *net* (make-net)))))
    (net-deliver net (list (make-octets 14)))
    (check "what leads round in a circle is printed" (< (length (format nil "~s" net)) 20000))
    (check "a network interrupts its own kernel, whoever calls" (equal (list (ks-pending-irqs a) (ks-pending-irqs b)) (list (ash 1 +irq-net+) 0)))
    (with-state (b) (net-close net))
    (check "and leaves it when it is closed" (null (ks-net a)))))

;;; ---- What is given back ----

;; A machine that nobody closed, in a core that was saved: a new process has other things at its addresses and by its numbers
(let* ((k (new-kernel-state)) (d (make-direct-state)) (fd (sb-posix:open "/dev/null" sb-posix:o-rdonly)) (spare (list *spare-memory* *spare-direct-areas*))
       (*areas-process* *areas-process*))
  (with-state (k)
    (setf *disks* (vector (make-disk :fd fd)) *mem-mapped* (sb-sys:int-sap 4096) *direct* d)
    (let ((*d* d)) (setf **areas** (list 1 (sb-sys:int-sap 4096) (sb-sys:int-sap 4096))))
    (forget-areas)
    (release-state))
  (check "what another process had is not touched, nor used"
         (and (sb-posix:fstat fd) (equal spare (list *spare-memory* *spare-direct-areas*)) (zerop (length (ks-disks k))) (listp (ks-direct k))
              (= +nowhere+ (cl-linux.kernel::k-base k))))
  (sb-posix:close fd))
(let ((a (new-kernel-state)) (b (new-kernel-state)) (path (format nil "~a/state-test-~d.img" (string-right-trim "/" (or (sb-posix:getenv "TMPDIR") "/tmp")) (sb-posix:getpid))))
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)) (write-sequence (make-octets 4096) s))
  (unwind-protect
       (flet ((fds () (loop for fd below 256 count (ignore-errors (sb-posix:fcntl fd sb-posix:f-getfd)))))
         (load-module (default-wasm))
         (let ((before (fds)))
           (with-state (a)
             (attach-disks path) (init-memory)
             (check "memory that is there" (integerp (m32 4096)))
             (release-state)
             (check "is gone once it is given back" (failed-p (lambda () (print (m32 4096) (make-broadcast-stream)))))
             (check "and in no range" (not (guest-range-p 0 1)))
             (release-state))
           (check "twice does no harm, and the disk is closed" (and (= (fds) before) (= 1 (length *spare-memory*)))))
         (with-state (b)
           (init-memory)
           (check "the next takes the same place" (null *spare-memory*))
           (check "which is not the first one's any more" (with-state (a) (failed-p (lambda () (print (m32 4096) (make-broadcast-stream))))))
           (setf (m32 4096) 7) (release-state) (init-memory)
           (check "and finds nothing of the last one's" (not (= 7 (m32 4096))))
           (release-state)))
    (ignore-errors (delete-file path))))

;;; ---- The names are not variables ----
(defun leaves (x)
  "The atoms of x, whatever its shape."
  (loop while (consp x) append (leaves (pop x)) into all finally (return (if x (cons x all) all))))

(defun bound-names (form)
  "The names of define-kernel-state that form binds, itself or in what is in it. More rather than fewer: default values of
   parameters count too."
  (let ((found '()))
    (labels ((note (x) (dolist (v (leaves x)) (when (or (member v *state-names*) (member v *direct-state-names*)) (push v found))))
             (firsts (bindings) (loop while (consp bindings) do (let ((b (pop bindings))) (note (if (consp b) (first b) b)))))
             (word-p (x &rest words) (and (symbolp x) (member x words :test #'string=)))
             (walk (form)
               (when (consp form)
                 (let ((op (car form)) (args (cdr form)))
                   (when (consp args)
                     (case op
                       ((let let* do do* symbol-macrolet) (firsts (car args)))
                       ((lambda destructuring-bind multiple-value-bind) (note (car args)))
                       ((dolist dotimes) (when (consp (car args)) (note (caar args))))
                       ((defun defmacro defmethod) (note (find-if #'listp (loop with r = (cdr args) while (consp r) collect (pop r)))))
                       ((flet labels macrolet) (loop with r = (car args) while (consp r)
                                                     do (let ((f (pop r))) (when (and (consp f) (consp (cdr f))) (note (cadr f))))))
                       (progv (note (car args)))
                       (loop (loop with r = args while (consp r)
                                   do (when (and (word-p (pop r) "WITH" "FOR" "AS" "AND") (consp r)) (note (car r)))))))
                   (loop while (consp form) do (walk (pop form)))))))
      (walk form))
    found))

(check "what binds one is found"
       (loop for text in '("(let ((*net* 1)) 2)" "(let* (a (*net* 1)) 2)" "(lambda (&key (*net* 1)) 2)" "(defun f (a &optional *net*) 2)"
                           "(progn (loop with *net* = 1 return 2))" "(loop for (a . *net*) in b do (c))" "(dolist (*net* b) c)" "(do ((*net* 1 2)) (t))"
                           "(progv '(*net*) '(1) 2)" "(a . (b (let ((*net* 1)) . 2)))" "(multiple-value-bind (a *net*) (f) 2)"
                           "(flet ((f (*net*) 1)) 2)")
             always (let ((*package* (find-package :cl-linux))) (equal '(*net*) (remove-duplicates (bound-names (read-from-string text)))))))
(check "nor one of :jit :direct's" (equal '(**pos**) (bound-names (let ((*package* (find-package :cl-linux))) (read-from-string "(let ((**pos** 1)) 2)")))))
(check "and what only uses it is not"
       (loop for text in '("(let ((a *net*)) *net*)" "(setf *net* 1)" "(loop while *net* do (f *net*))" "(defun f (a) *net*)")
             never (let ((*package* (find-package :cl-linux))) (bound-names (read-from-string text)))))

(let ((found '()) (unread '()) (forms 0) (root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  ;; let does not tell that it hides one of them in its body alone
  (dolist (file (loop for d in '("src" "tests" "scripts" "bench") append (directory (merge-pathnames (format nil "~a/*.lisp" d) root))))
    (with-open-file (s file :external-format :utf-8)
      (let ((*package* (find-package :cl-linux)))
        (handler-case (loop for form = (read s nil s) until (eq form s)
                            do (incf forms)
                               (when (and (consp form) (eq (first form) 'in-package)) (setf *package* (or (find-package (second form)) *package*)))
                               (dolist (name (bound-names form)) (push (list (file-namestring file) name) found)))
          ;; Names of packages that are not here
          (error () (push (file-namestring file) unread))))))
  (check (format nil "nothing in ~d forms binds one~{ ~a~}" forms found) (null found))
  (check (format nil "all files of the library were read~@[, not ~a~]" unread) (null (intersection unread (mapcar #'file-namestring (directory (merge-pathnames "src/*.lisp" root))) :test #'string=)))
  (format t "~&     not read to their ends: ~a~%" unread))

(format t "~&state: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
