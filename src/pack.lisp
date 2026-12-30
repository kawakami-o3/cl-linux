;;;; The kernel's functions that most machines call (*first-functions*), compiled at once and kept as one fasl.
;;;;
;;;; Compiled one by one as they are called (ensure-compiled), they take most of a minute, and later starts have thousands of small files
;;;; to open. Here they are compiled in batches, each a file, and the batches' fasls are put into one: fasls one behind the other are a
;;;; fasl. SBCL's compiler holds a lock of the whole process, so what goes on at the same time is in forks of it. A process can be forked
;;;; only while it has one thread, and one that belongs to a user of the library should not be unasked: only compile-kernel does it, which
;;;; the command calls. new-machine reads the file, if there is one, and makes it of the small files, if those are there.
(in-package :cl-linux)

(defparameter *pack-worth* 300 "So many functions that are missing are worth forks")
(defparameter *pack-merge* 1000 "So many small files are worth a file of all")
(defparameter *batches* 100 "About how many files the functions are compiled in; each is known by an octet")
(defparameter *batch-seconds* 600 "How long all the batches may take: a child that hangs is ended")

(defvar *pack-functions* nil "Set by a pack as the last thing it does: the indices of the functions in it")
(defvar *pack-tried* nil "(module . cache) for which first functions have been looked for")

(defun pack-path ()
  "It names SBCL's version: under CL_LINUX_CACHE, versions may share a directory."
  (format nil "~afirst-~a.fasl" *cache* (lisp-implementation-version)))

(defun file-there-p (name) (and (ignore-errors (sb-posix:stat name)) t))
(defun remove-file (name) (ignore-errors (sb-posix:unlink name)))
(defun small-fasl (i) (format nil "~aF~d.fasl" *cache* i))

(defun fasl-start-p (octets)
  "Whether they begin as a fasl does, perhaps after a line that names SBCL (#!): load would take something else for a source file, and
   evaluate it."
  (and (search (map 'vector #'char-code "# FASL") octets :end2 (min 1000 (length octets))) t))

(defun load-pack (path)
  "Load a file of functions: whether all of it was there, and if not, whether the file is to blame. One that was cut off between two of
   them loads without an error."
  (setf *pack-functions* nil)
  (handler-case
      (progn
        (with-open-file (s (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
          (let ((start (make-array 1000 :element-type '(unsigned-byte 8))))
            (read-sequence start s)
            (unless (fasl-start-p start) (return-from load-pack (values nil t)))))
        (handler-bind ((warning #'muffle-warning)) (load (sb-ext:parse-native-namestring path)))
        (dolist (i *pack-functions* (values (and *pack-functions* t) (null *pack-functions*)))
          (setf (gethash i *compiled*) t)))
    ;; It could not be opened (no descriptor is left, say)
    (file-error () (values nil nil))
    (error () (values nil t))))

(defun load-old-pack (path)
  "The functions of the pack, loaded; nil if it is not there or not good, in which case it goes."
  (when (file-there-p path)
    (multiple-value-bind (loaded bad) (load-pack path)
      (when bad (remove-file path))
      (and loaded *pack-functions*))))

;;; ---- Compiling ----

(defun batches (functions)
  "Lists of the functions, the largest first: those take longest, and what is left at the end should be short."
  (flet ((cost (i) (+ 150 (function-size i))))
    (let ((full (ceiling (reduce #'+ functions :key #'cost) *batches*)) (batches '()) (batch '()) (sum 0))
      (dolist (i (sort (copy-list functions) #'> :key #'function-size))
        (push i batch)
        (when (>= (incf sum (cost i)) full) (push (nreverse batch) batches) (setf batch '() sum 0)))
      (when batch (push (nreverse batch) batches))
      (nreverse batches))))

(defun compile-forms (name writer)
  "Compile what writer writes to a stream: the fasl's name, or nil if that fails. name: of the files, without their type."
  (let ((source (format nil "~a.lisp" name)) (fasl (format nil "~a.fasl" name)))
    (unwind-protect
         (progn
           (with-open-file (s (sb-ext:parse-native-namestring source) :direction :output :if-exists :supersede :external-format :utf-8)
             (with-standard-io-syntax
               (let ((*package* (find-package :cl-linux.kernel)) (*print-readably* nil))
                 (format s "(in-package :cl-linux.kernel)~%")
                 (funcall writer s))))
           (let ((sb-c::*constraint-propagate* t) (*error-output* (make-broadcast-stream)) (*standard-output* (make-broadcast-stream)))
             (multiple-value-bind (out warnings-p failure-p)
                 (handler-bind ((warning #'muffle-warning))
                   (compile-file (sb-ext:parse-native-namestring source) :output-file (sb-ext:parse-native-namestring fasl)))
               (declare (ignore warnings-p))
               (cond ((and out (not failure-p)) fasl)
                     (t (remove-file fasl) nil)))))
      (remove-file source))))

(defun compile-batch (functions name)
  (compile-forms name
                 (lambda (s)
                   (dolist (i functions)
                     (format s "(eval-when (:compile-toplevel) (setf sb-c::*constraint-propagate* ~s))~%" (<= (function-size i) *cp-limit*))
                     (write-function i s)
                     ;; Without this, the compiler would rely on what it has seen this function return, in those of the batch that call
                     ;; it: they would be other than those compiled alone, and wrong if it is replaced (direct-hooks)
                     (format s "(eval-when (:compile-toplevel) (proclaim '(ftype function ~s)))~%" (func-name i))))))

;;; The names of the files begin with this, the process's number and a random one. The user may keep files of their own in the directory.
(defparameter *batch-prefix* "cl-linux-batch-")
(defun batch-name () (format nil "~a~a~d-~d" *cache* *batch-prefix* (sb-posix:getpid) (random 1000000 (make-random-state t))))

(defun work-on-batches (batches names queue parent)
  "In a child: compile batches, whose numbers are octets in the pipe queue, until none is left. It does not return."
  (unwind-protect
       (progn
         (dolist (s (list sb-unix:sigint sb-unix:sigterm sb-unix:sighup)) (sb-sys:enable-interrupt s :default))
         ;; Out of memory, SBCL would ask its terminal what to do, and wait
         (sb-ext:disable-debugger)
         (let ((null (sb-posix:open "/dev/null" sb-posix:o-rdwr))) (dotimes (fd 3) (unless (= fd queue) (sb-posix:dup2 null fd))))
         (let ((octet (make-array 1 :element-type '(unsigned-byte 8))))
           (loop while (and (= (sb-posix:getppid) parent)
                            (= 1 (sb-sys:with-pinned-objects (octet) (sb-posix:read queue (sb-sys:vector-sap octet) 1))))
                 do (let ((k (aref octet 0)))
                      (ignore-errors (compile-batch (aref batches k) (aref names k)))))))
    (sb-ext:exit :code 0 :abort t)))

(defun compile-in-children (functions jobs check)
  "Compile functions in up to jobs forks of this process, calling check meanwhile, which may leave: a list of
   (fasl . the functions in it). None if the process has other threads."
  (let* ((batches (coerce (batches functions) 'vector)) (n (length batches)) (parent (sb-posix:getpid)) (done nil) (children '())
         (name (batch-name)) (names (coerce (loop for k below n collect (format nil "~a-~d" name k)) 'vector)))
    (flet ((fasl (k) (format nil "~a.fasl" (aref names k))))
      (unwind-protect
           (multiple-value-bind (queue in) (sb-posix:pipe)
             (unwind-protect
                  (progn
                    ;; A pipe holds more than that. Closed before the forks, or they would not see its end
                    (let ((numbers (make-array n :element-type '(unsigned-byte 8))))
                      (dotimes (k n) (setf (aref numbers k) k))
                      (sb-sys:with-pinned-objects (numbers) (sb-posix:write in (sb-sys:vector-sap numbers) n))
                      (sb-posix:close in))
                    (ignore-errors (finish-output)) (ignore-errors (finish-output *error-output*))
                    (handler-case
                        (loop repeat (min jobs n)
                              do (sb-sys:without-interrupts
                                   (let ((pid (sb-posix:fork)))
                                     (when (zerop pid) (sb-sys:with-local-interrupts (work-on-batches batches names queue parent)))
                                     (push pid children))))
                      ;; Other threads; or no more processes, and those there are do the work
                      (error () nil)))
               (sb-posix:close queue))
             (loop with end = (+ (get-internal-real-time) (* *batch-seconds* internal-time-units-per-second))
                   while (and children (< (get-internal-real-time) end))
                   do (funcall check)
                      (setf children (remove-if #'child-ended-p children))
                      (when children (sleep 0.02)))
             (setf done t)
             (loop for k below n when (file-there-p (fasl k)) collect (cons (fasl k) (aref batches k))))
        (dolist (pid children)
          (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
          (ignore-errors (sb-posix:waitpid pid 0)))
        ;; A fasl that is being written has another name until it is whole; one of a child that was ended may not be
        (dotimes (k n)
          (remove-file (format nil "~a.lisp" (aref names k)))
          (unless done (remove-file (fasl k))))))))

(defun child-ended-p (pid)
  ;; An error: whoever has this process takes its children's ends (SIGCHLD ignored)
  (handler-case (= pid (sb-posix:waitpid pid sb-posix:wnohang)) (sb-posix:syscall-error () t)))

;;; ---- The file ----

(defun append-file (name out)
  (with-open-file (in (sb-ext:parse-native-namestring name) :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      (unless (fasl-start-p octets) (error "~a is no fasl" name))
      (write-sequence octets out))))

(defun make-pack (files functions)
  "Put files, which hold functions, into the pack, and load it: whether that went well. It may not (a full disk, a file that is broken), and
   machines start all the same. Another process may do this too: the later pack stays."
  (let* ((temporary (batch-name)) (whole (format nil "~a.whole" temporary)) (mark nil))
    (unwind-protect
         (handler-case
             (progn
               (setf mark (compile-forms temporary (lambda (s) (format s "(setf cl-linux::*pack-functions* '~s)~%" functions))))
               (with-open-file (out (sb-ext:parse-native-namestring whole) :direction :output :element-type '(unsigned-byte 8))
                 (dolist (f files) (append-file f out))
                 (append-file mark out))
               (when (load-pack whole)
                 (sb-posix:rename whole (pack-path))
                 t))
           (error () nil))
      (remove-file whole)
      (when mark (remove-file mark)))))

(defun sweep-batches ()
  "Remove what processes that were killed have left of this work."
  (dolist (p (ignore-errors (directory (merge-pathnames (format nil "~a*.*" *batch-prefix*) (sb-ext:parse-native-namestring *cache*)) :resolve-symlinks nil)))
    (let ((pid (ignore-errors (parse-integer (file-namestring p) :start (length *batch-prefix*) :junk-allowed t))))
      (when (and pid (handler-case (progn (sb-posix:kill pid 0) nil) (sb-posix:syscall-error (e) (= (sb-posix:syscall-errno e) sb-posix:esrch))))
        (ignore-errors (delete-file p))))))

(defun first-function-indices ()
  "Those of *first-functions* that this kernel has."
  (let ((wanted (make-hash-table :test 'equal)))
    (dolist (name *first-functions*) (setf (gethash name wanted) t))
    (loop for f across (module-funcs *m*) for i = (func-index f) when (gethash (fname-of i) wanted) collect i)))

(defun load-first-functions (&key jobs (check (constantly nil)))
  "Have the first functions loaded from the pack in *cache*, if it is there or can be made at little cost; with jobs, compile what is
   missing in so many forks. No machine runs, and the function table is still to be built (init-table)."
  (let ((key (cons *m* *cache*)) (path (pack-path)))
    (flet ((missing () (remove-if (lambda (i) (gethash i *compiled*)) (first-function-indices))))
      (when (and (or jobs (not (and (eq (car key) (car *pack-tried*)) (equal (cdr key) (cdr *pack-tried*)))))
                 ;; Not in a core that has them
                 (< *pack-worth* (length (missing))))
        (setf *pack-tried* key)
        (let* ((old (load-old-pack path))
               (missing (missing)) (small (remove-if-not (lambda (i) (file-there-p (small-fasl i))) missing))
               (missing (set-difference missing small)) (made '()))
          (unwind-protect
               (progn
                 (when (and jobs (< *pack-worth* (length missing)))
                   (sweep-batches)
                   (setf made (compile-with-notice missing jobs check)))
                 (flet ((all-of (small)
                          ;; What a batch that failed was to hold is found missing when it is called
                          (make-pack (append (and old (list path)) (mapcar #'small-fasl small) (mapcar #'car made))
                                     (append old small (mapcan (lambda (m) (copy-list (cdr m))) made)))))
                   (when (or made (and (null old) (<= *pack-merge* (length small))))
                     ;; One small file that is broken would spoil it all
                     (or (all-of small) (and made (all-of '()))))))
            (dolist (m made) (remove-file (car m))))))
      (null (nthcdr *pack-worth* (missing))))))

(defun compile-with-notice (functions jobs check)
  "compile-in-children, told of: a list of (fasl . its functions)."
  (let ((t0 (get-internal-real-time)))
    (say-compiling "compiling ~:d of the kernel's functions, once: this takes some seconds" (length functions))
    (let ((made (compile-in-children functions jobs check)))
      (say-compiling (if made "compiled in ~,1fs" "not now: each will be when it is called") (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second)))
      made)))

(defun default-jobs ()
  "The CL_LINUX_JOBS environment variable, or half of the processors, and no more than 8: the largest function takes half the time that 8 need."
  (or (ignore-errors (parse-integer (sb-ext:posix-getenv "CL_LINUX_JOBS")))
      (max 1 (min 8 (floor (sb-alien:alien-funcall (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int)) #+darwin 58 #-darwin 84) 2)))))

(defun compile-kernel (&key (wasm (default-wasm)) cache jobs (check (constantly nil)))
  "Compile the functions of the kernel that most machines call, unless the cache has them, in jobs forks of this process (at most 32; by
   default half of the processors and at most 8, or CL_LINUX_JOBS): about ten seconds instead of a minute for the first start of a machine. wasm and cache are new-machine's. Returns whether they are there now. Not if this
   process has more than one thread, as it cannot be forked then, or if nothing can be written to the cache: machines start all the same,
   and compile functions as they are called. Call it before a machine is started; it does nothing while one runs. check is called
   several times a second meanwhile and may leave."
  (sb-thread:with-mutex (*machine-lock*)
    (unless (or (and *current-machine* (null (machine-result *current-machine*)))
                (and *result* (not (wait-workers-idle))))
      (stop-direct)                     ; its functions are in the place of some of the kernel's
      (unless (and *m* (equal *m-path* wasm)) (load-module wasm))
      (setf *cache* (or cache (default-cache wasm)))
      (load-first-functions :jobs (and (cache-writable-p) (max 1 (min 32 (or jobs (default-jobs))))) :check check))))
