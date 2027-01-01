;;;; Tests of hostfs.lisp without a machine: the same checks as go-linux's internal/hostfs tests (hostfs_test.go,
;;;; dir_test.go, dir_unix_test.go, iofs_test.go, times_test.go; the Windows-only ones are left out), plus checks of
;;;; what is particular to the Lisp port (set-id bits, a name replaced by a link while it is changed, threads, and
;;;; host-dir-close while an operation runs). No kernel boots.
;;;;
;;;;   sbcl --non-interactive --load scripts/load.lisp --load tests/hostfs-test.lisp
;;;;
;;;; HOSTFS_TEST picks tests by key (comma-separated, e.g. "dir,iofs"); unset runs them all. Temporary files go to
;;;; $TMPDIR/hostfs-test-PID/, removed at the end.
;;;;
;;;; Adaptations from Go: fstest.MapFS and the other test file systems are small classes with fs-* methods (names
;;;; and contents in a hash table); errors.Is(err, fs.ErrNotExist) is (error-is c :not-exist), a specific errno is
;;;; (error-is c :enoent) and the like; Go's ReadAt returns io.EOF at the end, pf-read-at just reads fewer bytes;
;;;; os.ErrClosed is EBADF.
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)
(defvar *skips* 0)

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (if ,form
                            (format t "~&ok   ~a~%" ,name)
                            (progn (incf *fails*) (format t "~&FAIL ~a~%" ,name)))
            (error (e) (incf *fails*) (format t "~&FAIL ~a: ~a~%" ,name e)))
          (finish-output)))

(defun skip (name why)
  (incf *skips*)
  (format t "~&skip ~a: ~a~%" name why)
  (finish-output))

(defmacro failure (form)
  "The condition form signals, or nil."
  `(handler-case (progn ,form nil) (error (e) e)))

(defun fails-with (c key)
  "c is a failure that is key (an errno key or an io/fs category)."
  (and c (error-is c key)))

(defparameter *selected*
  (let ((s (sb-ext:posix-getenv "HOSTFS_TEST")))
    (when (and s (plusp (length s)))
      (loop with start = 0 for p = (position #\, s :start start)
            collect (string-trim " " (subseq s start p)) while p do (setf start (1+ p))))))

(defmacro deftest (name key &body body)
  `(progn
     (defun ,name () ,@body)
     (when (or (null *selected*) (member ,key *selected* :test #'string=))
       (format t "~&--- ~a~%" ',name)
       (handler-case (,name)
         (error (e) (incf *fails*) (format t "~&FAIL ~a stopped: ~a~%" ',name e))))))

;;; ---- Helpers ----

(defparameter *base*
  (format nil "~a/hostfs-test-~d/" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp")) (sb-posix:getpid)))
(ensure-directories-exist *base*)
(defvar *dirs* 0)

(defun temp-dir ()
  "A new empty directory (its path without the trailing slash), as t.TempDir."
  (let ((path (format nil "~ad~d" *base* (incf *dirs*))))
    (sb-posix:mkdir path #o755)
    path))

(defun host-path (root name) (format nil "~a/~a" root name))

(defun write-host-file (root name data perm)
  "Write a host file of the directory at root, with exactly the permission bits perm (whatever the umask)."
  (let ((path (host-path root name)))
    (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (if (stringp data) (utf8 data) data) out))
    (sb-posix:chmod path perm)))

(defun host-content (root name)
  (with-open-file (in (host-path root name) :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) (from-utf8 b))))

(defun host-perm (path) (logand (sb-posix:stat-mode (sb-posix:stat path)) #o7777))
(defun host-exists (path) (not (failure (sb-posix:lstat path))))

(defun unix (y mo d &optional (h 0) (mi 0) (s 0))
  "The Unix time in seconds of a UTC date."
  (- (encode-universal-time s mi h d mo y 0) (encode-universal-time 0 0 0 1 1 1970 0)))
(defun ns (seconds) (* seconds 1000000000))

(defun octets (s) (coerce (utf8 s) 'octets))

(defun read-at (f n offset)
  "Read up to n bytes at offset: the bytes read as a string, and their number."
  (let* ((buf (make-array n :element-type '(unsigned-byte 8)))
         (k (pf-read-at f buf 0 n offset)))
    (values (from-utf8 (subseq buf 0 k)) k)))

(defun write-at (f s offset)
  (let ((b (if (stringp s) (octets s) s))) (pf-write-at f b 0 (length b) offset)))

(defun open-for (fs path &key read write truncate) (p9-open fs path read write truncate nil))

(defmacro with-test-dir ((d root) &body body)
  "openTestDir: a new host directory as a host-dir, closed when body is done."
  `(let* ((,root (temp-dir)) (,d (open-host-dir ,root)))
     (unwind-protect (progn ,@body) (host-dir-close ,d))))

(defmacro closing ((f form) &body body)
  "closeAtEnd: f, closed (pf-close) when body is done."
  `(let ((,f ,form)) (declare (ignorable ,f)) (unwind-protect (progn ,@body) (ignore-errors (pf-close ,f)))))

(defun setattr (&key mode size atime mtime) (make-p9-setattr :mode mode :size size :atime atime :mtime mtime))

(defun libc-path (path &rest extra-octets)
  "path's UTF-8 bytes, then extra-octets, then a NUL: a name Lisp strings cannot spell."
  (coerce (concatenate '(vector (unsigned-byte 8)) (utf8 path) extra-octets '(0)) 'octets))

(defun run-limited (seconds fn)
  "Call fn in a thread, waiting at most seconds: its value, or :timeout."
  (let ((th (sb-thread:make-thread (lambda () (handler-case (funcall fn) (error (e) e))) :name "limited")))
    (multiple-value-bind (v status) (sb-thread:join-thread th :timeout seconds :default :timeout)
      (declare (ignore status))
      v)))

;;; ---- In-memory file systems (fstest.MapFS and the test file systems built on it) ----

(defstruct (mf (:constructor %mf)) data (mode #o644) (type :file) (mtime 0))

(defun mf (data &key (mode #o644) (type :file) (mtime 0))
  "A map entry: data is the content of a file (a string is its UTF-8) or the target of a link (a string)."
  (%mf :data (if (and (stringp data) (not (eq type :symlink))) (octets data) data)
       :mode mode :type type :mtime mtime))

(defclass map-fs ()
  ((files :initarg :files :accessor files))
  (:documentation "fstest.MapFS: names to entries; a directory that holds names needs no entry of its own."))

(defun map-files (&rest pairs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (name entry) on pairs by #'cddr do (setf (gethash name h) entry))
    h))

(defun make-fs (class &rest pairs-and-initargs)
  "An instance of class over the map of the (name entry) pairs before the first keyword; initargs after it."
  (let* ((k (position-if #'keywordp pairs-and-initargs))
         (pairs (subseq pairs-and-initargs 0 k)) (initargs (and k (subseq pairs-and-initargs k))))
    (apply #'make-instance class :files (apply #'map-files pairs) initargs)))

(defun under (name dir) (and (> (length name) (1+ (length dir))) (string= dir name :end2 (length dir))
                             (char= (char name (length dir)) #\/)))

(defun mf-lookup (fs name)
  "The entry of name, an implied directory (mode 555, as MapFS) for a name others are below, or nil."
  (or (gethash name (files fs))
      (and (or (string= name ".")
               (loop for other being the hash-keys of (files fs) thereis (under other name)))
           (mf nil :type :directory :mode #o555))))

(defun base-of (name) (subseq name (1+ (or (position #\/ name :from-end t) -1))))
(defun parent-of (name) (let ((i (position #\/ name :from-end t))) (if i (subseq name 0 i) ".")))

(defun mf-info (name e)
  (make-file-info :name (base-of name) :type (mf-type e) :mode (mf-mode e)
                  :size (if (eq (mf-type e) :file) (length (mf-data e)) 0) :mtime (mf-mtime e)))

(defmethod fs-stat ((fs map-fs) name)
  (let ((e (mf-lookup fs name))) (if e (mf-info name e) (fs-error :enoent))))

(defmethod fs-read-dir ((fs map-fs) name)
  (let ((e (mf-lookup fs name)))
    (cond ((null e) (fs-error :enoent))
          ((not (eq (mf-type e) :directory)) (fs-error :enotdir))
          (t (let ((children nil))
               (loop for other being the hash-keys of (files fs)
                     do (let ((rest (cond ((string= name ".") other) ((under other name) (subseq other (1+ (length name)))))))
                          (when rest (pushnew (subseq rest 0 (position #\/ rest)) children :test #'string=))))
               (loop for c in (sort children #'string<)
                     for full = (if (string= name ".") c (format nil "~a/~a" name c))
                     collect (mf-info full (mf-lookup fs full))))))))

(defmethod fs-open-file ((fs map-fs) name)
  (let ((e (mf-lookup fs name)))
    (cond ((null e) (fs-error :enoent))
          ((eq (mf-type e) :directory) (fs-error :eisdir))
          ((eq (mf-type e) :symlink) (fs-error :einval))
          (t (copy-seq (mf-data e))))))

(defmethod fs-read-link ((fs map-fs) name)
  (let ((e (mf-lookup fs name)))
    (cond ((null e) (fs-error :enoent))
          ((eq (mf-type e) :symlink) (mf-data e))
          (t (fs-error :einval)))))

(defun content (fs name)
  "The content of the file at name as a string (memFS.content), and whether there is one."
  (let ((e (gethash name (files fs))))
    (if e (values (from-utf8 (coerce (mf-data e) 'octets)) t) (values "" nil))))

;;; writableFS: WriteFile, Remove and Rename on a MapFS. keep nil stores only the size, for the test of the bound
;;; of what is held in memory (the content is a quarter of a GiB).
(defclass writable-fs (map-fs) ((keep :initarg :keep :initform t :reader keep)))

(defmethod fs-write-file ((fs writable-fs) name data perm)
  (setf (gethash name (files fs))
        (mf (if (keep fs) (copy-seq data) (make-array 0 :element-type '(unsigned-byte 8))) :mode perm)))
(defmethod fs-remove ((fs writable-fs) name) (remhash name (files fs)))
(defmethod fs-rename ((fs writable-fs) old new)
  (setf (gethash new (files fs)) (gethash old (files fs)))
  (remhash old (files fs)))

;;; memFS: every method that makes an fs-adapter writable. Each changes the map as a file system changes its files
;;; and fails as one fails; the name in refused cannot be changed (EACCES).
(defclass mem-fs (map-fs) ((refused :initarg :refused :initform nil :accessor refused)))

(defmethod fs-stat ((fs mem-fs) name)
  ;; MapFS's, except that a path through a regular file is no directory, as on a host.
  (loop for dir = (parent-of name) then (parent-of dir)
        until (string= dir ".")
        do (let ((e (gethash dir (files fs)))) (when (and e (eq (mf-type e) :file)) (fs-error :enotdir))))
  (call-next-method))

(defun change (fs name)
  "Fail as the file system refuses a change of name."
  (when (equal name (refused fs)) (fs-error :eacces))
  (let ((dir (parent-of name)))
    (unless (string= dir ".")
      (unless (eq (file-info-type (fs-stat fs dir)) :directory) (fs-error :enotdir)))))

(defun exists (fs name) (not (failure (fs-stat fs name))))

(defmethod fs-write-file ((fs mem-fs) name data perm)
  (change fs name)
  (setf (gethash name (files fs)) (mf (copy-seq data) :mode perm :mtime (get-universal-time))))

(defmethod fs-mkdir ((fs mem-fs) name perm)
  (change fs name)
  (when (exists fs name) (fs-error :eexist))
  (setf (gethash name (files fs)) (mf nil :type :directory :mode perm)))

(defmethod fs-remove ((fs mem-fs) name)
  (change fs name)
  (unless (exists fs name) (fs-error :enoent))
  (when (loop for other being the hash-keys of (files fs) thereis (under other name)) (fs-error :enotempty))
  (remhash name (files fs)))

(defmethod fs-rename ((fs mem-fs) old new)
  (change fs new)
  (unless (exists fs old) (fs-error :enoent))
  (let ((moved (loop for name being the hash-keys of (files fs) using (hash-value e)
                     when (or (string= name old) (under name old)) collect (cons name e))))
    (loop for (name . e) in moved
          do (remhash name (files fs))
             (setf (gethash (concatenate 'string new (subseq name (length old))) (files fs)) e))))

(defmethod fs-symlink ((fs mem-fs) target name)
  (change fs name)
  (setf (gethash name (files fs)) (mf target :type :symlink :mode #o777)))

(defmethod fs-link ((fs mem-fs) old new)
  (change fs new)
  (let ((e (gethash old (files fs))))
    (unless e (fs-error :enoent))
    (setf (gethash new (files fs)) e)))

(defmethod fs-chmod ((fs mem-fs) name mode)
  (change fs name)
  (let ((e (gethash name (files fs))))
    (unless e (fs-error :enoent))
    (setf (mf-mode e) mode)))

(defmethod fs-chtimes ((fs mem-fs) name atime mtime)
  ;; Keeps the modification time only; nil leaves it as it is.
  (declare (ignore atime))
  (change fs name)
  (let ((e (gethash name (files fs))))
    (unless e (fs-error :enoent))
    (when mtime (setf (mf-mtime e) mtime))))

;;; largeFS: a memFS whose files all have the size large by their fs-stat, without taking the memory, and whose
;;; file unreadable can be seen but not read.
(defclass large-fs (mem-fs) ((large :initarg :large :reader large) (unreadable :initarg :unreadable :initform nil)))

(defmethod fs-stat ((fs large-fs) name)
  (let ((info (call-next-method))) (setf (file-info-size info) (large fs)) info))

(defmethod fs-open-file ((fs large-fs) name)
  (if (equal name (slot-value fs 'unreadable)) (fs-error :eacces) (call-next-method)))

;;; Streams of content: forward only (forwardFile), seekable without a read at an offset (seekFile), and one whose
;;; first close fails while it closes (closeFailsOnceFile).
(defclass octet-in (sb-gray:fundamental-binary-input-stream)
  ((data :initarg :data) (pos :initform 0) (seekable :initarg :seekable :initform nil)
   (on-close :initarg :on-close :initform nil) (closed :initform nil)))

(defmethod stream-element-type ((s octet-in)) '(unsigned-byte 8))

(defmethod sb-gray:stream-read-byte ((s octet-in))
  (with-slots (data pos closed) s
    (when closed (error "read of a closed stream"))
    (if (< pos (length data)) (prog1 (aref data pos) (incf pos)) :eof)))

(defmethod sb-gray:stream-read-sequence ((s octet-in) seq &optional (start 0) end)
  (with-slots (data pos closed) s
    (when closed (error "read of a closed stream"))
    (let* ((end (or end (length seq))) (n (max 0 (min (- end start) (- (length data) pos)))))
      (replace seq data :start1 start :end1 (+ start n) :start2 pos)
      (incf pos n)
      (+ start n))))

(defmethod sb-gray:stream-file-position ((s octet-in) &optional position)
  (with-slots (data pos seekable) s
    (cond ((null position) (and seekable pos))
          ;; As MapFS's Seek: no offset before the start or past the end.
          ((and seekable (integerp position) (<= 0 position (length data))) (setf pos position) t)
          (t nil))))

(defmethod close ((s octet-in) &key abort)
  (declare (ignore abort))
  (with-slots (closed on-close) s
    (when closed (error "close of a closed stream"))
    (setf closed t)
    (when on-close (funcall on-close))
    t))

(defclass forward-fs (map-fs) ())
(defmethod fs-open-file ((fs forward-fs) name)
  (make-instance 'octet-in :data (call-next-method)))

(defclass seek-fs (map-fs) ())
(defmethod fs-open-file ((fs seek-fs) name)
  (make-instance 'octet-in :data (call-next-method) :seekable t))

(defclass close-fails-once-fs (map-fs) ((closes :initform 0 :accessor closes)))
(defmethod fs-open-file ((fs close-fails-once-fs) name)
  (make-instance 'octet-in :data (call-next-method)
                           :on-close (lambda () (when (= (incf (closes fs)) 1) (error "a close that fails once")))))

;;; ---- hostfs_test.go ----

;; TestDirNeverLeavesItsDirectory
(deftest test-dir-never-leaves-its-directory "dir"
  (let* ((outside (temp-dir)) (root (host-path outside "root")))
    (write-host-file outside "secret" "secret" #o644)
    (sb-posix:mkdir root #o755)
    (sb-posix:symlink outside (host-path root "out"))
    (sb-posix:symlink (host-path outside "secret") (host-path root "file"))
    (let ((d (open-host-dir root)))
      (unwind-protect
           (progn
             ;; The links are seen as links, and nothing goes through them.
             (check "a link out of the directory is a link" (eq (pa-type (p9-stat d "/out")) :symlink))
             (check "readlink of a link out" (string= (p9-readlink d "/file") (host-path outside "secret")))
             (dolist (path '("/out/secret" "/file" "/../secret"))
               (let ((f nil))
                 (check (format nil "open ~a does not reach outside the directory" path)
                        (failure (setf f (open-for d path :read t))))
                 (when f (pf-close f))))
             (check "stat does not go through a link out of the directory" (failure (p9-stat d "/out/secret")))
             (let ((f nil))
               (check "create does not go through a link out of the directory"
                      (failure (setf f (p9-create d "/out/planted" #o644))))
               (when f (pf-close f)))
             (check "rename does not go through a link out of the directory" (failure (p9-rename d "/file" "/out/moved")))
             (check "no file was made outside the directory" (not (host-exists (host-path outside "planted")))))
        (host-dir-close d)))))

;; TestDirOpensOnlyRegularFiles
(deftest test-dir-opens-only-regular-files "dir"
  (with-test-dir (d root)
    (sb-posix:mkdir (host-path root "sub") #o755)
    (check "open of a directory is EISDIR" (fails-with (failure (open-for d "/sub" :read t)) :eisdir))
    (check "rmdir of nothing (an unlink of a directory) is EISDIR" (fails-with (failure (p9-remove d "/sub" nil)) :eisdir))
    (closing (f (p9-create d "/file" #o644))
      (check "unlink asked as rmdir is ENOTDIR" (fails-with (failure (p9-remove d "/file" t)) :enotdir))
      ;; An open file outlives its name.
      (p9-remove d "/file" nil)
      (check "write to a removed open file" (= (write-at f "still here" 0) 10))
      (check "stat of a removed open file" (= (pa-size (pf-stat f)) 10)))))

;; TestIOFSWithoutWriteMethodsIsReadOnly
(deftest test-iofs-without-write-methods-is-read-only "iofs"
  (let ((fs (make-fs-adapter (make-fs 'map-fs "a.txt" (mf "alpha")))))
    (closing (f (open-for fs "/a.txt" :read t))
      (check "read at 2" (string= (read-at f 3 2) "pha")))
    (check "open for writing is EROFS" (fails-with (failure (open-for fs "/a.txt" :write t)) :erofs))
    (check "create is EROFS" (fails-with (failure (p9-create fs "/b.txt" #o644)) :erofs))
    (check "mkdir is EROFS" (fails-with (failure (p9-mkdir fs "/d" #o755)) :erofs))
    (check "remove is EROFS" (fails-with (failure (p9-remove fs "/a.txt" nil)) :erofs))
    (check "rename is EROFS" (fails-with (failure (p9-rename fs "/a.txt" "/b.txt")) :erofs))
    (check "symlink is EOPNOTSUPP" (fails-with (failure (p9-symlink fs "/l" "a.txt")) :eopnotsupp))
    (check "link is EPERM" (fails-with (failure (p9-link fs "/a.txt" "/l")) :eperm))))

(defun read-steps (f steps)
  "Each (offset want) of steps, read 3 bytes at offset: the steps that read otherwise, with what they read."
  (loop for (off want) in steps
        for got = (handler-case (read-at f 3 off) (error (e) e))
        unless (equal got want) collect (list off got)))

;; TestIOFSReadsAtAnyOffsetOfAForwardOnlyFile
(deftest test-iofs-reads-at-any-offset-of-a-forward-only-file "iofs"
  (let ((fs (make-fs-adapter (make-fs 'forward-fs "f" (mf "0123456789")))))
    (closing (f (open-for fs "/f" :read t))
      (let ((bad (read-steps f '((4 "456") (7 "789") (0 "012") (9 "9") (20 "")))))
        (check (format nil "a forward-only file reads at any offset~@[ (wrong: ~s)~]" bad) (null bad))))))

;; TestIOFSWritesThroughWriteFile
(deftest test-iofs-writes-through-write-file "iofs"
  (let* ((backing (make-fs 'writable-fs "f" (mf "hello" :mode #o644)))
         (fs (make-fs-adapter backing)))
    ;; Two opens of one file share its content.
    (let ((a (open-for fs "/f" :read t :write t))
          (b (open-for fs "/f" :write t)))
      (write-at a "J" 0)
      (write-at b "!" 7)
      (check "after two writers the file holds Jello\\0\\0!"
             (equal (content backing "f") (format nil "Jello~c~c!" (code-char 0) (code-char 0))))
      ;; The open file follows a rename, and outlives its removal without bringing the name back.
      (p9-rename fs "/f" "/g")
      (pf-truncate a 2)
      (check "after the rename g holds Je and f is gone"
             (and (equal (content backing "g") "Je") (not (nth-value 1 (content backing "f")))))
      (p9-remove fs "/g" nil)
      (write-at b "x" 0)
      (check "a write to a removed open file does not make its name again" (not (nth-value 1 (content backing "g"))))
      (check "stat of the removed open file has size 2" (= (pa-size (pf-stat b)) 2))
      (pf-close a)
      (pf-close b))
    (closing (created (p9-create fs "/new" #o600))
      (check "create of an existing name is EEXIST" (fails-with (failure (p9-create fs "/new" #o600)) :eexist)))))

;; TestIOFSBoundsWhatItHoldsInMemory
(deftest test-iofs-bounds-what-it-holds-in-memory "iofs"
  (let* ((fs (make-fs-adapter (make-fs 'writable-fs :keep nil)))
         (f (p9-create fs "/big" #o644)))
    (check "a write beyond the bound is EFBIG" (fails-with (failure (write-at f "x" +max-buffered-bytes+)) :efbig))
    (check "a truncate beyond the bound is EFBIG"
           (fails-with (failure (pf-truncate f (1+ +max-buffered-bytes+))) :efbig))
    (pf-truncate f (expt 2 20))
    ;; The bound is shared by the open files, and given back on close.
    (let ((g (p9-create fs "/other" #o644)))
      (check "a second file over the shared bound is EFBIG"
             (fails-with (failure (pf-truncate g +max-buffered-bytes+)) :efbig))
      (pf-close f)
      (check "after the first file closed the second may take the bound"
             (not (failure (pf-truncate g (- +max-buffered-bytes+ 4096)))))
      (pf-close g)))
  (sb-ext:gc :full t))

;;; ---- dir_test.go ----

;; TestOpenDirOfNoDirectory
(deftest test-open-dir-of-no-directory "dir"
  (let ((root (temp-dir)))
    (check "a missing directory is not-exist" (fails-with (failure (open-host-dir (host-path root "missing"))) :not-exist))
    (write-host-file root "file" "x" #o644)
    (let ((d nil))
      (check "a regular file does not open as a directory" (failure (setf d (open-host-dir (host-path root "file")))))
      (when d (host-dir-close d)))))

(defun fs-disagreements (fs)
  "fstest.TestFS of the fs-* side: walking from \".\", each entry fs-read-dir lists agrees with fs-stat of its name
   (name, type, mode, size, mtime), listings are sorted, and each file's content (fs-open-file) is as long as its
   size. The problems found, and the names of the files found."
  (let ((problems nil) (found nil))
    (labels ((walk (dir)
               (let ((list (fs-read-dir fs dir)))
                 (unless (equal (mapcar #'file-info-name list) (sort (mapcar #'file-info-name list) #'string<))
                   (push (format nil "~a: not sorted" dir) problems))
                 (dolist (e list)
                   (let* ((name (if (string= dir ".") (file-info-name e) (format nil "~a/~a" dir (file-info-name e))))
                          (st (fs-stat fs name)))
                     (unless (and (equal (file-info-name e) (file-info-name st)) (eq (file-info-type e) (file-info-type st))
                                  (eql (file-info-mode e) (file-info-mode st)) (eql (file-info-size e) (file-info-size st))
                                  (eql (file-info-mtime e) (file-info-mtime st)))
                       (push (format nil "~a: listed ~s, stat ~s" name e st) problems))
                     (case (file-info-type e)
                       (:directory (walk name))
                       (:file (push name found)
                        (let ((data (octets-of (fs-open-file fs name))))
                          (unless (= (length data) (file-info-size st))
                            (push (format nil "~a: ~d bytes, size ~d" name (length data) (file-info-size st)) problems))))))))))
      (unless (eq (file-info-type (fs-stat fs ".")) :directory) (push ". is no directory" problems))
      (walk "."))
    (values (reverse problems) found)))

;; TestDirIOFS
(deftest test-dir-iofs "dir"
  (with-test-dir (d root)
    (write-host-file root "a.txt" "alpha" #o644)
    (sb-posix:mkdir (host-path root "sub") #o755)
    (write-host-file root "sub/b.txt" "beta" #o644)
    (let ((settled (unix 2020 1 2 3 4 5)))
      (sb-posix:utimes (host-path root "sub") settled settled))
    (multiple-value-bind (problems found) (fs-disagreements d)
      (check (format nil "fs-stat, fs-read-dir and fs-open-file agree~{~%  ~a~}" problems) (null problems))
      (check "the expected files are found" (subsetp '("a.txt" "sub/b.txt") found :test #'string=)))
    (check "the files' contents"
           (and (string= (from-utf8 (octets-of (fs-open-file d "a.txt"))) "alpha")
                (string= (from-utf8 (octets-of (fs-open-file d "sub/b.txt"))) "beta")))
    (check "names that are not io/fs names are invalid"
           (every (lambda (n) (fails-with (failure (fs-stat d n)) :einval)) '("/a.txt" "../a.txt" "sub/" "sub/./b.txt" "")))
    ;; Go's root.FS() follows a link inside the root (its Stat and Open reach the file). Here links are links:
    ;; fs-stat answers the link itself and fs-open-file of a link fails (ELOOP). This pins the Lisp behaviour.
    (sb-posix:symlink "a.txt" (host-path root "ln"))
    (check "(Lisp) fs-stat of a link inside the root is the link" (eq (file-info-type (fs-stat d "ln")) :symlink))
    (check "(Lisp) fs-open-file of a link inside the root is ELOOP"
           (fails-with (failure (octets-of (fs-open-file d "ln"))) :eloop))
    (check "(Lisp) fs-read-link of a link inside the root" (string= (fs-read-link d "ln") "a.txt"))))

;; TestDirStat
(deftest test-dir-stat "dir"
  (with-test-dir (d root)
    (write-host-file root "file" "hello" #o4755)
    (let ((mtime (unix 2020 1 2 3 4 5)))
      (sb-posix:utimes (host-path root "file") mtime mtime)
      (sb-posix:mkdir (host-path root "sub") #o750)
      (sb-posix:chmod (host-path root "sub") #o750)
      (sb-posix:symlink "file" (host-path root "link"))
      (let ((a (p9-stat d "/file")))
        (check "file: a file, its bits without set-id, its size and mtime"
               (and (eq (pa-type a) :file) (= (pa-mode a) #o755) (= (pa-size a) 5) (= (pa-mtime a) (ns mtime))))
        (check "file: the host's inode and links" (and (/= (pa-ino a) 0) (= (pa-nlink a) 1))))
      (let ((a (p9-stat d "/sub")))
        (check "directory" (and (eq (pa-type a) :dir) (= (pa-mode a) #o750) (= (pa-size a) 0))))
      (let ((a (p9-stat d "/link")))
        (check "link" (and (eq (pa-type a) :symlink) (= (pa-size a) 4))))
      (check "the root" (eq (pa-type (p9-stat d "/")) :dir))
      (check "a missing file is not-exist" (fails-with (failure (p9-stat d "/missing")) :not-exist)))))

;; TestDirReadDir
(deftest test-dir-read-dir "dir"
  (with-test-dir (d root)
    (write-host-file root "file" "x" #o644)
    (sb-posix:mkdir (host-path root "sub") #o755)
    (sb-posix:symlink "file" (host-path root "link"))
    (let ((list (sort (copy-list (p9-read-dir d "/")) #'string< :key #'pd-name)))
      (check "the names and types"
             (equal (mapcar (lambda (e) (list (pd-name e) (pd-type e))) list)
                    '(("file" :file) ("link" :symlink) ("sub" :dir))))
      (check "each entry has the inode and device of its file"
             (every (lambda (e) (let ((a (p9-stat d (p9-join "/" (pd-name e)))))
                                  (and (= (pd-ino e) (pa-ino a)) (= (pd-dev e) (pa-dev a)))))
                    list)))
    (check "a missing directory is not-exist" (fails-with (failure (p9-read-dir d "/missing")) :not-exist))
    (check "a regular file is not listed as a directory" (failure (p9-read-dir d "/file")))))

;; TestDirOpenFlags
(deftest test-dir-open-flags "dir"
  (with-test-dir (d root)
    (write-host-file root "f" "hello" #o644)
    (closing (r (open-for d "/f" :read t))
      (check "read" (string= (read-at r 5 0) "hello"))
      (check "no write through a file opened for reading" (failure (write-at r "x" 0)))
      (closing (w (open-for d "/f" :write t))
        (write-at w "J" 0)
        (check "no read through a file opened for writing" (failure (read-at w 5 0)))
        (check "after a write the file holds Jello" (string= (host-content root "f") "Jello"))
        (closing (rw (open-for d "/f" :read t :write t :truncate t))
          (check "after an open that truncates the size is 0" (= (pa-size (pf-stat rw)) 0))
          (write-at rw "new" 0)
          (multiple-value-bind (s n) (read-at rw 5 0)
            (check "read back stops at the end" (and (= n 3) (string= s "new")))))))
    (check "open of a missing file is not-exist" (fails-with (failure (open-for d "/missing" :read t)) :not-exist))))

;; TestDirFile
(deftest test-dir-file "dir"
  (with-test-dir (d root)
    (let ((f (p9-create d "/f" #o600)))
      (check "created with its mode" (= (pa-mode (p9-stat d "/f")) #o600))
      (write-at f "0123456789" 0)
      (pf-truncate f 4)
      (pf-sync f)
      (check "the host file holds 0123" (string= (host-content root "f") "0123"))
      (let ((a (pf-stat f))) (check "stat" (and (= (pa-size a) 4) (eq (pa-type a) :file))))
      (pf-close f)
      (check "stat of a closed file fails as closed (EBADF)" (fails-with (failure (pf-stat f)) :ebadf))
      (check "create of an existing name is exist" (fails-with (failure (p9-create d "/f" #o600)) :exist))
      ;; Lisp-specific: the closed file's descriptor number may be reused by the next open; the closed file must
      ;; not reach the file that got it (os.File's ErrClosed guarantees this in Go).
      (write-host-file root "other" "a longer file" #o644)
      (closing (g (open-for d "/other" :read t))
        (check "(Lisp) a closed file does not reach a file opened after it" (failure (pf-stat f)))
        (check "(Lisp) a second close of a file does not close a file opened after it"
               (progn (ignore-errors (pf-close f)) (string= (read-at g 13 0) "a longer file")))))))

;; TestDirChanges
(deftest test-dir-changes "dir"
  (with-test-dir (d root)
    (write-host-file root "f" "data" #o644)
    (p9-mkdir d "/d" #o700)
    (let ((a (p9-stat d "/d"))) (check "made directory" (and (eq (pa-type a) :dir) (= (pa-mode a) #o700))))
    (check "mkdir of an existing name is exist" (fails-with (failure (p9-mkdir d "/d" #o700)) :exist))
    (p9-symlink d "/l" "d/../f")
    (check "readlink" (string= (p9-readlink d "/l") "d/../f"))
    (check "readlink of a regular file fails" (failure (p9-readlink d "/f")))
    ;; The guest could not name a target that is not UTF-8.
    (let ((target (coerce #(#xff 0) 'octets)) (path (libc-path (host-path root "bad"))))
      (sb-sys:with-pinned-objects (target path)
        (assert (zerop (%symlinkat (sb-sys:vector-sap target) +at-fdcwd+ (sb-sys:vector-sap path))))))
    (check "readlink of a target that is not UTF-8 is EILSEQ" (fails-with (failure (p9-readlink d "/bad")) :eilseq))
    (p9-link d "/f" "/d/hard")
    (check "after a hard link the file has 2 links" (= (pa-nlink (p9-stat d "/f")) 2))
    (check "the hard link holds data" (string= (host-content root "d/hard") "data"))
    (p9-rename d "/d/hard" "/moved")
    (check "the renamed file holds data" (string= (host-content root "moved") "data"))
    (check "rename of a missing name is not-exist" (fails-with (failure (p9-rename d "/missing" "/other")) :not-exist))
    (check "rmdir of an empty directory" (not (failure (p9-remove d "/d" t))))
    (check "unlink" (not (failure (p9-remove d "/moved" nil))))
    (check "unlink of a missing name is not-exist" (fails-with (failure (p9-remove d "/moved" nil)) :not-exist))
    (check "the host no longer has the removed file" (not (host-exists (host-path root "moved"))))))

;; TestDirSetAttr
(deftest test-dir-set-attr "dir"
  (with-test-dir (d root)
    (write-host-file root "f" "0123456789" #o644)
    (sb-posix:symlink "f" (host-path root "link"))
    (sb-posix:mkdir (host-path root "d") #o755)
    (let ((atime (ns (unix 2001 1 1))) (mtime (ns (unix 2002 2 2))) (path (host-path root "f")))
      (p9-setattr d "/f" (setattr :size 3 :mode #o600 :atime atime :mtime mtime))
      (let ((st (sb-posix:stat path)))
        (check "after the change: size 3, mode 600, the mtime"
               (and (= (sb-posix:stat-size st) 3) (= (logand (sb-posix:stat-mode st) #o777) #o600)
                    (= (ns (sb-posix:stat-mtime st)) mtime))))
      ;; A change of the access time alone leaves the modification time.
      (p9-setattr d "/f" (setattr :atime (ns (unix 2003 3 3))))
      (check "a change of the access time leaves the mtime" (= (pa-mtime (p9-stat d "/f")) mtime))
      ;; A change of the mode alone leaves the times.
      (p9-setattr d "/f" (setattr :mode #o600))
      (let ((a (p9-stat d "/f")))
        (check "a change of the mode leaves the times" (and (= (pa-mode a) #o600) (= (pa-mtime a) mtime))))
      ;; The link's target keeps its mode; a link has no size to set.
      (check "a mode change of a link is accepted" (not (failure (p9-setattr d "/link" (setattr :mode #o640)))))
      (check "the link's target keeps its mode" (= (pa-mode (p9-stat d "/f")) #o600))
      (check "a size change of a link is EINVAL" (fails-with (failure (p9-setattr d "/link" (setattr :size 3))) :einval))
      ;; The host refuses to open a directory for writing.
      (check "a size change of a directory is EISDIR" (fails-with (failure (p9-setattr d "/d" (setattr :size 3))) :eisdir))
      (check "a change of a missing file is not-exist"
             (fails-with (failure (p9-setattr d "/missing" (setattr :mode #o600))) :not-exist)))))

;; TestDirSetAttrModeAndSize
(deftest test-dir-set-attr-mode-and-size "dir"
  (with-test-dir (d root)
    ;; Granting write permission and truncating a read-only file succeeds.
    (write-host-file root "ro" "hello" #o444)
    (check "SetAttr(0644, 0) of a 0444 file" (not (failure (p9-setattr d "/ro" (setattr :mode #o644 :size 0)))))
    (check "ro after it: size 0, mode 644"
           (let ((st (sb-posix:stat (host-path root "ro"))))
             (and (= (sb-posix:stat-size st) 0) (= (logand (sb-posix:stat-mode st) #o777) #o644))))
    ;; Removing write permission and truncating a writable file truncates first.
    (write-host-file root "rw" "hello" #o644)
    (check "SetAttr(0444, 0) of a 0644 file" (not (failure (p9-setattr d "/rw" (setattr :mode #o444 :size 0)))))
    (check "rw after it: size 0, mode 444"
           (let ((st (sb-posix:stat (host-path root "rw"))))
             (and (= (sb-posix:stat-size st) 0) (= (logand (sb-posix:stat-mode st) #o777) #o444))))))

;; TestDirOpensNoLinkAtTheEnd
(deftest test-dir-opens-no-link-at-the-end "dir"
  (with-test-dir (d root)
    (write-host-file root "f" "x" #o644)
    (sb-posix:symlink "f" (host-path root "l"))
    (check "open of a link is ELOOP" (fails-with (failure (open-for d "/l" :read t)) :eloop))
    ;; Refused before it acts: the file the link leads to keeps what it holds.
    (check "truncating open of a link is ELOOP" (fails-with (failure (open-for d "/l" :write t :truncate t)) :eloop))
    (check "the file the link leads to keeps x" (string= (host-content root "f") "x"))
    (check "the file opens by its own name" (not (failure (pf-close (open-for d "/f" :read t)))))))

;;; ---- dir_unix_test.go ----

;; TestDirRefusesAFIFOWithoutBlocking
(deftest test-dir-refuses-a-fifo-without-blocking "dir"
  (with-test-dir (d root)
    (sb-posix:mkfifo (host-path root "fifo") #o644)
    ;; In a thread with a time limit, so that an open that blocks shows as a failure instead of a hang.
    (check "open of a FIFO for reading is EPERM"
           (fails-with (run-limited 10 (lambda () (failure (open-for d "/fifo" :read t)))) :eperm))
    ;; With no reader, opening it for writing fails at once.
    (check "a FIFO does not open for writing"
           (let ((r (run-limited 10 (lambda () (handler-case (progn (pf-close (open-for d "/fifo" :write t)) :opened)
                                                 (error () :failed))))))
             (eq r :failed)))))

(defun df-kilobytes (path)
  "The size of the host file system path is on in KiB, as df -k reports it."
  (let* ((out (with-output-to-string (s)
                (sb-ext:run-program "/bin/df" (list "-k" path) :output s :error nil)))
         (line (second (remove "" (uiop:split-string out :separator '(#\Newline)) :test #'string=)))
         (fields (remove "" (uiop:split-string line :separator '(#\Space #\Tab)) :test #'string=)))
    (parse-integer (second fields))))

;; TestDirStatFS
(deftest test-dir-stat-fs "dir"
  (with-test-dir (d root)
    (let ((got (p9-statfs d)))
      ;; Go compares with syscall.Statfs; SBCL's sb-posix has no statfs, so the size df reports (f_blocks times
      ;; f_bsize, in KiB) is compared instead. The count of files is not compared: APFS makes it of the free space.
      (check "the block size times the blocks is the size df reports, and there are files"
             (and (plusp (pst-block-size got))
                  (= (floor (* (pst-blocks got) (pst-block-size got)) 1024) (df-kilobytes root))
                  (plusp (pst-files got))))
      (check "free blocks in order"
             (<= (pst-blocks-available got) (pst-blocks-free got) (pst-blocks got))))
    (sb-posix:rmdir root)
    (check "the space of a removed directory is not-exist" (fails-with (failure (p9-statfs d)) :not-exist))))

;;; ---- times_test.go ----

;; TestDirChangesOneTimeOnly
(deftest test-dir-changes-one-time-only "dir"
  (with-test-dir (d root)
    (write-host-file root "f" "x" #o644)
    (let ((path (host-path root "f")) (atime (unix 2001 1 1)) (mtime (unix 2002 2 2))
          (later-m (unix 2003 3 3)) (later-a (unix 2004 4 4)))
      (p9-setattr d "/f" (setattr :atime (ns atime) :mtime (ns mtime)))
      (p9-setattr d "/f" (setattr :mtime (ns later-m)))
      (let ((st (sb-posix:stat path)))
        (check "a change of the mtime leaves the atime"
               (and (= (sb-posix:stat-atime st) atime) (= (sb-posix:stat-mtime st) later-m))))
      (p9-setattr d "/f" (setattr :atime (ns later-a)))
      (let ((st (sb-posix:stat path)))
        (check "a change of the atime leaves the mtime"
               (and (= (sb-posix:stat-atime st) later-a) (= (sb-posix:stat-mtime st) later-m)))))))

;;; ---- iofs_test.go ----

;; TestIOFSStat
(deftest test-iofs-stat "iofs"
  (let* ((mtime (unix 2020 1 2 3 4 5))
         (fs (make-fs-adapter (make-fs 'map-fs "f" (mf "hello" :mode #o2640 :mtime mtime) "d/x" (mf "x")
                                       "l" (mf "f" :type :symlink :mode #o777))))
         (a (p9-stat fs "/f")))
    (check "file: the bits without set-id, size and mtime"
           (and (eq (pa-type a) :file) (= (pa-mode a) #o640) (= (pa-size a) 5) (= (pa-mtime a) (ns mtime))))
    (check "file: no inode, device or links of the host's" (and (= (pa-ino a) 0) (= (pa-dev a) 0) (= (pa-nlink a) 0)))
    (let ((a (p9-stat fs "/d"))) (check "directory" (and (eq (pa-type a) :dir) (= (pa-size a) 0))))
    (check "link" (eq (pa-type (p9-stat fs "/l")) :symlink))
    (check "a missing file is not-exist" (fails-with (failure (p9-stat fs "/missing")) :not-exist))
    (check "the space of an fs-* file system is unknown" (equalp (p9-statfs fs) (make-p9-statfs)))))

;; TestIOFSReadDir
(deftest test-iofs-read-dir "iofs"
  ;; Go's "\xff" name: in Lisp a name that is not UTF-8 is one with a lone surrogate, which cannot be encoded.
  ;; Go's vanishing entry (a DirEntry whose Info fails) has no counterpart: fs-read-dir answers file-infos whole.
  (let* ((not-utf8 (string (code-char #xd800)))
         (fs (make-fs-adapter (make-fs 'map-fs "b" (mf "b") "a/x" (mf "x") "l" (mf "b" :type :symlink :mode #o777)
                                       not-utf8 (mf "not UTF-8"))))
         (list (p9-read-dir fs "/")))
    (check (format nil "names the guest could not name are left out (listed ~s)" (mapcar #'pd-name list))
           (equal (mapcar (lambda (e) (list (pd-name e) (pd-type e) (pd-ino e) (pd-dev e))) list)
                  '(("a" :dir 0 0) ("b" :file 0 0) ("l" :symlink 0 0))))
    (check "a missing directory is not-exist" (fails-with (failure (p9-read-dir fs "/missing")) :not-exist))))

;; TestIOFSReadlink
(deftest test-iofs-readlink "iofs"
  (let ((fs (make-fs-adapter (make-fs 'map-fs "f" (mf "x") "l" (mf "d/f" :type :symlink :mode #o777)
                                      "bad" (mf (string (code-char #xd800)) :type :symlink :mode #o777)))))
    (check "readlink" (equal (p9-readlink fs "/l") "d/f"))
    (check "readlink of a target that is not UTF-8 is EILSEQ"
           (fails-with (failure (p9-readlink fs "/bad")) :eilseq))
    (check "readlink of a regular file is invalid" (fails-with (failure (p9-readlink fs "/f")) :invalid))))

;; TestIOFSFileOpenForReading
(deftest test-iofs-file-open-for-reading "iofs"
  (let ((fs (make-fs-adapter (make-fs 'map-fs "f" (mf "hello" :mode #o644)))))
    (check "open of a missing file is not-exist" (fails-with (failure (open-for fs "/missing" :read t)) :not-exist))
    (closing (f (open-for fs "/f" :read t))
      (let ((a (pf-stat f)))
        (check "stat" (and (eq (pa-type a) :file) (= (pa-size a) 5) (= (pa-mode a) #o644))))
      (check "write is EBADF" (fails-with (failure (write-at f "x" 0)) :ebadf))
      (check "truncate is EBADF" (fails-with (failure (pf-truncate f 0)) :ebadf))
      (check "sync" (not (failure (pf-sync f)))))))

;; TestIOFSReadsAtAnyOffsetOfASeekableFile
(deftest test-iofs-reads-at-any-offset-of-a-seekable-file "iofs"
  (let ((fs (make-fs-adapter (make-fs 'seek-fs "f" (mf "0123456789")))))
    (closing (f (open-for fs "/f" :read t))
      (let ((bad (read-steps f `((4 "456") (0 "012") (8 "89") (10 "") (11 "") (,(expt 2 20) "")))))
        (check (format nil "a seekable file reads at any offset~@[ (wrong: ~s)~]" bad) (null bad)))
      (check "a read before the start is invalid" (fails-with (failure (read-at f 3 -1)) :invalid)))))

;; TestIOFSForwardOnlyFileGoneFromItsName
(deftest test-iofs-forward-only-file-gone-from-its-name "iofs"
  (let* ((backing (make-fs 'forward-fs "f" (mf "0123456789")))
         (fs (make-fs-adapter backing)))
    (closing (f (open-for fs "/f" :read t))
      (check "read at 4" (equal (read-at f 2 4) "45"))
      (remhash "f" (files backing))
      (check "read on at 7" (equal (read-at f 2 7) "78"))
      (check "read back at 0 is not-exist" (fails-with (failure (read-at f 2 0)) :not-exist)))))

;; TestIOFSFileOpenForWriting
(deftest test-iofs-file-open-for-writing "iofs"
  (let* ((backing (make-fs 'mem-fs "f" (mf "hello" :mode #o644) "d/x" (mf "x")))
         (fs (make-fs-adapter backing)))
    (check "open of a missing file is not-exist" (fails-with (failure (open-for fs "/missing" :write t)) :not-exist))
    (check "open of a directory for writing is EPERM" (fails-with (failure (open-for fs "/d" :write t)) :eperm))
    (setf (refused backing) "f")
    (check "a truncating open the file system refuses is permission"
           (fails-with (failure (open-for fs "/f" :write t :truncate t)) :permission))
    (setf (refused backing) nil)
    (closing (a (open-for fs "/f" :read t :write t))
      (check "after a refused truncation the file reads hello" (equal (read-at a 5 0) "hello"))
      (closing (b (open-for fs "/f" :write t :truncate t))
        (check "after a truncating open the file is empty" (equal (content backing "f") ""))
        (check "another open of the truncated file reads nothing" (= (nth-value 1 (read-at a 5 0)) 0))))))

;; TestIOFSBoundsTheFilesItOpens
(deftest test-iofs-bounds-the-files-it-opens "iofs"
  (let ((backing (make-fs 'mem-fs "f" (mf "hello" :mode #o644))))
    (flet ((large (size &optional unreadable)
             (make-fs-adapter (make-instance 'large-fs :files (files backing) :large size :unreadable unreadable))))
      (check "open of a file over the bound is EFBIG"
             (fails-with (failure (open-for (large (1+ +max-buffered-bytes+)) "/f" :write t)) :efbig))
      ;; The file takes the whole bound; if the failed open kept it, the second would fail for the bound.
      (let ((fs (large +max-buffered-bytes+ "f")))
        (dotimes (i 2)
          (check (format nil "open ~d of an unreadable file is permission" (1+ i))
                 (fails-with (failure (open-for fs "/f" :write t)) :permission)))))))

;; TestIOFSCreate
(deftest test-iofs-create "iofs"
  (let* ((backing (make-fs 'mem-fs "f" (mf "x")))
         (fs (make-fs-adapter backing)))
    (closing (f (p9-create fs "/new" #o4600))
      (let ((e (gethash "new" (files backing))))
        (check "created empty, mode 600" (and e (zerop (length (mf-data e))) (= (mf-mode e) #o600)))))
    (check "create below a regular file is ENOTDIR" (fails-with (failure (p9-create fs "/f/new" #o600)) :enotdir))
    (setf (refused backing) "refused")
    (check "a create the file system refuses is permission"
           (fails-with (failure (p9-create fs "/refused" #o600)) :permission))
    (check "a refused create made no file" (not (nth-value 1 (content backing "refused"))))))

;; TestIOFSChanges
(deftest test-iofs-changes "iofs"
  (let* ((backing (make-fs 'mem-fs "f" (mf "data" :mode #o644)))
         (fs (make-fs-adapter backing)))
    (p9-mkdir fs "/d" #o1750)
    (let ((a (p9-stat fs "/d"))) (check "made directory" (and (eq (pa-type a) :dir) (= (pa-mode a) #o750))))
    (check "mkdir of an existing name is exist" (fails-with (failure (p9-mkdir fs "/d" #o750)) :exist))
    (p9-symlink fs "/l" "f")
    (check "the made link" (equal (p9-readlink fs "/l") "f"))
    (p9-link fs "/f" "/d/hard")
    (check "the hard link holds data" (equal (content backing "d/hard") "data"))
    (check "rename of a missing name is not-exist" (fails-with (failure (p9-rename fs "/missing" "/x")) :not-exist))
    (check "remove of a missing name is not-exist" (fails-with (failure (p9-remove fs "/missing" nil)) :not-exist))
    (check "unlink of a directory is EISDIR" (fails-with (failure (p9-remove fs "/d" nil)) :eisdir))
    (check "rmdir of a file is ENOTDIR" (fails-with (failure (p9-remove fs "/f" t)) :enotdir))
    (check "rmdir of a directory that is not empty is ENOTEMPTY" (fails-with (failure (p9-remove fs "/d" t)) :enotempty))
    (check "unlink of a link" (not (failure (p9-remove fs "/l" nil))))
    (check "the removed link is gone" (not (nth-value 1 (content backing "l"))))))

;; TestIOFSOpenFilesFollowARenamedDirectory
(deftest test-iofs-open-files-follow-a-renamed-directory "iofs"
  (let* ((backing (make-fs 'mem-fs "d" (mf nil :type :directory :mode #o755) "d/f" (mf "old" :mode #o644)))
         (fs (make-fs-adapter backing)))
    (closing (f (open-for fs "/d/f" :write t))
      (p9-rename fs "/d" "/e")
      (write-at f "new" 0)
      (check "the renamed file holds new" (equal (content backing "e/f") "new"))
      (check "a write does not make the old name again" (not (nth-value 1 (content backing "d/f")))))))

;; TestIOFSSetAttr
(deftest test-iofs-set-attr "iofs"
  (let* ((backing (make-fs 'mem-fs "f" (mf "0123456789" :mode #o644) "l" (mf "f" :type :symlink :mode #o777)
                           "d/x" (mf "x")))
         (fs (make-fs-adapter backing))
         (atime (unix 2001 1 1)) (mtime (unix 2002 2 2)))
    (p9-setattr fs "/f" (setattr :size 3 :mode #o600 :atime (ns atime) :mtime (ns mtime)))
    (let ((e (gethash "f" (files backing))))
      (check "after the change: 012, mode 600, the mtime"
             (and (equal (content backing "f") "012") (= (mf-mode e) #o600) (= (mf-mtime e) mtime))))
    ;; A change of the access time alone leaves the modification time.
    (p9-setattr fs "/f" (setattr :atime (ns atime)))
    (check "a change of the access time leaves the mtime" (= (mf-mtime (gethash "f" (files backing))) mtime))
    (check "a mode change of a link is accepted" (not (failure (p9-setattr fs "/l" (setattr :mode #o640)))))
    (check "the link's target keeps its mode" (= (mf-mode (gethash "f" (files backing))) #o600))
    (check "a size change of a link is EINVAL" (fails-with (failure (p9-setattr fs "/l" (setattr :size 3))) :einval))
    (check "a size change of a directory is EPERM" (fails-with (failure (p9-setattr fs "/d" (setattr :size 3))) :eperm))
    (check "a size over the bound is EFBIG"
           (fails-with (failure (p9-setattr fs "/f" (setattr :size (1+ +max-buffered-bytes+)))) :efbig))
    (check "a change of a missing file is not-exist"
           (fails-with (failure (p9-setattr fs "/missing" (setattr :mode #o600))) :not-exist))
    (setf (refused backing) "f")
    (check "a mode change the file system refuses is permission"
           (fails-with (failure (p9-setattr fs "/f" (setattr :mode #o640))) :permission))))

;; TestIOFSSetAttrWithoutMethods
(deftest test-iofs-set-attr-without-methods "iofs"
  (let* ((mtime (unix 2020 1 1))
         (backing (make-fs 'writable-fs "f" (mf "x" :mode #o644 :mtime mtime)))
         (fs (make-fs-adapter backing)))
    (check "a change of mode and mtime is accepted"
           (not (failure (p9-setattr fs "/f" (setattr :mode #o600 :mtime (ns (+ mtime 3600)))))))
    (let ((e (gethash "f" (files backing))))
      (check "and changes nothing" (and (= (mf-mode e) #o644) (= (mf-mtime e) mtime))))))

;; TestIOFSFileOpenForWritingKeepsItsContent
(deftest test-iofs-file-open-for-writing-keeps-its-content "iofs"
  (let* ((backing (make-fs 'mem-fs "f" (mf "" :mode #o644)))
         (fs (make-fs-adapter backing)))
    (closing (f (open-for fs "/f" :read t :write t))
      (write-at f "abcdef" 0)
      (pf-truncate f 2)
      (write-at f "z" 4)
      (check "a grown file is zero-filled over what a truncation cut off"
             (equal (content backing "f") (format nil "ab~c~cz" (code-char 0) (code-char 0))))
      (let ((a (pf-stat f)))
        (check "stat" (and (= (pa-size a) 5) (= (pa-mode a) #o644) (eq (pa-type a) :file))))
      (check "a read at the end reads nothing" (= (nth-value 1 (read-at f 8 5)) 0))
      (check "a read before the start reads nothing" (eql (nth-value 1 (ignore-errors (read-at f 8 -1))) 0))
      (check "a write before the start is EINVAL" (fails-with (failure (write-at f "x" -1)) :einval))
      (check "sync" (not (failure (pf-sync f))))
      (setf (refused backing) "f")
      (check "a write the file system refuses is permission" (fails-with (failure (write-at f "y" 0)) :permission))
      (setf (refused backing) nil)
      ;; Gone from the file system behind the server's back, the file cannot tell its attributes.
      (remhash "f" (files backing))
      (check "stat of a file gone from its file system is not-exist" (fails-with (failure (pf-stat f)) :not-exist)))))

;; TestIOFSForwardOnlyFileOutlivesAFailedClose
(deftest test-iofs-forward-only-file-outlives-a-failed-close "iofs"
  ;; A forward-only file read again from its start opens its name again: the old handle is done with, and the
  ;; reads go on through the new one whatever the old one's close says.
  (let* ((fs (make-fs-adapter (make-fs 'close-fails-once-fs "f" (mf "0123456789abcdef"))))
         (f (open-for fs "/f" :read t)))
    (loop for (off want) in '((8 "89ab") (0 "0123") (0 "0123") (12 "cdef"))
          do (check (format nil "read at ~d" off) (equal (handler-case (read-at f 4 off) (error (e) e)) want)))
    (check "the close of the handle in use" (not (failure (pf-close f))))))

;;; ---- Lisp-specific checks ----

;; Set-id and sticky bits the guest asks for never reach the host.
(deftest test-set-id-bits-never-reach-the-host "lisp"
  (with-test-dir (d root)
    (pf-close (p9-create d "/su" #o6755))
    (check "(Lisp) create drops set-id bits" (zerop (logand (host-perm (host-path root "su")) #o7000)))
    (p9-mkdir d "/sd" #o3777)
    (check "(Lisp) mkdir drops setgid and sticky" (zerop (logand (host-perm (host-path root "sd")) #o7000)))
    (write-host-file root "f" "x" #o644)
    (p9-setattr d "/f" (setattr :mode #o7755))
    (check "(Lisp) chmod drops set-id and sticky" (= (host-perm (host-path root "f")) #o755))
    (p9-setattr d "/sd" (setattr :mode #o3755))
    (check "(Lisp) chmod of a directory drops setgid and sticky" (= (host-perm (host-path root "sd")) #o755))))

;; A chmod or a change of times of a name that is (or becomes, while it is changed) a link to a file outside the
;; directory does not change that file.
(deftest test-changes-of-a-name-replaced-by-a-link "lisp"
  (let* ((outside (temp-dir)) (victim (host-path outside "victim")) (root (host-path outside "root"))
         (old (unix 2010 1 1)))
    (write-host-file outside "victim" "keep" #o644)
    (sb-posix:utimes victim old old)
    (sb-posix:mkdir root #o755)
    (let ((d (open-host-dir root)) (change (setattr :mode #o600 :atime (ns (unix 2001 1 1)) :mtime (ns (unix 2001 1 1)))))
      (unwind-protect
           (flet ((victim-kept ()
                    (let ((st (sb-posix:stat victim)))
                      (and (= (logand (sb-posix:stat-mode st) #o7777) #o644) (= (sb-posix:stat-mtime st) old)
                           (= (sb-posix:stat-atime st) old) (= (sb-posix:stat-size st) 4)))))
             (sb-posix:symlink victim (host-path root "name"))
             (ignore-errors (p9-setattr d "/name" change))
             (ignore-errors (p9-setattr d "/name" (setattr :size 0)))
             (check "(Lisp) a change of a link to an outside file leaves that file" (victim-kept))
             ;; The name flips between a regular file and a link to the outside file while it is changed.
             (let* ((stop nil)
                    (flipper (sb-thread:make-thread
                              (lambda ()
                                (loop until stop
                                      for i from 0
                                      do (ignore-errors
                                          (if (evenp i)
                                              (progn (sb-posix:symlink victim (host-path root "tmp"))
                                                     (sb-posix:rename (host-path root "tmp") (host-path root "name")))
                                              (progn (write-host-file root "tmp" "x" #o644)
                                                     (sb-posix:rename (host-path root "tmp") (host-path root "name")))))))
                              :name "flipper")))
               (unwind-protect
                    (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                      (loop repeat 20000 while (< (get-internal-real-time) deadline)
                            do (ignore-errors (p9-setattr d "/name" change))
                               (ignore-errors (p9-setattr d "/name" (setattr :size 0)))))
                 (setf stop t)
                 (sb-thread:join-thread flipper :default nil :timeout 10)))
             (check "(Lisp) changes racing a name's replacement by a link leave the outside file" (victim-kept)))
        (host-dir-close d)))))

;; One host-dir used from several threads at once.
(deftest test-host-dir-from-threads "lisp"
  (with-test-dir (d root)
    (let* ((errors nil) (lock (sb-thread:make-mutex))
           (threads
             (loop for i below 4
                   collect (let ((i i))
                             (sb-thread:make-thread
                              (lambda ()
                                (handler-case
                                    (dotimes (k 100)
                                      (let* ((name (format nil "/t~d-~d" i k)) (moved (format nil "~a-m" name))
                                             (text (format nil "thread ~d round ~d" i k)) (f (p9-create d name #o644)))
                                        (write-at f text 0)
                                        (unless (and (= (pa-size (pf-stat f)) (length text)) (string= (read-at f 64 0) text))
                                          (error "~a reads otherwise" name))
                                        (pf-close f)
                                        (p9-read-dir d "/")
                                        (p9-rename d name moved)
                                        (unless (eq (pa-type (p9-stat d moved)) :file) (error "~a is no file" moved))
                                        (p9-remove d moved nil)))
                                  (error (e) (sb-thread:with-mutex (lock) (push (princ-to-string e) errors)))))
                              :name "user")))))
      (dolist (th threads) (sb-thread:join-thread th :default nil :timeout 60))
      (check (format nil "(Lisp) four threads create, write, read, rename and remove at once~{~%  ~a~}" errors) (null errors))
      (check "(Lisp) and leave nothing behind" (null (p9-read-dir d "/"))))))

;; host-dir-close while an operation runs: the operation finishes whole, and every later one fails with EBADF.
(deftest test-host-dir-close-while-in-use "lisp"
  (let* ((root (temp-dir)) (n 2000))
    (dotimes (i n) (write-host-file root (format nil "f~d" i) "" #o644))
    (let* ((d (open-host-dir root)) (counts nil) (ended nil) (busy nil)
           (reader (sb-thread:make-thread
                    (lambda ()
                      (loop (handler-case (push (length (p9-read-dir d "/")) counts)
                              (error (e) (setf ended e) (return)))))
                    :name "reader")))
      (unwind-protect
           (let ((deadline (+ (get-internal-real-time) (* 20 internal-time-units-per-second))))
             (loop until (or counts (> (get-internal-real-time) deadline)))
             (loop until (or (plusp (host-dir-uses d)) (> (get-internal-real-time) deadline)))
             (setf busy (plusp (host-dir-uses d)))
             (host-dir-close d)
             (setf busy (and busy (plusp (host-dir-uses d))))
             (sb-thread:join-thread reader :default nil :timeout 30)
             (check "(Lisp) the directory was in use when it was closed" busy)
             (check (format nil "(Lisp) each listing under way when it closed finished whole (~d listings)" (length counts))
                    (and counts (every (lambda (c) (= c n)) counts)))
             (check "(Lisp) the operation after the close failed with EBADF" (fails-with ended :ebadf))
             (check "(Lisp) stat after the close is EBADF" (fails-with (failure (p9-stat d "/")) :ebadf))
             (check "(Lisp) create after the close is EBADF" (fails-with (failure (p9-create d "/new" #o644)) :ebadf))
             (check "(Lisp) nothing holds the directory any more" (zerop (host-dir-uses d))))
        (host-dir-close d)))))

;; A host name that is not UTF-8 (the guest could not name it) is left out of p9-read-dir.
(deftest test-host-name-not-utf8 "lisp"
  (with-test-dir (d root)
    (write-host-file root "ok" "x" #o644)
    (let* ((path (libc-path (host-path root "a") #xff #x62))
           (fd (sb-sys:with-pinned-objects (path)
                 (%openat +at-fdcwd+ (sb-sys:vector-sap path)
                          (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) #o644))))
      (if (minusp fd)
          (skip "(Lisp) a host name that is not UTF-8 is left out of p9-read-dir"
                (format nil "the host file system refuses such a name (errno ~d)" (sb-alien:get-errno)))
          (progn
            (%close fd)
            (check "(Lisp) a host name that is not UTF-8 is left out of p9-read-dir"
                   (equal (mapcar #'pd-name (p9-read-dir d "/")) '("ok")))
            ;; Lisp could not name it at the end either
            (sb-sys:with-pinned-objects (path) (%unlinkat +at-fdcwd+ (sb-sys:vector-sap path) 0)))))))

;;; ---- What the implementation review found ----

;; A file system whose methods also ask for the type of the name.
(defclass typed-fs () ((files :initform (make-hash-table :test 'equal) :reader typed-files)))
(defmethod fs-stat ((fs typed-fs) (name string))
  (if (string= name ".")
      (make-file-info :name "." :type :directory :mode #o755)
      (let ((v (gethash name (typed-files fs))))
        (if v (make-file-info :name name :size (length v)) (fs-error :enoent)))))
(defmethod fs-read-dir ((fs typed-fs) (name string)) nil)
(defmethod fs-open-file ((fs typed-fs) (name string))
  ;; The file system's own vector: the adapter must not write into it.
  (or (gethash name (typed-files fs)) (fs-error :enoent)))
(defmethod fs-write-file ((fs typed-fs) (name string) octets perm)
  (declare (ignore perm))
  (setf (gethash name (typed-files fs)) (copy-seq octets)))

(deftest test-adapter-methods-on-the-name-type "lisp"
  (let* ((fs (make-instance 'typed-fs))
         (shared (coerce #(1 2 3) 'octets)))
    (setf (gethash "f" (typed-files fs)) shared)
    (check "(Lisp) a method specialized on the name counts as the file system's"
           (and (fs-has fs #'fs-stat) (fs-has fs #'fs-write-file) (not (fs-has fs #'fs-mkdir))))
    (check "(Lisp) a mount of it is accepted" (not (failure (resolve-mounts (list (make-mount :path "/m" :fs fs))))))
    (let* ((a (make-fs-adapter fs)) (f (p9-open a "/f" nil t nil nil)))
      (pf-write-at f (coerce #(9) 'octets) 0 1 0)
      (pf-close f)
      (check "(Lisp) a write does not change the vector fs-open-file answered" (equalp shared #(1 2 3)))
      (check "(Lisp) the write reached the file system" (equalp (gethash "f" (typed-files fs)) #(9 2 3))))))

(deftest test-adapter-gives-memory-back "lisp"
  (let* ((fs (make-instance 'typed-fs)) (a (make-fs-adapter fs)))
    (setf (gethash "f" (typed-files fs)) (make-array 0 :element-type '(unsigned-byte 8)))
    (let ((f (p9-open a "/f" nil t nil nil)))
      (pf-truncate f (* 1024 1024))
      (pf-truncate f 0)
      (check "(Lisp) a file cut to nothing holds no memory" (< (length (fb-data (buffered-file-buffer f))) 1024))
      (pf-close f))))

(deftest test-host-dir-names-with-nul "lisp"
  (with-test-dir (d root)
    root
    (check "(Lisp) a name with NUL is invalid, not cut short"
           (fails-with (failure (fs-stat d (format nil "..~cx" (code-char 0)))) :einval))))

;; Names that turn into links out of the directory and back, all the while
(defun swap-names (a b)
  "Exchange what two paths name, at once."
  (with-c-names ((p a) (q b))
    (sb-alien:alien-funcall (sb-alien:extern-alien #+darwin "renameatx_np" #-darwin "renameat2"
                                                   (function sb-alien:int sb-alien:int sb-alien:system-area-pointer sb-alien:int sb-alien:system-area-pointer sb-alien:unsigned-int))
                            +at-fdcwd+ p +at-fdcwd+ q 2)))

(deftest test-host-dir-while-names-become-links-out "lisp"
  (let* ((top (temp-dir)) (in (host-path top "in")) (out (host-path top "out")) (secret (host-path top "out/f")) (rounds 0) (done 0) (swaps 0) (leaks 0) (stop nil))
    (dolist (d (list in (host-path top "in/d") out)) (sb-posix:mkdir d #o755))
    (write-host-file top "in/d/f" "inside" #o644) (write-host-file top "in/f" "inside" #o644) (write-host-file top "out/f" "the secret" #o640)
    (sb-posix:symlink out (host-path top "in/dl")) (sb-posix:symlink secret (host-path top "in/fl"))
    (flet ((outside ()
             (let ((s (sb-posix:stat secret)))
               (list (sb-posix:stat-mode s) (sb-posix:stat-size s) (sb-posix:stat-mtime s) (sb-posix:stat-nlink s) (length (directory (concatenate 'string out "/*")))))))
      (let* ((before (outside)) (d (open-host-dir in)) (end (+ (now-seconds) 2))
             (swapper (sb-thread:make-thread (lambda ()
                                               (loop until stop do (when (zerop (swap-names (host-path in "d") (host-path in "dl"))) (incf swaps))
                                                                   (swap-names (host-path in "f") (host-path in "fl")))))))
        (unwind-protect
             (macrolet ((try (&body body) `(handler-case (progn ,@body (incf done)) (errno () nil))))
               ;; Longer where the host is busy, or swaps slowly
               (loop while (or (< (now-seconds) end) (and (<= (min swaps done) 100) (< (now-seconds) (+ end 30))))
                     do (incf rounds)
                        (dolist (p '("/d/f" "/f"))
                          (try (closing (f (open-for d p :read t))
                                 (let* ((buf (make-array 16 :element-type '(unsigned-byte 8))) (n (pf-read-at f buf 0 16 0)))
                                   (when (find (char-code #\s) buf :end (min n 5)) (when (= (aref buf 0) (char-code #\t)) (incf leaks))) (when (= n 10) (incf leaks)))))
                          (try (closing (f (open-for d p :write t :truncate t)) (write-at f "inside" 0)))
                          (try (p9-setattr d p (setattr :mode #o666)))
                          (try (p9-setattr d p (setattr :mtime (unix 2001 1 1) :atime (unix 2001 1 1))))
                          (try (p9-setattr d p (setattr :size 3)))
                          (try (p9-link d p "/hard")) (try (p9-remove d "/hard" nil)))
                        (try (pf-close (p9-create d "/d/new" #o644))) (try (p9-rename d "/d/new" "/d/new2")) (try (p9-remove d "/d/new2" nil))))
          (setf stop t) (sb-thread:join-thread swapper) (host-dir-close d))
        (check (format nil "(Lisp) nothing outside is read or changed (~d rounds, ~d swaps, ~d operations done)" rounds swaps done)
               (and (equal before (outside)) (zerop leaks)))
        (check "(Lisp) the names were swapped, and operations done, all the while" (and (> swaps 100) (> done 100)))))))

(deftest test-host-root-directory "lisp"
  (let ((d (open-host-dir "/")))
    (unwind-protect
         (progn
           (check "(Lisp) the size of the file system of /" (plusp (pst-blocks (p9-statfs d))))
           #-darwin
           (check "(Lisp) a file of /proc does not open: it may be this process's memory"
                  (and (fails-with (failure (open-for d (format nil "/proc/~d/mem" (sb-posix:getpid)) :write t)) :eperm)
                       (fails-with (failure (open-for d "/proc/version" :read t)) :eperm))))
      (host-dir-close d))))

;;; ---- The end ----

(uiop:delete-directory-tree (pathname *base*) :validate (lambda (p) (search "/hostfs-test-" (namestring p))))
(format t "~&hostfs: ~d/~d passed~:[~*~;, ~d skipped~]~%" (- *checks* *fails*) *checks* (plusp *skips*) *skips*)
(finish-output)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
