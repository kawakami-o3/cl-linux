;;;; File systems the guest mounts (go-linux's internal/hostfs): host-dir, a directory of the host that the guest
;;;; cannot leave, and the fs-* protocol, through which any Lisp object can be a file system.
(in-package :cl-linux)

;;; ---- The host's system calls (macOS, and Linux on arm64 with glibc) ----
;;;
;;; SBCL's sb-posix has no *at calls, so libc is called directly. Struct layouts and flag values are macOS's (64-bit
;;; inodes) and Linux's on arm64, both checked against the C headers. Linux lays struct stat out in another way on other
;;; processors, and open-host-dir refuses those: a misread type could be a way out of the directory.

(defconstant +o-cloexec+ #+darwin #x1000000 #-darwin #x80000)
(defconstant +at-fdcwd+ #+darwin -2 #-darwin -100)
(defconstant +at-symlink-nofollow+ #+darwin #x20 #-darwin #x100)
(defconstant +at-removedir+ #+darwin #x80 #-darwin #x200)
(defconstant +utime-omit+ #+darwin -2 #-darwin #x3ffffffe)
(defconstant +stat-size+ #+darwin 144 #-darwin 128)
(defconstant +statfs-size+ #+darwin 2168 #-darwin 120)
(sb-alien:define-alien-type mode-t #+darwin sb-alien:unsigned-short #-darwin sb-alien:unsigned-int)
(defconstant +s-ifmt+ #o170000)
(defconstant +s-ifdir+ #o040000)
(defconstant +s-ifreg+ #o100000)
(defconstant +s-iflnk+ #o120000)

(defmacro def-libc (lisp c ret &rest args)
  "A Lisp function calling the libc function c. Arguments after &optional are passed as a variadic call's."
  (let ((names (loop for a in args unless (eq a '&optional) collect (first a))))
    `(defun ,lisp ,names
       (sb-alien:alien-funcall
        (sb-alien:extern-alien ,c (function ,ret ,@(mapcar (lambda (a) (if (eq a '&optional) a (second a))) args)))
        ,@names))))

(def-libc %openat "openat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer) (flags sb-alien:int)
  &optional (mode sb-alien:unsigned-int))
(def-libc %fstatat "fstatat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer)
  (buf sb-alien:system-area-pointer) (flags sb-alien:int))
(def-libc %fstat "fstat" sb-alien:int (fd sb-alien:int) (buf sb-alien:system-area-pointer))
(def-libc %mkdirat "mkdirat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer) (mode mode-t))
(def-libc %symlinkat "symlinkat" sb-alien:int (target sb-alien:system-area-pointer) (dirfd sb-alien:int)
  (path sb-alien:system-area-pointer))
(def-libc %readlinkat "readlinkat" sb-alien:long (dirfd sb-alien:int) (path sb-alien:system-area-pointer)
  (buf sb-alien:system-area-pointer) (size sb-alien:unsigned-long))
(def-libc %unlinkat "unlinkat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer) (flags sb-alien:int))
(def-libc %renameat "renameat" sb-alien:int (fromfd sb-alien:int) (from sb-alien:system-area-pointer)
  (tofd sb-alien:int) (to sb-alien:system-area-pointer))
(def-libc %linkat "linkat" sb-alien:int (fromfd sb-alien:int) (from sb-alien:system-area-pointer)
  (tofd sb-alien:int) (to sb-alien:system-area-pointer) (flags sb-alien:int))
(def-libc %fchmodat "fchmodat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer)
  (mode mode-t) (flags sb-alien:int))
(def-libc %utimensat "utimensat" sb-alien:int (dirfd sb-alien:int) (path sb-alien:system-area-pointer)
  (times sb-alien:system-area-pointer) (flags sb-alien:int))
(def-libc %statfs "statfs" sb-alien:int (path sb-alien:system-area-pointer) (buf sb-alien:system-area-pointer))
#-darwin (def-libc %fstatfs "fstatfs" sb-alien:int (fd sb-alien:int) (buf sb-alien:system-area-pointer))
(def-libc %pread "pread" sb-alien:long (fd sb-alien:int) (buf sb-alien:system-area-pointer) (n sb-alien:unsigned-long)
  (offset sb-alien:long))
(def-libc %pwrite "pwrite" sb-alien:long (fd sb-alien:int) (buf sb-alien:system-area-pointer) (n sb-alien:unsigned-long)
  (offset sb-alien:long))
(def-libc %ftruncate "ftruncate" sb-alien:int (fd sb-alien:int) (size sb-alien:long))
(def-libc %fsync "fsync" sb-alien:int (fd sb-alien:int))
(def-libc %close "close" sb-alien:int (fd sb-alien:int))
(def-libc %fdopendir "fdopendir" sb-alien:system-area-pointer (fd sb-alien:int))
(def-libc %readdir "readdir" sb-alien:system-area-pointer (dir sb-alien:system-area-pointer))
(def-libc %closedir "closedir" sb-alien:int (dir sb-alien:system-area-pointer))
(def-libc %errno-location #+darwin "__error" #-darwin "__errno_location" sb-alien:system-area-pointer)

(defparameter *host-errnos*
  (loop for name in '(:eperm :enoent :eio :ebadf :eacces :ebusy :eexist :exdev :enotdir :eisdir :einval :enfile
                      :emfile :efbig :enospc :erofs :emlink :enametoolong :enotempty :eloop :edquot)
        collect (cons (symbol-value (find-symbol (symbol-name name) :sb-posix)) name))
  "The host's error numbers that go-linux maps to Linux's by meaning (its hostErrnos); any other is EIO.")

(defun host-fail (host-errno)
  (p9-fail (or (cdr (assoc host-errno *host-errnos*)) :eio)))

(defmacro sys (form)
  "Run a system call: its result, retried on EINTR; a negative result fails with the host's errno as Linux's."
  (let ((r (gensym)) (e (gensym)))
    `(loop (let ((,r ,form))
             (if (minusp ,r)
                 (let ((,e (sb-alien:get-errno)))
                   (unless (= ,e sb-posix:eintr) (host-fail ,e)))
                 (return ,r))))))

(defun c-name (string)
  "string as a NUL-terminated UTF-8 byte vector for libc (not the default c-string encoding)."
  (sb-ext:string-to-octets string :external-format :utf-8 :null-terminate t))

(defmacro with-c-names (bindings &body body)
  "Bind each var to a pointer to its string as a C name, valid in body."
  (let ((vecs (loop repeat (length bindings) collect (gensym))))
    `(let ,(loop for v in vecs for (nil s) in bindings collect `(,v (c-name ,s)))
       (sb-sys:with-pinned-objects ,vecs
         (let ,(loop for v in vecs for (var) in bindings collect `(,var (sb-sys:vector-sap ,v)))
           ,@body)))))

(defmacro with-buffer ((sap size) &body body)
  "A zeroed foreign buffer of size bytes for the extent of body."
  (let ((v (gensym)))
    `(let ((,v (make-array ,size :element-type '(unsigned-byte 8) :initial-element 0)))
       (sb-sys:with-pinned-objects (,v)
         (let ((,sap (sb-sys:vector-sap ,v))) ,@body)))))

(defun stat-mode (sap)
  "st_mode of a struct stat: the type and the permissions."
  #+darwin (sb-sys:sap-ref-16 sap 4) #-darwin (sb-sys:sap-ref-32 sap 16))

(defun stat-attr (sap)
  "A p9-attr of a struct stat: the permission bits only, no size for a directory, a FIFO, socket or device as a
   regular file (it cannot be opened), atime and ctime left to default to mtime (go-linux's attrOf)."
  (let* ((mode (stat-mode sap)) (mtime #+darwin 48 #-darwin 88)
         (type (case (logand mode +s-ifmt+) (#.+s-ifdir+ :dir) (#.+s-iflnk+ :symlink) (t :file))))
    (make-p9-attr :type type :mode (logand mode #o777)
                  :size (if (eq type :dir) 0 (max 0 (sb-sys:signed-sap-ref-64 sap #+darwin 96 #-darwin 48)))
                  :nlink #+darwin (sb-sys:sap-ref-16 sap 6) #-darwin (sb-sys:sap-ref-32 sap 20)
                  :mtime (+ (* (sb-sys:signed-sap-ref-64 sap mtime) 1000000000) (sb-sys:signed-sap-ref-64 sap (+ mtime 8)))
                  :ino (sb-sys:sap-ref-64 sap 8) :dev #+darwin (sb-sys:sap-ref-32 sap 0) #-darwin (sb-sys:sap-ref-64 sap 0))))

(defun close-fd (fd) (%close fd))

;;; ---- host-dir ----

(defstruct (host-dir (:constructor %make-host-dir (fd path)))
  "A directory of the host for a mount. Whatever the guest does in the mount stays inside the directory: no path
   leads out of it, not through .. and not through a symbolic link, whoever made the link. A link the guest reads
   is resolved by the guest, inside its own tree."
  fd path
  (lock (sb-thread:make-mutex :name "host-dir"))
  (uses 0) (closed nil))

(defmethod print-object ((d host-dir) s)
  (print-unreadable-object (d s :type t) (format s "~a~:[~; closed~]" (host-dir-path d) (host-dir-closed d))))

(defun open-host-dir (path)
  "Open a directory of the host for a mount. Close it (host-dir-close) after the machines that mount it."
  #-(or darwin (and linux arm64)) (lerror "linux: host directories are supported on macOS, and on Linux on arm64, only")
  (let* ((name (handler-case (sb-ext:native-namestring (truename (uiop:ensure-directory-pathname path)))
                 (file-error () (p9-fail :enoent))
                 (sb-int:c-string-decoding-error () (lerror "linux: the path of ~a is not UTF-8" path))))
         (trimmed (string-right-trim "/" name))
         (fd (sys (with-c-names ((p name))
                    (%openat +at-fdcwd+ p (logior sb-posix:o-rdonly sb-posix:o-directory +o-cloexec+) 0)))))
    (%make-host-dir fd (if (string= trimmed "") "/" trimmed))))

(defun host-dir-close (d)
  "Release the directory. Operations of its mounts fail with EBADF afterwards; one under way finishes first."
  (sb-thread:with-mutex ((host-dir-lock d))
    (unless (host-dir-closed d)
      (setf (host-dir-closed d) t)
      (when (zerop (host-dir-uses d)) (close-fd (host-dir-fd d)))))
  nil)

(defmacro with-root ((fd d) &body body)
  "Run body with the directory's descriptor, which is not closed (and so not reused) until body is done."
  (let ((dir (gensym)))
    `(let ((,dir ,d))
       (sb-thread:with-mutex ((host-dir-lock ,dir))
         (when (host-dir-closed ,dir) (p9-fail :ebadf))
         (incf (host-dir-uses ,dir)))
       (unwind-protect (let ((,fd (host-dir-fd ,dir))) ,@body)
         (sb-thread:with-mutex ((host-dir-lock ,dir))
           (when (and (zerop (decf (host-dir-uses ,dir))) (host-dir-closed ,dir))
             (close-fd (host-dir-fd ,dir))))))))

(defun path-parts (path)
  "The names of a server path (\"/\" has none), or EINVAL for one that is not clean: every part a plain name."
  (unless (and (plusp (length path)) (char= (char path 0) #\/)) (p9-fail :einval))
  (if (string= path "/")
      nil
      (loop with start = 1 for slash = (position #\/ path :start start)
            for part = (subseq path start slash)
            do (when (or (string= part "") (string= part ".") (string= part "..") (find (code-char 0) part)) (p9-fail :einval))
            collect part
            while slash do (setf start (1+ slash)))))

(defun open-dir-at (fd name)
  "Open the directory name of fd, never through a symbolic link."
  (with-c-names ((p name))
    (sys (%openat fd p (logior sb-posix:o-rdonly sb-posix:o-directory sb-posix:o-nofollow +o-cloexec+) 0))))

(defun call-at (root path fn)
  "Call fn with the descriptor of path's directory and path's last name (\".\" for the root): each directory on
   the way is opened from root, never through a symbolic link."
  (let ((parts (path-parts path)))
    (if (null parts)
        (funcall fn root ".")
        (let ((fd root) (owned nil))
          (unwind-protect
               (progn
                 (dolist (name (butlast parts))
                   (let ((next (open-dir-at fd name)))
                     (when owned (close-fd fd))
                     (setf fd next owned t)))
                 (funcall fn fd (car (last parts))))
            (when owned (close-fd fd)))))))

(defmacro at ((dirfd name) d path &body body)
  "Run body with dirfd and name for path of the host-dir d."
  (let ((root (gensym)))
    `(with-root (,root ,d)
       (call-at ,root ,path (lambda (,dirfd ,name) ,@body)))))

(defun lstat-at (fd name)
  "The p9-attr of name in fd, a link as the link."
  (with-buffer (buf +stat-size+)
    (with-c-names ((p name)) (sys (%fstatat fd p buf +at-symlink-nofollow+)))
    (stat-attr buf)))

(defun fd-attr (fd)
  (with-buffer (buf +stat-size+)
    (sys (%fstat fd buf))
    (stat-attr buf)))

(defun dir-entries (fd)
  "The entries of the directory fd (which this takes over and closes): names that are UTF-8, with their
   attributes; one that went away while it was read is left out."
  (let ((dir (%fdopendir fd)))
    (when (zerop (sb-sys:sap-int dir))
      (let ((e (sb-alien:get-errno))) (close-fd fd) (host-fail e)))
    (unwind-protect
         (loop for ent = (progn (setf (sb-sys:sap-ref-32 (%errno-location) 0) 0)
                                   (%readdir dir))
               until (zerop (sb-sys:sap-int ent))
               for octets = (let* ((start #+darwin 21 #-darwin 19) ; d_name
                                   (len #+darwin (sb-sys:sap-ref-16 ent 18) #-darwin (loop for n from 0 when (zerop (sb-sys:sap-ref-8 ent (+ start n))) return n))
                                   (v (make-array len :element-type '(unsigned-byte 8))))
                              (dotimes (i len v) (setf (aref v i) (sb-sys:sap-ref-8 ent (+ start i)))))
               for name = (handler-case (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement nil))
                            (error () nil))
               for attr = (and name (string/= name ".") (string/= name "..")
                               (handler-case (lstat-at fd name) (errno () nil)))
               when attr collect (make-p9-dirent :name name :type (pa-type attr) :ino (pa-ino attr) :dev (pa-dev attr))
               finally (let ((e (sb-alien:get-errno))) (unless (zerop e) (host-fail e))))
      (%closedir dir))))

(defstruct (host-file (:constructor make-host-file (fd)))
  "An open host file: positional reads and writes on one descriptor, which survives a rename or removal of the name.
   fd is nil once the file is closed: the number may belong to another file by then."
  fd)

(defun hf-fd (f)
  (or (host-file-fd f) (p9-fail :ebadf)))

(defun refuse-procfs (fd)
  "EPERM for a file of Linux's /proc: as regular a file as any, but /proc/PID/mem is the memory of a process, this one's too."
  #+darwin (declare (ignore fd))
  #-darwin (with-buffer (buf +statfs-size+)
             (sys (%fstatfs fd buf))
             (when (= (sb-sys:sap-ref-64 buf 0) #x9fa0) (p9-fail :eperm))))

(defun open-file-at (fd name flags perm)
  "Open the regular file name of fd: never through a link at the end, never blocking on a FIFO; anything but a
   regular file is refused (EISDIR for a directory, EPERM otherwise), and so is one of /proc. O_TRUNC applies once the file is known."
  (let ((file (with-c-names ((p name))
                (sys (%openat fd p (logior (logand flags (lognot sb-posix:o-trunc)) sb-posix:o-nofollow
                                           sb-posix:o-nonblock sb-posix:o-noctty +o-cloexec+)
                              (logand perm #o777))))))
    (handler-case
        (progn
          (with-buffer (buf +stat-size+)
            (sys (%fstat file buf))
            (let ((type (logand (stat-mode buf) +s-ifmt+)))
              (unless (= type +s-ifreg+) (p9-fail (if (= type +s-ifdir+) :eisdir :eperm)))))
          (refuse-procfs file)
          (when (/= 0 (logand flags sb-posix:o-trunc)) (sys (%ftruncate file 0)))
          (make-host-file file))
      (error (e) (close-fd file) (error e)))))

(defmethod p9-stat ((d host-dir) path) (at (fd name) d path (lstat-at fd name)))

(defmethod p9-read-dir ((d host-dir) path)
  (at (fd name) d path
    (sort (dir-entries (open-dir-at fd name)) #'string< :key #'pd-name)))

(defmethod p9-open ((d host-dir) path read write truncate append)
  (declare (ignore append))           ; the guest's business: its kernel places each write at the end
  (let ((flags (logior (cond ((and read write) sb-posix:o-rdwr) (write sb-posix:o-wronly) (t sb-posix:o-rdonly))
                       (if truncate sb-posix:o-trunc 0))))
    (at (fd name) d path (open-file-at fd name flags 0))))

(defmethod p9-create ((d host-dir) path perm)
  (at (fd name) d path
    (open-file-at fd name (logior sb-posix:o-rdwr sb-posix:o-creat sb-posix:o-excl) perm)))

(defmethod p9-mkdir ((d host-dir) path perm)
  (at (fd name) d path (with-c-names ((p name)) (sys (%mkdirat fd p (logand perm #o777)))))
  nil)

(defmethod p9-symlink ((d host-dir) path target)
  (at (fd name) d path (with-c-names ((p name) (tg target)) (sys (%symlinkat tg fd p))))
  nil)

(defmethod p9-readlink ((d host-dir) path)
  (at (fd name) d path
    (with-buffer (buf 4096)
      (let ((n (with-c-names ((p name)) (sys (%readlinkat fd p buf 4096)))))
        (let ((octets (make-array n :element-type '(unsigned-byte 8))))
          (dotimes (i n) (setf (aref octets i) (sb-sys:sap-ref-8 buf i)))
          (handler-case (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement nil))
            (error () (p9-fail :eilseq))))))))

(defun removal-errno (is-dir want-dir)
  "Why a removal that asks for a directory (or for anything else) cannot remove what is there, or nil."
  (cond ((and want-dir (not is-dir)) :enotdir)
        ((and (not want-dir) is-dir) :eisdir)))

(defmethod p9-remove ((d host-dir) path dir)
  (at (fd name) d path
    (let ((e (removal-errno (eq (pa-type (lstat-at fd name)) :dir) dir)))
      (when e (p9-fail e)))
    ;; What is removed is what the guest asked for, whatever is there by now.
    (with-c-names ((p name)) (sys (%unlinkat fd p (if dir +at-removedir+ 0)))))
  nil)

(defmethod p9-rename ((d host-dir) from to)
  (at (from-fd from-name) d from
    (at (to-fd to-name) d to
      (with-c-names ((f from-name) (tn to-name)) (sys (%renameat from-fd f to-fd tn)))))
  nil)

(defmethod p9-link ((d host-dir) target path)
  (at (from-fd from-name) d target
    (at (to-fd to-name) d path
      (with-c-names ((f from-name) (tn to-name)) (sys (%linkat from-fd f to-fd tn 0)))))
  nil)

(defun set-times-at (fd name atime mtime)
  "Set the times of name in fd (Unix nanoseconds; nil leaves one as it is), a link as the link."
  (with-buffer (ts 32)
    (flet ((put (at ns)
             (if ns
                 (multiple-value-bind (sec nsec) (floor ns 1000000000)
                   (setf (sb-sys:signed-sap-ref-64 ts at) sec (sb-sys:signed-sap-ref-64 ts (+ at 8)) nsec))
                 (setf (sb-sys:signed-sap-ref-64 ts at) 0 (sb-sys:signed-sap-ref-64 ts (+ at 8)) +utime-omit+))))
      (put 0 atime)
      (put 16 mtime))
    (with-c-names ((p name)) (sys (%utimensat fd p ts +at-symlink-nofollow+)))))

(defmethod p9-setattr ((d host-dir) path change)
  (at (fd name) d path
    (let ((a (lstat-at fd name))
          (mode (ps-mode change)))
      (flet ((chmod () (with-c-names ((p name)) (sys (%fchmodat fd p (logand mode #o777) +at-symlink-nofollow+)))))
        (if (eq (pa-type a) :symlink)
            ;; A link has no mode of its own on Linux, and its target is not this request's to change.
            (when (ps-size change) (p9-fail :einval))
            ;; A mode that grants owner write goes before the truncate, so that making a read-only file writable
            ;; and resizing it in one request succeeds; one that takes write away goes after, so that the open
            ;; for writing still succeeds.
            (let ((before (and mode (/= 0 (logand mode #o200)) (or (null (ps-size change)) (not (eq (pa-type a) :dir))))))
              (when before (chmod))
              (when (ps-size change)
                (let ((file (open-file-at fd name sb-posix:o-wronly 0)))
                  (unwind-protect (sys (%ftruncate (host-file-fd file) (ps-size change)))
                    (close-fd (host-file-fd file)))))
              (when (and mode (not before)) (chmod))
              (when (or (ps-atime change) (ps-mtime change))
                (set-times-at fd name (ps-atime change) (ps-mtime change))))))))
  nil)

(defmethod p9-statfs ((d host-dir))
  (with-root (fd d)
    (declare (ignore fd))
    (with-buffer (buf +statfs-size+)
      (with-c-names ((p (host-dir-path d))) (sys (%statfs p buf)))
      ;; Both have these in this order: f_bsize, f_blocks, f_bfree, f_bavail, f_files and f_ffree
      (flet ((field (n) (sb-sys:sap-ref-64 buf (+ #+darwin 0 #-darwin 8 (* 8 n)))))
        ;; Linux counts blocks in f_frsize, which some file systems have smaller than f_bsize; 0 if they do not say
        (make-p9-statfs :block-size (let ((fragment #+darwin 0 #-darwin (sb-sys:sap-ref-64 buf 72)))
                                      (ldb (byte 32 0) (if (zerop fragment) (field 0) fragment)))
                        :blocks (field 1) :blocks-free (field 2) :blocks-available (field 3)
                        :files (field 4) :files-free (field 5))))))

(defmethod pf-read-at ((f host-file) buf start end offset)
  "Read until end or the end of the file."
  (let ((n 0))
    (sb-sys:with-pinned-objects (buf)
      (loop while (< (+ start n) end)
            do (let ((k (sys (%pread (hf-fd f) (sb-sys:sap+ (sb-sys:vector-sap buf) (+ start n))
                                     (- end start n) (+ offset n)))))
                 (when (zerop k) (return))
                 (incf n k))))
    n))

(defmethod pf-write-at ((f host-file) buf start end offset)
  (let ((n 0))
    (sb-sys:with-pinned-objects (buf)
      (loop while (< (+ start n) end)
            do (incf n (sys (%pwrite (hf-fd f) (sb-sys:sap+ (sb-sys:vector-sap buf) (+ start n))
                                     (- end start n) (+ offset n))))))
    n))

(defmethod pf-stat ((f host-file)) (fd-attr (hf-fd f)))
(defmethod pf-truncate ((f host-file) size) (sys (%ftruncate (hf-fd f) size)) nil)
(defmethod pf-sync ((f host-file)) (sys (%fsync (hf-fd f))) nil)
(defmethod pf-close ((f host-file))
  (let ((fd (hf-fd f)))
    (setf (host-file-fd f) nil)
    ;; Not retried on EINTR: the descriptor is released anyway, and its number may be another thread's by now.
    (when (minusp (%close fd)) (host-fail (sb-alien:get-errno))))
  nil)

;;; ---- The fs-* protocol: any Lisp object as a file system (go-linux's io/fs.FS and its write methods) ----
;;;
;;; Names are io/fs names: slash-separated, without a leading slash, from the root ("." is the root). A method
;;; fails with (fs-error :enoent) and the like; any other error reaches the guest as EIO. fs-stat, fs-read-dir and
;;; fs-open-file are needed; the others are optional, and without them the guest's change fails with a read-only
;;; file system error, except that a change of mode or times is accepted without effect.

(defstruct (file-info (:constructor make-file-info (&key name (type :file) (mode #o644) (size 0) (mtime 0) (ino 0))))
  "What fs-stat and fs-read-dir answer. type is :file, :directory or :symlink; mode holds the permission bits;
   mtime is a Unix time in seconds (an integer or a ratio); ino identifies the file (0 has one made up): a
   guest-fs's has the number of the guest's file system in it too."
  name type mode size mtime ino)

(defun fs-error (key)
  "Fail an fs-* method with a Linux error: :enoent, :eexist, :eacces, :einval, :enotdir, :eisdir, :enotempty..."
  (p9-fail key))

(defgeneric fs-stat (fs name) (:documentation "The file-info of name, a symbolic link as the link."))
(defgeneric fs-read-dir (fs name) (:documentation "The file-infos (with names) of the directory name."))
(defgeneric fs-open-file (fs name)
  (:documentation "The content of the regular file name: an octet vector, or a binary input stream (which is
   closed when the guest is done with it; one whose file-position can be set is read at any offset)."))
(defgeneric fs-read-link (fs name) (:documentation "The target of the symbolic link name."))
(defgeneric fs-write-file (fs name octets perm)
  (:documentation "Replace the content of the regular file name (making it with permission bits perm if it is
   not there). The octets are the caller's: copy them to keep them."))
(defgeneric fs-mkdir (fs name perm))
(defgeneric fs-remove (fs name) (:documentation "Remove name (a directory only if it is empty)."))
(defgeneric fs-rename (fs old new) (:documentation "Rename old to new, replacing new."))
(defgeneric fs-symlink (fs target name) (:documentation "Make name a symbolic link to target."))
(defgeneric fs-link (fs old new) (:documentation "Make new another name of the regular file old."))
(defgeneric fs-chmod (fs name mode))
(defgeneric fs-chtimes (fs name atime mtime)
  (:documentation "Set the access and modification times (Unix seconds); nil leaves one as it is."))

(defmethod fs-read-link (fs name) (declare (ignore fs name)) (fs-error :einval))
(defmethod fs-write-file (fs name octets perm) (declare (ignore fs name octets perm)) (fs-error :erofs))
(defmethod fs-mkdir (fs name perm) (declare (ignore fs name perm)) (fs-error :erofs))
(defmethod fs-remove (fs name) (declare (ignore fs name)) (fs-error :erofs))
(defmethod fs-rename (fs old new) (declare (ignore fs old new)) (fs-error :erofs))
(defmethod fs-symlink (fs target name) (declare (ignore fs target name)) (fs-error :eopnotsupp))
(defmethod fs-link (fs old new) (declare (ignore fs old new)) (fs-error :eperm))
(defmethod fs-chmod (fs name mode) (declare (ignore fs name mode)) nil)
(defmethod fs-chtimes (fs name atime mtime) (declare (ignore fs name atime mtime)) nil)

(defun fs-has (fs gf)
  "Whether fs has its own method of the generic function gf: one whose first specializer is not t and fits fs (the
   other arguments, whatever a method asks of them, are not known yet)."
  (some (lambda (m)
          (let ((s (first (sb-mop:method-specializers m))))
            (typecase s
              (sb-mop:eql-specializer (eql (sb-mop:eql-specializer-object s) fs))
              (class (and (not (eq s (find-class t))) (typep fs s))))))
        (sb-mop:generic-function-methods gf)))

(defun fs-name (path)
  "The io/fs name of a server path."
  (if (string= path "/") "." (subseq path 1)))

(defun ns-of (seconds) (round (* (or seconds 0) 1000000000)))

(defun info-attr (info)
  "The p9-attr of a file-info: the permission bits only, no size for a directory."
  (let ((type (ecase (file-info-type info) (:file :file) (:directory :dir) (:symlink :symlink))))
    (make-p9-attr :type type :mode (logand (or (file-info-mode info) 0) #o777)
                  :size (if (eq type :dir) 0 (max 0 (or (file-info-size info) 0)))
                  :mtime (ns-of (file-info-mtime info)) :ino (or (file-info-ino info) 0))))

(defconstant +max-buffered-bytes+ (* 256 1024 1024)
  "The content of the files the guest has open for writing in one fs-* file system, together: each is held in the
   host's memory while it is open. A write beyond it fails with EFBIG.")

(defstruct (fs-adapter (:constructor make-fs-adapter (fs)))
  "An fs-* file system as the server uses it (go-linux's FromIOFS). A file open for writing is held in memory and
   written out whole (fs-write-file) at each of the guest's writes: every write reaches the file system before
   the guest's write returns, at the cost of the file's size each time."
  fs
  (lock (sb-thread:make-mutex :name "fs-adapter"))
  (buffers (make-hash-table :test 'equal))
  (buffered 0))

(defstruct (fs-buffer (:conc-name fb-))
  "The content of a file open for writing, shared by every open of that name. name is nil once the name was
   removed or replaced: the content then lives only while it is open."
  name
  (data (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  (length 0) perm (refs 0))

(defun fa-reserve (a n)
  "Take n bytes of the buffered content's bound (lock held)."
  (when (> n (- +max-buffered-bytes+ (fs-adapter-buffered a))) (p9-fail :efbig))
  (incf (fs-adapter-buffered a) n))

(defun fa-release (a b)
  "Forget a buffer nothing has open (lock held)."
  (when (<= (fb-refs b) 0)
    (decf (fs-adapter-buffered a) (fb-length b))
    (setf (fb-data b) (make-array 0 :element-type '(unsigned-byte 8)) (fb-length b) 0)
    (when (and (fb-name b) (eq (gethash (fb-name b) (fs-adapter-buffers a)) b))
      (remhash (fb-name b) (fs-adapter-buffers a)))))

(defun fa-detach (a name)
  "Cut the buffer of a name that was removed or replaced from that name (lock held)."
  (let ((b (gethash name (fs-adapter-buffers a))))
    (when b (remhash name (fs-adapter-buffers a)) (setf (fb-name b) nil))))

(defun fa-store (a b)
  "Write the buffer out to its name (lock held)."
  (when (fb-name b)
    (fs-write-file (fs-adapter-fs a) (fb-name b) (subseq (fb-data b) 0 (fb-length b)) (fb-perm b))))

(defun fa-resize (a b size)
  "Make the buffer size bytes long, zero-filled where it grows (lock held)."
  (fa-reserve a (- size (fb-length b)))
  (let ((data (fb-data b)) (old (fb-length b)))
    (cond ((< size (floor (length data) 4))
           ;; Give the memory back: the bound on buffered content is meant to bound the host's memory.
           (let ((new (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
             (replace new data :end2 (min old size))
             (setf (fb-data b) new)))
          ((<= size (length data))
           (when (> size old) (fill data 0 :start old :end size)))
          (t (let ((new (make-array (+ size (floor size 4)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (replace new data :end2 old)
               (setf (fb-data b) new))))
    (setf (fb-length b) size)))

(defun octets-of (source)
  "The whole content fs-open-file answered (a stream is read to its end and closed)."
  (if (streamp source)
      (unwind-protect
           (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                 (chunk (make-array 65536 :element-type '(unsigned-byte 8))))
             (loop for n = (read-sequence chunk source)
                   while (plusp n)
                   do (loop for i below n do (vector-push-extend (aref chunk i) out)))
             (coerce out 'octets))
        (close source))
      ;; A copy even when it is already an octet vector: writes go into it, and the vector is the file system's.
      (let ((v (make-array (length source) :element-type '(unsigned-byte 8))))
        (replace v source))))

(defstruct (buffered-file (:constructor make-buffered-file (adapter buffer)))
  "One open of a file open for writing."
  adapter buffer)

(defstruct (read-file (:constructor make-read-file (fs name source attr)))
  "A file open for reading only. Reads at an offset use the best the content has: a vector, a stream whose position
   can be set, else reading forward (and opening the file again to go back)."
  fs name source attr (pos 0) (lock (sb-thread:make-mutex :name "read-file")))

(defmethod p9-stat ((a fs-adapter) path) (info-attr (fs-stat (fs-adapter-fs a) (fs-name path))))

(defmethod p9-read-dir ((a fs-adapter) path)
  ;; A name the guest could not use (not UTF-8, not one path element, too long) is left out.
  (sort (loop for info in (fs-read-dir (fs-adapter-fs a) (fs-name path))
              for name = (file-info-name info)
              for attr = (info-attr info)
              when (and (stringp name) (utf8-p name) (not (name-errno name)))
                collect (make-p9-dirent :name (file-info-name info) :type (pa-type attr) :ino (pa-ino attr)))
        #'string< :key #'pd-name))

(defmethod p9-open ((a fs-adapter) path read write truncate append)
  (declare (ignore read append))
  (let ((fs (fs-adapter-fs a)) (name (fs-name path)))
    (unless write
      (let ((attr (info-attr (fs-stat fs name))))
        (return-from p9-open (make-read-file fs name (fs-open-file fs name) attr))))
    (unless (fs-has fs #'fs-write-file) (p9-fail :erofs))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (let ((b (gethash name (fs-adapter-buffers a))))
        (unless b
          (let ((info (fs-stat fs name)))
            (unless (eq (file-info-type info) :file) (p9-fail :eperm))
            (setf b (make-fs-buffer :name name :perm (logand (or (file-info-mode info) 0) #o777)))
            (unless truncate
              (fa-reserve a (max 0 (or (file-info-size info) 0)))
              (let ((data (handler-case (octets-of (fs-open-file fs name))
                            (error (e) (decf (fs-adapter-buffered a) (max 0 (or (file-info-size info) 0))) (error e)))))
                (incf (fs-adapter-buffered a) (- (length data) (max 0 (or (file-info-size info) 0))))
                (setf (fb-data b) data (fb-length b) (length data))))
            (setf (gethash name (fs-adapter-buffers a)) b)))
        (when truncate
          (decf (fs-adapter-buffered a) (fb-length b))
          (setf (fb-length b) 0 (fb-data b) (make-array 0 :element-type '(unsigned-byte 8)))
          (handler-case (fs-write-file fs name (make-array 0 :element-type '(unsigned-byte 8)) (fb-perm b))
            (error (e) (fa-release a b) (error e))))
        (incf (fb-refs b))
        (make-buffered-file a b)))))

(defmethod p9-create ((a fs-adapter) path perm)
  (let ((fs (fs-adapter-fs a)) (name (fs-name path)) (mode (logand perm #o777)))
    (unless (fs-has fs #'fs-write-file) (p9-fail :erofs))
    (when (handler-case (progn (fs-stat fs name) t)
            (error (e) (if (= (errno-of e) (errno-value :enoent)) nil (error e))))
      (p9-fail :eexist))
    (fs-write-file fs name (make-array 0 :element-type '(unsigned-byte 8)) mode)
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (let ((b (make-fs-buffer :name name :perm mode :refs 1)))
        (setf (gethash name (fs-adapter-buffers a)) b)
        (make-buffered-file a b)))))

(defmethod p9-mkdir ((a fs-adapter) path perm)
  (let ((fs (fs-adapter-fs a)))
    (unless (fs-has fs #'fs-mkdir) (p9-fail :erofs))
    (fs-mkdir fs (fs-name path) (logand perm #o777))
    nil))

(defmethod p9-symlink ((a fs-adapter) path target)
  (let ((fs (fs-adapter-fs a)))
    (unless (fs-has fs #'fs-symlink) (p9-fail :eopnotsupp))
    (fs-symlink fs target (fs-name path))
    nil))

(defmethod p9-readlink ((a fs-adapter) path)
  (let ((target (fs-read-link (fs-adapter-fs a) (fs-name path))))
    (unless (utf8-p target) (p9-fail :eilseq))
    target))

(defun utf8-p (s)
  "Whether s can be sent as UTF-8: no surrogate code point, the only characters UTF-8 cannot carry. (Checked by
   hand: SBCL's compiled string-to-octets encodes a surrogate instead of failing.)"
  (and (stringp s) (notany (lambda (c) (<= #xd800 (char-code c) #xdfff)) s)))

(defmethod p9-remove ((a fs-adapter) path dir)
  (let ((fs (fs-adapter-fs a)) (name (fs-name path)))
    (unless (fs-has fs #'fs-remove) (p9-fail :erofs))
    (let ((e (removal-errno (eq (file-info-type (fs-stat fs name)) :directory) dir)))
      (when e (p9-fail e)))
    (fs-remove fs name)
    (sb-thread:with-mutex ((fs-adapter-lock a)) (fa-detach a name))
    nil))

(defmethod p9-rename ((a fs-adapter) from to)
  (let ((fs (fs-adapter-fs a)) (old (fs-name from)) (new (fs-name to)))
    (unless (fs-has fs #'fs-rename) (p9-fail :erofs))
    (fs-rename fs old new)
    ;; The open files below the old name follow it; one at the new name was replaced.
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (fa-detach a new)
      (let ((moved nil))
        (maphash (lambda (name b)
                   (when (or (string= name old)
                             (and (> (length name) (length old)) (string= old name :end2 (length old))
                                  (char= (char name (length old)) #\/)))
                     (push (cons name b) moved)))
                 (fs-adapter-buffers a))
        (loop for (name . b) in moved
              do (remhash name (fs-adapter-buffers a))
                 (setf (fb-name b) (concatenate 'string new (subseq name (length old))))
                 (setf (gethash (fb-name b) (fs-adapter-buffers a)) b))))
    nil))

(defmethod p9-link ((a fs-adapter) target path)
  (let ((fs (fs-adapter-fs a)))
    (unless (fs-has fs #'fs-link) (p9-fail :eperm))
    (fs-link fs (fs-name target) (fs-name path))
    nil))

(defmethod p9-setattr ((a fs-adapter) path change)
  (let* ((fs (fs-adapter-fs a)) (name (fs-name path)) (info (fs-stat fs name)))
    (if (eq (file-info-type info) :symlink)
        (when (ps-size change) (p9-fail :einval))
        (progn
          (when (ps-size change)
            (let ((f (p9-open a path nil t nil nil)))
              (unwind-protect (pf-truncate f (ps-size change)) (pf-close f))))
          (when (and (ps-mode change) (fs-has fs #'fs-chmod))
            (fs-chmod fs name (logand (ps-mode change) #o777)))
          (when (and (or (ps-atime change) (ps-mtime change)) (fs-has fs #'fs-chtimes))
            (flet ((seconds (ns) (and ns (/ ns 1000000000))))
              (fs-chtimes fs name (seconds (ps-atime change)) (seconds (ps-mtime change)))))))
    nil))

(defmethod p9-statfs ((a fs-adapter)) (make-p9-statfs))

(defmethod pf-read-at ((f buffered-file) buf start end offset)
  (let ((a (buffered-file-adapter f)) (b (buffered-file-buffer f)))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (if (or (minusp offset) (>= offset (fb-length b)))
          0
          (let ((n (min (- end start) (- (fb-length b) offset))))
            (replace buf (fb-data b) :start1 start :end1 (+ start n) :start2 offset)
            n)))))

(defmethod pf-write-at ((f buffered-file) buf start end offset)
  (when (minusp offset) (p9-fail :einval))
  (let ((a (buffered-file-adapter f)) (b (buffered-file-buffer f)) (n (- end start)))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (when (> (+ offset n) (fb-length b)) (fa-resize a b (+ offset n)))
      (replace (fb-data b) buf :start1 offset :start2 start :end2 end)
      (fa-store a b)
      n)))

(defmethod pf-truncate ((f buffered-file) size)
  (let ((a (buffered-file-adapter f)) (b (buffered-file-buffer f)))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (when (> size +max-buffered-bytes+) (p9-fail :efbig))
      (fa-resize a b size)
      (fa-store a b))
    nil))

(defmethod pf-stat ((f buffered-file))
  (let ((a (buffered-file-adapter f)) (b (buffered-file-buffer f)))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (let ((attr (if (fb-name b)
                      (info-attr (fs-stat (fs-adapter-fs a) (fb-name b)))
                      (make-p9-attr :type :file :mode (fb-perm b) :mtime (unix-now-ns)))))
        (setf (pa-size attr) (fb-length b))
        attr))))

(defmethod pf-sync ((f buffered-file)) nil)

(defmethod pf-close ((f buffered-file))
  (let ((a (buffered-file-adapter f)) (b (buffered-file-buffer f)))
    (sb-thread:with-mutex ((fs-adapter-lock a))
      (decf (fb-refs b))
      (fa-release a b))
    nil))

(defmethod pf-read-at ((f read-file) buf start end offset)
  (when (minusp offset) (p9-fail :einval))
  (sb-thread:with-mutex ((read-file-lock f))
    (let ((source (read-file-source f)))
      (cond ((not (streamp source))
             (if (>= offset (length source))
                 0
                 (let ((n (min (- end start) (- (length source) offset))))
                   (replace buf source :start1 start :end1 (+ start n) :start2 offset)
                   n)))
            ((handler-case (file-position source offset) (error () nil))
             (- (read-sequence buf source :start start :end end) start))
            (t
             ;; A stream that only reads forward: go back by opening the file again.
             (when (< offset (read-file-pos f))
               (let ((new (fs-open-file (read-file-fs f) (read-file-name f))))
                 (ignore-errors (close source))
                 (setf source new (read-file-source f) new (read-file-pos f) 0)))
             (let ((skip (make-array 65536 :element-type '(unsigned-byte 8))))
               (loop while (< (read-file-pos f) offset)
                     do (let ((n (- (read-sequence skip source :end (min 65536 (- offset (read-file-pos f)))) 0)))
                          (when (zerop n) (return-from pf-read-at 0))
                          (incf (read-file-pos f) n))))
             (let ((n (- (read-sequence buf source :start start :end end) start)))
               (incf (read-file-pos f) n)
               n))))))

(defmethod pf-write-at ((f read-file) buf start end offset)
  (declare (ignore buf start end offset))
  (p9-fail :ebadf))
(defmethod pf-truncate ((f read-file) size) (declare (ignore size)) (p9-fail :ebadf))
(defmethod pf-sync ((f read-file)) nil)
(defmethod pf-stat ((f read-file)) (read-file-attr f))
(defmethod pf-close ((f read-file))
  (sb-thread:with-mutex ((read-file-lock f))
    (when (streamp (read-file-source f)) (close (read-file-source f))))
  nil)

;;; ---- host-dir as an fs-* file system (go-linux's HostDir is an io/fs.FS) ----
;;; Links are links here: fs-stat does not follow one, and fs-open-file of one fails with ELOOP.

(defun io-name-path (name)
  "The server path of an io/fs name, or EINVAL for a name that is not one (as io/fs's ValidPath)."
  (cond ((string= name ".") "/")
        ((or (string= name "") (char= (char name 0) #\/) (char= (char name (1- (length name))) #\/))
         (fs-error :einval))
        (t (let ((path (concatenate 'string "/" name)))
             (path-parts path)           ; refuses . and .. and empty parts
             path))))

(defun attr-info (name attr)
  (make-file-info :name name :type (ecase (pa-type attr) (:file :file) (:dir :directory) (:symlink :symlink))
                  :mode (pa-mode attr) :size (pa-size attr) :mtime (/ (pa-mtime attr) 1000000000) :ino (pa-ino attr)))

(defun base-name (name)
  (if (string= name ".") "." (subseq name (1+ (or (position #\/ name :from-end t) -1)))))

(defmethod fs-stat ((d host-dir) name) (attr-info (base-name name) (p9-stat d (io-name-path name))))

(defmethod fs-read-dir ((d host-dir) name)
  (let ((path (io-name-path name)))
    (loop for e in (p9-read-dir d path)
          for attr = (handler-case (p9-stat d (p9-join path (pd-name e))) (errno () nil))
          when attr collect (attr-info (pd-name e) attr))))

(defmethod fs-open-file ((d host-dir) name)
  (let ((f (p9-open d (io-name-path name) t nil nil nil)))
    (handler-bind ((serious-condition (lambda (e) (declare (ignore e)) (ignore-errors (pf-close f)))))
      (sb-sys:make-fd-stream (host-file-fd f) :input t :element-type '(unsigned-byte 8) :auto-close t
                                              :name (format nil "~a/~a" (host-dir-path d) name)))))

(defmethod fs-read-link ((d host-dir) name) (p9-readlink d (io-name-path name)))

(defgeneric p9-fs-of (fs)
  (:documentation "The server's file system for a mount's fs: a host-dir or a guest-fs as it is, anything else through an fs-adapter.")
  (:method (fs) (make-fs-adapter fs))
  (:method ((d host-dir)) d))

;;; ---- Mounts (go-linux's mount.go) ----

(defstruct (mount (:constructor make-mount (&key path fs read-only)))
  "A file system the guest sees at path. fs is a host-dir (open-host-dir), another machine's files (machine-fs,
   guest-fs-sub) or any object with fs-* methods.
   read-only refuses every change, whatever fs can do.

   The guest sees every file as owned by its default user (uid and gid 1000), and its chown is accepted without
   effect: host and guest ids mean different users. The guest reuses names and attributes it has looked up for up
   to a second, so a change made on the host shows in the guest within a second; each write of the guest reaches
   the host before it returns."
  path fs read-only)

(defparameter *mount-helper* "/usr/bin/kwbox"
  "The guest's tool box: kwbox 9p NAME PATH [ro] connects to the host's file server and mounts the export NAME.")

(defun clean-path (p)
  "p (absolute) without empty, . and .. parts, as Go's path.Clean."
  (let ((parts nil) (start 1))
    (loop for slash = (position #\/ p :start start)
          for part = (subseq p start slash)
          do (cond ((or (string= part "") (string= part ".")))
                   ((string= part "..") (pop parts))
                   (t (push part parts)))
             (if slash (setf start (1+ slash)) (return)))
    (format nil "/~{~a~^/~}" (reverse parts))))

(defun guest-mount-path (p)
  "The clean form of a mount's guest path, or why it cannot be one. The guest's mount helper takes the path as an
   argument and passes names on in a comma-separated option string."
  (unless (and (stringp p) (plusp (length p)) (char= (char p 0) #\/) (not (find #\, p)) (not (find (code-char 0) p)))
    (lerror "linux: mount path ~s: not an absolute guest path" p))
  (let ((clean (clean-path p)))
    (when (string= clean "/") (lerror "linux: a mount cannot replace the guest's root"))
    clean))

(defun resolve-mounts (mounts)
  "Check the mounts before anything boots: a list of (path p9-fs read-only)."
  (let ((out nil))
    (dolist (m mounts (nreverse out))
      (let ((clean (guest-mount-path (mount-path m))) (fs (mount-fs m)))
        (when (find clean out :key #'first :test #'string=)
          (lerror "linux: mount path ~s: mounted twice" clean))
        (cond ((null fs) (lerror "linux: mount ~s: no file system" clean))
              ((not (or (host-dir-p fs) (fs-has fs #'fs-stat)))
               (lerror "linux: mount ~s: ~s is no file system (a host-dir, or an object with fs-* methods)" clean fs)))
        (push (list clean (p9-fs-of fs) (mount-read-only m)) out)))))

(defparameter +detach-all+
  "bin=/run/kw-lower/bin
while :; do
	at=
	while read -r source path type rest; do
		case $source,$type in kw9p:*,9p) at=$path;; esac
	done < /proc/mounts
	[ -n \"$at\" ] || exit 0
	at=$(printf '%bx' \"$at\")
	$bin/umount -l \"${at%x}\" || exit 1
done"
  "Takes away all file systems of the host, the last first, with what the guest has mounted over them. They are found in the kernel's list
   and not by the paths they were given: links on the way there may lie in another of them, which does not answer any more, or have been
   changed. With the tools of the kernel's own file system by their full names: looked for in PATH, the search ends with an error at a
   saved mount that is there.")

(defparameter +detach+
  "while /run/kw-lower/bin/umount -l \"$1\" 2>/dev/null; do :; done"
  "Takes away all that is mounted at $1: over a mount of the guest's own there, m's could not be made. (If nothing is, or it
   cannot be, that is no failure.)")

(defun detach-mounts (m paths mounts deadline)
  "Detach what was mounted at paths in the machine that m was restored from: its files are served no more. What the guest itself has
   mounted there since goes too where mounts, m's own, have one."
  (when paths
    (prepare-guest m "detach the saved mounts" (list "/run/kw-lower/bin/sh" "-c" +detach-all+) :deadline deadline :may-fail t))
  (dolist (path (reverse paths))
    (when (find path mounts :key #'first :test #'string=)
      (prepare-guest m (format nil "detach what is at ~a" path) (detach-command m path) :deadline deadline :may-fail t))))

(defun mount-all (m mounts &optional (deadline (deadline-from +prepare-timeout+)))
  "Mount the machine's file systems in the booting guest: serve them on the 9p port and run the guest's mount helper
   for each, as root."
  (setf (machine-mounts m) (mapcar #'first mounts)) ; for a snapshot
  (when mounts
    (let ((server (make-p9-server)))
      (check-live m)
      (handler-case (vsock-listen (ks-vsock (machine-state m)) +p9-port+ (lambda (c) (p9-serve server (vsock-p9-conn c))))
        (vsock-error () (check-live m) (lerror "linux: the guest's vsock is closed")))
      (loop for (path fs read-only) in mounts
            do (let ((export (p9-server-add server fs :read-only read-only)))
                 (prepare-guest m (format nil "mount ~a" path)
                                (mount-command m (ex-name export) path read-only)
                                :deadline deadline))))))
