;;;; A 9P2000.L file server: it answers the guest kernel's 9p client from a file system the host defines
;;;; (go-linux's internal/p9). A mount in the guest is one connection to the server, attached to one export.
;;;;
;;;; The guest's mount helper (kwbox 9p) connects to vsock port 564 and mounts with trans=fd, cache=readahead,
;;;; access=client and an msize of 128 KiB.
(in-package :cl-linux)

(defconstant +p9-port+ 564 "The server's vsock port: the one the guest's mount helper connects to")

(defconstant +p9-max-message+ (* 128 1024)
  "The msize the server offers: the largest message, header included. The guest's mount helper asks for the same.")
(defconstant +p9-min-message+ 4096)
(defconstant +p9-header-size+ 7)
(defparameter *p9-version* "9P2000.L")

(defconstant +p9-max-fids+ 65536 "The paths a guest holds on one mount; one more is ENFILE")
(defconstant +p9-max-open-files+ 1024
  "The files a guest has open on one mount (each may be a descriptor of the host); one more is ENFILE")

(defconstant +p9-default-owner+ 1000
  "The uid and gid every file shows: the distribution images' user, so that the guest's default user may write
   where the permission bits let the owner. Host and guest ids mean different users, so the host's are not shown
   and the guest's chown is accepted and ignored.")

;;; Message types of 9P2000.L. A reply is the request's type plus one.
(defconstant +rlerror+ 7)
(defconstant +tstatfs+ 8)
(defconstant +tlopen+ 12)
(defconstant +tlcreate+ 14)
(defconstant +tsymlink+ 16)
(defconstant +tmknod+ 18)
(defconstant +trename+ 20)
(defconstant +treadlink+ 22)
(defconstant +tgetattr+ 24)
(defconstant +tsetattr+ 26)
(defconstant +txattrwalk+ 30)
(defconstant +txattrcreate+ 32)
(defconstant +treaddir+ 40)
(defconstant +tfsync+ 50)
(defconstant +tlock+ 52)
(defconstant +tgetlock+ 54)
(defconstant +tlink+ 70)
(defconstant +tmkdir+ 72)
(defconstant +trenameat+ 74)
(defconstant +tunlinkat+ 76)
(defconstant +tversion+ 100)
(defconstant +tauth+ 102)
(defconstant +tattach+ 104)
(defconstant +tflush+ 108)
(defconstant +twalk+ 110)
(defconstant +tread+ 116)
(defconstant +twrite+ 118)
(defconstant +tclunk+ 120)
(defconstant +tremove+ 122)

(defconstant +qid-dir+ #x80)
(defconstant +qid-symlink+ #x02)
(defconstant +qid-file+ 0)
(defconstant +mode-dir+ #o040000)
(defconstant +mode-regular+ #o100000)
(defconstant +mode-symlink+ #o120000)
(defconstant +dirent-dir+ 4)
(defconstant +dirent-regular+ 8)
(defconstant +dirent-symlink+ 10)
(defconstant +unlink-remove-dir+ #x200)
(defconstant +open-access-mask+ 3)
(defconstant +open-write-only+ 1)
(defconstant +open-exclusive+ #o200)
(defconstant +open-truncate+ #o1000)
(defconstant +open-append+ #o2000)
(defconstant +getattr-basic+ #x7ff)
(defconstant +p9-fs-magic+ #x01021997)
(defconstant +setattr-mode+ 1)
(defconstant +setattr-size+ 8)
(defconstant +setattr-atime+ 16)
(defconstant +setattr-mtime+ 32)
(defconstant +setattr-atime-set+ 128)
(defconstant +setattr-mtime-set+ 256)
(defconstant +lock-unlocked+ 2)

;;; ---- The file system's side (go-linux's p9.FS and p9.File) ----
;;;
;;; Every path is absolute and clean: "/" is the root, no "." or ".." parts. A method never follows a symbolic
;;; link at the end of its path: the guest resolves links itself, inside its own tree. A failure is an errno
;;; condition (p9-fail) or has one as its cause, answered to the guest as its number (errno-of); any other error
;;; is answered as EIO. A file system that cannot change answers EROFS from the changing methods.

(defstruct (p9-attr (:conc-name pa-))
  "A file's attributes. Times are Unix times in nanoseconds; atime and ctime default to mtime when nil. A zero
   ino has the server derive one from the path."
  (type :file :type (member :file :dir :symlink))
  (mode 0 :type (unsigned-byte 32))
  (size 0 :type (unsigned-byte 64))
  (nlink 0 :type (unsigned-byte 64))
  (atime nil) (mtime 0 :type integer) (ctime nil)
  (ino 0 :type (unsigned-byte 64)) (dev 0 :type (unsigned-byte 64)))

(defstruct (p9-dirent (:conc-name pd-))
  (name "" :type string)
  (type :file :type (member :file :dir :symlink))
  (ino 0 :type (unsigned-byte 64)) (dev 0 :type (unsigned-byte 64)))

(defstruct (p9-setattr (:conc-name ps-))
  "A change of a file's attributes: only the fields that are not nil change. Times in Unix nanoseconds."
  (mode nil) (size nil) (atime nil) (mtime nil))

(defstruct (p9-statfs (:conc-name pst-))
  "A file system's space. Zero fields are unknown."
  (block-size 0) (blocks 0) (blocks-free 0) (blocks-available 0) (files 0) (files-free 0))

(defgeneric p9-stat (fs path) (:documentation "The p9-attr of path (a link as the link)."))
(defgeneric p9-read-dir (fs path) (:documentation "The p9-dirents of the directory at path, without . and .."))
(defgeneric p9-open (fs path read write truncate append)
  (:documentation "Open the regular file at path. truncate cuts it to no bytes first."))
(defgeneric p9-create (fs path perm)
  (:documentation "Make a regular file, EEXIST if the name exists, and return it open for reading and writing."))
(defgeneric p9-mkdir (fs path perm))
(defgeneric p9-symlink (fs path target))
(defgeneric p9-readlink (fs path))
(defgeneric p9-remove (fs path dir)
  (:documentation "Remove a directory (dir true; ENOTEMPTY unless empty) or anything else."))
(defgeneric p9-rename (fs from to) (:documentation "Rename from to to, replacing to if it exists."))
(defgeneric p9-link (fs target path) (:documentation "Make path another name of the regular file at target."))
(defgeneric p9-setattr (fs path change)
  (:documentation "Change the attributes of path. The size of a file the guest has open is set through
   pf-truncate instead."))
(defgeneric p9-statfs (fs))

;;; An open regular file. It keeps working after its path was renamed or removed.
(defgeneric pf-read-at (file buf start end offset)
  (:documentation "Read into buf[start,end) from offset; the number of bytes read, fewer at the end of the file."))
(defgeneric pf-write-at (file buf start end offset)
  (:documentation "Write buf[start,end) at offset; the number of bytes written."))
(defgeneric pf-stat (file))
(defgeneric pf-truncate (file size))
(defgeneric pf-sync (file))
(defgeneric pf-close (file))

(defun p9-fail (key)
  "Fail with a Linux error: a key (:enoent etc.) or a number."
  (error (make-errno key)))

(defun errno-of (c)
  "The Linux error number a failure of a file system is answered with: its errno, or that of its first cause
   that is one, else EIO."
  (loop while c
        do (when (typep c 'errno) (return (errno-number c)))
           (setf c (and (typep c 'linux-error) (linux-error-cause c)))
        finally (return (errno-value :eio))))

;;; ---- The connection ----

(defstruct (p9-conn (:constructor make-p9-conn (read write reset)))
  "A guest connection as the server uses it. read (buf start end) returns the bytes read, 0 at the end; write
   (buf start end) sends them; reset ends the connection at once."
  read write reset)

(defun vsock-p9-conn (c)
  (make-p9-conn (lambda (buf start end) (vsock-read c buf :start start :end end))
                (lambda (buf start end) (vsock-write c buf :start start :end end))
                (lambda () (vsock-reset c))))

(defun p9-read-full (conn buf start end)
  "Read buf[start,end) whole. False if the connection ended first."
  (loop while (< start end)
        do (let ((n (funcall (p9-conn-read conn) buf start end)))
             (when (zerop n) (return-from p9-read-full nil))
             (incf start n)))
  t)

;;; ---- Server and exports ----

(defstruct (p9-server (:constructor make-p9-server ()))
  (lock (sb-thread:make-mutex :name "9p server"))
  (exports (make-hash-table :test 'equal))
  (next 1))

(defstruct (p9-export (:conc-name ex-))
  "One file system the server offers. The first connection that attaches to it owns it; any other is refused, so
   an export is one mount. conn stays set after the connection ended, so the export is never attached again."
  server name fs read-only conn)

(defun p9-server-add (server fs &key read-only)
  "Offer fs under a name the server makes up (fs1, fs2, ...). A read-only export answers every change with EROFS."
  (sb-thread:with-mutex ((p9-server-lock server))
    (let ((e (make-p9-export :server server :name (format nil "fs~d" (p9-server-next server))
                             :fs fs :read-only read-only)))
      (incf (p9-server-next server))
      (setf (gethash (ex-name e) (p9-server-exports server)) e))))

(defun p9-export-remove (e)
  "Stop offering the export and reset its connection."
  (let (conn)
    (sb-thread:with-mutex ((p9-server-lock (ex-server e)))
      (remhash (ex-name e) (p9-server-exports (ex-server e)))
      (setf conn (ex-conn e)))
    (when conn (funcall (p9-conn-reset conn)))))

(defun p9-attach-export (server name conn)
  "Bind the export named name to conn: the export, or an errno key."
  (sb-thread:with-mutex ((p9-server-lock server))
    (let ((e (gethash name (p9-server-exports server))))
      (cond ((null e) :enoent)
            ((ex-conn e) :ebusy)
            (t (setf (ex-conn e) conn) e)))))

;;; ---- Encoding ----

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct (p9-writer (:conc-name w-) (:constructor make-p9-writer ()))
  (buf (make-array +p9-min-message+ :element-type '(unsigned-byte 8)) :type octets)
  (at 0 :type fixnum))

(declaim (inline w-room))
(defun w-room (w n)
  "Make room for n more bytes."
  (let ((need (+ (w-at w) n)))
    (when (> need (length (w-buf w)))
      (let ((new (make-array (max need (* 2 (length (w-buf w)))) :element-type '(unsigned-byte 8))))
        (replace new (w-buf w) :end2 (w-at w))
        (setf (w-buf w) new)))))

(defun w-reset (w) (setf (w-at w) +p9-header-size+))

(defun w-uint (w n v)
  (w-room w n)
  (let ((buf (w-buf w)) (at (w-at w)))
    (dotimes (i n) (setf (aref buf (+ at i)) (ldb (byte 8 (* 8 i)) v)))
    (setf (w-at w) (+ at n))))

(defun w-u8 (w v) (w-uint w 1 v))
(defun w-u16 (w v) (w-uint w 2 v))
(defun w-u32 (w v) (w-uint w 4 v))
(defun w-u64 (w v) (w-uint w 8 v))

(defun w-str (w s)
  (let ((octets (if (stringp s) (sb-ext:string-to-octets s :external-format :utf-8) s)))
    (w-u16 w (length octets))
    (w-room w (length octets))
    (replace (w-buf w) octets :start1 (w-at w))
    (incf (w-at w) (length octets))))

(defun w-qid (w typ version path) (w-u8 w typ) (w-u32 w version) (w-u64 w path))

(defun w-time (w ns)
  (multiple-value-bind (sec nsec) (floor ns 1000000000)
    (w-u64 w (ldb (byte 64 0) sec))
    (w-u64 w nsec)))

(defun w-finish (w typ tag)
  "Fill in the header of the reply."
  (let ((buf (w-buf w)) (size (w-at w)))
    (dotimes (i 4) (setf (aref buf i) (ldb (byte 8 (* 8 i)) size)))
    (setf (aref buf 4) typ
          (aref buf 5) (ldb (byte 8 0) tag)
          (aref buf 6) (ldb (byte 8 8) tag))))

(defstruct (p9-reader (:conc-name r-))
  "Decodes a request. A field beyond the message sets err (an errno key), and every later field reads as zero."
  (buf nil :type (or null octets)) (at 0 :type fixnum) (end 0 :type fixnum) (err nil))

(defun r-take (r n)
  "The start of the next n bytes, or nil (and err set) if the message has fewer."
  (cond ((r-err r) nil)
        ((or (minusp n) (> (+ (r-at r) n) (r-end r))) (setf (r-err r) :eproto) nil)
        (t (prog1 (r-at r) (incf (r-at r) n)))))

(defun r-uint (r n)
  (let ((at (r-take r n)))
    (if at
        (let ((buf (r-buf r)) (v 0))
          (dotimes (i n v) (setf v (logior v (ash (aref buf (+ at i)) (* 8 i))))))
        0)))

(defun r-u8 (r) (r-uint r 1))
(defun r-u16 (r) (r-uint r 2))
(defun r-u32 (r) (r-uint r 4))
(defun r-u64 (r) (r-uint r 8))

(defun r-octets (r)
  "A string's bytes, as a fresh vector."
  (let* ((n (r-u16 r)) (at (r-take r n)))
    (if at (subseq (r-buf r) at (+ at n)) (make-array 0 :element-type '(unsigned-byte 8)))))

(defun r-str (r)
  "A string where bytes that are not UTF-8 do no harm (user and attach names): read as Latin-1."
  (map 'string #'code-char (r-octets r)))

(defun r-text (r)
  "A link target or a name: it must be UTF-8 (EILSEQ otherwise)."
  (let ((octets (r-octets r)))
    (or (handler-case (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement nil))
          (error () nil))
        (progn (unless (r-err r) (setf (r-err r) :eilseq)) ""))))

(defun utf8-length (s) (length (sb-ext:string-to-octets s :external-format :utf-8)))

(defun name-errno (s)
  "Why s cannot name an entry of a directory, or nil."
  (cond ((or (string= s "") (string= s ".") (string= s "..") (find #\/ s) (find (code-char 0) s)) :einval)
        ((> (utf8-length s) 255) :enametoolong)))

(defun r-name (r)
  "One file name: UTF-8, so that two names cannot alias, and a single path element."
  (let ((s (r-text r)))
    (unless (r-err r)
      (let ((e (name-errno s))) (when e (setf (r-err r) e))))
    s))

;;; ---- Paths and identities ----

(defun p9-join (dir name) (if (string= dir "/") (concatenate 'string "/" name) (concatenate 'string dir "/" name)))

(defun p9-parent (path)
  (let ((i (position #\/ path :from-end t)))
    (if (or (null i) (<= i 0)) "/" (subseq path 0 i))))

(defun p9-under (path prefix)
  "Whether path is prefix or inside it."
  (or (string= prefix "/") (string= path prefix)
      (and (> (length path) (length prefix)) (string= prefix path :end2 (length prefix))
           (char= (char path (length prefix)) #\/))))

(defun p9-inode (path ino dev)
  "A file's qid path: the file system's (dev, ino), else a hash of the path with the top bit set (FNV-1a)."
  (if (/= ino 0)
      (ldb (byte 64 0) (logxor (ash dev 40) ino))
      (let ((h #xcbf29ce484222325))
        (loop for b across (sb-ext:string-to-octets path :external-format :utf-8)
              do (setf h (ldb (byte 64 0) (* (logxor h b) #x100000001b3))))
        (logior h (ash 1 63)))))

(defun qid-type (type) (ecase type (:dir +qid-dir+) (:symlink +qid-symlink+) (:file +qid-file+)))

(defun w-qid-of (w path a)
  "A file's qid. Its version changes when the content does (the guest drops its cached pages then): it is made
   of the modification time and the size, and never 0, which would mean the guest must not cache the file."
  (let ((version (logxor (ldb (byte 32 0) (floor (pa-mtime a) 1000))
                         (ldb (byte 32 0) (* (ldb (byte 32 0) (pa-size a)) #x9e3779b1)))))
    (w-qid w (qid-type (pa-type a)) (if (zerop version) 1 version) (p9-inode path (pa-ino a) (pa-dev a)))))

;;; ---- A session ----

(defstruct (p9-fid (:conc-name fid-))
  "The guest's handle on a path. file is the open file of a fid opened as a regular file; dir is the listing taken
   when the directory was read from its start, . and .. included."
  path (type :file) file dir)

(defstruct (p9-session (:conc-name ss-))
  server conn (msize +p9-max-message+) export
  (fids (make-hash-table))
  (open 0 :type fixnum))

(defun ss-close-file (c f)
  "Close the open file of f, if it has one. The file's close error is signaled after the fid is cleared."
  (let ((file (fid-file f)))
    (when file
      (setf (fid-file f) nil)
      (decf (ss-open c))
      (pf-close file))))

(defun ss-close-files (c)
  "Close the session's open files as it ends: no client is left to tell a file's failure to close."
  (loop for n being the hash-keys of (ss-fids c) using (hash-value f)
        do (ignore-errors (ss-close-file c f)))
  (clrhash (ss-fids c)))

(defun ss-set-file (c f file)
  (ignore-errors (ss-close-file c f))
  (setf (fid-file f) file)
  (incf (ss-open c)))

(defun ss-new-fid (c n path type)
  "Bind n to a path, in place of the fid it names now (whose open file is closed)."
  (let ((old (gethash n (ss-fids c))))
    (cond (old (ignore-errors (ss-close-file c old)))
          ((>= (hash-table-count (ss-fids c)) +p9-max-fids+) (p9-fail :enfile)))
    (setf (gethash n (ss-fids c)) (make-p9-fid :path path :type type))))

(defun ss-fid (c n) (or (gethash n (ss-fids c)) (p9-fail :ebadf)))

(defun ss-dir-fid (c n)
  "A fid that must be a directory: names are made below it."
  (let ((f (ss-fid c n)))
    (unless (eq (fid-type f) :dir) (p9-fail :enotdir))
    f))

(defun changes-p (typ)
  "Whether a request of this type changes the file system. An open is decided by its flags, and Tremove apart."
  (member typ (list +tlcreate+ +tsymlink+ +tmknod+ +trename+ +tsetattr+ +txattrcreate+ +tlink+ +tmkdir+
                    +trenameat+ +tunlinkat+ +twrite+)))

(defun check-r (r) (when (r-err r) (p9-fail (r-err r))))

(defun p9-serve (server conn)
  "Answer one guest connection until it ends. Requests are answered one at a time, in the order they arrive."
  (let ((c (make-p9-session :server server :conn conn))
        (request (make-array +p9-max-message+ :element-type '(unsigned-byte 8)))
        (w (make-p9-writer))
        (r (make-p9-reader)))
    (unwind-protect
         (handler-case
             (loop
               (unless (p9-read-full conn request 0 4) (return))
               (let ((size (logior (aref request 0) (ash (aref request 1) 8) (ash (aref request 2) 16)
                                   (ash (aref request 3) 24))))
                 (when (or (< size +p9-header-size+) (> size +p9-max-message+))
                   (funcall (p9-conn-reset conn))
                   (return))
                 (unless (p9-read-full conn request 4 size) (return))
                 (let ((typ (aref request 4))
                       (tag (logior (aref request 5) (ash (aref request 6) 8))))
                   (setf (r-buf r) request (r-at r) +p9-header-size+ (r-end r) size (r-err r) nil)
                   (w-reset w)
                   (let ((errno (handler-case (progn (p9-handle c typ r w)
                                                     (cond ((r-err r) (errno-value (r-err r)))
                                                           ((> (w-at w) (ss-msize c)) (errno-value :eoverflow))))
                                  ;; Running out of memory too is the request's failure, not the server's.
                                  (serious-condition (e) (errno-of e)))))
                     (when errno
                       (w-reset w)
                       (w-u32 w errno)
                       (setf typ (1- +rlerror+))))
                   (w-finish w (1+ typ) tag)
                   (funcall (p9-conn-write conn) (w-buf w) 0 (w-at w)))))
           ;; The connection broke (the machine stopped, or the guest went away).
           (vsock-error () nil)
           ;; Anything else is the server's own failure: the guest is told by the connection's end.
           (serious-condition () (ignore-errors (funcall (p9-conn-reset conn)))))
      (ss-close-files c))))

(defun open-flags (flags)
  "read write truncate append of a Linux open's flags."
  (values (/= (logand flags +open-access-mask+) +open-write-only+)
          (/= (logand flags +open-access-mask+) 0)
          (/= (logand flags +open-truncate+) 0)
          (/= (logand flags +open-append+) 0)))

(defun p9-handle (c typ r w)
  "Answer one request into w: the reply's body, or a failure (an errno condition or r's err)."
  (cond
    ((= typ +tflush+) nil)              ; every request before this one was answered already
    ((= typ +tversion+)
     ;; A (new) session on this connection. The answer's msize is no larger than the client's, as 9P has it; a
     ;; client's below the server's least it cannot work with.
     (let ((msize (r-u32 r)) (version (r-str r)))
       (check-r r)
       (when (< msize +p9-min-message+) (p9-fail :einval))
       (setf (ss-msize c) (min msize +p9-max-message+))
       (ss-close-files c)
       (w-u32 w (ss-msize c))
       (w-str w (if (eql 0 (search *p9-version* version)) *p9-version* "unknown"))))
    ((= typ +tauth+) (p9-fail :eopnotsupp))
    ((= typ +tattach+)
     ;; The guest attaches once per user it acts as (access=client), each time to the same file system.
     (let ((n (r-u32 r)))
       (r-u32 r) (r-str r)
       (let ((name (r-str r)))
         (check-r r)
         (if (null (ss-export c))
             (let ((e (p9-attach-export (ss-server c) name (ss-conn c))))
               (when (keywordp e) (p9-fail e))
               (setf (ss-export c) e))
             (unless (string= name (ex-name (ss-export c))) (p9-fail :enoent)))
         (let ((a (p9-stat (ex-fs (ss-export c)) "/")))
           (unless (eq (pa-type a) :dir) (p9-fail :enotdir))
           (ss-new-fid c n "/" :dir)
           (w-qid-of w "/" a)))))
    ((null (ss-export c)) (p9-fail :ebadf))
    (t (p9-handle-file c typ r w))))

(defun p9-handle-file (c typ r w)
  (let ((fs (ex-fs (ss-export c))))
    (when (ex-read-only (ss-export c))
      (cond ((changes-p typ) (p9-fail :erofs))
            ((= typ +tlopen+)
             (when (>= (r-end r) (+ +p9-header-size+ 8))
               (let* ((buf (r-buf r)) (at (+ +p9-header-size+ 4))
                      (flags (logior (aref buf at) (ash (aref buf (+ at 1)) 8) (ash (aref buf (+ at 2)) 16)
                                     (ash (aref buf (+ at 3)) 24))))
                 (when (or (/= 0 (logand flags +open-access-mask+)) (/= 0 (logand flags +open-truncate+)))
                   (p9-fail :erofs)))))
            ((= typ +tremove+)
             ;; The fid goes away as Tremove's does, and nothing is removed.
             (let ((n (r-u32 r)))
               (check-r r)
               (let ((f (gethash n (ss-fids c))))
                 (when f
                   (ignore-errors (ss-close-file c f))
                   (remhash n (ss-fids c))))
               (p9-fail :erofs)))))
    (cond
      ((= typ +twalk+)
       (let ((n (r-u32 r)) (newfid (r-u32 r)) (count (r-u16 r)))
         (check-r r)
         (let* ((f (ss-fid c n)) (path (fid-path f)) (type (fid-type f)) (qids nil) (walked 0))
           (loop repeat count
                 do (multiple-value-bind (a next errno) (p9-step c fs path type r)
                      (when errno
                        (when (zerop walked) (p9-fail errno))
                        (return))
                      (setf path next type (pa-type a))
                      (push (cons next a) qids)
                      (incf walked)))
           (setf qids (nreverse qids))
           ;; A fid replaced here (newfid in use, or walked in place) closes its open file.
           (when (= walked count) (ss-new-fid c newfid path type))
           (w-u16 w walked)
           (loop for (p . a) in qids do (w-qid-of w p a)))))
      ((or (= typ +tclunk+) (= typ +tremove+))
       (let ((n (r-u32 r)))
         (check-r r)
         (let ((f (ss-fid c n)) (close-error nil))
           (remhash n (ss-fids c))
           (handler-case (ss-close-file c f) (error (e) (setf close-error e)))
           (cond ((= typ +tremove+)
                  (when (string= (fid-path f) "/") (p9-fail :ebusy))
                  ;; Tremove's answer is the removal's: a file that is gone is not reported as a failure for its
                  ;; close.
                  (p9-remove fs (fid-path f) (eq (fid-type f) :dir)))
                 (close-error (error close-error))))))
      ((= typ +tstatfs+)
       (ss-fid c (r-u32 r))
       (let ((s (p9-statfs fs)))
         (w-u32 w +p9-fs-magic+)
         (w-u32 w (if (zerop (pst-block-size s)) 4096 (pst-block-size s)))
         (w-u64 w (pst-blocks s))
         (w-u64 w (pst-blocks-free s))
         (w-u64 w (pst-blocks-available s))
         (w-u64 w (pst-files s))
         (w-u64 w (pst-files-free s))
         (w-u64 w 0)                    ; fsid
         (w-u32 w 255)))                ; longest name
      ((= typ +tlopen+)
       (let* ((n (r-u32 r)) (flags (r-u32 r)) (f (ss-fid c n)))
         (check-r r)
         (let ((a (p9-stat fs (fid-path f))))
           ;; A fid is a directory from its walk on, or never: a name that changed between the two was changed on
           ;; the host.
           (unless (eq (eq (pa-type a) :dir) (eq (fid-type f) :dir)) (p9-fail :estale))
           (setf (fid-type f) (pa-type a))
           (when (eq (pa-type a) :file)
             (when (and (>= (ss-open c) +p9-max-open-files+) (null (fid-file f))) (p9-fail :enfile))
             (multiple-value-bind (rd wr tr ap) (open-flags flags)
               (let ((file (p9-open fs (fid-path f) rd wr tr ap)))
                 (ss-set-file c f file)
                 (when tr (setf a (pf-stat file))))))
           (setf (fid-dir f) nil)
           (w-qid-of w (fid-path f) a)
           (w-u32 w 0))))                 ; iounit: the message size bounds a read or write
      ((= typ +tlcreate+)
       (let* ((n (r-u32 r)) (name (r-name r)) (flags (r-u32 r)) (mode (r-u32 r)) (f (ss-dir-fid c n)))
         (check-r r)
         (when (>= (ss-open c) +p9-max-open-files+) (p9-fail :enfile))
         (let* ((path (p9-join (fid-path f) name))
                (file (handler-case (p9-create fs path (logand mode #o7777))
                        (error (e)
                          ;; The guest sends Tlcreate for a name it believes missing; if it exists now (the host made
                          ;; it meanwhile), an open that is not exclusive opens it, as on a local file system.
                          (when (or (/= 0 (logand flags +open-exclusive+)) (/= (errno-of e) (errno-value :eexist)))
                            (error e))
                          (let ((a (p9-stat fs path)))
                            (case (pa-type a) (:dir (p9-fail :eisdir)) (:symlink (p9-fail :eexist))))
                          (multiple-value-bind (rd wr tr ap) (open-flags flags)
                            (declare (ignore wr))
                            (p9-open fs path rd t tr ap)))))
                (a (handler-case (pf-stat file)
                     (error (e) (ignore-errors (pf-close file)) (error e)))))
           (setf (fid-path f) path (fid-type f) :file (fid-dir f) nil)
           (ss-set-file c f file)
           (w-qid-of w path a)
           (w-u32 w 0))))
      ((or (= typ +tmkdir+) (= typ +tsymlink+))
       (let* ((n (r-u32 r)) (name (r-name r)) (f (ss-dir-fid c n)) (path (p9-join (fid-path f) name)))
         (check-r r)
         (if (= typ +tmkdir+)
             (let ((mode (r-u32 r))) (check-r r) (p9-mkdir fs path (logand mode #o7777)))
             (let ((target (r-text r))) (check-r r) (p9-symlink fs path target)))
         (w-qid-of w path (p9-stat fs path))))
      ((= typ +tlink+)
       ;; Tlink dfid fid name: a new name in the directory dfid for the file fid. Regular files only: a hard link
       ;; to a symbolic link is one that some hosts follow.
       (let* ((d (ss-dir-fid c (r-u32 r))) (f (ss-fid c (r-u32 r))) (name (r-name r)))
         (check-r r)
         (unless (eq (fid-type f) :file) (p9-fail :eperm))
         (p9-link fs (fid-path f) (p9-join (fid-path d) name))))
      ((= typ +tunlinkat+)
       (let* ((f (ss-dir-fid c (r-u32 r))) (name (r-name r)) (flags (r-u32 r)))
         (check-r r)
         (p9-remove fs (p9-join (fid-path f) name) (/= 0 (logand flags +unlink-remove-dir+)))))
      ((or (= typ +trenameat+) (= typ +trename+))
       (multiple-value-bind (from to)
           (if (= typ +trenameat+)
               (let* ((od (ss-dir-fid c (r-u32 r))) (old-name (r-name r))
                      (nd (ss-dir-fid c (r-u32 r))) (new-name (r-name r)))
                 (values (p9-join (fid-path od) old-name) (p9-join (fid-path nd) new-name)))
               (let* ((f (ss-fid c (r-u32 r))) (d (ss-dir-fid c (r-u32 r))) (name (r-name r)))
                 (values (fid-path f) (p9-join (fid-path d) name))))
         (check-r r)
         (cond ((string= from "/") (p9-fail :ebusy))
               ((string= from to) (p9-stat fs from))
               ((p9-under to from) (p9-fail :einval))
               (t (p9-rename fs from to)
                  ;; The fids below the old name follow it.
                  (loop for f being the hash-values of (ss-fids c)
                        do (when (p9-under (fid-path f) from)
                             (setf (fid-path f) (concatenate 'string to (subseq (fid-path f) (length from))))))))))
      ((= typ +treadlink+)
       (let* ((f (ss-fid c (r-u32 r))) (target (p9-readlink fs (fid-path f))) (len (utf8-length target)))
         (when (or (> len #xffff) (> (+ +p9-header-size+ 2 len) (ss-msize c))) (p9-fail :enametoolong))
         (w-str w target)))
      ((= typ +tgetattr+)
       (let* ((f (ss-fid c (r-u32 r)))
              (a (if (fid-file f) (pf-stat (fid-file f)) (p9-stat fs (fid-path f))))
              (format (ecase (pa-type a) (:dir +mode-dir+) (:symlink +mode-symlink+) (:file +mode-regular+)))
              (nlink (cond ((/= 0 (pa-nlink a)) (pa-nlink a)) ((eq (pa-type a) :dir) 2) (t 1))))
         (w-u64 w +getattr-basic+)
         (w-qid-of w (fid-path f) a)
         (w-u32 w (logior format (logand (pa-mode a) #o7777)))
         (w-u32 w +p9-default-owner+)
         (w-u32 w +p9-default-owner+)
         (w-u64 w nlink)
         (w-u64 w 0)                    ; rdev
         (w-u64 w (pa-size a))
         (w-u64 w 4096)                 ; block size
         (w-u64 w (floor (+ (pa-size a) 511) 512))
         (w-time w (or (pa-atime a) (pa-mtime a)))
         (w-time w (pa-mtime a))
         (w-time w (or (pa-ctime a) (pa-mtime a)))
         (w-u64 w 0) (w-u64 w 0)        ; creation time
         (w-u64 w 0)                    ; generation
         (w-u64 w 0)))                  ; data version
      ((= typ +tsetattr+)
       (let* ((f (ss-fid c (r-u32 r))) (valid (r-u32 r)) (mode (r-u32 r)))
         (r-u32 r) (r-u32 r)            ; uid, gid
         (let ((size (r-u64 r)) (as (r-u64 r)) (an (r-u64 r)) (ms (r-u64 r)) (mn (r-u64 r))
               (now (unix-now-ns))
               (change (make-p9-setattr)))
           (check-r r)
           (when (/= 0 (logand valid +setattr-mode+)) (setf (ps-mode change) (logand mode #o7777)))
           (when (/= 0 (logand valid +setattr-size+)) (setf (ps-size change) size))
           (when (/= 0 (logand valid +setattr-atime+))
             (setf (ps-atime change) (if (/= 0 (logand valid +setattr-atime-set+)) (+ (* as 1000000000) an) now)))
           (when (/= 0 (logand valid +setattr-mtime+))
             (setf (ps-mtime change) (if (/= 0 (logand valid +setattr-mtime-set+)) (+ (* ms 1000000000) mn) now)))
           (when (and (fid-file f) (ps-size change))
             ;; An open file's size is set through its handle, which works after the name is gone.
             (pf-truncate (fid-file f) (ps-size change))
             (setf (ps-size change) nil))
           (when (or (ps-mode change) (ps-size change) (ps-atime change) (ps-mtime change))
             (p9-setattr fs (fid-path f) change)))))
      ((= typ +treaddir+)
       (let* ((f (ss-fid c (r-u32 r))) (offset (r-u64 r)) (count (r-u32 r)))
         (check-r r)
         (unless (eq (fid-type f) :dir) (p9-fail :enotdir))
         (when (or (zerop offset) (null (fid-dir f)))
           (let ((list (p9-read-dir fs (fid-path f)))
                 ;; . and .. have the inodes Tgetattr gives their directories.
                 (dot (p9-stat fs (fid-path f)))
                 (dotdot (p9-stat fs (p9-parent (fid-path f)))))
             (setf (fid-dir f)
                   (coerce (list* (make-p9-dirent :name "." :type :dir :ino (pa-ino dot) :dev (pa-dev dot))
                                  (make-p9-dirent :name ".." :type :dir :ino (pa-ino dotdot) :dev (pa-dev dotdot))
                                  list)
                           'vector))))
         (let* ((limit (min count (- (ss-msize c) +p9-header-size+ 4)))
                (count-at (w-at w))
                (start (+ count-at 4))
                (dir (fid-dir f)))
           (w-u32 w 0)
           (loop for i from offset below (length dir)
                 do (let* ((e (aref dir i)) (name (pd-name e)))
                      (when (> (+ (- (w-at w) start) 24 (utf8-length name)) limit) (return))
                      (let ((path (cond ((string= name ".") (fid-path f))
                                        ((string= name "..") (p9-parent (fid-path f)))
                                        (t (p9-join (fid-path f) name)))))
                        (w-qid w (qid-type (pd-type e)) 0 (p9-inode path (pd-ino e) (pd-dev e)))
                        (w-u64 w (1+ i))
                        (w-u8 w (ecase (pd-type e) (:dir +dirent-dir+) (:symlink +dirent-symlink+) (:file +dirent-regular+)))
                        (w-str w name))))
           (let ((n (- (w-at w) start)))
             (dotimes (i 4) (setf (aref (w-buf w) (+ count-at i)) (ldb (byte 8 (* 8 i)) n)))))))
      ((= typ +tread+)
       (let* ((f (ss-fid c (r-u32 r))) (offset (r-u64 r)) (count (r-u32 r)))
         (check-r r)
         (unless (fid-file f) (p9-fail (if (eq (fid-type f) :dir) :eisdir :ebadf)))
         ;; An offset Linux cannot have (go-linux sees it as negative).
         (when (>= offset (ash 1 63)) (p9-fail :einval))
         (let* ((count (min count (- (ss-msize c) +p9-header-size+ 4)))
                (at (+ (w-at w) 4)))
           (w-room w (+ 4 count))
           (let ((n (pf-read-at (fid-file f) (w-buf w) at (+ at count) offset)))
             (w-u32 w n)
             (incf (w-at w) n)))))
      ((= typ +twrite+)
       (let* ((f (ss-fid c (r-u32 r))) (offset (r-u64 r)) (count (r-u32 r)) (at (r-take r count)))
         (check-r r)
         (unless (fid-file f) (p9-fail (if (eq (fid-type f) :dir) :eisdir :ebadf)))
         (when (>= offset (ash 1 63)) (p9-fail :einval))
         (w-u32 w (pf-write-at (fid-file f) (r-buf r) at (+ at count) offset))))
      ((= typ +tfsync+)
       (let ((f (ss-fid c (r-u32 r))))
         (when (fid-file f) (pf-sync (fid-file f)))))
      ((= typ +tlock+)
       ;; Locks are the guest's own: its kernel finds conflicts before it asks.
       (ss-fid c (r-u32 r))
       (w-u8 w 0))
      ((= typ +tgetlock+)
       (let ((f (r-u32 r)))
         (r-u8 r)
         (let ((start (r-u64 r)) (length (r-u64 r)) (proc (r-u32 r)) (client (r-octets r)))
           (ss-fid c f)
           (check-r r)
           (w-u8 w +lock-unlocked+)
           (w-u64 w start)
           (w-u64 w length)
           (w-u32 w proc)
           (w-str w client))))
      ;; Device nodes, extended attributes (the guest mounts with noxattr) and anything unknown.
      (t (p9-fail :eopnotsupp)))))

(defun p9-step (c fs path type r)
  "Walk one name from path, which is of type type: the p9-attr and path of what is there, or third why not (an
   errno key or number)."
  (declare (ignore c))
  ;; ".." is the one name that is not a plain path element.
  (let ((raw (r-text r)))
    (when (r-err r) (return-from p9-step (values nil nil (r-err r))))
    (unless (eq type :dir) (return-from p9-step (values nil nil :enotdir)))
    (let ((next (p9-parent path)))
      (unless (string= raw "..")
        (let ((e (name-errno raw))) (when e (return-from p9-step (values nil nil e))))
        (setf next (p9-join path raw)))
      (handler-case (values (p9-stat fs next) next nil)
        (error (e) (values nil nil (errno-of e)))))))

(defun unix-now-ns ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ (* sec 1000000000) (* usec 1000))))
