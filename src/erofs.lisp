;;;; Writing file system images in the EROFS format of the Linux kernel (Documentation/filesystems/erofs.rst,
;;;; fs/erofs/erofs_fs.h): read-only, not compressed, with blocks of 4096 octets. A port of go-linux's internal/erofs.
;;;;
;;;; An image is the superblock in its first block, then the contents of files as they were handed in, then the directories, then
;;;; the inodes. What is left of a content behind its last whole block lies with the inode, so that a small file takes no block of
;;;; its own.
;;;;
;;;; Names, link targets and names of extended attributes are strings with a character for each octet: Linux's names are octets,
;;;; not text, and the format orders them so.
(in-package :cl-linux)

(defconstant +erofs-block+ 4096)
(defconstant +erofs-inode+ 64 "An inode in its extended form")
(defconstant +erofs-inline+ (- +erofs-block+ +erofs-inode+) "The most that lies with an inode, in the block it starts in")
(defconstant +erofs-xattr-header+ 12)
(defconstant +erofs-super-at+ 1024)
(defconstant +erofs-magic+ #xE0F5E1E2)
(defconstant +erofs-label+ 16)

;;; Types of files that hostfs.lisp does not have
(defconstant +s-ifsock+ #o140000)
(defconstant +s-ifblk+ #o060000)
(defconstant +s-ifchr+ #o020000)
(defconstant +s-ififo+ #o010000)

;;; A file of an image. A file with several names is one node in several directories.
(defstruct (node (:conc-name nd-))
  (mode 0 :type (unsigned-byte 32))     ; type and permissions, as Linux has them
  (uid 0) (gid 0) (mtime 0) (mtime-ns 0)
  ;; A file's content: how long it is, its first block, and where its rest waits in the writer's file of them. For a directory
  ;; and a link finish-erofs makes them.
  (size 0) (block 0) (rest-at 0)
  (target nil)                          ; of a symbolic link
  (major 0) (minor 0)                   ; of a device file
  (entries nil)                         ; of a directory: a hash table of names and conses, whose cars are nodes
  (xattrs nil)                          ; an alist of names and octets
  (emptied nil)                         ; of a directory: the last layer that took away what those below have in it
  ;; What finish-erofs works out
  (links 0) (number 0) (at 0) (parent nil) (blocks nil))

(defun node-type (n) (logand (nd-mode n) +s-ifmt+))
(defun directory-node-p (n) (and n (= (node-type n) +s-ifdir+)))

(defstruct (erofs-writer (:conc-name ew-) (:constructor %make-erofs-writer))
  out                                   ; the image's stream, written from its start to its end, but for the first block
  rests (rests-size 0)                  ; the stream of the ends of contents, until their inodes are written
  (next 1)                              ; the first block that is free
  (buffer (make-array 65536 :element-type '(unsigned-byte 8))))

(defun open-nameless-file (directory)
  "A stream to a new file in directory that has no name: it goes with its descriptor, however the process ends."
  (let ((name (format nil "~a/.cl-linux-~a" (string-right-trim "/" directory) (random-hex 8))) (fd nil) (stream nil))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts
             (setf fd (sb-posix:open name (logior sb-posix:o-rdwr sb-posix:o-creat sb-posix:o-excl) #o600))
             (sb-posix:unlink name))
           (setf stream (sb-sys:make-fd-stream fd :input t :output t :element-type '(unsigned-byte 8) :buffering :full)))
      (when (and fd (null stream)) (ignore-errors (sb-posix:close fd))))))

(defun call-with-erofs-writer (fn out directory)
  ;; An interrupt may come only where the file is closed after it
  (sb-sys:without-interrupts
    (let ((rests (open-nameless-file directory)))
      (unwind-protect
           (sb-sys:with-local-interrupts
             (let ((w (%make-erofs-writer :out out :rests rests)))
               (write-zeros w +erofs-block+)
               (funcall fn w)))
        (ignore-errors (close rests :abort t))))))

(defmacro with-erofs-writer ((w out directory) &body body)
  "Run body with w bound to a writer of an image to out, a stream of octets of a new file, at its start. directory is where a
   file for the time of writing may be made."
  `(call-with-erofs-writer (lambda (,w) ,@body) ,out ,directory))

(defun erofs-fail (fmt &rest args) (lerror "linux: image: ~?" fmt args))

(defun write-zeros (w n)
  (let ((zeros (load-time-value (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))))
    (loop while (plusp n) do (let ((k (min n 4096))) (write-sequence zeros (ew-out w) :end k) (decf n k)))))

(defun round-up (n to) (* to (ceiling n to)))

;;; ---- Extended attributes ----
;;; They follow the inode: 12 octets that are not used here, then for each a record (u8 the length of the name's rest, u8 its name
;;; space, u16 the length of the value), the name's rest and the value, filled up to a multiple of 4 octets.

(defun xattr-space (name)
  "The number that the format has for the name space of an attribute's name, and the rest of the name; nil for one that it
   cannot keep."
  (loop for (prefix index whole) in '(("user." 1) ("system.posix_acl_access" 2 t) ("system.posix_acl_default" 3 t) ("trusted." 4) ("security." 6))
        for n = (length prefix)
        do (when (and (>= (length name) n) (string= prefix name :end2 n) (eq (= n (length name)) (and whole t)))
             (return (values index (subseq name n))))))

(defun kept-xattrs (xattrs) (sort (remove-if-not #'xattr-space xattrs :key #'car) #'string< :key #'car))

(defun xattrs-size (xattrs)
  "How many octets the attributes, of kept-xattrs, take behind an inode; an error if the format cannot keep them."
  (if (null xattrs)
      0
      (let ((size (+ +erofs-xattr-header+
                     (loop for (name . value) in xattrs
                           for rest = (length (nth-value 1 (xattr-space name)))
                           do (when (or (> rest 255) (> (length value) 65535)) (erofs-fail "the extended attribute ~a is too long" name))
                           sum (round-up (+ 4 rest (length value)) 4)))))
        (when (> size +erofs-inline+) (erofs-fail "a file has more extended attributes than there is room for"))
        size)))

(defun put-le (v at n x) (dotimes (i n) (setf (aref v (+ at i)) (ldb (byte 8 (* 8 i)) x))))

(defun put-xattrs (v at xattrs)
  (incf at +erofs-xattr-header+)
  (loop for (name . value) in xattrs
        do (multiple-value-bind (index rest) (xattr-space name)
             (setf (aref v at) (length rest) (aref v (1+ at)) index)
             (put-le v (+ at 2) 2 (length value))
             (replace v (to-latin-1 rest) :start1 (+ at 4))
             (replace v value :start1 (+ at 4 (length rest)))
             (incf at (round-up (+ 4 (length rest) (length value)) 4)))))

;;; ---- Contents ----

(defun inline-size (size xattrs-size)
  "How much of a content of size octets lies with its inode: what is behind its last whole block, if it fits there."
  (let ((rest (mod size +erofs-block+))) (if (<= rest (- +erofs-inline+ xattrs-size)) rest 0)))

(defun take-blocks (w n)
  "The first of n new blocks."
  (when (> (+ (ew-next w) n) (1- (expt 2 32))) (erofs-fail "it is too large"))
  (prog1 (ew-next w) (incf (ew-next w) n)))

(defun store-content (w node source size)
  "Make what source (as map-tar's) reads, size octets, the content of node, which has its extended attributes already."
  (let* ((rest (inline-size size (xattrs-size (nd-xattrs node)))) (whole (- size rest)) (blocks (ceiling whole +erofs-block+)))
    (flet ((copy (n to)
             (loop while (plusp n)
                   do (let* ((buffer (ew-buffer w)) (k (funcall source buffer 0 (min n (length buffer)))))
                        (when (zerop k) (erofs-fail "a file's content ends early"))
                        (write-sequence buffer to :end k)
                        (decf n k)))))
      (setf (nd-size node) size (nd-block node) (take-blocks w blocks) (nd-rest-at node) (ew-rests-size w))
      (copy whole (ew-out w))
      (write-zeros w (- (* blocks +erofs-block+) whole))
      (copy rest (ew-rests w))
      (incf (ew-rests-size w) rest)
      node)))

;;; ---- Directories ----
;;; Blocks that each begin with a record of 12 octets for every name in them: u64 where the inode is, u16 where the name starts in the
;;; block, u8 the file's type, u8 not used.

(defun check-name (name)
  (when (or (member name '("" "." "..") :test #'string=) (> (length name) 255) (find #\/ name) (find (code-char 0) name))
    (erofs-fail "~s cannot be a file's name" name)))

(defun directory-blocks (n)
  "The names of the directory n, sorted, as lists: as many in each as fit into a block."
  (let ((names (sort (list* "." ".." (loop for name being the hash-keys of (nd-entries n) do (check-name name) collect name)) #'string<))
        (blocks nil) (used +erofs-block+))
    (dolist (name names)
      (let ((need (+ 12 (length name))))
        (when (> (+ used need) +erofs-block+) (push nil blocks) (setf used 0))
        (push name (first blocks))
        (incf used need)))
    (nreverse (mapcar #'nreverse blocks))))

(defun directory-size (blocks)
  (+ (* +erofs-block+ (1- (length blocks))) (loop for name in (first (last blocks)) sum (+ 12 (length name)))))

(defun directory-content (n)
  (let ((v (make-array (nd-size n) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for names in (nd-blocks n) for start from 0 by +erofs-block+
          do (let ((name-at (* 12 (length names))))
               (loop for name in names for record from start by 12
                     for to = (cond ((string= name ".") n) ((string= name "..") (nd-parent n)) (t (car (gethash name (nd-entries n)))))
                     do (put-le v record 8 (/ (nd-at to) 32))
                        (put-le v (+ record 8) 2 name-at)
                        (setf (aref v (+ record 10)) (position (node-type to) (vector -1 +s-ifreg+ +s-ifdir+ +s-ifchr+ +s-ifblk+ +s-ififo+ +s-ifsock+ +s-iflnk+)))
                        (replace v (to-latin-1 name) :start1 (+ start name-at))
                        (incf name-at (length name)))))
    v))

;;; ---- The inodes and the superblock ----

(defun check-node (n)
  (unless (and (typep (nd-uid n) '(unsigned-byte 32)) (typep (nd-gid n) '(unsigned-byte 32))) (erofs-fail "the owner ~d:~d" (nd-uid n) (nd-gid n)))
  (unless (typep (nd-mtime n) '(signed-byte 64)) (erofs-fail "the time ~d" (nd-mtime n)))
  (unless (and (typep (nd-major n) '(unsigned-byte 12)) (typep (nd-minor n) '(unsigned-byte 20))) (erofs-fail "the device ~d,~d" (nd-major n) (nd-minor n)))
  (when (= (node-type n) +s-iflnk+)
    (unless (and (< 0 (length (nd-target n)) +erofs-block+) (not (find (code-char 0) (nd-target n)))) (erofs-fail "a symbolic link to ~s" (nd-target n))))
  (xattrs-size (nd-xattrs n)))

(defun nodes-in-order (root)
  "The nodes of an image, a directory before what is in it, each once; with the counts of their names."
  (let ((nodes '()) (count 0))
    (labels ((walk (n parent)
               (cond ((zerop (nd-links n))
                      (check-node n)
                      (setf (nd-links n) 1 (nd-parent n) parent (nd-number n) (incf count))
                      (when (= (node-type n) +s-iflnk+) (setf (nd-size n) (length (nd-target n))))
                      (push n nodes)
                      (when (directory-node-p n)
                        ;; Its own name, its ".", and the ".." of each directory in it
                        (incf (nd-links n))
                        (setf (nd-blocks n) (directory-blocks n) (nd-size n) (directory-size (nd-blocks n)))
                        (dolist (names (nd-blocks n))
                          (dolist (name names)
                            (unless (or (string= name ".") (string= name ".."))
                              (let ((child (car (gethash name (nd-entries n)))))
                                (when (directory-node-p child) (incf (nd-links n)))
                                (walk child n)))))))
                     ((directory-node-p n) (erofs-fail "a directory with two names"))
                     (t (incf (nd-links n))))))
      (walk root root))
    (nreverse nodes)))

(defun place-inodes (nodes)
  "Give each inode its place, with the content that lies with it in one block; how many octets they all take."
  (let ((at 32))                        ; no file has the number 0
    (dolist (n nodes at)
      (let* ((xattrs (xattrs-size (nd-xattrs n))) (need (+ +erofs-inode+ xattrs (inline-size (nd-size n) xattrs))))
        (when (> (+ (mod at +erofs-block+) need) +erofs-block+) (setf at (round-up at +erofs-block+)))
        (setf (nd-at n) at at (round-up (+ at need) 32))))))

(defun write-inode (w n)
  (let* ((xattrs (nd-xattrs n)) (xattrs-size (xattrs-size xattrs)) (rest (inline-size (nd-size n) xattrs-size))
         (v (make-array (+ +erofs-inode+ xattrs-size rest) :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((put (at size x) (put-le v at size x)))
      (put 0 2 (if (plusp rest) 5 1))     ; the extended form; the content's end with the inode, or all of it in blocks
      (when xattrs (put 2 2 (1+ (/ (- xattrs-size +erofs-xattr-header+) 4))))
      (put 4 2 (nd-mode n))
      (put 8 8 (nd-size n))
      (put 16 4 (if (member (node-type n) (list +s-ifchr+ +s-ifblk+))
                    (logior (ldb (byte 8 0) (nd-minor n)) (ash (nd-major n) 8) (ash (logandc2 (nd-minor n) 255) 12))
                    (nd-block n)))
      (put 20 4 (nd-number n))
      (put 24 4 (nd-uid n))
      (put 28 4 (nd-gid n))
      (put 32 8 (nd-mtime n))
      (put 40 4 (nd-mtime-ns n))
      (put 44 4 (nd-links n)))
    (when xattrs (put-xattrs v +erofs-inode+ xattrs))
    (when (plusp rest)
      (sb-sys:with-pinned-objects (v)
        (unless (= rest (%pread (sb-sys:fd-stream-fd (ew-rests w)) (sb-sys:sap+ (sb-sys:vector-sap v) (+ +erofs-inode+ xattrs-size)) rest (nd-rest-at n)))
          (erofs-fail "the file of its small contents cannot be read"))))
    (write-sequence v (ew-out w))
    (length v)))

(defun finish-erofs (w root &key (label "") uuid)
  "Write the directories, the inodes and the superblock of the image whose root directory is root. Returns its size: the
   stream is at its end then. uuid, 16 octets, has to be another for another content, as a snapshot tells images by their size and their
   beginning. The nodes are used up."
  (check-type uuid (simple-array (unsigned-byte 8) (16)))
  (unless (directory-node-p root) (erofs-fail "its root is no directory"))
  (when (> (length label) +erofs-label+) (erofs-fail "the label ~a is too long" label))
  (let* ((nodes (nodes-in-order root)) (meta-size (place-inodes nodes)) (meta-block nil) (written 0))
    (dolist (n nodes)
      (cond ((directory-node-p n) (store-content w n (octets-source (directory-content n)) (nd-size n)) (setf (nd-blocks n) nil))
            ((= (node-type n) +s-iflnk+) (store-content w n (octets-source (to-latin-1 (nd-target n))) (nd-size n)))))
    (finish-output (ew-rests w))
    (setf meta-block (take-blocks w (ceiling meta-size +erofs-block+)))
    (dolist (n nodes)
      (write-zeros w (- (nd-at n) written))
      (setf written (+ (nd-at n) (write-inode w n))))
    (write-zeros w (- (round-up meta-size +erofs-block+) written))
    (let ((first (make-array +erofs-block+ :element-type '(unsigned-byte 8) :initial-element 0)) (end (* +erofs-block+ (ew-next w))))
      (flet ((put (at size x) (put-le first (+ +erofs-super-at+ at) size x)))
        (put 0 4 +erofs-magic+)
        (put 12 1 12)                   ; blocks of 2^12
        (put 14 2 (/ (nd-at root) 32))
        (put 16 8 (length nodes))
        (put 36 4 (ew-next w))
        (put 40 4 meta-block))
      (replace first uuid :start1 (+ +erofs-super-at+ 48))
      (replace first (to-latin-1 label) :start1 (+ +erofs-super-at+ 64))
      (file-position (ew-out w) 0)
      (write-sequence first (ew-out w))
      (file-position (ew-out w) end)
      end)))

(defun erofs-size (fd &optional (start 0))
  "The size of the image that the file fd has at start, as its superblock says, and its label; nil if there is none (of blocks
   of 4096 octets)."
  (let ((v (make-array 128 :element-type '(unsigned-byte 8))))
    (flet ((get-le (at n) (loop for i below n sum (ash (aref v (+ at i)) (* 8 i)))))
      (and (= 128 (sb-sys:with-pinned-objects (v) (%pread fd (sb-sys:vector-sap v) 128 (+ start +erofs-super-at+))))
           (= (get-le 0 4) +erofs-magic+) (= (aref v 12) 12) (plusp (get-le 36 4))
           (values (* +erofs-block+ (get-le 36 4)) (string-right-trim '(#\Nul) (from-latin-1 (subseq v 64 80))))))))
