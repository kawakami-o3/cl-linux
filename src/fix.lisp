;;;; Faults of the kernel that are corrected as its functions are translated.
;;;;
;;;; The kernel is a wasm file made elsewhere. What is wrong in it, and matters here, is put right in the Lisp its
;;;; functions are translated to: a fix replaces a few calls and loads of the function's form, as the kernel's own fix
;;;; does in C. The forms name the wasm's locals (V0, V1, ...) and the offsets of the kernel's structs, which another
;;;; build need not have: a fix is for the one kernel it was written for, known by its MD5, and others are left alone.
;;;; A change here needs a new *translator-version*: the functions of a cache are not looked at again.
(in-package :cl-linux.kernel)

(defun replaced (form count old new)
  "form with new, a function of the variables of old, in the place of what matches old: symbols that begin with ? match
   anything. An error unless that is at count places."
  (let ((found 0))
    (labels ((match (old form bound)
               (cond ((and (symbolp old) old (char= (char (symbol-name old) 0) #\?)) (list* form bound))
                     ((and (consp old) (consp form))
                      (let ((bound (match (car old) (car form) bound)))
                        (if (eq bound :no) :no (match (cdr old) (cdr form) bound))))
                     ((eql old form) bound)
                     (t :no)))
             (walk (form)
               (let ((bound (match old form '())))
                 (cond ((not (eq bound :no)) (incf found) (apply new (reverse bound)))
                       ((consp form) (cons (walk (car form)) (walk (cdr form))))
                       (t form)))))
      (let ((new-form (walk form)))
        (unless (= found count)
          (error "cl-linux: a fix of the kernel's ~a is for ~d places like ~s; there are ~d" (second form) count old found))
        new-form))))

(defun with-binding (form variable value)
  "The defun form, with variable bound to value (which may use %k and mem) around all of its body."
  (destructuring-bind (defun name parameters declaration (let* bindings &rest body)) form
    `(,defun ,name ,parameters ,declaration (,let* (,@bindings (,variable ,value)) ,@body))))

(defun field (base offset) `(sb-sys:signed-sap-ref-64 mem (ea (w32 (i64.add ,base ,offset)) 0)))

(defun fix-appends (form call)
  "netfs_unbuffered_write_iter, the write(2) of a mounted directory. v0 is the iocb, v1 the data, v5 the inode.
   - It chose the cached pages to drop before the position of an O_APPEND write was moved to the file's end. The old last
     page stayed, and what had been appended read as zeros (Linux 07ae40add02e).
   - Writers held the inode's lock shared while each took the file's size for its position, so that two that appended at the
     same time wrote to the same place (Linux b6f0f0dc85ef)."
  (flet ((call (name &rest arguments) (apply call name arguments))
         (lock () '(i64.add v5 144)))                     ; &inode->i_rwsem
    (let* ((flags `(sb-sys:signed-sap-ref-32 mem (ea (w32 (i64.add v0 32)) 0)))
           ;; v0 is something else at the function's end, and the iocb may be gone
           (form (with-binding form 'append-p `(/= 0 (logand ,flags 16)))) ; IOCB_APPEND
           (form (replaced form 1 (call "netfs_start_io_direct" 'v5)
                           (lambda ()
                             `(cond ((not append-p) ,(call "netfs_start_io_direct" 'v5))
                                    ((/= 0 (logand ,flags 8)) -11) ; IOCB_NOWAIT: EAGAIN
                                    (t (if (< ,(call "down_write_killable" (lock)) 0) -512 0)))))) ; ERESTARTSYS
           (form (replaced form 1 (call "generic_write_checks" 'v0 'v1)
                           (lambda ()
                             `(prog1 ,(call "generic_write_checks" 'v0 'v1)
                                (setq v7 ,(field 'v0 8) ; the position
                                      v3 ,(field 'v1 24)))))) ; how much
           ;; An append is waited for even if its caller would not: the file's size is the new one only after it
           (form (replaced form 1 (field 'v0 16) (lambda () `(if append-p 0 ,(field 'v0 16)))))) ; ki_complete
      ;; netfs_end_io_direct, which is the same code
      (replaced form 6 (call "netfs_end_io_read" 'v5)
                (lambda () `(if append-p ,(call "up_write" (lock)) ,(call "netfs_end_io_read" 'v5)))))))

(defun fix-writes (form call)
  "netfs_unbuffered_write, which carries such a write out. v0 is its request. Readers that take no lock could bring a page back in after
   it was dropped and before the file's new size was known, with zeros from the old end on. Only O_DIRECT writes dropped the pages
   again when they were done (Linux 0d63bea44f06)."
  (flet ((origin-of (base) `(sb-sys:sap-ref-8 mem (ea (w32 (i64.add ,base 572)) 0))))
    (replaced form 1 `(block ?block (let ((?origin ,(origin-of 'v0))) ?declaration (when (/= (b (/= ?origin-too 11)) 0) ?leave) . ?rest))
              (lambda (block origin declaration origin-too leave rest)
                (declare (ignore origin-too))
                `(block ,block
                   (let ((,origin ,(origin-of 'v0)))
                     ,declaration
                     (when (/= ,origin 11)               ; NETFS_DIO_WRITE
                       (let ((mapping ,(field 'v0 72)) (start ,(field 'v0 496)) (written ,(field 'v0 464)))
                         (declare (type i64 mapping start written))
                         (when (and (/= written 0) (/= ,(field 'mapping 72) 0)) ; it has pages
                           ,(funcall call "invalidate_inode_pages2_range" 'mapping
                                     '(i64.shr_u start 12) '(i64.shr_u (i64.sub (i64.add start written) 1) 12))))
                       ,leave)
                     ,@rest))))))

(defun fix-splices (form call)
  "v9fs_file_splice_read, which sendfile(2) reads with (cat and cp do). v0 is the file. read(2) waits for writers, but this took no lock,
   and a page it had read as the old last one was handed on by the new size: with zeros. Linux has no fix here; NFS takes its lock
   around the same call. It is the one read(2) takes, netfs_start_io_read: shared, with the flag cleared by which writers that hold it
   shared too know that they have to wait."
  (flet ((call (name &rest arguments) (apply call name arguments)))
    (replaced form 1 (call "filemap_splice_read" 'v0 'v1 'v2 'v3 'v4)
              (lambda ()
                `(let* ((inode ,(field 'v0 32)) (lock (i64.add inode 144)) (result -512)) ; ERESTARTSYS
                   (declare (type i64 inode lock result))
                   (when (and (>= ,(call "down_read_interruptible" 'lock) 0)
                              (or (= 0 (logand ,(field 'inode 560) 1)) ; NETFS_ICTX_ODIRECT
                                  (progn
                                    ,(call "up_read" 'lock)
                                    (when (>= ,(call "down_write_killable" 'lock) 0)
                                      (setf ,(field 'inode 560) (logand ,(field 'inode 560) -2))
                                      ,(call "downgrade_write" 'lock)
                                      t))))
                     (setq result ,(call "filemap_splice_read" 'v0 'v1 'v2 'v3 'v4))
                     ,(call "up_read" 'lock))
                   result)))))

(defun fix-refresh (form call)
  "v9fs_refresh_inode_dotl, which asks the server for a file's attributes. v0 is the file's handle, v1 the inode. It holds no lock that
   writers do: the answer may be from before a write that is done by now. Its size was taken over, and the next append went over
   that write. Linux has no fix. If the size changed meanwhile, ours is the newer; what the server has is asked for again later."
  (replaced form 1 (funcall call "p9_client_getattr_dotl" 'v0 16383)
            (lambda ()
              `(let* ((before ,(field 'v1 72)) (answer ,(funcall call "p9_client_getattr_dotl" 'v0 16383)) (now ,(field 'v1 72)))
                 (declare (type i64 before answer now))
                 (when (and (/= before now) (< (u64 answer) (u64 -4095))) ; no error
                   (setf ,(field 'answer 56) now))                        ; st_size
                 answer))))

(defun fix-growth (form call)
  "v9fs_stat2inode_dotl, which takes over a file's attributes from the server. v1 is the inode. A file that had grown on the
   server's side got its new size, but netfs still took all from the old one on for a hole: zeros, without asking the server."
  (declare (ignore call))
  (replaced form 2 `(setf ,(field 'v1 536) ?size)       ; remote_i_size
            (lambda (size)
              `(progn (setf ,(field 'v1 536) ,size)
                      (when (< (u64 ,(field 'v1 544)) (u64 ,size)) (setf ,(field 'v1 544) ,size)))))) ; zero_point

(defparameter *fixes*
  '(("a1d63fc7424d833577317ea2ac16e80c" ; unkernel v0.3.0-261207-8a09fc1: Linux 7.3.8
     ("netfs_unbuffered_write_iter" . fix-appends)
     ("netfs_unbuffered_write" . fix-writes)
     ("v9fs_file_splice_read" . fix-splices)
     ("v9fs_refresh_inode_dotl" . fix-refresh)
     ("v9fs_stat2inode_dotl" . fix-growth)))
  "For each kernel, by its MD5: its functions to fix, and what does it. That gets the function's defun, and a function that
   makes a call of the kernel's function of a name; it returns the new defun.")
