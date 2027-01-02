;;;; Faults of the kernel that are corrected as its functions are translated.
;;;;
;;;; The kernel is a wasm file made elsewhere. What is wrong in it, and matters here, is put right in the Lisp its
;;;; functions are translated to: a fix replaces a few calls and loads of the function's form, as the kernel's own fix
;;;; does in C, or puts something around the whole. The forms name the wasm's locals (V0, V1, ...) and the offsets of the kernel's structs, which differ between
;;;; builds: a fix is for the kernels it was written for, known by their MD5, and others are left alone. What differs is in
;;;; the kernel's layout, which the fix gets. Most of it is only in what a fix puts in: a wrong number there is no error here,
;;;; and translate-test.lisp compares it with what the kernel's other functions use.
;;;; A change here of what becomes of a kernel that is in use already needs a new *translator-version*: the functions of a
;;;; cache are not looked at again.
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

(defun fix-appends (form call layout)
  "netfs_unbuffered_write_iter, the write(2) of a mounted directory. v0 is the iocb, v1 the data.
   - It chose the cached pages to drop before the position of an O_APPEND write was moved to the file's end. The old last
     page stayed, and what had been appended read as zeros (Linux 07ae40add02e).
   - Writers held the inode's lock shared while each took the file's size for its position, so that two that appended at the
     same time wrote to the same place (Linux b6f0f0dc85ef)."
  (flet ((call (name &rest arguments) (apply call name arguments))
         (lock () `(i64.add ,(getf layout :inode) ,(getf layout :i-rwsem))))
    (let* ((inode (getf layout :inode))
           (flags `(sb-sys:signed-sap-ref-32 mem (ea (w32 (i64.add v0 32)) 0)))
           ;; v0 is something else at the function's end, and the iocb may be gone
           (form (with-binding form 'append-p `(/= 0 (logand ,flags 16)))) ; IOCB_APPEND
           (form (replaced form 1 (call "netfs_start_io_direct" inode)
                           (lambda ()
                             `(cond ((not append-p) ,(call "netfs_start_io_direct" inode))
                                    ((/= 0 (logand ,flags 8)) -11) ; IOCB_NOWAIT: EAGAIN
                                    (t (if (< ,(call "down_write_killable" (lock)) 0) -512 0)))))) ; ERESTARTSYS
           (form (replaced form 1 (call "generic_write_checks" 'v0 'v1)
                           (lambda ()
                             `(prog1 ,(call "generic_write_checks" 'v0 'v1)
                                (setq ,(getf layout :position) ,(field 'v0 8)
                                      ,(getf layout :length) ,(field 'v1 24))))))
           ;; An append is waited for even if its caller would not: the file's size is the new one only after it
           (form (replaced form 1 (field 'v0 16) (lambda () `(if append-p 0 ,(field 'v0 16)))))) ; ki_complete
      ;; netfs_end_io_direct, which is the same code
      (replaced form 6 (call "netfs_end_io_read" inode)
                (lambda () `(if append-p ,(call "up_write" (lock)) ,(call "netfs_end_io_read" inode)))))))

(defun fix-writes (form call layout)
  "netfs_unbuffered_write, which carries such a write out. v0 is its request. Readers that take no lock could bring a page back in after
   it was dropped and before the file's new size was known, with zeros from the old end on. Only O_DIRECT writes dropped the pages
   again when they were done (Linux 0d63bea44f06)."
  (let ((origin-of-v0 `(sb-sys:sap-ref-8 mem (ea (w32 (i64.add v0 ,(getf layout :origin))) 0)))
        (direct (getf layout :direct-write)))
    (replaced form 1 `(block ?block (let ((?origin ,origin-of-v0)) ?declaration (when (/= (b (/= ?origin-too ,direct)) 0) ?leave) . ?rest))
              (lambda (block origin declaration origin-too leave rest)
                (declare (ignore origin-too))
                `(block ,block
                   (let ((,origin ,origin-of-v0))
                     ,declaration
                     (when (/= ,origin ,direct)
                       (let ((mapping ,(field 'v0 (getf layout :mapping))) (start ,(field 'v0 (getf layout :start)))
                             (written ,(field 'v0 (getf layout :transferred))))
                         (declare (type i64 mapping start written))
                         (when (and (/= written 0) (/= ,(field 'mapping (getf layout :nrpages)) 0))
                           ,(funcall call "invalidate_inode_pages2_range" 'mapping
                                     '(i64.shr_u start 12) '(i64.shr_u (i64.sub (i64.add start written) 1) 12))))
                       ,leave)
                     ,@rest))))))

(defun fix-splices (form call layout)
  "v9fs_file_splice_read, which sendfile(2) reads with (cat and cp do). v0 is the file. read(2) waits for writers, but this took no lock,
   and a page it had read as the old last one was handed on by the new size: with zeros. Linux has no fix here; NFS takes its lock
   around the same call. It is taken as read(2) does, in netfs_start_io_read, but without its wait for asynchronous O_DIRECT writes: shared, with the flag cleared by which writers that hold it
   shared too know that they have to wait."
  (flet ((call (name &rest arguments) (apply call name arguments))
         (flags () (field 'inode (getf layout :netfs-flags)))
         (clear-flag ()
           (if (getf layout :shared)    ; another processor may set another flag
               `(atomic.rmw logand 64 mem (ea (w32 (i64.add inode ,(getf layout :netfs-flags))) 0) -2)
               `(setf ,(field 'inode (getf layout :netfs-flags)) (logand ,(field 'inode (getf layout :netfs-flags)) -2)))))
    (replaced form 1 (call "filemap_splice_read" 'v0 'v1 'v2 'v3 'v4)
              (lambda ()
                `(let* ((inode ,(field 'v0 32)) (lock (i64.add inode ,(getf layout :i-rwsem))) (result -512)) ; ERESTARTSYS
                   (declare (type i64 inode lock result))
                   (when (and (>= ,(call "down_read_interruptible" 'lock) 0)
                              (or (= 0 (logand ,(flags) 1)) ; NETFS_ICTX_ODIRECT
                                  (progn
                                    ,(call "up_read" 'lock)
                                    (when (>= ,(call "down_write_killable" 'lock) 0)
                                      ,(clear-flag)
                                      ,(call "downgrade_write" 'lock)
                                      t))))
                     (setq result ,(call "filemap_splice_read" 'v0 'v1 'v2 'v3 'v4))
                     ,(call "up_read" 'lock))
                   result)))))

(defun fix-refresh (form call layout)
  "v9fs_refresh_inode_dotl, which asks the server for a file's attributes. v0 is the file's handle, v1 the inode. It holds no lock that
   writers do: the answer may be from before a write that is done by now. Its size was taken over, and the next append went over
   that write. Linux has no fix. If the size changed meanwhile, ours is the newer; what the server has is asked for again later."
  (replaced form 1 (funcall call "p9_client_getattr_dotl" 'v0 16383)
            (lambda ()
              `(let* ((before ,(field 'v1 (getf layout :i-size))) (answer ,(funcall call "p9_client_getattr_dotl" 'v0 16383))
                      (now ,(field 'v1 (getf layout :i-size))))
                 (declare (type i64 before answer now))
                 (when (and (/= before now) (< (u64 answer) (u64 -4095))) ; no error
                   (setf ,(field 'answer 56) now))                        ; st_size
                 answer))))

;;; With several processors a write can be done between that comparison and where the size is set, v9fs_stat2inode_dotl. That holds the
;;; inode's spinlock there, as writers do when they set it. So it is told which size it has to find, and looks again (fix-sizes).
;;; stat(2) has a way of its own to ask the server, v9fs_vfs_getattr_dotl, with the same fault. Mounts with cache=readahead and a
;;; metatimeout, as kwbox makes all, don't use it: they refresh the inode, or take what is there.

(defconstant +size-told+ 2 "In v9fs_stat2inode_dotl's flags, of which the kernel has 1: the answer's +told-size+ is the size to find")
(defconstant +told-size+ 152 "The answer's last field, st_data_version, which nobody reads")

(defun fix-refresh-shared (form call layout)
  "v9fs_refresh_inode_dotl, as fix-refresh."
  (let ((form (replaced form 1 (funcall call "p9_client_getattr_dotl" 'v0 16383)
                        (lambda ()
                          `(let* ((before ,(field 'v1 (getf layout :i-size))) (answer ,(funcall call "p9_client_getattr_dotl" 'v0 16383))
                                  (now ,(field 'v1 (getf layout :i-size))))
                             (declare (type i64 before answer now))
                             (when (< (u64 answer) (u64 -4095)) ; no error
                               (when (/= before now) (setf ,(field 'answer 56) now)) ; st_size
                               (setf ,(field 'answer +told-size+) now))
                             answer)))))
    (replaced form 3 (funcall call "v9fs_stat2inode_dotl" 'v0 'v1 '?flags)
              (lambda (flags) (funcall call "v9fs_stat2inode_dotl" 'v0 'v1 `(logior ,flags ,+size-told+))))))

(defun fix-sizes (form call layout)
  "v9fs_stat2inode_dotl. v0 is the answer, v1 the inode, v2 the flags. It sets the size in one of two places, each with the lock just taken.
   What shortens a file (truncate_setsize) sets it without that lock: so it is set only if it is still the size that was found."
  (let ((size `(ea (w32 (i64.add v1 ,(getf layout :i-size))) 0)))
    (flet ((set-size (address new)
             `(if (= 0 (logand v2 ,+size-told+))
                  (atomic.store 64 mem ,address ,new)
                  (atomic.cmpxchg 64 64 mem ,address ,(field 'v0 +told-size+) ,new))))
      (let* ((form (replaced form 2 (funcall call "_raw_spin_lock" '?lock)
                             (lambda (lock)
                               `(progn
                                  ,(funcall call "_raw_spin_lock" lock)
                                  (when (/= 0 (logand v2 ,+size-told+))
                                    (let ((now ,(field 'v1 (getf layout :i-size))))
                                      (declare (type i64 now))
                                      (when (/= now ,(field 'v0 +told-size+))
                                        (setf ,(field 'v0 56) now ,(field 'v0 +told-size+) now))))))))
             (form (replaced form 1 `(atomic.store 64 mem ,size ?new) (lambda (new) (set-size size new)))))
        ;; The other place has the address in a variable
        (replaced form 1 `(let ((?address ,(second size))) . ?body)
                  (lambda (address body)
                    `(let ((,address ,(second size)))
                       ,@(replaced body 1 `(atomic.store 64 mem (ea ,address 0) ?new)
                                   (lambda (new) (set-size `(ea ,address 0) new))))))))))

(defun fix-terminal-end (form call layout)
  "n_tty_read, what reads a terminal, here the end that kwtty has of a program's. Without input it waits for what is on its way from
   the other end, looks again, and then asks whether that is closed: it may have been written to and closed during the wait, and
   EIO, the end, was the answer though the last output was still to come. We know of no fix in Linux. What was written before the
   close is on its way by now, so a second look waits for it; if the other end was opened again meanwhile, its answer is right too."
  (declare (ignore call layout))
  (destructuring-bind (defun name parameters declaration &rest body) form
    (let ((look `(look ,@parameters)))
      `(,defun ,name ,parameters ,declaration
         (flet ((look ,parameters ,declaration ,@body))
           (declare (notinline look))
           (let ((result ,look))
             (if (= result -5) ,look result)))))))

(defparameter *fixes*
  '(("6e46b60e8f7012786c4c6af92385f59c" ; unkernel base-v270102-4e37c25: Linux 7.4
     (:inode v4 :position v2 :length v6
      :i-size 80 :i-rwsem 152 :netfs-flags 568 :nrpages 72
      :origin 596 :direct-write 10 :mapping 72 :start 512 :transferred 480)
     ("netfs_unbuffered_write_iter" . fix-appends)
     ("netfs_unbuffered_write" . fix-writes)
     ("v9fs_file_splice_read" . fix-splices)
     ("v9fs_refresh_inode_dotl" . fix-refresh)
     ("n_tty_read" . fix-terminal-end))
    ("34f1835612ec757344a889d684e96e01" ; the same release's kernel for several processors
     (:shared t :inode v4 :position v2 :length v5
      :i-size 80 :i-rwsem 152 :netfs-flags 608 :nrpages 80
      :origin 608 :direct-write 10 :mapping 72 :start 520 :transferred 488)
     ("netfs_unbuffered_write_iter" . fix-appends)
     ("netfs_unbuffered_write" . fix-writes)
     ("v9fs_file_splice_read" . fix-splices)
     ("v9fs_refresh_inode_dotl" . fix-refresh-shared)
     ("v9fs_stat2inode_dotl" . fix-sizes)
     ("n_tty_read" . fix-terminal-end)))
  "For each kernel, by its MD5: its layout, then its functions to fix, and what does it. That gets the function's defun, a function
   that makes a call of the kernel's function of a name, and the layout; it returns the new defun.
   The layout: whether the kernel is for several processors; the locals of netfs_unbuffered_write_iter that hold the inode, the
   position and how much is to be written; the offsets of an inode's size, lock (i_rwsem) and netfs flags, of a mapping's number of
   pages, and of a netfs request's origin (and NETFS_DIO_WRITE, one of its values), mapping, start and transferred.")

(defun known-kernel-p (digest) "Whether its faults are corrected" (and (assoc digest *fixes* :test #'equal) t))

(defun fix-of (digest name)
  "The fix of the function name of the kernel with this MD5, as a function of its defun and of what makes a call; nil if there is none."
  (destructuring-bind (&optional layout &rest fixes) (cdr (assoc digest *fixes* :test #'equal))
    (let ((fix (cdr (assoc name fixes :test #'equal))))
      (when fix (lambda (form call) (funcall fix form call layout))))))

(defparameter *inlined*
  '(("6e46b60e8f7012786c4c6af92385f59c" ("kw_run" "user_mode_loop" 238687 277010 (12 0) 92)))
  "For each kernel, by its MD5, the functions its compiler had put in the place of their only call, and that are needed by themselves:
   the name, the function it is in, and where (outline's arguments). kw_run, kwemu's interpreter, is what :jit :direct replaces.
   translate-test.lisp finds such places, and checks these. A change for a kernel that is here already needs a new *translator-version*.")

(defun inlined-functions (digest) (cdr (assoc digest *inlined* :test #'equal)))
