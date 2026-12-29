;;;; The root file system of a container's image: its layers, archives of what each adds and changes, with marks for what it removes,
;;;; laid over one another (OCI image layer specification). A port of go-linux's internal/rootfs. Layers are not to be trusted:
;;;; whatever is in them, only the image is written.
(in-package :cl-linux)

(defconstant +max-path-links+ 40 "How many symbolic links a path of a layer may lead through")
(defconstant +max-depth+ 1000 "How deep directories may be in one another")
(defconstant +max-steps+ 5000 "How many names it may take to follow a path, with those of the links on it")

(defstruct (rootfs (:conc-name rf-) (:constructor %make-rootfs))
  writer root
  (layer 0)                             ; how many layers there are
  ;; What the tree takes of the heap, about, and may take: a heap that is exhausted would end the process. The names, sorted, and
  ;; the garbage collector need room too. What a layer replaces is not taken off.
  (memory 0) (max-memory (floor (sb-ext:dynamic-space-size) 4)))

;;; An entry of a directory is a cons of its node and the layer it came with. (go-linux keeps the layer of the file, not of the name:
;;; there a mark takes away a new name of an old file.)

(defun charge (fs octets)
  (when (> (incf (rf-memory fs) octets) (rf-max-memory fs))
    (erofs-fail "it has too many files for this Lisp's heap: their names and what describes them take more than ~d MB" (floor (rf-max-memory fs) 1000000))))

(defun new-node (fs &rest slots)
  (charge fs 350)
  (apply #'make-node slots))

(defun new-directory (fs)
  "A directory as an archive implies one that it does not list: root's, for all to read."
  (charge fs 400)
  (new-node fs :mode (logior +s-ifdir+ #o755) :entries (make-hash-table :test 'equal :size 7)))

(defun make-rootfs (writer)
  (let ((fs (%make-rootfs :writer writer)))
    (setf (rf-root fs) (new-directory fs))
    fs))

(defun entry-node (dir name) (car (gethash name (nd-entries dir))))
(defun put-entry (fs dir name node)
  (charge fs (+ 150 (* 4 (length name))))
  (setf (gethash name (nd-entries dir)) (cons node (rf-layer fs)))
  node)

(defun member-parts (path)
  (loop with start = 0
        for end = (position #\/ path :start start)
        for part = (subseq path start end)
        unless (or (string= part "") (string= part ".")) collect part
        while end do (setf start (1+ end))))

(defun entry-parts (path)
  "The names of a path of an archive, which starts at the root however it is written."
  (let ((parts (member-parts path)))
    (when (member ".." parts :test #'string=) (erofs-fail "the path ~a leaves the root" path))
    parts))

(defun find-directory (fs names)
  "The directory that names lead to, made where it is missing. A symbolic link on the way is followed inside the tree, as a program that
   unpacks the archive in the root would follow it."
  (let ((path (list (rf-root fs))) (depth 1) (links 0) (steps 0))
    (loop while names
          do (when (> (incf steps) +max-steps+) (erofs-fail "a path of more than ~d names" +max-steps+))
             (let* ((name (pop names)) (dir (first path)) (next (entry-node dir name)))
               (cond ((string= name "..") (when (rest path) (pop path) (decf depth)))
                     ((and next (= (node-type next) +s-iflnk+))
                      (when (> (incf links) +max-path-links+) (erofs-fail "too many symbolic links in a path"))
                      (let ((target (nd-target next)))
                        (when (and (plusp (length target)) (char= (char target 0) #\/)) (setf path (last path) depth 1))
                        (setf names (append (member-parts target) names))))
                     (t
                      ;; Where the archive has a directory, it takes the place of a file
                      (unless (directory-node-p next)
                        (check-name name)
                        (setf next (put-entry fs dir name (new-directory fs))))
                      (when (> (incf depth) +max-depth+) (erofs-fail "directories more than ~d deep" +max-depth+))
                      (push next path)))))
    (first path)))

(defun remove-below (fs dir name)
  "Remove from dir what the layers below the current one have as name; of a directory, what they have in it."
  (let ((entry (gethash name (nd-entries dir))))
    (when entry
      (destructuring-bind (node . layer) entry
        (when (directory-node-p node) (empty-below fs node))
        (when (and (< layer (rf-layer fs)) (not (and (directory-node-p node) (plusp (hash-table-count (nd-entries node))))))
          (remhash name (nd-entries dir)))))))

(defun empty-below (fs dir)
  ;; Once for a layer: there is nothing of those below after that
  (unless (eql (nd-emptied dir) (rf-layer fs))
    (setf (nd-emptied dir) (rf-layer fs))
    (dolist (name (loop for name being the hash-keys of (nd-entries dir) collect name)) (remove-below fs dir name))))

(defun linked-node (fs e)
  "The file that the hard link e is another name of."
  (let* ((parts (entry-parts (te-linkname e)))
         (node (and parts (entry-node (find-directory fs (butlast parts)) (first (last parts))))))
    (when (or (null node) (directory-node-p node)) (erofs-fail "~a: there is no file ~a to be another name of" (te-name e) (te-linkname e)))
    node))

(defun mark-p (prefix name) (and (>= (length name) (length prefix)) (string= prefix name :end2 (length prefix))))

(defun apply-entry (fs e source)
  (let* ((parts (entry-parts (te-name e))) (name (first (last parts))) (flag (te-typeflag e)))
    (flet ((described (node type)
             (setf (nd-mode node) (logior type (logand (te-mode e) #o7777)) (nd-uid node) (te-uid e) (nd-gid node) (te-gid e)
                   (nd-mtime node) (te-mtime e) (nd-mtime-ns node) (te-mtime-ns e) (nd-xattrs node) (kept-xattrs (te-xattrs e)))
             (charge fs (+ (* 4 (length (nd-target node))) (loop for (name . value) in (nd-xattrs node) sum (+ 100 (* 4 (length name)) (length value)))))
             (check-node node)
             node))
      (if (null parts)
          (when (char= flag #\5) (described (rf-root fs) +s-ifdir+))
          (let ((dir (find-directory fs (butlast parts))))
            (cond ((string= name ".wh..wh..opq") (empty-below fs dir))
                  ((mark-p ".wh." name) (remove-below fs dir (subseq name 4)))
                  (t
                   (check-name name)
                   (put-entry fs dir name
                              (case flag
                                (#\5 ;; A directory of the layers below keeps what it has
                                 (let ((old (entry-node dir name))) (described (if (directory-node-p old) old (new-directory fs)) +s-ifdir+)))
                                (#\0 (store-content (rf-writer fs) (described (new-node fs) +s-ifreg+) source (te-size e)))
                                (#\2 (described (new-node fs :target (te-linkname e)) +s-iflnk+))
                                (#\1 (linked-node fs e))
                                ((#\3 #\4) (described (new-node fs :major (te-devmajor e) :minor (te-devminor e)) (if (char= flag #\3) +s-ifchr+ +s-ifblk+)))
                                (#\6 (described (new-node fs) +s-ififo+))
                                (t (erofs-fail "~a is of the type ~s, which no image has" (te-name e) flag)))))))))))

(defun apply-layer (fs source)
  "Lay a layer, an archive that is not compressed and that source reads (as map-tar's), over those before."
  (incf (rf-layer fs))
  (map-tar (lambda (e read) (apply-entry fs e read)) source :decode #'from-latin-1))
