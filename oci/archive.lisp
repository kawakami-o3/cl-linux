;;;; Finding the image for a machine in an archive or a directory: an OCI image layout (index.json, which docker save, podman and
;;;; others write), or the format of older Docker versions (manifest.json).
(in-package :cl-linux/oci)

(defconstant +max-index-depth+ 8 "How deep indexes of indexes are followed")
(defconstant +max-parts+ 1000 "How many layers an image may have, and how many images or variants an archive")

(define-condition no-variant (linux-error) ()
  (:documentation "The image has no variant for a machine's system and processor, linux/arm64."))
(defun no-variant (fmt &rest args) (error 'no-variant :message (format nil "it has no image for linux/arm64~?" fmt args)))

;;; An image as it was found: the hexadecimal digits that name all of it, its configuration (a document), and its layers from the
;;; lowest up, each a list of its file's name, the SHA-256 it has to have, and the one it has to have when it is not compressed, or nil.
(defstruct (found (:constructor make-found (key config layers))) key config layers)

(defmacro saying ((fmt &rest args) &body body)
  "Run body; an error in it says before all else what fmt does. What it was stays its cause, and a no-variant one."
  `(handler-case (progn ,@body)
     ;; A heap that has no room for what a layer claims to hold is no error of Lisp's
     ((or error storage-condition) (e) (say-again e (format nil ,fmt ,@args)))))

(defun plain-text (e)
  "What e says, without what cl-linux's functions put before it."
  (let ((s (princ-to-string e)))
    (dolist (prefix '("linux: write the image: " "linux: image: ") s)
      (when (eql 0 (search prefix s)) (setf s (subseq s (length prefix)))))))

(defun say-again (e what)
  (error (if (typep e 'no-variant) 'no-variant 'linux-error)
         :message (format nil "~a: ~a" what (plain-text e))
         ;; The first cause, not one of the errors that only say more of it
         :cause (or (and (eq (type-of e) 'linux-error) (cl-linux:linux-error-cause e)) e)))

(defun file-octets (files name)
  (with-file (c files name)
    (when (> (content-size c) +max-document+) (error "it is larger than an image's documents are"))
    (content-octets c)))

(defun document (files name) (saying ("~a" name) (parse-document (file-octets files name))))

(defun blob-name (hex) (format nil "blobs/sha256/~a" hex))

(defgeneric document-octets (files hex manifest-p)
  (:documentation "The octets that should have the SHA-256 hex. A registry keeps manifests and indexes elsewhere than other documents.")
  (:method (files hex manifest-p) (declare (ignore manifest-p)) (file-octets files (blob-name hex))))

(defgeneric note-size (files hex size)
  (:documentation "The manifest says that the layer hex has size octets, or nil.")
  (:method (files hex size) (declare (ignore files hex size)) nil))

(defun blob-document (files digest manifest-p)
  "The document that digest names, which has to be the content of it."
  (let ((name (blob-name (parse-digest digest))))
    (saying ("~a" name)
      (let ((octets (document-octets files (parse-digest digest) manifest-p)))
        (unless (string= (sha-256 octets) (parse-digest digest)) (error "it is not the content of its digest"))
        (parse-document octets)))))

(defun has-file-p (files name)
  (handler-case (with-file (c files name) (declare (ignore c)) t)
    (cl-linux:errno (e) (if (cl-linux:error-is e :not-exist) nil (saying ("~a" name) (error e))))))

(defun objects (value name) (mapcar (lambda (o) (or (checked o :object name) (error "~a has null in it" name))) value))

(defun for-machine-p (os architecture) (and (equal os "linux") (equal architecture "arm64")))

(defun platform-name (os architecture) (format nil "~a/~a" (or os "unknown") (or architecture "unknown")))

(defun check-configuration (config)
  (checked config :object "the configuration")
  (let ((os (field config "os" :string)) (architecture (field config "architecture" :string)))
    (unless (for-machine-p os architecture) (no-variant ": it is for ~a" (platform-name os architecture))))
  config)

(defun few (list what)
  (when (> (length list) +max-parts+) (error "there are more than ~d ~a" +max-parts+ what))
  list)

(defun with-diff-ids (layers config)
  "layers, conses of a name and a digest, each with the digest that config has for it when it is not compressed, if it has any."
  (let ((ids (field (field config "rootfs" :object) "diff_ids" :strings)))
    (when (and ids (/= (length ids) (length layers)))
      (error "it has ~d layers, and its configuration ~d" (length layers) (length ids)))
    (loop for (name . digest) in layers for id = (pop ids) collect (list name digest (and id (parse-digest id))))))

(defvar *max-documents* +max-parts+)
(defvar *documents-left* nil "How many manifests and indexes may still be read: they can name one another many times")

(defvar *configurations* nil "Those that were read, by their digests: thousands of manifests may name the same one, of megabytes")

(defun configuration-of (files digest)
  (let ((known (or (gethash digest *configurations*)
                   (setf (gethash digest *configurations*)
                         (handler-case (check-configuration (blob-document files digest nil)) (no-variant (e) e))))))
    (if (typep known 'condition) (error known) known)))

(defvar *have* nil "A function that says of an image's key whether the image is there already. No more than the key is found then.")

(defun follow-digest (files digest depth)
  "The image that digest names: a manifest, or an index to look on in."
  (when (minusp (decf *documents-left*)) (error "it has more than ~d manifests in all" *max-documents*))
  (let ((m (checked (blob-document files digest t) :object "the manifest")))
    (if (field m "manifests" :array)
        (follow-index files m (1+ depth))
        (let ((key (parse-digest digest)))
          (if (and *have* (funcall *have* key))
              (make-found key nil nil)
              (let ((config (configuration-of files (field (field m "config" :object) "digest" :string))))
                (make-found key config
                            (with-diff-ids (loop for layer in (few (objects (field m "layers" :array) "layers") "layers")
                                                 for hex = (parse-digest (field layer "digest" :string))
                                                 do (note-size files hex (field layer "size" :integer))
                                                 collect (cons (blob-name hex) hex))
                              config))))))))

(defun follow-index (files index depth)
  "The image to take of an index: the one that it says is for a machine's system and processor. docker save does not say what images are
   for, and names one as many times as it has tags: then it is the one whose configuration says so."
  (when (> depth +max-index-depth+) (error "indexes are nested too deeply"))
  (let ((unnamed '()) (named '()))
    (dolist (m (few (objects (field (checked index :object "the index") "manifests" :array) "manifests") "manifests"))
      (let* ((platform (field m "platform" :object)) (os (field platform "os" :string)) (architecture (field platform "architecture" :string))
             (digest (field m "digest" :string)))
        (cond ((null platform) (pushnew digest unnamed :test #'equal))
              ((for-machine-p os architecture) (return-from follow-index (follow-digest files digest depth)))
              (t (pushnew (platform-name os architecture) named :test #'string=)))))
    (cond ((null unnamed) (if named (no-variant ": it has ~{~a~^, ~}" (reverse named)) (error "the index names no image")))
          ((null (rest unnamed)) (follow-digest files (first unnamed) depth))
          (t (let ((images '()) (missing nil))
               (dolist (digest unnamed)
                 (handler-case
                     (let ((image (follow-digest files digest depth)))
                       (pushnew image images :key #'found-key :test #'string=)
                       ;; At once: each holds its configuration
                       (when (rest images) (error "it has more than one image for linux/arm64: name one of them alone")))
                   (no-variant ())
                   ;; An archive may name variants that it does not have
                   (linux-error (e) (if (cl-linux:error-is e :not-exist) (setf missing e) (error e)))))
               (cond (images (first images))
                     (missing (error missing))
                     (t (no-variant ""))))))))

(defun call-with-documents (fn)
  (let ((*documents-left* *max-documents*) (*configurations* (make-hash-table :test 'equal))) (funcall fn)))

(defun find-in-layout (files index) (call-with-documents (lambda () (follow-index files index 0))))

(defun find-in-docker-archive (files)
  (let ((images (few (objects (checked (document files "manifest.json") :array "manifest.json") "manifest.json") "images"))
        (other nil) (seen (make-hash-table :test 'equal)))
    (dolist (image images)
      (let* ((name (or (field image "Config" :string) (error "manifest.json names no configuration")))
             (identity (saying ("~a" name) (with-file (c files name) (identity-of c)))))
        (unless (gethash identity seen)
          (setf (gethash identity seen) t)
          (let* ((octets (saying ("~a" name) (file-octets files name)))
                 (config (handler-case (saying ("~a" name) (check-configuration (parse-document octets))) (no-variant (e) (setf other e) nil))))
            (when config
              ;; Files are named by paths here, not by their contents. What the image is called has to come from them
              (let* ((digests (make-hash-table :test 'equal))
                     (layers (loop for layer in (few (field image "Layers" :strings) "layers")
                                   collect (cons layer (saying ("~a" layer)
                                                         (with-file (c files layer)
                                                           (let ((identity (identity-of c)))
                                                             (or (gethash identity digests)
                                                                 (setf (gethash identity digests) (read-digest (content-stream c)))))))))))
                (return-from find-in-docker-archive
                  (make-found (sha-256 (utf8 (format nil "docker archive~%~a~%~{~a~%~}" (sha-256 octets) (mapcar #'cdr layers))))
                              config (with-diff-ids layers config)))))))))
    (if other (error other) (error "the archive has no image"))))

(defun find-image (files)
  (cond ((has-file-p files "index.json") (find-in-layout files (document files "index.json")))
        ((has-file-p files "manifest.json") (find-in-docker-archive files))
        (t (error "it is neither an OCI image layout (it has no index.json) nor a Docker archive (nor a manifest.json)"))))
