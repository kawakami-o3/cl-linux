;;;; The image that a user names, wherever it is (what go-linux's golinux command does in its own way), and a file of it to keep.
(in-package :cl-linux/oci)

(defun source-path (name)
  "The path that name is, or nil if it is an image's name: a path is written as one (/, ./ or ../ first), or is that of a file, or of an image
   layout's directory. A directory that only happens to have an image's name is none."
  (let ((path (native-path name)))
    (flet ((kind (path) (handler-case (sb-posix:stat-mode (sb-posix:stat path)) (sb-posix:syscall-error () nil))))
      (when (or (member (subseq name 0 (or (position #\/ name) (length name))) '("." "..") :test #'string=)
                (uiop:string-prefix-p "/" name)
                (let ((mode (kind path)))
                  (and mode (or (not (sb-posix:s-isdir mode))
                                (loop for file in '("index.json" "manifest.json") thereis (kind (format nil "~a/~a" path file)))))))
        path))))

(defun erofs-p (path)
  "Whether path is the file of a file system that machines read."
  (handler-case
      (let ((magic (make-array 4 :element-type '(unsigned-byte 8))))
        (with-descriptor (fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
          (and (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd)))
               (= 4 (read-at fd magic 0 4 +erofs-super-at+)) (equalp magic #(#xe2 #xe1 #xf5 #xe0)))))
    (error () nil)))

(defun load-path (path cache-directory)
  (cond ((not (erofs-p path)) (load-image path :cache-directory cache-directory))
        ((image-file-config path) (open-image-file path))
        (t (lerror "linux: image: ~a: it is a file system, but not one of a container's image" path))))

(defun ensure-image (name &key cache-directory)
  "The image that name says, as a file that new-machine takes as :image: that of a path (what load-image takes, or a file that convert-image or
   save-image made), or of the cache (a reference, or an id's first digits as remove-image takes them), or else of its registry. A
   registry is not asked about what the cache has: pull-image gets what the reference names now."
  (let ((path (source-path name)))
    (if path
        (load-path path cache-directory)
        (handler-case (find-cached name cache-directory 12)
          (not-cached (e) (if (uiop:string-prefix-p "sha256:" name) (error e) (pull-image name :cache-directory cache-directory)))
          (damaged (e) (if (damaged-reference-p e) (pull-image name :cache-directory cache-directory) (error e)))))))

(defun fetch-image (name &key cache-directory)
  "As ensure-image, but the image that a reference names now: its registry is asked."
  (let ((path (source-path name)))
    (if path (load-path path cache-directory) (pull-image name :cache-directory cache-directory))))

(defun save-image (image destination &key (if-exists :error))
  "Write a copy of image, what load-image, pull-image or ensure-image returned, to the file destination: machines run on it wherever it is
   taken, without cl-linux/oci. Returns it as open-image-file does. if-exists: :error or :supersede. Who may read it is as for any new file."
  (check-type if-exists (member :error :supersede))
  (let ((native (native-path destination)))
    (saying ("linux: image: save to ~a" native)
      (with-descriptor (fd (sb-posix:open (image-file-path image) sb-posix:o-rdonly))
        (with-new-file (out directory) ("save" native if-exists)
          (let* ((buffer (make-array 1048576 :element-type '(unsigned-byte 8))) (start (image-file-start image)) (left (and start (image-file-size image))))
            (loop for at = (or start 0) then (+ at n) for n = (read-at fd buffer 0 (min (length buffer) (or left (length buffer))) at)
                  until (zerop n) do (write-sequence buffer out :end n) (when left (decf left n))))
          (sb-posix:fchmod (sb-sys:fd-stream-fd out) (logandc2 #o666 (umask))))))
    (open-image-file native)))

(defun umask () (let ((mask (sb-posix:umask #o77))) (sb-posix:umask mask) mask)) ; the system has no way only to look
