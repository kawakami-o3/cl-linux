;;;; The names of images in registries, read as docker pull reads them (go-linux's oci/registry.go).
(in-package :cl-linux/oci)

;;; tag is a tag, or a digest ("sha256:...") if digest-p.
(defstruct (reference (:constructor make-reference (registry repository tag digest-p))) registry repository tag digest-p)

(defparameter *docker-hub* "registry-1.docker.io")

(defun reference-full (r)
  "The reference in full, the same for all its spellings."
  (format nil "~a/~a~a~a" (reference-registry r) (reference-repository r) (if (reference-digest-p r) "@" ":") (reference-tag r)))

(defun lower-or-digit-p (c) (or (char<= #\a c #\z) (char<= #\0 c #\9)))
(defun alnum-p (c) (or (lower-or-digit-p c) (char<= #\A c #\Z)))

(defun host-p (text)
  "Whether text is a host's name or address (IPv6 in brackets), perhaps with a port: all of a URL that comes from a reference before its path."
  (let* ((bracket (and (plusp (length text)) (char= #\[ (char text 0)) (position #\] text)))
         (colon (position #\: text :start (or bracket 0)))
         (host (subseq text 0 colon)) (port (and colon (subseq text (1+ colon)))))
    (and (or (null port)
             (and (<= 1 (length port) 5) (every (lambda (c) (char<= #\0 c #\9)) port) (<= 1 (parse-integer port) 65535)))
         (if bracket
             (and (= (1+ bracket) (length host)) (> bracket 1)
                  (every (lambda (c) (or (digit-char-p c 16) (find c ":."))) (subseq host 1 bracket)))
             (and (<= 1 (length host) 253)
                  (loop for part in (uiop:split-string host :separator ".")
                        always (and (plusp (length part)) (every (lambda (c) (or (alnum-p c) (char= c #\-))) part)
                                    (alnum-p (char part 0)) (alnum-p (char part (1- (length part)))))))))))

(defun repository-p (text)
  "Whether text is parts between slashes, each words of small letters and digits with one dot, one or two underscores, or dashes between."
  (and (<= 1 (length text) 255)
       (loop for part in (uiop:split-string text :separator "/")
             always (and (plusp (length part)) (lower-or-digit-p (char part 0)) (lower-or-digit-p (char part (1- (length part))))
                         (loop with i = 0 while (< i (length part))
                               always (if (lower-or-digit-p (char part i))
                                          (incf i)
                                          (let ((end (position-if #'lower-or-digit-p part :start i)))
                                            (prog1 (let ((between (subseq part i end))) (or (every (lambda (c) (char= c #\-)) between) (member between '("." "_" "__") :test #'string=)))
                                              (setf i end)))))))))

(defun tag-p (text)
  (and (<= 1 (length text) 128) (every (lambda (c) (or (alnum-p c) (find c "_.-"))) text) (not (find (char text 0) ".-"))))

(defun parse-reference (text)
  "The reference that text is: without a registry one of Docker Hub, there without a name space one of library, without a tag latest."
  (check-type text string)
  (flet ((bad () (error "~s is not an image's name" text)))
    (let* ((at (position #\@ text)) (digest (and at (subseq text (1+ at)))) (name (subseq text 0 at)) (tag nil) (registry *docker-hub*))
      (when digest (handler-case (parse-digest digest) (error () (bad))))
      (let ((colon (position #\: name :from-end t)))
        (when (and colon (> colon (or (position #\/ name :from-end t) -1)))
          (setf tag (subseq name (1+ colon)) name (subseq name 0 colon))
          (unless (tag-p tag) (bad))))
      ;; The first part is a registry if it looks like a host
      (let* ((slash (position #\/ name)) (first (and slash (string-downcase (subseq name 0 slash)))))
        (when (and first (or (find #\. first) (find #\: first) (string= first "localhost")))
          (unless (host-p first) (bad))
          (setf name (subseq name (1+ slash)))
          (unless (member first '("docker.io" "index.docker.io") :test #'string=) (setf registry first))))
      (when (and (string= registry *docker-hub*) (not (find #\/ name))) (setf name (format nil "library/~a" name)))
      (unless (repository-p name) (bad))
      (make-reference registry name (or digest tag "latest") (and digest t)))))
