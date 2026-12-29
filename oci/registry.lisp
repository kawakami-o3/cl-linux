;;;; Images of registries (the OCI distribution specification; go-linux's oci/registry.go). Only those that everyone may have: nothing here
;;;; takes a password.
(in-package :cl-linux/oci)

(defconstant +max-redirects+ 5)
(defconstant +max-token+ 16384)
(defconstant +max-registry-documents+ 32 "How many manifests and indexes are fetched to find an image: fewer than an archive may have, as each is a request")
(defconstant +tries+ 3)
(defvar *retry-delay* 1 "Seconds before a request is made again, the first time")

(defstruct (registry (:constructor make-registry (reference directory))) reference
  directory                                                    ; for layers while they are converted
  (token nil)
  (documents (make-hash-table :test 'equal))                   ; octets by their SHA-256: the one that the tag names
  (sizes (make-hash-table :test 'equal)))                      ; those of layers, by their SHA-256

(defun registry-url (r kind name)
  (let* ((ref (registry-reference r)) (host (reference-registry ref)))
    (parse-url (format nil "~a://~a/v2/~a/~a/~a" (if (local-host-p host) "http" "https") host (reference-repository ref) kind name))))

(defun call-with-retries (fn)
  (loop for try from 1
        do (handler-case (return (funcall fn))
             (passing-failure (e) (when (>= try +tries+) (error e)) (sleep (* *retry-delay* (expt 2 (1- try))))))))

(defun fail-for-status (status)
  (case status
    ;; Only this one says that something is not there: other variants of an index are looked at then
    (404 (error 'linux-error :message "the registry does not have it" :cause (handler-case (p9-fail :enoent) (cl-linux:errno (e) e))))
    ((401 403) (error "it is not there, or not public (the registry answered ~d)" status))
    (429 (error "the registry limits how much is fetched (it answered 429): try again later"))
    (t (if (or (<= 500 status 599) (= status 408))
           (passing-failure "the registry answered ~d" status)
           (error "the registry answered ~d" status)))))

(defun request (fn url document-p &key accept token (refused #'fail-for-status))
  "Call fn with what reads the body of the answer for url. Redirections are followed, and token, a function, gives a token or nil for
   url's own host alone. refused is called with the status and headers of an answer that is none, and says whether to ask again."
  (let ((here (check-safe url)) (redirects 0))
    (loop
      (block answered
        (multiple-value-bind (status headers)
            (block asked
              (let ((token (and token (same-origin-p here url) (funcall token))))
                (funcall *transport*
                         (lambda (status headers read)
                           (if (= status 200) (return-from request (funcall fn read)) (return-from asked (values status headers))))
                         here (append (and accept (list (cons "Accept" accept))) (and token (list (cons "Authorization" (format nil "Bearer ~a" token)))))
                         document-p)))
          (when (member status '(301 302 303 307 308))
            (when (> (incf redirects) +max-redirects+) (error "the registry redirects too often"))
            (let ((next (check-safe (resolve-url (or (header headers "location") (error "the registry redirects to nowhere")) here))))
              (when (and (string= (url-scheme here) "https") (string= (url-scheme next) "http")) (error "the registry redirects to where there is no TLS"))
              (setf here next)
              (return-from answered)))
          (if (same-origin-p here url) (funcall refused status headers) (fail-for-status status))
          (setf here url redirects 0))))))

(defun read-document (read)
  "All that read reads, which has to be of a document's size."
  (let ((v (make-array 65536 :element-type '(unsigned-byte 8))) (n 0))
    (loop
      (let ((to (funcall read v n (length v))))
        (cond ((> to +max-document+) (error "it is larger than an image's documents are"))
              ((< to (length v)) (return (subseq v 0 to))))
        (setf n to v (replace (make-array (* 2 to) :element-type '(unsigned-byte 8)) v))))))

;;; ---- Tokens ----

(defun challenge-fields (text)
  "An alist of the parameters of an authentication challenge: NAME=VALUE or NAME=\"VALUE\", with \\ before a quote in it, between commas."
  (let ((i 0) (n (length text)) (fields '()))
    (flet ((until (chars) (let ((end (or (position-if (lambda (c) (find c chars)) text :start i) n))) (prog1 (string-trim " 	" (subseq text i end)) (setf i end)))))
      (loop
        (setf i (or (position-if-not (lambda (c) (find c " 	,")) text :start i) (return (nreverse fields))))
        (let ((name (string-downcase (until "=,"))))
          (when (and (< i n) (char= #\= (char text i)))
            (incf i)
            (push (cons name
                        (if (and (< i n) (char= #\" (char text i)))
                            (with-output-to-string (o)
                              (incf i)
                              (loop while (and (< i n) (char/= #\" (char text i)))
                                    do (when (and (char= #\\ (char text i)) (< (1+ i) n)) (incf i))
                                       (write-char (char text i) o) (incf i))
                              (incf i))
                            (until ",")))
                  fields)
            (setf i (min i n))))))))

(defun fetch-token (headers registry)
  "The token for everyone, of the service that an answer with headers from the URL registry names."
  (let* ((bearer "bearer ")
         (fields (loop for (name . value) in headers
                       when (and (string= name "www-authenticate") (uiop:string-prefix-p bearer (string-downcase value)))
                         return (challenge-fields (subseq value (length bearer)))
                       finally (error "the registry wants a password: only images for everyone can be fetched")))
         (realm (or (header fields "realm") (error "the registry names no token service")))
         (url (parse-url (format nil "~a~:[?~;&~]~{~a~^&~}" realm (find #\? realm)
                                 (loop for name in '("service" "scope") for value = (header fields name)
                                       when (and value (string/= value "")) collect (format nil "~a=~a" name (url-encoded value))))))
         (answer (saying ("the registry's token service")
                   ;; Or one elsewhere could have programs of this computer asked, and would be given what they answer
                   (unless (or (string= (url-scheme url) "https") (string= (url-scheme registry) "http"))
                     (error "~a would be talked to without TLS" (url-host url)))
                   (checked (parse-document (call-with-retries (lambda () (request #'read-document url t
                                                                                          ;; A 404 of its own does not say that an image is not there
                                                                                          :refused (lambda (status headers)
                                                                                                     (declare (ignore headers))
                                                                                                     (if (>= status 500) (fail-for-status status) (error "it answered ~d" status))))))) :object "the answer")))
         (token (flet ((of (name) (let ((s (field answer name :string))) (and s (string/= s "") s)))) (or (of "token") (of "access_token") (error "the registry's token service gave no token")))))
    (unless (and (<= (length token) +max-token+) (plain-text-p token)) (error "the registry's token service gave no proper token"))
    token))

(defun ask (r fn url document-p &optional accept)
  "request, with a token once the registry wants one. Tokens last for minutes: one that has run out is renewed, once a request."
  (call-with-retries
   (lambda ()
     (let ((renewed nil))
       (request fn url document-p :accept accept :token (lambda () (registry-token r))
                                  :refused (lambda (status headers)
                                             (when (or (/= status 401) renewed) (fail-for-status status))
                                             (setf renewed t (registry-token r) (fetch-token headers url))))))))

;;; ---- Documents and layers ----

(defparameter *manifest-types*
  (format nil "~{application/vnd.~a+json~^, ~}" '("oci.image.index.v1" "docker.distribution.manifest.list.v2" "oci.image.manifest.v1" "docker.distribution.manifest.v2")))

(defun fetch-document (r kind name)
  (ask r #'read-document (registry-url r kind name) t (and (string= kind "manifests") *manifest-types*)))

(defmethod document-octets ((r registry) hex manifest-p)
  (or (gethash hex (registry-documents r)) (fetch-document r (if manifest-p "manifests" "blobs") (format nil "sha256:~a" hex))))

(defmethod note-size ((r registry) hex size) (setf (gethash hex (registry-sizes r)) size))

(defmethod call-with-file (fn (r registry) name)
  "The layer name is fetched into a file without a name. It is whole then, and one that breaks off is fetched again without the others."
  (let* ((hex (subseq name (length (blob-name "")))) (size (gethash hex (registry-sizes r))) (file nil)
         (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (unless (and size (>= size 0)) (error "the manifest does not say how large it is"))
    (flet ((forget () (when file (close (shiftf file nil) :abort t))))
      (unwind-protect
           (progn
             (ask r (lambda (read)
                      (forget)
                      (sb-sys:without-interrupts (setf file (open-nameless-file (registry-directory r))))
                      (let ((n 0))
                        (loop (let ((to (funcall read buffer 0 (length buffer))))
                                (when (> (incf n to) size) (error "it is larger than the manifest says"))
                                (write-sequence buffer file :end to)
                                (when (< to (length buffer)) (return))))
                        (when (< n size) (error "it is smaller than the manifest says"))
                        (finish-output file)))
                  (registry-url r "blobs" (format nil "sha256:~a" hex)) nil)
             (funcall fn (make-content (sb-sys:fd-stream-fd file) 0 size)))
        (forget)))))

(defun find-in-registry (r have)
  "The image that r's reference names. have is asked, with its key, whether the rest of it is needed."
  (let* ((ref (registry-reference r)) (tag (reference-tag ref))
         (digest (if (reference-digest-p ref)
                     tag
                     (let* ((octets (fetch-document r "manifests" tag)) (hex (sha-256 octets)))
                       (setf (gethash hex (registry-documents r)) octets)
                       (format nil "sha256:~a" hex)))))
    (let ((*have* have)) (find-by-digest r digest))))

(defun find-by-digest (r digest)
  (let ((*max-documents* +max-registry-documents+)) (call-with-documents (lambda () (follow-digest r digest 0)))))

(defun pull-image (name &key cache-directory)
  "The image called name in a registry (\"alpine:3.22\", \"ghcr.io/owner/name:tag\", \"registry.example.com:5000/name@sha256:...\") as a file that
   new-machine takes as :image. Names are read as docker pull reads them. The registry is asked each time which image it is; its layers are
   fetched and converted if the cache does not have it: see load-image. The image has to be public. Needs the program curl."
  (saying ("linux: image: ~a" name)
    (let* ((reference (parse-reference name)) (directory (cache-directory cache-directory)) (registry (make-registry reference directory))
           (found (find-in-registry registry (lambda (key) (converted-p (cached-file directory key) key))))
           (key (found-key found)))
      ;; Not by the name again: it may mean another image by now
      (flet ((whole () (if (found-config found) found (setf found (find-by-digest registry (format nil "sha256:~a" key))))))
        (prog1 (use-cached directory key (lambda (file) (convert registry (whole) file :supersede)))
          (remember directory reference name key))))))
