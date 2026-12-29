;;;; Requests over HTTP, which the program curl makes: it has the system's certificates, its settings for proxies and all versions of TLS,
;;;; and no library of Lisp's does without OpenSSL or changes to all of the user's Lisp.
(in-package :cl-linux/oci)

(define-condition passing-failure (linux-error) () (:documentation "A request failed in a way that may not happen again."))
(defun passing-failure (fmt &rest args) (error 'passing-failure :message (format nil "~?" fmt args)))

;;; ---- URLs ----

(defstruct (url (:constructor make-url (scheme host path))) scheme host path) ; host: with its port. path: with what follows it

(defun plain-text-p (text &optional (also ""))
  "Whether text can stand in quotes in curl's configuration: ASCII that is seen, without quotes and backslashes."
  (every (lambda (c) (or (and (char< #\Space c (code-char 127)) (not (find c "\"\\"))) (find c also))) text))

(defun parse-url (text)
  "The URL text, one of https or http. No user is let through in it. An error does not quote it: a signature may be in it."
  (let* ((colon (search "://" text)) (scheme (and colon (string-downcase (subseq text 0 colon)))))
    (unless (and (member scheme '("https" "http") :test #'equal) (plain-text-p text)) (error "an address is not one of https"))
    (let* ((start (+ colon 3)) (end (or (position-if (lambda (c) (find c "/?#")) text :start start) (length text))) (host (string-downcase (subseq text start end)))
           (path (subseq text end (position #\# text :start end))) (default (if (string= scheme "https") ":443" ":80")))
      (unless (host-p host) (error "an address has no proper host"))
      ;; So that hosts can be compared
      (when (uiop:string-suffix-p host default) (setf host (subseq host 0 (- (length host) (length default)))))
      (make-url scheme host (if (and (plusp (length path)) (char= #\/ (char path 0))) path (format nil "/~a" path))))))

(defun url-text (u) (format nil "~a://~a~a" (url-scheme u) (url-host u) (url-path u)))

(defun same-origin-p (a b) (and (string= (url-scheme a) (url-scheme b)) (string= (url-host a) (url-host b))))

(defun local-host-p (host)
  "Whether it is this computer: then its registry is talked to without TLS, and never by a proxy."
  (and (member (subseq host 0 (position #\: host :start (or (position #\] host) 0))) '("localhost" "127.0.0.1" "[::1]") :test #'string=) t))

(defun resolve-url (text from)
  "The URL that text, which an answer from the URL from has, leads to."
  (flet ((starts (prefix) (uiop:string-prefix-p prefix text))
         (at-host (path) (parse-url (format nil "~a://~a~a" (url-scheme from) (url-host from) path))))
    (let* ((path (url-path from)) (bare (subseq path 0 (position #\? path))) (first (position-if (lambda (c) (find c "/?#")) text)))
      (cond ((starts "//") (parse-url (format nil "~a:~a" (url-scheme from) text)))
            ((starts "/") (at-host text))
            ((starts "?") (at-host (concatenate 'string bare text)))
            ;; A scheme: a colon before all that ends one
            ((let ((colon (position #\: text))) (and colon (< colon (or first (length text))))) (parse-url text))
            (t (at-host (concatenate 'string (subseq bare 0 (1+ (position #\/ bare :from-end t))) text)))))))

(defun check-safe (url)
  "url, which has to be one of https, or of this computer."
  (unless (or (string= (url-scheme url) "https") (local-host-p (url-host url))) (error "~a would be talked to without TLS" (url-host url)))
  url)

(defun url-encoded (text)
  (with-output-to-string (o)
    (loop for b across (utf8 text) for c = (code-char b)
          do (if (or (alnum-p c) (find c "-._~")) (write-char c o) (format o "%~2,'0X" b)))))

;;; ---- curl ----

(defconstant +max-headers+ 65536)
(defconstant +document-seconds+ 120 "How long a document may take")
(defparameter *passing-codes* '(5 6 7 16 18 28 35 52 55 56 92)
  "What curl ends with when a name is not found or a connection is not made, breaks, or stands still")

(defun curl-settings (url headers document-p)
  "curl's configuration for a request. It is given on the standard input: other users can see a program's arguments."
  (with-output-to-string (o)
    (flet ((setting (name &optional value) (format o "~a~@[ = \"~a\"~]~%" name value)))
      (setting "url" (url-text url))
      (setting "proto" (format nil "=~a" (url-scheme url)))
      (when (local-host-p (url-host url)) (setting "noproxy" "*"))
      (loop for (name . value) in headers
            do (unless (plain-text-p value " ") (error "a header has characters that it must not have"))
               (setting "header" (format nil "~a: ~a" name value)))
      (setting "user-agent" "cl-linux")
      (dolist (name '("silent" "show-error" "globoff" "include" "suppress-connect-headers")) (setting name))
      (format o "connect-timeout = 30~%speed-time = 60~%speed-limit = ~d~%~@[max-time = ~d~%~]" (if document-p 1 1024) (and document-p +document-seconds+)))))

(defun without-users (text)
  "text without the name and password that a URL in it, a proxy's, may have."
  (let* ((start (search "://" text)) (end (position #\@ text :from-end t)))
    (if (and start end (< start end)) (format nil "~a://...~a" (subseq text 0 start) (subseq text end)) text)))

(defun check-ended (process)
  "An error unless curl has ended well."
  (sb-ext:process-wait process)
  (let ((code (sb-ext:process-exit-code process)))
    (unless (and (eq :exited (sb-ext:process-status process)) (eql 0 code))
      (let* ((line (or (ignore-errors (read-line (sb-ext:process-error process) nil)) ""))
             (said (let ((s (without-users (remove-if-not #'graphic-char-p line)))) (subseq s 0 (min 300 (length s))))))
        (cond ((not (eq :exited (sb-ext:process-status process))) (error "curl was killed"))
              ((member code *passing-codes*) (passing-failure "~a" said))
              ((member code '(2 26)) (error "curl does not take its settings: it may be too old. ~a" said))
              (t (error "~a" (if (string= said "") (format nil "curl ended with ~d" code) said))))))))

(defun read-head (stream process)
  "The status and the headers, an alist with names in small letters, of the answer that starts in stream."
  (let ((left +max-headers+))
    (flet ((line ()
             (let ((o (make-string-output-stream)))
               (loop (let ((b (read-byte stream nil)))
                       (cond ((null b) (check-ended process) (passing-failure "the answer has ended early"))
                             ((minusp (decf left)) (error "the answer's headers are too long"))
                             ((= b 10) (return (string-right-trim '(#\Return) (get-output-stream-string o))))
                             (t (write-char (code-char b) o))))))))
      (loop
        (let* ((first (line)) (space (position #\Space first))
               (status (or (and (uiop:string-prefix-p "HTTP/" first) space (>= (length first) (+ space 4)) (parse-integer first :start (1+ space) :end (+ space 4) :junk-allowed t))
                           (error "the answer is not one of HTTP")))
               (headers (loop for l = (line) until (string= l "")
                              for colon = (position #\: l)
                              when colon collect (cons (string-downcase (subseq l 0 colon)) (string-trim '(#\Space #\Tab) (subseq l (1+ colon)))))))
          ;; Those before the answer itself
          (unless (<= 100 status 199) (return (values status headers))))))))

(defun call-with-curl (fn url headers document-p)
  (let ((process nil))
    (unwind-protect
         (progn
           (let ((settings (curl-settings url headers document-p)))
             (handler-case (sb-sys:without-interrupts
                             (setf process (sb-ext:run-program "curl" '("-q" "--config" "-") :search t :wait nil :input :stream :output :stream :error :stream
                                                               :external-format :latin-1)))
               (error (e) (error "images of registries need the program curl: ~a" e)))
             ;; If it has ended already, how it did tells more
             (handler-case (progn (write-string settings (sb-ext:process-input process)) (close (sb-ext:process-input process))) (stream-error () nil)))
           (let ((stream (sb-ext:process-output process)))
             (multiple-value-bind (status headers) (read-head stream process)
               (funcall fn status headers
                        (lambda (buffer start end)
                          (let ((to (read-sequence buffer stream :start start :end end)))
                            (when (< to end) (check-ended process))
                            to))))))
      ;; Another interrupt has to wait until all is closed; it is not long, as curl is killed
      (when process
        (sb-sys:without-interrupts
          (when (sb-ext:process-alive-p process) (ignore-errors (sb-ext:process-kill process 9)))
          (sb-ext:process-wait process)
          (ignore-errors (close (sb-ext:process-input process) :abort t))
          (ignore-errors (sb-ext:process-close process)))))))

(defvar *transport* 'call-with-curl
  "What makes a request, with GET: a function of a function, a url, an alist of headers, and whether a document is wanted (not a layer). It calls
   the function with the answer's status, headers, and a function that reads the body: of a buffer, a start and an end, which returns the
   position it came to, before the end only at the body's end, and fails if the body is not whole.")

(defun header (headers name) (cdr (assoc name headers :test #'string=)))
