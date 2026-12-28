;;;; Loaded, unchanged, by both Lisps: SBCL on the host and Modus in the guest.

(defun fact (n)
  (if (< n 2) 1 (* n (ask-the-other-lisp (- n 1)))))

;;; The rest is the wire between them, and what is printed.
(defvar *wire*)                         ; a stream to the other Lisp
(defvar *top* 6)                        ; the first call's argument

(defun send (kind value)
  (let ((*print-pretty* nil))           ; one message is one line, however long
    (format *wire* "~s~%" (list kind value)))
  (finish-output *wire*))

(defun say (n control &rest args)
  (let* ((name (lisp-implementation-type))
         (host (string= name "SBCL"))
         (line (format nil "~a[~d;1m~5a~a[0m | ~a~?" (code-char 27) (if host 36 33) name (code-char 27) ; cyan, yellow
                       (make-string (* 2 (- *top* n)) :initial-element #\Space) control args)))
    ;; The guest's own output would come by another way than the wire, and could be late. The host prints both.
    (if host (write-line line) (send :say line))
    (finish-output)))

(defun answer (n)
  (say n "(fact ~d)" n)
  (let ((v (fact n)))
    (say n "=> ~d" v)
    v))

(defun converse ()
  "Do what the other Lisp asks, until it gives its answer: return that."
  (loop (destructuring-bind (kind value) (read-from-string (read-line *wire*))
          (ecase kind
            (:fact (send :is (answer value)))
            (:say (write-line value) (finish-output))
            (:is (return value))))))

(defun ask-the-other-lisp (n)
  (send :fact n)
  (converse))
