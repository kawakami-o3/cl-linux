;;;; The JSON documents of images. They are not to be trusted: jzon refuses what is broken, but it can take hours over a number of a
;;;; million digits, or one like 1e999999999. Numbers are looked at before it reads them.
(in-package :cl-linux/oci)

(defconstant +max-document+ (* 8 1024 1024) "How long a document of an image may be")
(defconstant +max-number+ 40 "How many characters a number may have")
(defconstant +max-exponent+ 3 "How many digits its exponent may have")

(defun check-numbers (text)
  "An error if text, which should be JSON, has a number outside its strings that would take long to read."
  (declare (type string text))
  (let ((i 0) (n (length text)))
    (flet ((next () (if (< i n) (char text i) #\Space)))
      (loop while (< i n)
            do (let ((c (next)))
                 (cond ((char= c #\")
                        (incf i)
                        (loop while (and (< i n) (char/= (next) #\")) do (incf i (if (char= (next) #\\) 2 1)))
                        (incf i))
                       ((or (char<= #\0 c #\9) (char= c #\-))
                        (let ((start i) (exponent nil))
                          (loop for c = (next)
                                while (or (char<= #\0 c #\9) (find c "+-.eE"))
                                do (cond ((find c "eE") (setf exponent 0))
                                         ((and exponent (char<= #\0 c #\9)) (incf exponent)))
                                   (incf i)
                                   (when (or (> (- i start) +max-number+) (and exponent (> exponent +max-exponent+)))
                                     (error "a number is too long")))))
                       (t (incf i))))))))

(defun parse-document (octets)
  "The value of a document: a hash table for an object, a vector for an array."
  (let ((text (from-utf8 octets)))
    (check-numbers text)
    (com.inuoe.jzon:parse text)))

(defun checked (value kind name)
  "value if it is of the kind, nil for null; an error that calls it name otherwise."
  (flet ((bad (what) (error "~a is not ~a" name what)))
    (cond ((eq value 'null) nil)
          (t (ecase kind
               (:object (if (hash-table-p value) value (bad "an object")))
               (:string (if (stringp value) value (bad "a string")))
               (:integer (if (integerp value) value (bad "a whole number")))
               (:array (if (and (vectorp value) (not (stringp value))) (coerce value 'list) (bad "an array")))
               (:strings (loop for s in (checked value :array name) collect (or (checked s :string name) ""))))))))

(defun field (object name kind)
  "The value that object has for name, of the kind; nil if there is none, or null."
  (multiple-value-bind (value there) (if object (gethash name object) (values nil nil))
    (and there (checked value kind name))))
