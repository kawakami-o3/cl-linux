;;;; Reading and writing tar archives (POSIX ustar and PAX; GNU long names L/K are also read).
;;;; Used by CopyTo / CopyFrom (which, like docker cp, pass tar to and from the guest) and their tests.
;;;; Archives are handled as byte vectors: tar-read turns bytes into a list of entries, tar-write a list of
;;;; entries into bytes.
(in-package :cl-linux)

(defconstant +tar-block+ 512)

;;; typeflag is a character: #\0 regular file, #\1 hard link, #\2 symbolic link, #\3 #\4 device,
;;; #\5 directory, #\6 FIFO.
(defstruct (tar-entry (:conc-name te-))
  (name "" :type string)
  (typeflag #\0)
  (mode 0) (uid 0) (gid 0)
  (size 0) (mtime 0)
  (linkname "" :type string)
  (uname "" :type string) (gname "" :type string)
  (devmajor 0) (devminor 0)
  (content nil))

(define-condition tar-error (error)
  ((message :initarg :message :reader tar-error-message))
  (:report (lambda (c s) (format s "tar: ~a" (tar-error-message c)))))

(defun tar-fail (fmt &rest args) (error 'tar-error :message (apply #'format nil fmt args)))

(defun from-utf8 (bytes &optional (start 0) (end (length bytes)))
  (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\?) :start start :end end))

;;; ---- Reading ----

(defun tar-field-string (b start len)
  (let ((end (or (position 0 b :start start :end (+ start len)) (+ start len))))
    (from-utf8 b start end)))

(defun tar-field-number (b start len)
  "Octal (terminated by space and NUL), or base-256 (GNU) if the top bit is set."
  (let ((first (aref b start)))
    (if (logbitp 7 first)
        (let ((n (logand first #x7f)))
          (when (logbitp 6 first) (tar-fail "negative number in header"))
          (loop for i from (1+ start) below (+ start len) do (setf n (logior (ash n 8) (aref b i))))
          n)
        (let ((n 0) (seen nil))
          (loop for i from start below (+ start len)
                for c = (aref b i)
                do (cond ((<= 48 c 55) (setf n (+ (* n 8) (- c 48)) seen t))
                         ((or (= c 0) (= c 32)) (when seen (return)))
                         (t (tar-fail "bad number field"))))
          n))))

(defun tar-checksum (b start)
  (let ((sum 0))
    (dotimes (i +tar-block+ sum)
      (incf sum (if (<= 148 i 155) 32 (aref b (+ start i)))))))

(defun parse-pax (b start end)
  "Turn PAX records (a sequence of \"length key=value\\n\") into an alist."
  (let ((out nil) (i start))
    (loop while (< i end)
          do (let* ((sp (or (position 32 b :start i :end end) (tar-fail "bad pax record")))
                    (len (parse-integer (from-utf8 b i sp)))
                    (rec-end (+ i len))
                    (eq (position 61 b :start (1+ sp) :end rec-end)))
               (when (or (< len 1) (> rec-end end) (null eq) (/= (aref b (1- rec-end)) 10))
                 (tar-fail "bad pax record"))
               (push (cons (from-utf8 b (1+ sp) eq) (from-utf8 b (1+ eq) (1- rec-end))) out)
               (setf i rec-end)))
    (nreverse out)))

(defun pax-integer (s)
  "A PAX number (mtime may have a fraction; truncate to whole seconds)."
  (let ((dot (position #\. s)))
    (parse-integer s :end dot)))

(defun tar-read (bytes &key (content t))
  "Turn an archive given as bytes into a list of tar-entry. If content is true, also store the
   contents in te-content."
  (declare (type octets bytes))
  (let ((pos 0) (out nil) (pax nil) (long-name nil) (long-link nil) (global nil))
    (flet ((body (size)
             (when (> (+ pos size) (length bytes)) (tar-fail "truncated archive"))
             (prog1 (subseq bytes pos (+ pos size))
               (incf pos (* +tar-block+ (ceiling size +tar-block+))))))
      (loop
        (when (> (+ pos +tar-block+) (length bytes))
          (if (= pos (length bytes)) (return) (tar-fail "truncated archive")))
        (when (every #'zerop (subseq bytes pos (+ pos +tar-block+)))
          (return))
        (let* ((h pos)
               (sum (tar-field-number bytes (+ h 148) 8)))
          (unless (= sum (tar-checksum bytes h)) (tar-fail "bad header checksum at ~d" h))
          (incf pos +tar-block+)
          (let* ((flag (code-char (aref bytes (+ h 156))))
                 (size (tar-field-number bytes (+ h 124) 12))
                 (ustar (and (= (aref bytes (+ h 257)) 117) ; "ustar"
                             (string= (tar-field-string bytes (+ h 257) 5) "ustar"))))
            (case flag
              (#\x (let ((p (body size))) (setf pax (append pax (parse-pax p 0 (length p))))))
              (#\g (let ((p (body size))) (setf global (append global (parse-pax p 0 (length p))))))
              (#\L (let ((p (body size))) (setf long-name (tar-field-string p 0 (length p)))))
              (#\K (let ((p (body size))) (setf long-link (tar-field-string p 0 (length p)))))
              (t
               (let* ((name (tar-field-string bytes h 100))
                      (prefix (if ustar (tar-field-string bytes (+ h 345) 155) ""))
                      (e (make-tar-entry
                          :name (if (and (plusp (length prefix)) (= (aref bytes (+ h 263)) 48))
                                    (concatenate 'string prefix "/" name)
                                    name)
                          :typeflag (if (char= flag (code-char 0)) #\0 flag)
                          :mode (tar-field-number bytes (+ h 100) 8)
                          :uid (tar-field-number bytes (+ h 108) 8)
                          :gid (tar-field-number bytes (+ h 116) 8)
                          :size size
                          :mtime (tar-field-number bytes (+ h 136) 12)
                          :linkname (tar-field-string bytes (+ h 157) 100)
                          :uname (if ustar (tar-field-string bytes (+ h 265) 32) "")
                          :gname (if ustar (tar-field-string bytes (+ h 297) 32) "")
                          :devmajor (if ustar (tar-field-number bytes (+ h 329) 8) 0)
                          :devminor (if ustar (tar-field-number bytes (+ h 337) 8) 0))))
                 (when long-name (setf (te-name e) long-name))
                 (when long-link (setf (te-linkname e) long-link))
                 (loop for (k . v) in (append global pax)
                       do (cond ((string= k "path") (setf (te-name e) v))
                                ((string= k "linkpath") (setf (te-linkname e) v))
                                ((string= k "size") (setf (te-size e) (pax-integer v)))
                                ((string= k "uid") (setf (te-uid e) (pax-integer v)))
                                ((string= k "gid") (setf (te-gid e) (pax-integer v)))
                                ((string= k "mtime") (setf (te-mtime e) (pax-integer v)))
                                ((string= k "uname") (setf (te-uname e) v))
                                ((string= k "gname") (setf (te-gname e) v))))
                 (setf pax nil long-name nil long-link nil)
                 ;; only regular files have contents (size of links and directories is ignored, as in Go)
                 (let ((n (if (member (te-typeflag e) '(#\1 #\2 #\3 #\4 #\5 #\6)) 0 (te-size e))))
                   (setf (te-size e) n)
                   (let ((c (body n))) (when content (setf (te-content e) c))))
                 (push e out))))))))
    (nreverse out)))

;;; ---- Writing ----

(defun put-string (b start len s)
  (let ((o (utf8 s)))
    (when (> (length o) len) (tar-fail "~s does not fit a ~d-byte field" s len))
    (replace b o :start1 start)))

(defun put-octal (b start len n)
  "len-1 octal digits followed by NUL."
  (let ((s (format nil "~v,'0o" (1- len) n)))
    (when (> (length s) (1- len)) (tar-fail "~d does not fit a ~d-byte field" n len))
    (replace b (utf8 s) :start1 start)
    (setf (aref b (+ start len -1)) 0)))

(defun octal-fits (n len) (< -1 n (expt 8 (1- len))))

(defun split-ustar-name (name)
  "(values prefix name) if the name can be split into ustar prefix and name, otherwise nil."
  (let ((o (utf8 name)))
    (cond ((<= (length o) 100) (values "" name))
          ((> (length o) 256) nil)
          (t (loop for i from (min 155 (1- (length o))) downto 1
                   when (and (= (aref o i) 47) (<= (- (length o) i 1) 100) (plusp (- (length o) i 1)))
                     do (return (values (from-utf8 o 0 i) (from-utf8 o (1+ i)))))))))

(defun pax-record (key value)
  (let* ((body (format nil " ~a=~a~%" key value))
         (blen (length (utf8 body)))
         (len (+ blen (length (princ-to-string blen)))))
    ;; if the number of digits of the length grows, the length itself changes
    (when (/= (length (princ-to-string len)) (length (princ-to-string blen)))
      (setf len (+ blen (length (princ-to-string len)))))
    (format nil "~d~a" len body)))

(defun header-block (e name prefix linkname size flag)
  (let ((b (make-array +tar-block+ :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-string b 0 100 name)
    (put-octal b 100 8 (logand (te-mode e) #o7777777))
    (put-octal b 108 8 (if (octal-fits (te-uid e) 8) (te-uid e) 0))
    (put-octal b 116 8 (if (octal-fits (te-gid e) 8) (te-gid e) 0))
    (put-octal b 124 12 size)
    (put-octal b 136 12 (if (octal-fits (te-mtime e) 12) (te-mtime e) 0))
    (setf (aref b 156) (char-code flag))
    (put-string b 157 100 linkname)
    (replace b (utf8 "ustar") :start1 257)
    (replace b (utf8 "00") :start1 263)
    (put-string b 265 32 (if (<= (length (utf8 (te-uname e))) 32) (te-uname e) ""))
    (put-string b 297 32 (if (<= (length (utf8 (te-gname e))) 32) (te-gname e) ""))
    (put-octal b 329 8 (te-devmajor e))
    (put-octal b 337 8 (te-devminor e))
    (put-string b 345 155 prefix)
    (replace b (utf8 "        ") :start1 148)
    (let ((sum (tar-checksum b 0)))
      (put-octal b 148 7 sum)
      (setf (aref b 155) 32))
    b))

(defun tar-write-entry (out e)
  "Append the header and contents of e to out (an adjustable byte array)."
  (let* ((content (or (te-content e) (make-array 0 :element-type '(unsigned-byte 8))))
         (size (if (member (te-typeflag e) '(#\1 #\2 #\3 #\4 #\5 #\6)) 0 (length content)))
         (records nil))
    (multiple-value-bind (prefix name) (split-ustar-name (te-name e))
      (unless name
        (push (pax-record "path" (te-name e)) records)
        (setf prefix "" name (let ((o (utf8 (te-name e)))) (from-utf8 o 0 (min 100 (length o))))))
      (let ((link (te-linkname e)))
        (when (> (length (utf8 link)) 100)
          (push (pax-record "linkpath" link) records)
          (setf link ""))
        (unless (octal-fits size 12) (push (pax-record "size" size) records))
        (unless (octal-fits (te-uid e) 8) (push (pax-record "uid" (te-uid e)) records))
        (unless (octal-fits (te-gid e) 8) (push (pax-record "gid" (te-gid e)) records))
        (unless (octal-fits (te-mtime e) 12) (push (pax-record "mtime" (te-mtime e)) records))
        (when (> (length (utf8 (te-uname e))) 32) (push (pax-record "uname" (te-uname e)) records))
        (when (> (length (utf8 (te-gname e))) 32) (push (pax-record "gname" (te-gname e)) records))
        (when records
          (let* ((body (utf8 (apply #'concatenate 'string (nreverse records))))
                 (pe (make-tar-entry :name "" :mode #o644)))
            (append-octets out (header-block pe "PaxHeader" "" "" (length body) #\x))
            (append-padded out body)))
        (append-octets out (header-block e name prefix link (if (octal-fits size 12) size 0) (te-typeflag e)))
        (when (plusp size) (append-padded out content))))))

(defun append-octets (out bytes &optional (zeros 0))
  "Append bytes followed by zeros zero bytes to out."
  (let* ((n (length bytes)) (fill (fill-pointer out)) (need (+ fill n zeros)))
    (when (> need (array-dimension out 0))
      (setf out (adjust-array out (max need (* 2 (array-dimension out 0))))))
    (setf (fill-pointer out) need)
    (replace out bytes :start1 fill)
    (fill out 0 :start (+ fill n))
    out))

(defun append-padded (out bytes)
  (append-octets out bytes (mod (- (length bytes)) +tar-block+)))

(defun tar-write (entries)
  "Turn a list of entries into an archive (bytes). Two empty blocks are placed at the end."
  (let ((out (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (e entries) (tar-write-entry out e))
    (append-octets out #() (* 2 +tar-block+))
    (coerce out 'octets)))

;;; Constructors used in tests (same shape as File / Dir / Symlink / Hardlink / Owned in go-linux's ocitest)
(defun tar-file (name content mode &key (uid 0) (gid 0))
  (let ((c (if (stringp content) (utf8 content) content)))
    (make-tar-entry :name name :typeflag #\0 :mode mode :uid uid :gid gid :size (length c) :content c)))
(defun tar-dir (name mode) (make-tar-entry :name name :typeflag #\5 :mode mode))
(defun tar-symlink (name target) (make-tar-entry :name name :typeflag #\2 :mode #o777 :linkname target))
(defun tar-hardlink (name target) (make-tar-entry :name name :typeflag #\1 :mode #o644 :linkname target))
