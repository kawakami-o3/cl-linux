;;;; Reading and writing tar archives (POSIX ustar and PAX; GNU long names L/K are also read).
;;;; Used by CopyTo / CopyFrom (which, like docker cp, pass tar to and from the guest) and their tests.
;;;; tar-read turns an archive given as octets into a list of entries, and tar-write a list of entries into octets.
;;;; map-tar goes over an archive of any size as it is read: the layers of a container's image.
(in-package :cl-linux)

(defconstant +tar-block+ 512)

;;; typeflag is a character: #\0 regular file, #\1 hard link, #\2 symbolic link, #\3 #\4 device,
;;; #\5 directory, #\6 FIFO.
(defstruct (tar-entry (:conc-name te-))
  (name "" :type string)
  (typeflag #\0)
  (mode 0) (uid 0) (gid 0)
  (size 0) (mtime 0) (mtime-ns 0)
  (linkname "" :type string)
  (uname "" :type string) (gname "" :type string)
  (devmajor 0) (devminor 0)
  (xattrs nil)           ; extended attributes: an alist of names and octets
  (content nil))

(define-condition tar-error (error)
  ((message :initarg :message :reader tar-error-message))
  (:report (lambda (c s) (format s "tar: ~a" (tar-error-message c)))))

(defun tar-fail (fmt &rest args) (error 'tar-error :message (apply #'format nil fmt args)))

(defun from-utf8 (bytes &optional (start 0) (end (length bytes)))
  (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\?) :start start :end end))

(defun from-latin-1 (octets) (map 'string #'code-char octets))
(defun to-latin-1 (string) (map 'octets #'char-code string))

;;; ---- Reading ----

(defun tar-field-string (b start len)
  (let ((end (or (position 0 b :start start :end (+ start len)) (+ start len))))
    (from-utf8 b start end)))

(defun tar-field-number (b start len &key signed)
  "Octal (terminated by space and NUL), or base-256 (GNU) if the top bit is set, which may be negative if signed."
  (let ((first (aref b start)))
    (if (logbitp 7 first)
        (let ((n (logand first #x7f)))
          (loop for i from (1+ start) below (+ start len) do (setf n (logior (ash n 8) (aref b i))))
          (when (logbitp 6 first)
            (unless signed (tar-fail "negative number in header"))
            (decf n (ash 1 (1- (* 8 len)))))
          n)
        (let ((n 0) (seen nil))
          (loop for i from start below (+ start len)
                for c = (aref b i)
                do (cond ((<= 48 c 55) (setf n (+ (* n 8) (- c 48)) seen t))
                         ((or (= c 0) (= c 32)) (when seen (return)))
                         (t (tar-fail "bad number field"))))
          n))))

(defun tar-checksum (b start)
  "The sum of a header's octets; and as some old programs made it, of signed ones."
  (let ((sum 0) (signed 0))
    (dotimes (i +tar-block+ (values sum signed))
      (let ((x (if (<= 148 i 155) 32 (aref b (+ start i))))) (incf sum x) (incf signed (if (> x 127) (- x 256) x))))))

(defun digits (s &optional (start 0) (end (length s)))
  "The number that s, digits and nothing else, says; nil otherwise."
  (and (< start end (+ start 40)) (loop for i from start below end always (char<= #\0 (char s i) #\9))
       (parse-integer s :start start :end end)))

(defun parse-pax (b)
  "Turn PAX records (a sequence of \"length key=value\\n\") into an alist of keys, with a character for each octet, and the
   octets of their values. Of several records with a key the last holds."
  (let ((found (make-hash-table :test 'equal)) (i 0) (end (length b)))
    (flet ((bad () (tar-fail "bad pax record")))
      (loop while (< i end)
            do (let* ((sp (or (position 32 b :start i :end (min end (+ i 20))) (bad)))
                      (len (or (digits (from-latin-1 (subseq b i sp))) (bad)))
                      (rec-end (+ i len)))
                 (unless (< (1+ sp) rec-end (1+ end)) (bad))
                 (let ((eq (position 61 b :start (1+ sp) :end rec-end)))
                   (when (or (null eq) (= eq (1+ sp)) (/= (aref b (1- rec-end)) 10)) (bad))
                   (setf (gethash (from-latin-1 (subseq b (1+ sp) eq)) found) (subseq b (1+ eq) (1- rec-end))
                         i rec-end)))))
    (loop for key being the hash-keys of found using (hash-value value) collect (cons key value))))

(defun pax-integer (octets) (or (digits (from-latin-1 octets)) (tar-fail "bad number in a pax record")))

(defun pax-time (octets)
  "A PAX time, which may be negative and have a fraction: whole seconds, rounded down, and the nanoseconds since."
  (let* ((s (from-latin-1 octets)) (minus (and (plusp (length s)) (char= (char s 0) #\-))) (start (if minus 1 0))
         (dot (or (position #\. s) (length s)))
         (seconds (or (digits s start dot) (tar-fail "bad time in a pax record")))
         (fraction (subseq s (min (length s) (1+ dot))))
         (nine (subseq fraction 0 (min 9 (length fraction))))
         (ns (cond ((notevery (lambda (c) (char<= #\0 c #\9)) fraction) (tar-fail "bad time in a pax record"))
                   ((string= nine "") 0)
                   (t (* (digits nine) (expt 10 (- 9 (length nine))))))))
    (cond ((not minus) (values seconds ns))
          ((zerop ns) (values (- seconds) 0))
          (t (values (- -1 seconds) (- 1000000000 ns))))))

(defconstant +max-tar-extra+ (* 1024 1024) "How long what describes an entry (a PAX header, a long name) may be")
(defparameter *xattr-record* "SCHILY.xattr.")

(defun apply-pax (e records decode)
  (loop for (k . v) in records
        do (flet ((is (name) (string= k name))
                  (text (v decode) (when (find 0 v) (tar-fail "a NUL in a pax record")) (funcall decode v)))
             (cond ((and (> (length k) (length *xattr-record*)) (string= *xattr-record* k :end2 (length *xattr-record*)))
                    (push (cons (funcall decode (to-latin-1 (subseq k (length *xattr-record*)))) v) (te-xattrs e)))
                   ((and (>= (length k) 10) (string= "GNU.sparse" k :end2 10)) (tar-fail "~a is a sparse file" (te-name e)))
                   ;; An empty value takes those before it back: the header's own holds
                   ((zerop (length v)))
                   ((is "path") (setf (te-name e) (text v decode)))
                   ((is "linkpath") (setf (te-linkname e) (text v decode)))
                   ((is "size") (setf (te-size e) (pax-integer v)))
                   ((is "uid") (setf (te-uid e) (pax-integer v)))
                   ((is "gid") (setf (te-gid e) (pax-integer v)))
                   ((is "mtime") (setf (values (te-mtime e) (te-mtime-ns e)) (pax-time v)))
                   ((is "uname") (setf (te-uname e) (text v #'from-utf8)))
                   ((is "gname") (setf (te-gname e) (text v #'from-utf8)))))))

(defun header-entry (b decode)
  "The entry that the header block b describes by itself."
  (flet ((text (start len) (funcall decode (subseq b start (or (position 0 b :start start :end (+ start len)) (+ start len)))))
         (number (start len) (tar-field-number b start len)))
    (let* ((ustar (string= (tar-field-string b 257 5) "ustar"))
           (name (text 0 100)) (prefix (if (and ustar (= (aref b 263) 48)) (text 345 155) "")))
      (make-tar-entry :name (if (plusp (length prefix)) (concatenate 'string prefix "/" name) name)
                      :typeflag (code-char (aref b 156))
                      :mode (number 100 8) :uid (number 108 8) :gid (number 116 8) :size (number 124 12)
                      :mtime (tar-field-number b 136 12 :signed t) :linkname (text 157 100)
                      :uname (if ustar (tar-field-string b 265 32) "") :gname (if ustar (tar-field-string b 297 32) "")
                      :devmajor (if ustar (number 329 8) 0) :devminor (if ustar (number 337 8) 0)))))

(defun map-tar (fn source &key (decode #'from-utf8))
  "Call fn for each entry of an archive with the entry (without its content) and a function that reads the content: called with
   a buffer, start and end, it fills that part as far as the content goes and returns the position it came to. What fn
   leaves unread is passed over. source reads the archive in the same way (as read-sequence does, without the stream).
   decode makes the strings of names and link targets from octets. A global PAX header, which would go for all the
   entries after it, is passed over, as go-linux (Go's archive/tar) does."
  (let ((block (make-array +tar-block+ :element-type '(unsigned-byte 8))) (pax nil) (long-name nil) (long-link nil) (scratch nil))
    (labels ((fill-up (buffer start end)
               (unless (= end (funcall source buffer start end)) (tar-fail "truncated archive")))
             (skip (n)
               (when (plusp n)
                 (unless scratch (setf scratch (make-array 65536 :element-type '(unsigned-byte 8))))
                 (loop while (plusp n) do (let ((k (min n (length scratch)))) (fill-up scratch 0 k) (decf n k)))))
             (skip-padding (size)
               ;; That of the last entry may be missing
               (funcall source block 0 (mod (- size) +tar-block+)))
             (extra (size)
               (when (> size +max-tar-extra+) (tar-fail "a header of ~d bytes" size))
               (let ((v (make-array size :element-type '(unsigned-byte 8))))
                 (fill-up v 0 size)
                 (skip-padding size)
                 v))
             (text (octets) (funcall decode (subseq octets 0 (or (position 0 octets) (length octets))))))
      (loop
        (let ((n (funcall source block 0 +tar-block+)))
          (cond ((zerop n) (return))
                ((< n +tar-block+) (tar-fail "truncated archive"))
                ((every #'zerop block)
                 ;; Two of them end an archive, or one and the end
                 (when (and (= +tar-block+ (funcall source block 0 +tar-block+)) (notevery #'zerop block)) (tar-fail "something follows its end"))
                 (return))))
        (unless (member (tar-field-number block 148 8) (multiple-value-list (tar-checksum block 0))) (tar-fail "bad header checksum"))
        (let* ((e (header-entry block decode)) (flag (te-typeflag e)) (size (te-size e)))
          (case flag
            (#\x (setf pax (parse-pax (extra size))))
            ;; An entry of its own to Go: what was said of the next one before it is lost
            (#\g (extra size) (setf pax nil long-name nil long-link nil))
            (#\L (setf long-name (text (extra size))))
            (#\K (setf long-link (text (extra size))))
            (#\S (tar-fail "~a is a sparse file" (te-name e)))
            (t
             (apply-pax e pax decode)
             (when (plusp (length long-name)) (setf (te-name e) long-name))
             (when (plusp (length long-link)) (setf (te-linkname e) long-link))
             (setf pax nil long-name nil long-link nil)
             (when (char= flag (code-char 0))
               ;; Of before there were types: a directory is told by its name
               (setf (te-typeflag e) (if (and (plusp (length (te-name e))) (char= #\/ (char (te-name e) (1- (length (te-name e)))))) #\5 #\0)))
             ;; Only files have contents (the size of links and directories is ignored, as in Go)
             (when (member (te-typeflag e) '(#\1 #\2 #\3 #\4 #\5 #\6)) (setf (te-size e) 0))
             (let* ((size (te-size e)) (left size))
               (funcall fn e (lambda (buffer start end)
                               (let ((end (min end (+ start left))))
                                 (fill-up buffer start end)
                                 (decf left (- end start))
                                 end)))
               (skip left)
               (skip-padding size)))))))))

(defun octets-source (octets)
  "A source for map-tar that reads octets."
  (declare (type octets octets))
  (let ((at 0))
    (lambda (buffer start end)
      (let ((n (min (- end start) (- (length octets) at))))
        (replace buffer octets :start1 start :end1 (+ start n) :start2 at)
        (incf at n)
        (+ start n)))))

(defun stream-source (stream) (lambda (buffer start end) (read-sequence buffer stream :start start :end end)))

(defun tar-read (bytes &key (content t))
  "Turn an archive given as bytes into a list of tar-entry. If content is true, also store the
   contents in te-content."
  (declare (type octets bytes))
  (let ((out nil))
    (map-tar (lambda (e read)
               (when content
                 (when (> (te-size e) (length bytes)) (tar-fail "truncated archive"))
                 (setf (te-content e) (make-array (te-size e) :element-type '(unsigned-byte 8)))
                 (funcall read (te-content e) 0 (te-size e)))
               (push e out))
             (octets-source bytes))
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
  "The octets of a record; value is octets, or what is printed as text."
  (let* ((body (concatenate 'octets (utf8 (format nil " ~a=" key)) (if (typep value 'octets) value (utf8 (princ-to-string value))) #(10)))
         (blen (length body))
         (len (+ blen (length (princ-to-string blen)))))
    ;; if the number of digits of the length grows, the length itself changes
    (when (/= (length (princ-to-string len)) (length (princ-to-string blen)))
      (setf len (+ blen (length (princ-to-string len)))))
    (concatenate 'octets (utf8 (princ-to-string len)) body)))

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
        (cond ((plusp (te-mtime-ns e))
               (multiple-value-bind (s ns) (if (minusp (te-mtime e)) (values (1+ (te-mtime e)) (- 1000000000 (te-mtime-ns e))) (values (te-mtime e) (te-mtime-ns e)))
                 (push (pax-record "mtime" (format nil "~:[~;-~]~d.~9,'0d" (minusp (te-mtime e)) (abs s) ns)) records)))
              ((not (octal-fits (te-mtime e) 12)) (push (pax-record "mtime" (te-mtime e)) records)))
        (when (> (length (utf8 (te-uname e))) 32) (push (pax-record "uname" (te-uname e)) records))
        (when (> (length (utf8 (te-gname e))) 32) (push (pax-record "gname" (te-gname e)) records))
        (loop for (name . value) in (te-xattrs e)
              do (when (find #\= name) (tar-fail "the name ~a of an extended attribute" name))
                 (push (pax-record (concatenate 'string *xattr-record* name) value) records))
        (when records
          (let* ((body (apply #'concatenate 'octets (nreverse records)))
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
