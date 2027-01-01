;;;; Lisp streams over the library's byte channels: a guest's file, a bpipe (a Cmd's standard input and output), a
;;;; connection. octet-stream is a bivalent Gray stream (bytes, and characters as UTF-8) whose bytes come from and
;;;; go to three generic functions that each kind of channel implements.

(in-package :cl-linux)

(defclass octet-stream (sb-gray:fundamental-binary-input-stream sb-gray:fundamental-binary-output-stream
                        sb-gray:fundamental-character-input-stream sb-gray:fundamental-character-output-stream)
  ((direction :initarg :direction :initform :io :reader octet-stream-direction) ; :input, :output or :io
   (in :initform nil)                   ; the read buffer, made on the first read
   (in-pos :initform 0) (in-lim :initform 0)
   (unread :initform nil)
   (last-start :initform nil)            ; where in the read buffer the last character read started, if it is there
   (eof :initform nil)                  ; the source said it has no more
   (out :initform nil)                  ; what was written and not yet sent
   (column :initform 0)
   (writing :initform nil :reader octet-stream-writing) ; a write has begun, and did not end if it is not under way
   (open :initform t))
  (:documentation "A bivalent stream: bytes, and characters as UTF-8 (a bad byte reads as U+FFFD). Output is
   buffered until finish-output, force-output, close or 64 KiB. One thread may read while another writes; two
   threads may not both read, or both write."))

(defgeneric octet-source-read (s buf start end)
  (:documentation "Read into buf[start,end) what can be read without waiting for more than some bytes; the count
   read, 0 at the end.")
  (:method ((s octet-stream) buf start end)
    (declare (ignore buf start end))
    (error 'linux-error :message "the stream cannot be read")))

(defgeneric octet-sink-write (s buf start end)
  (:documentation "Write buf[start,end), all of it.")
  (:method ((s octet-stream) buf start end)
    (declare (ignore buf start end))
    (error 'linux-error :message "the stream cannot be written")))

(defgeneric octet-stream-release (s abort)
  (:documentation "What close does to the channel, once what was written is sent (unless abort).")
  (:method ((s octet-stream) abort) (declare (ignore abort)) nil))

(defgeneric octet-source-ready (s)
  (:documentation "Without waiting: :data if a read would get bytes at once, :eof if it would get the end, nil if
   it would wait or this cannot be told.")
  (:method ((s octet-stream)) nil))

(defgeneric guest-connection-close-write (c)
  (:documentation "Send what was written, then tell the guest that no more comes: its reader gets the end of the input. Reading
   goes on. c is a connection of machine-dial's or machine-network-dial's, or the stream a function gets that serves one
   (make-network's connect, machine-network-serve). Repeated, it is an error (connection-closed) for a connection to a machine alone."))

(defgeneric guest-connection-set-timeout (c &key read write)
  (:documentation "Give reading or writing a time limit, in seconds from now (nil: none); one that is not given stays as it is.
   Past it, a read that has nothing to take, or a write that is not done, signals deadline-exceeded. Reading may go on with a new
   limit, without what the read that failed had taken; after a write, part of what was written is missing. c is as for
   guest-connection-close-write; a read or write under way takes a new limit unless c is a function's stream for a guest's connection."))

(defgeneric guest-connection-from (c)
  (:documentation "The name (new-machine's, as it was written) of the machine that connected to the server of a network of machines whose
   function (machine-network-serve) got the stream c; nil if that was this process, and of any other connection.")
  (:method ((c octet-stream)) nil))

(defconstant +octet-stream-buffer+ 65536)

(defmethod stream-element-type ((s octet-stream)) '(unsigned-byte 8))
(defmethod input-stream-p ((s octet-stream)) (not (eq (octet-stream-direction s) :output)))
(defmethod output-stream-p ((s octet-stream)) (not (eq (octet-stream-direction s) :input)))
(defmethod open-stream-p ((s octet-stream)) (slot-value s 'open))

(defun os-check (s)
  (unless (slot-value s 'open) (error 'stream-error :stream s)))

(defun os-fill (s)
  "Read more when what was read is used up; false at the end."
  (with-slots (in in-pos in-lim) s
    (or (< in-pos in-lim)
        (progn
          (os-check s)
          (unless in (setf in (make-array +octet-stream-buffer+ :element-type '(unsigned-byte 8))))
          (let ((n (octet-source-read s in 0 (length in))))
            (setf in-pos 0 in-lim n (slot-value s 'last-start) nil)
            (when (zerop n) (setf (slot-value s 'eof) t))
            (plusp n))))))

(defun os-take-unread (s)
  "A character put back by unread-char is read again as bytes: its UTF-8 goes in front of what was read."
  (with-slots (unread in in-pos in-lim) s
    (when unread
      (let ((bytes (utf8 (string unread))) (rest (if in (subseq in in-pos in-lim) #())))
        (setf unread nil)
        (when (or (null in) (> (+ (length bytes) (length rest)) (length in)))
          (setf in (make-array (max +octet-stream-buffer+ (+ (length bytes) (length rest)))
                               :element-type '(unsigned-byte 8))))
        (replace in bytes)
        (replace in rest :start1 (length bytes))
        (setf in-pos 0 in-lim (+ (length bytes) (length rest)) (slot-value s 'last-start) nil)))))

(defmethod sb-gray:stream-read-byte ((s octet-stream))
  (os-check s)
  (os-take-unread s)
  (setf (slot-value s 'last-start) nil)
  (with-slots (in in-pos) s
    (if (os-fill s) (prog1 (aref in in-pos) (incf in-pos)) :eof)))

(defmethod sb-gray:stream-read-sequence ((s octet-stream) seq &optional (start 0) end)
  (os-check s)
  (let ((end (or end (length seq))) (at start))
    (if (stringp seq)
        (loop while (< at end)
              do (let ((c (sb-gray:stream-read-char s)))
                   (when (eq c :eof) (return))
                   (setf (char seq at) c)
                   (incf at)))
        (with-slots (in in-pos in-lim) s
          (os-take-unread s)
          (setf (slot-value s 'last-start) nil)
          (loop while (and (< at end) (os-fill s))
                do (let ((n (min (- end at) (- in-lim in-pos))))
                     (replace seq in :start1 at :start2 in-pos :end2 (+ in-pos n))
                     (incf at n) (incf in-pos n)))))
    at))

(defmethod sb-gray:stream-read-char ((s octet-stream))
  (os-check s)
  (with-slots (unread in in-pos last-start) s
    (when unread (return-from sb-gray:stream-read-char (prog1 unread (setf unread nil))))
    (unless (os-fill s) (return-from sb-gray:stream-read-char :eof))
    (let ((b (aref in in-pos)))
      ;; Kept for unread-char, until more is read into the buffer
      (setf last-start in-pos)
      (incf in-pos)
      (when (< b #x80) (return-from sb-gray:stream-read-char (code-char b)))
      ;; A byte that starts no sequence (a lone continuation byte, #xc0, #xc1, #xf5 and up) is one bad character
      (let ((len (cond ((<= #xc2 b #xdf) 2) ((<= #xe0 b #xef) 3) ((<= #xf0 b #xf4) 4) (t 1))))
        (when (= len 1) (return-from sb-gray:stream-read-char #\ufffd))
        (let ((bytes (make-array len :element-type '(unsigned-byte 8))))
          (setf (aref bytes 0) b)
          (loop for i from 1 below len
                do (if (and (os-fill s) (= (logand (aref in in-pos) #xc0) #x80))
                       (progn (setf (aref bytes i) (aref in in-pos)) (incf in-pos))
                       ;; Cut short: the byte that cut it is read next
                       (return-from sb-gray:stream-read-char #\ufffd)))
          (char (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\ufffd)) 0))))))

(defmethod sb-gray:stream-unread-char ((s octet-stream) c)
  (with-slots (last-start in-pos unread) s
    (if last-start
        ;; Its bytes are still in the buffer: they are read again as they came (a bad byte too)
        (setf in-pos last-start last-start nil)
        (setf unread c)))
  nil)

(defmethod sb-gray:stream-listen ((s octet-stream))
  (with-slots (unread in-pos in-lim) s
    (or (and unread t) (< in-pos in-lim))))

(defmethod sb-gray:stream-read-char-no-hang ((s octet-stream))
  (os-check s)
  (if (sb-gray:stream-listen s)
      (sb-gray:stream-read-char s)
      (case (if (slot-value s 'eof) :eof (octet-source-ready s))
        (:eof :eof)
        (:data (sb-gray:stream-read-char s)))))

(defmacro marking-write ((s) &body body)
  "Run body, a write to s. Left in the middle, as by a timeout, the mark stays: what comes after must not look like all there is."
  (let ((stream (gensym "STREAM")) (before (gensym "BEFORE")))
    `(let* ((,stream ,s) (,before (slot-value ,stream 'writing)))
       (setf (slot-value ,stream 'writing) t)
       (multiple-value-prog1 (progn ,@body) (setf (slot-value ,stream 'writing) ,before)))))

(defun check-all-written (s)
  (when (octet-stream-writing s) (lerror "linux: a write was left in the middle: what was sent is not all there was to say")))

(defun os-flush (s)
  (with-slots (out) s
    (when (and out (plusp (fill-pointer out)))
      (let ((data (coerce out '(simple-array (unsigned-byte 8) (*)))))
        (marking-write (s)
          (setf (fill-pointer out) 0)
          (octet-sink-write s data 0 (length data)))))))

(defun os-put (s octets &optional (start 0) (end (length octets)))
  (os-check s)
  (with-slots (out) s
    (unless out
      (setf out (make-array +octet-stream-buffer+ :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (marking-write (s)
      (if (> (- end start) (- +octet-stream-buffer+ (fill-pointer out)))
          ;; Larger than the room left: send what is buffered, then this, without copying it
          (progn (os-flush s)
                 (if (>= (- end start) +octet-stream-buffer+)
                     (octet-sink-write s octets start end)
                     (loop for i from start below end do (vector-push (aref octets i) out))))
          (loop for i from start below end do (vector-push (aref octets i) out))))))

(defmethod sb-gray:stream-write-byte ((s octet-stream) b)
  (os-put s (vector b))
  b)

(defmethod sb-gray:stream-write-sequence ((s octet-stream) seq &optional (start 0) end)
  (cond ((stringp seq) (sb-gray:stream-write-string s seq start end))
        ((listp seq) (os-put s (coerce (subseq seq start end) 'vector)))
        (t (os-put s seq start (or end (length seq)))))
  seq)

(defmethod sb-gray:stream-write-char ((s octet-stream) c)
  (os-put s (if (< (char-code c) #x80) (vector (char-code c)) (utf8 (string c))))
  (setf (slot-value s 'column) (if (char= c #\Newline) 0 (1+ (slot-value s 'column))))
  c)

(defmethod sb-gray:stream-write-string ((s octet-stream) string &optional (start 0) end)
  (let* ((end (or end (length string))) (part (subseq string start end)) (nl (position #\Newline part :from-end t)))
    (os-put s (utf8 part))
    (setf (slot-value s 'column) (if nl (- (length part) nl 1) (+ (slot-value s 'column) (length part)))))
  string)

(defmethod sb-gray:stream-line-column ((s octet-stream)) (slot-value s 'column))
(defmethod sb-gray:stream-clear-output ((s octet-stream))
  (let ((out (slot-value s 'out))) (when out (setf (fill-pointer out) 0)))
  nil)
(defmethod sb-gray:stream-finish-output ((s octet-stream)) (when (slot-value s 'open) (os-flush s)) nil)
(defmethod sb-gray:stream-force-output ((s octet-stream)) (when (slot-value s 'open) (os-flush s)) nil)

(defmethod close ((s octet-stream) &key abort)
  (when (slot-value s 'open)
    ;; Closed even if what was buffered cannot be sent
    (unwind-protect (unless abort (os-flush s))
      (setf (slot-value s 'open) nil)
      (octet-stream-release s abort)))
  t)

;;; ---- A bpipe as a stream ----

(defclass bpipe-stream (octet-stream)
  ((pipe :initarg :pipe :reader bpipe-stream-pipe))
  (:documentation "One end of a bpipe as a stream. Closing it closes that end: an output stream's close is the
   end of what the reader gets, an input stream's makes the writer fail."))

(defun make-bpipe-stream (pipe &key (direction :input))
  "A stream on one end of pipe: :input reads it, :output writes it."
  (check-type direction (member :input :output))
  (make-instance 'bpipe-stream :pipe pipe :direction direction))

(defmethod octet-source-read ((s bpipe-stream) buf start end)
  (if (eq (octet-stream-direction s) :input)
      (bpipe-read-some (bpipe-stream-pipe s) buf start end)
      (call-next-method)))

(defmethod octet-sink-write ((s bpipe-stream) buf start end)
  (if (eq (octet-stream-direction s) :output)
      (bpipe-write (bpipe-stream-pipe s) buf start end)
      (call-next-method)))

(defmethod octet-source-ready ((s bpipe-stream))
  (bpipe-ready (bpipe-stream-pipe s)))

(defmethod octet-stream-release ((s bpipe-stream) abort)
  (declare (ignore abort))
  (if (eq (octet-stream-direction s) :output)
      (bpipe-close-write (bpipe-stream-pipe s))
      (bpipe-close-read (bpipe-stream-pipe s))))
