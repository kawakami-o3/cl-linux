;;;; Snapshots as files (go-linux's Snapshot.WriteTo and ReadSnapshot, in a form of its own): a header of ASCII lines, each a
;;;; name and a value, in this order; then a table of the runs of pages; then what the pages hold, one after another.
;;;;
;;;;   cl-linux snapshot 1
;;;;   kernel MD5, memory-bytes N, clock NS, cid N, max-packet N, next-port N, network yes or no
;;;;   image none, or image SIZE MD5
;;;;   mount PATH, for each, in the order they were made; program PATH, for each (in paths %XX is an octet of their UTF-8)
;;;;   runs N
;;;;
;;;; The table has 8 octets for a run, two little-endian u32: its first page, and how many.
(in-package :cl-linux)

(defparameter *snapshot-magic* "cl-linux snapshot 1")
(defconstant +max-snapshot-header+ (* 16 1024 1024))
(defconstant +snapshot-chunk+ (* 1024 1024))

(defun escape-path (path)
  (with-output-to-string (out)
    (loop for b across (utf8 path)
          do (if (and (< 32 b 127) (/= b (char-code #\%))) (write-char (code-char b) out) (format out "%~2,'0X" b)))))

(defun snapshot-header (s)
  (with-output-to-string (out)
    (flet ((line (name fmt &rest args) (format out "~a ~?~%" name fmt args)))
      (format out "~a~%" *snapshot-magic*)
      (line "kernel" "~a" (snapshot-kernel s))
      (line "memory-bytes" "~d" (snapshot-memory-bytes s))
      (line "clock" "~d" (snapshot-clock s))
      (line "cid" "~d" (snapshot-cid s))
      (line "max-packet" "~d" (snapshot-max-packet s))
      (line "next-port" "~d" (snapshot-next-port s))
      (line "network" "~:[no~;yes~]" (snapshot-network s))
      (line "image" "~:[none~;~:*~{~d ~a~}~]" (snapshot-image s))
      (dolist (path (snapshot-mounts s)) (line "mount" "~a" (escape-path path)))
      (dolist (path (snapshot-programs s)) (line "program" "~a" (escape-path path)))
      (line "runs" "~d" (length (snapshot-runs s))))))

(defun make-chunk () (make-array +snapshot-chunk+ :element-type '(unsigned-byte 8)))

(defun write-snapshot-octets (s stream)
  "Write s, whose area is held, and return how many octets that was."
  (let* ((header (with-standard-io-syntax (sb-ext:string-to-octets (snapshot-header s) :external-format :latin-1)))
         (runs (snapshot-runs s)) (area (snapshot-area s)) (chunk (make-chunk))
         (table (make-array (* 8 (length runs)) :element-type '(unsigned-byte 8))))
    (when (> (length header) +max-snapshot-header+) (lerror "linux: the paths of the snapshot's mounts and programs are too long for a file"))
    (loop for (first . n) in runs for i from 0 by 8
          do (setf (sb-kernel:%vector-raw-bits table (/ i 8)) (logior first (ash n 32))))
    (write-sequence header stream)
    (write-sequence table stream)
    (loop for at from 0 below (area-bytes area) by +snapshot-chunk+
          for n = (min +snapshot-chunk+ (- (area-bytes area) at))
          do (sb-sys:with-pinned-objects (chunk)
               (cl-linux.kernel::%memmove (sb-sys:vector-sap chunk) (sb-sys:sap+ (area-sap area) at) n))
             (write-sequence chunk stream :end n))
    (finish-output stream)
    (+ (length header) (length table) (area-bytes area))))

(defun native-path (path)
  "The host's name for path, in *default-pathname-defaults*' directory if it is relative. A string is taken as it is: *, [ and ~
   mean nothing."
  (let ((name (sb-ext:native-namestring (merge-pathnames (if (stringp path) (sb-ext:parse-native-namestring path) path)
                                                         (make-pathname :name nil :type nil :version nil :defaults *default-pathname-defaults*)))))
    (when (find (code-char 0) name) (lerror "linux: no file can have the name ~s" name))
    ;; Absolute, as relative defaults would be added again
    (if (and (plusp (length name)) (char= (char name 0) #\/)) name (format nil "~a/~a" (string-right-trim "/" (sb-posix:getcwd)) name))))

(defun native-file (native)
  "The pathname of a host's name, to which the defaults add no type."
  (let ((p (sb-ext:parse-native-namestring native))) (if (pathname-type p) p (make-pathname :type :unspecific :defaults p))))

(defmacro naming-file-errors ((what) &body body)
  "Run body; its conditions, but for linux-errors, become linux-errors that say what failed."
  `(handler-case (progn ,@body)
     (linux-error (e) (error e))
     (error (e) (error 'linux-error :message (format nil "linux: ~a: ~a" ,what e) :cause e))))

(defun path-taken-p (native)
  "What is there (lstat), if something is."
  (handler-case (sb-posix:lstat native)
    (sb-posix:syscall-error (e) (if (= (sb-posix:syscall-errno e) sb-posix:enoent) nil (error e)))))

(defun file-to-replace (what native if-exists)
  "The file that native names, through symbolic links; an error if it may not be replaced: a link that leads nowhere, a device or
   a pipe is not."
  (cond ((null (path-taken-p native)) native)
        ((eq if-exists :error) (lerror "linux: ~a: ~a exists" what native))
        (t (let* ((file (sb-ext:native-namestring (truename (native-file native)))) (there (path-taken-p file)))
             (unless (and there (sb-posix:s-isreg (sb-posix:stat-mode there)))
               (lerror "linux: ~a: ~a is no regular file" what native))
             file))))

(declaim (notinline link-file))         ; the tests make it fail
(defun link-file (from to)
  "True if to is another name of the file from now; nil if to is taken, or the file system has no links."
  (handler-case (progn (sb-posix:link from to) t)
    (sb-posix:syscall-error () nil)))

(defun move-new-file (what from to if-exists)
  (cond ((eq if-exists :supersede) (sb-posix:rename from to))
        ;; A link is not made over a file that has come to be meanwhile
        ((link-file from to) (ignore-errors (sb-posix:unlink from)))
        ((path-taken-p to) (lerror "linux: ~a: ~a exists" what to))
        (t (sb-posix:rename from to))))

(defun call-with-new-file (fn what destination if-exists)
  (let* ((native (file-to-replace what (native-path destination) if-exists)) (fd nil) (stream nil) (moved nil)
         (directory (subseq native 0 (1+ (or (position #\/ native :from-end t) -1))))
         (temporary (format nil "~a.cl-linux-~a" directory (random-hex 8))))
    (unwind-protect
         (progn
           ;; An interrupt between the two would leave it open
           (sb-sys:without-interrupts
             (setf fd (sb-posix:open temporary (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) #o600)))
           (setf stream (sb-sys:make-fd-stream fd :output t :input nil :element-type '(unsigned-byte 8) :buffering :full))
           (multiple-value-prog1 (funcall fn stream directory)
             (finish-output stream)
             ;; Before it gets its name, so that a crash of the system leaves no name without its content
             (sb-posix:fsync fd)
             (close stream)
             (setf fd nil)
             (move-new-file what temporary native if-exists)
             (setf moved t)))
      (when fd (if stream (ignore-errors (close stream :abort t)) (ignore-errors (sb-posix:close fd))))
      (unless moved (ignore-errors (sb-posix:unlink temporary))))))

(defmacro with-new-file ((stream directory) (what destination if-exists) &body body)
  "Run body with stream, an output stream of octets to a new file in directory, which has the name destination only once body has
   returned, and is gone if it does not. Only this user can read it. what says in errors what this is for."
  `(call-with-new-file (lambda (,stream ,directory) (declare (ignorable ,directory)) ,@body) ,what ,destination ,if-exists))

(defun write-snapshot (snapshot destination &key (if-exists :error))
  "Write snapshot to destination, a file's path (a string is taken literally) or an output stream of octets, for read-snapshot, in
   this or another process.
   Returns the number of octets. A file is there under its name only once it is whole, and only this user can read it: it holds
   all of the guest's memory, whatever secrets are in it. if-exists: :error or :supersede. The snapshot can still be
   used, once this has returned, and has still to be closed."
  (check-type snapshot snapshot)
  (check-type if-exists (member :error :supersede))
  (with-snapshot-area (snapshot)
    (naming-file-errors ("write the snapshot")
      (if (streamp destination)
          (write-snapshot-octets snapshot destination)
          (with-new-file (stream directory) ("write the snapshot" destination if-exists) (write-snapshot-octets snapshot stream))))))

;;; ---- Reading ----
;;; The checks find a file that is damaged or none of ours. Whoever makes one on purpose chooses the kernel's memory, and with
;;; it what the kernel does.

(defconstant +max-clock+ (* 10 366 86400 1000000000) "Ten years: a guest that is told it ran for some hundreds does not answer")

(defun broken-snapshot (fmt &rest args) (lerror "linux: the snapshot is broken: ~?" fmt args))

(defun read-octets (stream buffer n)
  (unless (= n (read-sequence buffer stream :end n)) (broken-snapshot "it ends early")))

(defun unescape-path (text)
  "What escape-path made text of; nil if it did not."
  (let ((octets (make-array (length text) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop with i = 0 while (< i (length text))
          do (if (char= (char text i) #\%)
                 (let ((b (and (<= (+ i 3) (length text)) (parse-integer text :start (1+ i) :end (+ i 3) :radix 16 :junk-allowed t))))
                   (unless b (return-from unescape-path nil))
                   (vector-push b octets)
                   (incf i 3))
                 (progn (vector-push (char-code (char text i)) octets) (incf i))))
    (let ((path (handler-case (sb-ext:octets-to-string (coerce octets 'octets) :external-format :utf-8)
                  (error () nil))))
      ;; Only one way to write it
      (and path (string= (escape-path path) text) path))))

(defun read-snapshot-octets (stream)
  (let ((left +max-snapshot-header+) (line nil))
    (labels ((next-line ()
               (setf line (with-output-to-string (out)
                            (loop for b = (or (read-byte stream nil) (broken-snapshot "it ends early"))
                                  until (= b 10)
                                  do (when (minusp (decf left)) (broken-snapshot "its header is too long"))
                                     (unless (<= 32 b 126) (broken-snapshot "its header is no text"))
                                     (write-char (code-char b) out)))))
             (value (name)
               "The current line's value, if it has this name; then the next line is current."
               (let ((n (length name)))
                 (when (and (> (length line) n) (string= name line :end2 n) (char= (char line n) #\Space))
                   (prog1 (subseq line (1+ n)) (unless (string= name "runs") (next-line))))))
             (needed (name) (or (value name) (broken-snapshot "no ~a where it has to be" name)))
             (number (name text min max)
               (let ((v (and (<= 1 (length text) 20) (every #'digit-char-p text) (parse-integer text))))
                 (unless (and v (<= min v max)) (broken-snapshot "~a is ~a" name text))
                 v))
             (digest (name text)
               (unless (and (= (length text) 32) (every (lambda (c) (find c "0123456789abcdef")) text)) (broken-snapshot "~a is ~a" name text))
               text)
             (paths (name clean)
               (loop for text = (value name) while text
                     collect (let ((path (or (unescape-path text) (broken-snapshot "the path ~a" text))))
                               (unless (equal path (handler-case (funcall clean path) (linux-error () nil))) (broken-snapshot "the ~a ~a" name text))
                               path))))
      ;; Told apart first, before a line of something else is looked for the end of
      (let ((magic (make-array (1+ (length *snapshot-magic*)) :element-type '(unsigned-byte 8))) (name (length "cl-linux snapshot ")))
        (unless (and (= (length magic) (read-sequence magic stream)) (string= *snapshot-magic* (from-latin-1 magic) :end1 name :end2 name))
          (lerror "linux: not a snapshot"))
        (unless (string= (format nil "~a~%" *snapshot-magic*) (from-latin-1 magic))
          (lerror "linux: the snapshot has a form this version does not know")))
      (next-line)
      (let* ((kernel (digest "kernel" (needed "kernel")))
             (memory (number "memory-bytes" (needed "memory-bytes") 65536 (expt 2 32)))
             (clock (number "clock" (needed "clock") 0 +max-clock+))
             (cid (number "cid" (needed "cid") 3 (- (expt 2 32) 2)))
             (packet (number "max-packet" (needed "max-packet") (1+ +vsock-header-size+) (+ +vsock-header-size+ +vs-max-payload-limit+)))
             (port (number "next-port" (needed "next-port") +vs-first-host-port+ (- (expt 2 32) 2)))
             (network (let ((v (needed "network"))) (cond ((string= v "yes") t) ((string= v "no") nil) (t (broken-snapshot "network is ~a" v)))))
             (image (let* ((v (needed "image")) (space (position #\Space v)))
                      (cond ((string= v "none") nil)
                            (space (list (number "image" (subseq v 0 space) 1 (expt 2 62)) (digest "image" (subseq v (1+ space)))))
                            (t (broken-snapshot "image is ~a" v)))))
             (mounts (paths "mount" #'guest-mount-path))
             (programs (paths "program" #'guest-program-path))
             (pages (floor memory +snapshot-page+))
             (count (number "runs" (needed "runs") 1 pages))
             (table (make-array (* 8 count) :element-type '(unsigned-byte 8)))
             (runs '()) (total 0))
        (unless (zerop (mod memory 65536)) (broken-snapshot "memory-bytes is ~d" memory))
        (read-octets stream table (length table))
        (loop with free = 0
              for i below count
              for v = (sb-kernel:%vector-raw-bits table i) for first = (ldb (byte 32 0) v) for n = (ldb (byte 32 32) v)
              do (unless (and (>= first free) (plusp n) (<= (+ first n) pages)) (broken-snapshot "the pages ~d to ~d" first (+ first n)))
                 (push (cons first n) runs)
                 (setf free (+ first n))
                 (incf total n))
        ;; Only what arrives takes memory, whatever the table says
        (let* ((chunk (make-chunk)) (area (map-area (* total +snapshot-page+))) (snapshot nil))
          (unwind-protect
               (progn
                 (loop for at from 0 below (area-bytes area) by +snapshot-chunk+
                       for n = (min +snapshot-chunk+ (- (area-bytes area) at))
                       do (read-octets stream chunk n)
                          (sb-sys:with-pinned-objects (chunk)
                            (cl-linux.kernel::%memmove (sb-sys:sap+ (area-sap area) at) (sb-sys:vector-sap chunk) n)))
                 (setf snapshot (snapshot-over-area area :memory-bytes memory :kernel kernel :clock clock :cid cid :max-packet packet
                                                         :next-port port :network network :image image :mounts mounts
                                                         :programs programs :runs (nreverse runs))))
            (unless snapshot (free-area area))))))))

(defun read-snapshot (source)
  "The snapshot that write-snapshot wrote to source, a file's path or an input stream of octets (of which no more than the
   snapshot is read), for restore-machine; snapshot-close gives its memory back. Read only what you wrote yourself or got from
   someone you trust: a snapshot is a whole machine, and whoever makes one on purpose decides what its kernel does."
  (naming-file-errors ("read the snapshot")
    (if (streamp source)
        (read-snapshot-octets source)
        (with-open-file (in (native-file (native-path source)) :element-type '(unsigned-byte 8))
          (let ((snapshot (read-snapshot-octets in)) (whole nil))
            (unwind-protect
                 (progn (when (read-byte in nil) (broken-snapshot "something follows it"))
                        (setf whole t)
                        snapshot)
              (unless whole (snapshot-close snapshot))))))))
