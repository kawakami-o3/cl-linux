;;;; Snapshots: a running machine saved whole, its programs included, and new machines that go on from there. A port of
;;;; go-linux's snapshot.go and internal/kernel/snapshot.go. The kernel does the hard part: asked by an interrupt, it brings
;;;; every task to a point where all it is lies in the guest's memory, and calls wasm_snapshot_point; the memory is then all
;;;; there is to copy. In a kernel started at kw_resume instead of _start, over that memory, the tasks go on.
(in-package :cl-linux)

(define-condition snapshot-blocked (linux-error)
  ((task :initarg :task :initform "?" :reader snapshot-blocked-task))
  (:report (lambda (c s)
             (format s "linux: the machine cannot be saved now: ~a does not come to rest" (snapshot-blocked-task c))))
  (:documentation "A task of the guest (snapshot-blocked-task: its name) did not come to rest for the snapshot, as a program
   stopped by a signal does not. The machine runs on."))

;;; ---- The saved memory ----
;;; Outside the Lisp heap: a guest's memory can be larger than what is free there, and it is copied on the kernel's thread.

(defstruct area sap bytes (process *areas-process*) (freed nil))

(defun area-usable-p (a) (and (not (area-freed a)) (eq (area-process a) *areas-process*)))

(declaim (notinline map-area))          ; the tests make it fail
(defun map-area (bytes)
  (make-area :bytes bytes
             :sap (sb-posix:mmap nil bytes (logior sb-posix:prot-read sb-posix:prot-write)
                                 (logior sb-posix:map-private sb-posix:map-anon) -1 0)))

(defun free-area (a)
  (when (and (null (sb-ext:compare-and-swap (area-freed a) nil t)) (eq (area-process a) *areas-process*))
    (sb-posix:munmap (area-sap a) (area-bytes a))))

(defstruct (snapshot (:constructor %make-snapshot) (:copier nil))
  (memory-bytes 0 :read-only t)
  kernel                                ; the kernel's digest (module-digest)
  clock                                 ; the monotonic clock, in ns
  cid max-packet                        ; what the vsock driver reported
  next-port                             ; the kernel may still hold the connections of the ports before it
  network                               ; whether it has a network device
  image                                 ; image-identity
  mounts programs                       ; the paths of the machine's mounts, in the order they were made, and programs
  runs                                  ; the saved pages, in order: a list of (first page . number of pages)
  area                                  ; and what they hold, one after another
  ;; Held while the area is read, so that it is not given back then
  (lock (sb-thread:make-mutex :name "snapshot")))

(defun snapshot-over-area (area &rest slots)
  "A snapshot whose pages area holds, which goes with it."
  (let ((s (apply #'%make-snapshot :area area slots)))
    (sb-ext:finalize s (lambda () (free-area area)) :dont-save t)
    s))

(defmethod print-object ((s snapshot) stream)
  (print-unreadable-object (s stream :type t :identity t)
    (format stream "~d of ~d MiB~:[ closed~;~]" (round (area-bytes (snapshot-area s)) 1048576)
            (round (snapshot-memory-bytes s) 1048576) (area-usable-p (snapshot-area s)))))

(defun snapshot-close (s)
  "Give the snapshot's memory back; machines restored from it do not need it. Safe to call any number of times. (Left to the
   garbage collector it is given back too, but at no foreseeable time: the collector does not see its size.)"
  (sb-thread:with-mutex ((snapshot-lock s)) (free-area (snapshot-area s)))
  nil)

(defmacro with-snapshot-area ((s) &body body)
  "Run body with the memory of snapshot s there, or signal that it is gone."
  (let ((v (gensym "S")))
    `(let ((,v ,s))
       (sb-thread:with-mutex ((snapshot-lock ,v))
         (unless (area-usable-p (snapshot-area ,v))
           (lerror "linux: the snapshot ~:[is of another process (a saved core does not keep it)~;is closed~]"
                   (area-freed (snapshot-area ,v))))
         (sb-sys:with-pinned-objects (,v) ,@body)))))

(defconstant +snapshot-page+ 4096)

(defun held-runs (free-map free-bits)
  "The guest's pages that hold something, as snapshot-runs, and how many they are. Left out: those the kernel does not use
   (their bit in the map is set) and those of zeros."
  (declare (type (unsigned-byte 32) free-map free-bits) (optimize speed (safety 0)))
  (let ((mem cl-linux.kernel::**mem**) (pages (floor (the (unsigned-byte 33) *ram-bytes*) +snapshot-page+))
        (runs '()) (first nil) (total 0))
    (declare (type sb-sys:system-area-pointer mem) (type (unsigned-byte 32) pages total)
             (type (or null (unsigned-byte 32)) first))
    (flet ((held-p (page)
             (declare (type (unsigned-byte 32) page))
             (and (not (and (< page free-bits)
                            (logbitp (logand page 7) (sb-sys:sap-ref-8 mem (+ free-map (ash page -3))))))
                  (loop with start of-type (unsigned-byte 33) = (* page +snapshot-page+)
                        for o of-type (unsigned-byte 34) from start below (+ start +snapshot-page+) by 8
                          thereis (/= 0 (sb-sys:sap-ref-64 mem o)))))
           (end (page)
             (declare (type (unsigned-byte 32) page))
             (when first
               (push (cons first (- page first)) runs)
               (incf total (- page first))
               (setf first nil))))
      (dotimes (page pages) (if (held-p page) (unless first (setf first page)) (end page)))
      (end pages))
    (values (nreverse runs) total)))

(defun map-saved-runs (fn runs area)
  "Call fn for each run with its address in the guest's memory, where it is in area, and its length."
  (loop with at = 0
        for (first . n) in runs
        do (funcall fn (sb-sys:sap+ cl-linux.kernel::**mem** (* first +snapshot-page+)) (sb-sys:sap+ (area-sap area) at)
                    (* n +snapshot-page+))
           (incf at (* n +snapshot-page+))))

;;; ---- Saving ----

(defstruct snap-request
  machine image
  (sem (sb-thread:make-semaphore :name "snapshot"))
  ;; Set once: (:done snapshot), (:blocked task), (:failed condition), (:stopped) or (:withdrawn)
  (answer nil))

(defun answer-snapshot (q answer)
  "True if it is the request's answer: nil if it had one."
  (when (null (sb-ext:compare-and-swap (snap-request-answer q) nil answer))
    (sb-thread:signal-semaphore (snap-request-sem q))
    t))

(defun fail-snapshot-on-stop ()
  (let ((q *snapshot-request*)) (when q (answer-snapshot q (list :stopped)))))
(pushnew 'fail-snapshot-on-stop *stop-hooks*)

(defun take-snapshot (q free-map free-bits)
  (unless (guest-range-p free-map (ceiling free-bits 8)) (setf free-map 0 free-bits 0))
  (multiple-value-bind (runs pages) (held-runs free-map free-bits)
    (let ((area (map-area (* pages +snapshot-page+))) (snapshot nil))
      (unwind-protect
           (progn
             (map-saved-runs (lambda (guest saved n) (cl-linux.kernel::%memmove saved guest n)) runs area)
             (setf snapshot
                   (snapshot-over-area area
                                       :memory-bytes *ram-bytes* :kernel (module-digest) :clock (monotonic-ns)
                                       :cid (vsock-host-guest-cid *vsock*)
                                       :max-packet (+ (vsock-host-max-payload *vsock*) +vsock-header-size+)
                                       :next-port (vsock-host-next-port *vsock*)
                                       :network (and *net* t) :image (snap-request-image q)
                                       :mounts (machine-mounts (snap-request-machine q))
                                       :programs (machine-program-paths (snap-request-machine q)) :runs runs)))
        (unless snapshot (free-area area))))))

(defun task-name-at (addr)
  (with-output-to-string (out)
    (loop for a from addr repeat 64
          for c = (if (guest-range-p a 1) (m8 a) 0)
          until (zerop c) do (write-char (code-char c) out))))

(defun snapshot-point (result blocker free-map free-bits)
  "The kernel's import wasm_snapshot_point, called on its thread with every task at rest (result 0), or after they went on,
   as blocker, a task's name, did not. No condition leaves it: it would end the machine."
  (let ((q *snapshot-request*))
    (cond ((or (null q) (snap-request-answer q)) -16) ; EBUSY
          ((/= 0 result) (answer-snapshot q (list :blocked (task-name-at (ldb (byte 32 0) blocker)))) 0)
          (t (let ((snapshot (handler-case (take-snapshot q (ldb (byte 32 0) free-map) (ldb (byte 32 0) free-bits))
                               (serious-condition (e) (answer-snapshot q (list :failed e)) nil))))
               ;; Withdrawn while it was copied: nobody's
               (when (and snapshot (not (answer-snapshot q (list :done snapshot))))
                 (free-area (snapshot-area snapshot))))
             0))))

(defun image-identity ()
  "What tells the image of the machine's disk from others, nil without one: its size and the MD5 of its first 64 KiB."
  (when (plusp (length *disks*))
    (let* ((d (aref *disks* 0)) (n (min 65536 (disk-size d))) (head (make-array n :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (head)
        (unless (= n (%pread (disk-fd d) (sb-sys:vector-sap head) n (disk-start d))) (lerror "linux: the image ~a cannot be read" (disk-path d))))
      (list (disk-size d) (hex-digest (sb-md5:md5sum-sequence head))))))

(defun check-saveable ()
  (when (> *cpu-count* 1) (lerror "linux: a machine with several processors cannot be saved yet"))
  (when (or (> (length *disks*) 1) (some #'disk-writable *disks*))
    (lerror "linux: a machine with a writable disk, or several, cannot be saved: the snapshot would not fit what is on them later")))

(defun wait-left (deadline)
  "The time to deadline as a :timeout, which cannot be 0."
  (let ((left (remaining deadline))) (and left (max left 0.0001))))

(defun request-snapshot (m deadline)
  (let ((q (make-snap-request :machine m :image (handler-case (image-identity)
                                                  ;; The disk of a machine that is closed meanwhile is, too
                                                  (error (e) (check-live m) (error e)))))
        (taken nil))
    (module-digest)                     ; here rather than while the machine waits
    (unwind-protect
         (progn
           (setf *snapshot-request* q)
           ;; After it is set: a machine that stops from now on answers it
           (when (machine-result m) (answer-snapshot q (list :stopped)))
           ;; Together: the kernel then drops its cached files first, which are not worth saving
           (raise-irqs (logior (ash 1 +irq-snapshot+) (ash 1 +irq-drop-caches+)))
           (unless (sb-thread:wait-on-semaphore (snap-request-sem q) :timeout (wait-left deadline))
             (error 'deadline-exceeded))
           (destructuring-bind (kind &optional value) (snap-request-answer q)
             (ecase kind
               (:done (setf taken t) value)
               (:blocked (error 'snapshot-blocked :task value))
               (:failed (error 'linux-error :message (format nil "linux: saving the machine: ~a" value) :cause value))
               (:stopped (error (stopped-condition m))))))
      (setf *snapshot-request* nil)
      (answer-snapshot q (list :withdrawn))
      (let ((answer (snap-request-answer q)))
        (when (and (eq (first answer) :done) (not taken)) (snapshot-close (second answer)))))))

(defun machine-snapshot (m &key timeout)
  "Save machine m as it is, its running programs included, and return the snapshot, for restore-machine; snapshot-close gives
   its memory back. The machine stands still while its memory is copied (a few ms for a small one) and then runs on. Waits
   for the guest to boot, at most timeout seconds in all (nil: as long as it takes). Signals snapshot-blocked if a program does not
   come to rest: a stopped one, one that waits for a mount's file system on the host, or a busy machine's now and then, where
   trying again helps.
   What is saved is all of the guest's memory, whatever secrets are in it. What is not: the image's and the mounts' content, connections,
   and what the programs of Cmds and host programs do on the host: they end in the restored machine as if their other end had gone.
   In the saved machine, a program that waits with a time limit (epoll_wait, sigtimedwait) may see EINTR once."
  (let ((deadline (deadline-from timeout)))
    (check-live m)
    (with-state ((machine-state m))
      (check-saveable)
      (vsock-close (dial-machine m deadline)) ; a guest that answers has booted
      (sb-thread:with-mutex (*snapshot-lock* :timeout (wait-left deadline))
        (check-live m)                  ; still
        (return-from machine-snapshot (request-snapshot m deadline)))
      (error 'deadline-exceeded))))

;;; ---- Restoring ----

(defun check-snapshot-fits (s)
  "Before anything of the new machine is made: the kernel loaded, the memory size and the disks attached are the saved machine's."
  (unless (equal (snapshot-kernel s) (module-digest))
    (lerror "linux: the snapshot is of another kernel"))
  (unless (= *ram-bytes* (snapshot-memory-bytes s))
    (lerror "linux: the snapshot is of a machine with ~d bytes of memory, not ~d" (snapshot-memory-bytes s) *ram-bytes*))
  (cond ((or (> (length *disks*) 1) (some #'disk-writable *disks*))
         (lerror "linux: a snapshot can be restored with its image alone, not with a writable disk or several"))
        ((and (snapshot-image s) (zerop (length *disks*)))
         (lerror "linux: the snapshot is of a machine with an image: it has to be given (:image)"))
        ((not (equal (snapshot-image s) (image-identity)))
         (lerror "linux: the snapshot is of a machine with ~:[no image~;another image~]" (snapshot-image s)))))

(defun place-snapshot (s)
  "Make the instantiated kernel the saved one."
  ;; What the module put there, which may have been zeros since; the rest is untouched
  (cl-linux.kernel::%memset cl-linux.kernel::**mem** 0 (initial-memory-bytes))
  (map-saved-runs (lambda (guest saved n) (cl-linux.kernel::%memmove guest saved n)) (snapshot-runs s) (snapshot-area s))
  (setf (m32 *irq-word*) 0)
  (setf (vsock-host-next-port *vsock*) (snapshot-next-port s))
  (vsock-guest-ready *vsock* (snapshot-cid s) (snapshot-max-packet s))
  ;; The clock goes on from the saved time
  (setf *start-time* (- (get-internal-real-time)
                        (floor (snapshot-clock s) (floor 1000000000 internal-time-units-per-second)))))

(defun restore-machine (snapshot &key image env work-dir user (memory-bytes 0) exec-timeout max-exec-output-bytes mounts programs
                                   max-host-programs network join name aliases disconnected console (wasm (default-wasm)) cache jit)
  "Start a machine that goes on from where snapshot was taken, in a fraction of the time a boot takes. Any number of machines
   can be restored from a snapshot, and run at the same time, also with the saved one. The options are new-machine's, and
   none is taken over from the saved machine: image has to be the one it had (its size and first 64 KiB are compared); memory-bytes can be left out; network can be given only if it had one, and
   without it nothing is reached; jit need not be the same. With mounts or programs, or if the saved machine had some, or on a container's image, this waits
   for the guest to take the saved machine's away and to have these. A host program that ran when the snapshot was taken ends with
   exit code 126 here. join, too, can be given only if the saved machine had a network, and this waits with it; the others find the
   machine once this returns. The files of a container's image that hold its name keep the saved one."
  (check-type snapshot snapshot)
  (let ((network (as-network network)) (peer (read-join join name aliases disconnected)) (mounts (resolve-mounts mounts)) (programs (resolve-programs programs)) (m nil))
    (when (and (or network peer) (not (snapshot-network snapshot)))
      (lerror "linux: the snapshot is of a machine without a network: it cannot be given one"))
    (need-guest-end programs peer image)
    (with-snapshot-area (snapshot)
      (setf m (start-new-machine image env work-dir user (if (zerop memory-bytes) (snapshot-memory-bytes snapshot) memory-bytes)
                                 exec-timeout max-exec-output-bytes nil console wasm cache jit
                                 ;; The guest has the device: what it sends has to be refused, not lost
                                 (or network (and (snapshot-network snapshot) (make-network :allow nil)))
                                 peer snapshot)))
    (preparing-machine (m)
      (let ((deadline (deadline-from +prepare-timeout+)) (old (snapshot-programs snapshot)))
        ;; An image's programs need it, and the one that was saved can be of another version
        (when (machine-image-config m) (install-guest-end m deadline))
        (detach-mounts m (snapshot-mounts snapshot) mounts deadline)
        ;; Twice: they can lie under one of the mounts, or in the file system it brings
        (remove-programs m old programs deadline)
        (when mounts
          (mount-all m mounts deadline)
          (remove-programs m old programs deadline))
        (when (and old (null programs) (null (machine-image-config m))) (remove-guest-end m deadline))
        (install-programs m programs max-host-programs deadline)
        (name-machine m deadline)
        ;; Not before: a connection to it starts the guest's end, which was taken away above
        (when peer (peer-found peer))))))
