;;;; Boot the kernel from _start.
;;;; sbcl --load scripts/load.lisp --load scripts/boot.lisp
(in-package :cl-linux)
(use-new-state)

(defparameter *wasm* (default-wasm))
(defparameter *cache-dir* (default-cache))
(defparameter *timeout* (let ((s (sb-ext:posix-getenv "BOOT_TIMEOUT"))) (if s (parse-integer s) 3600)))

;; BOOT_DISKS: disks (files) to attach to the guest. Comma-separated, in the order /dev/wda, /dev/wdb, ... (up
;; to 16). Append :rw to make one writable. Paths cannot contain commas
(let ((spec (sb-ext:posix-getenv "BOOT_DISKS")))
  (when (and spec (plusp (length spec)))
    (attach-disks spec)
    (format t "~&disks: ~{~a~^, ~}~%" (map 'list (lambda (d) (format nil "~a (~d bytes~:[~;, rw~])" (disk-path d) (disk-size d) (disk-writable d))) *disks*))))
(format t "~&cmdline: ~a~%" (instantiate *wasm* *cache-dir*))
(finish-output)
(start-monitor (let ((s (sb-ext:posix-getenv "BOOT_MONITOR"))) (if s (parse-integer s) 20)))
;; BOOT_INPUT: a string to send to the console (\n is a newline). Sent one line at a time, starting after
;; BOOT_INPUT_DELAY seconds, every BOOT_INPUT_GAP seconds.
;; BOOT_INPUT_FILE: read the lines to send from a file (takes precedence over BOOT_INPUT). BOOT_STOP_MARKER: stop
;; when this is output.
(setf *stop-marker* (sb-ext:posix-getenv "BOOT_STOP_MARKER"))
(let ((in (let ((f (sb-ext:posix-getenv "BOOT_INPUT_FILE")))
            (if f
                (with-open-file (s f) (format nil "~{~a~^\\n~}" (loop for l = (read-line s nil) while l collect l)))
                (sb-ext:posix-getenv "BOOT_INPUT")))))
  (when in
    (let ((delay (parse-integer (or (sb-ext:posix-getenv "BOOT_INPUT_DELAY") "60")))
          (gap (parse-integer (or (sb-ext:posix-getenv "BOOT_INPUT_GAP") "30")))
          (lines (loop with start = 0 for p = (search "\\n" in :start2 start)
                       collect (subseq in start p) while p do (setf start (+ p 2)))))
      (sb-thread:make-thread
       (lambda ()
         (sleep delay)
         (dolist (l lines)
           (format *error-output* "~&[input] ~s~%" l)
           (queue-input (sb-ext:string-to-octets (format nil "~a~c" l #\Newline)))
           (sleep gap)))
       :name "input"))))
(let* ((t0 (get-internal-real-time))
       (r (boot :timeout *timeout*)))
  (format t "~&~%=== result: ~s~%=== ~,1fs, ~d functions loaded, ~d task switches, ~d threads created~%"
          r (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))
          (hash-table-count *compiled*) (switches) *threads-created*)
  (finish-output)
  (sb-ext:exit :code 0 :abort t))
