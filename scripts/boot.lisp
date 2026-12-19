;;;; カーネルを _start から起動する。
;;;; sbcl --load scripts/load.lisp --load scripts/boot.lisp
(in-package :cl-linux)

(defparameter *wasm* (default-wasm))
(defparameter *cache-dir* (default-cache))
(defparameter *timeout* (let ((s (sb-ext:posix-getenv "BOOT_TIMEOUT"))) (if s (parse-integer s) 3600)))

;; BOOT_DISKS: ゲストに付けるディスク (ファイル)。カンマ区切りで /dev/wda, /dev/wdb, ... の順 (16 枚まで)。
;; 末尾に :rw で書き込み可。パスにカンマは使えない
(let ((spec (sb-ext:posix-getenv "BOOT_DISKS")))
  (when (and spec (plusp (length spec)))
    (attach-disks spec)
    (format t "~&disks: ~{~a~^, ~}~%" (map 'list (lambda (d) (format nil "~a (~d bytes~:[~;, rw~])" (disk-path d) (disk-size d) (disk-writable d))) *disks*))))
(format t "~&cmdline: ~a~%" (instantiate *wasm* *cache-dir*))
(finish-output)
(start-monitor (let ((s (sb-ext:posix-getenv "BOOT_MONITOR"))) (if s (parse-integer s) 20)))
;; BOOT_INPUT: コンソールへ送る文字列 (\n は改行)。BOOT_INPUT_DELAY 秒後から 1 行ずつ、BOOT_INPUT_GAP 秒おきに送る。
;; BOOT_INPUT_FILE: 送る行をファイルから読む (BOOT_INPUT より優先)。BOOT_STOP_MARKER: これが出力されたら終える。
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
          (hash-table-count *compiled*) *switches* *threads-created*)
  (finish-output)
  (sb-ext:exit :code 0 :abort t))
