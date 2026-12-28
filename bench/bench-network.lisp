;;;; What the guest's network carries, 64 MiB at a time. download is the same measurement as go-linux's
;;;; BenchmarkNetworkDownload: wget from an HTTP server on the host's loopback, by a name the rules permit
;;;; (here with a Content-Length, without which wget would take a short answer for a whole one). served is the
;;;; same from a function of this process (make-network's :connect), and upload is nc from a file of the guest to a
;;;; server that reads it all.
;;;; The guest's programs that make or count data, as head and wc, are slower than the network: none is in the way here.
;;;; Each is run NETWORK_BENCH_N times (default 10) after one warm-up run, and the average and the median are reported.
;;;; No other host is contacted.
;;;; sbcl --core kernel.core --non-interactive --load bench/bench-network.lisp
(require :sb-bsd-sockets)
(in-package :cl-linux)

(defconstant +transfer-bytes+ (* 64 1024 1024))
(defparameter *piece* (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0))

(defun send-text (stream control &rest args)
  (write-sequence (map '(vector (unsigned-byte 8)) #'char-code (apply #'format nil control args)) stream))

(defun answer-download (stream)
  "Answer an HTTP request with +transfer-bytes+."
  ;; The request ends with an empty line
  (loop with line = 0
        for byte = (read-byte stream)
        until (and (= byte 10) (zerop line))
        do (case byte (10 (setf line 0)) (13) (t (incf line))))
  (send-text stream "HTTP/1.1 200 OK~c~%Content-Length: ~d~c~%Connection: close~c~%~c~%"
             #\Return +transfer-bytes+ #\Return #\Return #\Return)
  (loop repeat (/ +transfer-bytes+ (length *piece*)) do (write-sequence *piece* stream))
  (finish-output stream))

(defun answer-upload (stream)
  "Read all there is, and answer how much it was."
  (let ((piece (make-array (length *piece*) :element-type '(unsigned-byte 8))))
    (send-text stream "~d" (loop for n = (read-sequence piece stream) sum n while (= n (length piece))))
    (finish-output stream)))

(defun serve-loopback (answer)
  "Answer each connection to a new port of the host's loopback, which is returned, on a thread of its own."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
    (sb-bsd-sockets:socket-listen listener 5)
    (sb-thread:make-thread
     (lambda ()
       (loop (let ((socket (sb-bsd-sockets:socket-accept listener)))
               (sb-thread:make-thread
                (lambda ()
                  (unwind-protect
                       (handler-case
                           (funcall answer (sb-bsd-sockets:socket-make-stream socket :input t :output t :buffering :full
                                                                                     :element-type '(unsigned-byte 8)))
                         (stream-error () nil)) ; the guest gave up: its exit code tells
                    (sb-bsd-sockets:socket-close socket))))))))
    (nth-value 1 (sb-bsd-sockets:socket-name listener))))

(defun bench-run (m script expected)
  (let ((r (machine-exec m (list "sh" "-c" script) :timeout 600)))
    (unless (and (zerop (exec-result-exit-code r)) (string= (exec-result-stdout r) expected))
      (error "~a: exit code ~d: ~a~a" script (exec-result-exit-code r) (exec-result-stdout r) (exec-result-stderr r)))))

(let* ((n (parse-integer (or (sb-ext:posix-getenv "NETWORK_BENCH_N") "10")))
       (download (format nil "127.0.0.1:~d" (serve-loopback #'answer-download)))
       (upload (format nil "127.0.0.1:~d" (serve-loopback #'answer-upload)))
       ;; service.test is known only here; its address is one for documentation
       (*resolve-host* (lambda (name) (declare (ignore name)) (list #xc0000201)))
       (network (make-network :allow '("service.test")
                              :connect (lambda (d)
                                         (ecase (destination-port d) (80 download) (81 #'answer-download) (82 upload)))))
       (m (new-machine :network network)))
  (unwind-protect
       (flet ((measure (name script expected)
                (bench-run m script expected) ; warm-up: the kernel's functions for it are compiled
                (let* ((times (loop repeat n
                                    collect (let ((t0 (now-seconds))) (bench-run m script expected) (- (now-seconds) t0))))
                       (sorted (sort (copy-list times) #'<))
                       (median (/ (+ (elt sorted (floor (1- n) 2)) (elt sorted (floor n 2))) 2))
                       (s (/ (reduce #'+ times) n)))
                  (format t "~&network ~a: ~,1f ms/op, median ~,1f, ~,1f MB/s (~d runs:~{ ~,0f~} ms)~%" name (* 1000 s)
                          (* 1000 median) (/ +transfer-bytes+ s 1d6) n (mapcar (lambda (x) (* 1000 x)) times))
                  (finish-output))))
         (measure "download" "wget -qO /dev/null http://service.test/" "")
         (measure "served" "wget -qO /dev/null http://service.test:81/" "")
         (bench-run m "dd if=/dev/zero of=/tmp/up bs=1M count=64 2>/dev/null" "")
         (measure "upload" "nc service.test 82 < /tmp/up" (princ-to-string +transfer-bytes+)))
    (machine-close m)))
(finish-output)
(sb-ext:exit :code 0 :abort t)
