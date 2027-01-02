;;;; Write src/first.lisp: the names of the kernel's functions that common uses of a machine call, for compile-kernel.
;;;; To be run again when the kernel changes; with an image of Alpine Linux (cl-linux save -o alpine.img alpine:3.22), and OpenSSL's
;;;; openssl in PATH, which is the server of a package index over TLS. No other host is contacted. What is in one
;;;; file in the kernel's part of CL_LINUX_CACHE (first-*.fasl, more-*.fasl) stays in the list: with an empty directory there, which takes five minutes, it holds only what is called
;;;; now. A few functions are called only if time passes just so, and are missing then.
;;;;   UNKERNEL_WASM=... GO_LINUX_GUEST_END=... IMAGE=alpine.img sbcl --non-interactive --load scripts/load.lisp --load scripts/first-functions.lisp
(in-package :cl-linux)

(defvar *seen* (make-hash-table))
(defun seen (what)
  (let ((functions 0) (octets 0))
    (loop for i being the hash-keys of *compiled*
          unless (gethash i *seen*)
            do (setf (gethash i *seen*) t) (incf functions) (incf octets (function-size i)))
    (format t "~&~10a ~5d more functions of ~7d octets~%" what functions octets)
    (finish-output)))

(defun sh (m script) (machine-run m (list "sh" "-c" script) :output :string))

(defparameter *script* "ls -la / | sort | head -3; echo a > /tmp/x; cat /tmp/x; mkdir -p /tmp/d; mv /tmp/x /tmp/d/; ln -s d /tmp/l; chmod 700 /tmp/d; rm -r /tmp/d;
 echo b >> /etc/hosts; grep -r root /etc | wc -l; ps; df; date; sleep 0.01; true & wait; (sleep 9 & kill $!); uname -a; seq 20000 | gzip | gunzip | md5sum; id; tar -c /etc | tar -t | wc -l")

(defun on-terminal (m script)
  (let ((c (machine-command m "sh" "-c" script)))
    (setf (cmd-stdout c) (constantly nil) (cmd-terminal c) (make-terminal :rows 24 :cols 80))
    (cmd-run c)))

(defparameter *serve-packages* ; the checksums begin with digits of all kinds: apk's hash table is slow with others
  "cat /mnt/cert >> /etc/ssl/certs/ca-certificates.crt; echo 192.0.2.1 apk.test >> /etc/hosts
 echo https://apk.test > /etc/apk/repositories; mkdir -p /mnt/aarch64 /tmp/i; cd /tmp/i; echo test > DESCRIPTION; echo hello > /mnt/hello
 seq 25000 | awk '{printf \"C:Q1%08d%018d0=\\nP:package-%d\\nV:1.0-r0\\nA:aarch64\\nS:1000\\nI:4000\\nT:A package\\nU:https://apk.test/\\nL:MIT\\no:package\\nD:so:libc.musl-aarch64.so.1\\np:cmd:c%d=1.0-r0\\n\\n\", $1 * 7654321 % 99999989, $1, $1, $1}' > APKINDEX
 tar -cz DESCRIPTION APKINDEX > /mnt/aarch64/APKINDEX.tar.gz")

(defun call-with-tls-server (directory function)
  "Call function with the port of 127.0.0.1 where the files of directory are served over TLS, for the name apk.test."
  (flet ((openssl (wait &rest args) (sb-ext:run-program "openssl" args :search t :wait wait :directory directory)))
    (unless (= 0 (sb-ext:process-exit-code (openssl t "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "2" "-subj" "/CN=apk.test"
                                                    "-addext" "subjectAltName=DNS:apk.test" "-keyout" "identity" "-out" "cert")))
      (error "openssl made no certificate"))
    (let* ((port (+ 20000 (random 20000 (make-random-state t))))
           (server (openssl nil "s_server" "-accept" (format nil "127.0.0.1:~d" port) "-cert" "cert" "-key" "identity" "-WWW" "-http_server_binmode")))
      (sleep 1)
      (unwind-protect (progn (unless (sb-ext:process-alive-p server) (error "openssl s_server did not start"))
                             (funcall function port))
        (when (sb-ext:process-alive-p server) (sb-ext:process-kill server 15))
        (sb-ext:process-wait server)))))

(let ((image (or (sb-ext:posix-getenv "IMAGE") (error "set IMAGE")))
      (directory (open-host-dir (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp"))))
      (out (merge-pathnames "../src/first.lisp" *load-truename*)))
  (with-machine (m) (machine-exec m '("true")) (seen "true") (sh m (concatenate 'string *script* "; true")) (seen "shell"))
  (with-machine (m :image image) (machine-exec m '("true")) (seen "image") (sh m (concatenate 'string *script* "; true")) (seen "its shell"))
  (with-machine (m :image image :mounts (list (make-mount :path "/mnt" :fs directory)))
    (sh m "ls /mnt | head -2; mkdir /mnt/first-functions; cd /mnt/first-functions; echo a > a; cat a; mv a b; rm b; cd /; rmdir /mnt/first-functions; true")
    (seen "mount"))
  (let ((*resolve-host* (constantly (list #xc0000201))))
    (flet ((serve (s)
             (loop until (string= (string-right-trim '(#\Return) (read-line s)) ""))
             (format s "HTTP/1.0 200 OK~c~%~c~%~a" #\Return #\Return (make-string 100000 :initial-element #\a))))
      (with-machine (m :image image :network (make-network :allow t :private t :connect (constantly #'serve)))
        (format t "~a" (sh m "wget -T 60 -qO- http://www.example.com/ | wc -c; true"))
        (seen "network"))))
  (host-dir-close directory)
  (let ((path (sb-posix:mkdtemp (format nil "~a/first-functions.XXXXXX" (string-right-trim "/" (or (sb-ext:posix-getenv "TMPDIR") "/tmp"))))))
    (setf directory (open-host-dir path))
    (unwind-protect
         (call-with-tls-server
          path (lambda (port)
                 (with-machine (m :image image :memory-bytes (* 512 1024 1024) :mounts (list (make-mount :path "/mnt" :fs directory))
                                  :network (make-network :allow '("192.0.2.1:443") :connect (constantly (format nil "127.0.0.1:~d" port))))
                   (sh m *serve-packages*) (seen "an index")
                   (on-terminal m "ls /; stty -a; ps") (seen "terminal")
                   (unless (search "hello" (sh m "wget -T 20 -qO- https://apk.test/hello")) (error "nothing came over TLS"))
                   (seen "TLS")
                   (format t "~a" (sh m "apk update --allow-untrusted 2>&1; apk update --allow-untrusted 2>&1"))
                   (sh m "apk add --allow-untrusted --no-network -s package-1 2>&1; apk del busybox-binsh 2>&1; apk info; true")
                   (seen "apk"))))
      (host-dir-close directory)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname path) :validate t)))
  (with-open-file (s out :direction :output :if-exists :supersede)
    (format s ";;;; The kernel's functions that common uses of a machine call, by name. Made by scripts/first-functions.lisp.~%(in-package :cl-linux)~%~%(defparameter *first-functions*~%  '(~{~<~%    ~1,130:;~s~>~^ ~}))~%"
            (sort (loop for i being the hash-keys of *seen* collect (fname-of i)) #'string<))))
