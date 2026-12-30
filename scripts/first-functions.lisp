;;;; Write src/first.lisp: the names of the kernel's functions that common uses of a machine call, for compile-kernel. To be run again
;;;; when the kernel changes; with an image that has a shell (cl-linux save alpine:3.22 alpine.img). No other host is contacted.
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
        (format t "~a" (sh m "wget -T 5 -qO- http://www.example.com/ | wc -c; true"))
        (seen "network"))))
  (host-dir-close directory)
  (with-open-file (s out :direction :output :if-exists :supersede)
    (format s ";;;; The kernel's functions that common uses of a machine call, by name. Made by scripts/first-functions.lisp.~%(in-package :cl-linux)~%~%(defparameter *first-functions*~%  '(~{~<~%    ~1,130:;~s~>~^ ~}))~%"
            (sort (loop for i being the hash-keys of *seen* collect (fname-of i)) #'string<))))
