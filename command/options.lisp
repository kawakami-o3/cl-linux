;;;; Reading the command's arguments.
(in-package :cl-linux/command)

(defun leave (code) (throw 'leave code))

(defun complain (e) (ignore-errors (format *error-output* "cl-linux: ~a~%" e) (finish-output *error-output*)))

(defun usage ()
  (format *error-output* "~
usage: cl-linux [--image PATH] [--memory MIB] [--allow HOST[:PORT]]... [--allow-private HOST[:PORT]]...
                [--user USER] [--timeout SECONDS] [-t] [--] PROGRAM [ARG...]
       cl-linux console [--image PATH] [--memory MIB] [--allow HOST[:PORT]]... [--allow-private HOST[:PORT]]...
                [--timeout SECONDS]
       cl-linux run [-p [HOST:]HOSTPORT:PORT[/udp]]... [-v DIR:PATH[:ro]]... [-e NAME=VALUE]... [-w DIR] [-u USER]
                [-m MIB] [--entrypoint PROGRAM] [-t] [-i] [--allow HOST[:PORT]]... [--allow-private HOST[:PORT]]...
                [--jit on|direct] IMAGE [ARG...]
       cl-linux pull IMAGE...
       cl-linux images
       cl-linux rmi IMAGE...
       cl-linux save -o FILE IMAGE
       cl-linux bundle -o FILE [run's options] IMAGE [ARG...]    an executable that does what run would; its arguments replace ARG...
       cl-linux bundle -o FILE                                   an executable of this command, with the kernel in it
       cl-linux fetch [-y]                                       get the kernel and the guest's end, which the others need; -y: do not ask
HOST: example.com, '*.example.com', 203.0.113.0/24, or '*' (quote a *: the shell would take it for files)
--allow-private is --allow for internal networks and this host too; give it addresses, with their ports
IMAGE: a registry's (redis:7, ghcr.io/owner/name), an id that images shows, or the path of an archive of docker save
A program of the guest called run, pull, images, rmi, save, bundle or fetch: cl-linux -- run
")
  (leave 2))

(defun misuse (control &rest args) (complain (apply #'format nil control args)) (leave 2))

(defun number-of (s) (and (plusp (length s)) (every (lambda (c) (char<= #\0 c #\9)) s) (parse-integer s)))

(defparameter *options*
  '((:image :value "--image") (:memory :number "--memory" "-m") (:user :value "--user" "-u") (:timeout :number "--timeout")
    (:allow :list "--allow") (:allow-private :list "--allow-private") (:terminal :flag "-t" "--tty") (:interactive :flag "-i" "--interactive")
    (:publish :list "-p" "--publish") (:volume :list "-v" "--volume") (:env :list "-e" "--env") (:directory :value "-w" "--workdir")
    (:entrypoint :value "--entrypoint") (:jit :value "--jit") (:output :value "-o" "--output") (:yes :flag "-y" "--yes"))
  "Each option: its key, what is behind it (a :list is of those of all its uses) and how it is written.")

(defun read-options (argv known)
  "The options that argv begins with, those of known, as a plist; and the rest of argv. A value may be the next argument, or follow a =, or
   a letter; letters without a value may be written together (-it)."
  (let ((options '()))
    (labels ((find-option (name)
               (let ((o (find name *options* :test (lambda (name o) (member name (cddr o) :test #'string=)))))
                 (if (and o (member (first o) known)) o (usage))))
             (put (o value)
               (destructuring-bind (key kind &rest names) o
                 (declare (ignore names))
                 (ecase kind
                   ((:flag :value) (setf (getf options key) value))
                   (:number (setf (getf options key) (or (number-of value) (usage))))
                   (:list (setf (getf options key) (append (getf options key) (list value)))))))
             (next () (if argv (pop argv) (usage)))
             (long (arg)
               (let* ((equals (position #\= arg)) (o (find-option (subseq arg 0 equals))))
                 (cond ((not (eq (second o) :flag)) (put o (if equals (subseq arg (1+ equals)) (next))))
                       (equals (usage))
                       (t (put o t)))))
             (letters (arg)
               (loop for i from 1 below (length arg)
                     do (let ((o (find-option (format nil "-~c" (char arg i)))) (behind (subseq arg (1+ i))))
                          (cond ((eq (second o) :flag) (put o t))
                                ((string= behind "") (put o (next)))
                                (t (put o (if (char= #\= (char behind 0)) (subseq behind 1) behind)) (return)))))))
      (loop while (and argv (plusp (length (first argv))) (char= #\- (char (first argv) 0)))
            do (let ((arg (pop argv)))
                 (cond ((string= arg "--") (return))
                       ((string= arg "-") (usage))
                       ((uiop:string-prefix-p "--" arg) (long arg))
                       (t (letters arg))))))
    (values options argv)))

(defun network (options)
  "What the guest may reach, by --allow and --allow-private; nil without either."
  (let ((allow (getf options :allow)) (private (getf options :allow-private)))
    (when (or allow private)
      (handler-case (make-network :allow (append allow private) :private private)
        (linux-error (e) (complain e) (leave 2))))))

(defun parse-port (spec)
  "[HOST:]HOSTPORT:PORT[/udp] -> the network, the host's address and the guest's."
  (flet ((bad (&optional (why "want [HOST:]HOSTPORT:PORT[/udp]")) (misuse "-p ~a: ~a" spec why)))
    (let* ((slash (position #\/ spec)) (network (if slash (subseq spec (1+ slash)) "tcp")) (rest (subseq spec 0 slash))
           (last (or (position #\: rest :from-end t) (bad))) (before (position #\: rest :end last :from-end t))
           (host (if before (subseq rest 0 before) "127.0.0.1"))
           (host-port (number-of (subseq rest (if before (1+ before) 0) last))) (guest-port (number-of (subseq rest (1+ last)))))
      (unless (and (member network '("tcp" "udp") :test #'string=) host-port guest-port (<= host-port 65535) (<= 1 guest-port 65535)) (bad))
      (unless (or (string= host "localhost")
                  (let ((parts (uiop:split-string host :separator "."))) (and (= 4 (length parts)) (every (lambda (p) (let ((n (number-of p))) (and n (<= n 255)))) parts))))
        (bad "HOST is an IPv4 address of this computer, or localhost"))
      (list network (format nil "~a:~d" host host-port) (format nil "127.0.0.1:~d" guest-port)))))

(defun parse-volume (spec)
  "DIR:PATH[:ro] -> the host's directory, the guest's path and whether the guest may only read."
  (destructuring-bind (&optional (host "") (guest "") (mode "rw") &rest more) (uiop:split-string spec :separator ":")
    (when (or more (string= host "") (not (uiop:string-prefix-p "/" guest)) (not (member mode '("ro" "rw") :test #'string=)))
      (misuse "-v ~a: want DIR:PATH[:ro]" spec))
    (unless (member (subseq host 0 (or (position #\/ host) (length host))) '("" "." "..") :test #'string=)
      (misuse "-v ~a: there are no named volumes: DIR is a directory's path, as ./~a" spec host))
    (list (if (char= #\/ (char host 0)) host (format nil "~a/~a" (string-right-trim "/" (sb-posix:getcwd)) host)) guest (string= mode "ro"))))

(defun parse-env (specs)
  "NAME=VALUE as it is; NAME alone has this process's value, and is left out if there is none."
  (loop for spec in specs
        for equals = (position #\= spec) for own = (and (null equals) (plusp (length spec)) (sb-ext:posix-getenv spec))
        when (or (eql equals 0) (string= spec "")) do (misuse "-e ~a: want NAME=VALUE" spec)
        when equals collect spec
        when own collect (format nil "~a=~a" spec own)))
