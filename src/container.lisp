;;;; Machines on a container's image: running programs in its root (go-linux's container.go). The image's file is in
;;;; imagefile.lisp.
(in-package :cl-linux)

(defstruct image-config
  "What a container's image says about its programs. entrypoint and cmd are the image's own program: the program with its first
   arguments, and the arguments it gets when none are given. env is a list of \"NAME=value\"; directory and user (a name or number, with
   \":\" and a group's if it is not the user's own) are nil where the image names none: the root, and root. ports (\"5432/tcp\") and
   volumes are what the image says it listens on and keeps data in; nothing is done with them. stop-signal is the number of the
   signal that asks the program to end, or nil. health-test is how to find out whether it works: \"CMD\" and a program with its
   arguments, or \"CMD-SHELL\" and a command, or nil; the times are in seconds."
  entrypoint cmd env directory user ports volumes stop-signal
  health-test health-interval health-timeout health-start-period health-retries)

;;; ---- The image's root in the guest ----

(defparameter +image-root+ "/run/go-linux/root"
  "Where the guest has the root of a container's image, in the kernel's own file system: the image with an overlay whose changes are
   in the machine's memory")

(defun machine-root (m) "The directory of the guest that m's programs have as their root: \"\" for the guest's own."
  (if (machine-image-config m) +image-root+ ""))

(defparameter +resolve-in-root+
  "resolve() {
	at= rest=$2 links=0
	while [ -n \"$rest\" ]; do
		case $rest in
		/*) rest=${rest#/}; continue;;
		*/*) part=${rest%%/*} rest=${rest#*/};;
		*) part=$rest rest=;;
		esac
		case $part in
		.) ;;
		..) at=${at%/*};;
		*)	if [ -L \"$1$at/$part\" ]; then
				links=$((links + 1))
				[ $links -le 40 ] || { echo \"$2: too many levels of symbolic links\" >&2; return 1; }
				to=$(readlink \"$1$at/$part\" && echo x) || { echo \"$2: the link $part cannot be read\" >&2; return 1; }
				to=${to%?x}
				case $to in /*) at=;; esac
				rest=$to/$rest
			else
				at=$at/$part
			fi;;
		esac
	done
}
"
  "resolve ROOT PATH sets at to where PATH leads for a program whose root is ROOT. ROOT with PATH behind it is not that: a link to
   /etc in the image would lead to the /etc of the kernel's own file system.")

(defparameter +place-in-root+
  (concatenate 'string +resolve-in-root+ "place() {
	resolve \"$1\" \"$2\" || exit 1
	case $at/ in /dev/*|/proc/*|/sys/*)
		[ \"$at\" = \"$2\" ] || { echo \"$2: a link of the image leads to $at\" >&2; exit 1; };;
	esac
}
")
  "place is resolve for what the machine puts at PATH, a clean path. No link may lead it to the devices, which are the kernel's own.")

(defparameter +enter-root+
  (concatenate 'string +resolve-in-root+ "set -e
image=$1.image changes=$1.changes
mkdir -p \"$1\" \"$image\" \"$changes\"
mount -t erofs -o ro /dev/wda \"$image\"
mount -t tmpfs -o mode=755,size=80% tmpfs \"$changes\"
mkdir \"$changes/upper\" \"$changes/work\"
chown \"$(stat -c %u:%g \"$image\")\" \"$changes/upper\"
chmod \"$(stat -c %a \"$image\")\" \"$changes/upper\"
mount -t overlay overlay -o \"lowerdir=$image,upperdir=$changes/upper,workdir=$changes/work\" \"$1\"
for d in proc sys dev; do
	if [ -L \"$1/$d\" ] || [ ! -d \"$1/$d\" ]; then rm -f \"$1/$d\"; mkdir \"$1/$d\"; fi
done
resolve \"$1\" /tmp
[ -d \"$1$at\" ] || mkdir -p -m 1777 \"$1$at\"
resolve \"$1\" /etc
case $at/ in /dev/*|/proc/*|/sys/*) rm \"$1/etc\"; at=/etc;; esac
[ ! -L \"$1/etc\" ] || { rm \"$1/etc\"; ln -s \".$at\" \"$1/etc\"; }
etc=$1$at
mkdir -p \"$etc\"
mount -t sysfs sysfs \"$1/sys\"
mount --rbind /dev \"$1/dev\"
for f in resolv.conf hosts hostname; do
	if [ -L \"$etc/$f\" ] || [ ! -f \"$etc/$f\" ]; then rm -f \"$etc/$f\"; fi
done
[ ! -s /etc/resolv.conf ] || cat /etc/resolv.conf > \"$etc/resolv.conf\"
[ -e \"$etc/hosts\" ] || echo '127.0.0.1 localhost' > \"$etc/hosts\"
name=$(hostname)
echo \"$name\" > \"$etc/hostname\"
[ -z \"$(tail -c 1 \"$etc/hosts\")\" ] || echo >> \"$etc/hosts\"
echo \"127.0.0.1 $name\" >> \"$etc/hosts\"
\"$2\" \"$1\"")
  "Makes the image's root, $1: the image, the machine's first disk, under an overlay, with the kernel's file systems and the devices, the
   name servers of the machine's network and the machine's own name, and processes of its own ($2 is the guest end's init, which mounts
   their /proc). The three files are the machine's: what the image has there is replaced unless it is a file. /etc may be a link, but
   to a place in the image, and relative: init opens files in it from outside the root.")

(defun enter-image (m deadline)
  "Make the root of m's container image, if it has one."
  (when (machine-image-config m)
    (install-guest-end m deadline)
    (prepare-guest m "the image's root" (list "sh" "-c" +enter-root+ "sh" +image-root+ +guest-init+) :deadline deadline)))

(defun mount-command (m export path read-only)
  "The guest's command that mounts the host's export at path."
  (let ((options (and read-only '("ro"))))
    (if (machine-image-config m)
        (list* "sh" "-c" (concatenate 'string +place-in-root+ "place \"$1\" \"$2\"
[ -n \"$at\" ] || { echo 'a mount cannot replace the root' >&2; exit 1; }
at=$1$at helper=$3 name=$4
shift 4
exec \"$helper\" 9p \"$name\" \"$at\" \"$@\"")
               "sh" +image-root+ path *mount-helper* export options)
        (list* *mount-helper* "9p" export path options))))

(defun install-program-command (m path)
  "The guest's command that makes the executable file path of its input. The file is replaced, whatever it is, but links to its directory are
   followed."
  (if (machine-image-config m)
      (list "sh" "-c" (concatenate 'string +place-in-root+ "place \"$1\" \"${2%/*}\"
set -- \"$1$at/${2##*/}\"
" +install-program+)
            "sh" +image-root+ path)
      (list "sh" "-c" +install-program+ "sh" path)))

(defun rooted-command (m args)
  "The command of a program that the machine runs for itself, as root: in m's image it has the image's root, but is no process of the
   image's own. It may hold as many files open as the image's programs."
  (append (list "sh" "-c" "ulimit -n 1048576 && exec \"$@\"" "sh")
          (and (machine-image-config m) (list "chroot" +image-root+))
          args))

;;; ---- The image's programs ----

(defun image-program (m c)
  "The guest's command that runs c's program in m's image: the guest's end enters the image's root for it, with what the image says of its
   programs under what the machine and c say."
  (let* ((config (machine-image-config m)) (tm (cmd-terminal c))
         (env (append (and tm (list (format nil "TERM=~a" (if (plusp (length (terminal-term tm))) (terminal-term tm) "xterm-256color"))))
                      (image-config-env config) (machine-env m) (cmd-env c)))
         (args (append (list (or (cmd-user c) (machine-user m) (image-config-user config) "")
                             (or (cmd-dir c) (machine-work-dir m) (image-config-directory config) "")
                             (princ-to-string (length env)))
                       env (cmd-args c))))
    (when (some (lambda (a) (find (code-char 0) a)) args)
      (error 'linux-error :message (format nil "linux: cannot run ~s: a NUL in its arguments or environment" (first (cmd-args c)))
                          :cause (make-errno :einval)))
    (list* +guest-enter+ +image-root+ args)))

(defun machine-entrypoint (m &rest args)
  "A Cmd that runs the program of m's container image, as docker run does: the image's entrypoint with args, or without args
   with the image's own default arguments. An error if m has no such image, or the image names no program."
  (let ((config (or (machine-image-config m) (lerror "linux: the machine has no container's image, and so no program of one"))))
    (apply #'machine-command m
           (or (append (image-config-entrypoint config) (or args (image-config-cmd config)))
               (lerror "linux: the machine's image names no program: give one (machine-command)")))))
