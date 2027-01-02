#!/bin/sh
# Follow README.md on a fresh computer, as its reader would: all commands and forms are taken from it.
#
#   sh tests/readme.sh      # with Roswell and expect installed
#
# It installs into the home directory, so it refuses one in which Roswell, Quicklisp or cl-linux has been used: run it in a container or a
# virtual machine. What it clones from GitHub as cl-linux is this repository's last commit. All else comes from the network:
# SBCL, Quicklisp, the kernel, alpine's image from Docker Hub and the page of example.com.
set -eu
cd "$(dirname "$0")/.."
# Roswell looks there, whatever HOME says
[ "$HOME" = "$(eval echo "~$(id -un)")" ] || { echo "HOME is not this user's home directory" >&2; exit 2; }
for d in .roswell quicklisp .cache/cl-linux .cache/common-lisp; do
  [ ! -e "$HOME/$d" ] || { echo "$HOME/$d is there: this is for a fresh computer" >&2; exit 2; }
done
unset UNKERNEL_WASM GO_LINUX_GUEST_END CL_LINUX_CACHE CL_LINUX_JOBS CL_SOURCE_REGISTRY ASDF_OUTPUT_TRANSLATIONS SBCL_HOME ROSWELL_HOME ROS_OPTS XDG_CACHE_HOME XDG_CONFIG_HOME
T=$(mktemp -d); export T

# The first block of LANGUAGE after the line that begins with START
block() { # START LANGUAGE [FILE]
  awk -v start="$1" -v fence="\`\`\`$2" '
    !found { found = index($0, start) == 1; next }
    inside && /^```/ { ended = 1; exit }
    inside { print }
    $0 == fence { inside = 1 }
    END { exit !ended }' "${3:-README.md}" || { echo "${3:-README.md}: no block of $2 after \"$1\"" >&2; exit 1; }
}
block 'With [Roswell]' sh > "$T/roswell"
block 'With Quicklisp' sh > "$T/quicklisp.sh"
block 'With Quicklisp' lisp > "$T/quicklisp.lisp"
block '# cl-linux' lisp > "$T/example.lisp"

# The Japanese one has the same commands
commands() { sed 's/ *#.*//' "$1"; }
block '[Roswell]' sh README.ja.md > "$T/roswell.ja"
commands "$T/roswell" > "$T/en"; commands "$T/roswell.ja" > "$T/ja"
commands "$T/quicklisp.sh" >> "$T/en"; block 'Quicklisp' sh README.ja.md | commands - >> "$T/ja"
sed 's/ *;.*//' "$T/quicklisp.lisp" >> "$T/en"; block 'Quicklisp' lisp README.ja.md | sed 's/ *;.*//' >> "$T/ja"
diff "$T/en" "$T/ja" || { echo "README.md and README.ja.md have other commands" >&2; exit 1; }

# A copy, as git trusts only what the user owns; its URL is asked for with .git and without
mkdir "$T/cl-linux"; cp -R .git "$T/cl-linux/.git"
GIT_CONFIG_GLOBAL=$T/gitconfig; export GIT_CONFIG_GLOBAL
for url in https://github.com/kawakami-o3/cl-linux.git https://github.com/kawakami-o3/cl-linux; do
  git config --global --add "url.file://$T/cl-linux.insteadOf" "$url"
done

head=$(git -C "$T/cl-linux" rev-parse HEAD)
cloned() { [ "$(git -C "$1" rev-parse HEAD)" = "$head" ] || { echo "$1 is not the commit to test" >&2; exit 1; }; }

echo "=== With Roswell"
expect tests/readme.exp "$T/roswell"
cloned "$HOME/.roswell/local-projects/kawakami-o3/cl-linux"

echo "=== With Quicklisp, in the SBCL that Roswell has installed"
sbcl=$(ls "$HOME"/.roswell/impls/*/*/sbcl-bin/*/bin/sbcl)
"$sbcl" --version
curl -fsSL -o "$T/install.lisp" https://beta.quicklisp.org/quicklisp.lisp
sum=$( (sha256sum "$T/install.lisp" 2>/dev/null || shasum -a 256 "$T/install.lisp") | cut -d' ' -f1)
[ "$sum" = 4a7a5c2aebe0716417047854267397e24a44d0cce096127411e9ce9ccfeb2c17 ] || { echo "quicklisp.lisp: its SHA-256 is $sum" >&2; exit 1; }
"$sbcl" --non-interactive --no-userinit --load "$T/install.lisp" --eval '(quicklisp-quickstart:install)'
sh -ex "$T/quicklisp.sh"
cloned "$HOME/quicklisp/local-projects/cl-linux"
# What the README says the example returns follows it in comments
cat > "$T/run.lisp" <<'END'
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load "quicklisp.lisp")
(let* ((text (uiop:read-file-string "example.lisp"))
       (at (search ";; => " text))
       (said (format nil "~{~a~^~%~}" (mapcar (lambda (line) (subseq line 3)) (remove "" (uiop:split-string (subseq text at) :separator '(#\Newline)) :test #'equal))))
       (got (format nil "=> ~{~s~^, ~}" (multiple-value-list (eval (read-from-string text))))))
  (format t "~&~a~%" got)
  (unless (equal got said) (format t "README.md says: ~a~%" said) (uiop:quit 1)))
END
(cd "$T" && "$sbcl" --non-interactive --no-userinit --load run.lisp)
echo "all of the README's steps worked"
