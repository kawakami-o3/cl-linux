#!/bin/sh
# What the tests need, on a fresh arm64 computer with macOS or Linux (.github/workflows/ci.yml):
#
#   sh scripts/ci-setup.sh DIRECTORY      # fetches into DIRECTORY, and writes DIRECTORY/env for `.`
#
# SBCL, the libraries of cl-linux/oci, the kernel, that for several processors, go-linux's program in the guest and a distribution's
# image. Each is of one version,
# and checked: by its SHA-256, or by the commit's name. Then the kernel's functions are compiled, and a core
# with them is made: that takes all processors for some minutes, or as many as PRECOMPILE_WORKERS says. What is there already is kept.
set -eu
cd "$(dirname "$0")/.."
mkdir -p "$1"; D=$(cd "$1" && pwd)
mkdir -p "$D/libraries" "$D/cache"

fetch() { # URL SHA-256 FILE
  [ -f "$3" ] && return
  curl -fsSL --retry 3 --max-time 600 -o "$3.part" "$1"
  got=$( (sha256sum "$3.part" 2>/dev/null || shasum -a 256 "$3.part") | cut -d' ' -f1)
  [ "$got" = "$2" ] || { echo "$1: its SHA-256 is $got, not $2" >&2; exit 1; }
  mv "$3.part" "$3"
}

case $(uname -s)-$(uname -m) in
Linux-aarch64) sbcl=linux-glibc2.39 sum=3fa618c910317f9256dba0ff0aa527ee514650d8080657dccad8139734f5fc87 ;;
Darwin-arm64) sbcl=darwin sum=0ae48ee03de8d3962f7aedc10ea29aea7015bbe80764f3dee7bad40c5908c4e2 ;;
*) echo "not for this computer" >&2; exit 1 ;;
esac
if [ ! -f "$D/sbcl/whole" ]; then
  fetch https://github.com/roswell/sbcl_bin/releases/download/2.6.11/sbcl-2.6.11-arm64-$sbcl-binary.tar.bz2 $sum "$D/sbcl.tar.bz2"
  mkdir -p "$D/sbcl-files"
  tar xjf "$D/sbcl.tar.bz2" -C "$D/sbcl-files" --strip-components 1
  (cd "$D/sbcl-files" && INSTALL_ROOT="$D/sbcl" sh install.sh > "$D/sbcl.log" 2>&1) || { cat "$D/sbcl.log"; exit 1; }
  touch "$D/sbcl/whole"
fi

# The libraries' git repositories, at one commit: its name is a checksum of all in it
commit() { # NAME URL COMMIT
  [ -d "$D/libraries/$1" ] && return
  git init -q "$D/part-$1"
  git -C "$D/part-$1" fetch -q --depth 1 "$2" "$3"
  git -C "$D/part-$1" checkout -q "$3"
  mv "$D/part-$1" "$D/libraries/$1"
}
commit alexandria https://gitlab.common-lisp.net/alexandria/alexandria.git f283e25efbe9f4323419a138b22ad2fc027f6641
commit decompress https://github.com/se-mz/decompress.git 4e6165cb7bbd071c6d47ee31aebfd7479e6f7621
commit ironclad https://github.com/sharplispers/ironclad.git 27a0ed6f8ede6383c4526ffcd8b0f2b86daf9dc3
commit trivial-gray-streams https://github.com/trivial-gray-streams/trivial-gray-streams.git f72f374cefce2fbbf2fb4184b617e8eb939f8f45
commit zstd-pure https://github.com/modus-lisp/zstd-pure.git ce872bae94d8371ca78df858fb97e7db564afa57
quicklisp() { # PROJECT DATE FILE SHA-256
  [ -d "$D/libraries/${3%.tgz}" ] && return
  fetch "http://beta.quicklisp.org/archive/$1/$2/$3" "$4" "$D/$3"
  mkdir -p "$D/part-$1"
  tar xzf "$D/$3" -C "$D/part-$1"
  mv "$D/part-$1/${3%.tgz}" "$D/libraries/"
}
quicklisp bordeaux-threads 2024-10-12 bordeaux-threads-v0.9.4.tgz 7646fe243a5f12274e7d3296b03b178c12c21d03f8eab4805147d6f1ecac3024
quicklisp closer-mop 2026-12-26 closer-mop-20261226-git.tgz 43d16134ed528e6eb1108e2fe2773d33614202e8f50b9f6a5c3839b0f0b78e44
quicklisp documentation-utils 2026-12-26 documentation-utils-20261226-git.tgz 84b283851cac877c76cd84984b7867ca699e7f1e5b7186a234a7e6033f187cc0
quicklisp flexi-streams 2024-10-12 flexi-streams-20241012-git.tgz f0437d3f4432e1ddab720da7de0df277baa7a05ec86fad297e00ec8045a3dd54
quicklisp float-features 2026-12-26 float-features-20261226-git.tgz 7e082bca1f27428cabc716b46f661bf6e346d70d9dadf3fcb952a0e1973bf7cf
quicklisp global-vars 2026-11-29 global-vars-20261129-git.tgz bd45f881a87cfdb174a0941843cfd7e659439020c161dca52838eaef2915c5b7
quicklisp jzon 2024-10-12 jzon-v1.1.4.tgz 922ab1bc38740b8a469f9b910b1e18e60308a43362f5cd643a4d1697a420df68
quicklisp trivial-features 2026-12-26 trivial-features-20261226-git.tgz 795fafb4d8ad0cb8da4a4e6524fdb29ad46cf6cd3372d88b865bbf8922b4b239
quicklisp trivial-garbage 2026-12-26 trivial-garbage-20261226-git.tgz 063e28b9181d73d71d05671a08efd68294e869b05c9db3e71f3faa3f221c3c14
quicklisp trivial-indent 2026-12-26 trivial-indent-20261226-git.tgz 22cbcfe7a335792e14c4ca3e72a4b607f26310513a96a89794d1a38b40f7e971

# The project's own way to fetch its two files, which checks them
PATH="$D/sbcl/bin:$PATH" XDG_CACHE_HOME="$D/cache" CL_LINUX_CACHE="$D/kernel"
export PATH XDG_CACHE_HOME CL_LINUX_CACHE
unset UNKERNEL_WASM GO_LINUX_GUEST_END
lisp() { sbcl --noinform --non-interactive --no-userinit --load scripts/load.lisp "$@"; }
lisp --eval '(unless (cl-linux:fetch-parts :ask nil) (sb-ext:exit :code 1))' > "$D/load.log" 2>&1 || { tail -n 40 "$D/load.log"; exit 1; }
part() { # NAME
  lisp --eval "(format t \"~&part ~a~%\" (cl-linux::part-native (cl-linux::find-part $1)))" > "$D/part.log" 2>&1
  file=$(sed -n 's/^part //p' "$D/part.log")
  [ -f "$file" ] || { cat "$D/part.log" >&2; exit 1; }
}
part :kernel; kernel=$file
part :guest-end; guest_end=$file
# For the tests with several processors; cl-linux does not fetch it yet. It is of the same release as the kernel
fetch https://github.com/pithings/unkernel/releases/download/base-v270102-4e37c25/unkernel-smp.wasm \
  c68d44a3b1f55af6ed9335e865ac06a058baed4e6b0c2faf0ff70bcd71704244 "$D/unkernel-smp.wasm"
# The image that go-linux's tests use. The kernel's release has none
fetch https://github.com/pithings/unkernel/releases/download/v0.3.0-261207-8a09fc1/alpine.erofs \
  8ed3ab20d0e2124f5e77d530c72688c4d2bdd0e092e1febac06e3379dff5cc23 "$D/alpine.erofs"

cat > "$D/env" <<END
export PATH="$D/sbcl/bin:\$PATH"
export CL_LINUX_CACHE="$CL_LINUX_CACHE"
export CL_SOURCE_REGISTRY="$PWD/:$D/libraries//:"
export UNKERNEL_WASM="$kernel"
export UNKERNEL_SMP_WASM="$D/unkernel-smp.wasm"
export GO_LINUX_GUEST_END="$guest_end"
export LINUX_TEST_IMAGE="$D/alpine.erofs"
export TEST_CORE="$D/kernel.core"
END

# Functions that an earlier translator compiled would hide what a change of it breaks
of=$(cat cl-linux.asd src/*.lisp scripts/* | cksum)
if [ ! -f "$D/kernel.core" ] || [ "$(cat "$D/kernel.of" 2>/dev/null)" != "$of" ]; then
  [ ! -d "$D/kernel" ] || rm -r "$D/kernel"
  PRECOMPILE_WORKERS=${PRECOMPILE_WORKERS:-$(getconf _NPROCESSORS_ONLN)}; export PRECOMPILE_WORKERS
  workers=
  for k in $(seq 0 $((PRECOMPILE_WORKERS - 1))); do
    PRECOMPILE_WORKER=$k lisp --load scripts/precompile.lisp > "$D/compile-$k.log" 2>&1 & workers="$workers $!"
  done
  for w in $workers; do wait "$w" || { tail -n 20 "$D"/compile-*.log; exit 1; }; done
  # Of the other kernel only what most machines call: the tests with it are few, and compile the rest. What it calls with several
  # processors is not in that list, and Linux does not wait long for one to start. So a few machines run, and the last has to have all.
  # In a subshell: what is set before a call of a function stays set in some shells
  (UNKERNEL_WASM="$D/unkernel-smp.wasm"; export UNKERNEL_WASM
   lisp --eval "(unless (cl-linux:compile-kernel :jobs $PRECOMPILE_WORKERS) (sb-ext:exit :code 1))" --load scripts/warm-up.lisp) > "$D/compile-smp.log" 2>&1 ||
    { tail -n 40 "$D/compile-smp.log"; exit 1; }
  CORE_OUT="$D/kernel.core.part" lisp --load scripts/build-core.lisp > "$D/core.log" 2>&1 || { tail -n 20 "$D/core.log"; exit 1; }
  mv "$D/kernel.core.part" "$D/kernel.core"
  echo "$of" > "$D/kernel.of"
fi
