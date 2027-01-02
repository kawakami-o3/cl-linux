# cl-linux

English | [日本語](README.ja.md)

A Common Lisp (SBCL) port of [go-linux](https://github.com/goccy/go-linux). It translates a Linux kernel (the wasm
build of [unkernel](https://github.com/pithings/unkernel)) to Common Lisp and runs it inside an SBCL process. You can
run programs in the guest, get their standard output, standard error and exit status, copy files in and out, mount
host directories, run Lisp functions as programs of the guest, and read and write the guest's files from the host.

```lisp
(cl-linux:with-machine (m)
  (cl-linux:machine-run m '("uname" "-sm") :output :string))
;; => "Linux aarch64
;; ", NIL, 0
```

```lisp
;; A host directory mounted in the guest; output streamed to the REPL as it comes
(cl-linux:with-host-dir (dir "/tmp/shared/")
  (cl-linux:with-machine (m :mounts (list (cl-linux:make-mount :path "/mnt/host" :fs dir)))
    (cl-linux:machine-run m '("sh" "-c" "ls /mnt/host; echo hi > /mnt/host/from-guest") :output t)))
```

**Early development.** The API will change.

## What it does

- Machines with their own memory size, disk image, environment and limits, [several at a time](docs/guide.md#several-machines) in one process
- Programs run in the guest, in the shape of `uiop:run-program` or Go's os/exec
- Host directories, or file systems written in Lisp, mounted in the guest
- Lisp functions the guest runs as programs
- Files copied in and out, or read and written in place
- Lisp streams to the guest's servers, and their ports published on the host
- The guest's own connections to the outside, as far as you allow them: by name, address and port, or by a Lisp function
- Machines that reach each other's servers by name, as on a docker network, and servers written in Lisp among them: [A network of machines](docs/guide.md#a-network-of-machines)
- A shell of the guest, or the kernel's console, on your terminal
- Containers' images, from a registry or as `docker save` writes them, run without Docker: [Containers' images](docs/guide.md#containers-images)
- An executable with the kernel and a container's image in one file: [`cl-linux bundle`](docs/command.md#executables)
- Snapshots: a running machine saved with its programs, and restored in a fraction of the time a boot takes, by another process too
- Optional JITs for the guest's programs: `:jit t`, or `:jit :direct` (experimental)

## Documentation

- [Guide](docs/guide.md): each of the above, with examples
- [The command `cl-linux`](docs/command.md): programs and containers' images from a shell
- [JITs](docs/jit.md): which one to choose, and how fast they are
- [Two Lisps, one factorial](examples/two-lisps/README.md): an example, with another Lisp in the guest
- [Development](docs/development.md): the source's layout, tests, benchmarks

## Requirements

- macOS or Linux, on arm64. Linux was tested with Debian 13 and Ubuntu 24.04 (glibc).
- SBCL (tested with 2.6). Other implementations are not supported.
- The program `curl`, to fetch the files below and containers' images.
- The kernel: unkernel's `unkernel-up.wasm` of release v0.3.0-261207-8a09fc1, the one go-linux v0.2.0 uses. Faults of its mounted
  directories are [corrected](docs/development.md#how-it-fits-together) for that one alone.
- For containers' images, copying, host programs and `machine-fs`: go-linux's guest program `internal/hostprog/guest.linux-arm64`.

The last two are not in this repository. The command asks whether to fetch them (13.5 MB, from GitHub) when it first needs them, and
`cl-linux fetch` or `(cl-linux:fetch-parts)` does so before; [more](docs/command.md#the-kernel-and-the-guests-program). To use files of your own, point the
environment variables `UNKERNEL_WASM` and `GO_LINUX_GUEST_END` at them.

The kernel's functions are translated and compiled when first used, and kept in the user's cache
(`~/.cache/cl-linux/kernel/`, one directory per kernel and version of cl-linux's translator and SBCL). The command does this once, in ten
seconds on an M3 Max, and in about a minute where there are only three or four processors. From Lisp the first boot takes about a minute, unless `(cl-linux:compile-kernel)` is called before; later ones are fast. `CL_LINUX_CACHE` sets another place, with the same directories in it.

## Installation

With [Roswell](https://github.com/roswell/roswell/wiki/Installation): `brew install roswell`, or on Linux `make install` in the unpacked archive of
[a release](https://github.com/roswell/roswell/releases). It needs `git`, and on Linux `bzip2` and `make`.

```sh
ros install kawakami-o3/cl-linux
export PATH="$HOME/.roswell/bin:$PATH"   # where Roswell puts commands
cl-linux uname -a              # asks first whether to fetch what is missing
cl-linux -t sh                 # a shell of the guest on this terminal
cl-linux --allow example.com wget -qO- http://example.com/   # a host it may reach
cl-linux console               # the kernel's console; Ctrl-] leaves
cl-linux run -it alpine:3.22   # a container's image
cl-linux bundle -o cl-linux-app alpine:3.22   # an executable of it, which needs neither the kernel's file nor SBCL
```

With Quicklisp (in `local-projects`):

```sh
git clone https://github.com/kawakami-o3/cl-linux ~/quicklisp/local-projects/cl-linux
```

```lisp
(ql:quickload :cl-linux)
(ql:quickload :cl-linux/oci)   ; for containers' images; it needs some libraries, cl-linux itself none
```

## License

Licensed under either of

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE))
- MIT License ([LICENSE-MIT](LICENSE-MIT))

at your option.

Unless you explicitly state otherwise, any contribution intentionally submitted for inclusion in this work by you, as
defined in the Apache-2.0 license, shall be dual licensed as above, without any additional terms or conditions.

go-linux's license, and what this repository does not include (the kernel is GPL-2.0-only), are in
[THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md).
