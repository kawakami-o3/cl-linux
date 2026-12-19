# cl-linux

English | [日本語](README.ja.md)

A Common Lisp (SBCL) port of [go-linux](https://github.com/goccy/go-linux). It translates a Linux kernel (the wasm
build of [unkernel](https://github.com/pithings/unkernel)) to Common Lisp and runs it inside an SBCL process. You can
run programs in the guest, get their standard output, standard error and exit status, and copy files in and out.

```lisp
(let ((m (cl-linux:new-machine)))
  (unwind-protect (cl-linux:machine-exec m '("uname" "-sm"))
    (cl-linux:machine-close m)))
;; => #S(CL-LINUX:EXEC-RESULT :STDOUT "Linux aarch64
;;    " :STDERR "" :EXIT-CODE 0 :SIGNAL 0)
```

**Early development.** The API will change.

## What it does

- Machines: boot and stop, memory size, a disk image (an erofs or ext4 distribution), the programs' default
  environment, working directory and user, and limits on run time and output.
- Programs: `machine-exec` (runs a program to its end and returns its output) and `machine-command` / `cmd-*` (in the
  shape of os/exec's Cmd: pipes, signals, Stop, terminals).
- Files: `machine-copy-to` / `machine-copy-from` (tar archives, as docker cp).
- Speed: the guest benchmarks take 1.7 to 2.0 times as long as on go-linux (both without a JIT).

Not yet: networking, mounting host directories, host programs, OCI images, snapshots, a JIT.

## Requirements

- SBCL (tested with 2.6). Other implementations are not supported.
- The kernel: unkernel's `unkernel-up.wasm`, the one go-linux uses. It is not in this repository. Point the
  environment variable `UNKERNEL_WASM` at it.
- For `machine-copy-to` / `machine-copy-from`: go-linux's guest program `internal/hostprog/guest.linux-arm64`. Point
  the environment variable `GO_LINUX_GUEST_END` at it.

The kernel's functions are translated and compiled when first used, and kept in the user's cache
(`~/.cache/cl-linux/kernel/`, one directory per kernel and translator version). The first boot takes minutes; later
ones are fast. `CL_LINUX_CACHE` sets another place.

## Installation

With Roswell:

```sh
ros install kawakami-o3/cl-linux
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux uname -a
```

With Quicklisp (in `local-projects`):

```sh
git clone https://github.com/kawakami-o3/cl-linux ~/quicklisp/local-projects/cl-linux
```

```lisp
(ql:quickload :cl-linux)
```

## Layout

| Path | Contents |
|---|---|
| `cl-linux.asd` | The system definition |
| `src/wasm.lisp` `translate.lisp` `rt.lisp` | Reading wasm, translating it to Common Lisp, and the runtime helpers |
| `src/host.lisp` | The kernel's host (WASI imports, kernel task threads, interrupts, block devices, the vsock device) |
| `src/vsock.lisp` `session.lisp` | vsock and sessions (the same protocols as go-linux's `internal/vsock` and `internal/session`) |
| `src/linux.lisp` `tar.lisp` | The public API, and tar |
| `tests/` | Tests (the same checks as go-linux's tests of the same names) |
| `bench/` | Benchmarks |
| `scripts/` | For development: load from the repository, build a core, boot on the console |
| `tools/` | Helpers for the tests (Go) |
| `roswell/` | The Roswell script (the `cl-linux` command) |

## Tests

```sh
export UNKERNEL_WASM=/path/to/unkernel-up.wasm
# Without booting the kernel
sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/session-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/block-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/tar-test.lisp      # needs go
# Running programs in the guest
EXEC_TEST=base sbcl --non-interactive --load scripts/load.lisp --load tests/exec-test.lisp
# The public API (machines, Cmd, Exec, copying, terminals); copying needs GO_LINUX_GUEST_END.
# LINUX_TEST=exec,copy picks groups; LINUX_TEST_IMAGE=alpine.erofs adds the distribution image test.
sbcl --non-interactive --load scripts/load.lisp --load tests/linux-test.lisp
```

A core with the cached functions loaded boots faster:

```sh
CORE_OUT=kernel.core sbcl --non-interactive --load scripts/load.lisp --load scripts/build-core.lisp
EXEC_TEST=base sbcl --core kernel.core --non-interactive --load tests/exec-test.lisp
```

## License

Licensed under either of

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE))
- MIT License ([LICENSE-MIT](LICENSE-MIT))

at your option.

Unless you explicitly state otherwise, any contribution intentionally submitted for inclusion in this work by you, as
defined in the Apache-2.0 license, shall be dual licensed as above, without any additional terms or conditions.

go-linux's license, and what this repository does not include (the kernel is GPL-2.0-or-later), are in
[THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md).
