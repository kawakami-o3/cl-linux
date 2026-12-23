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

```lisp
;; A Lisp function the guest runs as /usr/bin/greet: it works on the guest's files as the process that ran it.
(cl-linux:with-machine (m :programs (list (cl-linux:make-program
                                           :path "/usr/bin/greet"
                                           :run (lambda (p)
                                                  ;; Closing the stream sends what was written (not closing stdout)
                                                  (with-open-stream (out (cl-linux:guest-file-stream
                                                                          (cl-linux:process-stdout p)))
                                                    (format out "hello from Lisp in ~a~%" (cl-linux:process-dir p)))
                                                  0))))
  (cl-linux:machine-run m '("sh" "-c" "cd /tmp && greet | tr a-z A-Z") :output :string))
;; => "HELLO FROM LISP IN /TMP
;; ", NIL, 0
```

```lisp
;; A server of the guest, from the host: a Lisp stream to it, and its port published on the host
(cl-linux:with-machine (m)
  (cl-linux:machine-run m '("sh" "-c" "nc -lk -p 8080 -e sh -c 'read l; echo \"guest heard: $l\"' &"))
  (cl-linux:machine-wait-for m "tcp" "127.0.0.1:8080" :timeout 10)
  (cl-linux:with-guest-connection (c m "tcp" "127.0.0.1:8080")
    (format c "hello~%")
    (finish-output c)
    (read-line c))                      ; => "guest heard: hello"
  (cl-linux:with-published-port (p m "tcp" "127.0.0.1:0" "127.0.0.1:8080")
    (cl-linux:published-port-port p)))  ; `echo hi | nc 127.0.0.1 <port>` reaches the guest
```

**Early development.** The API will change.

## What it does

- Machines: boot and stop, memory size, a disk image (an erofs or ext4 distribution), the programs' default
  environment, working directory and user, and limits on run time and output.
- Programs: `machine-run` (in the shape of `uiop:run-program`: output as a string, lines, octets or to a stream; a
  failing exit status signals `exit-error` with the restarts `continue`, `use-value` and `retry`), `machine-exec`
  (the result as a structure, as go-linux's Exec), and `machine-command` / `cmd-*` (in the shape of os/exec's Cmd:
  pipes and Lisp streams to standard input and output, signals, Stop, terminals).
- Connections: `machine-dial` gives a Lisp stream to an address of the guest (tcp, unix; udp with `datagram-send` /
  `datagram-receive`), `machine-wait-for` waits for a server of the guest, and `machine-publish` makes an address of
  the guest reachable on the host (as `docker run -p`). The machine needs no network for any of them.
- By hand: `machine-shell` runs a shell of the guest on this Lisp's terminal, with a terminal of its own in the
  guest (as `docker run -t`), or, in an editor's REPL, on the REPL's streams a line at a time. `run-console` boots
  the kernel on this terminal (`Ctrl-]` leaves), and `machine-console-input` types on a machine's console.
- Lisp forms: `with-machine`, `with-host-dir`, `with-machine-fs`, `with-guest-file` and `with-open-guest-file`
  close what they open however their body is left; the library's objects print what they are at the REPL.
- Files: `machine-copy-to` / `machine-copy-from` (tar archives, as docker cp).
- Mounts: a host directory (`open-host-dir`, macOS hosts only) or any Lisp object with `fs-*` methods, seen by the
  guest at a path of its own (`new-machine :mounts`), served over 9P. The guest cannot leave a host directory,
  through `..` or through a symbolic link.
- Host programs: Lisp functions the guest runs as programs at paths of its own (`new-machine :programs`,
  `make-program`). The function gets the guest process (`process-*`): its arguments, environment and standard files,
  and the guest's files, child processes, pipes and connections, all as that process and with its permissions.
- The guest's files from the host: `machine-fs` gives an object with the `fs-*` methods, which works on the guest's
  files in place, as root.
- Speed: the guest benchmarks take 1.1 to 1.4 times as long as on go-linux (both without a JIT).
- A JIT (`new-machine :jit t`, go-linux's `RegionJIT`): the kernel's interpreter of the guest's code hands hot code
  over as small wasm modules, which go through the same translator as the kernel and SBCL's `compile`, on threads
  of their own while the guest goes on. Once compiled, a shell loop runs 1.8 times as fast, `sort` 1.9 times and
  `sha256sum` 5 times; the first run, while it compiles, is faster too. Compiled modules are kept in the process
  for later machines, and on disk next to the kernel's compiled functions for later processes (a core built
  with `scripts/build-core.lisp` holds them too; few are found again yet, since kwemu's modules hold addresses
  that change from boot to boot); `machine-jit-stats` says what it did. While such a machine runs, the garbage collector runs
  less often (`bytes-consed-between-gcs` is raised to a quarter of the heap, at most 1 GiB, and set back when it
  ends): each compile makes tens of megabytes of garbage. How many compile at once follows the free heap (one
  for every 384 MB, at most 4).

Not yet: the guest's own network (to the outside), Linux hosts for host directories, OCI images, snapshots, a JIT
that translates the guest's code directly (go-linux's `BasicBlockJIT`).

## Requirements

- SBCL (tested with 2.6). Other implementations are not supported.
- The kernel: unkernel's `unkernel-up.wasm`, the one go-linux uses. It is not in this repository. Point the
  environment variable `UNKERNEL_WASM` at it.
- For `machine-copy-to` / `machine-copy-from`, host programs and `machine-fs`: go-linux's guest program `internal/hostprog/guest.linux-arm64`. Point
  the environment variable `GO_LINUX_GUEST_END` at it.

The kernel's functions are translated and compiled when first used, and kept in the user's cache
(`~/.cache/cl-linux/kernel/`, one directory per kernel and translator version). The first boot takes minutes; later
ones are fast. `CL_LINUX_CACHE` sets another place.

## Installation

With Roswell:

```sh
ros install kawakami-o3/cl-linux
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux uname -a
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux -t sh     # a shell of the guest on this terminal
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux console   # the kernel's console; Ctrl-] leaves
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
| `src/jit.lisp` | The host side of the kernel's JIT (go-linux's `internal/kernel/jit.go`) |
| `src/vsock.lisp` `session.lisp` | vsock and sessions (the same protocols as go-linux's `internal/vsock` and `internal/session`) |
| `src/linux.lisp` `tar.lisp` | The public API, and tar |
| `src/p9.lisp` `hostfs.lisp` | The 9P2000.L file server, host directories, `fs-*` file systems and mounts (go-linux's `internal/p9`, `internal/hostfs`, `mount.go`) |
| `src/hostprog.lisp` | Host programs and `machine-fs` (go-linux's `internal/hostprog`, `program.go`, `fs.go`) |
| `src/connect.lisp` | Connections to the guest's servers and published ports (go-linux's `forward.go`, `ready.go`) |
| `src/console.lisp` | A program of the guest or the kernel's console on this terminal or the REPL (go-linux's `golinux run -t`, `golinux console`) |
| `src/stream.lisp` `api.lisp` | Lisp streams over the library's channels, and the Lisp-shaped layer (`with-*`, `machine-run`) |
| `tests/` | Tests (the same checks as go-linux's tests of the same names) |
| `bench/` | Benchmarks |
| `scripts/` | For development: load from the repository, build a core, boot on the console |
| `tools/` | Helpers for the tests (Go) |
| `roswell/` | The Roswell script (the `cl-linux` command) |

## Tests

```sh
export UNKERNEL_WASM=/path/to/unkernel-up.wasm
# Without booting the kernel
sbcl --non-interactive --load scripts/load.lisp --load tests/translate-test.lisp  # the translator; all of the kernel too with UNKERNEL_WASM
sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/session-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/block-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/tar-test.lisp      # needs go
sbcl --non-interactive --load scripts/load.lisp --load tests/p9-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/hostfs-test.lisp
GO_LINUX_GUEST_END=... sbcl --non-interactive --load scripts/load.lisp --load tests/hostprog-test.lisp
# Running programs in the guest
EXEC_TEST=base sbcl --non-interactive --load scripts/load.lisp --load tests/exec-test.lisp
# The public API (machines, Cmd, Exec, copying, terminals, mounts, host programs, machine-fs); copying, host
# programs and machine-fs need GO_LINUX_GUEST_END. LINUX_TEST=exec,copy,mount,program,fs,api,connect,console,robust,jit picks groups (console's terminal tests need a pseudo-terminal, and are skipped where none can be opened); LINUX_TEST_IMAGE=alpine.erofs adds the distribution image test.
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
