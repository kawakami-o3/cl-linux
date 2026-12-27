# Guide

What the library does, by topic. The functions' docstrings have the details: `(describe 'cl-linux:machine-run)`.
The examples need the kernel (`UNKERNEL_WASM`); [Requirements](../README.md#requirements) says which parts need
`GO_LINUX_GUEST_END` too.

- [Machines](#machines)
- [Running programs](#running-programs)
- [Mounts](#mounts)
- [Copying files, and the guest's files from the host](#copying-files-and-the-guests-files-from-the-host)
- [Host programs](#host-programs)
- [Connections](#connections)
- [Terminals and the console](#terminals-and-the-console)
- [What is not there yet](#what-is-not-there-yet)

## Machines

`new-machine` starts a machine and `machine-close` stops it; `with-machine` does both, however its body is left. One
machine runs at a time in a process.

```lisp
(cl-linux:with-machine (m :memory-bytes (* 512 1024 1024)
                          :env '("GREETING=hello")
                          :work-dir "/tmp"
                          :exec-timeout 10)
  (cl-linux:machine-run m '("sh" "-c" "echo $GREETING from $(pwd)") :output :string))
;; => "hello from /tmp
;; ", NIL, 0
```

| Option | Meaning |
|---|---|
| `:memory-bytes` | The guest's memory (256 MiB) |
| `:image` | A disk image to run: an erofs or ext4 distribution. Without it, the guest is the kernel's own small userland |
| `:env` `:work-dir` `:user` | The programs' defaults |
| `:exec-timeout` `:max-exec-output-bytes` | Limits on a program's time (seconds) and output |
| `:mounts` | [Mounts](#mounts) |
| `:programs` `:max-host-programs` | [Host programs](#host-programs), and how many may run at once (32) |
| `:console` | A stream for the kernel's console output (discarded by default) |
| `:jit` | Makes the guest's programs faster: [JITs](jit.md) |

## Running programs

- `machine-run` is in the shape of `uiop:run-program`: the output as a string, lines or octets, or sent to a stream. A
  failing exit status signals `exit-error`, with the restarts `continue`, `use-value` and `retry`.
- `machine-exec` returns the result as a structure (go-linux's Exec): `exec-result-stdout`, `exec-result-stderr`,
  `exec-result-exit-code`, `exec-result-signal`.
- `machine-command` and `cmd-*` are in the shape of Go's os/exec Cmd: pipes and Lisp streams to standard input and
  output, signals, stopping, terminals.

```lisp
(cl-linux:with-machine (m)
  (let ((r (cl-linux:machine-exec m '("sh" "-c" "echo out; exit 3"))))
    (list (cl-linux:exec-result-exit-code r)
          (handler-bind ((cl-linux:exit-error (lambda (e) (declare (ignore e)) (invoke-restart 'use-value :failed))))
            (cl-linux:machine-run m '("false"))))))
;; => (3 :FAILED)
```

## Mounts

A host directory (`open-host-dir`, `with-host-dir`; macOS hosts only), or any Lisp object with `fs-*` methods, is seen by
the guest at a path of its own, served over 9P. The guest cannot leave a host directory, through `..` or through a
symbolic link. The directory must exist.

```lisp
;; A host directory mounted in the guest; output streamed to the REPL as it comes
(cl-linux:with-host-dir (dir "/tmp/shared/")
  (cl-linux:with-machine (m :mounts (list (cl-linux:make-mount :path "/mnt/host" :fs dir)))
    (cl-linux:machine-run m '("sh" "-c" "ls /mnt/host; echo hi > /mnt/host/from-guest") :output t)))
```

## Copying files, and the guest's files from the host

- `machine-copy-to` and `machine-copy-from` copy as tar archives, as `docker cp` does.
- `machine-fs` gives an object with the `fs-*` methods, which works on the guest's files in place, as root.
  `with-machine-fs`, `with-guest-file` and `with-open-guest-file` close what they open.

## Host programs

Lisp functions the guest runs as programs, at paths of its own. The function gets the guest process (`process-*`): its
arguments, environment and standard files, and the guest's files, child processes, pipes and connections, all as that
process and with its permissions. What it returns is the exit status.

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

## Connections

None of these needs the machine to have a network.

- `machine-dial` gives a Lisp stream to an address of the guest: tcp, unix, and udp with `datagram-send` and
  `datagram-receive`. `with-guest-connection` closes it.
- `machine-wait-for` waits for a server of the guest.
- `machine-publish` makes an address of the guest reachable on the host, as `docker run -p` does.
  `with-published-port` ends that.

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

## Terminals and the console

- `machine-shell` runs a shell of the guest on this Lisp's terminal, with a terminal of its own in the guest (as
  `docker run -t`). In an editor's REPL it runs on the REPL's streams, a line at a time.
- `run-console` boots the kernel on this terminal; `Ctrl-]` leaves.
- `machine-console-input` types on a machine's console.

## What is not there yet

The guest's own network (to the outside), host directories on Linux hosts, OCI images and snapshots.
