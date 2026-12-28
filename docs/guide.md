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
- [The guest's network](#the-guests-network)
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
| `:network` | What the guest may reach outside: [The guest's network](#the-guests-network). Without it, nothing |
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

## The guest's network

Without `:network`, a guest has no network device. With it, the guest's programs can look names up and connect over TCP
and UDP, to what you allow and nothing else. This process makes the connections, from the host's own address; the guest
needs no setup.

```lisp
;; One name, on one port
(cl-linux:with-machine (m :network '("example.com:80"))
  (cl-linux:machine-run m '("wget" "-qO-" "http://example.com/") :output :string))
```

| `:network` | The guest may reach |
|---|---|
| `nil`, which is also `'()` | Nothing: there is no device (the default) |
| `(make-network)` | Nothing, but it has a device |
| A list of patterns | What one of them matches |
| A function, or its name | What it returns true for |
| `t` | Anything |
| `(make-network :allow ... :private ...)` | What `:allow` permits, of the forms above; internal addresses, if `:private` permits them too |

Internal addresses are refused in all of these but the last. A pattern of addresses that could permit nothing, or one that cannot be
read, is an error. `new-machine` waits until the guest's network is up: a fraction of a second, but about a minute when a kernel is run
for the first time.

A distribution's package manager needs root, and leave to reach its servers:

```lisp
(cl-linux:with-machine (m :image "alpine.erofs" :user "root" :network '("dl-cdn.alpinelinux.org:443"))
  (cl-linux:machine-run m '("apk" "add" "--no-cache" "less") :output t))
```

### Patterns

| Pattern | Matches |
|---|---|
| `example.com` | That name |
| `*.example.com` | All names below it, but not `example.com` itself |
| `example.*` | `example.com`, `example.org`: any one last label, also those anyone can register |
| `203.0.113.7`, `203.0.113.0/24` | Addresses |
| `*` | Anything |
| Any of these and a port: `example.com:443`, `*:443` | The same, on that port alone |

- A pattern allows both TCP and UDP.
- **Allowing a name allows its addresses.** Many sites share an address, and the guest then reaches all of them. So names
  are good for allowing, not for refusing: a predicate that refuses a name stops nobody who gets to its address in another
  way. An address stays allowed while the machine runs, also when the name moves elsewhere (of more than 4,096 addresses, the
  oldest have to be looked up again).
- A name is judged as the guest asks for it: other names it stands for (CNAME) are not looked at. The host's search domains
  are not used.
- A name counts only if the guest looked it up at its own name server, which it uses by default. A program that brings an
  address along, or asks a name server elsewhere, is judged by the address alone.
- **Looking a name up reaches the outside too**, and has no port: `example.com:443` permits any lookup of `example.com`. The
  host's resolver is asked, which tells whoever runs the name's servers what was asked. With `*`, `*:443`, `*.example.com` or
  `t`, a guest can send data out as names, and see the internal names and addresses that the host's resolver knows (though not
  connect to them).
- Patterns of addresses permit no lookups.

### Internal addresses

These need permission of their own, whatever `:allow` says: `10.0.0.0/8`, `172.16.0.0/12`, `192.168.0.0/16`,
`100.64.0.0/10`, `169.254.0.0/16` (where clouds hand out credentials), `192.0.0.0/24`, `198.18.0.0/15`, and the addresses of
the host itself.

```lisp
;; A database on the LAN, and a site outside
(cl-linux:make-network :allow '("192.168.1.10:5432" "example.com:443")
                       :private '("192.168.1.10:5432"))
```

- **Put addresses in `:private`, with their ports**, as above. A name there, as `t`, trusts whoever controls the name: they can
  have it lead to any internal address, the host's and the cloud's credentials included.
- `:allow` and `:private` are asked apart, and different patterns may permit the same connection. A port that is only in
  `:allow` does not narrow `:private`.
- Only the addresses above are known to be internal. Others that only your network can reach, such as a company's public
  range or `168.63.129.16` in Azure, count as outside; so does an address that only a router knows to be the host's.
- The guest never reaches the host's loopback (`127.0.0.1`). To give it something of the host there, use a
  [host program](#host-programs).

### Predicates

```lisp
;; HTTPS to one domain, over TCP alone
(defun https-only (d)
  (and (cl-linux:destination-matches-p d "*.example.com:443")
       (member (cl-linux:destination-protocol d) '(nil :tcp))))

;; Anything but mail. A lookup has no port: a test of the port has to let nil pass
(defun no-mail (d)
  (not (eql (cl-linux:destination-port d) 25)))

(cl-linux:with-machine (m :network #'https-only)
  (cl-linux:machine-run m '("wget" "-qO-" "https://www.example.com/") :output :string))
```

Without a machine, `network-permits-p` says what a guest may do. It takes what `:network` takes:

```lisp
(cl-linux:network-permits-p 'https-only (cl-linux:make-destination :names '("www.example.com")))          ; a lookup
(cl-linux:network-permits-p 'https-only (cl-linux:make-destination :protocol :tcp :address "203.0.113.7"  ; a connection
                                                                   :port 443 :names '("www.example.com")))
```

- A predicate is asked at every lookup and again at every connection. For a lookup, `destination-names` is the one name, and
  `destination-protocol`, `destination-address` and `destination-port` are `nil`. **If it refuses the lookup, the guest never gets
  as far as connecting.** So don't put a pattern with a port under `not`: it matches all lookups of its names.
- For a connection, `destination-names` are the names the guest got the address for. There may be several, or none.
- It is called on other threads, by several at once, and does not see your dynamic bindings.
- It may take its time, for example to ask you; let it remember the answers, as nothing else does. A lookup fails after 10
  seconds, and while eight calls are under way, others that need the predicate fail or wait.
- An error in it is a refusal. The first ten are written to `*error-output*`.

### Limits

- 128 TCP connections and 64 UDP flows (a port of the guest with a remote) at a time, each with a file descriptor of this process (macOS gives a process 256
  unless told otherwise), and 16 lookups. A connection too many is refused; the UDP flow unused the longest makes room.
- IPv4 only, and only addresses are looked up (no MX or TXT records), over UDP. Pings are
  answered by the gateway and the name server alone, 10.0.2.2 and 10.0.2.3. UDP datagrams
  carry up to 1,472 bytes.
- Machines cannot reach one another, also not by sharing what `make-network` returned.

### On the command line

```sh
cl-linux --allow example.com:80 wget -qO- http://example.com/
cl-linux --allow '*.example.com' --allow-private 192.168.1.10:5432 -t sh
```

Both options may be repeated. `--allow-private` is `--allow` for internal addresses too: what it names is in both `:allow` and
`:private`. Quote a `*`, which the shell would take for files. `--timeout` counts from when the network is up, except for
`cl-linux console`.

## Terminals and the console

- `machine-shell` runs a shell of the guest on this Lisp's terminal, with a terminal of its own in the guest (as
  `docker run -t`). In an editor's REPL it runs on the REPL's streams, a line at a time.
- `run-console` boots the kernel on this terminal; `Ctrl-]` leaves.
- `machine-console-input` types on a machine's console.

## What is not there yet

Host directories on Linux hosts, OCI images and snapshots.
