# Guide

What the library does, by topic. The functions' docstrings have the details: `(describe 'cl-linux:machine-run)`.
The examples need the kernel, and some go-linux's program in the guest ([Requirements](../README.md#requirements)). `(cl-linux:fetch-parts)` says what is
missing and from where it comes, asks, and [fetches it](command.md#the-kernel-and-the-guests-program); `:ask nil` does not ask. What needs one that is
missing signals `cl-linux:part-missing`, whose restart `cl-linux:fetch-parts` fetches it and goes on. Nothing is fetched otherwise.

- [Machines](#machines)
- [Several machines](#several-machines)
- [The first start](#the-first-start)
- [Running programs](#running-programs)
- [Mounts](#mounts)
- [Copying files, and the guest's files from the host](#copying-files-and-the-guests-files-from-the-host)
- [Host programs](#host-programs)
- [Connections](#connections)
- [The guest's network](#the-guests-network)
- [A network of machines](#a-network-of-machines)
- [Terminals and the console](#terminals-and-the-console)
- [What is not there yet](#what-is-not-there-yet)

## Machines

`new-machine` starts a machine and `machine-close` stops it; `with-machine` does both, however its body is left. Any number
of them can run at the same time: [Several machines](#several-machines).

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
| `:image` | A disk image to run: an erofs or ext4 distribution, or [a container's image](#containers-images). Without it, the guest is the kernel's own small userland |
| `:env` `:work-dir` `:user` | The programs' defaults |
| `:exec-timeout` `:max-exec-output-bytes` | Limits on a program's time (seconds) and output |
| `:mounts` | [Mounts](#mounts) |
| `:programs` `:max-host-programs` | [Host programs](#host-programs), and how many may run at once (32) |
| `:network` | What the guest may reach outside: [The guest's network](#the-guests-network). Without it, nothing |
| `:join` `:name` `:aliases` `:disconnected` | [A network of machines](#a-network-of-machines) it is on |
| `:console` | A stream for the kernel's console output (discarded by default) |
| `:jit` | Makes the guest's programs faster: [JITs](jit.md) |

## Several machines

Machines of a process run at the same time, each on a processor of its own as far as there are some. A thread can use any of
them, and several threads one.

```lisp
(cl-linux:with-machine (a :env '("NAME=a"))
  (cl-linux:with-machine (b :env '("NAME=b"))
    (list (cl-linux:machine-run a '("sh" "-c" "echo $NAME") :output :string)
          (cl-linux:machine-run b '("sh" "-c" "echo $NAME") :output :string))))
;; => ("a
;; " "b
;; ")
```

- **One kernel.** While a machine runs, all others have to use the same kernel: another `:wasm` is an error. Another `:cache` is not
  used then, nor for a moment after the last one has ended: compiled functions go where the first machine keeps them.
- **Disks.** Machines can share an image that they only read. One that is written to (`:rw`) is for one machine alone.
- **What you give to several machines** is called from several threads at once: the file system of a mount, a host program, a predicate
  of a network, a `:connect` function.
- **Memory.** A machine takes about 135 MB besides what its programs use. Lisp's heap is shared: with many machines, above all with
  a JIT, start SBCL with a larger one (`--dynamic-space-size`). A garbage collection stops all machines for some milliseconds.
- **Open files.** Their limit (`ulimit -n`) is the process's. Mounts, disks, connections and published ports of all machines count.
- **No wall between them but the kernel's.** Machines do not see each other's files or programs, but they are one process: what ends
  that, such as an exhausted heap, ends all. Use a process each where that matters.
- A machine that ends by itself (a panic, `poweroff`) gives back its memory and disks at once. `machine-close` is still needed for its
  published ports.

## The first start

The kernel is translated and compiled on each computer, its functions as they are first called: the first machine takes about a minute to
start. `(cl-linux:compile-kernel)`, called before it, compiles those that most machines need in several processes at once, in about ten
seconds, and does nothing if they are there. It forks this process, which SBCL can do only while there is one thread: in a script, or in
SBCL's own REPL, but not under SLIME or Sly. It returns whether the functions are there now; machines start in any case. `:jobs` is the
number of processes, by default half of the processors and at most 8, or what `CL_LINUX_JOBS` says.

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

A host directory (`open-host-dir`, `with-host-dir`), or any Lisp object with `fs-*` methods, is seen by
the guest at a path of its own, served over 9P. The guest cannot leave a host directory, through `..` or through a
symbolic link. The directory must exist.

Mount no more of the host than the program needs. With `/`, `/dev` or `/sys` the guest gets at the host's devices and settings as far as this
process may, above all if that is root's; files of Linux's `/proc` are not opened, as they can be the memory of a process. What the guest makes
belongs to the user this process runs as. A name that is not UTF-8 is left out of what the guest sees, so a directory that holds one cannot be
removed though it looks empty.

```lisp
;; A host directory mounted in the guest; output streamed to the REPL as it comes
(cl-linux:with-host-dir (dir "/tmp/shared/")
  (cl-linux:with-machine (m :mounts (list (cl-linux:make-mount :path "/mnt/host" :fs dir)))
    (cl-linux:machine-run m '("sh" "-c" "ls /mnt/host; echo hi > /mnt/host/from-guest") :output t)))
```

### Another machine's files

What `machine-fs` gives can be mounted in another machine, and `guest-fs-sub` gives one of its directories:

```lisp
(cl-linux:with-machine (a)
  (cl-linux:machine-run a '("sh" "-c" "echo shared > /tmp/note"))
  (cl-linux:with-machine-fs (fs a)
    (cl-linux:with-machine (b :mounts (list (cl-linux:make-mount :path "/mnt/a" :fs (cl-linux:guest-fs-sub fs "tmp"))))
      (cl-linux:machine-run b '("cat" "/mnt/a/note") :output :string))))
;; => "shared
;; "
```

- Files are read and written in place, by a process of `a` that is root: what `b` makes there is root's in `a`.
- When `a` ends, or `fs` is closed, the mount's operations fail ("I/O error", "Stale file handle"), and `b` goes on. While `a` does not answer,
  programs of `b` that use the mount wait and cannot be killed, and `b` cannot be saved as a snapshot. It can be closed.
- Both may change files, as with a network file system: `b` sees a change within a second, and when both append to one file at a time, one
  may overwrite what the other added.
- `guest-fs-sub` is no wall. A program of `b` that can write in the mount can reach `a`'s other files through symbolic links it makes. Give
  `:read-only t` to a machine that must not.
- FIFOs, sockets and devices show as files that cannot be opened. Files of `/proc` and `/sys` read as empty, since they tell no size. `df` tells no sizes. If `a`
  has a directory bound at a second place (`mount --bind`) below itself, `b` may refuse paths there as a loop of links.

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
  `datagram-receive`. `with-guest-connection` closes it. `guest-connection-close-write` ends only the sending side, and
  `guest-connection-set-timeout` limits how long reads and writes may take.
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
for the first time without [`compile-kernel`](#the-first-start).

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
  host's resolver is asked (but for [names of your own](#names-of-your-own)), which tells whoever runs the name's servers what
  was asked. With `*`, `*:443`, `*.example.com` or `t`, a guest can send data out as names, and see the internal names and
  addresses that the host's resolver knows (though not connect to them).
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

### Having connections go elsewhere

`make-network`'s `:connect` is a function that says, of each connection the rules permit, where it goes. With it, a server in
this process can stand in for a real one, and a guest can reach a server on the host's loopback:

```lisp
(defun answer (stream)
  (format stream "hello ~a~%" (read-line stream)))

(defun where-to (d)
  (case (cl-linux:destination-port d)
    (7000 #'answer)              ; the function is the connection's other end
    (5432 "127.0.0.1:5432")      ; a server on this host
    (443 t)))                    ; where the guest wanted to; anything else is refused

(cl-linux:with-machine (m :network (cl-linux:make-network :allow '("hello.test:7000" "db.test:5432" "example.com:443")
                                                          :hosts '(("hello.test" "192.0.2.1") ("db.test" "192.0.2.2"))
                                                          :connect #'where-to))
  (cl-linux:machine-run m '("sh" "-c" "echo guest | nc hello.test 7000") :output :string))
;; => "hello guest
;; ", NIL, 0
```

| It returns | The connection |
|---|---|
| `t` | Goes where the guest wanted to |
| `nil` | Is refused |
| `"127.0.0.1:5432"` | Goes to that IPv4 address and port |
| A function, or its name | Is served by that function (TCP only) |

- It is asked only about what `:allow` and `:private` permit, when a TCP connection or UDP flow begins, and never about
  lookups. It may be asked again about the same one, as when a guest repeats what was refused or had to wait.
  Like a predicate, it runs on other threads, may take its time, and refuses by an error. 32 calls run at
  a time; while they all wait for something, no other connection gets through.
- **An address it returns is not judged by the rules**: this is how to reach loopback. Return only addresses you mean, and `t`,
  not `destination-address`, for where the guest wanted to.
- Let it return `nil` for what you don't expect, as above. A test by name alone is not enough to keep a guest from the real server:
  one that connects without a lookup has no names.
- A function that serves gets a stream for bytes and characters, on a thread of its own; it knows no more of the connection unless
  the one that returned it is a closure over `d`. When it returns, what it wrote is sent and the connection ends; what it did not
  read is dropped. If it fails, closes the stream with `:abort t`, or a write was left in the middle, as by a timeout, the guest
  sees the connection break off.
- `(guest-connection-close-write stream)` ends only the function's side: the guest gets the end of its input, and the function goes on
  reading. Writing after it is an error. If the function fails after it, the guest may not notice, as when it has ended, too: to tell the guest how
  things went, read all first.
- 128 such functions run at a time for a machine, also counting those whose guest has gone but that have not returned: while these
  take all the places, new connections wait. Each takes two file descriptors.
- Reading and writing wait as long as the guest makes them wait, unless `(guest-connection-set-timeout stream :read 10 :write 10)`
  gives them a limit, in seconds from that call; `nil` takes it away. It counts for reads and writes that begin after the call.
  - Past it, a read that would wait signals `deadline-exceeded`. Reading may go on with a new limit, but what a `read-line` had taken by
    then is lost.
  - So does any write, and the guest sees the connection break off in the end. What you write is sent when it is flushed or the function
    returns: set a new limit after a long computation.
- One thread may read while another writes, but only one may write (or close the sending side), and one read.
- Once the guest has ended, a function that reads nothing of what is
  left for 5 minutes loses the connection.
- If the guest breaks off, or the machine is closed, reading or writing signals `connection-closed`. No other thread may use the
  stream once the function has returned.
- `network-permits-p` tells what the rules say, and not where a connection would go.
- For a server that exists only here, use an address that is nobody's, from `192.0.2.0/24`, with a name from `:hosts`.

### Names of your own

`:hosts` gives names their addresses: `'(("db.test" "192.0.2.2") ("nas.test" "192.168.1.10"))`. The guest's name server answers
with them, and the host's resolver is never asked for these names, also if they exist outside.

- **It permits nothing.** `:allow` has to permit the name, and `:private` an internal address, as if the host had found it. What
  they could never permit is an error.
- In `:private`, the address with its port is best here too: `:allow '("nas.test:80") :private '("192.168.1.10:80")`.
- With `:connect`, give each name an address of its own. A guest connects to an address: if two names share one, the connection
  has the names of all the guest has looked up, and what is allowed for one of them is allowed for the others.
- Names are exact, without `*`. Each has up to 15 addresses, and an address up to 16 names.

### Limits

- 128 TCP connections and 64 UDP flows (a port of the guest with a remote) at a time, each with a file descriptor of this process (macOS gives a process 256
  unless told otherwise), and 16 lookups. A connection too many is refused; the UDP flow unused the longest makes room.
- IPv4 only, and only addresses are looked up (no MX or TXT records), over UDP. Pings are
  answered by the gateway and the name server alone, 10.0.2.2 and 10.0.2.3. UDP datagrams
  carry up to 1,472 bytes.
- Machines do not reach one another by sharing what `make-network` returned: that takes [a network of machines](#a-network-of-machines).

### On the command line

```sh
cl-linux --allow example.com:80 wget -qO- http://example.com/
cl-linux --allow '*.example.com' --allow-private 192.168.1.10:5432 -t sh
```

Both options may be repeated. `--allow-private` is `--allow` for internal addresses too: what it names is in both `:allow` and
`:private`. Quote a `*`, which the shell would take for files. `--timeout` counts from when the network is up, except for
`cl-linux console`. More on the command is in [its own document](command.md).

## A network of machines

Machines of this process that are given the same network find each other by name, as containers on a docker network do:

```lisp
(let ((backend (cl-linux:make-machine-network)))
  (cl-linux:with-machine (db :join backend :name "db")
    (cl-linux:machine-run db '("sh" "-c" "nc -lk -p 5432 -e echo 'hello from db' &"))
    (cl-linux:machine-wait-for db "tcp" "127.0.0.1:5432" :timeout 10)
    (cl-linux:with-machine (app :join backend :name "app")
      (cl-linux:machine-run app '("nc" "db" "5432") :output :string))))
;; => "hello from db
;; ", NIL, 0
```

- **Any TCP port of a machine is open to the others, its own loopback's too.** A connection arrives at the same port of `127.0.0.1` there, so
  a server that listens on that address alone is reached as well, and sees `127.0.0.1` as where it comes from. No rule narrows this.
- `:name` is also the machine's host name: up to 63 letters, digits, `-`, `_` and `.`, beginning with a letter or a digit. What follows its last dot
  cannot be a number, as programs would take it for an address. Two machines of a network cannot have one name.
- `:aliases` are other names. Several machines may share one, which then leads to the addresses of all. A machine's own name comes first.
- `:network` is about the outside alone, as without `:join`. Fellow machines need no permission, and `:allow`, `:connect` and `:hosts` are not asked about them.
- A machine is found from its start on, while it boots too: a connection waits for that, up to 30 seconds. A restored one is found once
  `restore-machine` returns. `machine-close` ends it, and frees the name.
- `machine-network-disconnect` hides a machine from the others until `machine-network-connect`. Its connections go on, and its own programs still
  reach the others. `:disconnected t` has a machine join hidden.
- A machine is on one network at most, and keeps its place until it is closed.
- It needs go-linux's program in the guest, which takes the connections.

### Servers of this process, and connections from it

A Lisp function can be a server on the network, and this process can connect to its members by name:

```lisp
(defun greet (stream)
  (format stream "hello ~a~%" (cl-linux:guest-connection-from stream)))

(let ((backend (cl-linux:make-machine-network)))
  (cl-linux:with-network-server (api backend "api:8080" #'greet)
    (cl-linux:with-machine (app :join backend :name "app")
      (cl-linux:machine-run app '("sh" "-c" "nc -lk -p 7000 -e echo 'hello from app' &"))
      (cl-linux:machine-wait-for app "tcp" "127.0.0.1:7000" :timeout 10)
      (list (cl-linux:machine-run app '("nc" "api" "8080") :output :string)
            (with-open-stream (c (cl-linux:machine-network-dial backend "tcp" "app:7000"))
              (read-line c))))))
;; => ("hello app
;; " "hello from app")
```

- The function, or the one a symbol names, is called for each connection, on a thread of its own, with a stream. What [a function of
  `:connect`](#having-connections-go-elsewhere) may do with it, and how the connection ends, is the same here. The 128 at a time for a machine
  are for both together.
- `guest-connection-from` is the `:name` of the machine that connected, and `nil` if it was this process.
- Several ports may share a name, but not with a machine. A server's name follows the rules for a machine's.
- `machine-network-serve` returns the server, for `network-server-close`. Keep it: nothing else frees the port. Calls that were begun go on after it,
  also after `with-network-server`.
- To take connections one by one, or on a thread of yours, let the function hand its stream over, and return only when that is done with it:
  the stream is closed then.
- `machine-network-dial` also takes an alias, which leads to the first of its machines. It returns what `machine-dial` does for a machine, with `"udp"`
  too. To a server of this process there is only `"tcp"`, without a limit on how many.
- Close what it returns. Otherwise the function at the other end may wait for ever, and keeps its thread.
- Closing it makes the function's next write fail, and the function ends there. To have it do all it was asked, call `guest-connection-close-write`, and
  read to the end before you close.
- A server that is closed and opened again has another address, which programs that keep the old one for a minute do not know.

Limits:

- TCP only, over IPv4. UDP and pings are refused.
- Machines have addresses of `198.18.0.0/15`. On a network, a machine reaches nothing else in that range, whatever its rules say. That matters where
  a proxy of the host's hands out such addresses for names outside ("fake IP").
- A machine's 128 connections include those to fellow machines. Each of these takes two file descriptors of this process, which all its
  machines share. Beyond 128, or while as many are still being carried to their end, one is refused or waits. Once there are no
  descriptors left, new connections fail, and mounted files and new machines too.
- **A connection that breaks off may look like one that ended** to the server at its other end, and to a client whose server resets it. A
  protocol that says how much there is to come notices. When the other *machine* ends, the connection is reset.
- What a program sent before it closed its connection has five minutes to get to the other machine. A server that reads so slowly that it does
  not (a few hundred KB are on the way at most) loses the rest, and sees an ordinary end.
- Programs may keep a name's address for a minute. An address is never given to another machine, so they are refused, not misled.

## Terminals and the console

- `machine-shell` runs a shell of the guest on this Lisp's terminal, with a terminal of its own in the guest (as
  `docker run -t`). In an editor's REPL it runs on the REPL's streams, a line at a time.
- `run-console` boots the kernel on this terminal; `Ctrl-]` leaves.
- `machine-console-input` types on a machine's console.

## Containers' images

The system `cl-linux/oci` takes an image from a registry, or one that `docker save`, `podman save` or another tool wrote. The image's programs run in the machine,
in a root of the image's files; neither Docker nor a virtual machine is needed.

```lisp
(asdf:load-system "cl-linux/oci")

;; Or, after docker save --platform linux/arm64 redis:7-alpine -o redis.tar: (cl-linux/oci:load-image "redis.tar")
(cl-linux:with-machine (m :image (cl-linux/oci:pull-image "redis:7-alpine"))
  (cl-linux:cmd-start (cl-linux:machine-entrypoint m))          ; the image's own program
  (cl-linux:machine-wait-for m "tcp" "127.0.0.1:6379" :timeout 60)
  (cl-linux:machine-run m '("redis-cli" "ping") :output :string))
```

- Images have to be for linux/arm64. Of an image for several processors that variant is taken; `cl-linux/oci:no-variant` if there is none.
- `pull-image` reads names as `docker pull` does and needs the program `curl`. The image has to be public: there is no way to give a password. The
  registry is asked each time which image the name means; layers are fetched only if the cache does not have the image. Registries are talked to
  over TLS, but for one on this computer (`localhost`, `127.0.0.1`).
- `load-image` takes a tar archive (not a compressed one) or the directory of an OCI image layout.
- Both convert an image once and keep the file in `~/.cache/cl-linux/images/` (`$XDG_CACHE_HOME`; or `:cache-directory`). `list-images` tells what is
  there, `cached-image` opens an image without asking the registry, and `remove-image` removes one: by its name, or by its id as `list-images` has it.
  Machines that run on it go on.
- `ensure-image` finds an image wherever it is: a path, the cache, or else the registry. `save-image` copies one from the cache to a file that
  running needs `cl-linux` alone for. From a shell: [`cl-linux run`](command.md#containers-images).
- `(cl-linux:open-image-file "program" :start 1000 :size 8192000)` is an image that lies in another file. `:image` takes it.
- `(cl-linux:load-kernel)` makes the kernel this program's own, before `sb-ext:save-lisp-and-die`: what is saved needs no file of the kernel, nor
  go-linux's program in the guest, if that was there. It is an error while a machine runs. A machine with another `:wasm` takes its place. [`cl-linux bundle`](command.md#executables)
  makes an executable with an image in it.
- `(cl-linux/oci:convert-image "redis.tar" "redis.img")` makes a file of your own instead. Running it needs `cl-linux` alone:
  `:image "redis.img"`.
- Layers compressed with zstd need the system `cl-linux/oci-zstd` too, and its library
  [zstd-pure](https://github.com/modus-lisp/zstd-pure), which is not in Quicklisp. It holds a layer in memory several times over: SBCL's
  usual heap of 1 GB is enough for some 150 MB.

What is different on such a machine:

- Programs get the image's environment, directory and user (root, if it names none); the machine's options and those of a `cmd` go before
  them. A program that is not there ends with the code 127, a user that is not there with 126.
- `machine-entrypoint` is the image's program with its default arguments, or with those given. `cmd-stop` sends the signal that the image names.
- `machine-wait-healthy` waits until the image's health check succeeds. `machine-kill-image-programs` ends all of the image's programs.
- Paths of copies, mounts, host programs and `machine-fs` are the image's. Changes to its files are kept in the machine's memory and are gone
  with it, unless a [snapshot](#snapshots) keeps them.
- `image-file-config` tells what the image says of its programs. Its ports are not published by themselves: `machine-publish` does it.

## Snapshots

`machine-snapshot` saves a running machine with all its programs, and `restore-machine` starts a machine that goes on from
there: much sooner than one that boots, and with whatever was set up already.

```lisp
(let ((ready (cl-linux:with-machine (m)
               (cl-linux:machine-run m '("sh" "-c" "echo prepared > /tmp/state"))
               (cl-linux:machine-snapshot m :timeout 60))))
  (unwind-protect
       (cl-linux:with-restored-machine (m ready)
         (cl-linux:machine-run m '("cat" "/tmp/state") :output :string))
    (cl-linux:snapshot-close ready)))
;; => "prepared
;; ", NIL, 0
```

- The saved machine runs on after a few milliseconds. A snapshot can be restored any number of times,
  also while the saved machine and others restored from it run.
- `snapshot-close` gives back the memory a snapshot takes: what the guest had in use, 17 MB for the machine above.
  `with-snapshot` does it when its body is left. Left to the garbage collector, it can stay for long.
- `restore-machine` takes `new-machine`'s options, and nothing is taken over from the saved machine: neither `:env` nor
  `:exec-timeout`. `:image` has to be the same (its size and first 64 KiB are compared), `:memory-bytes` too if it is given.
  `:jit` may differ.
- `:network` and `:join` can be given only if the saved machine had one of them; without them the restored one reaches nothing. Of addresses
  looked up before the snapshot the host does not know the names: they are refused until they are looked up again.
- Programs run by `machine-run` or a `cmd` end in the restored machine, as nobody there holds their other end. Background
  programs go on, but their connections to the outside are gone. One that only waits for data from such a connection may
  not notice.
- The restored machine has the `:mounts` and `:programs` it is given, not the saved one's. Those are taken away: whatever is mounted at the
  mounts' paths, by the guest too, and the programs' files, but for one that the guest has changed. A program of the guest that used one of the saved mounts gets errors from the files it
  held open there; a host program that was running ends with exit code 126.
- A machine with a mount over all of `/etc` or `/bin` can be saved, but not restored.
- `snapshot-blocked` is signaled if a program does not come to rest: one stopped by a signal (`snapshot-blocked-task` names it),
  one that waits for a mounted file system of yours to answer,
  or now and then one of a busy machine, where trying again helps.
- In the saved machine, a program that waits with a time limit (`epoll_wait`, `sigtimedwait`) may see `EINTR` once.
- A snapshot holds all of the guest's memory, secrets included.
- It is not kept in a core saved with `save-lisp-and-die`. A machine with a writable disk cannot be saved.

### Snapshots as files

```lisp
(cl-linux:write-snapshot ready "ready.snapshot")

;; In this Lisp process or another
(cl-linux:with-snapshot-file (s "ready.snapshot")
  (cl-linux:with-restored-machine (m s) ...))
```

- `write-snapshot` writes to a path or a stream of octets, and `read-snapshot`, which `with-snapshot-file` uses, reads from one.
  The file is not compressed: it is as large as what the guest had in use.
- A path that is a string is taken literally: `~` and `*` mean nothing. A relative one starts from
  `*default-pathname-defaults*`.
- A file that exists is not written over unless `:if-exists :supersede` is given, and one is there under its name only once it is
  whole. Superseding makes a new file, which the old one's other hard links do not see; a symbolic link is followed.
- While a snapshot is written, restoring from it and closing it wait.
- **The file holds all of the guest's memory, secrets included.** Only its user may read it. With a stream, or a copy, that is up to
  you.
- **Read only files that you wrote or trust.** Damage such as a file cut short is found, but not changed memory, with which a
  machine may never answer: a `:timeout` for its first program tells. Whoever makes one on purpose decides what the guest's kernel
  does, also with the disks, directories and network that you give the machine. The kernel is meant to reach nothing else of the
  host, but this has not been tested against one made to get out.
- If the process is killed while it writes, a file `.cl-linux-*` is left in the directory: delete it.
- The kernel has to be the same file as the saved machine's, and the image too, which the snapshot does not contain.

## What is not there yet

`:jit :direct` on Linux hosts.
