# Development

## Layout

| Path | Contents |
|---|---|
| `cl-linux.asd` | The system definition |
| `src/wasm.lisp` `translate.lisp` `state.lisp` `rt.lisp` | Reading wasm, translating it to Common Lisp, the state its functions read, and the runtime helpers |
| `src/atomic.lisp` | wasm's atomic instructions, for a kernel that runs on several processors |
| `src/fix.lisp` | Faults of the kernel that are corrected as its functions are translated |
| `src/kernel-state.lisp` | What the host keeps of each running kernel and of its processors, and which threads see it |
| `src/host.lisp` | The kernel's host (WASI imports, kernel task threads, interrupts, block devices, the vsock device) |
| `src/net.lisp` | The network device and the network behind it (go-linux's `internal/netstack`) |
| `src/jit.lisp` | The host side of the kernel's JIT (go-linux's `internal/kernel/jit.go`) |
| `src/direct-state.lisp` `a64.lisp` `verify.lisp` `direct.lisp` | `:jit :direct`: its state, the translator to arm64 machine code, the check of what it wrote, and what runs it (go-linux's `internal/translate`) |
| `src/vsock.lisp` `session.lisp` | vsock and sessions (the same protocols as go-linux's `internal/vsock` and `internal/session`) |
| `src/linux.lisp` `tar.lisp` | The public API, and tar |
| `src/p9.lisp` `hostfs.lisp` | The 9P2000.L file server, host directories, `fs-*` file systems and mounts (go-linux's `internal/p9`, `internal/hostfs`, `mount.go`) |
| `src/hostprog.lisp` | Host programs and `machine-fs` (go-linux's `internal/hostprog`, `program.go`, `fs.go`) |
| `src/connect.lisp` | Connections to the guest's servers and published ports (go-linux's `forward.go`, `ready.go`) |
| `src/netrule.lisp` | Rules for where a guest may connect to (go-linux's `internal/netrule`) |
| `src/netserve.lisp` | Lisp functions as the other end of the guest's connections |
| `src/netlocal.lisp` | Connections inside this process, to a Lisp function that is a server on a network of machines |
| `src/netjoin.lisp` | Networks of machines: names, addresses, servers of this process, and what carries a connection to another machine (go-linux's `network.go`) |
| `src/netloop.lisp` | The thread that carries a machine's network, and the work it gives to others |
| `src/dns.lisp` | The DNS server the guest sees (go-linux's `internal/netstack`, `internal/egress`) |
| `src/nettcp.lisp` | The guest's TCP connections, as a state machine without sockets (go-linux's `internal/netstack`) |
| `src/netudp.lisp` | The guest's UDP flows, on sockets of the host (go-linux's `internal/netstack`) |
| `src/netsock.lisp` | What carries those connections on sockets of the host (go-linux's `internal/egress`, `internal/netstack`) |
| `src/fetch.lisp` | The kernel and go-linux's program in the guest: where they are looked for, and fetching them |
| `src/snapshot.lisp` `snapfile.lisp` | Snapshots of a running machine, and their files (go-linux's `snapshot.go`) |
| `src/erofs.lisp` `rootfs.lisp` | Images made of the layers of containers (go-linux's `internal/erofs`, `internal/rootfs`) |
| `src/imagefile.lisp` | The file a container's image is converted to: its file system and what it says of its programs |
| `src/container.lisp` | Running programs in containers' images (go-linux's `container.go`) |
| `src/console.lisp` | A program of the guest or the kernel's console on this terminal or the REPL (go-linux's `golinux run -t`, `golinux console`) |
| `src/stream.lisp` `api.lisp` | Lisp streams over the library's channels, and the Lisp-shaped layer (`with-*`, `machine-run`) |
| `oci/` | The systems `cl-linux/oci` and `cl-linux/oci-zstd`: images from archives and registries, and the cache of converted ones (go-linux's `oci`) |
| `docs/` | The guide, the JITs, and this file |
| `tests/` | Tests (the same checks as go-linux's tests of the same names); `run.sh` runs them all |
| `bench/` | Benchmarks |
| `examples/` | Examples that are too long for the guide |
| `scripts/` | For development: load from the repository, build a core, boot on the console; what CI needs |
| `tools/` | Helpers for the tests (Go) |
| `command/` | The command `cl-linux` |
| `roswell/` | Its Roswell script, which only loads and calls it |

## How it fits together

- **The kernel** is a wasm module. Its functions are translated to Common Lisp and compiled when first used, and kept in
  the cache: one directory per kernel, translator, layout of the state (`src/state.lisp`) and SBCL version. Those that most machines call (`src/first.lisp`, made by
  `scripts/first-functions.lisp`) are compiled at once in forks and kept as one file (`src/pack.lisp`).
  Of the others, those that have come together since are put into a second file when a machine starts.
- **Faults of the kernel** that lose or falsify data, and are not corrected in any release yet, are corrected in `src/fix.lisp`: it replaces a few
  calls and loads in the translated functions, some of them as Linux's own later fixes do in C, or wraps one. They are for the builds of the kernel that are listed there, known by their MD5, each with the offsets of its structs; any other runs as it is.
  One is of terminals: a program that ended right after its last output lost that now and then. The others are of mounted directories: text appended to a file that had been read came back as zeros for a second or while it was being written, and programs that
  appended to one file at the same time overwrote each other's lines. Group `terminal` of `tests/linux-test.lisp` fails with a kernel that has the first, and group `mount` with one that has the others, though not every time: some need two programs to meet. Whoever moves to another kernel looks at each: what that
  kernel has corrected goes, and the rest gets its layout.
- **Kernel tasks** each run on a Lisp thread of their own, one at a time for each of the kernel's processors, of which machines have one. Threads are kept
  and reused, also by later machines.
- **The state of a kernel** is a struct, and each of its processors has one too, with a reference to the kernel's (`src/kernel-state.lisp`).
  `*k*` is bound to a processor's. Names such as `*running*` read a slot of that, and names such as `*net*` a slot of the kernel's.
  Only the kernel's own threads, and a machine's start and end, have it bound. All others find a state whose slots are not
  set, and an error: what they call takes the state from the machine, network or session it is given (`with-state`). So a
  thread that serves one machine can call another's functions, and a function that forgets whose state it needs fails when it reads
  something of it (a write alone is not noticed: the tests look for those at their end). The state of `:jit :direct` is another struct,
  which the functions that replace some of the kernel's bind for each call; in a machine without it they call the kernel's.
- **What machines share**: the translated functions, so a kernel can only be loaded while none runs (`use-kernel`); the functions' compiling
  (`ensure-compiled`: each machine puts what it calls into its own function table); the modules compiled for `:jit t`, their queue and threads; the
  threads kept for reuse; and address ranges that ended machines leave to the next. The order in which their locks are taken is written at `*machine-lock*`
  in `src/host.lisp`. What a machine held is given back by its last task, or by `machine-close`, whichever comes later (`release-state`).
- **The host's side** talks to a program in the guest over vsock: programs, mounts (9P), host programs and connections all
  go through it, with go-linux's protocols.
- **The guest's programs** are aarch64 code, which the kernel interprets, or a [JIT](jit.md) runs.

## Tests

```sh
export UNKERNEL_WASM=/path/to/unkernel-up.wasm            # ~/.cache/cl-linux/parts/unkernel-up-base-v270102-4e37c25.wasm, once fetched
export GO_LINUX_GUEST_END=/path/to/guest.linux-arm64      # ~/.cache/cl-linux/parts/go-linux-guest-*
sbcl --non-interactive --load scripts/load.lisp --load tests/linux-test.lisp   # the public API
sh tests/run.sh                                           # all tests; or parts: units, linux, direct, or names such as hostfs
```

`tests/run.sh` says at its top what it reads. It wants `LINUX_TEST_IMAGE` too, the `alpine.erofs` of unkernel's release v0.3.0-261207-8a09fc1, and the libraries of
`cl-linux/oci-zstd` where ASDF finds them. GitHub Actions runs it for every pull request, on macOS and Linux (`.github/workflows/`), once
`scripts/ci-setup.sh` has fetched what it needs: SBCL, the libraries, the kernel and the image, each of a fixed version and checked. That
script does the same on a computer of yours, in a directory you name. If a test fails there, its whole output is an artifact of the run.

Before another kernel becomes the one that is fetched, the tests can run with it in `UNKERNEL_WASM`: the cache is by the kernel's MD5, so
that both can be used in turn. What is listed below has to be there first: without it `direct` stops at its beginning, and `translate` skips
checks. Then one check of `fetch` fails, which says that the kernel is not the one that is fetched.

What cl-linux knows of a kernel is by its MD5, and has to be found anew for the next one. Then `scripts/first-functions.lisp` is run with it, and its place, size and
checksums go into `src/fetch.lisp`.

- `*fixes*` and `*inlined*` in `src/fix.lisp`: the faults that are put right as it is translated, and kwemu's interpreter `kw_run`, which
  `:jit :direct` replaces. In Linux 7.4 the compiler had put it into the function that calls it, and it is taken out again.
  For a kernel without a `kw_run`, `translate-test.lisp` prints the places that could be it.
  The release's kernel for several processors has faults of its own there, and its URL and checksum are in `scripts/ci-setup.sh`.
- `*kwemu-places*` in `src/direct.lisp`: where kwemu keeps the exclusive monitor and which instructions it runs. `direct-test.lisp` finds
  them, and prints them. For that it has to be told (`*own-cpu*`) where three of the kernel's variables are: `wasm_kw_cpu` and
  `kw_cpu_size`, which `kw_cpu_setup` reads, and what `flush_tlb_mm` compares its argument with. Their translations show the addresses.
- That everything which empties kwemu's TLB goes through a function that `direct-hooks` (`src/direct.lisp`) replaces. Were kwemu's
  `flushAll` a part of some function instead of called by it, the guest would go on with pages that are no longer its own, and nothing
  would tell. Translate every function, and look at which name it and which use the same fields of struct kw_cpu.

A JIT is refused with a kernel whose kwemu has an interface that it is not written for (`*jit-slot-counts*`, `*direct-abis*`), and
`:jit :direct` with one that lacks a function it replaces (`*direct-functions*`). Both are refused with unkernel's kernel for several
processors, known by its shared memory. cl-linux can translate that kernel and run it without a JIT; machines have one processor all the same, except in tests (`TEST_CPUS`).

`tests/readme.sh` is not among them: it follows the README's installation with its very commands, up to a shell of alpine's image and an executable, with the SBCL that Roswell chooses
and all from the network. It is for a fresh computer alone, and refuses others; GitHub Actions runs it in a container of Debian and on macOS.

On Linux, run them as a user other than root, whom no permission of a file stops, and with a temporary directory on a file system that tells upper
from lower case. In a container, have it reap processes (`docker run --init`). To run them without a network is fine.

Each file of `tests/` is run in the same way. Without booting the kernel:

| Test | Of |
|---|---|
| `smoke.lisp` | A few of the kernel's functions, called directly |
| `translate-test.lisp` | The translator; with `UNKERNEL_WASM`, on all of the kernel too |
| `state-test.lisp` | The state of each kernel and of its processors: that it is its own, and given back |
| `pack-test.lisp` | The first functions, compiled in forks (no machine runs) |
| `vsock-test.lisp` `session-test.lisp` `block-test.lisp` | vsock, sessions, block devices |
| `net-test.lisp` | The network device: ARP, DHCP, ping |
| `tar-test.lisp` | tar (needs go) |
| `p9-test.lisp` `hostfs-test.lisp` | The file server and host directories |
| `hostprog-test.lisp` | Host programs (needs go-linux's program in the guest) |
| `fetch-test.lisp` | Fetching the kernel and the guest's program, from a server of the test's own (loopback alone; needs the program `curl`) |
| `netrule-test.lisp` | Rules for where a guest may connect to |
| `image-test.lisp` | Archives read as they come, and images made of layers (no kernel) |
| `oci-test.lisp` | Images from archives, layouts and a registry of the test's own (it needs the program `curl`). Needs the libraries of `cl-linux/oci`: load that system before it. It runs machines too, but for `OCI_TEST=unit` |
| `command-test.lisp` | The command: its options, and the script run as a process with a stand-in for `ros`, on an image of the test's own (loopback alone). Needs what `oci-test.lisp` needs. `COMMAND_TEST=unit` leaves the processes out, `COMMAND_TEST_CASE=signal` runs the cases with that in their name |
| `dns-test.lisp` | The network's thread and the DNS server (no kernel; looks up nothing but localhost) |
| `nettcp-test.lisp` | The guest's TCP connections, against a guest that loses frames (no kernel, no sockets) |
| `netudp-test.lisp` | The guest's UDP flows on sockets of the host (no kernel; loopback alone) |
| `netsock-test.lisp` | The same on sockets of the host (no kernel; loopback alone) |
| `direct-test.lisp` | `:jit :direct` against kwemu, on random instructions, and its verifier. `DIRECT_TEST_SEED` gives other ones (arm64) |

Running programs in the guest:

| Test | Of |
|---|---|
| `exec-test.lisp` | Sessions with the guest: on the base system, or on a distribution with `EXEC_TEST=image BOOT_DISKS=alpine.erofs` |
| `linux-test.lisp` | The public API. Copying, host programs and `machine-fs` need go-linux's program in the guest |

`linux-test.lisp` reads:

- `LINUX_TEST=exec,copy,...`: only these groups. They are the last string in each `deftest`'s first line.
- `TEST_CPUS=4`: all machines with so many processors. That needs unkernel's kernel for several (`unkernel-smp.wasm`), which `UNKERNEL_WASM` has to
  name; cl-linux does not fetch it. Snapshots and the JITs do not work with it yet: leave out the groups `snapshot`, `snapfile`, `net` and `jit`; in the others, tests of these are skipped. One test builds a program
  for the guest (`tools/smpguest`) and needs `go`. `UNKERNEL_SMP_WASM=... sh tests/run.sh cpus` runs the groups that CI does.
- `LINUX_TEST_JIT=direct`: all machines with `:jit :direct` (leave out the group `jit`, which is about `:jit t`).
- `LINUX_TEST_IMAGE=alpine.erofs`: the distribution image test too.

The terminal tests of the group `console` need a pseudo-terminal, and are skipped where none can be opened.

## A core that boots faster

A core with the cached functions loaded saves loading them at each start:

```sh
CORE_OUT=kernel.core sbcl --non-interactive --load scripts/load.lisp --load scripts/build-core.lisp
sbcl --core kernel.core --non-interactive --load tests/exec-test.lisp
```

## Benchmarks

The files of `bench/` say at their top what they measure and how to run them. Several are the same measurement as a
go-linux benchmark; those of the guest took 1.1 to 1.4 times as long as on go-linux v0.2.0, both without a JIT and with Linux 7.3.8. The network was not
compared: `bench/bench-network.lisp` measured 700 to 900 MB/s to the guest and 1,400 MB/s from it on an arm64 Mac.
