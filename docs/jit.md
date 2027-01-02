# JITs

By default the guest's programs are interpreted by kwemu, the kernel's own interpreter of aarch64 code. A JIT makes them
faster. It is chosen per machine, and the guest's programs give the same results with any:

```lisp
(cl-linux:with-machine (m :jit :direct)
  (cl-linux:machine-run m '("sh" "-c" "seq 1 20000 | sort -r | tail -1") :output :string))
;; => "1
;; ", NIL, 0
```

| | none (default) | `:jit t` | `:jit :direct` |
|---|---|---|---|
| Hosts | all | all | arm64 only, macOS or Linux; an error elsewhere |
| How hot code runs | interpreted | compiled by SBCL's `compile` | as the host's machine code |
| State | | stable | **experimental** |
| After go-linux's | | `RegionJIT` | `BasicBlockJIT` |

## Which one

- **None**: short commands, and whenever speed does not matter.
- **`:jit :direct`**: on arm64, programs that compute for longer than a few hundredths of a second. It is the
  fastest by far, from the first run on. It is also the newest: when something looks wrong, try without it.
- **`:jit t`**: on other hosts, for a machine that runs the same programs many times over. The first runs, while it
  compiles, can take longer than without a JIT.

## Speed

Seconds, on an Apple silicon Mac, with a core that has the kernel's functions loaded. *Later* is the median of five runs
after four others, for `:jit t` once it had nothing left to compile. They are of Linux 7.3.8, the kernel before this one; with Linux 7.4
later runs of such commands took at most a tenth longer.

| Command | none | `:jit t`, first | `:jit t`, later | `:direct`, first | `:direct`, later |
|---|---|---|---|---|---|
| A shell loop, 5,000 times round | 0.59 | 0.94 | 0.32 | 0.03 | 0.03 |
| `seq 1 20000 \| sort -r` | 0.95 | 1.78 | 0.51 | 0.21 | 0.06 |
| `sha256sum` of 1 MB | 0.27 | 0.27 | 0.04 | 0.02 | 0.02 |
| `seq 1 20000 \| gzip \| gzip -d \| md5sum` | 0.34 | 0.58 | 0.25 | 0.03 | 0.02 |

Booting took 0.05 s without a JIT, 0.19 s with `:jit t` and 0.14 s with `:jit :direct`. A command that does next to
nothing (`true`) takes 1 to 2 ms with any. In a Linux container on such a Mac, no JIT was
as fast, and `:direct` up to a third slower.

## `:jit t`

kwemu hands hot code over as small wasm modules. They go through the same translator as the kernel and SBCL's `compile`,
on threads of their own while the guest goes on.

- Compiled modules are kept in the process for all its machines, and on disk next to the kernel's compiled functions for
  later processes; a core built with `scripts/build-core.lisp` holds them too. Few are found again yet, since kwemu's
  modules hold addresses that change from boot to boot.
- Each compile makes tens of megabytes of garbage. While a machine with this JIT runs, the garbage collector runs less often:
  `bytes-consed-between-gcs` is raised to a quarter of the heap, at most 1 GiB, and set back when the last of them ends.
- How many compile at once follows the free heap: one for every 384 MB, at most 4.

## `:jit :direct`

Blocks of guest code are translated to arm64 machine code and run on the host's processor, in place of kwemu.

- What is translated: integer code, floating point, most SIMD, with its loads and stores of structures (`LD1` to `ST4`),
  exclusives, atomics (`LDADD` and its like, `SWP`, `CAS`), the cache-zeroing instruction, and the cryptographic (AES,
  SHA, 64-bit `PMULL`) and CRC32 instructions that OpenSSL, for one, uses for TLS. Others (`CASP`, for one) go to
  kwemu one by one: programs that use them work, but run slower there.
- Atomics, cryptographic and CRC32 instructions are translated if the kernel has them turned on and the host's
  operating system says that its processor has them. If not, or with a kernel that cl-linux does not know well enough (another than the one it fetches, say), they are kwemu's.
- Every load and store of the guest goes through a check of its address, and the machine code of each block is itself
  checked by a separate verifier (`src/verify.lisp`) before it can run. A block it refuses is left to kwemu.
- Nothing is kept on disk; translating is quick.

## Seeing what it did

`machine-jit-stats` returns a plist, all zeros without a JIT, also for a machine that is closed. Its keys differ between the two:

- `:jit t`: `:requests`, `:compiled`, `:pending`, `:compile-seconds`, how often an earlier compile was found
  (`:memo-hits`, `:disk-hits`), and others its docstring lists.
- `:jit :direct`: `:native` and `:kwemu` (instructions run as machine code, and by kwemu), `:blocks` (translated), `:refused`
  (by the verifier), `:isa` (which optional instructions are translated, as bits of unkernel's `KW_ISA_*`), and others.
