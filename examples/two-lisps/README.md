# Two Lisps, one factorial

SBCL runs Linux, that Linux runs [Modus](https://github.com/modus-lisp/modus), another Common Lisp, and the two compute
one factorial together. Both load the same [fact.lisp](fact.lisp), where each call asks the other Lisp for the next:

```lisp
(defun fact (n)
  (if (< n 2) 1 (* n (ask-the-other-lisp (- n 1)))))
```

```
Modus | (fact 6)
SBCL  |   (fact 5)
Modus |     (fact 4)
SBCL  |       (fact 3)
Modus |         (fact 2)
SBCL  |           (fact 1)
SBCL  |           => 1
Modus |         => 2
SBCL  |       => 6
Modus |     => 24
SBCL  |   => 120
Modus | => 720
```

Modus connects to an address that no computer has: a Lisp function on the host answers it
([the guest's network](../../docs/guide.md#the-guests-network)). The guest can reach nothing else.

## Running it

It needs an arm64 computer, for `:jit :direct`, and 3 GB for the guest's memory. Modus
([MIT license](https://github.com/modus-lisp/modus)) is not in this repository:

1. Have the kernel, as in [Requirements](../../README.md#requirements): `(cl-linux:fetch-parts)`, or set `UNKERNEL_WASM`.
2. Get `modus-linux-arm64` of 2026-12-27 (35 MB) from
   [modus-lisp/dist](https://github.com/modus-lisp/dist/tree/HEAD/bin/20261227). The example checks its SHA-256, and
   runs it in the guest only.
3. From the root of this repository:

```sh
MODUS=/path/to/modus-linux-arm64 sbcl --non-interactive --load examples/two-lisps/demo.lisp
```

The first run takes a minute or more, and prints what it compiles: the kernel's functions are translated when first
used. Later runs take about ten seconds, most of it Modus compiling its socket library, as each run is a new machine.
