# Third-party notices

cl-linux's host (the kernel's imports, vsock, sessions and the public API) is a rewrite that follows go-linux's design
and protocols. `tools/smpguest`, a program for the tests, is a copy of one of go-linux's. go-linux's license follows.

## go-linux (https://github.com/goccy/go-linux)

```
MIT License

Copyright (c) 2026 Masaaki Goshima

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

## Not included

- **The kernel** (unkernel's `unkernel-up.wasm`, GPL-2.0-only: Linux, and BusyBox) is not in this repository. Users provide it, or
  cl-linux fetches it from unkernel's release once they agree; the source is at https://github.com/pithings/unkernel. It
  is translated to Common Lisp at run time. What is translated (the cache's `.lisp` and `.fasl` files) and a core with
  it loaded are made from the kernel, so distributing them is subject to GPL-2.0-only.
- **go-linux's guest program** (`internal/hostprog/guest.linux-arm64`, MIT), which `CopyTo` / `CopyFrom` put in the guest,
  is not in this repository (it is fetched from go-linux's once the user agrees, or `GO_LINUX_GUEST_END` names it).
- **Modus** (`modus-linux-arm64`, MIT), which [examples/two-lisps](examples/two-lisps/README.md) runs in the guest, is not
  in this repository (its path is given in the environment variable `MODUS`).
