;;;; cl-linux: run Linux (unkernel's wasm) inside an SBCL process. A Common Lisp port of go-linux.

(defsystem "cl-linux"
  :description "Run a Linux kernel (unkernel's wasm, translated to Common Lisp) inside an SBCL process: a port of go-linux"
  :author "Hayato Mikami"
  :license "MIT OR Apache-2.0"
  :version "0.1.0"
  :depends-on ((:require "sb-posix") (:require "sb-md5") (:require "sb-bsd-sockets") "uiop")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "wasm")
               (:file "rt")
               (:file "translate")
               (:file "vsock")
               (:file "host")
               (:file "net")
               (:file "jit")
               (:file "a64")
               (:file "verify")
               (:file "direct")
               (:file "session")
               (:file "tar")
               (:file "linux")
               (:file "netrule")
               (:file "netloop")
               (:file "dns")
               (:file "nettcp")
               (:file "netsock")
               (:file "netudp")
               (:file "stream")
               (:file "p9")
               (:file "hostfs") (:file "hostprog")
               (:file "container")
               (:file "connect")
               (:file "netserve")
               (:file "snapshot") (:file "snapfile")
               (:file "erofs") (:file "rootfs") (:file "imagefile")
               (:file "api")
               (:file "console")))
