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
               (:file "state")
               (:file "rt") (:file "atomic")
               (:file "translate") (:file "fix")
               (:file "vsock")
               (:file "kernel-state")
               (:file "host")
               (:file "net")
               (:file "jit")
               (:file "direct-state")
               (:file "a64")
               (:file "verify")
               (:file "direct")
               (:file "session")
               (:file "tar")
               (:file "linux")
               (:file "first") (:file "pack")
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
               (:file "netserve") (:file "netlocal") (:file "netjoin")
               (:file "snapshot") (:file "snapfile") (:file "fetch")
               (:file "erofs") (:file "rootfs") (:file "imagefile")
               (:file "api")
               (:file "console")))

;;; Containers' images from archives. A system of its own: cl-linux itself needs no libraries.
(defsystem "cl-linux/oci"
  :description "Containers' images, of registries and docker save's archives, for cl-linux"
  :author "Hayato Mikami"
  :license "MIT OR Apache-2.0"
  :version "0.1.0"
  :depends-on ("cl-linux" "ironclad/digest/sha256" "com.inuoe.jzon" "semz.decompress")
  :pathname "oci/"
  :serial t
  :components ((:file "package") (:file "json") (:file "blob") (:file "archive") (:file "cache") (:file "reference") (:file "http") (:file "registry") (:file "image")))

;;; What roswell/cl-linux.ros runs. It loads cl-linux/oci itself when a command needs it.
(defsystem "cl-linux/command"
  :description "The command cl-linux"
  :author "Hayato Mikami"
  :license "MIT OR Apache-2.0"
  :version "0.1.0"
  :depends-on ("cl-linux")
  :pathname "command/"
  :serial t
  :components ((:file "package") (:file "options") (:file "command") (:file "container") (:file "bundle")))

;;; Layers compressed with zstd. zstd-pure is not in Quicklisp: https://github.com/modus-lisp/zstd-pure
(defsystem "cl-linux/oci-zstd"
  :description "Layers compressed with zstd for cl-linux/oci"
  :author "Hayato Mikami"
  :license "MIT OR Apache-2.0"
  :version "0.1.0"
  :depends-on ("cl-linux/oci" "zstd-pure")
  :pathname "oci/"
  :components ((:file "zstd")))
