;;;; Packages. cl-linux holds the public API (and the translator and host internals); cl-linux.kernel holds
;;;; the translated kernel functions and their runtime helpers (rt.lisp).

#-sbcl (error "cl-linux runs on SBCL only (it uses SBCL's threads, sb-posix and system area pointers)")

(defpackage :cl-linux
  (:use :cl)
  (:shadow #:import)
  (:export
   ;; Machine
   #:new-machine #:machine-close
   #:make-mount #:mount #:mount-path #:mount-fs #:mount-read-only #:open-host-dir #:host-dir-close #:host-dir
   #:fs-stat #:fs-read-dir #:fs-open-file #:fs-read-link #:fs-write-file #:fs-mkdir #:fs-remove #:fs-rename
   #:fs-symlink #:fs-link #:fs-chmod #:fs-chtimes #:fs-error
   #:file-info #:make-file-info #:file-info-name #:file-info-type #:file-info-mode #:file-info-size
   #:file-info-mtime #:file-info-ino #:machine-stopped-p #:machine-exec #:machine-command
   #:machine-copy-to #:machine-copy-from #:open-image-file #:image-file
   #:exec-result #:exec-result-stdout #:exec-result-stderr #:exec-result-exit-code #:exec-result-signal
   ;; Cmd
   #:cmd #:cmd-args #:cmd-env #:cmd-dir #:cmd-user #:cmd-terminal #:cmd-stdin #:cmd-stdout #:cmd-stderr
   #:cmd-start #:cmd-wait #:cmd-run #:cmd-output #:cmd-combined-output
   #:cmd-stdin-pipe #:cmd-stdout-pipe #:cmd-stderr-pipe
   #:cmd-signal #:cmd-stop #:cmd-resize #:cmd-string
   #:terminal #:make-terminal
   ;; Pipes
   #:bpipe #:make-bpipe #:bpipe-write #:bpipe-read-some #:bpipe-read-all #:bpipe-close-write #:bpipe-close-read
   ;; Signals
   #:parse-signal #:signal-name #:signal-string
   ;; Errors
   #:linux-error #:linux-error-message #:linux-error-cause #:error-is
   #:machine-stopped #:deadline-exceeded #:closed-pipe
   #:exit-error #:exit-error-code #:exit-error-signal #:exit-error-stderr
   #:output-limit #:output-limit-result
   #:errno #:errno-number #:make-errno
   #:copy-error #:copy-error-path #:copy-error-said
   ;; tar
   #:tar-read #:tar-write #:tar-error #:tar-entry #:make-tar-entry
   #:te-name #:te-typeflag #:te-mode #:te-uid #:te-gid #:te-size #:te-mtime #:te-linkname
   #:te-uname #:te-gname #:te-devmajor #:te-devminor #:te-content
   #:tar-file #:tar-dir #:tar-symlink #:tar-hardlink
   ;; Locations
   #:default-wasm #:default-cache))

(defpackage :cl-linux.kernel
  (:use :cl))
