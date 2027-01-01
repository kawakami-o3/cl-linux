;;;; Packages. cl-linux holds the public API (and the translator and host internals); cl-linux.kernel holds
;;;; the translated kernel functions and their runtime helpers (rt.lisp).

#-sbcl (error "cl-linux runs on SBCL only (it uses SBCL's threads, sb-posix and system area pointers)")

(defpackage :cl-linux
  (:use :cl)
  (:shadow #:import)
  (:export
   ;; Machine
   #:make-machine-network #:machine-network #:machine-network-connect #:machine-network-disconnect
   #:machine-network-serve #:network-server #:network-server-close #:with-network-server #:machine-network-dial
   #:new-machine #:machine-close #:machine-jit-stats
   #:machine-snapshot #:restore-machine #:snapshot #:snapshot-close #:snapshot-memory-bytes #:snapshot-blocked
   #:snapshot-blocked-task #:with-snapshot #:with-restored-machine #:write-snapshot #:read-snapshot #:with-snapshot-file
   #:make-mount #:mount #:mount-path #:mount-fs #:mount-read-only #:open-host-dir #:host-dir-close #:host-dir
   #:fs-stat #:fs-read-dir #:fs-open-file #:fs-read-link #:fs-write-file #:fs-mkdir #:fs-remove #:fs-rename
   #:fs-symlink #:fs-link #:fs-chmod #:fs-chtimes #:fs-error
   #:file-info #:make-file-info #:file-info-name #:file-info-type #:file-info-mode #:file-info-size
   #:file-info-mtime #:file-info-ino
   ;; What the guest may reach outside
   #:make-network #:network #:network-permits-p #:destination-matches-p #:make-destination #:destination
   #:destination-protocol #:destination-names #:destination-address #:destination-port
   ;; Host programs
   #:make-program #:program #:program-path #:program-run #:+default-max-host-programs+
   #:process #:process-args #:process-env #:process-pid #:process-parent-pid #:process-uid #:process-gid
   #:process-stdin #:process-stdout #:process-stderr #:process-gone-p #:process-wait-gone
   #:process-dir #:process-chdir #:process-umask #:process-open #:process-open-file
   #:process-stat #:process-lstat #:process-mkdir #:process-unlink #:process-rmdir #:process-remove
   #:process-rename #:process-link #:process-symlink #:process-readlink #:process-chmod #:process-chown
   #:process-lchown #:process-chtimes #:process-lchtimes #:process-pipe #:process-dial #:process-start
   #:guest-file #:guest-file-name #:guest-file-read #:guest-file-read-at #:guest-file-read-all
   #:guest-file-write #:guest-file-write-at #:guest-file-seek #:guest-file-close #:guest-file-stat
   #:guest-file-sync #:guest-file-truncate #:guest-file-chmod #:guest-file-chown #:guest-file-read-dir
   #:guest-file-stream
   #:dir-entry #:dir-entry-name #:dir-entry-type #:dir-entry-info
   #:child #:child-pid #:child-wait #:child-signal
   #:guest-stat #:guest-stat-name #:guest-stat-type #:guest-stat-mode #:guest-stat-perm #:guest-stat-uid
   #:guest-stat-gid #:guest-stat-size #:guest-stat-nlink #:guest-stat-ino #:guest-stat-dev #:guest-stat-rdev
   #:guest-stat-blksize #:guest-stat-blocks #:guest-stat-atime #:guest-stat-mtime #:guest-stat-ctime
   #:+o-rdonly+ #:+o-wronly+ #:+o-rdwr+ #:+o-create+ #:+o-excl+ #:+o-trunc+ #:+o-append+ #:+o-nonblock+
   #:+o-dsync+ #:+o-directory+ #:+o-nofollow+ #:+o-sync+
   #:machine-fs #:guest-fs #:guest-fs-stat #:guest-fs-lstat #:guest-fs-read-dir #:guest-fs-process
   #:guest-fs-close #:guest-fs-sub
   #:machine-stopped-p #:machine-exec #:machine-command
   #:machine-copy-to #:machine-copy-from #:open-image-file #:image-file
   ;; Containers' images
   #:machine-entrypoint #:machine-kill-image-programs #:machine-wait-healthy #:no-health-check #:image-file-config #:image-config #:image-config-entrypoint #:image-config-cmd #:image-config-env
   #:image-config-directory #:image-config-user #:image-config-ports #:image-config-volumes #:image-config-stop-signal
   #:image-config-health-test #:image-config-health-interval #:image-config-health-timeout #:image-config-health-start-period
   #:image-config-health-retries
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
   #:path-error #:path-error-op #:path-error-path #:path-error-new-path #:process-gone #:file-closed
   #:copy-error #:copy-error-path #:copy-error-said
   ;; tar
   #:tar-read #:tar-write #:tar-error #:tar-entry #:make-tar-entry
   #:te-name #:te-typeflag #:te-mode #:te-uid #:te-gid #:te-size #:te-mtime #:te-linkname
   #:te-uname #:te-gname #:te-devmajor #:te-devminor #:te-content #:te-mtime-ns #:te-xattrs
   #:tar-file #:tar-dir #:tar-symlink #:tar-hardlink
   ;; The Lisp-shaped layer
   #:with-machine #:with-host-dir #:with-machine-fs #:with-guest-file #:with-open-guest-file #:machine-run
   #:cmd-stdin-stream #:cmd-stdout-stream #:cmd-stderr-stream #:retry
   #:octet-stream #:guest-file-stream-file
   ;; Connections to the guest
   #:machine-dial #:machine-wait-for #:machine-publish #:with-guest-connection #:with-published-port
   #:guest-connection #:guest-connection-network #:guest-connection-address #:guest-connection-close-write
   #:guest-connection-set-timeout #:guest-connection-from #:datagram-send #:datagram-receive #:connection-closed
   #:published-port #:published-port-host #:published-port-port #:published-port-network #:published-port-guest
   #:machine-shell #:machine-console-input #:run-console #:with-raw-terminal
   #:published-port-close #:published-port-shutdown
   ;; Locations
   #:default-wasm #:default-cache #:compile-kernel #:load-kernel #:fetch-parts #:part-missing))

(defpackage :cl-linux.kernel
  (:use :cl))
