;;;; The command cl-linux: roswell/cl-linux.ros calls main with its arguments.

(defpackage :cl-linux/command
  (:use :cl)
  (:import-from :cl-linux #:linux-error #:lerror #:make-network #:with-machine #:machine-exec #:machine-shell #:run-console
                #:exec-result-stdout #:exec-result-stderr #:exec-result-exit-code #:exec-result-signal
                #:machine-entrypoint #:machine-command #:machine-publish #:machine-kill-image-programs
                #:published-port-host #:published-port-port #:published-port-shutdown
                #:make-mount #:open-host-dir #:host-dir-close #:host-dirs-p #:no-host-dirs #:default-wasm #:default-cache
                #:cmd-stdin #:cmd-stdout #:cmd-stderr #:cmd-start #:cmd-signal #:cmd-args)
  ;; What it uses of cl-linux's own parts
  (:import-from :cl-linux #:write-fd #:fd-terminal-p #:shell-on-terminal #:exit-code-of #:cmd-process #:sp-finished #:session-wait
                #:stop-signal #:guest-end-bytes #:image-file-path #:image-file-size #:+sigkill+ #:*raw-terminal*
                #:built-in-kernel-p #:part-there #:part-loaded-p #:check-own-files #:find-part #:part-what #:part-variable #:*parts* #:missing-parts #:describe-missing #:check-can-fetch #:fetch-missing
                #:container-image-p #:load-kernel #:compile-kernel #:image-file-start #:open-image-file)
  (:export #:main #:run))
