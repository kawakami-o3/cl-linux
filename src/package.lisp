;;;; パッケージ。cl-linux が公開 API (と翻訳器・ホストの内部)、cl-linux.kernel が翻訳したカーネルの関数と
;;;; その実行時ヘルパー (rt.lisp) の置き場所。

#-sbcl (error "cl-linux runs on SBCL only (it uses SBCL's threads, sb-posix and system area pointers)")

(defpackage :cl-linux
  (:use :cl)
  (:shadow #:import)
  (:export
   ;; マシン
   #:new-machine #:machine-close #:machine-stopped-p #:machine-exec #:machine-command
   #:machine-copy-to #:machine-copy-from #:open-image-file #:image-file
   #:exec-result #:exec-result-stdout #:exec-result-stderr #:exec-result-exit-code #:exec-result-signal
   ;; Cmd
   #:cmd #:cmd-args #:cmd-env #:cmd-dir #:cmd-user #:cmd-terminal #:cmd-stdin #:cmd-stdout #:cmd-stderr
   #:cmd-start #:cmd-wait #:cmd-run #:cmd-output #:cmd-combined-output
   #:cmd-stdin-pipe #:cmd-stdout-pipe #:cmd-stderr-pipe
   #:cmd-signal #:cmd-stop #:cmd-resize #:cmd-string
   #:terminal #:make-terminal
   ;; パイプ
   #:bpipe #:make-bpipe #:bpipe-write #:bpipe-read-some #:bpipe-read-all #:bpipe-close-write #:bpipe-close-read
   ;; シグナル
   #:parse-signal #:signal-name #:signal-string
   ;; 失敗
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
   ;; 置き場所
   #:default-wasm #:default-cache))

(defpackage :cl-linux.kernel
  (:use :cl))
