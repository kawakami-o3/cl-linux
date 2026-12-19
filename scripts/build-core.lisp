;;;; 翻訳器・ホストと、キャッシュにある関数 (fasl) をすべて読み込んだコアを作る。
;;;; 起動のたびの fasl ロード (約 2,400 回) をなくすため。
;;;;   UNKERNEL_WASM=... CL_LINUX_CACHE=... CORE_OUT=kernel.core \
;;;;     sbcl --non-interactive --load scripts/load.lisp --load scripts/build-core.lisp
;;;; 起動: sbcl --core kernel.core --non-interactive --load scripts/boot.lisp
;;;; mmap したメモリ・スレッド・時計の起点はコアに入れられないので、起動時の instantiate で用意する。
(in-package :cl-linux)

(let* ((wasm (default-wasm))
       (cache (default-cache))
       (out (or (sb-ext:posix-getenv "CORE_OUT") "kernel.core"))
       (t0 (get-internal-real-time)))
  (load-module wasm)
  (let ((n (preload cache)))
    (format t "~&preloaded ~d functions from ~a in ~,1fs~%" n cache
            (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))
  (finish-output)
  (sb-ext:save-lisp-and-die out))
