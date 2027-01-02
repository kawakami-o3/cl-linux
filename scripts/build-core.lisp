;;;; Build a core with the translator, the host and all functions in the cache (fasl) loaded, and the modules
;;;; kwemu's JIT compiled. This removes the
;;;; fasl loading (thousands of files) on every boot.
;;;;   UNKERNEL_WASM=... CL_LINUX_CACHE=... CORE_OUT=kernel.core \
;;;;     sbcl --non-interactive --load scripts/load.lisp --load scripts/build-core.lisp
;;;; Boot: sbcl --core kernel.core --non-interactive --load scripts/boot.lisp
;;;; mmap'ed memory, threads and the clock origin cannot be put in the core, so instantiate sets them up at boot.
(in-package :cl-linux)

(let* ((wasm (default-wasm))
       (cache (default-cache))
       (out (or (sb-ext:posix-getenv "CORE_OUT") "kernel.core"))
       (t0 (get-internal-real-time)))
  (load-module wasm)
  (let ((n (preload cache)))
    (format t "~&preloaded ~d functions from ~a in ~,1fs~%" n cache
            (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))
  ;; And the modules kwemu's JIT compiled (new-machine :jit t), so that a machine of this core finds them at once
  (format t "~&preloaded ~d compiled JIT modules~%" (preload-jit))
  (finish-output)
  ;; The core would keep where this process reads and writes: of a later one, the environment says it
  (push (lambda () (uiop:call-image-restore-hook) (asdf:clear-configuration)) sb-ext:*init-hooks*)
  (module-digest)                       ; remembered, or the first machine of every process would compute it (30 ms)
  (sb-ext:save-lisp-and-die out))
