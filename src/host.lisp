;;;; 翻訳したカーネルを動かすホスト。
;;;;
;;;; - 関数は初めて呼ばれたときに翻訳・コンパイルする (遅延ロード)。fasl は
;;;;   キャッシュに残し、次回以降はロードだけで済ませる。
;;;; - メモリは 4GiB + α を mmap で予約し、**mem** に先頭を置く。
;;;; - import は go-linux (internal/kernel) の「デバイスを付けない」ときの振る舞いに合わせる。
;;;; - wasm_switch_to は、カーネルのタスク 1 つにつき SBCL のスレッドを 1 本割り当て、
;;;;   セマフォで CPU を受け渡す (同時に動くのは常に 1 本だけ)。

(in-package :cl-linux)

(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))

(defvar *m* nil "読み込んだ wasm モジュール")
(defvar *names* nil "関数インデックス → 名前")
(defvar *cache* nil "fasl キャッシュのディレクトリ (末尾 /)")
(defvar *ram-bytes* (* 256 1024 1024))
(defvar *trace-compile* t)

;;; ---- 遅延ロード ----

(defvar *table-slots* (make-hash-table) "関数インデックス → それを入れたテーブルの位置")
(defvar *compiled* (make-hash-table) "コンパイル済みの関数インデックス")
(defvar *cp-limit* (let ((s (sb-ext:posix-getenv "CL_LINUX_CP_LIMIT"))) (if s (parse-integer s) 1500))
  "これ以下のバイト数の関数は制約伝播を有効にしてコンパイルする")

(defun func-of (i) (aref (module-funcs *m*) (- i (module-num-imported-funcs *m*))))
(defun fname-of (i) (or (gethash i *names*) (format nil "F~d" i)))

(defun write-source (i path)
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*package* (find-package :cl-linux.kernel)) (*print-readably* nil))
        (format s "(in-package :cl-linux.kernel)~%")
        (prin1 (translate-function *m* (func-of i)) s)
        (terpri s)))))

(defun compile-to-cache (i)
  "関数 i を翻訳して fasl をキャッシュに作る。経過秒を返す。"
  ;; 別プロセスの事前コンパイルと競合しないよう、一時名で作ってから rename する
  (let* ((tag (format nil "~d-~d" (sb-posix:getpid) (random 1000000)))
         (src (format nil "~aF~d.~a.lisp" *cache* i tag))
         (tmp (format nil "~aF~d.~a.fasl" *cache* i tag))
         (fasl (format nil "~aF~d.fasl" *cache* i))
         (f (func-of i))
         (size (- (func-body-end f) (func-body-start f)))
         (t0 (get-internal-real-time)))
    (write-source i src)
    (let ((sb-c::*constraint-propagate* (<= size *cp-limit*))
          (*error-output* (make-broadcast-stream))
          (*standard-output* (make-broadcast-stream)))
      (handler-bind ((warning #'muffle-warning))
        (compile-file src :output-file tmp)))
    (delete-file src)
    (sb-posix:rename tmp fasl)
    (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))

(defun ensure-compiled (i)
  (unless (gethash i *compiled*)
    (let ((fasl (format nil "~aF~d.fasl" *cache* i)))
      (unless (probe-file fasl)
        (let* ((f (func-of i))
               (size (- (func-body-end f) (func-body-start f))))
          (when (and *trace-compile* (> size 4000))
            (format *error-output* "~&[compile ~a (~d bytes)...]~%" (fname-of i) size)
            (finish-output *error-output*))
          (let ((sec (compile-to-cache i)))
            (when (and *trace-compile* (> sec 1))
              (format *error-output* "~&[compiled ~a in ~,1fs]~%" (fname-of i) sec)))))
      (handler-bind ((warning #'muffle-warning)) (load fasl))
      (let ((fn (fdefinition (func-name i))))
        (dolist (slot (gethash i *table-slots*))
          (setf (svref cl-linux.kernel::**table** slot) fn)))
      (setf (gethash i *compiled*) t)))
  (fdefinition (func-name i)))

(defun make-stub (i)
  (lambda (&rest args)
    (apply (ensure-compiled i) args)))

(defun install-stubs ()
  (loop for f across (module-funcs *m*)
        for i = (func-index f)
        do (setf (fdefinition (func-name i)) (make-stub i))))

;;; ---- インスタンス化 ----

(defun eval-const (expr)
  (destructuring-bind ((op val)) expr
    (ecase op ((:i32.const :i64.const) val))))

(defun custom-bytes (name)
  (let ((c (find name (module-customs *m*) :key #'first :test #'string=)))
    (when c (subseq (module-bytes *m*) (second c) (third c)))))

(defvar *mem-reserve* (+ (expt 2 32) (expt 2 24)))

(defvar *mem-mapped* nil "init-memory が mmap したゲストのメモリ (次の起動で手放す)")

(defun init-memory ()
  (when *mem-mapped*
    (sb-posix:munmap *mem-mapped* *mem-reserve*)
    (setf *mem-mapped* nil))
  (let ((sap (sb-posix:mmap nil *mem-reserve*
                            (logior sb-posix:prot-read sb-posix:prot-write)
                            (logior sb-posix:map-private sb-posix:map-anon)
                            -1 0)))
    (setf cl-linux.kernel::**mem** sap *mem-mapped* sap)
    ;; カーネルは memory.size で RAM の大きさを知る。起動前に設定した大きさまで伸ばしておく
    ;; (go-linux と同じ)。
    (setf cl-linux.kernel::**mem-pages** (floor *ram-bytes* 65536))
    (setf cl-linux.kernel::**max-pages** cl-linux.kernel::**mem-pages**)
    ;; データセグメント
    (let ((bytes (module-bytes *m*)))
      (dolist (d (module-datas *m*))
        (when (eq (data-mode d) :active)
          (copy-in (eval-const (data-offset d)) bytes :start (data-start d) :end (data-end d)))))))

(defun init-globals ()
  (loop for g in (module-globals *m*) for i from 0
        do (setf (aref cl-linux.kernel::**globals** i) (eval-const (global-init g)))))

(defun trap-slot (&rest args) (declare (ignore args)) (cl-linux.kernel::trap "call_indirect to an empty table slot"))

(defun init-table ()
  (let* ((n (limits-min (second (first (module-tables *m*)))))
         (tab (make-array n :initial-element #'trap-slot)))
    (dolist (e (module-elems *m*))
      (when (eq (elem-mode e) :active)
        (loop for fi in (elem-funcs e)
              for slot from (eval-const (elem-offset e))
              do (push slot (gethash fi *table-slots*))
                 (setf (svref tab slot) (fdefinition (func-name fi))))))
    (setf cl-linux.kernel::**table** tab)))

;;; ---- メモリの読み書き (ホスト側) ----

(declaim (inline m8 m32 m64 (setf m8) (setf m32) (setf m64)))
(defun m8 (a) (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun m32 (a) (sb-sys:sap-ref-32 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun m64 (a) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** (ldb (byte 32 0) a)))
(defun (setf m8) (v a) (setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) v))
(defun (setf m32) (v a) (setf (sb-sys:sap-ref-32 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) (ldb (byte 32 0) v)))
(defun (setf m64) (v a) (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** (ldb (byte 32 0) a)) (ldb (byte 64 0) v)))

(defun copy-out (addr n)
  "ゲストのメモリ addr (切り詰めない) から n バイトを新しいベクタに写す。範囲は呼ぶ側が確かめる。"
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (when (plusp n)
      (sb-sys:with-pinned-objects (v)
        (cl-linux.kernel::%memmove (sb-sys:vector-sap v) (sb-sys:sap+ cl-linux.kernel::**mem** addr) n)))
    v))
(defun copy-in (addr bytes &key (start 0) (end (length bytes)))
  "bytes (単純な octet ベクタ) の start..end をゲストのメモリ addr (切り詰めない) に写す。"
  (let ((n (- end start)))
    (when (plusp n)
      (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
          (sb-sys:with-pinned-objects (bytes)
            (cl-linux.kernel::%memmove (sb-sys:sap+ cl-linux.kernel::**mem** addr) (sb-sys:sap+ (sb-sys:vector-sap bytes) start) n))
          (loop for k from start below end for p from addr do (setf (sb-sys:sap-ref-8 cl-linux.kernel::**mem** p) (aref bytes k)))))))
(defun mem-bytes (a n) (copy-out (ldb (byte 32 0) a) n))
(defun mem-put (a bytes &key (start 0) (end (length bytes)))
  (copy-in (ldb (byte 32 0) a) bytes :start start :end end))
(defun mem-string (a n) (map 'string #'code-char (mem-bytes a n)))

;;; ---- カーネルの終わり ----

(defvar *done* (sb-thread:make-semaphore))
(defvar *result* nil)
(defvar *panic-text* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
(defconstant +panic-text-max+ 4096 "標準エラー (パニックの文) は末尾のこれだけを持つ (go-linux と同じ)")
(defun keep-panic-text (bytes)
  (loop for b across bytes do (vector-push-extend b *panic-text*))
  (let ((over (- (fill-pointer *panic-text*) +panic-text-max+)))
    (when (> over +panic-text-max+)
      (replace *panic-text* *panic-text* :start2 over)
      (setf (fill-pointer *panic-text*) +panic-text-max+))))
(defun panic-text ()
  (let* ((n (fill-pointer *panic-text*)) (start (max 0 (- n +panic-text-max+))))
    (sb-ext:octets-to-string (coerce (subseq *panic-text* start n) '(vector (unsigned-byte 8)))
                             :external-format '(:utf-8 :replacement #\?))))
(defvar *cmdline-extra* "" "カーネルのコマンドラインに足すもの (go-linux の RandomizeAddresses の kw.aslr=1 など)")
(defvar *console* *standard-output*)
(defvar *stop-marker* nil "コンソール出力にこの文字列が出たらカーネルを止める (計測用)")

(defvar *wake*) ; アイドルの待ちを起こすセマフォ (WASI の節で作る)
(defvar *vsock* nil "vsock のホスト側 (vsock.lisp)。instantiate で作る")

(defvar *stop-hooks* nil "カーネルが止まったときに呼ぶ関数 (セッションの出力を閉じる、など)")
(defvar *idle-lock*) (defvar *idle*) (defvar *parked*) ; タスク切り替えの節で作る

(defun finish-kernel (result)
  (unless *result*
    (setf *result* result)
    ;; go-linux の closeDevices と同じ: vsock の接続をすべて終え、待っているホスト側のスレッドを起こす
    (when *vsock* (vsock-host-close *vsock*))
    (dolist (f *stop-hooks*) (funcall f))
    (retire-tasks)
    (sb-thread:signal-semaphore *wake*)
    (sb-thread:signal-semaphore *done*)))

;;; ---- 割り込み (go-linux の internal/kernel/irq.go と同じ) ----
;;; 割り込み線はカーネルの wasm_host_irqs という 32 ビットの語のビット。ゲストのメモリはカーネルを
;;; 動かしているスレッドだけが書くので、ほかのスレッドは保留の語に OR するだけにし、カーネルが語を見る
;;; 直前に呼ぶ import (時計、アイドルの待ち、yield) の中で語に書く。
(defconstant +irq-vsock+ 6)
(defvar *pending-irqs* 0)
(defvar *irq-lock* (sb-thread:make-mutex :name "irqs"))
(defvar *irq-word* 0 "wasm_host_irqs の語のアドレス")

(defun raise-irq (line)
  "割り込みを上げ、アイドルの待ちを終える。どのスレッドから呼んでもよい。"
  (let ((was (sb-thread:with-mutex (*irq-lock*)
               (prog1 *pending-irqs* (setf *pending-irqs* (logior *pending-irqs* (ash 1 line)))))))
    ;; 保留が空だったときだけ起こす (go-linux の wake は1つしかためない)
    (when (zerop was) (sb-thread:signal-semaphore *wake*))))

(declaim (inline deliver-irqs))
(defun deliver-irqs ()
  "保留の割り込みをカーネルの語に書く。カーネルを動かしているスレッドだけが呼ぶ。"
  (unless (zerop *pending-irqs*)
    (let ((bits (sb-thread:with-mutex (*irq-lock*) (prog1 *pending-irqs* (setf *pending-irqs* 0)))))
      (setf (m32 *irq-word*) (logior (m32 *irq-word*) bits)))))

;;; スレッドを捨てるときに投げる
(define-condition stack-dropped (error) ())

;;; ---- WASI ----

(defconstant +esuccess+ 0)
(defconstant +eagain+ 6)
(defconstant +ebadf+ 8)
(defconstant +einval+ 28)
(defconstant +enoent+ 44)
(defconstant +enotdir+ 54)
(defconstant +erofs+ 69)

(defvar *start-time* (get-internal-real-time))
(defun monotonic-ns ()
  (* (- (get-internal-real-time) *start-time*)
     (floor 1000000000 internal-time-units-per-second)))
(defun realtime-ns ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ (* sec 1000000000) (* usec 1000))))
(defun clock-ns (id) (if (= id 0) (realtime-ns) (monotonic-ns)))

(defvar *args* nil)
(defvar *initrd* nil)
(defvar *files* (make-hash-table))

(defun check-alive () (when *result* (error 'stack-dropped)))

;;; コンソール入力。ホスト側から queue-input で積む。idle の待ちは *wake* で起こす。
(defvar *input* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
(defvar *input-lock* (sb-thread:make-mutex))
(defvar *wake* (sb-thread:make-semaphore))
(defun queue-input (octets)
  (sb-thread:with-mutex (*input-lock*)
    (loop for b across octets do (vector-push-extend b *input*)))
  (sb-thread:signal-semaphore *wake*))
(defun input-queued () (sb-thread:with-mutex (*input-lock*) (length *input*)))
(defun read-input (n)
  (sb-thread:with-mutex (*input-lock*)
    (let* ((k (min n (length *input*)))
           (out (subseq *input* 0 k)))
      (replace *input* *input* :start2 k)
      (setf (fill-pointer *input*) (- (length *input*) k))
      out)))

;;; 観測用の数え上げ
(defvar *counts* (make-hash-table :test 'equal))
(defvar *slept* 0d0)

(defun wasi-args-sizes-get (argc size)
  (setf (m32 argc) (length *args*)
        (m32 size) (reduce #'+ *args* :key #'length))
  +esuccess+)

(defun wasi-args-get (argv buf)
  (let ((p (ldb (byte 32 0) buf)))
    (loop for a in *args* for i from 0
          do (setf (m32 (+ argv (* 4 i))) p)
             (mem-put p a)
             (incf p (length a))))
  +esuccess+)

(defun wasi-clock-time-get (id precision out)
  (declare (ignore precision))
  (check-alive)
  (if (> (ldb (byte 32 0) id) 3)
      +einval+
      (progn (setf (m64 out) (clock-ns id))
             ;; カーネルは単調時計を読んだ直後に割り込みの語を見る
             (unless (zerop id) (deliver-irqs))
             +esuccess+)))

(defun wasi-random-get (buf n)
  (dotimes (k (ldb (byte 32 0) n)) (setf (m8 (+ buf k)) (random 256)))
  +esuccess+)

(defun iovecs (iovs n)
  (loop for i below n
        for b = (+ (ldb (byte 32 0) iovs) (* 8 i))
        collect (cons (m32 b) (m32 (+ b 4)))))

(defun wasi-fd-write (fd iovs n nwritten)
  (if (not (member fd '(1 2)))
      +ebadf+
      (let ((total 0))
        (loop for (p . len) in (iovecs iovs n)
              do (let ((bytes (mem-bytes p len)))
                   (if (= fd 1)
                       (write-string (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\?)) *console*)
                       (keep-panic-text bytes))
                   (incf total len)))
        (when (= fd 1) (finish-output *console*))
        (when (and *stop-marker* (= fd 1))
          (loop for (p . len) in (iovecs iovs n)
                when (search *stop-marker* (mem-string p len))
                  do (finish-kernel (list :marker *stop-marker*))))
        (setf (m32 nwritten) total)
        +esuccess+)))

(defun wasi-fd-read (fd iovs n nread)
  (let ((total 0))
    (cond ((= fd 0)
           (loop for (p . len) in (iovecs iovs n)
                 do (let ((got (read-input len)))
                      (mem-put p got)
                      (incf total (length got))
                      (when (< (length got) len) (return))))
           (when (and (zerop total) (plusp n)) (return-from wasi-fd-read +eagain+)))
          (t
           (let ((f (gethash fd *files*)))
             (unless f (return-from wasi-fd-read +ebadf+))
             (loop for (p . len) in (iovecs iovs n)
                   do (let* ((data (car f)) (pos (cdr f))
                             (got (min len (- (length data) pos))))
                        (mem-put p data :start pos :end (+ pos got))
                        (incf (cdr f) got)
                        (incf total got)
                        (when (< got len) (return)))))))
    (setf (m32 nread) total)
    +esuccess+))

(defun wasi-fd-close (fd)
  (if (remhash fd *files*) +esuccess+ +ebadf+))

(defun wasi-fd-filestat-get (fd buf)
  (multiple-value-bind (ftype size)
      (case fd
        ((0 1 2) (values 2 0))
        (3 (values 3 0))
        (t (let ((f (gethash fd *files*)))
             (unless f (return-from wasi-fd-filestat-get +ebadf+))
             (values 4 (length (car f))))))
    (dotimes (k 64) (setf (m8 (+ buf k)) 0))
    (setf (m8 (+ buf 16)) ftype
          (m64 (+ buf 24)) 1
          (m64 (+ buf 32)) size)
    +esuccess+))

(defun wasi-fd-prestat-get (fd buf)
  (if (/= fd 3)
      +ebadf+
      (progn (setf (m32 buf) 0 (m32 (+ buf 4)) 1) +esuccess+)))

(defun wasi-path-open (dirfd dirflags path path-len oflags rights-base rights-inh fdflags opened)
  (declare (ignore dirflags rights-base rights-inh fdflags))
  (cond ((/= dirfd 3)
         (if (or (<= 0 dirfd 2) (gethash dirfd *files*)) +enotdir+ +ebadf+))
        ((logtest oflags (logior 1 8)) +erofs+)
        (t
         (let ((name (string-left-trim "/" (mem-string path path-len))))
           (when (and (>= (length name) 2) (string= "./" name :end2 2))
             (setf name (subseq name 2)))
           (cond ((string/= name "initrd") +enoent+)
                 ((logtest oflags 2) +enotdir+)
                 (t (let ((fd (loop for fd from 4 unless (gethash fd *files*) return fd)))
                      (setf (gethash fd *files*) (cons *initrd* 0))
                      (setf (m32 opened) fd)
                      +esuccess+)))))))

(defun wasi-poll-oneoff (in out nsubs nevents)
  (check-alive)
  (when (zerop nsubs) (return-from wasi-poll-oneoff +einval+))
  (let ((subs (loop for i below nsubs
                    for b = (+ (ldb (byte 32 0) in) (* 48 i))
                    collect (let ((ud (m64 b)) (tag (m8 (+ b 8))))
                              (if (= tag 0)
                                  (let* ((clock (m32 (+ b 16)))
                                         (timeout (m64 (+ b 24)))
                                         (abs (logtest (m8 (+ b 40)) 1)))
                                    (list ud tag (if abs timeout (+ (clock-ns clock) timeout)) clock))
                                  (list ud tag nil (m32 (+ b 16))))))))
    (flet ((ready ()
             (loop for (ud tag deadline x) in subs
                   when (cond ((= tag 0) (>= (clock-ns x) deadline))
                              ((and (= tag 1) (= x 0)) (plusp (input-queued)))
                              (t t))
                     collect (list ud tag (if (or (= tag 0) (member x '(0 1 2)) (gethash x *files*)) 0 +ebadf+)))))
      (let ((evs (ready)))
        (unless evs
          (let ((waits (loop for (nil tag deadline clock) in subs
                             when (= tag 0) collect (- deadline (clock-ns clock)))))
            (let ((sec (if waits (max 0d0 (/ (reduce #'min waits) 1d9)) 1d0))
                  (t0 (get-internal-real-time)))
              (when (plusp sec)
                (sb-thread:wait-on-semaphore *wake* :timeout sec)
                ;; 起こされた分はまとめて1回 (たまった数で次の待ちがすぐ終わらないように)
                (loop while (sb-thread:try-semaphore *wake*)))
              (incf *slept* (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second 1d0)))))
          (check-alive)
          (setf evs (ready)))
        (deliver-irqs)
        (loop for (ud tag errno) in evs for i from 0
              for b = (+ (ldb (byte 32 0) out) (* 32 i))
              do (dotimes (k 32) (setf (m8 (+ b k)) 0))
                 (setf (m64 b) ud (m8 (+ b 8)) errno (m8 (+ b 10)) tag))
        (setf (m32 nevents) (length evs))
        +esuccess+))))

(defun wasi-sched-yield () (check-alive) (deliver-irqs) +esuccess+)

(defun wasi-proc-exit (code)
  (finish-kernel (if (= code 253)
                     (list :panic code (panic-text))
                     (list :halt code)))
  (error 'stack-dropped))

;;; ---- タスク切り替え ----
;;; カーネルのタスク (task_struct のアドレス) ごとにスレッドを 1 本。

(defstruct task id thread (sem (sb-thread:make-semaphore)) (dropped nil))

(defvar *parked* (make-hash-table :synchronized t) "切り替えを待っているタスク")
(defvar *from* 0 "直前に CPU を手放したタスク")
(defvar *self* nil "このスレッドが受け持つタスク (スレッドごとに束縛)")
(defvar *switches* 0)
(defvar *running* nil "いま CPU を持っているタスク")
(defvar *handoff-at* 0 "直前に相手を起こした時刻 (internal-real-time)")
(defvar *handoff-total* 0 "相手を起こしてから相手が動き出すまでの時間の合計 (internal-real-time 単位)")

(defun report-error (e)
  (format *error-output* "~&~%*** kernel thread error: ~a~%" e)
  (let ((n 0))
    (sb-debug:map-backtrace
     (lambda (frame)
       (let* ((name (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))
              (s (and (symbolp name) (symbol-name name))))
         (when (and s (> (length s) 1) (char= (char s 0) #\F) (every #'digit-char-p (subseq s 1)))
           (setf name (format nil "~a (~a)" s (fname-of (parse-integer s :start 1)))))
         (when (< (incf n) 60)
           (format *error-output* "  ~d: ~a~%" n name))))))
  (format *error-output* "panic text so far: ~a~%"
          (sb-ext:octets-to-string (coerce *panic-text* '(vector (unsigned-byte 8)))
                                   :external-format '(:utf-8 :replacement #\?)))
  (finish-output *error-output*))

;;; タスクのスレッドは使い回す。fork のたびに新しいスレッドを作ると、制御スタック (256MB) の
;;; 確保に1本 1.3〜1.6ms かかり、spawn の時間の半分以上を占めた (bench.md)。
;;; 終わったタスクのスレッドは巻き戻したあと待機列に戻り、次のタスクを受け持つ。

(defstruct worker thread (sem (sb-thread:make-semaphore)) job)

(defvar *idle* nil "次の仕事を待っているワーカー")
(defvar *idle-lock* (sb-thread:make-mutex :name "idle workers"))
(defvar *threads-created* 0)

(defun run-task (task fn)
  (let ((*self* task))
    (setf *running* task)
    (handler-case
        (handler-bind ((error (lambda (e)
                                (unless (typep e 'stack-dropped)
                                  (report-error e)
                                  (finish-kernel (list :error (princ-to-string e)))))))
          (funcall fn))
      (stack-dropped () nil)
      (error () nil))))

(defvar *busy-workers* 0 "タスクを受け持っているスレッドの数 (止めたあと、次の起動の前に 0 を待つ)")

(defun worker-loop (w)
  ;; タスクが終わっても (カーネルが止まって巻き戻されても) スレッドは待機列に戻り、次のマシンでも使い回す
  (loop
    (destructuring-bind (task . fn) (worker-job w)
      (setf (worker-job w) nil)
      (unwind-protect (run-task task fn)
        (sb-thread:with-mutex (*idle-lock*) (decf *busy-workers*))))
    (sb-thread:with-mutex (*idle-lock*) (push w *idle*))
    (sb-thread:wait-on-semaphore (worker-sem w))))

(defun retire-tasks ()
  "カーネルが止まったとき: 切り替えを待っているタスクを、終わりの印を付けて起こす。巻き戻ったスレッドは待機列に戻る。
   印は *result* と違い次の起動で消えないので、古いタスクが新しいメモリの上で動き出すことはない。"
  (let ((parked (let (l) (maphash (lambda (k v) (declare (ignore k)) (push v l)) *parked*) l)))
    (clrhash *parked*)
    (dolist (task parked) (setf (task-dropped task) t) (sb-thread:signal-semaphore (task-sem task)))))

(defun spawn-task (task fn)
  (let ((w (sb-thread:with-mutex (*idle-lock*) (incf *busy-workers*) (pop *idle*))))
    (cond (w
           (setf (worker-job w) (cons task fn)
                 (task-thread task) (worker-thread w))
           (sb-thread:signal-semaphore (worker-sem w)))
          (t
           (let ((w (make-worker :job (cons task fn))))
             (incf *threads-created*)
             (setf (worker-thread w) (sb-thread:make-thread (lambda () (worker-loop w)) :name "kernel task")
                   (task-thread task) (worker-thread w)))))))

(defun host-switch-to (prev next is-new prev-dead)
  (check-alive)
  (incf *switches*)
  (let ((self *self*))
    (setf (task-id self) prev)
    (unless (/= prev-dead 0)
      (setf (gethash prev *parked*) self))
    (setf *from* prev)
    (setf *handoff-at* (get-internal-real-time))
    (if (/= is-new 0)
        (let ((old (gethash next *parked*)))
          (when old
            (remhash next *parked*)
            (setf (task-dropped old) t)
            (sb-thread:signal-semaphore (task-sem old)))
          (let ((nt (make-task :id next)))
            (spawn-task nt (lambda ()
                             (funcall (fdefinition (func-name 147)) prev next)
                             (error "task returned from ret_from_fork")))))
        (let ((nt (gethash next *parked*)))
          (unless nt
            (error "switch to unknown task ~x" next))
          (remhash next *parked*)
          (sb-thread:signal-semaphore (task-sem nt))))
    (when (/= prev-dead 0)
      (error 'stack-dropped))
    (sb-thread:wait-on-semaphore (task-sem self))
    (incf *handoff-total* (- (get-internal-real-time) *handoff-at*))
    (when (or (task-dropped self) *result*)
      (error 'stack-dropped))
    (setf *running* self)
    *from*))

;;; ---- import の表 ----

;;; ---- ブロックデバイス (go-linux の internal/kernel/block.go と同じ取り決め) ----
;;; ディスクはホストのファイル。要求はその場で終わらせる (submit が返る時点で完了。reap は常に 0)。
;;; 読み書きはファイルとゲストのメモリの間で pread/pwrite が直接行う。

(defconstant +enodev+ -19)
(defconstant +max-disks+ 16 "カーネルが扱うディスクの数 (/dev/wda〜/dev/wdp)")

(defstruct disk path fd size writable)
(defvar *disks* (vector) "ゲストの /dev/wda, /dev/wdb, ... の順")

(defconstant +blk-sector+ 512)
(defconstant +eio+ -5)
(defconstant +eintr-errno+ 4)
(defconstant +erofs-errno+ -30)
(defconstant +eopnotsupp+ -95)

(defun open-disk (path &key writable)
  (let* ((fd (sb-posix:open path (if writable sb-posix:o-rdwr sb-posix:o-rdonly)))
         (size (sb-posix:stat-size (sb-posix:fstat fd))))
    (unless (and (plusp size) (zerop (mod size +blk-sector+)))
      (sb-posix:close fd)
      (error "disk ~a: size ~d is not a positive multiple of 512" path size))
    (make-disk :path path :fd fd :size size :writable writable)))

(defun parse-disk-spec (spec)
  "BOOT_DISKS の形 (パス[:rw] のカンマ区切り) を ((パス . 書き込み可か) ...) にする。空の項目や 17 枚以上はエラー。"
  (let ((items (loop with start = 0 for p = (position #\, spec :start start)
                     collect (subseq spec start p)
                     while p do (setf start (1+ p)))))
    (when (> (length items) +max-disks+)
      (error "~d disks: the kernel takes at most ~d" (length items) +max-disks+))
    (loop for item in items
          for rw = (and (>= (length item) 3) (string= ":rw" item :start2 (- (length item) 3)))
          for path = (if rw (subseq item 0 (- (length item) 3)) item)
          do (when (zerop (length path)) (error "an empty disk entry in ~s" spec))
          collect (cons path rw))))

(defun close-disks ()
  (loop for d across *disks* do (ignore-errors (sb-posix:close (disk-fd d))))
  (setf *disks* (vector)))

(defun attach-disks (spec)
  "spec のディスクを開いて *disks* にする。前のディスクは閉じる。1つでも開けなければ、開いた分を閉じてエラー。"
  (close-disks)
  (let ((opened nil))
    (handler-case
        (dolist (e (parse-disk-spec spec))
          (push (open-disk (car e) :writable (cdr e)) opened))
      (error (c)
        (dolist (d opened) (ignore-errors (sb-posix:close (disk-fd d))))
        (error "BOOT_DISKS: ~a" c)))
    (setf opened (nreverse opened))
    ;; 同じファイルを2度付けると、ゲストでは別々のページキャッシュを持つ2台になり、片方の内容が古くなる (go-linux も同じ)
    (loop for (a . rest) on opened
          do (dolist (b rest)
               (let ((sa (sb-posix:fstat (disk-fd a))) (sb (sb-posix:fstat (disk-fd b))))
                 (when (and (= (sb-posix:stat-dev sa) (sb-posix:stat-dev sb)) (= (sb-posix:stat-ino sa) (sb-posix:stat-ino sb)))
                   (warn "BOOT_DISKS: ~a and ~a are the same file" (disk-path a) (disk-path b))))))
    (setf *disks* (coerce opened 'vector))))

(defun guest-range-p (addr n)
  (and (<= 0 addr) (<= 0 n) (<= (+ addr n) (* cl-linux.kernel::**mem-pages** 65536))))

;;; ブロックの要求はアドレスを u64 で渡す。m32/m64 (32ビットに切り詰める) は使わず、guest-range-p で
;;; 確かめたアドレスをそのまま使う (メモリが 4GiB 以上でも別の場所を読み書きしないように)。
(defun g32 (a) (sb-sys:sap-ref-32 cl-linux.kernel::**mem** a))
(defun g64 (a) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** a))
(defun (setf g32) (v a) (setf (sb-sys:sap-ref-32 cl-linux.kernel::**mem** a) v))
(defun (setf g64) (v a) (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** a) v))

(defconstant +max-rw+ (ash 1 30) "1回の pread/pwrite の上限 (macOS は INT_MAX を超える長さを EINVAL にする。Go も 1GiB ずつ)")

(defun file-io (write fd addr n off)
  "ゲストのメモリ addr から n バイトを、ファイルの off との間で読み書きする。成功なら t。"
  (loop while (> n 0)
        do (let* ((p (sb-sys:sap+ cl-linux.kernel::**mem** addr))
                  (k (min n +max-rw+))
                  (errno 0)
                  (r (sb-sys:without-interrupts
                       (prog1 (if write
                         (sb-alien:alien-funcall
                          (sb-alien:extern-alien "pwrite" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer
                                                                    sb-alien:unsigned-long sb-alien:long))
                          fd p k off)
                         (sb-alien:alien-funcall
                          (sb-alien:extern-alien "pread" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer
                                                                   sb-alien:unsigned-long sb-alien:long))
                          fd p k off))
                         ;; errno は呼び出しの直後に、割り込みを止めたまま読む
                         (setf errno (sb-alien:get-errno))))))
             (cond ((and (< r 0) (= errno +eintr-errno+)) (setf r 0)) ; 割り込まれたらやり直す
                   ((<= r 0) (return-from file-io nil)))
             (incf addr r) (incf off r) (decf n r)))
  t)

(defun block-info (dev info)
  (cond ((or (< dev 0) (>= dev (length *disks*))) +enodev+)
        ((not (guest-range-p info 16)) +eio+)
        (t (let ((d (aref *disks* dev)))
             ;; flags は読み取り専用 (1) だけ。discard などを名乗ると、カーネルが op 3, 4 を送ってくる
             (setf (g64 info) (disk-size d)
                   (g32 (+ info 8)) (if (disk-writable d) 0 1)
                   (g32 (+ info 12)) +blk-sector+)
             0))))

(defun block-submit (req)
  ;; struct kwblk_req: dev u32, op u32, sector u64, bytes u64, nr_segs u32, status s32, {addr u64, len u64}...
  (unless (guest-range-p req 32) (return-from block-submit +eio+))
  (let ((dev (g32 req)) (op (g32 (+ req 4))) (sector (g64 (+ req 8)))
        (len (g64 (+ req 16))) (segs (g32 (+ req 24))))
    (when (>= dev (length *disks*)) (return-from block-submit +enodev+))
    (let ((d (aref *disks* dev)))
      (case op
        (2 0)                                ; flush: 書き込みは直接ファイルへ行くので何もしない
        ((0 1)
         (let ((size (disk-size d)))
           (cond ((and (= op 1) (not (disk-writable d))) +erofs-errno+)
                 ((or (> sector (floor size +blk-sector+)) (> len (- size (* sector +blk-sector+)))) +eio+)
                 ((not (guest-range-p (+ req 32) (* segs 16))) +eio+)
                 (t (let ((off (* sector +blk-sector+)))
                      (dotimes (i segs 0)
                        (let* ((sg (+ req 32 (* i 16))) (addr (g64 sg)) (n (g64 (+ sg 8))))
                          (unless (and (guest-range-p addr n) (file-io (= op 1) (disk-fd d) addr n off))
                            (return +eio+))
                          (incf off n))))))))
        (t +eopnotsupp+)))))


;;; ---- vsock の装置 ----
(defvar *to-guest* nil "カーネルがまだ取っていないゲスト宛てのパケット (古い順)")
(defvar *to-guest-tail* nil)
(defvar *to-guest-lock* (sb-thread:make-mutex :name "vsock to guest"))

(defun vsock-deliver (pkt)
  "ゲスト宛てのパケットを列に入れ、割り込みを上げる。どのスレッドから呼んでもよい。"
  (let ((cell (list pkt)))
    (sb-thread:with-mutex (*to-guest-lock*)
      (if *to-guest* (setf (cdr *to-guest-tail*) cell) (setf *to-guest* cell))
      (setf *to-guest-tail* cell)))
  (raise-irq +irq-vsock+))

(defun vsock-dev-send (hdr data len)
  (let ((len (u32 len)))
    (if (and (guest-range-p hdr +vsock-header-size+) (guest-range-p data len))
        (let ((pkt (make-array (+ +vsock-header-size+ len) :element-type '(unsigned-byte 8))))
          (sb-sys:with-pinned-objects (pkt)
            (cl-linux.kernel::%memmove (sb-sys:vector-sap pkt) (sb-sys:sap+ cl-linux.kernel::**mem** hdr) +vsock-header-size+)
            (when (plusp len)
              (cl-linux.kernel::%memmove (sb-sys:sap+ (sb-sys:vector-sap pkt) +vsock-header-size+) (sb-sys:sap+ cl-linux.kernel::**mem** data) len)))
          (vsock-handle-packet *vsock* pkt)
          0)
        +eio+)))

(defun vsock-dev-rx-len ()
  (sb-thread:with-mutex (*to-guest-lock*) (if *to-guest* (length (car *to-guest*)) 0)))

(defun vsock-dev-recv (buf max)
  (let ((pkt (sb-thread:with-mutex (*to-guest-lock*) (pop *to-guest*))))
    (if (null pkt)
        0
        (let ((n (min (length pkt) (u32 max))))
          (if (guest-range-p buf n)
              (progn (copy-in buf pkt :end n) (length pkt))
              +eio+)))))

(defun export-index (name kind)
  (let ((e (find name (module-exports *m*) :key #'first :test #'string=)))
    (unless (and e (eq (second e) kind)) (error "the module exports no ~(~a~) ~a" kind name))
    (third e)))

(defun init-devices ()
  (setf *pending-irqs* 0
        *to-guest* nil *to-guest-tail* nil
        *vsock* (make-vsock-host #'vsock-deliver)
        ;; 輸入したグローバルは無い (無ければ export の番号がそのまま globals の位置)
        *irq-word* (progn (assert (notany (lambda (im) (eq (import-kind im) :global)) (module-imports *m*)))
                          (ldb (byte 32 0) (aref cl-linux.kernel::**globals** (export-index "wasm_host_irqs" :global))))))

(defun host-functions ()
  "import 名 → 関数"
  (let ((h (make-hash-table :test 'equal)))
    (macrolet ((def (name args &body body)
                 `(setf (gethash ,name h)
                        (let ((cell (or (gethash ,name *counts*) (setf (gethash ,name *counts*) (list 0)))))
                          (lambda ,args
                            (declare (ignorable ,@args))
                            (incf (car cell))
                            ,@(remove-if (lambda (f) (and (consp f) (eq (car f) 'declare))) body))))))
      (def "wasm_switch_to" (prev next is-new prev-dead) (host-switch-to prev next is-new prev-dead))
      (def "wasm_snapshot_point" (r b fm fb) (declare (ignore r b fm fb)) -16)
      (def "wasm_dump_stacktrace" (buf max) (when (> max 0) (setf (m8 buf) 0)) (values))
      (def "random_get" (buf n) (wasi-random-get buf n))
      (def "clock_time_get" (id p out) (wasi-clock-time-get id p out))
      (def "proc_exit" (code) (wasi-proc-exit code))
      (def "fd_write" (fd iovs n nw) (wasi-fd-write fd iovs n nw))
      (def "fd_read" (fd iovs n nr) (wasi-fd-read fd iovs n nr))
      (def "poll_oneoff" (in out ns ne) (wasi-poll-oneoff in out ns ne))
      (def "sched_yield" () (wasi-sched-yield))
      (def "args_sizes_get" (a b) (wasi-args-sizes-get a b))
      (def "args_get" (a b) (wasi-args-get a b))
      (def "fd_prestat_get" (fd buf) (wasi-fd-prestat-get fd buf))
      (def "path_open" (a b c d e f g h i) (wasi-path-open a b c d e f g h i))
      (def "fd_close" (fd) (wasi-fd-close fd))
      (def "fd_filestat_get" (fd buf) (wasi-fd-filestat-get fd buf))
      (def "wasm_driver_console_size" () 0)
      (def "kw_host_jit_caps" () 0)
      (def "kw_host_jit_free" (slot) (declare (ignore slot)) (values))
      ;; デバイスを付けない: probe は ENODEV / -1 を返す (go-linux と同じ)
      (def "wasm_driver_fb_init" () +enodev+)
      (def "wasm_driver_virtio_init" (x) (declare (ignore x)) +enodev+)
      (def "wasm_driver_serial_init" () +enodev+)
      (def "wasm_driver_shm_init" (x) (declare (ignore x)) +enodev+)
      (def "wasm_driver_usb_init" () +enodev+)
      (def "wasm_driver_input_init" () +enodev+)
      (def "wasm_driver_camera_init" () +enodev+)
      (def "wasm_driver_bt_init" () +enodev+)
      (def "wasm_driver_sound_init" () +enodev+)
      (def "wasm_driver_net_init" (mac) (declare (ignore mac)) -1)
      (def "wasm_driver_block_info" (dev info) (block-info dev info))
      (def "wasm_driver_block_submit" (req) (block-submit req))
      (def "wasm_driver_block_reap" () 0)
      ;; vsock (go-linux の internal/kernel/vsockdev.go と同じ)
      (def "wasm_driver_vsock_init" (cid maxp) (vsock-guest-ready *vsock* (u32 cid) (u32 maxp)) 0)
      (def "wasm_driver_vsock_send" (hdr data len) (vsock-dev-send hdr data len))
      (def "wasm_driver_vsock_rx_len" () (vsock-dev-rx-len))
      (def "wasm_driver_vsock_recv" (buf max) (vsock-dev-recv buf max))
      ;; スナップショットから戻るときに残す接続は無い
      (def "wasm_driver_vsock_keep" (a b) (declare (ignore a b)) 0))
    h))

(defun init-imports ()
  (let ((h (host-functions)) (i 0))
    (dolist (im (module-imports *m*))
      (when (eq (import-kind im) :func)
        (setf (svref cl-linux.kernel::**imports** i)
              (or (gethash (import-name im) h)
                  (let ((name (import-name im)))
                    (lambda (&rest args)
                      (error "kernel called ~a~a of a device the host does not provide" name args)))))
        (incf i)))))

;;; ---- 全体 ----

(defvar *m-path* nil "*m* を読んだ wasm のパス")

(defun load-module (wasm-path)
  "wasm を読み、全関数に遅延ロードのスタブを置く。コア (save-lisp-and-die) に入れられるのはここまで。"
  (setf *m* (read-module wasm-path)
        *names* (function-names *m*)
        *m-path* wasm-path)
  (clrhash *compiled*)
  (install-stubs))

(defun preload (cache-dir)
  "キャッシュにある fasl をすべて読み込む (コアを作るときに使う)。読み込んだ数を返す。"
  (setf *cache* cache-dir)
  (let ((n 0))
    (loop for f across (module-funcs *m*)
          for i = (func-index f)
          when (probe-file (format nil "~aF~d.fasl" cache-dir i))
            do (ensure-compiled i) (incf n))
    n))

;;; ---- 既定の置き場所 ----

(defparameter *translator-version* "1"
  "翻訳器の出力が変わったら上げる。既定のキャッシュの置き場所に入るので、古いキャッシュを使わずに済む。")

(defun default-wasm ()
  "カーネル (unkernel の wasm)。環境変数 UNKERNEL_WASM で指す。"
  (or (sb-ext:posix-getenv "UNKERNEL_WASM")
      (error "cl-linux: set UNKERNEL_WASM to the kernel's wasm file (unkernel-up.wasm)")))

(defun default-cache (&optional (wasm (default-wasm)))
  "翻訳してコンパイルした関数の置き場所。環境変数 CL_LINUX_CACHE、なければ利用者のキャッシュの下に、
   カーネルの MD5 と翻訳器の版ごとに分けて置く (別のカーネルや古い翻訳器の関数を使わないように)。"
  (let ((env (sb-ext:posix-getenv "CL_LINUX_CACHE")))
    (if (and env (plusp (length env)))
        (if (char= (char env (1- (length env))) #\/) env (concatenate 'string env "/"))
        (namestring
         (uiop:xdg-cache-home "cl-linux" "kernel"
                              (format nil "~(~{~2,'0x~}~)-v~a/"
                                      (coerce (sb-md5:md5sum-file wasm) 'list) *translator-version*))))))

;;; カーネルのタスクは深く再帰する (翻訳した関数は wasm のスタックを Lisp のスタックで持つ)。
;;; SBCL は新しいスレッドのスタックの大きさを実行時の変数 thread_control_stack_size (32 ビット) で決める
;;; (--control-stack-size で与えるもの)。コマンド行で与えなくても済むよう、タスクのスレッドを作る前に広げる。
(defconstant +task-stack-bytes+ (* 256 1024 1024))
(defun ensure-task-stack-size ()
  (let ((v (sb-alien:extern-alien "thread_control_stack_size" (sb-alien:unsigned 32))))
    (when (< v +task-stack-bytes+)
      (setf (sb-alien:extern-alien "thread_control_stack_size" (sb-alien:unsigned 32)) +task-stack-bytes+))))

(defun instantiate (wasm-path cache-dir)
  ;; コアに読み込み済みのモジュールがあれば、それを使う (関数もロード済み)
  (unless (and *m* (equal *m-path* wasm-path))
    (load-module wasm-path))
  ;; 前のマシンのスレッドが終わるのを待ってから、状態を作り直す (同じプロセスで何度でも起動できるように)
  (when *result*
    (loop repeat 1000 until (zerop *busy-workers*) do (sleep 0.01))
    (unless (zerop *busy-workers*) (error "~d kernel tasks of the previous machine are still running" *busy-workers*)))
  (setf *result* nil
        *done* (sb-thread:make-semaphore)
        *wake* (sb-thread:make-semaphore)
        *running* nil
        *cache* cache-dir
        *start-time* (get-internal-real-time)
        *console* *standard-output*)
  (clrhash *parked*)
  (ensure-task-stack-size)
  (setf (fill-pointer *panic-text*) 0)
  (ensure-directories-exist *cache*)
  (init-memory)
  (init-globals)
  (init-table)
  (init-imports)
  (init-devices)
  (let ((cmdline (concatenate 'string (map 'string #'code-char (custom-bytes "unkernel.cmdline")) *cmdline-extra*)))
    (setf *args* (list (sb-ext:string-to-octets (format nil "vmlinux~c" (code-char 0)))
                       (sb-ext:string-to-octets (format nil "~a~c" cmdline (code-char 0)))))
    (setf *initrd* (custom-bytes "unkernel.initrd"))
    cmdline))

(defun initial-memory-bytes ()
  "モジュールの初めのメモリの大きさ (カーネルのイメージが入る最小)。"
  (let ((l (or (first (module-memories *m*))
               (let ((i (find :memory (module-imports *m*) :key #'import-kind))) (and i (import-desc i))))))
    (* 65536 (limits-min l))))

(defun start-machine ()
  "_start をカーネルの最初のタスクとして動かし始め、すぐ戻る。終わりは *done* / *result* で分かる。"
  (spawn-task (make-task :id 0) (lambda () (funcall (fdefinition (func-name 148))) (error "_start returned"))))

(defun stop-machine ()
  "カーネルを止める。vsock の接続は閉じられ、待っているホスト側のスレッドは :closed で戻る。"
  (finish-kernel (list :stopped)))

(defun boot (&key (timeout nil))
  "_start をカーネルの最初のタスクとして動かし、終わるまで待つ。"
  (let ((first (make-task :id 0)))
    (spawn-task first (lambda () (funcall (fdefinition (func-name 148))) (error "_start returned")))
    (if timeout
        (sb-thread:wait-on-semaphore *done* :timeout timeout)
        (sb-thread:wait-on-semaphore *done*))
    *result*))
;;; ---- 観測 ----

(defun frame-names (thread n)
  "thread を割り込みで止めて、上から n 個のフレーム名を返す。"
  (let ((out nil) (done (sb-thread:make-semaphore)))
    (handler-case
        (sb-thread:interrupt-thread
         thread
         (lambda ()
           (let ((k 0))
             (sb-debug:map-backtrace
              (lambda (frame)
                (let* ((name (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))
                       (s (and (symbolp name) (symbol-name name))))
                  (when (and s (> (length s) 1) (char= (char s 0) #\F) (every #'digit-char-p (subseq s 1)))
                    (when (<= (incf k) n)
                      (push (fname-of (parse-integer s :start 1)) out)))))))
           (sb-thread:signal-semaphore done)))
      (error () (sb-thread:signal-semaphore done)))
    (sb-thread:wait-on-semaphore done :timeout 5)
    (nreverse out)))

(defun start-monitor (interval)
  (sb-thread:make-thread
   (lambda ()
     (loop
       (sleep interval)
       (when *result* (return))
       (let ((r *running*))
         (format *error-output* "~&[monitor] switches=~d handoff=~,3fs loaded=~d slept=~,1fs calls=~a~%  running ~x: ~{~a~^ < ~}~%"
                 *switches* (/ *handoff-total* (float internal-time-units-per-second)) (hash-table-count *compiled*) *slept*
                 (let (l) (maphash (lambda (k v) (when (plusp (car v)) (push (cons k (car v)) l))) *counts*)
                   (sort l #'> :key #'cdr))
                 (and r (task-id r))
                 (and r (task-thread r) (frame-names (task-thread r) 12)))
         (finish-output *error-output*))))
   :name "monitor"))
