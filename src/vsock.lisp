;;;; vsock のホスト側: ホストとゲストの間の AF_VSOCK (stream だけ)。go-linux の internal/vsock と同じ取り決め。
;;;; カーネルのことは知らない: ゲストのパケットを vsock-handle-packet で受け取り、ゲストへのパケットは
;;;; 作るときに渡された関数 (deliver) に渡す。ホストの CID は 2、ゲストの CID はカーネルが知らせる。
;;;;
;;;; パケット: 44 バイトのヘッダ (struct virtio_vsock_hdr、リトルエンディアン) と本体。
;;;; 失敗は vsock-error (kind が :refused :reset :closed :peer-closed-receive :port-in-use :deadline)。
;;;; 読み出しは相手が送り終えたら 0 を返す (Go の io.EOF)。
(in-package :cl-linux)

(defconstant +vsock-host-cid+ 2)
(defconstant +vsock-header-size+ 44)
(defconstant +vs-stream+ 1)
(defconstant +vs-request+ 1)
(defconstant +vs-response+ 2)
(defconstant +vs-reset+ 3)
(defconstant +vs-shutdown+ 4)
(defconstant +vs-rw+ 5)
(defconstant +vs-credit-update+ 6)
(defconstant +vs-credit-request+ 7)
(defconstant +vs-shutdown-receive+ 1)
(defconstant +vs-shutdown-send+ 2)
(defconstant +vs-receive-window+ (* 256 1024) "ホストが接続ごとにためる量: ゲストに与えるクレジット")
(defconstant +vs-default-max-payload+ 4096 "カーネルが最大のパケットを知らせるまでの本体の上限")
(defconstant +vs-max-payload-limit+ (* 64 1024))
(defconstant +vs-first-host-port+ 49152 "Dial に使うホスト側のポートの始まり")
(defparameter *vs-close-timeout* 8 "Close のあと、ゲストのリセットを待つ秒数 (Linux の VSOCK_CLOSE_TIMEOUT)")
(defparameter *vs-credit-retry* 0.5 "クレジットの無い書き手がゲストに聞き直す間隔 (秒)")

(define-condition vsock-error (error)
  ((kind :initarg :kind :reader vsock-error-kind))
  (:report (lambda (c s) (format s "vsock: ~(~a~)" (vsock-error-kind c)))))

(defun vsock-fail-with (kind) (error 'vsock-error :kind kind))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; ---- ホスト側の短い仕事を動かすスレッドの溜め ----
;;; スレッドを作るのは高い (制御スタック 256MB で 1 本 3〜4ms)。vsock・セッションは接続ごとに受信や
;;; Close の待ちを別のスレッドで動かすので、終わったスレッドを溜めて使い回す (Go の goroutine に当たる)。

(defstruct (future (:constructor make-future ()))
  (sem (sb-thread:make-semaphore)) (values nil) (error nil))

(defvar *pool-idle* nil "仕事を待っているスレッドごとの (セマフォ . 仕事の箱)")
(defvar *pool-lock* (sb-thread:make-mutex :name "host pool"))
(defvar *pool-threads* 0 "溜めのために作ったスレッドの数")

(defun pool-worker (cell)
  (loop
    (let ((job (cdr cell)))
      (setf (cdr cell) nil)
      (funcall job))
    (sb-thread:with-mutex (*pool-lock*) (push cell *pool-idle*))
    (sb-thread:wait-on-semaphore (car cell))))

(defun spawn (fn)
  "fn を溜めのスレッドで動かし、future を返す。join で値 (fn の失敗はそこで投げ直す) を待てる。"
  (let* ((f (make-future))
         (job (lambda ()
                (handler-case (setf (future-values f) (multiple-value-list (funcall fn)))
                  (error (e) (setf (future-error f) e)))
                (sb-thread:signal-semaphore (future-sem f) 1000000)))
         (cell (sb-thread:with-mutex (*pool-lock*) (pop *pool-idle*))))
    (if cell
        (progn (setf (cdr cell) job) (sb-thread:signal-semaphore (car cell)))
        (let ((cell (cons (sb-thread:make-semaphore) job)))
          (sb-thread:with-mutex (*pool-lock*) (incf *pool-threads*))
          (sb-thread:make-thread #'pool-worker :name "host pool" :arguments (list cell))))
    f))

(defun join (f &key timeout)
  "future の値を待つ。timeout 秒で終わらなければ (values nil :timeout)。"
  (unless (sb-thread:wait-on-semaphore (future-sem f) :timeout timeout)
    (return-from join (values nil :timeout)))
  (when (future-error f) (error (future-error f)))
  (values-list (future-values f)))
(defun u32 (x) (ldb (byte 32 0) x))

;;; ---- ヘッダ ----

(defstruct (vhdr (:conc-name vh-))
  (src-cid 0) (dst-cid 0) (src-port 0) (dst-port 0) (len 0) (type 0) (op 0) (flags 0) (buf-alloc 0) (fwd-cnt 0))

(defun le-ref (v off n) (loop for i below n sum (ash (aref v (+ off i)) (* 8 i))))
(defun le-set (v off n x) (dotimes (i n) (setf (aref v (+ off i)) (ldb (byte 8 (* 8 i)) x))))

(defun decode-vhdr (p)
  (make-vhdr :src-cid (le-ref p 0 8) :dst-cid (le-ref p 8 8) :src-port (le-ref p 16 4) :dst-port (le-ref p 20 4)
             :len (le-ref p 24 4) :type (le-ref p 28 2) :op (le-ref p 30 2) :flags (le-ref p 32 4)
             :buf-alloc (le-ref p 36 4) :fwd-cnt (le-ref p 40 4)))

(defun encode-vpacket (h payload &optional (start 0) (end (length payload)))
  "ヘッダ h と payload の start..end を1つのパケットにする (本体はここで1回だけ写す)。"
  (let* ((n (if payload (- end start) 0))
         (p (make-array (+ +vsock-header-size+ n) :element-type '(unsigned-byte 8) :initial-element 0)))
    (le-set p 0 8 (vh-src-cid h)) (le-set p 8 8 (vh-dst-cid h))
    (le-set p 16 4 (vh-src-port h)) (le-set p 20 4 (vh-dst-port h))
    (le-set p 24 4 n) (le-set p 28 2 (vh-type h)) (le-set p 30 2 (vh-op h))
    (le-set p 32 4 (vh-flags h)) (le-set p 36 4 (vh-buf-alloc h)) (le-set p 40 4 (vh-fwd-cnt h))
    (when payload (replace p payload :start1 +vsock-header-size+ :start2 start :end2 end))
    p))

;;; ---- ホスト ----

(defstruct (vsock-host (:constructor %make-vsock-host))
  deliver
  (lock (sb-thread:make-mutex :name "vsock host"))
  (ready-q (sb-thread:make-waitqueue))
  (guest-cid 0)
  (ready nil)
  (max-payload +vs-default-max-payload+)
  (conns (make-hash-table :test 'equal)) ; (ホストのポート . ゲストのポート) → 接続
  (listeners (make-hash-table))
  (next-port +vs-first-host-port+)
  (closed nil))

(defun make-vsock-host (deliver)
  "ゲストへのパケットを deliver に渡すホストを作る。deliver は待たず、ホストを呼び返さないこと。"
  (%make-vsock-host :deliver deliver))

(defun vsock-guest-ready (h guest-cid max-packet)
  "カーネルのドライバが起動時に知らせたこと: ゲストの CID と、受け取れる最大のパケット (ヘッダ込み)。"
  (sb-thread:with-mutex ((vsock-host-lock h))
    (setf (vsock-host-guest-cid h) guest-cid)
    (let ((payload (- max-packet +vsock-header-size+)))
      (when (plusp payload)
        (setf (vsock-host-max-payload h) (min payload +vs-max-payload-limit+))))
    (setf (vsock-host-ready h) t)
    (sb-thread:condition-broadcast (vsock-host-ready-q h))))

(defstruct (vsock-conn (:conc-name vc-))
  host key (guest-cid 0) (max-payload +vs-default-max-payload+)
  (lock (sb-thread:make-mutex :name "vsock conn"))
  (q (sb-thread:make-waitqueue))
  (connected nil)
  (err nil) ; 接続が終わった理由 (キーワード)。生きている間は nil
  ;; 受け取り: ゲストが送って、まだ読まれていないもの。かたまりの列 (古い順) と、先頭のかたまりの読んだ位置、
  ;; 合計のバイト数 (かたまりをつなぎ直すと、たまった量に比例する写しがパケットごとに起きる)
  (rx nil) (rx-tail nil) (rx-head 0) (rx-size 0)
  (fwd-cnt 0) (fwd-cnt-sent 0) (peer-send-done nil)
  ;; 送り: ゲストのクレジット
  (tx-cnt 0) (peer-buf-alloc 0) (peer-fwd-cnt 0) (peer-recv-done nil) (send-done nil) (closed nil)
  (read-deadline nil) (write-deadline nil))

(defun vsock-host-close (h)
  "すべての接続をリセットし、新しい接続を断る。"
  (let (conns)
    (sb-thread:with-mutex ((vsock-host-lock h))
      (loop for c being the hash-values of (vsock-host-conns h) do (push c conns))
      (clrhash (vsock-host-conns h))
      (clrhash (vsock-host-listeners h))
      (setf (vsock-host-closed h) t)
      (sb-thread:condition-broadcast (vsock-host-ready-q h)))
    (dolist (c conns)
      (sb-thread:with-mutex ((vc-lock c)) (vc-fail c :closed)))))

(defun now-seconds () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun timed-wait (q lock until)
  "lock を持って q で待つ。until (now-seconds の時刻) があればそこまで。戻るときは必ず lock を持っている
   (SBCL の condition-wait は時間切れのとき lock を持たずに nil を返すので、取り直す)。"
  (if until
      (let ((left (- until (now-seconds))))
        (when (plusp left)
          (or (sb-thread:condition-wait q lock :timeout left)
              (sb-thread:grab-mutex lock))))
      (sb-thread:condition-wait q lock)))

(defun vc-wait (c &optional until)
  "c の条件変数で待つ (c のロックを持って呼ぶ)。"
  (timed-wait (vc-q c) (vc-lock c) until))

(defun vsock-dial (h guest-port &key timeout)
  "ゲストが待ち受けるポートにつなぐ。ドライバが上がるのとゲストの応答を待つ。timeout 秒で :deadline。"
  (let ((until (and timeout (+ (now-seconds) timeout))) c)
    (sb-thread:with-mutex ((vsock-host-lock h))
      (loop until (or (vsock-host-ready h) (vsock-host-closed h))
            do (when (and until (<= until (now-seconds))) (vsock-fail-with :deadline))
               (timed-wait (vsock-host-ready-q h) (vsock-host-lock h) until))
      (when (vsock-host-closed h) (vsock-fail-with :closed))
      (setf c (make-vsock-conn :host h :guest-cid (vsock-host-guest-cid h) :max-payload (vsock-host-max-payload h)))
      (loop (let ((key (cons (vsock-host-next-port h) guest-port)))
              (setf (vsock-host-next-port h) (u32 (1+ (vsock-host-next-port h))))
              (when (< (vsock-host-next-port h) +vs-first-host-port+)
                (setf (vsock-host-next-port h) +vs-first-host-port+))
              (unless (gethash key (vsock-host-conns h))
                (setf (vc-key c) key (gethash key (vsock-host-conns h)) c)
                (return)))))
    (let ((err (sb-thread:with-mutex ((vc-lock c))
                 (vc-send c +vs-request+ 0 nil)
                 (loop until (vc-connected c)
                       do (when (and until (<= until (now-seconds)))
                            (vc-send c +vs-reset+ 0 nil)
                            (vc-fail c :deadline)
                            (return))
                          (vc-wait c until))
                 (vc-err c))))
      (when err
        (when (eq err :deadline) (vsock-forget h c))
        (vsock-fail-with err)))
    c))

(defun vsock-listen (h port accept)
  "ゲストからホストの port への接続を受ける: 接続ごとに別のスレッドで accept を呼ぶ。止める関数を返す。"
  (sb-thread:with-mutex ((vsock-host-lock h))
    (when (vsock-host-closed h) (vsock-fail-with :closed))
    (when (gethash port (vsock-host-listeners h)) (vsock-fail-with :port-in-use))
    (setf (gethash port (vsock-host-listeners h)) accept))
  (lambda () (sb-thread:with-mutex ((vsock-host-lock h)) (remhash port (vsock-host-listeners h)))))

(defun vsock-forget (h c)
  (sb-thread:with-mutex ((vsock-host-lock h))
    (when (eq (gethash (vc-key c) (vsock-host-conns h)) c)
      (remhash (vc-key c) (vsock-host-conns h)))))

(defun vsock-handle-packet (h pkt)
  "ゲストが送った1パケットを受け取る。待たない。pkt は持ち続けない。"
  (when (< (length pkt) +vsock-header-size+) (return-from vsock-handle-packet))
  (let ((hdr (decode-vhdr pkt)))
    (when (> (vh-len hdr) (- (length pkt) +vsock-header-size+)) (return-from vsock-handle-packet))
    (let ((payload (subseq pkt +vsock-header-size+ (+ +vsock-header-size+ (vh-len hdr))))
          (key (cons (vh-dst-port hdr) (vh-src-port hdr)))
          c guest-cid accept)
      (sb-thread:with-mutex ((vsock-host-lock h))
        (setf c (gethash key (vsock-host-conns h))
              guest-cid (vsock-host-guest-cid h))
        (let ((listener (gethash (vh-dst-port hdr) (vsock-host-listeners h))))
          (when (and (null c) listener (= (vh-type hdr) +vs-stream+) (= (vh-op hdr) +vs-request+))
            ;; ゲストがホストの待ち受けるポートにつなぐ
            (setf accept listener
                  c (make-vsock-conn :host h :key key :guest-cid (vh-src-cid hdr)
                                     :max-payload (vsock-host-max-payload h) :connected t
                                     :peer-buf-alloc (vh-buf-alloc hdr) :peer-fwd-cnt (vh-fwd-cnt hdr))
                  (gethash key (vsock-host-conns h)) c))))
      (cond (accept
             (sb-thread:with-mutex ((vc-lock c)) (vc-send c +vs-response+ 0 nil))
             (spawn (lambda () (funcall accept c))))
            ((or (null c) (/= (vh-type hdr) +vs-stream+))
             ;; その接続はここに無い: リセットで知らせる (リセットには返さない)
             (unless (= (vh-op hdr) +vs-reset+)
               (funcall (vsock-host-deliver h)
                        (encode-vpacket (make-vhdr :src-cid +vsock-host-cid+ :dst-cid guest-cid
                                                   :src-port (vh-dst-port hdr) :dst-port (vh-src-port hdr)
                                                   :type (vh-type hdr) :op +vs-reset+)
                                        nil))))
            ((vc-handle c hdr payload) (vsock-forget h c))))))

;;; ---- 接続 ----

(defun vc-send (c op flags payload &optional (start 0) (end (and payload (length payload))))
  "接続の1パケットをゲストへ (c のロックを持って呼ぶ)。"
  (setf (vc-fwd-cnt-sent c) (vc-fwd-cnt c))
  (funcall (vsock-host-deliver (vc-host c))
           (encode-vpacket (make-vhdr :src-cid +vsock-host-cid+ :dst-cid (vc-guest-cid c)
                                      :src-port (car (vc-key c)) :dst-port (cdr (vc-key c))
                                      :type +vs-stream+ :op op :flags flags
                                      :buf-alloc +vs-receive-window+ :fwd-cnt (vc-fwd-cnt c))
                           payload start end)))

(defun vc-fail (c err)
  "接続を err で終え、待っているものを起こす (c のロックを持って呼ぶ)。最初の理由を残す。"
  (unless (vc-err c) (setf (vc-err c) err))
  (setf (vc-connected c) t)
  (sb-thread:condition-broadcast (vc-q c)))

(defun vc-handle (c hdr payload)
  "接続の1パケットを受け取る。接続が終わって忘れてよいなら真。"
  (sb-thread:with-mutex ((vc-lock c))
    (setf (vc-peer-buf-alloc c) (vh-buf-alloc hdr)
          (vc-peer-fwd-cnt c) (vh-fwd-cnt hdr))
    (let ((op (vh-op hdr)))
      (cond ((= op +vs-response+) (setf (vc-connected c) t))
            ((= op +vs-reset+)
             (vc-fail c (if (vc-connected c) :reset :refused))
             (return-from vc-handle t))
            ((= op +vs-rw+)
             ;; ゲストは与えたクレジットを守る。窓を超えるデータは誤りで、接続を終える
             (when (> (+ (vc-rx-size c) (length payload)) +vs-receive-window+)
               (vc-send c +vs-reset+ 0 nil)
               (vc-fail c :reset)
               (return-from vc-handle t))
             (when (plusp (length payload))
               (let ((cell (list payload)))
                 (if (vc-rx c) (setf (cdr (vc-rx-tail c)) cell) (setf (vc-rx c) cell (vc-rx-head c) 0))
                 (setf (vc-rx-tail c) cell)
                 (incf (vc-rx-size c) (length payload)))))
            ((= op +vs-shutdown+)
             (when (logtest (vh-flags hdr) +vs-shutdown-send+) (setf (vc-peer-send-done c) t))
             (when (logtest (vh-flags hdr) +vs-shutdown-receive+) (setf (vc-peer-recv-done c) t))
             (when (and (vc-peer-send-done c) (vc-peer-recv-done c))
               ;; ゲストがソケットを閉じた: リセットで閉じるのを終える。送られたものはここで読める
               (vc-send c +vs-reset+ 0 nil)
               (vc-fail c :eof)
               (return-from vc-handle t)))
            ((= op +vs-credit-request+) (vc-send c +vs-credit-update+ 0 nil))))
    (sb-thread:condition-broadcast (vc-q c))
    nil))

(defun vsock-read (c buf &key (start 0) (end (length buf)))
  "ゲストが送ったものを buf に読む。読んだバイト数を返す。相手が送り終え、すべて読んだら 0。"
  (when (= start end) (return-from vsock-read 0))
  (sb-thread:with-mutex ((vc-lock c))
    (loop while (zerop (vc-rx-size c))
          do (cond ((vc-closed c) (vsock-fail-with :closed))
                   ((eq (vc-err c) :eof) (return-from vsock-read 0))
                   ((vc-err c) (vsock-fail-with (vc-err c)))
                   ((vc-peer-send-done c) (return-from vsock-read 0))
                   ((and (vc-read-deadline c) (<= (vc-read-deadline c) (now-seconds))) (vsock-fail-with :deadline)))
             (vc-wait c (vc-read-deadline c)))
    (let ((n 0))
      ;; かたまりの列から、buf がいっぱいになるか列が空になるまで写す
      (loop while (and (vc-rx c) (< (+ start n) end))
            do (let* ((chunk (car (vc-rx c))) (head (vc-rx-head c))
                      (k (min (- end start n) (- (length chunk) head))))
                 (replace buf chunk :start1 (+ start n) :start2 head :end2 (+ head k))
                 (incf n k)
                 (if (= (+ head k) (length chunk))
                     (setf (vc-rx c) (cdr (vc-rx c)) (vc-rx-head c) 0)
                     (setf (vc-rx-head c) (+ head k)))))
      (decf (vc-rx-size c) n)
      (setf (vc-fwd-cnt c) (u32 (+ (vc-fwd-cnt c) n)))
      ;; 前に知らせてから窓の 1/4 を読んだら、空きをゲストに知らせる (流れ続けても知らせは少なく)
      (when (and (null (vc-err c)) (>= (u32 (- (vc-fwd-cnt c) (vc-fwd-cnt-sent c))) (floor +vs-receive-window+ 4)))
        (vc-send c +vs-credit-update+ 0 nil))
      n)))

(defun s32 (x) (if (>= x (expt 2 31)) (- x (expt 2 32)) x))

(defun vsock-write (c data &key (start 0) (end (length data)))
  "data をゲストへ送る。ゲストのクレジットを必要なだけ待つ。"
  (sb-thread:with-mutex ((vc-lock c))
    (loop while (< start end)
          do (cond ((or (vc-closed c) (vc-send-done c)) (vsock-fail-with :closed))
                   ((eq (vc-err c) :eof) (vsock-fail-with :peer-closed-receive))
                   ((vc-err c) (vsock-fail-with (vc-err c)))
                   ((vc-peer-recv-done c) (vsock-fail-with :peer-closed-receive))
                   ((and (vc-write-deadline c) (<= (vc-write-deadline c) (now-seconds))) (vsock-fail-with :deadline)))
             (let ((credit (u32 (- (vc-peer-buf-alloc c) (u32 (- (vc-tx-cnt c) (vc-peer-fwd-cnt c)))))))
               (if (<= (s32 credit) 0)
                   ;; クレジットが無い: ゲストの数を聞き、パケットが来るか、聞き直す時刻まで待つ
                   (progn (vc-send c +vs-credit-request+ 0 nil)
                          (vc-wait c (let ((retry (+ (now-seconds) *vs-credit-retry*)))
                                       (if (vc-write-deadline c) (min retry (vc-write-deadline c)) retry))))
                   (let ((n (min (- end start) (vc-max-payload c) credit)))
                     (setf (vc-tx-cnt c) (u32 (+ (vc-tx-cnt c) n)))
                     (vc-send c +vs-rw+ 0 data start (+ start n))
                     (incf start n)))))
    t))

(defun vsock-close-write (c)
  "ホストがもう送らないことをゲストに知らせる (ゲストの読み手はファイルの終わりを見る)。読むのは続けられる。"
  (sb-thread:with-mutex ((vc-lock c))
    (when (or (vc-closed c) (vc-send-done c)) (vsock-fail-with :closed))
    (setf (vc-send-done c) t)
    (unless (vc-err c) (vc-send c +vs-shutdown+ +vs-shutdown-send+ nil))
    (sb-thread:condition-broadcast (vc-q c))
    t))

(defun vsock-close (c)
  "両方向を閉じる。ゲストは両方の shutdown にリセットで答える。*vs-close-timeout* 秒で答えなければホストがリセット。"
  (let (alive)
    (sb-thread:with-mutex ((vc-lock c))
      (when (vc-closed c) (vsock-fail-with :closed))
      (setf (vc-closed c) t
            alive (null (vc-err c)))
      (when alive (vc-send c +vs-shutdown+ (logior +vs-shutdown-receive+ +vs-shutdown-send+) nil))
      (sb-thread:condition-broadcast (vc-q c)))
    (if alive
        (spawn
         (lambda ()
           (let ((until (+ (now-seconds) *vs-close-timeout*)))
             (sb-thread:with-mutex ((vc-lock c))
               (loop while (and (null (vc-err c)) (< (now-seconds) until)) do (vc-wait c until))
               (unless (vc-err c)
                 (vc-send c +vs-reset+ 0 nil)
                 (vc-fail c :closed))))
           (vsock-forget (vc-host c) c)))
        (vsock-forget (vc-host c) c))
    t))

(defun vsock-reset (c)
  "ゲストの同意なしに、すぐ接続を終える。"
  (sb-thread:with-mutex ((vc-lock c))
    (unless (vc-err c)
      (vc-send c +vs-reset+ 0 nil)
      (vc-fail c :closed))
    (setf (vc-closed c) t))
  (vsock-forget (vc-host c) c))

(defun vsock-set-deadline (c &key (read nil read-p) (write nil write-p))
  "読み書きの待ちをあきらめる時刻 (now-seconds の値、nil は無期限) を決める。"
  (sb-thread:with-mutex ((vc-lock c))
    (when read-p (setf (vc-read-deadline c) read))
    (when write-p (setf (vc-write-deadline c) write))
    (sb-thread:condition-broadcast (vc-q c))))
