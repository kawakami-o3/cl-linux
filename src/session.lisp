;;;; セッション: ゲストのセッションサービス (kwtty、vsock の 1022 番) にプログラムを動かしてもらう。
;;;; go-linux の internal/session と同じ取り決め。1つの接続が1つのプログラム。ここでは pipes で動かす。
;;;;
;;;; フレーム (両方向): type u8、flags u8 (bit 0: critical。知らない種類なら読み飛ばさず失敗する)、
;;;; 本体の長さ u16、本体。整数はリトルエンディアン。
;;;; 接続は読み書き閉じの3つの関数を持つもの (conn-ops)。vsock の接続でもテスト用の偽物でもよい。
(in-package :cl-linux)

(defconstant +session-port+ 1022)
(defconstant +frame-header-size+ 4)
(defconstant +max-frame-payload+ #xffff)
(defconstant +flag-critical+ 1)
;; ホスト→ゲスト: OPEN DATA RESIZE SIGNAL EOF。ゲスト→ホスト: OPENED DATA EXIT ERROR STDERR
(defconstant +f-open+ 1) (defconstant +f-opened+ 1) (defconstant +f-data+ 2) (defconstant +f-resize+ 3)
(defconstant +f-exit+ 4) (defconstant +f-error+ 5) (defconstant +f-signal+ 6) (defconstant +f-eof+ 7)
(defconstant +f-stderr+ 8)
(defconstant +protocol-version+ 1)
(defconstant +opt-critical+ #x80)
(defconstant +opt-term+ 1) (defconstant +opt-env+ 2) (defconstant +opt-arg+ 3) (defconstant +opt-cwd+ 4)
(defconstant +opt-pipes+ 5) (defconstant +opt-user+ 7)
(defconstant +feature-pipes+ 1 "OPENED の features: pipes で動かせる")
(defconstant +feature-user+ 4 "OPENED の features: USER を守る")
(defconstant +exited-by-signal+ 1)
(defconstant +pipe-capacity+ (* 256 1024))

;;; kind: :protocol (ゲストが断った・壊した。go-linux の ProtocolError)、:eof (接続が終わった)、
;;; :unexpected-eof (フレームの途中で終わった)、:too-long (フレームに入らない)、:closed (Close のあと)
(define-condition session-error (error)
  ((message :initarg :message :reader session-error-message)
   (kind :initarg :kind :initform :protocol :reader session-error-kind))
  (:report (lambda (c s) (format s "session: ~a" (session-error-message c)))))
(define-condition session-too-long (session-error) () (:default-initargs :kind :too-long))
(define-condition session-closed (session-error) () (:default-initargs :message "closed" :kind :closed))

(defun session-fail (fmt &rest args) (error 'session-error :message (apply #'format nil fmt args)))

;;; 接続: read (buf start end → 読んだ数、終わりは 0)、write (octets)、close
(defstruct conn-ops read write close)

(defun vsock-conn-ops (c)
  (make-conn-ops :read (lambda (buf start end) (vsock-read c buf :start start :end end))
                 :write (lambda (data) (vsock-write c data))
                 :close (lambda () (handler-case (vsock-close c) (vsock-error () nil)))))

(defun conn-read-full (conn n)
  "n バイトを読む。1バイトも読めずに終われば :eof、途中で終われば :unexpected-eof を返す。"
  (let ((buf (make-array n :element-type '(unsigned-byte 8))) (got 0))
    (loop while (< got n)
          do (let ((k (funcall (conn-ops-read conn) buf got n)))
               (when (zerop k) (return-from conn-read-full (if (zerop got) :eof :unexpected-eof)))
               (incf got k)))
    buf))

;;; ---- 出力の流れ (pipe) ----
;;; 1本の出力をフレームの読み手から利用者へ。+pipe-capacity+ までためる: いっぱいならフレームの読み手が止まり、
;;; 接続のクレジットでゲストが止まり、プログラムは自分の書き込みで待つ (本物の pipe と同じ)。

(defstruct (spipe (:constructor make-spipe ()))
  (lock (sb-thread:make-mutex :name "session pipe"))
  (q (sb-thread:make-waitqueue))
  (chunks nil) (size 0) (done nil) (err nil))

(defun spipe-write (p data)
  (sb-thread:with-mutex ((spipe-lock p))
    (let ((start 0))
      (loop while (and (< start (length data)) (not (spipe-done p)))
            do (let ((room (- +pipe-capacity+ (spipe-size p))))
                 (if (<= room 0)
                     (sb-thread:condition-wait (spipe-q p) (spipe-lock p))
                     (let ((n (min room (- (length data) start))))
                       (setf (spipe-chunks p) (nconc (spipe-chunks p) (list (subseq data start (+ start n)))))
                       (incf (spipe-size p) n) (incf start n)
                       (sb-thread:condition-broadcast (spipe-q p)))))))))

(defun spipe-close (p err)
  "流れを終える。ためた分は読め、そのあと読み手は err (nil なら終わり) を受ける。最初の理由を残す。"
  (sb-thread:with-mutex ((spipe-lock p))
    (unless (spipe-done p) (setf (spipe-done p) t (spipe-err p) err))
    (sb-thread:condition-broadcast (spipe-q p))))

(defun spipe-read (p)
  "次のかたまりを返す。終わりなら nil。失敗で終わったならその条件を投げる。"
  (sb-thread:with-mutex ((spipe-lock p))
    (loop until (spipe-chunks p)
          do (when (spipe-done p)
               (if (spipe-err p) (error (spipe-err p)) (return-from spipe-read nil)))
             (sb-thread:condition-wait (spipe-q p) (spipe-lock p)))
    (let ((c (pop (spipe-chunks p))))
      (decf (spipe-size p) (length c))
      (sb-thread:condition-broadcast (spipe-q p))
      c)))

(defun spipe-read-all (p)
  (let ((parts (loop for c = (spipe-read p) while c collect c)))
    (apply #'concatenate 'octets parts)))

;;; ---- プロセス ----

(defstruct (sprocess (:conc-name sp-))
  conn (pid 0)
  (write-lock (sb-thread:make-mutex :name "session write"))
  (stdout (make-spipe)) (stderr (make-spipe))
  (done (sb-thread:make-semaphore)) (finished nil)
  (status nil) (err nil))

(defun frame-bytes (typ payload &optional (start 0) (end (length payload)))
  (let ((n (- end start)))
    (when (> n +max-frame-payload+)
      (error 'session-too-long :message (format nil "a payload of ~d bytes" n)))
    (let ((f (make-array (+ +frame-header-size+ n) :element-type '(unsigned-byte 8))))
      (setf (aref f 0) typ (aref f 1) +flag-critical+)
      (le-set f 2 2 n)
      (replace f payload :start1 +frame-header-size+ :start2 start :end2 end)
      f)))

(defun sp-write-frame (p typ payload &optional (start 0) (end (length payload)))
  (let ((f (frame-bytes typ payload start end)))
    (sb-thread:with-mutex ((sp-write-lock p))
      (funcall (conn-ops-write (sp-conn p)) f))))

(defun known-from-guest-p (typ) (member typ (list +f-opened+ +f-data+ +f-exit+ +f-error+ +f-stderr+)))

(defun read-frame (conn)
  "(values type payload)。フレームの前で接続が終わっていれば :eof。フレームの途中で終われば失敗。"
  (let ((head (conn-read-full conn +frame-header-size+)))
    (when (eq head :eof) (return-from read-frame :eof))
    (when (eq head :unexpected-eof) (error 'session-error :kind :unexpected-eof :message "a frame cut short"))
    (let ((payload (conn-read-full conn (le-ref head 2 2))))
      ;; 本体の前で終われば、Go の io.ReadFull と同じく接続の終わり
      (when (eq payload :eof) (return-from read-frame :eof))
      (when (symbolp payload) (error 'session-error :kind :unexpected-eof :message "a frame cut short"))
      ;; 知らない種類は呼ぶ側が読み飛ばす。critical なら失敗
      (when (and (logtest (aref head 1) +flag-critical+) (not (known-from-guest-p (aref head 0))))
        (session-fail "the guest sent a critical frame of unknown type ~d" (aref head 0)))
      (values (aref head 0) payload))))

(defun utf8 (s) (sb-ext:string-to-octets s :external-format :utf-8))

(defun session-start (conn args &key env dir (user "") terminal)
  "conn でセッションを開き、args を動かす。ここから conn はプロセスのもの。
   terminal は (rows cols term) か nil (pipes)。"
  (flet ((give-up (c) (ignore-errors (funcall (conn-ops-close conn))) (error c)))
    (when (null args) (give-up (make-condition 'session-error :message "no program to run")))
    (let ((open (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (flet ((u8 (x) (vector-push-extend x open))
             (u16 (x) (vector-push-extend (ldb (byte 8 0) x) open) (vector-push-extend (ldb (byte 8 8) x) open)))
        ;; OPEN: 版、窓の大きさ (文字と画素。pipes は無視する)
        (u16 +protocol-version+)
        (u16 (if terminal (first terminal) 0)) (u16 (if terminal (second terminal) 0)) (u16 0) (u16 0)
        (flet ((option (tag value)
                 (let ((v (utf8 value)))
                   (when (> (length v) +max-frame-payload+)
                     (give-up (make-condition 'session-too-long :message (format nil "an option of ~d bytes" (length v)))))
                   (u8 tag) (u16 (length v)) (loop for b across v do (u8 b)))))
          (cond ((null terminal) (option (logior +opt-pipes+ +opt-critical+) ""))
                ((and (third terminal) (plusp (length (third terminal)))) (option +opt-term+ (third terminal))))
          (option (logior +opt-user+ +opt-critical+) user)
          (dolist (kv env) (option (logior +opt-env+ +opt-critical+) kv))
          (dolist (a args) (option (logior +opt-arg+ +opt-critical+) a))
          (when (and dir (plusp (length dir))) (option (logior +opt-cwd+ +opt-critical+) dir))))
      (let ((p (make-sprocess :conn conn)))
        (handler-case (sp-write-frame p +f-open+ (coerce open 'octets))
          (error (e) (give-up e)))
        (multiple-value-bind (typ payload) (handler-case (read-frame conn) (error (e) (give-up e)))
          (cond ((eq typ :eof)
                 (give-up (make-condition 'session-error :kind :eof :message "waiting for the guest to open the session: the connection ended")))
                ((= typ +f-opened+))
                ((= typ +f-error+) (give-up (make-condition 'session-error :message (sb-ext:octets-to-string payload :external-format :utf-8))))
                (t (give-up (make-condition 'session-error :message (format nil "the guest answered OPEN with a frame of type ~d" typ)))))
          (when (< (length payload) 14)
            (give-up (make-condition 'session-error :message "the guest's OPENED frame is short")))
          (let ((features (le-ref payload 2 4)))
            (unless (and (logtest features +feature-pipes+) (logtest features +feature-user+))
              (give-up (make-condition 'session-error :message "the guest's session service cannot run programs on pipes as a given user"))))
          (setf (sp-pid p) (le-ref payload 6 4)))
        (remember-session p)
        (spawn (lambda () (sp-receive p)))
        p))))

(defun sp-receive (p)
  "プログラムの終わりか接続の終わりまで、ゲストのフレームを読む。"
  (let ((err (handler-case (sp-receive-frames p) (error (e) e))))
    (setf (sp-err p) err)
    (spipe-close (sp-stdout p) err)
    (spipe-close (sp-stderr p) err)
    (ignore-errors (funcall (conn-ops-close (sp-conn p))))
    (setf (sp-finished p) t)
    (forget-session p)
    (sb-thread:signal-semaphore (sp-done p))))

(defun sp-receive-frames (p)
  (loop
    (multiple-value-bind (typ payload) (read-frame (sp-conn p))
      (cond ((eq typ :eof) (session-fail "the connection ended before the program's exit status"))
            ((= typ +f-data+) (spipe-write (sp-stdout p) payload))
            ((= typ +f-stderr+) (spipe-write (sp-stderr p) payload))
            ((= typ +f-exit+)
             (when (< (length payload) 2) (session-fail "the guest's EXIT frame is short"))
             (setf (sp-status p) (list :signaled (= (aref payload 0) +exited-by-signal+) :code (aref payload 1)))
             (return nil))
            ((= typ +f-error+) (session-fail "~a" (sb-ext:octets-to-string payload :external-format :utf-8)))))))

(defun session-write (p data)
  "プログラムの標準入力へ送る (64KiB 未満のフレームに分けて)。"
  (loop with start = 0 while (< start (length data))
        do (let ((n (min (- (length data) start) +max-frame-payload+)))
             (sp-write-frame p +f-data+ data start (+ start n))
             (incf start n)))
  (length data))

(defun session-resize (p rows cols)
  (let ((v (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    (le-set v 0 2 rows) (le-set v 2 2 cols)
    (sp-write-frame p +f-resize+ v)))

(defun session-close-stdin (p)
  "標準入力を閉じる。もう終わったプログラムなら何もしない (壊れたセッションは wait が知らせる)。"
  (ignore-errors (sp-write-frame p +f-eof+ (make-array 0 :element-type '(unsigned-byte 8)))))

(defun session-signal (p name)
  "シグナルを名前 (SIG を除いたもの、TERM など) で送る。ゲストは知らない名前を無視する。"
  (sp-write-frame p +f-signal+ (utf8 name)))

(defun wait-done (p &optional timeout)
  "受信が終わるのを待つ。何本のスレッドが待ってもよい (起きたら次の待ち手のために上げ直す)。時間切れなら nil。"
  (when (sb-thread:wait-on-semaphore (sp-done p) :timeout timeout)
    (sb-thread:signal-semaphore (sp-done p))
    t))

(defun session-wait (p &key timeout)
  "プログラムの終わりを待ち、(:signaled 真偽 :code 数) を返す。セッションが壊れたならその条件を投げる。
   timeout 秒で終わらなければ :timeout の session-error。"
  (unless (wait-done p timeout)
    (error 'session-error :kind :timeout :message "the program did not exit in time"))
  (when (sp-err p) (error (sp-err p)))
  (sp-status p))

(defun session-close (p)
  "セッションを切る: まだ動いているプログラムは SIGHUP を受ける。"
  (ignore-errors (funcall (conn-ops-close (sp-conn p))))
  (spipe-close (sp-stdout p) (make-condition 'session-closed))
  (spipe-close (sp-stderr p) (make-condition 'session-closed))
  (wait-done p))

;;; 動いているセッション。カーネルが止まったら出力を閉じる (読まれない出力で受信のスレッドが止まったままに
;;; ならないように。vsock の接続はカーネルが止まると閉じられ、受信はそこで終わる)
(defvar *sessions* nil)
(defvar *sessions-lock* (sb-thread:make-mutex :name "sessions"))
(defun remember-session (p) (sb-thread:with-mutex (*sessions-lock*) (push p *sessions*)))
(defun forget-session (p) (sb-thread:with-mutex (*sessions-lock*) (setf *sessions* (delete p *sessions*))))
(defun close-sessions-on-stop ()
  (dolist (p (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*)))
    (spipe-close (sp-stdout p) (make-condition 'session-closed))
    (spipe-close (sp-stderr p) (make-condition 'session-closed))))
(pushnew 'close-sessions-on-stop *stop-hooks*)

;;; ---- マシンで動かす (go-linux の dialSession と Exec) ----

(defun dial-session (&key (timeout 60))
  "ゲストのセッションサービスにつなぐ。まだ上がっていなければ (拒否されれば) 2ms おきにやり直す。"
  (let ((until (+ (now-seconds) timeout)))
    (when *result* (session-fail "the machine stopped: ~s" *result*))
    (loop
      (handler-case (return (vsock-dial *vsock* +session-port+ :timeout (max 0.001 (- until (now-seconds)))))
        (vsock-error (e)
          (case (vsock-error-kind e)
            (:refused (when *result* (session-fail "the machine stopped: ~s" *result*))
                      (when (>= (now-seconds) until) (error e))
                      (sleep 0.002))
            (:closed (session-fail "the machine stopped: ~s" *result*))
            (t (error e))))))))

(defun exec (args &key env dir (user "") stdin (timeout 60) run-timeout binary)
  "ゲストで args を動かし、(values 標準出力 標準エラー 終了状態) を返す。出力は文字列 (UTF-8)。
   stdin は文字列かバイト列。timeout はサービスにつなぐまで、run-timeout (秒、nil は無期限) はプログラムの終わりまで。
   binary が真なら出力はバイト列のまま返す。出力は別々のスレッドで先に読み始める (読まないと流れが止まる)。標準入力も別のスレッドで書き、書けなかったことは
   無視する (go-linux の Cmd と同じ。入力を読み切らずに終わるプログラムは失敗ではない)。"
  (let ((p (session-start (vsock-conn-ops (dial-session :timeout timeout)) args :env env :dir dir :user user))
        (done nil))
    (unwind-protect
         (let ((out (spawn (lambda () (handler-case (spipe-read-all (sp-stdout p)) (error (e) e)))))
               (err (spawn (lambda () (handler-case (spipe-read-all (sp-stderr p)) (error (e) e))))))
           (spawn (lambda ()
                    (ignore-errors
                     (when stdin (session-write p (if (stringp stdin) (utf8 stdin) (coerce stdin 'octets)))))
                    (session-close-stdin p)))
           (let ((status (session-wait p :timeout run-timeout))
                 (o (join out)) (e (join err)))
             (when (typep o 'condition) (error o))
             (when (typep e 'condition) (error e))
             (setf done t)
             (if binary
                 (values o e status)
                 (values (sb-ext:octets-to-string o :external-format '(:utf-8 :replacement #\?))
                         (sb-ext:octets-to-string e :external-format '(:utf-8 :replacement #\?))
                         status))))
      ;; 途中で失敗・時間切れなら切る (動いているプログラムは SIGHUP を受ける)
      (unless done (session-close p)))))
