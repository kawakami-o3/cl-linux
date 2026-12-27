# cl-linux

[English](README.md) | 日本語

[go-linux](https://github.com/goccy/go-linux) の Common Lisp (SBCL) 版。Linux カーネル
([unkernel](https://github.com/pithings/unkernel) の wasm) を Common Lisp のコードに変換し、SBCL のプロセスの中で動かす。
ゲストでプログラムを動かし、標準入出力と終了コードを受け取り、ファイルを出し入れし、ホストのディレクトリをマウントし、Lisp の関数をゲストのプログラムとして動かし、
ホストからゲストのファイルを読み書きできる。

```lisp
(cl-linux:with-machine (m)
  (cl-linux:machine-run m '("uname" "-sm") :output :string))
;; => "Linux aarch64
;; ", NIL, 0
```

```lisp
;; ホストのディレクトリをゲストにマウントし、出力を届くそばから REPL に出す
(cl-linux:with-host-dir (dir "/tmp/shared/")
  (cl-linux:with-machine (m :mounts (list (cl-linux:make-mount :path "/mnt/host" :fs dir)))
    (cl-linux:machine-run m '("sh" "-c" "ls /mnt/host; echo hi > /mnt/host/from-guest") :output t)))
```

```lisp
;; ゲストが /usr/bin/greet として動かす Lisp の関数。呼び出したプロセスの権限で、ゲストのファイルを扱う。
(cl-linux:with-machine (m :programs (list (cl-linux:make-program
                                           :path "/usr/bin/greet"
                                           :run (lambda (p)
                                                  ;; stream を閉じると書いたものが送られる (stdout は閉じない)
                                                  (with-open-stream (out (cl-linux:guest-file-stream
                                                                          (cl-linux:process-stdout p)))
                                                    (format out "hello from Lisp in ~a~%" (cl-linux:process-dir p)))
                                                  0))))
  (cl-linux:machine-run m '("sh" "-c" "cd /tmp && greet | tr a-z A-Z") :output :string))
;; => "HELLO FROM LISP IN /TMP
;; ", NIL, 0
```

```lisp
;; ゲストのサーバに、ホストから Lisp の stream で通信し、そのポートをホストに公開する
(cl-linux:with-machine (m)
  (cl-linux:machine-run m '("sh" "-c" "nc -lk -p 8080 -e sh -c 'read l; echo \"guest heard: $l\"' &"))
  (cl-linux:machine-wait-for m "tcp" "127.0.0.1:8080" :timeout 10)
  (cl-linux:with-guest-connection (c m "tcp" "127.0.0.1:8080")
    (format c "hello~%")
    (finish-output c)
    (read-line c))                      ; => "guest heard: hello"
  (cl-linux:with-published-port (p m "tcp" "127.0.0.1:0" "127.0.0.1:8080")
    (cl-linux:published-port-port p)))  ; `echo hi | nc 127.0.0.1 <port>` でゲストに届く
```

**開発の初期段階。** API は変わる。

## できること

- マシン: 起動と停止、メモリの大きさ、ディスクイメージ (erofs / ext4 のディストリビューション)、プログラムの既定の
  環境変数・作業ディレクトリ・ユーザ、実行時間と出力の上限。
- プログラム:
  - `machine-run`: `uiop:run-program` に似た使い方。出力は文字列・行・octets で返すか、stream に出す。0 以外の終了コードは
    `exit-error` を signal し、restart `continue`・`use-value`・`retry` を選べる。
  - `machine-exec`: 結果を構造体で返す。go-linux の Exec に相当。
  - `machine-command` / `cmd-*`: Go の os/exec の Cmd に相当。パイプ、標準入出力につながる Lisp の stream、シグナル、Stop、端末。
- 接続: `machine-dial` はゲストのアドレスへの Lisp の stream を返す (tcp、unix。udp は `datagram-send` /
  `datagram-receive`)。`machine-wait-for` はゲストのサーバを待つ。`machine-publish` はゲストのアドレスをホストに
  公開する (`docker run -p` と同じ)。どれもマシンにネットワークがなくても使える。
- 対話的に使う: `machine-shell` はゲストのシェルを、この Lisp の端末で動かす。ゲストにも端末を付ける
  (`docker run -t` と同じ)。エディタの REPL では、REPL の stream で 1 行ずつ動かす。`run-console` はカーネルを
  この端末の上で起動する (`Ctrl-]` で抜ける)。`machine-console-input` はマシンのコンソールに入力を送る。
- Lisp らしい書き方: `with-machine`・`with-host-dir`・`with-machine-fs`・`with-guest-file`・`with-open-guest-file` は、
  本体を正常に抜けてもエラーなどで抜けても、開いたものを必ず閉じる。ライブラリのオブジェクトは REPL で中身が分かる形で表示される。
- ファイルの出し入れ: `machine-copy-to` / `machine-copy-from` (tar、docker cp と同じ)。
- マウント: ホストのディレクトリ (`open-host-dir`。ホストは macOS のみ) や `fs-*` のメソッドを持つ Lisp のオブジェクトを、
  ゲストの任意のパスにマウントする (`new-machine :mounts`、9P)。ゲストは `..` でもシンボリックリンクでもホストのディレクトリの
  外へ出られない。
- Lisp 関数で作るゲストのプログラム (以下「ホスト側プログラム」): ホストの Lisp の関数を、ゲストの任意のパスにある
  プログラムとして動かす (`new-machine :programs`、`make-program`)。関数はゲストのプロセス (`process-*`) を受け取り、
  引数・環境・標準入出力と、ゲストのファイル・子プロセス・パイプ・接続を、呼び出したゲストのプロセスの権限で扱う。
- ホストからゲストのファイル: `machine-fs` が `fs-*` のメソッドを持つオブジェクトを返す。ゲストのファイルをその場で、
  root として読み書きする。
- 速さ: ゲストのベンチマークは go-linux (JIT なし) の 1.1〜1.4 倍の時間。
- JIT (`new-machine :jit t`、go-linux の `RegionJIT`):
  - 仕組み: カーネルの中でゲストのコードを実行するインタプリタが、頻繁に実行されるコード (ホットコード) を小さな wasm の
    モジュールにして渡してくる。それをカーネルと同じ変換器と SBCL の `compile` で、ゲストを止めずに別のスレッドで
    コンパイルする。`machine-jit-stats` で統計が見られる。
  - 速さ: コンパイルの後は、shell のループ 1.8 倍、`sort` 1.9 倍、`sha256sum` 5 倍の速さ。コンパイル中の 1 回目も、
    JIT なしより速い。
  - キャッシュ: コンパイルしたモジュールは、同じプロセスの次のマシンでも使う。ディスク (カーネルのコンパイル結果の隣) にも
    置き、次のプロセスでも使う。`scripts/build-core.lisp` で作るコアにも入る。ただし kwemu のモジュールは起動ごとに変わる
    アドレスを含むので、今のところキャッシュはあまりヒットしない。
  - GC とメモリ: 1 回のコンパイルで数十 MB のガベージが出るため、このマシンが動く間は GC の間隔を広げる
    (`bytes-consed-between-gcs` をヒープの 1/4、最大 1 GiB に。終わったら戻す)。同時にコンパイルする数はヒープの空きで
    決める (384 MB ごとに 1 本、最大 4 本)。

まだないもの: ゲスト自身のネットワーク (外への通信)、Linux ホストでのホストのディレクトリ、OCI イメージ、スナップショット、ゲストのコードを直接変換する JIT (go-linux の `BasicBlockJIT`)。

## 必要なもの

- SBCL (2.6 で動作確認済み)。ほかの処理系では動かない。
- カーネル: go-linux が使う unkernel の `unkernel-up.wasm`。このリポジトリには入っていない。環境変数
  `UNKERNEL_WASM` でそのパスを指す。
- (`machine-copy-to` / `machine-copy-from`、ホスト側プログラム、`machine-fs` を使うなら) go-linux のゲスト側のプログラム
  `internal/hostprog/guest.linux-arm64`。環境変数 `GO_LINUX_GUEST_END` でそのパスを指す。

カーネルの関数は初めて使われたときに変換・コンパイルし、利用者のキャッシュ (`~/.cache/cl-linux/kernel/`、
カーネルと変換器の版ごと) に置く。最初の起動は数分かかり、2回目からは速い。置き場所は `CL_LINUX_CACHE` で変えられる。

## インストール

Roswell:

```sh
ros install kawakami-o3/cl-linux
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux uname -a
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux -t sh     # ゲストのシェルをこの端末で
UNKERNEL_WASM=/path/to/unkernel-up.wasm cl-linux console   # カーネルのコンソール。Ctrl-] で抜ける
```

Quicklisp (`local-projects` に置く):

```sh
git clone https://github.com/kawakami-o3/cl-linux ~/quicklisp/local-projects/cl-linux
```

```lisp
(ql:quickload :cl-linux)
```

## ファイル構成

| パス | 内容 |
|---|---|
| `cl-linux.asd` | システムの定義 |
| `src/wasm.lisp` `translate.lisp` `rt.lisp` | wasm の読み込みと Common Lisp のコードへの変換、実行時のヘルパー |
| `src/host.lisp` | カーネルのホスト (WASI の import、カーネルタスクのスレッド、割り込み、ブロックデバイス、vsock のデバイス) |
| `src/jit.lisp` | カーネルの JIT のホスト側 (go-linux の `internal/kernel/jit.go`) |
| `src/vsock.lisp` `session.lisp` | vsock とセッション (go-linux の `internal/vsock`、`internal/session` と同じプロトコル) |
| `src/linux.lisp` `tar.lisp` | 公開 API と tar |
| `src/p9.lisp` `hostfs.lisp` | 9P2000.L のファイルサーバ、ホストのディレクトリ、`fs-*` のファイルシステムとマウント (go-linux の `internal/p9`、`internal/hostfs`、`mount.go`) |
| `src/hostprog.lisp` | ホスト側プログラムと `machine-fs` (go-linux の `internal/hostprog`、`program.go`、`fs.go`) |
| `src/connect.lisp` | ゲストのサーバへの接続と、公開したポート (go-linux の `forward.go`、`ready.go`) |
| `src/console.lisp` | ゲストのプログラムやカーネルのコンソールを、この端末か REPL で動かす (go-linux の `golinux run -t`、`golinux console`) |
| `src/stream.lisp` `api.lisp` | ライブラリ内部の通信路を Lisp の stream として扱う部分と、Lisp らしく使うための API (`with-*`、`machine-run`) |
| `tests/` | テスト (go-linux の同名のテストと同じ内容を検証する) |
| `bench/` | ベンチマーク |
| `scripts/` | 開発用: リポジトリから読み込む、コアを作る、コンソールで起動する |
| `tools/` | テスト用の道具 (Go) |
| `roswell/` | Roswell のスクリプト (`cl-linux` コマンド) |

## テスト

```sh
export UNKERNEL_WASM=/path/to/unkernel-up.wasm
# カーネルを起動しないもの
sbcl --non-interactive --load scripts/load.lisp --load tests/translate-test.lisp  # 変換器。UNKERNEL_WASM があればカーネルの全部の関数も
sbcl --non-interactive --load scripts/load.lisp --load tests/vsock-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/session-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/block-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/tar-test.lisp      # go が必要
sbcl --non-interactive --load scripts/load.lisp --load tests/p9-test.lisp
sbcl --non-interactive --load scripts/load.lisp --load tests/hostfs-test.lisp
GO_LINUX_GUEST_END=... sbcl --non-interactive --load scripts/load.lisp --load tests/hostprog-test.lisp
# ゲストでプログラムを動かす
EXEC_TEST=base sbcl --non-interactive --load scripts/load.lisp --load tests/exec-test.lisp
# 公開 API (マシン、Cmd、Exec、コピー、端末、マウント、ホスト側プログラム、machine-fs)。コピー、ホスト側プログラム、
# machine-fs には GO_LINUX_GUEST_END が必要。LINUX_TEST=exec,copy,mount,program,fs,api,connect,console,robust,jit でグループを選ぶ (console の端末のテストは疑似端末が必要で、開けない環境ではスキップする)。LINUX_TEST_IMAGE=alpine.erofs でディストリビューションのイメージのテストも動く。
sbcl --non-interactive --load scripts/load.lisp --load tests/linux-test.lisp
```

キャッシュの関数を読み込んだコアを作ると、起動が速くなる:

```sh
CORE_OUT=kernel.core sbcl --non-interactive --load scripts/load.lisp --load scripts/build-core.lisp
EXEC_TEST=base sbcl --core kernel.core --non-interactive --load tests/exec-test.lisp
```

## ライセンス

次のどちらかを選んで使える。

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE))
- MIT License ([LICENSE-MIT](LICENSE-MIT))

このリポジトリへの貢献は、特に断りがない限り、上の二つのライセンスの下で出されたものとする。

go-linux のライセンスと、同梱しないもの (カーネルは GPL-2.0-or-later) の扱いは
[THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md) にある。
