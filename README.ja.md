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

**開発の初期段階。** API は変わる。

## できること

- マシンごとに、メモリの大きさ、ディスクイメージ、環境変数、制限を指定する。1 つのプロセスで[何台でも同時に動かせる](docs/guide.md#several-machines)
- ゲストでプログラムを動かす (`uiop:run-program` や Go の os/exec に似た使い方)
- ホストのディレクトリや、Lisp で書いたファイルシステムをゲストにマウントする
- Lisp の関数を、ゲストのプログラムとして動かす
- ファイルを出し入れする。ゲストのファイルをその場で読み書きする
- ゲストのサーバに Lisp の stream で接続する。そのポートをホストに公開する
- 許した相手 (名前、番地、port、または Lisp の関数で決める) にだけ、ゲストから外へ通信させる
- マシンどうしが、互いのサーバに名前で接続する (Docker のネットワークのように)。Lisp の関数もサーバとして加われる: [ガイド](docs/guide.md#a-network-of-machines)
- ゲストのシェルやカーネルのコンソールを、手元の端末で使う
- レジストリから取得した、または `docker save` で書き出したコンテナのイメージを、Docker なしで動かす: [ガイド](docs/guide.md#containers-images)
- 動いているマシンを、プログラムごと保存する。復元は起動よりずっと速く、別のプロセスでもできる
- ゲストのプログラムを速くする JIT (任意): `:jit t`、または `:jit :direct` (実験的)
- カーネルとコンテナのイメージを 1 つにまとめた実行ファイル: [`cl-linux bundle`](docs/command.md#executables)

## ドキュメント

詳しい説明は英語で書いている。

- [ガイド](docs/guide.md): 上の機能の使い方と例
- [コマンド `cl-linux`](docs/command.md): シェルからプログラムやコンテナのイメージを動かす
- [JIT](docs/jit.md): どれを選ぶか、どのくらい速いか
- [2 つの Lisp と 1 つの階乗](examples/two-lisps/README.md): 例。ゲストで別の Lisp を動かす
- [開発](docs/development.md): ソースの構成、テスト、ベンチマーク

## 必要なもの

- arm64 の macOS か Linux。Linux は Debian 13 と Ubuntu 24.04 (glibc) で確認済み。
- SBCL (2.6 で動作確認済み)。ほかの処理系では動かない。
- `curl`。下のファイルと、コンテナのイメージの取得に使う。
- カーネル: go-linux v0.2.0 が使う unkernel (v0.3.0-261207-8a09fc1) の `unkernel-up.wasm`。マウントしたディレクトリの不具合は、この版のカーネルでだけ
  [直してある](docs/development.md#how-it-fits-together)。
- (コンテナのイメージ、コピー、Lisp の関数で作るゲストのプログラム、`machine-fs` を使うなら) go-linux のゲスト側のプログラム
  `internal/hostprog/guest.linux-arm64`。

後の 2 つは、このリポジトリには入っていない。コマンドは、初めて要るときに、取得するか (GitHub から 13.5 MB) を尋ねる。
先に取得しておくには `cl-linux fetch` か `(cl-linux:fetch-parts)` を使う ([詳しくは](docs/command.md#the-kernel-and-the-guests-program))。
自分で用意したファイルを使うなら、環境変数 `UNKERNEL_WASM` と `GO_LINUX_GUEST_END` でそのパスを指す。

カーネルの関数は初めて使われたときに変換・コンパイルし、利用者のキャッシュ (`~/.cache/cl-linux/kernel/`、
カーネル、変換器、SBCL の版ごと) に置く。これは最初の 1 回だけで、コマンドでは M3 Max で約 10 秒、CPU が 3〜4 個の環境では 1 分ほどかかる。Lisp からは、
先に `(cl-linux:compile-kernel)` を呼ばなければ約 1 分かかる。2 回目からは速い。置き場所は `CL_LINUX_CACHE` で変えられる (その下も同じように分かれる)。

## インストール

[Roswell](https://github.com/roswell/roswell/wiki/Installation): `brew install roswell` で入る。Linux では、[リリース](https://github.com/roswell/roswell/releases)の
書庫を展開して `make install`。`git` が要る。Linux ではほかに `bzip2` と `make` も。

```sh
ros install kawakami-o3/cl-linux
export PATH="$HOME/.roswell/bin:$PATH"   # Roswell がコマンドを置く所
cl-linux uname -a              # 最初に、足りないものを取得するかを尋ねる
cl-linux -t sh                 # ゲストのシェルをこの端末で
cl-linux --allow example.com wget -qO- http://example.com/   # 許した相手にだけ通信
cl-linux console               # カーネルのコンソール。Ctrl-] で抜ける
cl-linux run -it alpine:3.22   # コンテナのイメージ
cl-linux bundle -o cl-linux-app alpine:3.22   # その実行ファイル。カーネルのファイルも SBCL も要らない
```

Quicklisp (`local-projects` に置く):

```sh
git clone https://github.com/kawakami-o3/cl-linux ~/quicklisp/local-projects/cl-linux
```

```lisp
(ql:quickload :cl-linux)
(ql:quickload :cl-linux/oci)   ; コンテナのイメージを使うとき。ライブラリが要る (cl-linux だけなら要らない)
```

## ライセンス

次のどちらかを選んで使える。

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE))
- MIT License ([LICENSE-MIT](LICENSE-MIT))

このリポジトリへの貢献は、特に断りがない限り、上の二つのライセンスの下で出されたものとする。

go-linux のライセンスと、同梱しないもの (カーネルは GPL-2.0-only) の扱いは
[THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md) にある。
