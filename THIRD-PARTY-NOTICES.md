# 第三者のソフトウェア

cl-linux のホスト (カーネルの import、vsock、セッション、公開 API) は、go-linux の設計と取り決めに沿って
書き直したもの。go-linux のライセンスを以下に示す。

## go-linux (https://github.com/goccy/go-linux)

```
MIT License

Copyright (c) 2026 Masaaki Goshima

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

## 同梱しないもの

- **カーネル** (unkernel の `unkernel-up.wasm`、GPL-2.0-or-later): このリポジトリには入っていない。利用者が用意し、
  実行時に Common Lisp へ翻訳する。翻訳したもの (キャッシュの `.lisp` と `.fasl`) とそれを読み込んだコアは
  カーネルから作られたものなので、配るなら GPL-2.0-or-later の条件に従う。
- **go-linux のゲスト側のプログラム** (`internal/hostprog/guest.linux-arm64`、MIT): `CopyTo` / `CopyFrom` がゲストに
  入れて使う。このリポジトリには入っていない (環境変数 `GO_LINUX_GUEST_END` でパスを渡す)。
