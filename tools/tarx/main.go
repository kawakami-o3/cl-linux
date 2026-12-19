// tarx is the counterpart for the tar.lisp tests: it writes (gen) and reads (list) with Go's archive/tar.
//
//	go run ./tools/tarx gen out.tar   # build an archive with long names, PAX, GNU, large uids, etc.
//	go run ./tools/tarx list in.tar   # write one line per entry (same format as tar-test.lisp)
package main

import (
	"archive/tar"
	"fmt"
	"io"
	"os"
	"strings"
	"time"
)

func main() {
	switch os.Args[1] {
	case "gen":
		gen(os.Args[2])
	case "list":
		list(os.Args[2])
	}
}

func gen(path string) {
	f, err := os.Create(path)
	check(err)
	w := tar.NewWriter(f)
	long := strings.Repeat("d/", 70) + "file"
	add := func(h tar.Header, content string) {
		h.Size = int64(len(content))
		if h.Typeflag != tar.TypeReg {
			h.Size = 0
		}
		check(w.WriteHeader(&h))
		_, err := w.Write([]byte(content))
		check(err)
	}
	mt := time.Unix(1700000000, 0)
	add(tar.Header{Typeflag: tar.TypeDir, Name: "conf/", Mode: 0o750, ModTime: mt}, "")
	add(tar.Header{Typeflag: tar.TypeReg, Name: "conf/app.ini", Mode: 0o640, Uid: 1000, Gid: 1000, ModTime: mt, Uname: "user", Gname: "users"}, "key = value\n")
	add(tar.Header{Typeflag: tar.TypeSymlink, Name: "conf/current", Linkname: "app.ini", Mode: 0o777, ModTime: mt}, "")
	add(tar.Header{Typeflag: tar.TypeLink, Name: "conf/same", Linkname: "conf/app.ini", Mode: 0o644, ModTime: mt}, "")
	add(tar.Header{Typeflag: tar.TypeReg, Name: long, Mode: 0o4755, ModTime: mt}, "long\n")
	add(tar.Header{Typeflag: tar.TypeSymlink, Name: "ln", Linkname: strings.Repeat("t", 150), Mode: 0o777, ModTime: mt}, "")
	add(tar.Header{Typeflag: tar.TypeReg, Name: "日本語/ファイル", Mode: 0o644, Uid: 3000000, Gid: 5, ModTime: mt}, "ユニコード\n")
	add(tar.Header{Typeflag: tar.TypeReg, Name: "gnu", Mode: 0o600, ModTime: mt, Format: tar.FormatGNU, Uid: 1 << 30}, strings.Repeat("x", 1000))
	add(tar.Header{Typeflag: tar.TypeReg, Name: "empty", Mode: 0o644, ModTime: mt}, "")
	check(w.Close())
	check(f.Close())
}

func list(path string) {
	f, err := os.Open(path)
	check(err)
	r := tar.NewReader(f)
	for {
		h, err := r.Next()
		if err == io.EOF {
			return
		}
		check(err)
		b, err := io.ReadAll(r)
		check(err)
		fmt.Printf("%s|%c|%o|%d|%d|%d|%d|%s|%s|%s|%x\n", h.Name, h.Typeflag, h.Mode, h.Uid, h.Gid, len(b), h.ModTime.Unix(), h.Linkname, h.Uname, h.Gname, b)
	}
}

func check(err error) {
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}
