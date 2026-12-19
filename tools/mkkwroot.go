// For tests: builds a small distribution image (erofs, label kwroot).
// It uses go-linux's internal/erofs, so put it inside the go-linux source tree and run it:
//
//	mkdir -p go-linux/internal/erofs/mkkwroot
//	cp mkkwroot.go go-linux/internal/erofs/mkkwroot/main.go
//	cd go-linux && go run ./internal/erofs/mkkwroot OUT.erofs BIG.bin BUSYBOX_BIN_DIR
//
// BIG.bin is the file placed at /data/big.bin in the image (its sha256 is printed). BUSYBOX_BIN_DIR is the bin
// directory extracted from unkernel's initrd (the wasm custom section unkernel.initrd, a cpio archive)
// (aarch64 busybox and the applet links). The base /kw/layer has no shell, so the image needs one.
// mkkwroot builds a small test distro image (erofs labelled kwroot) for the CL prototype.
// usage: mkkwroot OUT.erofs BIGFILE
package main

import (
	"bytes"
	"crypto/sha256"
	"fmt"
	"io"
	"os"
	"time"

	"github.com/goccy/go-linux/internal/erofs"
)

func main() {
	out, err := os.Create(os.Args[1])
	check(err)
	b, err := erofs.NewBuilder(out)
	check(err)
	defer b.Close()
	t := time.Unix(1766102400, 0)
	file := func(mode uint32, data []byte) *erofs.Node {
		c, err := b.Content(bytes.NewReader(data), int64(len(data)), nil)
		check(err)
		return &erofs.Node{Mode: erofs.ModeRegular | mode, Mtime: t, Content: c}
	}
	dir := func(e map[string]*erofs.Node) *erofs.Node {
		return &erofs.Node{Mode: erofs.ModeDirectory | 0o755, Mtime: t, Entries: e}
	}
	big, err := os.Open(os.Args[2])
	check(err)
	st, _ := big.Stat()
	bc, err := b.Content(big, st.Size(), nil)
	check(err)
	h := sha256.New()
	big.Seek(0, 0)
	io.Copy(h, big)
	// /bin: busybox and its applet links, as in the directory given as the third argument
	binEntries := map[string]*erofs.Node{}
	bbDir := os.Args[3]
	ents, err := os.ReadDir(bbDir)
	check(err)
	for _, e := range ents {
		fi, err := os.Lstat(bbDir + "/" + e.Name())
		check(err)
		if fi.Mode()&os.ModeSymlink != 0 {
			tgt, err := os.Readlink(bbDir + "/" + e.Name())
			check(err)
			binEntries[e.Name()] = &erofs.Node{Mode: erofs.ModeSymlink | 0o777, Mtime: t, Target: tgt}
		} else if fi.Mode().IsRegular() {
			data, err := os.ReadFile(bbDir + "/" + e.Name())
			check(err)
			binEntries[e.Name()] = file(0o755, data)
		}
	}
	init := "#!/bin/sh\necho KWROOT-INIT: $(cat /etc/os-release | head -1)\nexec /bin/sh\n"
	root := dir(map[string]*erofs.Node{
		"bin":  dir(binEntries),
		"sbin": dir(map[string]*erofs.Node{"init": file(0o755, []byte(init))}),
		"etc":  dir(map[string]*erofs.Node{"os-release": file(0o644, []byte("NAME=\"cl-linux test distro\"\nID=cltest\n"))}),
		"usr": dir(map[string]*erofs.Node{"lib": dir(map[string]*erofs.Node{
			"kw-distro": file(0o644, []byte("cltest\n")),
			"kw-image":  file(0o644, []byte("cltest-1\n")),
		})}),
		"data": dir(map[string]*erofs.Node{"big.bin": {Mode: erofs.ModeRegular | 0o644, Mtime: t, Content: bc}}),
		"tmp": &erofs.Node{Mode: erofs.ModeDirectory | 0o1777, Mtime: t, Entries: map[string]*erofs.Node{}},
		"proc": dir(map[string]*erofs.Node{}), "sys": dir(map[string]*erofs.Node{}),
		"dev": dir(map[string]*erofs.Node{}), "run": dir(map[string]*erofs.Node{}),
	})
	size, err := b.Finish(root, "kwroot", t)
	check(err)
	// pad to a multiple of 512
	if size%512 != 0 {
		check(out.Truncate(size + 512 - size%512))
	}
	fmt.Printf("size=%d big.bin sha256=%x\n", size, h.Sum(nil))
}

func check(err error) {
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}
