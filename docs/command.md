# The command `cl-linux`

`ros install kawakami-o3/cl-linux` installs it. It needs [two files](#the-kernel-and-the-guests-program) that it does not contain,
and asks whether to fetch them when they are missing.

The first run compiles the part of the kernel that most programs need, which takes 10 to 15 seconds (M3 Max) to about a minute (three processors) on half of the processors (`CL_LINUX_JOBS`
sets another number of them). Other parts are compiled when they are first used; `[compile ...]` lines on standard error show the large ones.

## The kernel and the guest's program

```sh
cl-linux fetch                                                    # says what is missing, and asks
cl-linux fetch -y                                                 # does not ask: for scripts
```

| File | From | License | Size |
|---|---|---|---|
| The Linux kernel | [unkernel](https://github.com/pithings/unkernel)'s release base-v270102-4e37c25, `unkernel-up.wasm` | GPL-2.0-only | 13.4 MB |
| The program in the guest, for containers' images | [go-linux](https://github.com/goccy/go-linux) v0.2.0, `internal/hostprog/guest.linux-arm64` | MIT | 2.7 MB |

- The other commands ask as well, on a terminal, when they need one that is missing. Without a terminal they fail, and fetch nothing.
- `curl` fetches them, by https alone; it uses the proxy that `https_proxy` names, and sends nothing about this computer but `curl`'s usual headers.
  A file whose SHA-256 is not the expected one is not kept.
- They are kept in `~/.cache/cl-linux/parts/` (`$XDG_CACHE_HOME`; `CL_LINUX_CACHE` does not move them). Nothing is fetched again while they are there.
- A new version of cl-linux may need others. It asks again then, and compiles the kernel again; where there is no terminal, run `cl-linux fetch -y`
  after an update. What older versions used stays, and can be deleted: in `~/.cache/cl-linux`, the files of `parts/` with another version than the table
  above has, and in `kernel/` (or `CL_LINUX_CACHE`) the directories whose names do not begin with `6e46b60e8f7012786c4c6af92385f59c-v8`, which are
  of other kernels and versions.
- The environment variables `UNKERNEL_WASM` and `GO_LINUX_GUEST_END` name files of your own, which are used instead. One that is not there is an error. With a kernel other than
  the one above, the faults that cl-linux [corrects](development.md#how-it-fits-together) as it translates are left in, and it says so on standard error.
  If `UNKERNEL_WASM` still names the kernel of an older version of cl-linux, unset it.

## Programs of the guest

```sh
cl-linux uname -a
cl-linux -t sh                                                    # a shell on this terminal; Ctrl-] kills it
cl-linux --allow example.com:80 wget -qO- http://example.com/     # a host that it may reach
cl-linux --image alpine.erofs --memory 512 --timeout 60 -- cat /etc/os-release
cl-linux console                                                  # the kernel's console; Ctrl-] leaves
```

The program's output is written once it has ended, but for `-t`. The exit code is the program's, or 128 and the number of the signal that
ended it; 2 for wrong usage and 1 for what fails otherwise. `console` ends with 124 at its `--timeout`.

## Containers' images

```sh
cl-linux run redis:7-alpine redis-server --version
cl-linux run -it alpine:3.22                                      # a shell
cl-linux run -p 8080:80 -v ./site:/usr/share/nginx/html:ro nginx:alpine
cl-linux run -e KEY=VALUE -w /work -v .:/work debian:stable-slim ls
cl-linux run redis.tar                                            # of docker save, or a file that cl-linux save made
cl-linux pull alpine:3.22                                         # gets what the name means now
cl-linux images
cl-linux rmi alpine:3.22
cl-linux save -o alpine.img alpine:3.22                           # one file that machines run on: new-machine's :image
```

These need the libraries of `cl-linux/oci`, which Quicklisp fetches when one of them is used for the first time, and the program `curl`. For layers
compressed with zstd, zstd-pure has to be where ASDF finds it.

Options of `run`, which go before the image. What is behind the image is the program's:

| Option | |
|---|---|
| `-p [HOST:]HOSTPORT:PORT[/udp]` | A port of this computer that leads to one of the program's. HOST is an IPv4 address, 127.0.0.1 unless given; HOSTPORT 0 is one that is free. Which it is, is written to standard error |
| `-v DIR:PATH[:ro]` | A directory of this computer at PATH. It is made if it is not there. DIR begins with `/`, `.` or `..`: there are no named volumes. The program can change what is there unless `:ro` is given: [do not give it `/`](guide.md#mounts) |
| `-e NAME=VALUE` | The environment; `-e NAME` passes this process's value on |
| `-w DIR` `-u USER` | The program's directory and user |
| `--entrypoint PROGRAM` | Instead of the image's; the image's default arguments are left out too |
| `-t` | A terminal, and this terminal's keys |
| `-i` | Nothing: the program always gets the standard input |
| `-m MIB` | The machine's memory, 512 unless given |
| `--allow` `--allow-private` | What the program may reach: [nothing](guide.md#the-guests-network), unless given |
| `--jit on` `--jit direct` | A [JIT](jit.md) |

What differs from docker:

- Each `run` is a machine of its own, which is gone with its files when the program ends (`docker run --rm`).
- A program has no network unless `--allow` gives it one.
- Of an image that the cache has, no registry is asked, as with docker. An image is an archive or a layout if its name is that of a file, or is written as a path (`./name`).
- `images` shows the cache in `~/.cache/cl-linux/images/` (`$XDG_CACHE_HOME`).

### Signals and exit codes

- Ctrl-C and SIGTERM stop the program as `docker stop` does: it gets the image's stop signal and, if it has not ended ten seconds later, or at
  a second signal, SIGKILL. A third one ends `cl-linux` at once. With `-t`, Ctrl-C is a key of the program's.
- `cl-linux [options] PROGRAM` and `cl-linux console` end at once at Ctrl-C (which is the guest's on a terminal) or SIGTERM, with 128 and the signal's
  number, and the machine with them.
- Before the program runs, and in the other commands, a signal (once `cl-linux` itself has loaded) ends the command with 128 and the signal's number, and leaves no half-made files.
- `run` ends with the program's exit code, or 128 and the number of the signal that ended it; 125 if it could not run it, 2 for wrong usage and 141
  if nobody reads the output any more. The other commands end with 1 if they fail.
- A program of the guest that is called as one of these commands is run by `cl-linux -- run`.

## Executables

```sh
cl-linux bundle -o hello alpine:3.22 echo hello
./hello                                                           # hello
./hello uname -a                                                  # other arguments than those it was made with
cl-linux bundle -o serve -p 8080:80 -v ./site:/usr/share/nginx/html:ro nginx:alpine
cl-linux bundle -o cl-linux-bin                                   # this command itself
```

`bundle -o FILE [options] IMAGE [ARG...]` makes an executable that does what `cl-linux run [options] IMAGE [ARG...]` would. It holds the kernel, the image and SBCL, and
needs no files of these, no Roswell and no cache. Without an image it is the command, which starts faster than by Roswell. Making one takes some ten seconds, and 10 to 15 more if the kernel has not run on this computer yet.

- All arguments of the executable are the program's; if there are any, they replace ARG... It has no options of its own.
- The options are read at each start: `-v ./site:...` is a directory where it is started, `-e NAME` has the value of that time.
- It runs on the operating system and processor that it was made on; on Linux, with a glibc no older than SBCL needs there. One made with Homebrew's SBCL needs Homebrew's `zstd` there too; one made with Roswell's does not.
- What the kernel compiled on this computer so far is in it. Functions that are used for the first time are compiled as they are needed, and kept in the user's cache if that can be written to.
- On macOS it cannot be signed, as is so for all of SBCL's executables.
- Values of `-e NAME=VALUE` are in it, for all who have the file, and paths of the computer that it was made on.
- Who gives it to others gives them the Linux kernel (GPL-2.0-only) and the image's programs, whose licenses apply.

One of alpine:3.22 (an image of 8.6 MB) has 33 to 38 MB and prints a file in 0.2 seconds from start to end, on an M3 Max.
