# The command `cl-linux`

`ros install kawakami-o3/cl-linux` installs it. It needs the environment variables `UNKERNEL_WASM` and, for containers' images,
`GO_LINUX_GUEST_END` ([requirements](../README.md#requirements)).

The first run compiles the kernel, which takes a minute or more; `[compile ...]` lines on standard error show how it goes. Later ones start in seconds.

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
| `-v DIR:PATH[:ro]` | A directory of this computer at PATH (on macOS). It is made if it is not there. DIR begins with `/`, `.` or `..`: there are no named volumes |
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
- Before the program runs, and in the other commands, a signal (once `cl-linux` itself has loaded) ends the command with 128 and the signal's number, and leaves no half-made files.
- `run` ends with the program's exit code, or 128 and the number of the signal that ended it; 125 if it could not run it, 2 for wrong usage and 141
  if nobody reads the output any more. The other commands end with 1 if they fail.
- A program of the guest that is called as one of these commands is run by `cl-linux -- run`.
