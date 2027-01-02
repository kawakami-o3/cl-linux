#!/bin/sh
# Run the tests, each file in a process and with a temporary directory of its own.
#
#   sh tests/run.sh [NAME...]      # units, linux or direct (all three without a name), or single tests: hostfs, linux-net, direct-net, ...
#                                  # or cpus: some of them on four processors, with the kernel that UNKERNEL_SMP_WASM names
#
# JOBS       how many run at once (2)
# LOGS       where their output goes ($TMPDIR/cl-linux-tests)
# TEST_CORE  a core with the kernel's functions loaded, which most boot faster with (docs/development.md)
# SKIPS=any  don't look at how many tests were skipped: where no pseudo-terminal can be opened
#
# Needs what docs/development.md says. A test has passed if it ends with 0, has no line FAIL, has its last line, which says that
# all passed, and skipped as many as it should here: a file cut short ends with 0 as well.
cd "$(dirname "$0")/.." || exit 2
export LOGS="${LOGS:-${TMPDIR:-/tmp}/cl-linux-tests}"

units="smoke translate state pack vsock session block net tar p9 hostfs hostprog fetch netrule image dns nettcp netudp netsock exec exec-image oci command"
# The groups of linux-test.lisp, in parts that take about as long
groups() {
  case $1 in
  a) echo terminal,console,erofs,container,exec,cmd,copy,new,stop,signal,image,api ;;
  b) echo fs,mount,connect,lifecycle,many,cpus ;;
  c) echo program,robust,direct,join ;;
  d) echo snapshot,snapfile,net ;;
  j) echo jit ;;
  *) echo "$1" ;;
  esac
}
linux="linux-a linux-b linux-c linux-d linux-j"
direct="direct direct-a direct-b direct-c direct-d"
cpus="cpus-translate cpus-a cpus-b cpus-c"

# How many tests NAME skips where all that can run does
skips() {
  case $1-$(uname -s) in
  hostfs-Darwin) echo 1 ;;      # a name that is not UTF-8: APFS has none
  # Snapshots of several processors, and :jit :direct on them, are still to come
  cpus-a-*) echo 1 ;;
  cpus-b-*) echo 4 ;;
  cpus-c-*) echo 4 ;;
  *) echo 0 ;;
  esac
}

# In place of the (sub)shell that calls it, so that a signal to that reaches it
run_sbcl() { exec sbcl ${core:+--core "$core"} --noinform --non-interactive --no-userinit --load scripts/load.lisp "$@"; }

one() {
  name=$1 file=$1 limit=900 core=$TEST_CORE libraries=
  log=$LOGS/$name.log
  TMPDIR=$LOGS/tmp-$name; export TMPDIR
  mkdir -p "$TMPDIR"
  # What would leave something out
  unset LINUX_TEST LINUX_TEST_JIT EXEC_TEST BOOT_DISKS OCI_TEST COMMAND_TEST COMMAND_TEST_CASE HOSTFS_TEST DIRECT_TEST_CASES
  case $name in
  exec-image) file=exec; export EXEC_TEST=image BOOT_DISKS="$LINUX_TEST_IMAGE" ;;
  linux-*) file=linux; LINUX_TEST=$(groups "${name#linux-}"); export LINUX_TEST ;;
  cpus-*)
    [ -f "$UNKERNEL_SMP_WASM" ] || { echo "FAILED $name: UNKERNEL_SMP_WASM has to name unkernel-smp.wasm"; return 1; }
    export UNKERNEL_WASM="$UNKERNEL_SMP_WASM"; core= limit=1500 # much is still to be compiled
    case $name in
    cpus-translate) file=translate ;;
    *) file=linux; LINUX_TEST=$(groups "${name#cpus-}"); export LINUX_TEST TEST_CPUS="${TEST_CPUS:-4}" ;;
    esac ;;
  direct-*) file=linux; LINUX_TEST=$(groups "${name#direct-}"); export LINUX_TEST LINUX_TEST_JIT=direct ;;
  oci | command) libraries='(asdf:load-system "cl-linux/oci-zstd")' ;;
  # Of the loading and compiling itself
  smoke | pack | state | translate | fetch) core= ;;
  esac
  file=tests/$file-test.lisp; [ "$name" = smoke ] && file=tests/smoke.lisp
  [ -f "$file" ] || { echo "$name: there is no $file"; return 1; }
  start=$(date +%s)
  if [ -n "$libraries" ]; then set -- --eval "$libraries" --load "$file"; else set -- --load "$file"; fi
  run_sbcl "$@" > "$log" 2>&1 < /dev/null &
  pid=$!
  # No program `timeout` on macOS
  (i=0; while [ $i -lt $limit ] && kill -0 $pid 2>/dev/null; do sleep 1; i=$((i + 1)); done
   kill -0 $pid 2>/dev/null && { echo "FAIL: stopped after $limit s" >> "$log"; kill -KILL $pid; }) 2>/dev/null &
  watch=$!
  wait $pid; code=$?
  { kill $watch && wait $watch; } 2>/dev/null
  why=
  [ $code -eq 0 ] || why="exit code $code"
  # linux-test.lisp leaves some checks out without it
  [ -n "$LINUX_TEST_IMAGE" ] || [ "$SKIPS" = any ] || why="$why; LINUX_TEST_IMAGE is not set"
  grep -aq '^FAIL' "$log" && why="$why; failures"
  last=$(grep -aE '^([a-z0-9]+: [0-9]+/[0-9]+ passed|[0-9]+ checks, [0-9]+ failed|[0-9]+ failure\(s\))' "$log" | tail -1)
  case $last in
  '') why="$why; did not come to its end" ;;
  *passed*) echo "$last" | awk -F'[ /]' '{ exit !($2 == $3 && $2 > 0) }' || why="$why; not all passed" ;;
  *', 0 failed' | '0 failure(s)') ;;
  *) why="$why; not all passed" ;;
  esac
  skipped=$(grep -ac '^skip' "$log")
  [ "$SKIPS" = any ] || [ "$skipped" -eq "$(skips "$name")" ] || why="$why; $skipped skipped, not $(skips "$name")"
  echo "$([ -z "$why" ] && echo ok || echo FAILED) $name ($(($(date +%s) - start)) s): ${last:-no last line}$([ "$skipped" -gt 0 ] && echo " [$skipped skipped]")${why:+ -- ${why#; }}"
  if [ -n "$why" ]; then
    grep -a '^FAIL\|^skip' "$log" | cut -c1-400
    echo "--- the end of $log"; tail -n 25 "$log" | cut -c1-400; echo "---"
    return 1
  fi
}

# Every file, and every group of linux-test.lisp, is in a part
complete() {
  bad=0
  for f in tests/*-test.lisp; do
    n=$(basename "$f" -test.lisp)
    case " $units linux direct " in *" $n "*) ;; *) echo "$f is in no part of tests/run.sh"; bad=1 ;; esac
  done
  for p in a b c d; do
    case " $linux $direct " in *" linux-$p "*" direct-$p "*) ;; *) echo "the part $p of linux-test.lisp does not run with and without :direct"; bad=1 ;; esac
  done
  all=,$(for p in $linux; do groups "${p#linux-}"; done | tr '\n' ',')
  for g in direct $(tr '\n' ' ' < tests/linux-test.lisp | grep -oE '\(deftest [^ ()]+ +"[^"]+"' | sed -E 's/.*"(.*)"/\1/' | sort -u); do
    case $all in *",$g,"*) ;; *) echo "the group $g of linux-test.lisp is in no part of tests/run.sh"; bad=1 ;; esac
  done
  return $bad
}

if [ "$1" = --one ]; then one "$2"; exit; fi

complete || exit 1
mkdir -p "$LOGS"
names=
for p in "${@:-all}"; do
  case $p in
  all) names="$names $units $linux $direct" ;;
  units) names="$names $units" ;;
  linux) names="$names $linux" ;;
  direct) names="$names $direct" ;;
  cpus) names="$names $cpus" ;;
  *) names="$names $p" ;;
  esac
done
[ -n "$(echo $names)" ] || { echo "no test is named" >&2; exit 2; }
# Compile what is loaded first: processes that start together would all do so, over each other
core=
(run_sbcl) > "$LOGS/load.log" 2>&1 < /dev/null || { tail -n 40 "$LOGS/load.log"; exit 1; }
case " $names " in *" oci "* | *" command "*)
  (run_sbcl --eval '(asdf:load-system "cl-linux/oci-zstd")' --eval '(asdf:load-system "cl-linux/command")') > "$LOGS/libraries.log" 2>&1 < /dev/null ||
    { tail -n 40 "$LOGS/libraries.log"; exit 1; } ;;
esac
if echo $names | tr ' ' '\n' | xargs -n 1 -P "${JOBS:-2}" sh tests/run.sh --one; then echo "all passed"; else echo "NOT all passed"; exit 1; fi
