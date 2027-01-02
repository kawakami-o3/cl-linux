// Copied from go-linux v0.4.1 (internal/kernel/testdata/smpguest), with atomic_arm64.s; its license is in LICENSE.
// tests/linux-test.lisp builds and runs it.

// Command smpguest runs in the guest, on every CPU it has, the
// instructions whose meaning depends on the other CPUs: load and
// store-exclusive loops on shared words of each size, the LSE atomics,
// the barriers of message passing, and a store-release that a later
// load-acquire must not pass. It prints "ok" when every update arrived
// and no ordering was broken, and what went wrong otherwise.
package main

import (
	"fmt"
	"os"
	"runtime"
	"sync"
	"sync/atomic"
	"syscall"
	"unsafe"
)

func xadd64(p *uint64, d uint64)
func xadd32(p *uint32, d uint32)
func xadd16(p *uint16, d uint16)
func xadd8(p *uint8, d uint8)
func xaddPair(p *[2]uint64, d uint64)
func publish(data, flag *uint64, v uint64)
func observe(data, flag *uint64) (f, d uint64)
func callCode(code uintptr) uint64
func codeChanged(code uintptr)

func ldadd64(p *uint64, d uint64)
func ldadd32(p *uint32, d uint32)
func ldadd16(p *uint16, d uint16)
func ldadd8(p *uint8, d uint8)
func casAdd64(p *uint64, d uint64)
func casAdd8(p *uint8, d uint8)
func caspAdd(p *[2]uint64, d uint64)
func caspWAdd(p *[2]uint32, d uint32)
func setClear64(p *uint64, bit uint64) uint64
func setClear8(p *uint8, bit uint8) uint64
func eorTwice32(p *uint32, bit uint32) uint64
func swpLock(l *uint32)
func swpUnlock(l *uint32)
func umax64(p *uint64, v uint64)
func smin16(p *uint16, v uint16)
func storeLoad(x, y *uint64) uint64
func storeBarrierLoad(x, y *uint64) uint64

const rounds = 20000

func main() {
	threads := runtime.NumCPU()
	runtime.GOMAXPROCS(threads)
	var failed []string

	// Exclusive increments of one word of each size, by every thread.
	var c struct {
		w64 uint64
		w32 uint32
		w16 uint16
		w8  uint8
	}
	// An exclusive pair of X registers takes a 16-byte aligned address.
	buf := make([]uint64, 4)
	pair := (*[2]uint64)(unsafe.Add(unsafe.Pointer(&buf[0]), (16-uintptr(unsafe.Pointer(&buf[0]))%16)%16))
	var wg sync.WaitGroup
	for range threads {
		wg.Add(1)
		go func() {
			defer wg.Done()
			for range rounds {
				xadd64(&c.w64, 1)
				xadd32(&c.w32, 1)
				xadd16(&c.w16, 1)
				xadd8(&c.w8, 1)
				xaddPair(pair, 1)
			}
		}()
	}
	wg.Wait()
	want := uint64(threads * rounds)
	for _, got := range []struct {
		name      string
		got, want uint64
	}{
		{"64-bit", c.w64, want},
		{"32-bit", uint64(c.w32), want},
		{"16-bit", uint64(c.w16), want & 0xffff},
		{"8-bit", uint64(c.w8), want & 0xff},
		{"pair, low", pair[0], want},
		{"pair, high", pair[1], want},
	} {
		if got.got != got.want {
			failed = append(failed, fmt.Sprintf("%s exclusive increments: %d, want %d", got.name, got.got, got.want))
		}
	}

	failed = append(failed, lseAtomics(threads)...)

	// Message passing: a writer stores the data, then the flag, with a
	// barrier between; readers that see a flag must see its data.
	var data, flag uint64
	var late int
	var mu sync.Mutex
	done := make(chan struct{})
	for range threads - 1 {
		wg.Add(1)
		go func() {
			defer wg.Done()
			n := 0
			for {
				select {
				case <-done:
					mu.Lock()
					late += n
					mu.Unlock()
					return
				default:
				}
				if f, d := observe(&data, &flag); d < f {
					n++
				}
			}
		}()
	}
	for v := uint64(1); v <= rounds*10; v++ {
		publish(&data, &flag, v)
	}
	close(done)
	wg.Wait()
	if late != 0 {
		failed = append(failed, fmt.Sprintf("a flag was seen before its data %d times", late))
	}

	// Store buffering: each of two CPUs stores 1 to its word and then
	// loads the other's, ordered by a store-release and a load-acquire
	// or by a barrier between; the second of them in time must see the
	// first's store.
	if threads > 1 {
		for _, sb := range []struct {
			how string
			f   func(x, y *uint64) uint64
		}{{"a store-release and a load-acquire", storeLoad}, {"a barrier", storeBarrierLoad}} {
			if both, msg := storeBuffering(sb.f); msg != "" {
				failed = append(failed, msg)
			} else if both != 0 {
				failed = append(failed, fmt.Sprintf("a load passed an earlier store ordered by %s, on both CPUs %d times", sb.how, both))
			}
		}
	}

	// Code written on one CPU and run on another: the writer says the
	// code changed (IC IVAU), the runner synchronizes (ISB, in
	// callCode) and must run the new code.
	if threads > 1 {
		if msg := crossModifiedCode(); msg != "" {
			failed = append(failed, msg)
		}
	}

	if len(failed) != 0 {
		for _, f := range failed {
			fmt.Println(f)
		}
		os.Exit(1)
	}
	fmt.Println("ok", threads)
}

// lseAtomics runs the LSE atomics on shared memory from every thread at
// once, and returns what went wrong: an update lost, or an old value
// that another CPU's update should have changed.
func lseAtomics(threads int) []string {
	var failed []string
	var c struct {
		add64, cas64, max64 uint64
		bits64              uint64
		add32, eor32, lock  uint32
		add16, min16        uint16
		add8, cas8, bits8   uint8
	}
	buf := make([]uint64, 4)
	pair := (*[2]uint64)(unsafe.Add(unsafe.Pointer(&buf[0]), (16-uintptr(unsafe.Pointer(&buf[0]))%16)%16))
	// A CASP of W registers takes an 8-byte aligned address.
	var wpairWord uint64
	wpair := (*[2]uint32)(unsafe.Pointer(&wpairWord))
	var locked uint64 // under c.lock
	var bad atomic.Uint64
	var wg sync.WaitGroup
	for t := range threads {
		wg.Add(1)
		go func() {
			defer wg.Done()
			bit := uint64(1) << t
			for i := range rounds {
				ldadd64(&c.add64, 1)
				ldadd32(&c.add32, 1)
				ldadd16(&c.add16, 1)
				ldadd8(&c.add8, 1)
				casAdd64(&c.cas64, 1)
				casAdd8(&c.cas8, 1)
				caspAdd(pair, 1)
				caspWAdd(wpair, 1)
				if setClear64(&c.bits64, bit<<32) != 0 || eorTwice32(&c.eor32, uint32(bit)) != 0 {
					bad.Add(1)
				}
				if t < 8 && setClear8(&c.bits8, uint8(bit)) != 0 { // a bit of its own
					bad.Add(1)
				}
				swpLock(&c.lock)
				locked++
				swpUnlock(&c.lock)
				umax64(&c.max64, uint64(i*threads+t))
				smin16(&c.min16, uint16(-int16(i)))
			}
		}()
	}
	wg.Wait()
	want := uint64(threads * rounds)
	var minWant int16 = -(rounds - 1)
	for _, got := range []struct {
		name      string
		got, want uint64
	}{
		{"LDADD, 64-bit", c.add64, want},
		{"LDADD, 32-bit", uint64(c.add32), want},
		{"LDADD, 16-bit", uint64(c.add16), want & 0xffff},
		{"LDADD, 8-bit", uint64(c.add8), want & 0xff},
		{"CAS, 64-bit", c.cas64, want},
		{"CAS, 8-bit", uint64(c.cas8), want & 0xff},
		{"CASP, low", pair[0], want},
		{"CASP, high", pair[1], want},
		{"CASP of words, low", uint64(wpair[0]), want & 0xffffffff},
		{"CASP of words, high", uint64(wpair[1]), want & 0xffffffff},
		{"LDSET and LDCLR, 64-bit", c.bits64, 0},
		{"LDSET and LDCLR, 8-bit", uint64(c.bits8), 0},
		{"LDEOR, 32-bit", uint64(c.eor32), 0},
		{"SWP lock", locked, want},
		{"LDUMAX", c.max64, want - 1},
		{"LDSMIN", uint64(c.min16), uint64(uint16(minWant))},
	} {
		if got.got != got.want {
			failed = append(failed, fmt.Sprintf("%s: %d, want %d", got.name, got.got, got.want))
		}
	}
	if n := bad.Load(); n != 0 {
		failed = append(failed, fmt.Sprintf("LDSET, LDCLR or LDEOR returned a value without another CPU's update %d times", n))
	}
	return failed
}

// storeBuffering has CPU 0 and CPU 1 run f on fresh words, in step, and
// counts the times both loads saw no store; msg is what kept it from
// running.
func storeBuffering(f func(x, y *uint64) uint64) (both int, msg string) {
	const n = rounds
	xs, ys := make([]uint64, n), make([]uint64, n)
	var got [2][]uint64
	var at [2]atomic.Int64 // how far each side is
	errs := make(chan string, 2)
	var wg sync.WaitGroup
	for side := range 2 {
		got[side] = make([]uint64, n)
		wg.Add(1)
		go func() {
			defer wg.Done()
			if err := onCPU(side); err != nil {
				errs <- fmt.Sprintf("store buffering on CPU %d: %v", side, err)
				at[side].Store(-1)
				return
			}
			mine, theirs := xs, ys
			if side == 1 {
				mine, theirs = ys, xs
			}
			for i := range n {
				for {
					o := at[1-side].Load()
					if o < 0 {
						return
					}
					if o >= int64(i) {
						break
					}
				}
				got[side][i] = f(&mine[i], &theirs[i])
				at[side].Store(int64(i + 1))
			}
		}()
	}
	wg.Wait()
	select {
	case e := <-errs:
		return 0, e
	default:
	}
	for i := range n {
		if got[0][i] == 0 && got[1][i] == 0 {
			both++
		}
	}
	return both, ""
}

// onCPU runs the calling goroutine on CPU cpu alone.
func onCPU(cpu int) error {
	runtime.LockOSThread()
	var mask [16]uint64
	mask[cpu/64] = 1 << (cpu % 64)
	const sysSchedSetaffinity = 122 // arm64
	if _, _, errno := syscall.RawSyscall(sysSchedSetaffinity, 0, unsafe.Sizeof(mask), uintptr(unsafe.Pointer(&mask))); errno != 0 {
		return errno
	}
	return nil
}

// crossModifiedCode has CPU 1 run a function of two instructions (MOVZ
// x0, #v; RET) often enough to translate it, while CPU 0 rewrites its v,
// says so (codeChanged) and waits for CPU 1 to return the new value. A
// side that fails stores stop, which ends the other's waits.
func crossModifiedCode() string {
	mem, err := syscall.Mmap(-1, 0, 4096, syscall.PROT_READ|syscall.PROT_WRITE|syscall.PROT_EXEC, syscall.MAP_PRIVATE|syscall.MAP_ANON)
	if err != nil {
		return fmt.Sprintf("mmap of code: %v", err)
	}
	code := uintptr(unsafe.Pointer(&mem[0]))
	words := (*[2]uint32)(unsafe.Pointer(&mem[0]))
	movz := func(v uint32) uint32 { return 0xd2800000 | v<<5 }
	words[0], words[1] = movz(0), 0xd65f03c0 // RET
	codeChanged(code)
	const versions = 50
	const stop = ^uint32(0)
	var version atomic.Uint32 // the value the code returns now, or stop
	errs := make(chan string, 2)
	var wg sync.WaitGroup
	wg.Add(2)
	go func() { // the runner
		defer wg.Done()
		if err := onCPU(1); err != nil {
			errs <- fmt.Sprintf("runner on CPU 1: %v", err)
			version.Store(stop)
			return
		}
		for v := uint32(0); v < versions; v++ {
			for cur := version.Load(); cur != v; cur = version.Load() {
				if cur == stop {
					return
				}
			}
			// Run it as often as it takes to be translated.
			for range 100 {
				if got := callCode(code); got != uint64(v) {
					errs <- fmt.Sprintf("version %d of code changed on another CPU returned %d", v, got)
					version.Store(stop)
					return
				}
			}
			version.Store(v | 1<<31)
		}
	}()
	go func() { // the writer
		defer wg.Done()
		if err := onCPU(0); err != nil {
			errs <- fmt.Sprintf("writer on CPU 0: %v", err)
			version.Store(stop)
			return
		}
		for v := uint32(1); v < versions; v++ {
			for {
				cur := version.Load()
				if cur == stop {
					return
				}
				if cur == (v-1)|1<<31 {
					break
				}
			}
			words[0] = movz(v)
			codeChanged(code)
			version.Store(v)
		}
	}()
	wg.Wait()
	select {
	case e := <-errs:
		return e
	default:
		return ""
	}
}
