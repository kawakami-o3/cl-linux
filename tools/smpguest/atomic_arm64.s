#include "textflag.h"

// func xadd64(p *uint64, d uint64)
TEXT ·xadd64(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	d+8(FP), R1
loop:
	LDAXR	(R0), R2
	ADD	R1, R2, R2
	STLXR	R2, (R0), R3
	CBNZ	R3, loop
	RET

// func xadd32(p *uint32, d uint32)
TEXT ·xadd32(SB), NOSPLIT, $0-12
	MOVD	p+0(FP), R0
	MOVWU	d+8(FP), R1
loop:
	LDAXRW	(R0), R2
	ADDW	R1, R2, R2
	STLXRW	R2, (R0), R3
	CBNZ	R3, loop
	RET

// func xadd16(p *uint16, d uint16)
TEXT ·xadd16(SB), NOSPLIT, $0-10
	MOVD	p+0(FP), R0
	MOVHU	d+8(FP), R1
loop:
	LDAXRH	(R0), R2
	ADDW	R1, R2, R2
	STLXRH	R2, (R0), R3
	CBNZ	R3, loop
	RET

// func xadd8(p *uint8, d uint8)
TEXT ·xadd8(SB), NOSPLIT, $0-9
	MOVD	p+0(FP), R0
	MOVBU	d+8(FP), R1
loop:
	LDAXRB	(R0), R2
	ADDW	R1, R2, R2
	STLXRB	R2, (R0), R3
	CBNZ	R3, loop
	RET

// func xaddPair(p *[2]uint64, d uint64): both words of a pair, as one.
TEXT ·xaddPair(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	d+8(FP), R1
loop:
	LDAXP	(R0), (R2, R3)
	ADD	R1, R2, R2
	ADD	R1, R3, R3
	STLXP	(R2, R3), (R0), R4
	CBNZ	R4, loop
	RET

// func publish(data, flag *uint64, v uint64): the data, a barrier, the flag.
TEXT ·publish(SB), NOSPLIT, $0-24
	MOVD	data+0(FP), R0
	MOVD	flag+8(FP), R1
	MOVD	v+16(FP), R2
	MOVD	R2, (R0)
	DMB	$0xb
	MOVD	R2, (R1)
	RET

// func observe(data, flag *uint64) (f, d uint64): the flag, a barrier, the data.
TEXT ·observe(SB), NOSPLIT, $0-32
	MOVD	data+0(FP), R0
	MOVD	flag+8(FP), R1
	MOVD	(R1), R2
	DMB	$0xb
	MOVD	(R0), R3
	MOVD	R2, f+16(FP)
	MOVD	R3, d+24(FP)
	RET

// func callCode(code uintptr) uint64: synchronize the instruction stream,
// then call the code.
TEXT ·callCode(SB), NOSPLIT, $16-16
	MOVD	code+0(FP), R1
	ISB	$15
	CALL	(R1)
	MOVD	R0, ret+8(FP)
	RET

// func codeChanged(code uintptr): the line of code changed, for every
// CPU (the architecture's sequence for code another CPU runs).
TEXT ·codeChanged(SB), NOSPLIT, $0-8
	MOVD	code+0(FP), R0
	WORD	$0xd50b7b20	// DC CVAU, X0
	DSB	$0xb
	WORD	$0xd50b7520	// IC IVAU, X0
	DSB	$0xb
	ISB	$15
	RET

// The LSE atomics, as words (R0 the address, R1 the operand, R2 and R3
// what they return).

// func ldadd64(p *uint64, d uint64)
TEXT ·ldadd64(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	d+8(FP), R1
	WORD	$0xf8e10002	// LDADDAL X1, X2, [X0]
	RET

// func ldadd32(p *uint32, d uint32)
TEXT ·ldadd32(SB), NOSPLIT, $0-12
	MOVD	p+0(FP), R0
	MOVWU	d+8(FP), R1
	WORD	$0xb8e10002	// LDADDAL W1, W2, [X0]
	RET

// func ldadd16(p *uint16, d uint16)
TEXT ·ldadd16(SB), NOSPLIT, $0-10
	MOVD	p+0(FP), R0
	MOVHU	d+8(FP), R1
	WORD	$0x78e10002	// LDADDALH W1, W2, [X0]
	RET

// func ldadd8(p *uint8, d uint8)
TEXT ·ldadd8(SB), NOSPLIT, $0-9
	MOVD	p+0(FP), R0
	MOVBU	d+8(FP), R1
	WORD	$0x38e10002	// LDADDALB W1, W2, [X0]
	RET

// func casAdd64(p *uint64, d uint64): a compare-and-swap loop.
TEXT ·casAdd64(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	d+8(FP), R1
loop:
	MOVD	(R0), R2
	ADD	R1, R2, R3
	MOVD	R2, R4
	WORD	$0xc8e4fc03	// CASAL X4, X3, [X0]
	CMP	R2, R4
	BNE	loop
	RET

// func casAdd8(p *uint8, d uint8)
TEXT ·casAdd8(SB), NOSPLIT, $0-9
	MOVD	p+0(FP), R0
	MOVBU	d+8(FP), R1
loop:
	MOVBU	(R0), R2
	ADDW	R1, R2, R3
	MOVW	R2, R4
	WORD	$0x08e4fc03	// CASALB W4, W3, [X0]
	CMPW	R2, R4
	BNE	loop
	RET

// func caspAdd(p *[2]uint64, d uint64): both words of a pair, by CASP.
TEXT ·caspAdd(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	d+8(FP), R1
loop:
	LDP	(R0), (R2, R3)
	ADD	R1, R2, R4
	ADD	R1, R3, R5
	MOVD	R2, R6
	MOVD	R3, R7
	WORD	$0x4866fc04	// CASPAL X6, X7, X4, X5, [X0]
	CMP	R2, R6
	BNE	loop
	CMP	R3, R7
	BNE	loop
	RET

// func caspWAdd(p *[2]uint32, d uint32): a pair of words, by CASP.
TEXT ·caspWAdd(SB), NOSPLIT, $0-12
	MOVD	p+0(FP), R0
	MOVWU	d+8(FP), R1
loop:
	LDPW	(R0), (R2, R3)
	ADDW	R1, R2, R4
	ADDW	R1, R3, R5
	MOVW	R2, R6
	MOVW	R3, R7
	WORD	$0x0866fc04	// CASPAL W6, W7, W4, W5, [X0]
	CMPW	R2, R6
	BNE	loop
	CMPW	R3, R7
	BNE	loop
	RET

// func setClear64(p *uint64, bit uint64) uint64: sets bit, then clears
// it; nonzero if it was set before the set or clear before the clear.
TEXT ·setClear64(SB), NOSPLIT, $0-24
	MOVD	p+0(FP), R0
	MOVD	bit+8(FP), R1
	WORD	$0xf8e13002	// LDSETAL X1, X2, [X0]
	WORD	$0xf8e11003	// LDCLRAL X1, X3, [X0]
	AND	R1, R2, R2
	AND	R1, R3, R3
	EOR	R1, R3, R3
	ORR	R2, R3, R2
	MOVD	R2, ret+16(FP)
	RET

// func setClear8(p *uint8, bit uint8) uint64: setClear64 of a byte.
TEXT ·setClear8(SB), NOSPLIT, $0-24
	MOVD	p+0(FP), R0
	MOVBU	bit+8(FP), R1
	WORD	$0x38e13002	// LDSETALB W1, W2, [X0]
	WORD	$0x38e11003	// LDCLRALB W1, W3, [X0]
	AND	R1, R2, R2
	AND	R1, R3, R3
	EOR	R1, R3, R3
	ORR	R2, R3, R2
	MOVD	R2, ret+16(FP)
	RET

// func eorTwice32(p *uint32, bit uint32) uint64: flips bit twice;
// nonzero if it was set before the first or clear before the second.
TEXT ·eorTwice32(SB), NOSPLIT, $0-24
	MOVD	p+0(FP), R0
	MOVWU	bit+8(FP), R1
	WORD	$0xb8e12002	// LDEORAL W1, W2, [X0]
	WORD	$0xb8e12003	// LDEORAL W1, W3, [X0]
	AND	R1, R2, R2
	AND	R1, R3, R3
	EOR	R1, R3, R3
	ORR	R2, R3, R2
	MOVD	R2, ret+16(FP)
	RET

// func swpLock(l *uint32): takes a lock by SWP.
TEXT ·swpLock(SB), NOSPLIT, $0-8
	MOVD	l+0(FP), R0
loop:
	MOVW	$1, R1
	WORD	$0xb8e18002	// SWPAL W1, W2, [X0]
	CBNZW	R2, loop
	RET

// func swpUnlock(l *uint32)
TEXT ·swpUnlock(SB), NOSPLIT, $0-8
	MOVD	l+0(FP), R0
	STLRW	ZR, (R0)
	RET

// func umax64(p *uint64, v uint64)
TEXT ·umax64(SB), NOSPLIT, $0-16
	MOVD	p+0(FP), R0
	MOVD	v+8(FP), R1
	WORD	$0xf8e16002	// LDUMAXAL X1, X2, [X0]
	RET

// func smin16(p *uint16, v uint16)
TEXT ·smin16(SB), NOSPLIT, $0-10
	MOVD	p+0(FP), R0
	MOVHU	v+8(FP), R1
	WORD	$0x78e15002	// LDSMINALH W1, W2, [X0]
	RET

// func storeLoad(x, y *uint64) uint64: a store-release of 1 to x, then a
// load-acquire of y, which must not come before it.
TEXT ·storeLoad(SB), NOSPLIT, $0-24
	MOVD	x+0(FP), R0
	MOVD	y+8(FP), R1
	MOVD	$1, R2
	STLR	R2, (R0)
	LDAR	(R1), R3
	MOVD	R3, ret+16(FP)
	RET

// func storeBarrierLoad(x, y *uint64) uint64: a store of 1 to x, a full
// barrier, then a load of y, which must not come before the store.
TEXT ·storeBarrierLoad(SB), NOSPLIT, $0-24
	MOVD	x+0(FP), R0
	MOVD	y+8(FP), R1
	MOVD	$1, R2
	MOVD	R2, (R0)
	DMB	$0xb
	MOVD	(R1), R3
	MOVD	R3, ret+16(FP)
	RET
