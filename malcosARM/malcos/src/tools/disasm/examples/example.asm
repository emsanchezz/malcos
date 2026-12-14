	ldp x29, x30, [sp], #128
	ldp x29, x30, [sp, #128]!
	ldp x23, x3, [x16, #8]!
	ldp x23, x3, [x16]
	ldpsw x6, x26, [x9]
	ldpsw x3, x4, [x13], #128
	ldr w5, [x8, #0xB7]!
	ldrb w5, [x1]
	ldrh w17, [x27, wzr, uxtw #1]
	ldrsb w12, [x27, w15, uxtw #0]
	ldrsh w15, [x23], #0x6A
	ldrsw x18, [x9, w15, sxtw #2]
	ldtr w0, [x15, #62]
	ldtrb w4, [x15]
	ldtrh w10, [x25]
	ldtrsb w4, [x25]
	ldtrsh w29, [x3, #1]
	ldtrsw x21, [x7, #194]
	ldur w8, [x8, #255]
	ldurb w15, [x4]
	ldurh w28, [x26]
	ldursb w2, [x12, #44]
	ldursh w16, [x22]
	ldursw x13, [x7]
	stp w22, w7, [x1, #96]!
	stp x15, x30, [x3], #8
	str x21, [x3, x28, lsl #3]
	strb w10, [x9, #93]!
	strh w9, [x28, w8, sxtw #1]
	sttr w26, [x23, #0xB8]
	sttrb w8, [x25, #221]
	sttrh w27, [x9, #31]
	stur w19, [x14, #0x74]
	sturb w22, [x0, #0]
	sturh w4, [x0]
	nop
	add x1, x1, #0
	add w1, w29, w30
	add x0, x1, x2
	add x1, x1, x1
	adds x0, x1, x2
	add x0, x0, x2
	sub x0, x1, x2
	adc x0, x1, x2
	adc x0, x1, x1
	adc w0, w1, w1
	adcs x0, x1, x2
	adcs x0, x1, x1
	adcs w0, w1, w2
	adcs w0, w1, w1
	sbcs x0, x0, x2
	sbcs x0, x1, x1
	sbcs w0, w1, w2
	sbcs w0, w1, w1
	sbc x0, x0, x2
	sub x0, x1, x2
	mul x0, x1, x2
	mul w0, w1, w1
	mul w10, w11, w12
	cmp w0, #0
	cmp x7, xzr
	cmp x1, #3
	cmp x29, x19
	cmn w0, #0
	cmn w0, w1
	cmn x0, x9
	ret
	mov x10, #0x1EB7
	mov x4, #8
	mov x0, #4
	mov x0, x1
	mvn x0, x1
	adds x0, x2, #8
	subs x0, x2, #8
	adds x0, x1, x2
	add x0, x0, x2
	sub x0, x1, x2
	add x0, x0, x2, LSL #2
	add x0, x0, x2, ASR #2
	add x0, x0, x2, LSR #2
	add x0, x0, x2, LSL #0
	add x0, x0, x2, ASR #0
	add x0, x0, x2, LSR #0
	add x4, SP, #8
	add x4, SP, #8
	adds x1, x1, #0
	lsr x1, x2, #5
	lsr x1, x2, #0
	lsr x1, x1, #0
	lsr x1, x2, x3
	lsl x1, x2, #5
	lsl x1, x2, #0
	lsl x1, x1, #0
	lsl x1, x2, x3
	asr x1, x2, #5
	asr x1, x2, #0
	asr x1, x1, #0
	asr x1, x2, x3
	ror x1, x2, x3
	ror x1, x2, #0
	ror x1, x2, #2
	ror x1, x2, #32
	ror x1, x2, #63
	ror w1, w2, #0
	ror w1, w2, #2
	b.eq #0x18
	b #0x8
	//l: b.eq l
	//l: cbnz w0, l
	//l: cbnz x0, l
	cbnz w0, #0x4
	tbnz x1, #31, 0x8
	//l: tbnz w0, #3, l
	//l: tbnz x0, #3, l
	//l: cbz w0, l
	//l: cbz x0, l
	//l: tbz w0, #3, l
	//l: tbz x0, #3, l
	ldr x0, [x2, #0]
	lsl x0, x2, #8
	lsl x0, x2, #8
	lsr x0, x2, #8
	str x0, [x2, #8]
	ldp x1, x2, [x3]
	ldp w1, w2, [x3]
	stp x1, x2, [x3]
	stp w1, w2, [x3]
	ldpsw x1, x2, [x3]
	movz w0, #4
	movz x0, #4
	movn x0, #4
	movn w0, #4
	movk w0, #4
	movk x0, #4
	bfm w1, w2, #2, #4
	bfm w1, w2, #2, #8
	bfm w1, w2, #8, #2
	sbfm w1, w2, #2, #4
	sbfm w1, w2, #2, #8
	sbfm w1, w2, #8, #2
	ubfm w1, w2, #2, #4
	ubfm w1, w2, #2, #8
	ubfm w1, w2, #8, #2
	extr w1, w2, w3, #2
	extr x1, x2, x3, #2
	extr x1, x3, x2, #2
	sxth w1, w2
	sxtb w1, w2
	//sxtw x1, x2
	sxtw x1, w2
	uxth w1, w2
	uxtb w1, w2
	add x0, x1, w3, UXTB #2
	add x0, x1, w3, SXTB #2
	adds x0, x1, w3, SXTB #4
	adds x0, x1, w3, SXTB #0
	sub x0, x1, w3, UXTB #2
	sub x0, x1, w3, SXTB #2
	subs x0, x1, w3, SXTB #4
	subs x0, x1, w3, SXTB #0
	bic x1, x2, x3, LSL #2
	bic x1, x2, x3, LSR #2
	bic x1, x2, x3, ASR #2
	bic x1, x2, x2
	bics x1, x2, x3, LSL #2
	bics x1, x2, x3, LSR #2
	bics x1, x2, x3, ASR #2
	bics x1, x2, x2
	eon x1, x2, x3, LSL #2
	eon x1, x2, x3, LSR #2
	eon x1, x2, x3, ASR #2
	eon x1, x2, x2
	lslv w1, w2, w3
	lslv x1, x2, x3
	lsrv w1, w2, w3
	lsrv x1, x2, x3
	asrv w1, w2, w3
	asrv x1, x2, x3
	rorv w1, w2, w3
	rorv x1, x2, x3
	cls w1, w2
	cls x1, x2
	clz w1, w2
	clz x1, x2
	rbit x1, x2
	rbit w1, w2
	rev w1, w2
	rev x1, x2
	rev16 w1, w2
	rev16 x1, x2
	rev32 x1, x2
	csel w1, w2, w3, EQ
	csel x1, x2, x3, EQ
	csel x1, x2, x3, LE
	csel x1, x2, x3, LT
	csel x1, x2, x3, NE
	csinc w1, w2, w3, LE
	csinc x1, x2, x3, EQ
	csinv w1, w2, w3, LE
	csinv x1, x2, x3, EQ
	csneg w1, w2, w3, LE
	csneg x1, x2, x3, EQ
	cset w1, LE
	cset x1, LE
	csetm w1, LE
	csetm x1, LE
	cinc w1, w2, LE
	cinc x1, x2, EQ
	cinv w1, w2, LE
	cinv x1, x2, EQ
	cneg w1, w2, LE
	cneg x1, x2, EQ
	ngc w1, w2
	ngc x1, x2
	ngcs w1, w2
	ngcs x1, x2
	ccmn w23, w17, #6, pl
	ccmn w1, w2, #3, le
	ccmp w1, w2, #3, le
	ccmn x1, x2, #3, le
	ccmp x1, x2, #3, le
	madd w1, w2, w3, w4
	madd x1, x2, x3, x4
	msub w1, w2, w3, w4
	msub x1, x2, x3, x4
	msub x1, x2, x3, xzr
	mneg w1, w2, w3
	mneg x1, x2, x3
	smaddl x1, w2, w3, x4
	smsubl x1, w2, w3, x4
	smull x1, w2, w3
	//smulh x1, x2, x3
	umaddl x1, w2, w3, x4
	umsubl x1, w2, w3, x4
	umull x1, w2, w3
	//umulh x1, x2, x3
	sdiv w1, w2, w3
	sdiv x1, x2, x3
	udiv w1, w2, w3
	udiv x1, x2, x3
