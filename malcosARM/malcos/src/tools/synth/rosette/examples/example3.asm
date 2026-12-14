	ldp x29, x30, [sp], #128
	ldp x29, x30, [sp, #128]!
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
