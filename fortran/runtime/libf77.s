	.file	"libf77.c"
	.text
	.globl	f77_io_flags                    # -- Begin function f77_io_flags
	.p2align	2
	.type	f77_io_flags,@function
f77_io_flags:                           # @f77_io_flags
# %bb.0:
	lui r1, %hi(fio_flags_next)
	stw r1+%lo(fio_flags_next), r3
	jalr r0, r31, 0
.Lfunc_end0:
	.size	f77_io_flags, .Lfunc_end0-f77_io_flags
                                        # -- End function
	.globl	f77_io_adv                      # -- Begin function f77_io_adv
	.p2align	2
	.type	f77_io_adv,@function
f77_io_adv:                             # @f77_io_adv
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r5, r0
	addi r12, r0, 1
	addi r5, r0, 32
	add r1, r0, r0
	blt r4, r12, .LBB1_4
.LBB1_1:
	add r6, r3, r1
	ldbu r6, r6+0
	bne r6, r5, .LBB1_4
.LBB1_2:
	addi r1, r1, 1
	bne r4, r1, .LBB1_1
.LBB1_3:
	add r1, r4, r0
.LBB1_4:
	ble r4, r1, .LBB1_9
.LBB1_5:
	addi r6, r3, -1
.LBB1_6:
	add r7, r6, r4
	ldbu r7, r7+0
	bne r7, r5, .LBB1_9
.LBB1_7:
	addi r4, r4, -1
	bgt r4, r1, .LBB1_6
.LBB1_8:
	add r4, r1, r0
.LBB1_9:
	sub r4, r4, r1
	addi r5, r0, 3
	beq r4, r5, .LBB1_13
.LBB1_10:
	addi r5, r0, 2
	bne r4, r5, .LBB1_17
.LBB1_11:
	add r13, r3, r1
	ldbu r3, r13+0
	jal r31, toupper
	addi r3, r0, 78
	bne r1, r3, .LBB1_17
.LBB1_12:
	ldbu r3, r13+1
	jal r31, toupper
	addi r3, r0, 79
	bne r1, r3, .LBB1_17
	jal r0, .LBB1_18
.LBB1_13:
	add r12, r3, r1
	ldbu r3, r12+0
	jal r31, toupper
	addi r3, r0, 89
	bne r1, r3, .LBB1_17
.LBB1_14:
	ldbu r3, r12+1
	jal r31, toupper
	addi r3, r0, 69
	bne r1, r3, .LBB1_17
.LBB1_15:
	ldbu r3, r12+2
	jal r31, toupper
	addi r3, r0, 83
	bne r1, r3, .LBB1_17
.LBB1_16:
	add r12, r0, r0
	jal r0, .LBB1_18
.LBB1_17:
	addi r12, r0, -1
.LBB1_18:
	lui r1, %hi(fio_noadv)
	stw r1+%lo(fio_noadv), r12
	lui r1, %hi(fio_sizep)
	stw r1+%lo(fio_sizep), r11
	lui r1, %hi(fio_eor)
	stb r1+%lo(fio_eor), r0
	lui r1, %hi(fio_size)
	stw r1+%lo(fio_size), r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end1:
	.size	f77_io_adv, .Lfunc_end1-f77_io_adv
                                        # -- End function
	.globl	f77_io_eor                      # -- Begin function f77_io_eor
	.p2align	2
	.type	f77_io_eor,@function
f77_io_eor:                             # @f77_io_eor
# %bb.0:
	lui r3, %hi(fio_eor)
	ldbu r1, r3+%lo(fio_eor)
	stb r3+%lo(fio_eor), r0
	jalr r0, r31, 0
.Lfunc_end2:
	.size	f77_io_eor, .Lfunc_end2-f77_io_eor
                                        # -- End function
	.globl	f77_set_rec                     # -- Begin function f77_set_rec
	.p2align	2
	.type	f77_set_rec,@function
f77_set_rec:                            # @f77_set_rec
# %bb.0:
	lui r1, %hi(fio_rec_next)
	stw r1+%lo(fio_rec_next), r3
	jalr r0, r31, 0
.Lfunc_end3:
	.size	f77_set_rec, .Lfunc_end3-f77_set_rec
                                        # -- End function
	.globl	f77_cabs                        # -- Begin function f77_cabs
	.p2align	2
	.type	f77_cabs,@function
f77_cabs:                               # @f77_cabs
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	fcvt.d.s r6, r3
	fmul.d r6, r6, r6
	fcvt.d.s r4, r4
	fmul.d r4, r4, r4
	fadd.d r4, r6, r4
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end4:
	.size	f77_cabs, .Lfunc_end4-f77_cabs
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cdiv
	.type	.LCPI5_0,@object
.LCPI5_0:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI5_0, 8
	.type	.LCPI5_1,@object
.LCPI5_1:
	.quad	0x43f0000000000000              # double 1.8446744073709552E+19
	.size	.LCPI5_1, 8
	.type	.LCPI5_2,@object
.LCPI5_2:
	.quad	0x3bf0000000000000              # double 5.4210108624275222E-20
	.size	.LCPI5_2, 8
	.type	.LCPI5_3,@object
.LCPI5_3:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI5_3, 8
	.text
	.globl	f77_cdiv
	.p2align	2
	.type	f77_cdiv,@function
f77_cdiv:                               # @f77_cdiv
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	stw sp+20, r17
	stw sp+16, r18
	stw sp+12, r19
	stw sp+8, r20
	stw sp+4, r21
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	fcvt.d.s r14, r6
	fcvt.d.s r16, r7
	add r3, r14, r0
	add r4, r15, r0
	jal r31, fabs
	add r18, r1, r0
	add r19, r2, r0
	add r3, r16, r0
	add r4, r17, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	flt.d r1, r4, r18
	sub r1, r0, r1
	xor r3, r15, r17
	and r3, r3, r1
	xor r4, r17, r3
	xor r3, r14, r16
	and r1, r3, r1
	xor r3, r16, r1
	jal r31, fabs
	add r6, r1, r0
	add r7, r2, r0
	lui r1, %hi(.LCPI5_0)
	addi r1, r1, %lo(.LCPI5_0)
	ldw r5, r1+4
	ldw r4, r1+0
	lui r1, %hi(.LCPI5_1)
	addi r1, r1, %lo(.LCPI5_1)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r3, r1, 1
	lui r1, %hi(.LCPI5_2)
	addi r1, r1, %lo(.LCPI5_2)
	bne r3, r0, .LBB5_2
.LBB5_1:
	ldw r19, r1+4
	ldw r18, r1+0
	fmul.d r14, r14, r18
	fmul.d r16, r16, r18
	fmul.d r6, r6, r18
	fmul.d r4, r4, r18
	flt.d r3, r8, r6
	bne r3, r0, .LBB5_1
.LBB5_2:
	lui r3, %hi(.LCPI5_3)
	addi r3, r3, %lo(.LCPI5_3)
	ldw r19, r3+4
	ldw r18, r3+0
	flt.d r3, r18, r6
	xori r3, r3, 1
	bne r3, r0, .LBB5_6
.LBB5_3:
	ldw r21, r1+4
	ldw r20, r1+0
	flt.d r1, r6, r20
	xori r1, r1, 1
	bne r1, r0, .LBB5_6
.LBB5_4:
	fmul.d r14, r14, r8
	fmul.d r16, r16, r8
	fmul.d r6, r6, r8
	fmul.d r4, r4, r8
	fle.d r1, r6, r18
	bne r1, r0, .LBB5_6
.LBB5_5:
	flt.d r1, r6, r20
	bne r1, r0, .LBB5_4
.LBB5_6:
	fmul.d r6, r14, r14
	fmul.d r8, r16, r16
	fadd.d r6, r6, r8
	fcvt.d.s r8, r13
	fmul.d r18, r14, r8
	fcvt.d.s r12, r12
	fmul.d r20, r16, r12
	fadd.d r18, r18, r20
	fdiv.d r18, r18, r6
	fmul.d r18, r4, r18
	fcvt.s.d r1, r18
	stw r11+0, r1
	fmul.d r12, r14, r12
	fmul.d r8, r16, r8
	fsub.d r8, r12, r8
	fdiv.d r6, r8, r6
	fmul.d r4, r4, r6
	fcvt.s.d r1, r4
	stw r11+4, r1
	ldw r21, sp+4
	ldw r20, sp+8
	ldw r19, sp+12
	ldw r18, sp+16
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end5:
	.size	f77_cdiv, .Lfunc_end5-f77_cdiv
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cpow_i
	.type	.LCPI6_0,@object
.LCPI6_0:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI6_0, 8
	.type	.LCPI6_1,@object
.LCPI6_1:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI6_1, 8
	.text
	.globl	f77_cpow_i
	.p2align	2
	.type	f77_cpow_i,@function
f77_cpow_i:                             # @f77_cpow_i
# %bb.0:
	addi sp, sp, -28
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	stw sp+0, r17
	lui r1, %hi(.LCPI6_0)
	addi r1, r1, %lo(.LCPI6_0)
	ldw r11, r1+4
	ldw r10, r1+0
	lui r1, %hi(.LCPI6_1)
	addi r1, r1, %lo(.LCPI6_1)
	ldw r9, r1+4
	ldw r8, r1+0
	beq r6, r0, .LBB6_7
.LBB6_1:
	srai r1, r6, 31
	xor r7, r6, r1
	sub r1, r7, r1
	fcvt.d.s r12, r5
	fcvt.d.s r4, r4
	jal r0, .LBB6_3
.LBB6_2:
	beq r1, r0, .LBB6_7
.LBB6_3:
	andi r7, r1, 1
	beq r7, r0, .LBB6_5
.LBB6_4:
	fmul.d r14, r4, r10
	fmul.d r16, r12, r8
	fsub.d r14, r14, r16
	fmul.d r10, r12, r10
	fmul.d r8, r4, r8
	fadd.d r8, r8, r10
	add r10, r14, r0
	add r11, r15, r0
.LBB6_5:
	srli r1, r1, 1
	beq r1, r0, .LBB6_2
.LBB6_6:
	fmul.d r14, r4, r4
	fmul.d r16, r12, r12
	fsub.d r14, r14, r16
	fadd.d r4, r4, r4
	fmul.d r12, r12, r4
	add r4, r14, r0
	add r5, r15, r0
	jal r0, .LBB6_2
.LBB6_7:
	addi r1, r0, -1
	bgt r6, r1, .LBB6_9
.LBB6_8:
	fmul.d r4, r10, r10
	fmul.d r6, r8, r8
	fadd.d r4, r6, r4
	fdiv.d r10, r10, r4
	fneg.d r6, r8
	fdiv.d r8, r6, r4
.LBB6_9:
	fcvt.s.d r1, r10
	stw r3+0, r1
	fcvt.s.d r1, r8
	stw r3+4, r1
	ldw r17, sp+0
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end6:
	.size	f77_cpow_i, .Lfunc_end6-f77_cpow_i
                                        # -- End function
	.globl	f77_clog                        # -- Begin function f77_clog
	.p2align	2
	.type	f77_clog,@function
f77_clog:                               # @f77_clog
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r3, r0
	fcvt.d.s r12, r4
	fmul.d r6, r12, r12
	fcvt.d.s r14, r5
	fmul.d r4, r14, r14
	fadd.d r4, r6, r4
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	stw r11+0, r1
	add r3, r14, r0
	add r4, r15, r0
	add r5, r12, r0
	add r6, r13, r0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	stw r11+4, r1
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end7:
	.size	f77_clog, .Lfunc_end7-f77_clog
                                        # -- End function
	.globl	f77_cexp                        # -- Begin function f77_cexp
	.p2align	2
	.type	f77_cexp,@function
f77_cexp:                               # @f77_cexp
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r11, r5, r0
	add r12, r3, r0
	fcvt.d.s r4, r4
	add r3, r4, r0
	add r4, r5, r0
	jal r31, exp
	add r14, r1, r0
	add r15, r2, r0
	fcvt.d.s r16, r11
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fcvt.s.d r1, r4
	stw r12+0, r1
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fcvt.s.d r1, r4
	stw r12+4, r1
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end8:
	.size	f77_cexp, .Lfunc_end8-f77_cexp
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_cpow_c
	.type	.LCPI9_0,@object
.LCPI9_0:
	.word	0x00000000                      # float 0
	.size	.LCPI9_0, 4
	.text
	.globl	f77_cpow_c
	.p2align	2
	.type	f77_cpow_c,@function
f77_cpow_c:                             # @f77_cpow_c
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	stw sp+4, r18
	add r12, r7, r0
	add r13, r6, r0
	add r11, r3, r0
	lui r1, %hi(.LCPI9_0)
	ldw r1, r1+%lo(.LCPI9_0)
	feq.s r3, r4, r1
	xori r3, r3, 1
	bne r3, r0, .LBB9_3
.LBB9_1:
	feq.s r3, r5, r1
	xori r3, r3, 1
	bne r3, r0, .LBB9_3
.LBB9_2:
	stw r11+0, r0
	jal r0, .LBB9_4
.LBB9_3:
	fcvt.d.s r14, r4
	fmul.d r6, r14, r14
	fcvt.d.s r16, r5
	fmul.d r4, r16, r16
	fadd.d r4, r6, r4
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r18, r4
	add r3, r16, r0
	add r4, r17, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	fcvt.d.s r4, r13
	fcvt.d.s r6, r18
	fmul.d r8, r4, r6
	fcvt.d.s r12, r12
	fcvt.d.s r14, r1
	fmul.d r16, r12, r14
	fsub.d r8, r8, r16
	fmul.d r4, r4, r14
	fmul.d r6, r12, r6
	fadd.d r4, r6, r4
	fcvt.s.d r1, r8
	fcvt.s.d r14, r4
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, exp
	add r12, r1, r0
	add r13, r2, r0
	fcvt.d.s r14, r14
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	fcvt.s.d r1, r4
	stw r11+0, r1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	fcvt.s.d r1, r4
.LBB9_4:
	stw r11+4, r1
	ldw r18, sp+4
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.Lfunc_end9:
	.size	f77_cpow_c, .Lfunc_end9-f77_cpow_c
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_csqrt
	.type	.LCPI10_0,@object
.LCPI10_0:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI10_0, 8
	.type	.LCPI10_2,@object
.LCPI10_2:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI10_2, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI10_1,@object
.LCPI10_1:
	.word	0x00000000                      # float 0
	.size	.LCPI10_1, 4
	.text
	.globl	f77_csqrt
	.p2align	2
	.type	f77_csqrt,@function
f77_csqrt:                              # @f77_csqrt
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	stw sp+12, r17
	stw sp+8, r18
	stw sp+4, r19
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	fcvt.d.s r16, r4
	fmul.d r4, r16, r16
	fcvt.d.s r14, r12
	fmul.d r6, r14, r14
	fadd.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r18, r1, r0
	add r19, r2, r0
	add r3, r16, r0
	add r4, r17, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r4, r18, r4
	lui r1, %hi(.LCPI10_0)
	addi r1, r1, %lo(.LCPI10_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r16, r1, r0
	add r17, r2, r0
	lui r3, %hi(.LCPI10_1)
	ldw r1, r3+%lo(.LCPI10_1)
	fle.s r4, r1, r13
	xori r4, r4, 1
	beq r4, r0, .LBB10_4
.LBB10_1:
	ldw r13, r3+%lo(.LCPI10_1)
	lui r1, %hi(.LCPI10_2)
	addi r1, r1, %lo(.LCPI10_2)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r3, r16, r4
	add r1, r13, r0
	bne r3, r0, .LBB10_3
.LBB10_2:
	add r3, r14, r0
	add r4, r15, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r16, r16
	fdiv.d r4, r4, r6
	fcvt.s.d r1, r4
.LBB10_3:
	stw r11+0, r1
	flt.s r1, r12, r13
	fneg.d r4, r16
	xor r3, r5, r17
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r17, r3
	xor r3, r4, r16
	and r1, r3, r1
	xor r6, r16, r1
	fcvt.s.d r1, r6
	jal r0, .LBB10_6
.LBB10_4:
	fcvt.s.d r3, r16
	stw r11+0, r3
	lui r3, %hi(.LCPI10_2)
	addi r3, r3, %lo(.LCPI10_2)
	ldw r5, r3+4
	ldw r4, r3+0
	feq.d r3, r16, r4
	bne r3, r0, .LBB10_6
.LBB10_5:
	fadd.d r4, r16, r16
	fdiv.d r4, r14, r4
	fcvt.s.d r1, r4
.LBB10_6:
	stw r11+4, r1
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r17, sp+12
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.Lfunc_end10:
	.size	f77_csqrt, .Lfunc_end10-f77_csqrt
                                        # -- End function
	.globl	f77_csin                        # -- Begin function f77_csin
	.p2align	2
	.type	f77_csin,@function
f77_csin:                               # @f77_csin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r12, r5, r0
	add r11, r3, r0
	fcvt.d.s r14, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r16, r1, r0
	add r17, r2, r0
	fcvt.d.s r12, r12
	add r3, r12, r0
	add r4, r13, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	fcvt.s.d r1, r4
	stw r11+0, r1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r14, r1, r0
	add r15, r2, r0
	add r3, r12, r0
	add r4, r13, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fcvt.s.d r1, r4
	stw r11+4, r1
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end11:
	.size	f77_csin, .Lfunc_end11-f77_csin
                                        # -- End function
	.globl	f77_ccos                        # -- Begin function f77_ccos
	.p2align	2
	.type	f77_ccos,@function
f77_ccos:                               # @f77_ccos
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r12, r5, r0
	add r11, r3, r0
	fcvt.d.s r14, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r16, r1, r0
	add r17, r2, r0
	fcvt.d.s r12, r12
	add r3, r12, r0
	add r4, r13, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	fcvt.s.d r1, r4
	stw r11+0, r1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fneg.d r14, r4
	add r3, r12, r0
	add r4, r13, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r4, r14
	fcvt.s.d r1, r4
	stw r11+4, r1
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end12:
	.size	f77_ccos, .Lfunc_end12-f77_ccos
                                        # -- End function
	.globl	f77_zdiv                        # -- Begin function f77_zdiv
	.p2align	2
	.type	f77_zdiv,@function
f77_zdiv:                               # @f77_zdiv
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	stw sp+20, r17
	stw sp+16, r18
	stw sp+12, r19
	stw sp+8, r20
	stw sp+4, r21
	add r11, r3, r0
	ldw r13, r4+4
	ldw r12, r4+0
	ldw r15, r4+12
	ldw r14, r4+8
	ldw r17, r5+4
	ldw r16, r5+0
	ldw r19, r5+12
	ldw r18, r5+8
	add r3, r16, r0
	add r4, r17, r0
	jal r31, fabs
	add r20, r1, r0
	add r21, r2, r0
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fle.d r1, r4, r20
	xori r1, r1, 1
	beq r1, r0, .LBB13_2
.LBB13_1:
	fdiv.d r6, r16, r18
	fmul.d r4, r16, r6
	fadd.d r8, r18, r4
	fmul.d r4, r12, r6
	fadd.d r4, r14, r4
	fdiv.d r4, r4, r8
	fmul.d r6, r14, r6
	fsub.d r6, r6, r12
	jal r0, .LBB13_3
.LBB13_2:
	fdiv.d r6, r18, r16
	fmul.d r4, r18, r6
	fadd.d r8, r16, r4
	fmul.d r4, r14, r6
	fadd.d r4, r12, r4
	fdiv.d r4, r4, r8
	fmul.d r6, r12, r6
	fsub.d r6, r14, r6
.LBB13_3:
	fdiv.d r6, r6, r8
	stw r11+4, r5
	stw r11+0, r4
	stw r11+12, r7
	stw r11+8, r6
	ldw r21, sp+4
	ldw r20, sp+8
	ldw r19, sp+12
	ldw r18, sp+16
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end13:
	.size	f77_zdiv, .Lfunc_end13-f77_zdiv
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_zpow_i
	.type	.LCPI14_0,@object
.LCPI14_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI14_0, 8
	.type	.LCPI14_1,@object
.LCPI14_1:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI14_1, 8
	.type	.LCPI14_2,@object
.LCPI14_2:
	.quad	0xbff0000000000000              # double -1
	.size	.LCPI14_2, 8
	.text
	.globl	f77_zpow_i
	.p2align	2
	.type	f77_zpow_i,@function
f77_zpow_i:                             # @f77_zpow_i
# %bb.0:
	addi sp, sp, -52
	stw sp+0, lr
	stw sp+48, r11
	stw sp+44, r12
	stw sp+40, r13
	stw sp+36, r14
	stw sp+32, r15
	stw sp+28, r16
	stw sp+24, r17
	stw sp+20, r18
	stw sp+16, r19
	stw sp+12, r20
	stw sp+8, r22
	stw sp+4, r23
	lui r1, %hi(.LCPI14_0)
	addi r1, r1, %lo(.LCPI14_0)
	ldw r13, r1+4
	ldw r12, r1+0
	lui r1, %hi(.LCPI14_1)
	addi r1, r1, %lo(.LCPI14_1)
	ldw r15, r1+4
	ldw r14, r1+0
	beq r5, r0, .LBB14_11
.LBB14_1:
	ldw r17, r4+4
	ldw r16, r4+0
	ldw r19, r4+12
	ldw r18, r4+8
	addi r1, r0, -1
	bgt r5, r1, .LBB14_6
.LBB14_2:
	add r11, r3, r0
	sub r20, r0, r5
	add r3, r16, r0
	add r4, r17, r0
	jal r31, fabs
	add r22, r1, r0
	add r23, r2, r0
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fle.d r1, r4, r22
	xori r1, r1, 1
	beq r1, r0, .LBB14_4
.LBB14_3:
	fdiv.d r4, r16, r18
	fmul.d r6, r16, r4
	fadd.d r6, r18, r6
	fadd.d r8, r4, r12
	fdiv.d r16, r8, r6
	fmul.d r4, r4, r12
	lui r1, %hi(.LCPI14_2)
	addi r1, r1, %lo(.LCPI14_2)
	ldw r9, r1+4
	ldw r8, r1+0
	fadd.d r4, r4, r8
	jal r0, .LBB14_5
.LBB14_4:
	fdiv.d r4, r18, r16
	fmul.d r6, r18, r4
	fadd.d r6, r16, r6
	fmul.d r8, r4, r12
	fadd.d r8, r8, r14
	fdiv.d r16, r8, r6
	fsub.d r4, r12, r4
.LBB14_5:
	fdiv.d r18, r4, r6
	add r3, r11, r0
	add r5, r20, r0
.LBB14_6:
	andi r1, r5, 1
	bne r1, r0, .LBB14_8
.LBB14_7:
	add r6, r14, r0
	add r7, r15, r0
	srli r5, r5, 1
	bne r5, r0, .LBB14_9
	jal r0, .LBB14_10
.LBB14_8:
	fmul.d r6, r14, r16
	fmul.d r8, r12, r18
	fsub.d r6, r6, r8
	fmul.d r8, r14, r18
	fmul.d r10, r12, r16
	fadd.d r12, r10, r8
	srli r5, r5, 1
	beq r5, r0, .LBB14_10
.LBB14_9:
	fmul.d r8, r16, r16
	fmul.d r10, r18, r18
	fsub.d r8, r8, r10
	fmul.d r10, r16, r18
	fadd.d r18, r10, r10
	add r14, r6, r0
	add r15, r7, r0
	add r16, r8, r0
	add r17, r9, r0
	andi r1, r5, 1
	beq r1, r0, .LBB14_7
	jal r0, .LBB14_8
.LBB14_10:
	add r14, r6, r0
	add r15, r7, r0
.LBB14_11:
	stw r3+4, r15
	stw r3+0, r14
	stw r3+12, r13
	stw r3+8, r12
	ldw r23, sp+4
	ldw r22, sp+8
	ldw r20, sp+12
	ldw r19, sp+16
	ldw r18, sp+20
	ldw r17, sp+24
	ldw r16, sp+28
	ldw r15, sp+32
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jalr r0, r31, 0
.Lfunc_end14:
	.size	f77_zpow_i, .Lfunc_end14-f77_zpow_i
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_zpow_z
	.type	.LCPI15_0,@object
.LCPI15_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI15_0, 8
	.text
	.globl	f77_zpow_z
	.p2align	2
	.type	f77_zpow_z,@function
f77_zpow_z:                             # @f77_zpow_z
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r12, r5, r0
	add r11, r3, r0
	ldw r9, r4+4
	ldw r8, r4+0
	lui r1, %hi(.LCPI15_0)
	addi r1, r1, %lo(.LCPI15_0)
	ldw r7, r1+4
	ldw r6, r1+0
	feq.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB15_3
.LBB15_1:
	ldw r15, r4+12
	ldw r14, r4+8
	feq.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB15_3
.LBB15_2:
	stw r11+12, r0
	stw r11+8, r0
	stw r11+4, r0
	stw r11+0, r0
	jal r0, .LBB15_4
.LBB15_3:
	ldw r6, r4+12
	ldw r5, r4+8
	add r3, r8, r0
	add r13, r4, r0
	add r4, r9, r0
	jal r31, hypot
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r14, r1, r0
	add r15, r2, r0
	ldw r4, r13+12
	ldw r3, r13+8
	ldw r6, r13+4
	ldw r5, r13+0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	ldw r7, r12+4
	ldw r6, r12+0
	fmul.d r8, r14, r6
	ldw r17, r12+12
	ldw r16, r12+8
	fmul.d r12, r4, r16
	fsub.d r8, r8, r12
	fmul.d r4, r4, r6
	fmul.d r6, r14, r16
	fadd.d r14, r4, r6
	add r3, r8, r0
	add r4, r9, r0
	jal r31, exp
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	stw r11+4, r5
	stw r11+0, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	stw r11+12, r5
	stw r11+8, r4
.LBB15_4:
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end15:
	.size	f77_zpow_z, .Lfunc_end15-f77_zpow_z
                                        # -- End function
	.globl	f77_zabs                        # -- Begin function f77_zabs
	.p2align	2
	.type	f77_zabs,@function
f77_zabs:                               # @f77_zabs
# %bb.0:
	ldw r4, r3+4
	ldw r1, r3+0
	ldw r6, r3+12
	ldw r5, r3+8
	add r3, r1, r0
	jal r0, hypot
.Lfunc_end16:
	.size	f77_zabs, .Lfunc_end16-f77_zabs
                                        # -- End function
	.globl	f77_mul_size                    # -- Begin function f77_mul_size
	.p2align	2
	.type	f77_mul_size,@function
f77_mul_size:                           # @f77_mul_size
# %bb.0:
	mul r1, r4, r3
	mulh r3, r4, r3
	addi r4, r0, 0
	slt r5, r3, r4
	lui r6, 524288
	addi r6, r6, -1
	sltu r7, r1, r6
	xor r7, r7, r5
	seq r3, r3, r4
	and r3, r7, r3
	xor r3, r5, r3
	sub r3, r0, r3
	xor r1, r1, r6
	and r1, r1, r3
	xor r1, r1, r6
	jalr r0, r31, 0
.Lfunc_end17:
	.size	f77_mul_size, .Lfunc_end17-f77_mul_size
                                        # -- End function
	.globl	f77_allocate                    # -- Begin function f77_allocate
	.p2align	2
	.type	f77_allocate,@function
f77_allocate:                           # @f77_allocate
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	beq r5, r0, .LBB18_2
.LBB18_1:
	ldw r1, r5+0
	bne r1, r0, .LBB18_9
.LBB18_2:
	beq r3, r0, .LBB18_5
.LBB18_3:
	beq r5, r0, .LBB18_10
.LBB18_4:
	lui r1, 1
	addi r1, r1, 918
	stw r5+0, r1
	jal r0, .LBB18_9
.LBB18_5:
	add r12, r5, r0
	addi r1, r0, 1
	sgt r1, r4, r1
	sub r1, r0, r1
	add r11, r4, r0
	xori r3, r4, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB18_7
.LBB18_6:
	add r3, r1, r0
	add r11, r1, r0
	jal r31, al_add
	add r3, r11, r0
	jal r0, .LBB18_9
.LBB18_7:
	beq r12, r0, .LBB18_11
.LBB18_8:
	lui r1, 1
	addi r1, r1, 918
	stw r12+0, r1
	add r3, r0, r0
.LBB18_9:
	add r1, r3, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB18_10:
	lui r3, %hi(.L.str)
	addi r3, r3, %lo(.L.str)
	jal r31, f77_die
.LBB18_11:
	lui r1, 524288
	addi r1, r1, -1
	bne r11, r1, .LBB18_13
.LBB18_12:
	lui r3, %hi(.L.str.1)
	addi r3, r3, %lo(.L.str.1)
	jal r31, f77_die
.LBB18_13:
	lui r3, %hi(.L.str.2)
	addi r3, r3, %lo(.L.str.2)
	add r4, r11, r0
	jal r31, f77_die
.Lfunc_end18:
	.size	f77_allocate, .Lfunc_end18-f77_allocate
                                        # -- End function
	.p2align	2                               # -- Begin function f77_die
	.type	f77_die,@function
f77_die:                                # @f77_die
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	add r11, r3, r0
	stw sp+44, r10
	stw sp+40, r9
	stw sp+36, r8
	stw sp+32, r7
	stw sp+28, r6
	stw sp+24, r5
	stw sp+20, r4
	addi r12, sp, 20
	stw sp+4, r12
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	lui r4, %hi(.L.str.51)
	addi r4, r4, %lo(.L.str.51)
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	add r4, r11, r0
	add r5, r12, r0
	jal r31, vfprintf
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end19:
	.size	f77_die, .Lfunc_end19-f77_die
                                        # -- End function
	.p2align	2                               # -- Begin function al_add
	.type	al_add,@function
al_add:                                 # @al_add
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	stw sp+4, r18
	add r11, r3, r0
	lui r13, %hi(al_used)
	ldw r1, r13+%lo(al_used)
	slli r1, r1, 1
	addi r1, r1, 2
	lui r14, %hi(al_cap)
	ldw r16, r14+%lo(al_cap)
	lui r15, %hi(al_set)
	ble r1, r16, .LBB20_8
.LBB20_1:
	ldw r12, r15+%lo(al_set)
	addi r1, r0, 0
	seq r1, r16, r1
	slli r3, r16, 1
	sub r1, r0, r1
	xori r4, r3, 64
	and r1, r4, r1
	xor r3, r3, r1
	stw r14+%lo(al_cap), r3
	addi r4, r0, 4
	jal r31, calloc
	stw r15+%lo(al_set), r1
	beq r1, r0, .LBB20_13
.LBB20_2:
	stw r13+%lo(al_used), r0
	addi r1, r0, 1
	blt r16, r1, .LBB20_7
.LBB20_3:
	addi r17, r0, 2
	add r18, r12, r0
	jal r0, .LBB20_5
.LBB20_4:
	addi r16, r16, -1
	addi r18, r18, 4
	beq r16, r0, .LBB20_7
.LBB20_5:
	ldw r3, r18+0
	bltu r3, r17, .LBB20_4
.LBB20_6:
	jal r31, al_add
	jal r0, .LBB20_4
.LBB20_7:
	add r3, r12, r0
	jal r31, free
.LBB20_8:
	srli r1, r11, 3
	lui r3, 648056
	addi r3, r3, -1615
	mul r6, r1, r3
	ldw r1, r14+%lo(al_cap)
	addi r3, r1, -1
	ldw r4, r15+%lo(al_set)
	addi r5, r0, 1
.LBB20_9:
	and r6, r6, r3
	slli r1, r6, 2
	add r1, r4, r1
	ldw r7, r1+0
	addi r6, r6, 1
	bgtu r7, r5, .LBB20_9
.LBB20_10:
	bne r7, r0, .LBB20_12
.LBB20_11:
	ldw r3, r13+%lo(al_used)
	addi r3, r3, 1
	stw r13+%lo(al_used), r3
.LBB20_12:
	stw r1+0, r11
	ldw r18, sp+4
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.LBB20_13:
	lui r3, %hi(.L.str.52)
	addi r3, r3, %lo(.L.str.52)
	jal r31, f77_die
.Lfunc_end20:
	.size	al_add, .Lfunc_end20-al_add
                                        # -- End function
	.globl	f77_deallocate                  # -- Begin function f77_deallocate
	.p2align	2
	.type	f77_deallocate,@function
f77_deallocate:                         # @f77_deallocate
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	beq r4, r0, .LBB21_2
.LBB21_1:
	ldw r1, r4+0
	bne r1, r0, .LBB21_14
.LBB21_2:
	beq r3, r0, .LBB21_11
.LBB21_3:
	lui r1, %hi(al_cap)
	ldw r1, r1+%lo(al_cap)
	beq r1, r0, .LBB21_9
.LBB21_4:
	srli r5, r3, 3
	lui r6, 648056
	addi r6, r6, -1615
	mul r6, r5, r6
	addi r1, r1, -1
	lui r5, %hi(al_set)
	ldw r5, r5+%lo(al_set)
	and r6, r1, r6
	slli r7, r6, 2
	add r7, r5, r7
	ldw r8, r7+0
	beq r8, r0, .LBB21_9
.LBB21_5:
	beq r8, r3, .LBB21_8
.LBB21_6:
	addi r6, r6, 1
	and r6, r6, r1
	slli r7, r6, 2
	add r7, r5, r7
	ldw r8, r7+0
	beq r8, r0, .LBB21_9
.LBB21_7:
	bne r8, r3, .LBB21_6
.LBB21_8:
	addi r1, r0, 1
	stw r7+0, r1
	jal r31, free
	jal r0, .LBB21_13
.LBB21_9:
	beq r4, r0, .LBB21_15
.LBB21_10:
	addi r1, r0, 2
	stw r4+0, r1
	jal r0, .LBB21_14
.LBB21_11:
	beq r4, r0, .LBB21_16
.LBB21_12:
	addi r1, r0, 1
	stw r4+0, r1
.LBB21_13:
	add r3, r0, r0
.LBB21_14:
	add r1, r3, r0
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.LBB21_15:
	lui r3, %hi(.L.str.4)
	addi r3, r3, %lo(.L.str.4)
	jal r31, f77_die
.LBB21_16:
	lui r3, %hi(.L.str.3)
	addi r3, r3, %lo(.L.str.3)
	jal r31, f77_die
.Lfunc_end21:
	.size	f77_deallocate, .Lfunc_end21-f77_deallocate
                                        # -- End function
	.globl	f77_need_allocated              # -- Begin function f77_need_allocated
	.p2align	2
	.type	f77_need_allocated,@function
f77_need_allocated:                     # @f77_need_allocated
# %bb.0:
	beq r3, r0, .LBB22_2
.LBB22_1:
	jalr r0, r31, 0
.LBB22_2:
	addi sp, sp, -4
	stw sp+0, lr
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	add r1, r4, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, f77_die
.Lfunc_end22:
	.size	f77_need_allocated, .Lfunc_end22-f77_need_allocated
                                        # -- End function
	.globl	f77_dealloc_auto                # -- Begin function f77_dealloc_auto
	.p2align	2
	.type	f77_dealloc_auto,@function
f77_dealloc_auto:                       # @f77_dealloc_auto
# %bb.0:
	beq r3, r0, .LBB23_8
.LBB23_1:
	lui r1, %hi(al_cap)
	ldw r1, r1+%lo(al_cap)
	beq r1, r0, .LBB23_7
.LBB23_2:
	srli r4, r3, 3
	lui r5, 648056
	addi r5, r5, -1615
	mul r5, r4, r5
	addi r1, r1, -1
	lui r4, %hi(al_set)
	ldw r4, r4+%lo(al_set)
	and r5, r1, r5
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB23_7
.LBB23_3:
	beq r7, r3, .LBB23_6
.LBB23_4:
	addi r5, r5, 1
	and r5, r5, r1
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB23_7
.LBB23_5:
	bne r7, r3, .LBB23_4
.LBB23_6:
	addi r1, r0, 1
	stw r6+0, r1
.LBB23_7:
	jal r0, free
.LBB23_8:
	jalr r0, r31, 0
.Lfunc_end23:
	.size	f77_dealloc_auto, .Lfunc_end23-f77_dealloc_auto
                                        # -- End function
	.globl	f77_dfl_fill                    # -- Begin function f77_dfl_fill
	.p2align	2
	.type	f77_dfl_fill,@function
f77_dfl_fill:                           # @f77_dfl_fill
# %bb.0:
	beq r3, r0, .LBB24_8
.LBB24_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r6, r0
	addi r1, r0, 1
	blt r6, r1, .LBB24_7
.LBB24_2:
	add r12, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	jal r0, .LBB24_5
.LBB24_3:
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
.LBB24_4:
	addi r11, r11, -1
	add r14, r14, r12
	beq r11, r0, .LBB24_7
.LBB24_5:
	add r3, r14, r0
	beq r13, r0, .LBB24_3
.LBB24_6:
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	jal r0, .LBB24_4
.LBB24_7:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB24_8:
	jalr r0, r31, 0
.Lfunc_end24:
	.size	f77_dfl_fill, .Lfunc_end24-f77_dfl_fill
                                        # -- End function
	.globl	f77_dta_free                    # -- Begin function f77_dta_free
	.p2align	2
	.type	f77_dta_free,@function
f77_dta_free:                           # @f77_dta_free
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	stw sp+12, r17
	stw sp+8, r18
	stw sp+4, r19
	addi r14, r0, 1
	blt r4, r14, .LBB25_11
.LBB25_1:
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r15, %hi(al_cap)
	lui r1, 648056
	addi r16, r1, -1615
	lui r17, %hi(al_set)
	add r18, r0, r0
	jal r0, .LBB25_5
.LBB25_2:
	stw r6+0, r14
.LBB25_3:
	ldw r3, r19+0
	jal r31, free
	stw r19+0, r0
.LBB25_4:
	addi r18, r18, 1
	beq r18, r12, .LBB25_11
.LBB25_5:
	mul r1, r18, r11
	add r19, r13, r1
	ldw r1, r19+0
	beq r1, r0, .LBB25_4
.LBB25_6:
	ldw r3, r15+%lo(al_cap)
	beq r3, r0, .LBB25_3
.LBB25_7:
	srli r4, r1, 3
	mul r5, r4, r16
	addi r3, r3, -1
	ldw r4, r17+%lo(al_set)
	and r5, r3, r5
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB25_3
.LBB25_8:
	beq r7, r1, .LBB25_2
.LBB25_9:
	addi r5, r5, 1
	and r5, r5, r3
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB25_3
.LBB25_10:
	bne r7, r1, .LBB25_9
	jal r0, .LBB25_2
.LBB25_11:
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r17, sp+12
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.Lfunc_end25:
	.size	f77_dta_free, .Lfunc_end25-f77_dta_free
                                        # -- End function
	.globl	f77_dta_dup                     # -- Begin function f77_dta_dup
	.p2align	2
	.type	f77_dta_dup,@function
f77_dta_dup:                            # @f77_dta_dup
# %bb.0:
	addi sp, sp, -72
	stw sp+0, lr
	stw sp+68, r11
	stw sp+64, r12
	stw sp+60, r13
	stw sp+56, r14
	stw sp+52, r15
	stw sp+48, r16
	stw sp+44, r17
	stw sp+40, r18
	stw sp+36, r19
	stw sp+32, r20
	ldw r1, r3+0
	beq r1, r0, .LBB26_20
.LBB26_1:
	add r13, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r1, r0, 1
	add r15, r1, r0
	blt r4, r1, .LBB26_4
.LBB26_2:
	addi r3, r12, 4
	addi r15, r0, 1
	addi r4, r0, 0
	add r5, r11, r0
.LBB26_3:
	ldw r6, r3+0
	sgt r7, r6, r4
	mul r6, r6, r15
	sub r7, r0, r7
	and r15, r6, r7
	addi r5, r5, -1
	addi r3, r3, 8
	bne r5, r0, .LBB26_3
.LBB26_4:
	mul r3, r15, r13
	xori r4, r3, 1
	sgt r1, r3, r1
	sub r1, r0, r1
	and r1, r4, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB26_21
.LBB26_5:
	add r14, r1, r0
	add r3, r1, r0
	jal r31, al_add
	addi r3, sp, 4
	addi r5, r0, 28
	add r4, r0, r0
	jal r31, memset
	addi r16, r0, 1
	blt r15, r16, .LBB26_17
.LBB26_6:
	addi r17, r12, 8
	addi r18, r12, 4
	addi r19, r0, 1
	add r20, r0, r0
	jal r0, .LBB26_8
.LBB26_7:
	addi r20, r20, 1
	beq r20, r15, .LBB26_17
.LBB26_8:
	blt r11, r19, .LBB26_12
.LBB26_9:
	addi r1, sp, 4
	add r3, r17, r0
	add r5, r11, r0
	add r4, r0, r0
.LBB26_10:
	ldw r6, r1+0
	ldw r7, r3+0
	mul r6, r7, r6
	add r4, r6, r4
	addi r5, r5, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r5, r0, .LBB26_10
.LBB26_11:
	mul r1, r4, r13
	jal r0, .LBB26_13
.LBB26_12:
	add r1, r0, r0
.LBB26_13:
	mul r3, r20, r13
	add r3, r14, r3
	ldw r4, r12+0
	add r4, r4, r1
	add r5, r13, r0
	jal r31, memcpy
	blt r11, r19, .LBB26_7
.LBB26_14:
	addi r1, sp, 4
	add r3, r18, r0
	add r4, r11, r0
.LBB26_15:
	ldw r5, r1+0
	addi r5, r5, 1
	stw r1+0, r5
	ldw r6, r3+0
	blt r5, r6, .LBB26_7
.LBB26_16:
	stw r1+0, r0
	addi r4, r4, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r4, r0, .LBB26_15
	jal r0, .LBB26_7
.LBB26_17:
	stw r12+0, r14
	blt r11, r16, .LBB26_20
.LBB26_18:
	addi r1, r12, 4
.LBB26_19:
	stw r1+4, r16
	ldw r3, r1+0
	mul r16, r3, r16
	addi r11, r11, -1
	addi r1, r1, 8
	bne r11, r0, .LBB26_19
.LBB26_20:
	ldw r20, sp+32
	ldw r19, sp+36
	ldw r18, sp+40
	ldw r17, sp+44
	ldw r16, sp+48
	ldw r15, sp+52
	ldw r14, sp+56
	ldw r13, sp+60
	ldw r12, sp+64
	ldw r11, sp+68
	ldw lr, sp+0
	addi sp, sp, 72
	jalr r0, r31, 0
.LBB26_21:
	lui r3, %hi(.L.str.6)
	addi r3, r3, %lo(.L.str.6)
	jal r31, f77_die
.Lfunc_end26:
	.size	f77_dta_dup, .Lfunc_end26-f77_dta_dup
                                        # -- End function
	.globl	f77_as_pack                     # -- Begin function f77_as_pack
	.p2align	2
	.type	f77_as_pack,@function
f77_as_pack:                            # @f77_as_pack
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	beq r3, r0, .LBB27_11
.LBB27_1:
	addi r1, r0, 1
	blt r4, r1, .LBB27_10
.LBB27_2:
	addi r6, r3, 4
	addi r7, r0, 2
	add r8, r4, r0
	jal r0, .LBB27_4
.LBB27_3:
	mul r1, r9, r1
	addi r8, r8, -1
	addi r6, r6, 8
	beq r8, r0, .LBB27_10
.LBB27_4:
	ldw r9, r6+0
	blt r9, r7, .LBB27_3
.LBB27_5:
	ldw r10, r6+4
	beq r10, r1, .LBB27_3
.LBB27_6:
	add r11, r3, r0
	addi r3, r3, 4
	addi r1, r0, 1
	add r12, r4, r0
.LBB27_7:
	ldw r6, r3+0
	mul r1, r6, r1
	addi r4, r4, -1
	addi r3, r3, 8
	bne r4, r0, .LBB27_7
.LBB27_8:
	add r13, r5, r0
	mul r14, r1, r5
	xori r1, r14, 1
	addi r3, r0, 1
	sgt r3, r14, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB27_13
.LBB27_9:
	addi r7, r0, 1
	add r3, r11, r0
	add r4, r12, r0
	add r5, r13, r0
	add r6, r1, r0
	add r11, r1, r0
	jal r31, f77_as_walk
	add r1, r11, r0
	jal r0, .LBB27_12
.LBB27_10:
	ldw r1, r3+0
	jal r0, .LBB27_12
.LBB27_11:
	add r1, r0, r0
.LBB27_12:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB27_13:
	lui r3, %hi(.L.str.7)
	addi r3, r3, %lo(.L.str.7)
	add r4, r14, r0
	jal r31, f77_die
.Lfunc_end27:
	.size	f77_as_pack, .Lfunc_end27-f77_as_pack
                                        # -- End function
	.p2align	2                               # -- Begin function f77_as_walk
	.type	f77_as_walk,@function
f77_as_walk:                            # @f77_as_walk
# %bb.0:
	addi sp, sp, -76
	stw sp+0, lr
	stw sp+72, r11
	stw sp+68, r12
	stw sp+64, r13
	stw sp+60, r14
	stw sp+56, r15
	stw sp+52, r16
	stw sp+48, r17
	stw sp+44, r18
	stw sp+40, r19
	stw sp+36, r20
	add r11, r7, r0
	add r12, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	addi r1, r0, 1
	addi r4, sp, 4
	add r15, r1, r0
	blt r14, r1, .LBB28_3
.LBB28_1:
	addi r5, r3, 4
	addi r15, r0, 1
	add r6, r14, r0
.LBB28_2:
	stw r4+0, r0
	ldw r7, r5+0
	mul r15, r7, r15
	addi r6, r6, -1
	addi r5, r5, 8
	addi r4, r4, 4
	bne r6, r0, .LBB28_2
.LBB28_3:
	blt r15, r1, .LBB28_18
.LBB28_4:
	ldw r16, r3+0
	addi r17, r3, 4
	addi r18, r3, 8
	addi r19, r0, 1
	add r20, r0, r0
	jal r0, .LBB28_6
.LBB28_5:
	addi r20, r20, 1
	beq r20, r15, .LBB28_18
.LBB28_6:
	addi r1, sp, 4
	blt r14, r19, .LBB28_10
.LBB28_7:
	add r3, r18, r0
	add r5, r14, r0
	add r4, r0, r0
.LBB28_8:
	ldw r6, r1+0
	ldw r7, r3+0
	mul r6, r7, r6
	add r4, r6, r4
	addi r5, r5, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r5, r0, .LBB28_8
.LBB28_9:
	mul r1, r4, r13
	jal r0, .LBB28_11
.LBB28_10:
	add r1, r0, r0
.LBB28_11:
	add r4, r16, r1
	mul r1, r20, r13
	beq r11, r0, .LBB28_13
.LBB28_12:
	add r3, r12, r1
	jal r0, .LBB28_14
.LBB28_13:
	add r1, r12, r1
	add r3, r4, r0
	add r4, r1, r0
.LBB28_14:
	add r5, r13, r0
	jal r31, memcpy
	blt r14, r19, .LBB28_5
.LBB28_15:
	addi r1, sp, 4
	add r3, r17, r0
	add r4, r14, r0
.LBB28_16:
	ldw r5, r1+0
	addi r5, r5, 1
	stw r1+0, r5
	ldw r6, r3+0
	blt r5, r6, .LBB28_5
.LBB28_17:
	stw r1+0, r0
	addi r4, r4, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r4, r0, .LBB28_16
	jal r0, .LBB28_5
.LBB28_18:
	ldw r20, sp+36
	ldw r19, sp+40
	ldw r18, sp+44
	ldw r17, sp+48
	ldw r16, sp+52
	ldw r15, sp+56
	ldw r14, sp+60
	ldw r13, sp+64
	ldw r12, sp+68
	ldw r11, sp+72
	ldw lr, sp+0
	addi sp, sp, 76
	jalr r0, r31, 0
.Lfunc_end28:
	.size	f77_as_walk, .Lfunc_end28-f77_as_walk
                                        # -- End function
	.globl	f77_vec_new                     # -- Begin function f77_vec_new
	.p2align	2
	.type	f77_vec_new,@function
f77_vec_new:                            # @f77_vec_new
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	addi r11, r0, 16
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB29_3
.LBB29_1:
	add r12, r1, r0
	addi r3, r0, 256
	jal r31, malloc
	stw r12+0, r1
	beq r1, r0, .LBB29_3
.LBB29_2:
	stw r12+4, r0
	stw r12+8, r11
	stw r12+12, r11
	add r1, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB29_3:
	lui r3, %hi(.L.str.53)
	addi r3, r3, %lo(.L.str.53)
	jal r31, f77_die
.Lfunc_end29:
	.size	f77_vec_new, .Lfunc_end29-f77_vec_new
                                        # -- End function
	.globl	f77_vec_pushn                   # -- Begin function f77_vec_pushn
	.p2align	2
	.type	f77_vec_pushn,@function
f77_vec_pushn:                          # @f77_vec_pushn
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r3, r0
	ldw r1, r3+4
	bne r1, r0, .LBB30_4
.LBB30_1:
	ldw r1, r11+12
	beq r5, r1, .LBB30_4
.LBB30_2:
	add r12, r4, r0
	ldw r3, r11+0
	ldw r1, r11+8
	addi r4, r0, 1
	sgt r4, r5, r4
	sub r4, r0, r4
	add r13, r5, r0
	xori r5, r5, 1
	and r4, r5, r4
	xori r4, r4, 1
	mul r4, r1, r4
	jal r31, realloc
	beq r1, r0, .LBB30_8
.LBB30_3:
	stw r11+0, r1
	stw r11+12, r13
	add r4, r12, r0
.LBB30_4:
	ldw r3, r11+4
	ldw r1, r11+8
	bne r3, r1, .LBB30_7
.LBB30_5:
	add r12, r4, r0
	ldw r3, r11+0
	ldw r4, r11+12
	addi r5, r0, 1
	sgt r5, r4, r5
	sub r5, r0, r5
	xori r4, r4, 1
	and r4, r4, r5
	xori r4, r4, 1
	mul r1, r1, r4
	slli r4, r1, 1
	jal r31, realloc
	beq r1, r0, .LBB30_8
.LBB30_6:
	stw r11+0, r1
	ldw r1, r11+8
	slli r1, r1, 1
	stw r11+8, r1
	add r4, r12, r0
.LBB30_7:
	ldw r1, r11+0
	ldw r3, r11+4
	ldw r5, r11+12
	mul r3, r5, r3
	add r3, r1, r3
	jal r31, memcpy
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB30_8:
	lui r3, %hi(.L.str.53)
	addi r3, r3, %lo(.L.str.53)
	jal r31, f77_die
.Lfunc_end30:
	.size	f77_vec_pushn, .Lfunc_end30-f77_vec_pushn
                                        # -- End function
	.globl	f77_vec_push                    # -- Begin function f77_vec_push
	.p2align	2
	.type	f77_vec_push,@function
f77_vec_push:                           # @f77_vec_push
# %bb.0:
	addi r5, r0, 16
	jal r0, f77_vec_pushn
.Lfunc_end31:
	.size	f77_vec_push, .Lfunc_end31-f77_vec_push
                                        # -- End function
	.globl	f77_vec_count                   # -- Begin function f77_vec_count
	.p2align	2
	.type	f77_vec_count,@function
f77_vec_count:                          # @f77_vec_count
# %bb.0:
	ldw r1, r3+4
	jalr r0, r31, 0
.Lfunc_end32:
	.size	f77_vec_count, .Lfunc_end32-f77_vec_count
                                        # -- End function
	.globl	f77_vec_take                    # -- Begin function f77_vec_take
	.p2align	2
	.type	f77_vec_take,@function
f77_vec_take:                           # @f77_vec_take
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	ldw r11, r3+0
	jal r31, free
	add r1, r11, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end33:
	.size	f77_vec_take, .Lfunc_end33-f77_vec_take
                                        # -- End function
	.globl	f77_as_unpack                   # -- Begin function f77_as_unpack
	.p2align	2
	.type	f77_as_unpack,@function
f77_as_unpack:                          # @f77_as_unpack
# %bb.0:
	beq r3, r0, .LBB34_3
.LBB34_1:
	ldw r1, r3+0
	beq r6, r1, .LBB34_3
.LBB34_2:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r6, r0
	add r7, r0, r0
	jal r31, f77_as_walk
	add r3, r11, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jal r0, free
.LBB34_3:
	jalr r0, r31, 0
.Lfunc_end34:
	.size	f77_as_unpack, .Lfunc_end34-f77_as_unpack
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cpu_time_r
	.type	.LCPI35_0,@object
.LCPI35_0:
	.quad	0x412e848000000000              # double 1.0E+6
	.size	.LCPI35_0, 8
	.text
	.globl	f77_cpu_time_r
	.p2align	2
	.type	f77_cpu_time_r,@function
f77_cpu_time_r:                         # @f77_cpu_time_r
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r3, r0
	jal r31, clock
	fcvt.d.wu r4, r1
	lui r1, %hi(.LCPI35_0)
	addi r1, r1, %lo(.LCPI35_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	fcvt.s.d r1, r4
	stw r11+0, r1
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end35:
	.size	f77_cpu_time_r, .Lfunc_end35-f77_cpu_time_r
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cpu_time_d
	.type	.LCPI36_0,@object
.LCPI36_0:
	.quad	0x412e848000000000              # double 1.0E+6
	.size	.LCPI36_0, 8
	.text
	.globl	f77_cpu_time_d
	.p2align	2
	.type	f77_cpu_time_d,@function
f77_cpu_time_d:                         # @f77_cpu_time_d
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r3, r0
	jal r31, clock
	fcvt.d.wu r4, r1
	lui r1, %hi(.LCPI36_0)
	addi r1, r1, %lo(.LCPI36_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	stw r11+4, r5
	stw r11+0, r4
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end36:
	.size	f77_cpu_time_d, .Lfunc_end36-f77_cpu_time_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_fraction
	.type	.LCPI37_0,@object
.LCPI37_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI37_0, 8
	.text
	.globl	f77_fraction
	.p2align	2
	.type	f77_fraction,@function
f77_fraction:                           # @f77_fraction
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI37_0)
	addi r1, r1, %lo(.LCPI37_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r6, r4
	bne r1, r0, .LBB37_2
.LBB37_1:
	addi sp, sp, -8
	stw sp+0, lr
	addi r5, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	jal r31, frexp
	add r6, r1, r0
	add r7, r2, r0
	ldw lr, sp+0
	addi sp, sp, 8
.LBB37_2:
	add r1, r6, r0
	add r2, r7, r0
	jalr r0, r31, 0
.Lfunc_end37:
	.size	f77_fraction, .Lfunc_end37-f77_fraction
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_set_exponent
	.type	.LCPI38_0,@object
.LCPI38_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI38_0, 8
	.text
	.globl	f77_set_exponent
	.p2align	2
	.type	f77_set_exponent,@function
f77_set_exponent:                       # @f77_set_exponent
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI38_0)
	addi r1, r1, %lo(.LCPI38_0)
	ldw r9, r1+4
	ldw r8, r1+0
	feq.d r1, r6, r8
	bne r1, r0, .LBB38_2
.LBB38_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	addi r1, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	add r11, r5, r0
	add r5, r1, r0
	jal r31, frexp
	add r3, r1, r0
	add r4, r2, r0
	add r5, r11, r0
	jal r31, ldexp
	add r6, r1, r0
	add r7, r2, r0
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB38_2:
	add r1, r6, r0
	add r2, r7, r0
	jalr r0, r31, 0
.Lfunc_end38:
	.size	f77_set_exponent, .Lfunc_end38-f77_set_exponent
                                        # -- End function
	.globl	f77_scale                       # -- Begin function f77_scale
	.p2align	2
	.type	f77_scale,@function
f77_scale:                              # @f77_scale
# %bb.0:
	add r9, r4, r0
	add r8, r3, r0
	beq r6, r0, .LBB39_2
.LBB39_1:
	add r3, r8, r0
	add r4, r9, r0
	jal r0, ldexp
.LBB39_2:
	addi sp, sp, -4
	stw sp+0, lr
	fcvt.s.d r3, r8
	add r4, r5, r0
	jal r31, ldexpf
	fcvt.d.s r4, r1
	add r1, r4, r0
	add r2, r5, r0
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end39:
	.size	f77_scale, .Lfunc_end39-f77_scale
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_nearest
	.type	.LCPI40_0,@object
.LCPI40_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI40_0, 8
	.type	.LCPI40_2,@object
.LCPI40_2:
	.word	0xff800000                      # float -Inf
	.word	0x7f800000                      # float +Inf
	.size	.LCPI40_2, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI40_1,@object
.LCPI40_1:
	.quad	0xfff0000000000000              # double -Inf
	.quad	0x7ff0000000000000              # double +Inf
	.size	.LCPI40_1, 16
	.text
	.globl	f77_nearest
	.p2align	2
	.type	f77_nearest,@function
f77_nearest:                            # @f77_nearest
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r6, r0
	add r10, r5, r0
	add r9, r4, r0
	lui r1, %hi(.LCPI40_0)
	addi r1, r1, %lo(.LCPI40_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r10, r4
	xori r1, r1, 1
	beq r1, r0, .LBB40_4
.LBB40_1:
	add r8, r3, r0
	beq r7, r0, .LBB40_3
.LBB40_2:
	flt.d r1, r4, r10
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI40_1)
	addi r3, r3, %lo(.LCPI40_1)
	add r1, r3, r1
	ldw r6, r1+4
	ldw r5, r1+0
	add r3, r8, r0
	add r4, r9, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jal r0, nextafter
.LBB40_3:
	fcvt.s.d r3, r8
	flt.d r1, r4, r10
	sub r1, r0, r1
	andi r1, r1, 4
	lui r4, %hi(.LCPI40_2)
	addi r4, r4, %lo(.LCPI40_2)
	add r1, r4, r1
	ldw r4, r1+0
	jal r31, nextafterf
	fcvt.d.s r4, r1
	add r1, r4, r0
	add r2, r5, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.LBB40_4:
	lui r3, %hi(.L.str.8)
	addi r3, r3, %lo(.L.str.8)
	jal r31, f77_die
.Lfunc_end40:
	.size	f77_nearest, .Lfunc_end40-f77_nearest
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_spacing
	.type	.LCPI41_0,@object
.LCPI41_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI41_0, 8
	.type	.LCPI41_1,@object
.LCPI41_1:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI41_1, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI41_2,@object
.LCPI41_2:
	.quad	0x0010000000000000              # double 2.2250738585072014E-308
	.quad	0x3810000000000000              # double 1.1754943508222875E-38
	.size	.LCPI41_2, 16
	.text
	.globl	f77_spacing
	.p2align	2
	.type	f77_spacing,@function
f77_spacing:                            # @f77_spacing
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI41_0)
	addi r1, r1, %lo(.LCPI41_0)
	ldw r9, r1+4
	ldw r8, r1+0
	feq.d r1, r6, r8
	xori r1, r1, 1
	bne r1, r0, .LBB41_2
.LBB41_1:
	addi r1, r0, 0
	seq r1, r5, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI41_2)
	addi r3, r3, %lo(.LCPI41_2)
	add r1, r3, r1
	ldw r5, r1+4
	ldw r4, r1+0
	jal r0, .LBB41_6
.LBB41_2:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	addi r1, r0, 0
	seq r1, r5, r1
	sub r11, r0, r1
	andi r1, r11, 35
	addi r3, r0, -53
	xor r12, r1, r3
	addi r5, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	jal r31, frexp
	ldw r1, sp+4
	add r5, r1, r12
	andi r1, r11, 896
	addi r1, r1, -1022
	bge r5, r1, .LBB41_4
.LBB41_3:
	andi r1, r11, 8
	lui r3, %hi(.LCPI41_2)
	addi r3, r3, %lo(.LCPI41_2)
	add r1, r3, r1
	ldw r5, r1+4
	ldw r4, r1+0
	jal r0, .LBB41_5
.LBB41_4:
	lui r1, %hi(.LCPI41_1)
	addi r1, r1, %lo(.LCPI41_1)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, ldexp
	add r4, r1, r0
	add r5, r2, r0
.LBB41_5:
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB41_6:
	add r1, r4, r0
	add r2, r5, r0
	jalr r0, r31, 0
.Lfunc_end41:
	.size	f77_spacing, .Lfunc_end41-f77_spacing
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_rrspacing
	.type	.LCPI42_0,@object
.LCPI42_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI42_0, 8
	.text
	.globl	f77_rrspacing
	.p2align	2
	.type	f77_rrspacing,@function
f77_rrspacing:                          # @f77_rrspacing
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	add r11, r5, r0
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI42_0)
	addi r1, r1, %lo(.LCPI42_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r6, r4
	bne r1, r0, .LBB42_2
.LBB42_1:
	addi r5, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	jal r31, frexp
	add r3, r1, r0
	add r4, r2, r0
	jal r31, fabs
	addi r3, r0, 0
	seq r3, r11, r3
	sub r3, r0, r3
	andi r3, r3, 45
	xori r5, r3, 53
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
	add r4, r1, r0
	add r5, r2, r0
.LBB42_2:
	add r1, r4, r0
	add r2, r5, r0
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end42:
	.size	f77_rrspacing, .Lfunc_end42-f77_rrspacing
                                        # -- End function
	.globl	f77_modulo_i                    # -- Begin function f77_modulo_i
	.p2align	2
	.type	f77_modulo_i,@function
f77_modulo_i:                           # @f77_modulo_i
# %bb.0:
	beq r4, r0, .LBB43_2
.LBB43_1:
	rem r1, r3, r4
	addi r3, r0, 0
	seq r3, r1, r3
	xor r5, r1, r4
	srai r5, r5, 31
	and r4, r5, r4
	add r1, r4, r1
	sub r3, r0, r3
	and r3, r1, r3
	xor r1, r1, r3
	jalr r0, r31, 0
.LBB43_2:
	addi sp, sp, -4
	stw sp+0, lr
	lui r3, %hi(.L.str.9)
	addi r3, r3, %lo(.L.str.9)
	jal r31, f77_die
.Lfunc_end43:
	.size	f77_modulo_i, .Lfunc_end43-f77_modulo_i
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_modulo_d
	.type	.LCPI44_0,@object
.LCPI44_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI44_0, 8
	.type	.LCPI44_2,@object
.LCPI44_2:
	.quad	0xb690000000000000              # double -7.0064923216240854E-46
	.size	.LCPI44_2, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI44_1,@object
.LCPI44_1:
	.word	0x00000000                      # float 0
	.size	.LCPI44_1, 4
	.text
	.globl	f77_modulo_d
	.p2align	2
	.type	f77_modulo_d,@function
f77_modulo_d:                           # @f77_modulo_d
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r13, r6, r0
	add r12, r5, r0
	add r5, r4, r0
	add r4, r3, r0
	beq r7, r0, .LBB44_3
.LBB44_1:
	add r3, r4, r0
	add r4, r5, r0
	add r5, r12, r0
	add r6, r13, r0
	jal r31, fmod
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI44_0)
	addi r1, r1, %lo(.LCPI44_0)
	ldw r7, r1+4
	ldw r6, r1+0
	feq.d r1, r4, r6
	xori r1, r1, 1
	bne r1, r0, .LBB44_6
.LBB44_2:
	add r3, r6, r0
	add r4, r7, r0
	jal r0, .LBB44_5
.LBB44_3:
	fcvt.s.d r3, r4
	fcvt.s.d r11, r12
	add r4, r11, r0
	jal r31, fmodf
	lui r3, %hi(.LCPI44_1)
	ldw r3, r3+%lo(.LCPI44_1)
	feq.s r4, r1, r3
	xori r4, r4, 1
	bne r4, r0, .LBB44_7
.LBB44_4:
	lui r1, %hi(.LCPI44_0)
	addi r1, r1, %lo(.LCPI44_0)
	ldw r4, r1+4
	ldw r3, r1+0
.LBB44_5:
	add r5, r12, r0
	add r6, r13, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jal r0, copysign
.LBB44_6:
	flt.d r1, r4, r6
	flt.d r3, r12, r6
	xori r3, r3, 1
	xor r1, r3, r1
	fadd.d r8, r12, r4
	sub r1, r0, r1
	xor r3, r2, r9
	and r3, r3, r1
	xor r7, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r6, r8, r1
	jal r0, .LBB44_8
.LBB44_7:
	flt.s r3, r1, r3
	lui r4, %hi(.LCPI44_2)
	addi r4, r4, %lo(.LCPI44_2)
	ldw r7, r4+4
	ldw r6, r4+0
	flt.d r4, r12, r6
	xori r4, r4, 1
	xor r3, r4, r3
	fadd.s r4, r1, r11
	sub r3, r0, r3
	xor r1, r1, r4
	and r1, r1, r3
	xor r1, r4, r1
	fcvt.d.s r6, r1
.LBB44_8:
	add r1, r6, r0
	add r2, r7, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end44:
	.size	f77_modulo_d, .Lfunc_end44-f77_modulo_d
                                        # -- End function
	.globl	f77_date_and_time               # -- Begin function f77_date_and_time
	.p2align	2
	.type	f77_date_and_time,@function
f77_date_and_time:                      # @f77_date_and_time
# %bb.0:
	addi sp, sp, -72
	stw sp+0, lr
	stw sp+68, r11
	stw sp+64, r12
	stw sp+60, r13
	stw sp+56, r14
	stw sp+52, r15
	stw sp+48, r16
	stw sp+44, r17
	stw sp+40, r18
	add r11, r9, r0
	add r12, r8, r0
	add r13, r7, r0
	add r15, r6, r0
	add r16, r5, r0
	add r17, r4, r0
	add r18, r3, r0
	addi r3, sp, 28
	add r4, r0, r0
	jal r31, gettimeofday
	ldw r1, sp+28
	ldw r3, sp+32
	stw sp+24, r3
	stw sp+20, r1
	addi r3, sp, 20
	jal r31, gmtime
	add r14, r1, r0
	beq r18, r0, .LBB45_6
.LBB45_1:
	ldw r1, r14+20
	addi r6, r1, 1900
	ldw r1, r14+16
	addi r7, r1, 1
	ldw r8, r14+12
	lui r5, %hi(.L.str.10)
	addi r5, r5, %lo(.L.str.10)
	addi r3, sp, 4
	addi r4, r0, 16
	jal r31, snprintf
	addi r1, r0, 1
	blt r17, r1, .LBB45_6
.LBB45_2:
	addi r1, r0, 32
	addi r3, r0, 7
	add r4, r0, r0
	jal r0, .LBB45_4
.LBB45_3:
	add r6, r18, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r17, r4, .LBB45_6
.LBB45_4:
	add r5, r1, r0
	bgtu r4, r3, .LBB45_3
.LBB45_5:
	addi r5, sp, 4
	add r5, r5, r4
	ldbu r5, r5+0
	jal r0, .LBB45_3
.LBB45_6:
	lui r17, 67109
	beq r16, r0, .LBB45_12
.LBB45_7:
	ldw r6, r14+8
	ldw r7, r14+4
	ldw r8, r14+0
	ldw r1, sp+36
	addi r3, r17, -557
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 6
	add r9, r1, r3
	lui r5, %hi(.L.str.11)
	addi r5, r5, %lo(.L.str.11)
	addi r3, sp, 4
	addi r4, r0, 16
	jal r31, snprintf
	addi r1, r0, 1
	blt r15, r1, .LBB45_12
.LBB45_8:
	addi r1, r0, 32
	addi r3, r0, 9
	add r4, r0, r0
	jal r0, .LBB45_10
.LBB45_9:
	add r6, r16, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r15, r4, .LBB45_12
.LBB45_10:
	add r5, r1, r0
	bgtu r4, r3, .LBB45_9
.LBB45_11:
	addi r5, sp, 4
	add r5, r5, r4
	ldbu r5, r5+0
	jal r0, .LBB45_9
.LBB45_12:
	beq r13, r0, .LBB45_18
.LBB45_13:
	addi r1, r0, 1
	blt r12, r1, .LBB45_18
.LBB45_14:
	addi r1, r0, 32
	addi r3, r0, 4
	lui r4, %hi(.L.str.12)
	addi r4, r4, %lo(.L.str.12)
	add r5, r0, r0
	jal r0, .LBB45_16
.LBB45_15:
	add r7, r13, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r12, r5, .LBB45_18
.LBB45_16:
	add r6, r1, r0
	bgtu r5, r3, .LBB45_15
.LBB45_17:
	add r6, r5, r4
	ldbu r6, r6+0
	jal r0, .LBB45_15
.LBB45_18:
	beq r11, r0, .LBB45_20
.LBB45_19:
	ldw r1, r14+20
	addi r1, r1, 1900
	stw r11+0, r1
	ldw r1, r14+16
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r14+12
	stw r11+8, r1
	stw r11+12, r0
	ldw r1, r14+8
	stw r11+16, r1
	ldw r1, r14+4
	stw r11+20, r1
	ldw r1, r14+0
	stw r11+24, r1
	ldw r1, sp+36
	addi r3, r17, -557
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 6
	add r1, r1, r3
	stw r11+28, r1
.LBB45_20:
	ldw r18, sp+40
	ldw r17, sp+44
	ldw r16, sp+48
	ldw r15, sp+52
	ldw r14, sp+56
	ldw r13, sp+60
	ldw r12, sp+64
	ldw r11, sp+68
	ldw lr, sp+0
	addi sp, sp, 72
	jalr r0, r31, 0
.Lfunc_end45:
	.size	f77_date_and_time, .Lfunc_end45-f77_date_and_time
                                        # -- End function
	.globl	f77_system_clock                # -- Begin function f77_system_clock
	.p2align	2
	.type	f77_system_clock,@function
f77_system_clock:                       # @f77_system_clock
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r3, sp, 4
	add r4, r0, r0
	jal r31, gettimeofday
	lui r14, 524288
	beq r13, r0, .LBB46_2
.LBB46_1:
	ldw r1, sp+4
	ldw r3, sp+8
	addi r4, r0, 1000
	mul r3, r3, r4
	mulhu r5, r1, r4
	add r3, r5, r3
	mul r1, r1, r4
	ldw r4, sp+12
	lui r5, 67109
	addi r5, r5, -557
	mulh r4, r4, r5
	srli r5, r4, 31
	srai r4, r4, 6
	add r4, r4, r5
	srai r5, r4, 31
	add r5, r3, r5
	add r3, r1, r4
	sltu r1, r3, r1
	add r4, r5, r1
	addi r5, r14, -1
	add r6, r0, r0
	jal r31, __moddi3
	stw r13+0, r1
.LBB46_2:
	beq r12, r0, .LBB46_4
.LBB46_3:
	addi r1, r0, 1000
	stw r12+0, r1
.LBB46_4:
	beq r11, r0, .LBB46_6
.LBB46_5:
	addi r1, r14, -1
	stw r11+0, r1
.LBB46_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end46:
	.size	f77_system_clock, .Lfunc_end46-f77_system_clock
                                        # -- End function
	.globl	f77_random_seed                 # -- Begin function f77_random_seed
	.p2align	2
	.type	f77_random_seed,@function
f77_random_seed:                        # @f77_random_seed
# %bb.0:
	beq r3, r0, .LBB47_2
.LBB47_1:
	addi r1, r0, 4
	stw r3+0, r1
.LBB47_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r11, %hi(f77_rng)
	addi r11, r11, %lo(f77_rng)
	addi r1, r0, 16
	beq r5, r0, .LBB47_5
.LBB47_3:
	add r6, r0, r0
.LBB47_4:
	add r7, r6, r11
	ldw r7, r7+0
	add r8, r5, r6
	stw r8+0, r7
	addi r6, r6, 4
	bne r6, r1, .LBB47_4
.LBB47_5:
	lui r12, %hi(f77_rng+4)
	lui r13, %hi(f77_rng+8)
	lui r14, %hi(f77_rng+12)
	beq r4, r0, .LBB47_10
.LBB47_6:
	add r6, r0, r0
.LBB47_7:
	add r7, r4, r6
	ldw r7, r7+0
	add r8, r6, r11
	stw r8+0, r7
	addi r6, r6, 4
	bne r6, r1, .LBB47_7
.LBB47_8:
	ldw r1, r11+0
	ldw r6, r12+%lo(f77_rng+4)
	or  r1, r6, r1
	ldw r6, r13+%lo(f77_rng+8)
	or  r1, r1, r6
	ldw r6, r14+%lo(f77_rng+12)
	or  r1, r1, r6
	bne r1, r0, .LBB47_10
.LBB47_9:
	addi r1, r0, 1
	stw r11+0, r1
.LBB47_10:
	bne r3, r0, .LBB47_15
.LBB47_11:
	bne r4, r0, .LBB47_15
.LBB47_12:
	bne r5, r0, .LBB47_15
.LBB47_13:
	addi r3, sp, 4
	add r4, r0, r0
	jal r31, gettimeofday
	ldw r1, sp+4
	ldw r3, r11+0
	xor r1, r3, r1
	stw r11+0, r1
	ldw r3, sp+12
	ldw r4, r12+%lo(f77_rng+4)
	xor r3, r4, r3
	stw r12+%lo(f77_rng+4), r3
	ldw r4, r13+%lo(f77_rng+8)
	ldw r5, r14+%lo(f77_rng+12)
	or  r4, r4, r5
	or  r1, r4, r1
	or  r1, r1, r3
	bne r1, r0, .LBB47_15
.LBB47_14:
	addi r1, r0, 1
	stw r11+0, r1
.LBB47_15:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end47:
	.size	f77_random_seed, .Lfunc_end47-f77_random_seed
                                        # -- End function
	.globl	f77_random_seed_d               # -- Begin function f77_random_seed_d
	.p2align	2
	.type	f77_random_seed_d,@function
f77_random_seed_d:                      # @f77_random_seed_d
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	add r11, r5, r0
	beq r4, r0, .LBB48_2
.LBB48_1:
	ldw r1, r4+4
	addi r5, r0, 4
	blt r1, r5, .LBB48_12
.LBB48_2:
	beq r11, r0, .LBB48_4
.LBB48_3:
	ldw r1, r11+4
	addi r5, r0, 3
	ble r1, r5, .LBB48_12
.LBB48_4:
	beq r4, r0, .LBB48_7
.LBB48_5:
	ldw r1, r4+0
	ldw r4, r4+8
	slli r5, r4, 2
	addi r6, r0, 16
	add r7, r0, r0
.LBB48_6:
	ldw r8, r1+0
	addi r4, sp, 20
	add r9, r4, r7
	stw r9+0, r8
	addi r7, r7, 4
	add r1, r1, r5
	bne r7, r6, .LBB48_6
	jal r0, .LBB48_8
.LBB48_7:
	add r4, r0, r0
.LBB48_8:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	addi r5, sp, 4
	and r1, r5, r1
	xor r5, r5, r1
	jal r31, f77_random_seed
	beq r11, r0, .LBB48_11
.LBB48_9:
	addi r1, sp, 4
	addi r3, r0, 4
	add r4, r0, r0
.LBB48_10:
	ldw r5, r1+0
	ldw r6, r11+0
	ldw r7, r11+8
	mul r7, r7, r4
	slli r7, r7, 2
	add r6, r6, r7
	stw r6+0, r5
	addi r4, r4, 1
	addi r1, r1, 4
	bne r4, r3, .LBB48_10
.LBB48_11:
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.LBB48_12:
	lui r3, %hi(.L.str.13)
	addi r3, r3, %lo(.L.str.13)
	jal r31, f77_die
.Lfunc_end48:
	.size	f77_random_seed_d, .Lfunc_end48-f77_random_seed_d
                                        # -- End function
	.globl	f77_date_and_time_d             # -- Begin function f77_date_and_time_d
	.p2align	2
	.type	f77_date_and_time_d,@function
f77_date_and_time_d:                    # @f77_date_and_time_d
# %bb.0:
	addi sp, sp, -44
	stw sp+0, lr
	stw sp+40, r11
	stw sp+36, r12
	beq r9, r0, .LBB49_5
.LBB49_1:
	add r11, r9, r0
	ldw r1, r9+4
	addi r9, r0, 7
	ble r1, r9, .LBB49_6
.LBB49_2:
	addi r12, sp, 4
	add r9, r12, r0
	jal r31, f77_date_and_time
	addi r1, r0, 8
	add r3, r0, r0
.LBB49_3:
	ldw r4, r12+0
	ldw r5, r11+0
	ldw r6, r11+8
	mul r6, r6, r3
	slli r6, r6, 2
	add r5, r5, r6
	stw r5+0, r4
	addi r3, r3, 1
	addi r12, r12, 4
	bne r3, r1, .LBB49_3
.LBB49_4:
	ldw r12, sp+36
	ldw r11, sp+40
	ldw lr, sp+0
	addi sp, sp, 44
	jalr r0, r31, 0
.LBB49_5:
	add r9, r0, r0
	ldw r12, sp+36
	ldw r11, sp+40
	ldw lr, sp+0
	addi sp, sp, 44
	jal r0, f77_date_and_time
.LBB49_6:
	lui r3, %hi(.L.str.14)
	addi r3, r3, %lo(.L.str.14)
	jal r31, f77_die
.Lfunc_end49:
	.size	f77_date_and_time_d, .Lfunc_end49-f77_date_and_time_d
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_random_r
	.type	.LCPI50_0,@object
.LCPI50_0:
	.word	0x33800000                      # float 5.96046448E-8
	.size	.LCPI50_0, 4
	.text
	.globl	f77_random_r
	.p2align	2
	.type	f77_random_r,@function
f77_random_r:                           # @f77_random_r
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	lui r1, %hi(f77_rng+4)
	ldw r4, r1+%lo(f77_rng+4)
	lui r5, %hi(f77_rng)
	slli r6, r4, 2
	add r6, r6, r4
	slli r7, r4, 9
	srli r8, r6, 25
	slli r6, r6, 7
	or  r6, r6, r8
	slli r8, r6, 3
	add r6, r8, r6
	ldw r8, r5+%lo(f77_rng)
	lui r9, %hi(f77_rng+8)
	ldw r10, r9+%lo(f77_rng+8)
	xor r10, r10, r8
	lui lr, %hi(f77_rng+12)
	ldw r11, lr+%lo(f77_rng+12)
	xor r11, r11, r4
	xor r4, r10, r4
	stw r1+%lo(f77_rng+4), r4
	xor r1, r11, r8
	stw r5+%lo(f77_rng), r1
	xor r1, r10, r7
	stw r9+%lo(f77_rng+8), r1
	srli r1, r11, 21
	slli r4, r11, 11
	or  r1, r4, r1
	stw lr+%lo(f77_rng+12), r1
	srli r1, r6, 8
	fcvt.s.wu r1, r1
	lui r4, %hi(.LCPI50_0)
	ldw r4, r4+%lo(.LCPI50_0)
	fmul.s r1, r1, r4
	stw r3+0, r1
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end50:
	.size	f77_random_r, .Lfunc_end50-f77_random_r
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_random_d
	.type	.LCPI51_0,@object
.LCPI51_0:
	.quad	0x4190000000000000              # double 67108864
	.size	.LCPI51_0, 8
	.type	.LCPI51_1,@object
.LCPI51_1:
	.quad	0x3ca0000000000000              # double 1.1102230246251565E-16
	.size	.LCPI51_1, 8
	.text
	.globl	f77_random_d
	.p2align	2
	.type	f77_random_d,@function
f77_random_d:                           # @f77_random_d
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(f77_rng+4)
	ldw r4, r1+%lo(f77_rng+4)
	lui r5, %hi(f77_rng)
	slli r6, r4, 2
	add r6, r6, r4
	slli r7, r4, 9
	srli r8, r6, 25
	slli r6, r6, 7
	or  r6, r6, r8
	slli r8, r6, 3
	add r6, r8, r6
	ldw r8, r5+%lo(f77_rng)
	lui r9, %hi(f77_rng+8)
	ldw r10, r9+%lo(f77_rng+8)
	xor r10, r10, r8
	lui lr, %hi(f77_rng+12)
	ldw r11, lr+%lo(f77_rng+12)
	xor r11, r11, r4
	xor r4, r10, r4
	xor r8, r11, r8
	xor r7, r10, r7
	srli r10, r11, 21
	slli r11, r11, 11
	or  r10, r11, r10
	srli r6, r6, 5
	slli r11, r4, 2
	add r11, r11, r4
	slli r12, r4, 9
	srli r13, r11, 25
	slli r11, r11, 7
	or  r11, r11, r13
	slli r13, r11, 3
	add r11, r13, r11
	xor r7, r8, r7
	xor r10, r10, r4
	xor r4, r7, r4
	stw r1+%lo(f77_rng+4), r4
	xor r1, r10, r8
	stw r5+%lo(f77_rng), r1
	xor r1, r7, r12
	stw r9+%lo(f77_rng+8), r1
	srli r1, r10, 21
	slli r4, r10, 11
	or  r1, r4, r1
	stw lr+%lo(f77_rng+12), r1
	srli r1, r11, 6
	fcvt.d.wu r4, r6
	lui r6, %hi(.LCPI51_0)
	addi r6, r6, %lo(.LCPI51_0)
	ldw r9, r6+4
	ldw r8, r6+0
	fmul.d r4, r4, r8
	fcvt.d.wu r6, r1
	fadd.d r4, r4, r6
	lui r1, %hi(.LCPI51_1)
	addi r1, r1, %lo(.LCPI51_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	stw r3+4, r5
	stw r3+0, r4
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end51:
	.size	f77_random_d, .Lfunc_end51-f77_random_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_random_desc
	.type	.LCPI52_0,@object
.LCPI52_0:
	.quad	0x4190000000000000              # double 67108864
	.size	.LCPI52_0, 8
	.type	.LCPI52_1,@object
.LCPI52_1:
	.quad	0x3ca0000000000000              # double 1.1102230246251565E-16
	.size	.LCPI52_1, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI52_2,@object
.LCPI52_2:
	.word	0x33800000                      # float 5.96046448E-8
	.size	.LCPI52_2, 4
	.text
	.globl	f77_random_desc
	.p2align	2
	.type	f77_random_desc,@function
f77_random_desc:                        # @f77_random_desc
# %bb.0:
	addi sp, sp, -84
	stw sp+0, lr
	stw sp+80, r11
	stw sp+76, r12
	stw sp+72, r13
	stw sp+68, r14
	stw sp+64, r15
	stw sp+60, r16
	stw sp+56, r17
	stw sp+52, r18
	stw sp+48, r19
	stw sp+44, r20
	stw sp+40, r21
	stw sp+36, r22
	stw sp+32, r23
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r3, sp, 4
	addi r5, r0, 28
	add r4, r0, r0
	jal r31, memset
	addi r3, r0, 1
	add r1, r3, r0
	blt r12, r3, .LBB52_3
.LBB52_1:
	addi r4, r13, 4
	addi r1, r0, 1
	addi r5, r0, 0
	add r6, r12, r0
.LBB52_2:
	ldw r7, r4+0
	sgt r8, r7, r5
	mul r1, r7, r1
	sub r7, r0, r8
	and r1, r1, r7
	addi r6, r6, -1
	addi r4, r4, 8
	bne r6, r0, .LBB52_2
.LBB52_3:
	blt r1, r3, .LBB52_17
.LBB52_4:
	addi r4, r13, 4
	lui r3, %hi(f77_rng+4)
	ldw r6, r3+%lo(f77_rng+4)
	lui r5, %hi(f77_rng)
	ldw r8, r5+%lo(f77_rng)
	lui r7, %hi(f77_rng+8)
	ldw lr, r7+%lo(f77_rng+8)
	lui r9, %hi(f77_rng+12)
	ldw r15, r9+%lo(f77_rng+12)
	addi r10, r13, 8
	addi r14, r0, 1
	add r16, r0, r0
	jal r0, .LBB52_6
.LBB52_5:
	addi r16, r16, 1
	beq r16, r1, .LBB52_16
.LBB52_6:
	blt r12, r14, .LBB52_9
.LBB52_7:
	addi r18, sp, 4
	add r19, r10, r0
	add r20, r12, r0
	add r17, r0, r0
.LBB52_8:
	ldw r21, r18+0
	ldw r22, r19+0
	mul r21, r22, r21
	add r17, r21, r17
	addi r20, r20, -1
	addi r19, r19, 8
	addi r18, r18, 4
	bne r20, r0, .LBB52_8
	jal r0, .LBB52_10
.LBB52_9:
	add r17, r0, r0
.LBB52_10:
	slli r18, r6, 2
	add r18, r18, r6
	slli r19, r6, 9
	srli r20, r18, 25
	slli r18, r18, 7
	or  r18, r18, r20
	slli r20, r18, 3
	add r18, r20, r18
	xor lr, lr, r8
	xor r15, r15, r6
	xor r6, lr, r6
	xor r8, r15, r8
	xor lr, lr, r19
	srli r19, r15, 21
	slli r15, r15, 11
	or  r15, r15, r19
	beq r11, r0, .LBB52_12
.LBB52_11:
	srli r18, r18, 5
	slli r19, r6, 2
	add r19, r19, r6
	slli r20, r6, 9
	srli r21, r19, 25
	slli r19, r19, 7
	or  r19, r19, r21
	slli r21, r19, 3
	add r19, r21, r19
	xor lr, r8, lr
	xor r15, r15, r6
	xor r6, lr, r6
	xor r8, r15, r8
	xor lr, lr, r20
	srli r20, r15, 21
	slli r15, r15, 11
	or  r15, r15, r20
	srli r19, r19, 6
	fcvt.d.wu r20, r18
	lui r18, %hi(.LCPI52_0)
	addi r18, r18, %lo(.LCPI52_0)
	ldw r23, r18+4
	ldw r22, r18+0
	fmul.d r20, r20, r22
	fcvt.d.wu r18, r19
	fadd.d r18, r20, r18
	lui r20, %hi(.LCPI52_1)
	addi r20, r20, %lo(.LCPI52_1)
	ldw r23, r20+4
	ldw r22, r20+0
	fmul.d r18, r18, r22
	ldw r20, r13+0
	slli r17, r17, 3
	add r17, r20, r17
	stw r17+4, r19
	stw r17+0, r18
	bge r12, r14, .LBB52_13
	jal r0, .LBB52_5
.LBB52_12:
	srli r18, r18, 8
	fcvt.s.wu r18, r18
	lui r19, %hi(.LCPI52_2)
	ldw r19, r19+%lo(.LCPI52_2)
	fmul.s r18, r18, r19
	ldw r19, r13+0
	slli r17, r17, 2
	add r17, r19, r17
	stw r17+0, r18
	blt r12, r14, .LBB52_5
.LBB52_13:
	addi r17, sp, 4
	add r18, r4, r0
	add r19, r12, r0
.LBB52_14:
	ldw r20, r17+0
	addi r20, r20, 1
	stw r17+0, r20
	ldw r21, r18+0
	blt r20, r21, .LBB52_5
.LBB52_15:
	stw r17+0, r0
	addi r19, r19, -1
	addi r18, r18, 8
	addi r17, r17, 4
	bne r19, r0, .LBB52_14
	jal r0, .LBB52_5
.LBB52_16:
	stw r3+%lo(f77_rng+4), r6
	stw r5+%lo(f77_rng), r8
	stw r7+%lo(f77_rng+8), lr
	stw r9+%lo(f77_rng+12), r15
.LBB52_17:
	ldw r23, sp+32
	ldw r22, sp+36
	ldw r21, sp+40
	ldw r20, sp+44
	ldw r19, sp+48
	ldw r18, sp+52
	ldw r17, sp+56
	ldw r16, sp+60
	ldw r15, sp+64
	ldw r14, sp+68
	ldw r13, sp+72
	ldw r12, sp+76
	ldw r11, sp+80
	ldw lr, sp+0
	addi sp, sp, 84
	jalr r0, r31, 0
.Lfunc_end52:
	.size	f77_random_desc, .Lfunc_end52-f77_random_desc
                                        # -- End function
	.globl	f77_len_trim                    # -- Begin function f77_len_trim
	.p2align	2
	.type	f77_len_trim,@function
f77_len_trim:                           # @f77_len_trim
# %bb.0:
	srai r1, r4, 31
	and r1, r4, r1
	addi r5, r0, 1
	blt r4, r5, .LBB53_5
.LBB53_1:
	addi r3, r3, -1
	addi r5, r0, 32
	addi r6, r0, 2
.LBB53_2:
	add r7, r4, r0
	add r4, r3, r4
	ldbu r4, r4+0
	bne r4, r5, .LBB53_4
.LBB53_3:
	addi r4, r7, -1
	bge r7, r6, .LBB53_2
	jal r0, .LBB53_5
.LBB53_4:
	add r1, r7, r0
.LBB53_5:
	jalr r0, r31, 0
.Lfunc_end53:
	.size	f77_len_trim, .Lfunc_end53-f77_len_trim
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_exponent
	.type	.LCPI54_0,@object
.LCPI54_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI54_0, 8
	.text
	.globl	f77_exponent
	.p2align	2
	.type	f77_exponent,@function
f77_exponent:                           # @f77_exponent
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI54_0)
	addi r1, r1, %lo(.LCPI54_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r3, r6, r4
	add r1, r0, r0
	bne r3, r0, .LBB54_2
.LBB54_1:
	addi sp, sp, -8
	stw sp+0, lr
	addi r5, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	jal r31, frexp
	ldw r1, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
.LBB54_2:
	jalr r0, r31, 0
.Lfunc_end54:
	.size	f77_exponent, .Lfunc_end54-f77_exponent
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_zsqrt
	.type	.LCPI55_0,@object
.LCPI55_0:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI55_0, 8
	.type	.LCPI55_1,@object
.LCPI55_1:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI55_1, 8
	.text
	.globl	f77_zsqrt
	.p2align	2
	.type	f77_zsqrt,@function
f77_zsqrt:                              # @f77_zsqrt
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	stw sp+12, r17
	stw sp+8, r18
	stw sp+4, r19
	add r11, r3, r0
	ldw r19, r4+4
	ldw r18, r4+0
	ldw r13, r4+12
	ldw r12, r4+8
	add r3, r18, r0
	add r4, r19, r0
	add r5, r12, r0
	add r6, r13, r0
	jal r31, hypot
	add r14, r1, r0
	add r15, r2, r0
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r4, r14, r4
	lui r1, %hi(.LCPI55_0)
	addi r1, r1, %lo(.LCPI55_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r14, r1, r0
	add r15, r2, r0
	lui r1, %hi(.LCPI55_1)
	addi r1, r1, %lo(.LCPI55_1)
	ldw r17, r1+4
	ldw r16, r1+0
	fle.d r1, r16, r18
	xori r1, r1, 1
	beq r1, r0, .LBB55_4
.LBB55_1:
	feq.d r1, r14, r16
	add r4, r16, r0
	add r5, r17, r0
	bne r1, r0, .LBB55_3
.LBB55_2:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r14, r14
	fdiv.d r4, r4, r6
.LBB55_3:
	stw r11+4, r5
	stw r11+0, r4
	flt.d r1, r12, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB55_6
.LBB55_4:
	stw r11+4, r15
	stw r11+0, r14
	feq.d r1, r14, r16
	bne r1, r0, .LBB55_6
.LBB55_5:
	fadd.d r4, r14, r14
	fdiv.d r16, r12, r4
.LBB55_6:
	stw r11+12, r17
	stw r11+8, r16
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r17, sp+12
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.Lfunc_end55:
	.size	f77_zsqrt, .Lfunc_end55-f77_zsqrt
                                        # -- End function
	.globl	f77_zexp                        # -- Begin function f77_zexp
	.p2align	2
	.type	f77_zexp,@function
f77_zexp:                               # @f77_zexp
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r4, r0
	add r12, r3, r0
	ldw r4, r4+4
	ldw r3, r11+0
	jal r31, exp
	add r14, r1, r0
	add r15, r2, r0
	ldw r13, r11+12
	ldw r11, r11+8
	add r3, r11, r0
	add r4, r13, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	stw r12+4, r5
	stw r12+0, r4
	add r3, r11, r0
	add r4, r13, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	stw r12+12, r5
	stw r12+8, r4
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end56:
	.size	f77_zexp, .Lfunc_end56-f77_zexp
                                        # -- End function
	.globl	f77_zlog                        # -- Begin function f77_zlog
	.p2align	2
	.type	f77_zlog,@function
f77_zlog:                               # @f77_zlog
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r3, r0
	ldw r12, r4+4
	ldw r13, r4+0
	ldw r14, r4+12
	ldw r15, r4+8
	add r3, r13, r0
	add r4, r12, r0
	add r5, r15, r0
	add r6, r14, r0
	jal r31, hypot
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	stw r11+4, r2
	stw r11+0, r1
	add r3, r15, r0
	add r4, r14, r0
	add r5, r13, r0
	add r6, r12, r0
	jal r31, atan2
	stw r11+12, r2
	stw r11+8, r1
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end57:
	.size	f77_zlog, .Lfunc_end57-f77_zlog
                                        # -- End function
	.globl	f77_zsin                        # -- Begin function f77_zsin
	.p2align	2
	.type	f77_zsin,@function
f77_zsin:                               # @f77_zsin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r11, r3, r0
	ldw r12, r4+4
	ldw r13, r4+0
	ldw r14, r4+12
	ldw r15, r4+8
	add r3, r13, r0
	add r4, r12, r0
	jal r31, sin
	add r16, r1, r0
	add r17, r2, r0
	add r3, r15, r0
	add r4, r14, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	stw r11+4, r5
	stw r11+0, r4
	add r3, r13, r0
	add r4, r12, r0
	jal r31, cos
	add r12, r1, r0
	add r13, r2, r0
	add r3, r15, r0
	add r4, r14, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	stw r11+12, r5
	stw r11+8, r4
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end58:
	.size	f77_zsin, .Lfunc_end58-f77_zsin
                                        # -- End function
	.globl	f77_zcos                        # -- Begin function f77_zcos
	.p2align	2
	.type	f77_zcos,@function
f77_zcos:                               # @f77_zcos
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r11, r3, r0
	ldw r12, r4+4
	ldw r13, r4+0
	ldw r14, r4+12
	ldw r15, r4+8
	add r3, r13, r0
	add r4, r12, r0
	jal r31, cos
	add r16, r1, r0
	add r17, r2, r0
	add r3, r15, r0
	add r4, r14, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	stw r11+4, r5
	stw r11+0, r4
	add r3, r13, r0
	add r4, r12, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fneg.d r12, r4
	add r3, r15, r0
	add r4, r14, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r4, r12
	stw r11+12, r5
	stw r11+8, r4
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end59:
	.size	f77_zcos, .Lfunc_end59-f77_zcos
                                        # -- End function
	.globl	f77i_iabs                       # -- Begin function f77i_iabs
	.p2align	2
	.type	f77i_iabs,@function
f77i_iabs:                              # @f77i_iabs
# %bb.0:
	ldw r1, r3+0
	srai r3, r1, 31
	xor r1, r1, r3
	sub r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end60:
	.size	f77i_iabs, .Lfunc_end60-f77i_iabs
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77i_abs
	.type	.LCPI61_0,@object
.LCPI61_0:
	.word	0x00000000                      # float 0
	.size	.LCPI61_0, 4
	.text
	.globl	f77i_abs
	.p2align	2
	.type	f77i_abs,@function
f77i_abs:                               # @f77i_abs
# %bb.0:
	ldw r1, r3+0
	lui r3, %hi(.LCPI61_0)
	ldw r3, r3+%lo(.LCPI61_0)
	flt.s r3, r1, r3
	sub r3, r0, r3
	lui r4, 524288
	and r3, r3, r4
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end61:
	.size	f77i_abs, .Lfunc_end61-f77i_abs
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_dabs
	.type	.LCPI62_0,@object
.LCPI62_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI62_0, 8
	.text
	.globl	f77i_dabs
	.p2align	2
	.type	f77i_dabs,@function
f77i_dabs:                              # @f77i_dabs
# %bb.0:
	ldw r5, r3+4
	ldw r4, r3+0
	lui r1, %hi(.LCPI62_0)
	addi r1, r1, %lo(.LCPI62_0)
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r4, r6
	fneg.d r6, r4
	xor r3, r7, r5
	sub r1, r0, r1
	and r3, r3, r1
	xor r2, r5, r3
	xor r3, r6, r4
	and r1, r3, r1
	xor r1, r4, r1
	jalr r0, r31, 0
.Lfunc_end62:
	.size	f77i_dabs, .Lfunc_end62-f77i_dabs
                                        # -- End function
	.globl	f77i_sqrt                       # -- Begin function f77i_sqrt
	.p2align	2
	.type	f77i_sqrt,@function
f77i_sqrt:                              # @f77i_sqrt
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end63:
	.size	f77i_sqrt, .Lfunc_end63-f77i_sqrt
                                        # -- End function
	.globl	f77i_dsqrt                      # -- Begin function f77i_dsqrt
	.p2align	2
	.type	f77i_dsqrt,@function
f77i_dsqrt:                             # @f77i_dsqrt
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sqrt
.Lfunc_end64:
	.size	f77i_dsqrt, .Lfunc_end64-f77i_dsqrt
                                        # -- End function
	.globl	f77i_exp                        # -- Begin function f77i_exp
	.p2align	2
	.type	f77i_exp,@function
f77i_exp:                               # @f77i_exp
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, exp
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end65:
	.size	f77i_exp, .Lfunc_end65-f77i_exp
                                        # -- End function
	.globl	f77i_dexp                       # -- Begin function f77i_dexp
	.p2align	2
	.type	f77i_dexp,@function
f77i_dexp:                              # @f77i_dexp
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, exp
.Lfunc_end66:
	.size	f77i_dexp, .Lfunc_end66-f77i_dexp
                                        # -- End function
	.globl	f77i_alog                       # -- Begin function f77i_alog
	.p2align	2
	.type	f77i_alog,@function
f77i_alog:                              # @f77i_alog
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end67:
	.size	f77i_alog, .Lfunc_end67-f77i_alog
                                        # -- End function
	.globl	f77i_dlog                       # -- Begin function f77i_dlog
	.p2align	2
	.type	f77i_dlog,@function
f77i_dlog:                              # @f77i_dlog
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, log
.Lfunc_end68:
	.size	f77i_dlog, .Lfunc_end68-f77i_dlog
                                        # -- End function
	.globl	f77i_alog10                     # -- Begin function f77i_alog10
	.p2align	2
	.type	f77i_alog10,@function
f77i_alog10:                            # @f77i_alog10
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log10
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end69:
	.size	f77i_alog10, .Lfunc_end69-f77i_alog10
                                        # -- End function
	.globl	f77i_dlog10                     # -- Begin function f77i_dlog10
	.p2align	2
	.type	f77i_dlog10,@function
f77i_dlog10:                            # @f77i_dlog10
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, log10
.Lfunc_end70:
	.size	f77i_dlog10, .Lfunc_end70-f77i_dlog10
                                        # -- End function
	.globl	f77i_sin                        # -- Begin function f77i_sin
	.p2align	2
	.type	f77i_sin,@function
f77i_sin:                               # @f77i_sin
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end71:
	.size	f77i_sin, .Lfunc_end71-f77i_sin
                                        # -- End function
	.globl	f77i_dsin                       # -- Begin function f77i_dsin
	.p2align	2
	.type	f77i_dsin,@function
f77i_dsin:                              # @f77i_dsin
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sin
.Lfunc_end72:
	.size	f77i_dsin, .Lfunc_end72-f77i_dsin
                                        # -- End function
	.globl	f77i_cos                        # -- Begin function f77i_cos
	.p2align	2
	.type	f77i_cos,@function
f77i_cos:                               # @f77i_cos
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end73:
	.size	f77i_cos, .Lfunc_end73-f77i_cos
                                        # -- End function
	.globl	f77i_dcos                       # -- Begin function f77i_dcos
	.p2align	2
	.type	f77i_dcos,@function
f77i_dcos:                              # @f77i_dcos
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, cos
.Lfunc_end74:
	.size	f77i_dcos, .Lfunc_end74-f77i_dcos
                                        # -- End function
	.globl	f77i_tan                        # -- Begin function f77i_tan
	.p2align	2
	.type	f77i_tan,@function
f77i_tan:                               # @f77i_tan
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, tan
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end75:
	.size	f77i_tan, .Lfunc_end75-f77i_tan
                                        # -- End function
	.globl	f77i_dtan                       # -- Begin function f77i_dtan
	.p2align	2
	.type	f77i_dtan,@function
f77i_dtan:                              # @f77i_dtan
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, tan
.Lfunc_end76:
	.size	f77i_dtan, .Lfunc_end76-f77i_dtan
                                        # -- End function
	.globl	f77i_asin                       # -- Begin function f77i_asin
	.p2align	2
	.type	f77i_asin,@function
f77i_asin:                              # @f77i_asin
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, asin
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end77:
	.size	f77i_asin, .Lfunc_end77-f77i_asin
                                        # -- End function
	.globl	f77i_dasin                      # -- Begin function f77i_dasin
	.p2align	2
	.type	f77i_dasin,@function
f77i_dasin:                             # @f77i_dasin
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, asin
.Lfunc_end78:
	.size	f77i_dasin, .Lfunc_end78-f77i_dasin
                                        # -- End function
	.globl	f77i_acos                       # -- Begin function f77i_acos
	.p2align	2
	.type	f77i_acos,@function
f77i_acos:                              # @f77i_acos
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, acos
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end79:
	.size	f77i_acos, .Lfunc_end79-f77i_acos
                                        # -- End function
	.globl	f77i_dacos                      # -- Begin function f77i_dacos
	.p2align	2
	.type	f77i_dacos,@function
f77i_dacos:                             # @f77i_dacos
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, acos
.Lfunc_end80:
	.size	f77i_dacos, .Lfunc_end80-f77i_dacos
                                        # -- End function
	.globl	f77i_atan                       # -- Begin function f77i_atan
	.p2align	2
	.type	f77i_atan,@function
f77i_atan:                              # @f77i_atan
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, atan
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end81:
	.size	f77i_atan, .Lfunc_end81-f77i_atan
                                        # -- End function
	.globl	f77i_datan                      # -- Begin function f77i_datan
	.p2align	2
	.type	f77i_datan,@function
f77i_datan:                             # @f77i_datan
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, atan
.Lfunc_end82:
	.size	f77i_datan, .Lfunc_end82-f77i_datan
                                        # -- End function
	.globl	f77i_atan2                      # -- Begin function f77i_atan2
	.p2align	2
	.type	f77i_atan2,@function
f77i_atan2:                             # @f77i_atan2
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r6, r1
	ldw r1, r4+0
	fcvt.d.s r8, r1
	add r3, r6, r0
	add r4, r7, r0
	add r5, r8, r0
	add r6, r9, r0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end83:
	.size	f77i_atan2, .Lfunc_end83-f77i_atan2
                                        # -- End function
	.globl	f77i_datan2                     # -- Begin function f77i_datan2
	.p2align	2
	.type	f77i_datan2,@function
f77i_datan2:                            # @f77i_datan2
# %bb.0:
	ldw r1, r3+4
	ldw r3, r3+0
	ldw r6, r4+4
	ldw r5, r4+0
	add r4, r1, r0
	jal r0, atan2
.Lfunc_end84:
	.size	f77i_datan2, .Lfunc_end84-f77i_datan2
                                        # -- End function
	.globl	f77i_sinh                       # -- Begin function f77i_sinh
	.p2align	2
	.type	f77i_sinh,@function
f77i_sinh:                              # @f77i_sinh
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end85:
	.size	f77i_sinh, .Lfunc_end85-f77i_sinh
                                        # -- End function
	.globl	f77i_dsinh                      # -- Begin function f77i_dsinh
	.p2align	2
	.type	f77i_dsinh,@function
f77i_dsinh:                             # @f77i_dsinh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sinh
.Lfunc_end86:
	.size	f77i_dsinh, .Lfunc_end86-f77i_dsinh
                                        # -- End function
	.globl	f77i_cosh                       # -- Begin function f77i_cosh
	.p2align	2
	.type	f77i_cosh,@function
f77i_cosh:                              # @f77i_cosh
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end87:
	.size	f77i_cosh, .Lfunc_end87-f77i_cosh
                                        # -- End function
	.globl	f77i_dcosh                      # -- Begin function f77i_dcosh
	.p2align	2
	.type	f77i_dcosh,@function
f77i_dcosh:                             # @f77i_dcosh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, cosh
.Lfunc_end88:
	.size	f77i_dcosh, .Lfunc_end88-f77i_dcosh
                                        # -- End function
	.globl	f77i_tanh                       # -- Begin function f77i_tanh
	.p2align	2
	.type	f77i_tanh,@function
f77i_tanh:                              # @f77i_tanh
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, tanh
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end89:
	.size	f77i_tanh, .Lfunc_end89-f77i_tanh
                                        # -- End function
	.globl	f77i_dtanh                      # -- Begin function f77i_dtanh
	.p2align	2
	.type	f77i_dtanh,@function
f77i_dtanh:                             # @f77i_dtanh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, tanh
.Lfunc_end90:
	.size	f77i_dtanh, .Lfunc_end90-f77i_dtanh
                                        # -- End function
	.globl	f77i_aint                       # -- Begin function f77i_aint
	.p2align	2
	.type	f77i_aint,@function
f77i_aint:                              # @f77i_aint
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, trunc
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end91:
	.size	f77i_aint, .Lfunc_end91-f77i_aint
                                        # -- End function
	.globl	f77i_dint                       # -- Begin function f77i_dint
	.p2align	2
	.type	f77i_dint,@function
f77i_dint:                              # @f77i_dint
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, trunc
.Lfunc_end92:
	.size	f77i_dint, .Lfunc_end92-f77i_dint
                                        # -- End function
	.globl	f77i_anint                      # -- Begin function f77i_anint
	.p2align	2
	.type	f77i_anint,@function
f77i_anint:                             # @f77i_anint
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, round
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end93:
	.size	f77i_anint, .Lfunc_end93-f77i_anint
                                        # -- End function
	.globl	f77i_dnint                      # -- Begin function f77i_dnint
	.p2align	2
	.type	f77i_dnint,@function
f77i_dnint:                             # @f77i_dnint
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, round
.Lfunc_end94:
	.size	f77i_dnint, .Lfunc_end94-f77i_dnint
                                        # -- End function
	.globl	f77i_nint                       # -- Begin function f77i_nint
	.p2align	2
	.type	f77i_nint,@function
f77i_nint:                              # @f77i_nint
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, round
	add r4, r1, r0
	add r5, r2, r0
	fcvt.w.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end95:
	.size	f77i_nint, .Lfunc_end95-f77i_nint
                                        # -- End function
	.globl	f77i_idnint                     # -- Begin function f77i_idnint
	.p2align	2
	.type	f77i_idnint,@function
f77i_idnint:                            # @f77i_idnint
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r4, r3+4
	ldw r3, r3+0
	jal r31, round
	add r4, r1, r0
	add r5, r2, r0
	fcvt.w.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end96:
	.size	f77i_idnint, .Lfunc_end96-f77i_idnint
                                        # -- End function
	.globl	f77i_mod                        # -- Begin function f77i_mod
	.p2align	2
	.type	f77i_mod,@function
f77i_mod:                               # @f77i_mod
# %bb.0:
	ldw r1, r3+0
	ldw r3, r4+0
	rem r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end97:
	.size	f77i_mod, .Lfunc_end97-f77i_mod
                                        # -- End function
	.globl	f77i_amod                       # -- Begin function f77i_amod
	.p2align	2
	.type	f77i_amod,@function
f77i_amod:                              # @f77i_amod
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r6, r1
	ldw r1, r4+0
	fcvt.d.s r8, r1
	add r3, r6, r0
	add r4, r7, r0
	add r5, r8, r0
	add r6, r9, r0
	jal r31, fmod
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end98:
	.size	f77i_amod, .Lfunc_end98-f77i_amod
                                        # -- End function
	.globl	f77i_dmod                       # -- Begin function f77i_dmod
	.p2align	2
	.type	f77i_dmod,@function
f77i_dmod:                              # @f77i_dmod
# %bb.0:
	ldw r1, r3+4
	ldw r3, r3+0
	ldw r6, r4+4
	ldw r5, r4+0
	add r4, r1, r0
	jal r0, fmod
.Lfunc_end99:
	.size	f77i_dmod, .Lfunc_end99-f77i_dmod
                                        # -- End function
	.globl	f77i_isign                      # -- Begin function f77i_isign
	.p2align	2
	.type	f77i_isign,@function
f77i_isign:                             # @f77i_isign
# %bb.0:
	ldw r1, r3+0
	srai r3, r1, 31
	xor r1, r1, r3
	sub r1, r1, r3
	ldw r3, r4+0
	addi r4, r0, 0
	slt r3, r3, r4
	sub r4, r0, r1
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end100:
	.size	f77i_isign, .Lfunc_end100-f77i_isign
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77i_sign
	.type	.LCPI101_0,@object
.LCPI101_0:
	.word	0x00000000                      # float 0
	.size	.LCPI101_0, 4
	.text
	.globl	f77i_sign
	.p2align	2
	.type	f77i_sign,@function
f77i_sign:                              # @f77i_sign
# %bb.0:
	ldw r1, r3+0
	lui r3, %hi(.LCPI101_0)
	ldw r3, r3+%lo(.LCPI101_0)
	flt.s r5, r1, r3
	sub r5, r0, r5
	lui r6, 524288
	and r5, r5, r6
	xor r1, r1, r5
	ldw r4, r4+0
	flt.s r3, r4, r3
	sub r3, r0, r3
	and r3, r3, r6
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end101:
	.size	f77i_sign, .Lfunc_end101-f77i_sign
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_dsign
	.type	.LCPI102_0,@object
.LCPI102_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI102_0, 8
	.text
	.globl	f77i_dsign
	.p2align	2
	.type	f77i_dsign,@function
f77i_dsign:                             # @f77i_dsign
# %bb.0:
	addi sp, sp, -12
	stw sp+8, r11
	stw sp+4, r12
	stw sp+0, r13
	ldw r11, r3+4
	ldw r10, r3+0
	lui r1, %hi(.LCPI102_0)
	addi r1, r1, %lo(.LCPI102_0)
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r10, r6
	fneg.d r12, r10
	xor r3, r13, r11
	sub r1, r0, r1
	and r3, r3, r1
	xor r9, r11, r3
	xor r3, r12, r10
	and r1, r3, r1
	xor r8, r10, r1
	ldw r11, r4+4
	ldw r10, r4+0
	flt.d r1, r10, r6
	fneg.d r4, r8
	xor r3, r5, r9
	sub r1, r0, r1
	and r3, r3, r1
	xor r2, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r1, r8, r1
	ldw r13, sp+0
	ldw r12, sp+4
	ldw r11, sp+8
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end102:
	.size	f77i_dsign, .Lfunc_end102-f77i_dsign
                                        # -- End function
	.globl	f77i_idim                       # -- Begin function f77i_idim
	.p2align	2
	.type	f77i_idim,@function
f77i_idim:                              # @f77i_idim
# %bb.0:
	ldw r1, r3+0
	ldw r3, r4+0
	sgt r4, r1, r3
	sub r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end103:
	.size	f77i_idim, .Lfunc_end103-f77i_idim
                                        # -- End function
	.globl	f77i_dim                        # -- Begin function f77i_dim
	.p2align	2
	.type	f77i_dim,@function
f77i_dim:                               # @f77i_dim
# %bb.0:
	ldw r1, r3+0
	ldw r3, r4+0
	flt.s r4, r3, r1
	fsub.s r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end104:
	.size	f77i_dim, .Lfunc_end104-f77i_dim
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_ddim
	.type	.LCPI105_0,@object
.LCPI105_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI105_0, 8
	.text
	.globl	f77i_ddim
	.p2align	2
	.type	f77i_ddim,@function
f77i_ddim:                              # @f77i_ddim
# %bb.0:
	ldw r7, r3+4
	ldw r6, r3+0
	ldw r9, r4+4
	ldw r8, r4+0
	flt.d r1, r8, r6
	fsub.d r4, r6, r8
	lui r3, %hi(.LCPI105_0)
	addi r3, r3, %lo(.LCPI105_0)
	ldw r6, r3+4
	ldw r3, r3+0
	xor r7, r5, r6
	sub r1, r0, r1
	and r7, r7, r1
	xor r2, r6, r7
	xor r4, r4, r3
	and r1, r4, r1
	xor r1, r3, r1
	jalr r0, r31, 0
.Lfunc_end105:
	.size	f77i_ddim, .Lfunc_end105-f77i_ddim
                                        # -- End function
	.globl	f77i_dprod                      # -- Begin function f77i_dprod
	.p2align	2
	.type	f77i_dprod,@function
f77i_dprod:                             # @f77i_dprod
# %bb.0:
	ldw r1, r3+0
	fcvt.d.s r6, r1
	ldw r1, r4+0
	fcvt.d.s r4, r1
	fmul.d r4, r6, r4
	add r1, r4, r0
	add r2, r5, r0
	jalr r0, r31, 0
.Lfunc_end106:
	.size	f77i_dprod, .Lfunc_end106-f77i_dprod
                                        # -- End function
	.globl	f77i_len                        # -- Begin function f77i_len
	.p2align	2
	.type	f77i_len,@function
f77i_len:                               # @f77i_len
# %bb.0:
	add r1, r4, r0
	jalr r0, r31, 0
.Lfunc_end107:
	.size	f77i_len, .Lfunc_end107-f77i_len
                                        # -- End function
	.globl	f77i_index                      # -- Begin function f77i_index
	.p2align	2
	.type	f77i_index,@function
f77i_index:                             # @f77i_index
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r5, r0
	beq r6, r0, .LBB108_6
.LBB108_1:
	add r12, r6, r0
	bgt r6, r11, .LBB108_5
.LBB108_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r0, r0
.LBB108_3:
	add r3, r14, r15
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcmp
	beq r1, r0, .LBB108_7
.LBB108_4:
	addi r15, r15, 1
	add r1, r12, r15
	ble r1, r11, .LBB108_3
.LBB108_5:
	add r1, r0, r0
	jal r0, .LBB108_8
.LBB108_6:
	addi r1, r0, 0
	sgt r1, r11, r1
	jal r0, .LBB108_8
.LBB108_7:
	addi r1, r15, 1
.LBB108_8:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end108:
	.size	f77i_index, .Lfunc_end108-f77i_index
                                        # -- End function
	.globl	f77_index                       # -- Begin function f77_index
	.p2align	2
	.type	f77_index,@function
f77_index:                              # @f77_index
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r4, r0
	beq r6, r0, .LBB109_6
.LBB109_1:
	add r12, r6, r0
	bgt r6, r11, .LBB109_5
.LBB109_2:
	add r13, r5, r0
	add r14, r3, r0
	add r15, r0, r0
.LBB109_3:
	add r3, r14, r15
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcmp
	beq r1, r0, .LBB109_7
.LBB109_4:
	addi r15, r15, 1
	add r1, r12, r15
	ble r1, r11, .LBB109_3
.LBB109_5:
	add r1, r0, r0
	jal r0, .LBB109_8
.LBB109_6:
	addi r1, r0, 0
	sgt r1, r11, r1
	jal r0, .LBB109_8
.LBB109_7:
	addi r1, r15, 1
.LBB109_8:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end109:
	.size	f77_index, .Lfunc_end109-f77_index
                                        # -- End function
	.globl	f77i_aimag                      # -- Begin function f77i_aimag
	.p2align	2
	.type	f77i_aimag,@function
f77i_aimag:                             # @f77i_aimag
# %bb.0:
	ldw r1, r3+4
	jalr r0, r31, 0
.Lfunc_end110:
	.size	f77i_aimag, .Lfunc_end110-f77i_aimag
                                        # -- End function
	.globl	f77i_cabs                       # -- Begin function f77i_cabs
	.p2align	2
	.type	f77i_cabs,@function
f77i_cabs:                              # @f77i_cabs
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	ldw r1, r3+0
	fcvt.d.s r4, r1
	fmul.d r4, r4, r4
	ldw r1, r3+4
	fcvt.d.s r6, r1
	fmul.d r6, r6, r6
	fadd.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end111:
	.size	f77i_cabs, .Lfunc_end111-f77i_cabs
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_csqrt
	.type	.LCPI112_0,@object
.LCPI112_0:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI112_0, 8
	.type	.LCPI112_2,@object
.LCPI112_2:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI112_2, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI112_1,@object
.LCPI112_1:
	.word	0x00000000                      # float 0
	.size	.LCPI112_1, 4
	.text
	.globl	f77i_csqrt
	.p2align	2
	.type	f77i_csqrt,@function
f77i_csqrt:                             # @f77i_csqrt
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r18
	stw sp+4, r19
	ldw r16, r3+0
	ldw r11, r3+4
	fcvt.d.s r14, r16
	fmul.d r4, r14, r14
	fcvt.d.s r12, r11
	fmul.d r6, r12, r12
	fadd.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r18, r1, r0
	add r19, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r4, r18, r4
	lui r1, %hi(.LCPI112_0)
	addi r1, r1, %lo(.LCPI112_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r14, r1, r0
	add r15, r2, r0
	lui r1, %hi(.LCPI112_1)
	ldw r3, r1+%lo(.LCPI112_1)
	fle.s r4, r3, r16
	xori r4, r4, 1
	beq r4, r0, .LBB112_4
.LBB112_1:
	ldw r16, r1+%lo(.LCPI112_1)
	lui r1, %hi(.LCPI112_2)
	addi r1, r1, %lo(.LCPI112_2)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r3, r14, r4
	add r1, r16, r0
	bne r3, r0, .LBB112_3
.LBB112_2:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r14, r14
	fdiv.d r4, r4, r6
	fcvt.s.d r1, r4
.LBB112_3:
	flt.s r3, r11, r16
	fneg.d r4, r14
	xor r6, r5, r15
	sub r3, r0, r3
	and r6, r6, r3
	xor r7, r15, r6
	xor r4, r4, r14
	and r3, r4, r3
	xor r6, r14, r3
	fcvt.s.d r3, r6
	jal r0, .LBB112_6
.LBB112_4:
	fcvt.s.d r1, r14
	lui r4, %hi(.LCPI112_2)
	addi r4, r4, %lo(.LCPI112_2)
	ldw r7, r4+4
	ldw r6, r4+0
	feq.d r4, r14, r6
	bne r4, r0, .LBB112_6
.LBB112_5:
	fadd.d r4, r14, r14
	fdiv.d r4, r12, r4
	fcvt.s.d r3, r4
.LBB112_6:
	add r2, r3, r0
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.Lfunc_end112:
	.size	f77i_csqrt, .Lfunc_end112-f77i_csqrt
                                        # -- End function
	.globl	f77i_cexp                       # -- Begin function f77i_cexp
	.p2align	2
	.type	f77i_cexp,@function
f77i_cexp:                              # @f77i_cexp
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	ldw r1, r3+0
	ldw r11, r3+4
	fcvt.d.s r4, r1
	add r3, r4, r0
	add r4, r5, r0
	jal r31, exp
	add r12, r1, r0
	add r13, r2, r0
	fcvt.d.s r14, r11
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	fcvt.s.d r11, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	fcvt.s.d r2, r4
	add r1, r11, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end113:
	.size	f77i_cexp, .Lfunc_end113-f77i_cexp
                                        # -- End function
	.globl	f77i_clog                       # -- Begin function f77i_clog
	.p2align	2
	.type	f77i_clog,@function
f77i_clog:                              # @f77i_clog
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	ldw r1, r3+0
	ldw r3, r3+4
	fcvt.d.s r12, r1
	fmul.d r4, r12, r12
	fcvt.d.s r14, r3
	fmul.d r6, r14, r14
	fadd.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r11, r4
	add r3, r14, r0
	add r4, r15, r0
	add r5, r12, r0
	add r6, r13, r0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r2, r4
	add r1, r11, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end114:
	.size	f77i_clog, .Lfunc_end114-f77i_clog
                                        # -- End function
	.globl	f77i_csin                       # -- Begin function f77i_csin
	.p2align	2
	.type	f77i_csin,@function
f77i_csin:                              # @f77i_csin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	ldw r1, r3+0
	ldw r11, r3+4
	fcvt.d.s r12, r1
	add r3, r12, r0
	add r4, r13, r0
	jal r31, sin
	add r16, r1, r0
	add r17, r2, r0
	fcvt.d.s r14, r11
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	fcvt.s.d r11, r4
	add r3, r12, r0
	add r4, r13, r0
	jal r31, cos
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
	fcvt.s.d r2, r4
	add r1, r11, r0
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end115:
	.size	f77i_csin, .Lfunc_end115-f77i_csin
                                        # -- End function
	.globl	f77i_ccos                       # -- Begin function f77i_ccos
	.p2align	2
	.type	f77i_ccos,@function
f77i_ccos:                              # @f77i_ccos
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	ldw r1, r3+0
	ldw r11, r3+4
	fcvt.d.s r12, r1
	add r3, r12, r0
	add r4, r13, r0
	jal r31, cos
	add r16, r1, r0
	add r17, r2, r0
	fcvt.d.s r14, r11
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	fcvt.s.d r11, r4
	add r3, r12, r0
	add r4, r13, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fneg.d r12, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r4, r12
	fcvt.s.d r2, r4
	add r1, r11, r0
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end116:
	.size	f77i_ccos, .Lfunc_end116-f77i_ccos
                                        # -- End function
	.globl	f77i_conjg                      # -- Begin function f77i_conjg
	.p2align	2
	.type	f77i_conjg,@function
f77i_conjg:                             # @f77i_conjg
# %bb.0:
	ldw r1, r3+0
	ldw r3, r3+4
	lui r4, 524288
	xor r2, r3, r4
	jalr r0, r31, 0
.Lfunc_end117:
	.size	f77i_conjg, .Lfunc_end117-f77i_conjg
                                        # -- End function
	.globl	f77_strcpy                      # -- Begin function f77_strcpy
	.p2align	2
	.type	f77_strcpy,@function
f77_strcpy:                             # @f77_strcpy
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r13, r6, r0
	add r11, r4, r0
	add r12, r3, r0
	xor r1, r6, r4
	slt r3, r6, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r14, r4, r1
	addi r1, r0, 1
	blt r14, r1, .LBB118_2
.LBB118_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB118_2:
	bge r13, r11, .LBB118_5
.LBB118_3:
	add r1, r12, r14
	sub r3, r11, r14
	addi r4, r0, 32
.LBB118_4:
	stb r1+0, r4
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB118_4
.LBB118_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end118:
	.size	f77_strcpy, .Lfunc_end118-f77_strcpy
                                        # -- End function
	.globl	f77_strcmp                      # -- Begin function f77_strcmp
	.p2align	2
	.type	f77_strcmp,@function
f77_strcmp:                             # @f77_strcmp
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	xor r1, r4, r6
	sgt r7, r4, r6
	sub r7, r0, r7
	and r1, r1, r7
	xor r7, r6, r1
	addi r1, r0, 1
	blt r7, r1, .LBB119_8
.LBB119_1:
	addi r8, r0, 32
	add r9, r0, r0
                                        # implicit-def: $r1
.LBB119_2:
	add r10, r8, r0
	bge r9, r4, .LBB119_4
.LBB119_3:
	add r10, r3, r9
	ldbu r10, r10+0
.LBB119_4:
	add lr, r8, r0
	bge r9, r6, .LBB119_6
.LBB119_5:
	add lr, r5, r9
	ldbu lr, lr+0
.LBB119_6:
	seq r11, r10, lr
	sltu r12, r10, lr
	sub r12, r0, r12
	ori  r12, r12, 1
	xor r1, r1, r12
	sub r11, r0, r11
	and r1, r1, r11
	xor r1, r12, r1
	bne r10, lr, .LBB119_9
.LBB119_7:
	addi r9, r9, 1
	bne r7, r9, .LBB119_2
.LBB119_8:
	add r1, r0, r0
.LBB119_9:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end119:
	.size	f77_strcmp, .Lfunc_end119-f77_strcmp
                                        # -- End function
	.globl	f77_cat                         # -- Begin function f77_cat
	.p2align	2
	.type	f77_cat,@function
f77_cat:                                # @f77_cat
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+4, fp
	addi fp, sp, 28
	stw fp+-4, r11
	stw fp+-8, r12
	stw fp+-12, r13
	stw fp+-16, r14
	stw fp+-20, r15
	add r11, r5, r0
	add r12, r3, r0
	addi r1, r0, 0
	sgt r3, r4, r1
	sub r3, r0, r3
	and r13, r4, r3
	sgt r1, r6, r1
	sub r1, r0, r1
	and r14, r6, r1
	add r3, r14, r13
	add r4, fp, r0
	add r5, lr, r0
	jal r31, f77_block
	add r15, r1, r0
	add r3, r1, r0
	add r4, r12, r0
	add r5, r13, r0
	jal r31, memcpy
	add r3, r15, r13
	add r4, r11, r0
	add r5, r14, r0
	jal r31, memcpy
	add r1, r15, r0
	ldw r15, fp+-20
	ldw r14, fp+-16
	ldw r13, fp+-12
	ldw r12, fp+-8
	ldw r11, fp+-4
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end120:
	.size	f77_cat, .Lfunc_end120-f77_cat
                                        # -- End function
	.p2align	2                               # -- Begin function f77_block
	.type	f77_block,@function
f77_block:                              # @f77_block
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r1, r0, 0
	sgt r1, r3, r1
	sub r15, r0, r1
	lui r14, %hi(fio_blks)
	addi r14, r14, %lo(fio_blks)
	ldw r3, r14+0
	beq r3, r0, .LBB121_3
.LBB121_1:
	ldw r1, r3+4
	bgeu r1, r12, .LBB121_3
.LBB121_2:
	ldw r1, r3+0
	stw r14+0, r1
	jal r31, free
	ldw r3, r14+0
	bne r3, r0, .LBB121_1
.LBB121_3:
	and r15, r13, r15
.LBB121_4:
	add r1, r14, r0
	ldw r14, r14+0
	beq r14, r0, .LBB121_9
.LBB121_5:
	ldw r3, r14+4
	bne r3, r12, .LBB121_10
.LBB121_6:
	ldw r3, r14+8
	bne r3, r11, .LBB121_4
.LBB121_7:
	ldw r3, r14+0
	stw r1+0, r3
	ldw r1, r14+12
	bge r1, r15, .LBB121_10
.LBB121_8:
	add r3, r14, r0
	jal r31, free
.LBB121_9:
	add r14, r0, r0
.LBB121_10:
	beq r14, r0, .LBB121_13
.LBB121_11:
	ldw r1, r14+4
	bne r1, r12, .LBB121_13
.LBB121_12:
	ldw r1, r14+8
	beq r1, r11, .LBB121_15
.LBB121_13:
	addi r1, r0, 48
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 48
	and r1, r3, r1
	xori r13, r1, 48
	addi r3, r13, 16
	jal r31, malloc
	beq r1, r0, .LBB121_16
.LBB121_14:
	add r14, r1, r0
	stw r1+4, r12
	stw r1+8, r11
	stw r1+12, r13
.LBB121_15:
	lui r1, %hi(fio_blks)
	ldw r3, r1+%lo(fio_blks)
	stw r14+0, r3
	stw r1+%lo(fio_blks), r14
	addi r1, r14, 16
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB121_16:
	lui r3, %hi(.L.str.54)
	addi r3, r3, %lo(.L.str.54)
	add r4, r15, r0
	jal r31, f77_die
.Lfunc_end121:
	.size	f77_block, .Lfunc_end121-f77_block
                                        # -- End function
	.globl	f77_repeat                      # -- Begin function f77_repeat
	.p2align	2
	.type	f77_repeat,@function
f77_repeat:                             # @f77_repeat
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+4, fp
	addi fp, sp, 32
	stw fp+-4, r11
	stw fp+-8, r12
	stw fp+-12, r13
	stw fp+-16, r14
	stw fp+-20, r15
	stw fp+-24, r16
	add r11, r5, r0
	addi r1, r0, -1
	ble r5, r1, .LBB122_6
.LBB122_1:
	add r14, r4, r0
	add r12, r3, r0
	addi r1, r0, 0
	sgt r3, r4, r1
	sub r3, r0, r3
	and r13, r4, r3
	mul r3, r11, r13
	mulhu r4, r11, r13
	slt r5, r4, r1
	lui r6, 524288
	addi r6, r6, -1
	sltu r7, r3, r6
	xor r7, r7, r5
	seq r1, r4, r1
	and r1, r7, r1
	xor r1, r5, r1
	sub r1, r0, r1
	xor r3, r3, r6
	and r1, r3, r1
	xor r3, r1, r6
	add r4, fp, r0
	add r5, lr, r0
	jal r31, f77_block
	add r15, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB122_5
.LBB122_2:
	beq r11, r0, .LBB122_5
.LBB122_3:
	add r14, r15, r0
	add r16, r0, r0
.LBB122_4:
	add r3, r14, r0
	add r4, r12, r0
	add r5, r13, r0
	jal r31, memmove
	addi r16, r16, 1
	add r14, r14, r13
	blt r16, r11, .LBB122_4
.LBB122_5:
	add r1, r15, r0
	ldw r16, fp+-24
	ldw r15, fp+-20
	ldw r14, fp+-16
	ldw r13, fp+-12
	ldw r12, fp+-8
	ldw r11, fp+-4
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB122_6:
	lui r3, %hi(.L.str.15)
	addi r3, r3, %lo(.L.str.15)
	add r4, r11, r0
	jal r31, f77_die
.Lfunc_end122:
	.size	f77_repeat, .Lfunc_end122-f77_repeat
                                        # -- End function
	.globl	f77_adjust                      # -- Begin function f77_adjust
	.p2align	2
	.type	f77_adjust,@function
f77_adjust:                             # @f77_adjust
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+4, fp
	addi fp, sp, 24
	stw fp+-4, r11
	stw fp+-8, r12
	stw fp+-12, r13
	stw fp+-16, r14
	add r14, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	add r3, r4, r0
	add r4, fp, r0
	add r5, lr, r0
	jal r31, f77_block
	add r11, r1, r0
	addi r1, r0, 1
	beq r14, r0, .LBB123_7
.LBB123_1:
	add r14, r12, r0
	blt r12, r1, .LBB123_6
.LBB123_2:
	addi r3, r0, 32
	addi r4, r13, -1
	add r5, r12, r0
.LBB123_3:
	add r14, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r3, .LBB123_6
.LBB123_4:
	addi r5, r14, -1
	bgt r14, r1, .LBB123_3
.LBB123_5:
	add r14, r0, r0
.LBB123_6:
	sub r5, r12, r14
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, memset
	add r1, r11, r12
	sub r3, r1, r14
	add r4, r13, r0
	add r5, r14, r0
	jal r31, memmove
	jal r0, .LBB123_14
.LBB123_7:
	blt r12, r1, .LBB123_12
.LBB123_8:
	addi r1, r0, 32
	add r14, r0, r0
.LBB123_9:
	add r3, r13, r14
	ldbu r3, r3+0
	bne r3, r1, .LBB123_13
.LBB123_10:
	addi r14, r14, 1
	bne r12, r14, .LBB123_9
.LBB123_11:
	add r14, r12, r0
	jal r0, .LBB123_13
.LBB123_12:
	add r14, r0, r0
.LBB123_13:
	add r4, r13, r14
	sub r5, r12, r14
	add r3, r11, r0
	jal r31, memmove
	add r1, r11, r12
	sub r3, r1, r14
	addi r4, r0, 32
	add r5, r14, r0
	jal r31, memset
.LBB123_14:
	add r1, r11, r0
	ldw r14, fp+-16
	ldw r13, fp+-12
	ldw r12, fp+-8
	ldw r11, fp+-4
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end123:
	.size	f77_adjust, .Lfunc_end123-f77_adjust
                                        # -- End function
	.globl	f77_scanset                     # -- Begin function f77_scanset
	.p2align	2
	.type	f77_scanset,@function
f77_scanset:                            # @f77_scanset
# %bb.0:
	addi sp, sp, -52
	stw sp+0, lr
	stw sp+48, r11
	stw sp+44, r12
	stw sp+40, r13
	stw sp+36, r14
	stw sp+32, r15
	stw sp+28, r16
	stw sp+24, r17
	stw sp+20, r18
	stw sp+16, r19
	stw sp+12, r20
	stw sp+8, r21
	stw sp+4, r22
	addi r16, r0, 1
	blt r4, r16, .LBB124_7
.LBB124_1:
	add r11, r8, r0
	add r12, r6, r0
	add r13, r5, r0
	add r14, r3, r0
	addi r17, r4, -1
	addi r18, r0, 0
	seq r1, r7, r18
	sub r19, r0, r1
	addi r20, r0, -1
	add r21, r0, r0
                                        # implicit-def: $r15
.LBB124_2:
	xor r1, r21, r17
	and r1, r1, r19
	xor r22, r17, r1
	blt r12, r16, .LBB124_4
.LBB124_3:
	add r1, r14, r22
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r12, r0
	jal r31, memchr
	sne r1, r1, r18
	jal r0, .LBB124_5
.LBB124_4:
	add r1, r0, r0
.LBB124_5:
	seq r3, r1, r11
	addi r4, r22, 1
	xor r5, r15, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r15, r4, r3
	bne r1, r11, .LBB124_8
.LBB124_6:
	addi r21, r21, 1
	addi r17, r17, -1
	bne r17, r20, .LBB124_2
.LBB124_7:
	add r15, r0, r0
.LBB124_8:
	add r1, r15, r0
	ldw r22, sp+4
	ldw r21, sp+8
	ldw r20, sp+12
	ldw r19, sp+16
	ldw r18, sp+20
	ldw r17, sp+24
	ldw r16, sp+28
	ldw r15, sp+32
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jalr r0, r31, 0
.Lfunc_end124:
	.size	f77_scanset, .Lfunc_end124-f77_scanset
                                        # -- End function
	.globl	f77_index_back                  # -- Begin function f77_index_back
	.p2align	2
	.type	f77_index_back,@function
f77_index_back:                         # @f77_index_back
# %bb.0:
	ble r6, r0, .LBB125_6
.LBB125_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r6, r0
	sub r1, r4, r6
	blt r1, r0, .LBB125_5
.LBB125_2:
	add r12, r5, r0
	add r13, r3, r0
.LBB125_3:
	add r14, r1, r0
	add r3, r13, r1
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB125_7
.LBB125_4:
	addi r1, r14, -1
	bgt r14, r0, .LBB125_3
.LBB125_5:
	add r1, r0, r0
	jal r0, .LBB125_8
.LBB125_6:
	addi r1, r0, 0
	sgt r1, r4, r1
	sub r1, r0, r1
	and r1, r4, r1
	addi r1, r1, 1
	jal r0, .LBB125_9
.LBB125_7:
	addi r1, r14, 1
.LBB125_8:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB125_9:
	jalr r0, r31, 0
.Lfunc_end125:
	.size	f77_index_back, .Lfunc_end125-f77_index_back
                                        # -- End function
	.globl	f77_stop                        # -- Begin function f77_stop
	.p2align	2
	.type	f77_stop,@function
f77_stop:                               # @f77_stop
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.16)
	addi r4, r4, %lo(.L.str.16)
	add r5, r11, r0
	add r6, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, fprintf
.Lfunc_end126:
	.size	f77_stop, .Lfunc_end126-f77_stop
                                        # -- End function
	.globl	f77_pause                       # -- Begin function f77_pause
	.p2align	2
	.type	f77_pause,@function
f77_pause:                              # @f77_pause
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.17)
	addi r4, r4, %lo(.L.str.17)
	add r5, r11, r0
	add r6, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, fprintf
.Lfunc_end127:
	.size	f77_pause, .Lfunc_end127-f77_pause
                                        # -- End function
	.globl	f77_wr_begin                    # -- Begin function f77_wr_begin
	.p2align	2
	.type	f77_wr_begin,@function
f77_wr_begin:                           # @f77_wr_begin
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	lui r6, %hi(fio_busy)
	ldbu r7, r6+%lo(fio_busy)
	addi r1, r0, 1
	beq r7, r1, .LBB128_13
.LBB128_1:
	stb r6+%lo(fio_busy), r1
	lui r6, %hi(fio_uend_init)
	ldbu r7, r6+%lo(fio_uend_init)
	bne r7, r0, .LBB128_5
.LBB128_2:
	add r10, r0, r0
	lui r7, %hi(fio_uend)
	addi r7, r7, %lo(fio_uend)
	addi r8, r0, -1
	lui r9, 1
	addi r9, r9, -96
.LBB128_3:
	add lr, r10, r7
	stw lr+0, r8
	addi lr, r10, 4
	add r10, lr, r0
	bne lr, r9, .LBB128_3
.LBB128_4:
	stb r6+%lo(fio_uend_init), r1
.LBB128_5:
	lui r6, %hi(fio_flags_next)
	ldw r7, r6+%lo(fio_flags_next)
	lui r8, %hi(fio_flags)
	stw r8+%lo(fio_flags), r7
	stw r6+%lo(fio_flags_next), r0
	lui r14, %hi(fio_stat)
	stw r14+%lo(fio_stat), r0
	lui r15, %hi(fio_in_guard)
	stb r15+%lo(fio_in_guard), r0
	beq r7, r0, .LBB128_10
.LBB128_6:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	stb r15+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB128_9
.LBB128_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB128_14
.LBB128_8:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xwr_begin
.LBB128_9:
	stb r15+%lo(fio_in_guard), r0
	jal r0, .LBB128_12
.LBB128_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r6, r0, -1
	ble r1, r6, .LBB128_14
.LBB128_11:
	jal r31, fio_xwr_begin
.LBB128_12:
	ldw r1, r14+%lo(fio_stat)
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB128_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.LBB128_14:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end128:
	.size	f77_wr_begin, .Lfunc_end128-f77_wr_begin
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_begin
	.type	fio_xwr_begin,@function
fio_xwr_begin:                          # @fio_xwr_begin
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB129_4
.LBB129_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r4, r0, -1
	lui r5, 1
	addi r5, r5, -96
	add r6, r0, r0
.LBB129_2:
	add r7, r6, r3
	stw r7+0, r4
	addi r6, r6, 4
	bne r6, r5, .LBB129_2
.LBB129_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB129_4:
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r0
	addi r14, r0, 1
	add r3, r13, r0
	add r4, r14, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_out)
	stw r3+%lo(fio_out), r1
	addi r15, r13, -1
	addi r16, r0, 998
	bgtu r15, r16, .LBB129_8
.LBB129_5:
	slli r3, r13, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB129_7
.LBB129_6:
	lui r4, %hi(fio_uform)
	addi r4, r4, %lo(fio_uform)
	add r4, r3, r4
	ldw r4, r4+0
	addi r5, r0, 2
	beq r4, r5, .LBB129_32
.LBB129_7:
	lui r4, %hi(fio_unit)
	stw r4+%lo(fio_unit), r13
	lui r4, %hi(fio_uunf)
	addi r4, r4, %lo(fio_uunf)
	add r4, r3, r4
	stw r4+0, r0
	lui r4, %hi(fio_uaeof)
	addi r4, r4, %lo(fio_uaeof)
	add r3, r3, r4
	stw r3+0, r0
	jal r0, .LBB129_9
.LBB129_8:
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r13
.LBB129_9:
	addi r3, r13, -1000
	addi r4, r0, -999
	bltu r3, r4, .LBB129_12
.LBB129_10:
	slli r5, r13, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB129_12
.LBB129_11:
	lui r6, %hi(fio_uaction)
	addi r6, r6, %lo(fio_uaction)
	add r5, r5, r6
	ldw r5, r5+0
	beq r5, r14, .LBB129_33
.LBB129_12:
	lui r6, %hi(fio_rec_next)
	ldw r5, r6+%lo(fio_rec_next)
	stw r6+%lo(fio_rec_next), r0
	bltu r3, r4, .LBB129_16
.LBB129_13:
	slli r3, r13, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB129_16
.LBB129_14:
	ble r5, r0, .LBB129_35
.LBB129_15:
	addi r4, r5, -1
	lui r5, %hi(fio_urecl)
	addi r5, r5, %lo(fio_urecl)
	add r3, r3, r5
	ldw r3, r3+0
	mul r4, r3, r4
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB129_17
.LBB129_16:
	bne r5, r0, .LBB129_31
.LBB129_17:
	bgtu r15, r16, .LBB129_21
.LBB129_18:
	slli r1, r13, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB129_21
.LBB129_19:
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	bne r3, r0, .LBB129_21
.LBB129_20:
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	stw r1+0, r14
.LBB129_21:
	lui r1, %hi(fio_reading)
	stb r1+%lo(fio_reading), r0
	lui r1, %hi(fio_len)
	stw r1+%lo(fio_len), r0
	lui r1, %hi(fio_col)
	stw r1+%lo(fio_col), r0
	lui r1, %hi(fio_sp)
	stb r1+%lo(fio_sp), r0
	lui r1, %hi(fio_gdepth)
	stw r1+%lo(fio_gdepth), r0
	lui r1, %hi(fio_scale)
	stw r1+%lo(fio_scale), r0
	lui r1, %hi(fio_rep)
	stw r1+%lo(fio_rep), r0
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r14
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	lui r1, %hi(fio_listed)
	beq r12, r0, .LBB129_28
.LBB129_22:
	stw r1+%lo(fio_listed), r0
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_fmt_use
	blt r1, r0, .LBB129_30
.LBB129_23:
	lui r1, %hi(fio_pos)
	stw r1+%lo(fio_pos), r0
	lui r3, %hi(fio_revert)
	addi r4, r0, -1
	stw r3+%lo(fio_revert), r4
	lui r3, %hi(fio_since_data)
	stb r3+%lo(fio_since_data), r0
	lui r3, %hi(fio_fmt)
	ldw r4, r3+%lo(fio_fmt)
	addi r5, r0, 32
	add r3, r0, r0
.LBB129_24:
	add r6, r4, r3
	ldbu r6, r6+0
	bne r6, r5, .LBB129_26
.LBB129_25:
	addi r3, r3, 1
	stw r1+%lo(fio_pos), r3
	jal r0, .LBB129_24
.LBB129_26:
	addi r1, r0, 40
	bne r6, r1, .LBB129_30
.LBB129_27:
	addi r3, r3, 1
	add r1, r3, r0
	jal r0, .LBB129_29
.LBB129_28:
	stw r1+%lo(fio_listed), r14
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	lui r3, %hi(fio_fmt)
	stw r3+%lo(fio_fmt), r1
	addi r1, r0, -1
	add r3, r0, r0
.LBB129_29:
	lui r4, %hi(fio_pos)
	stw r4+%lo(fio_pos), r3
	lui r3, %hi(fio_revert)
	stw r3+%lo(fio_revert), r1
.LBB129_30:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB129_31:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB129_32:
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	lui r5, %hi(.L.str.63)
	addi r5, r5, %lo(.L.str.63)
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	jal r0, .LBB129_34
.LBB129_33:
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	lui r5, %hi(.L.str.65)
	addi r5, r5, %lo(.L.str.65)
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
.LBB129_34:
	addi r3, r0, 2
	add r6, r13, r0
	jal r31, fio_die
.LBB129_35:
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end129:
	.size	fio_xwr_begin, .Lfunc_end129-fio_xwr_begin
                                        # -- End function
	.globl	f77_wr_begin_int                # -- Begin function f77_wr_begin_int
	.p2align	2
	.type	f77_wr_begin_int,@function
f77_wr_begin_int:                       # @f77_wr_begin_int
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	lui r8, %hi(fio_busy)
	ldbu r9, r8+%lo(fio_busy)
	addi r1, r0, 1
	beq r9, r1, .LBB130_13
.LBB130_1:
	stb r8+%lo(fio_busy), r1
	lui r8, %hi(fio_uend_init)
	ldbu r9, r8+%lo(fio_uend_init)
	bne r9, r0, .LBB130_5
.LBB130_2:
	add r11, r0, r0
	lui r9, %hi(fio_uend)
	addi r9, r9, %lo(fio_uend)
	addi r10, r0, -1
	lui lr, 1
	addi lr, lr, -96
.LBB130_3:
	add r12, r11, r9
	stw r12+0, r10
	addi r12, r11, 4
	add r11, r12, r0
	bne r12, lr, .LBB130_3
.LBB130_4:
	stb r8+%lo(fio_uend_init), r1
.LBB130_5:
	lui r8, %hi(fio_flags_next)
	ldw r9, r8+%lo(fio_flags_next)
	lui r10, %hi(fio_flags)
	stw r10+%lo(fio_flags), r9
	stw r8+%lo(fio_flags_next), r0
	lui r16, %hi(fio_stat)
	stw r16+%lo(fio_stat), r0
	lui r17, %hi(fio_in_guard)
	stb r17+%lo(fio_in_guard), r0
	beq r9, r0, .LBB130_10
.LBB130_6:
	add r15, r3, r0
	add r14, r4, r0
	add r13, r5, r0
	add r12, r6, r0
	add r11, r7, r0
	stb r17+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB130_9
.LBB130_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB130_14
.LBB130_8:
	add r3, r15, r0
	add r4, r14, r0
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, fio_xwr_begin_int
.LBB130_9:
	stb r17+%lo(fio_in_guard), r0
	jal r0, .LBB130_12
.LBB130_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r8, r0, -1
	ble r1, r8, .LBB130_14
.LBB130_11:
	jal r31, fio_xwr_begin_int
.LBB130_12:
	ldw r1, r16+%lo(fio_stat)
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB130_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.LBB130_14:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end130:
	.size	f77_wr_begin_int, .Lfunc_end130-f77_wr_begin_int
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_begin_int
	.type	fio_xwr_begin_int,@function
fio_xwr_begin_int:                      # @fio_xwr_begin_int
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	lui r1, %hi(fio_uend_init)
	ldbu r8, r1+%lo(fio_uend_init)
	bne r8, r0, .LBB131_4
.LBB131_1:
	lui r8, %hi(fio_uend)
	addi r8, r8, %lo(fio_uend)
	addi r9, r0, -1
	lui r10, 1
	addi r10, r10, -96
	add lr, r0, r0
.LBB131_2:
	add r11, lr, r8
	stw r11+0, r9
	addi lr, lr, 4
	bne lr, r10, .LBB131_2
.LBB131_3:
	addi r8, r0, 1
	stb r1+%lo(fio_uend_init), r8
.LBB131_4:
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	lui r8, %hi(fio_out)
	stw r8+%lo(fio_out), r1
	lui r1, %hi(fio_unit)
	addi r11, r0, -1
	stw r1+%lo(fio_unit), r11
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r3
	lui r1, %hi(fio_ilen)
	stw r1+%lo(fio_ilen), r4
	lui r1, %hi(fio_inrec)
	stw r1+%lo(fio_inrec), r5
	lui r1, %hi(fio_irec)
	stw r1+%lo(fio_irec), r0
	lui r1, %hi(fio_reading)
	stb r1+%lo(fio_reading), r0
	lui r1, %hi(fio_len)
	stw r1+%lo(fio_len), r0
	lui r1, %hi(fio_col)
	stw r1+%lo(fio_col), r0
	lui r1, %hi(fio_sp)
	stb r1+%lo(fio_sp), r0
	lui r1, %hi(fio_gdepth)
	stw r1+%lo(fio_gdepth), r0
	lui r1, %hi(fio_scale)
	stw r1+%lo(fio_scale), r0
	lui r1, %hi(fio_rep)
	stw r1+%lo(fio_rep), r0
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	lui r3, %hi(fio_first_item)
	addi r1, r0, 1
	stb r3+%lo(fio_first_item), r1
	lui r3, %hi(fio_prev_char)
	stb r3+%lo(fio_prev_char), r0
	beq r6, r0, .LBB131_11
.LBB131_5:
	lui r1, %hi(fio_listed)
	stw r1+%lo(fio_listed), r0
	add r3, r6, r0
	add r4, r7, r0
	jal r31, fio_fmt_use
	blt r1, r0, .LBB131_13
.LBB131_6:
	lui r1, %hi(fio_pos)
	stw r1+%lo(fio_pos), r0
	lui r3, %hi(fio_revert)
	stw r3+%lo(fio_revert), r11
	lui r3, %hi(fio_since_data)
	stb r3+%lo(fio_since_data), r0
	lui r3, %hi(fio_fmt)
	ldw r4, r3+%lo(fio_fmt)
	addi r5, r0, 32
	add r3, r0, r0
.LBB131_7:
	add r6, r4, r3
	ldbu r6, r6+0
	bne r6, r5, .LBB131_9
.LBB131_8:
	addi r3, r3, 1
	stw r1+%lo(fio_pos), r3
	jal r0, .LBB131_7
.LBB131_9:
	addi r1, r0, 40
	bne r6, r1, .LBB131_13
.LBB131_10:
	addi r1, r3, 1
	add r11, r1, r0
	jal r0, .LBB131_12
.LBB131_11:
	lui r3, %hi(fio_listed)
	stw r3+%lo(fio_listed), r1
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	lui r3, %hi(fio_fmt)
	stw r3+%lo(fio_fmt), r1
	add r1, r0, r0
.LBB131_12:
	lui r3, %hi(fio_pos)
	stw r3+%lo(fio_pos), r1
	lui r1, %hi(fio_revert)
	stw r1+%lo(fio_revert), r11
.LBB131_13:
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end131:
	.size	fio_xwr_begin_int, .Lfunc_end131-fio_xwr_begin_int
                                        # -- End function
	.globl	f77_wu_begin                    # -- Begin function f77_wu_begin
	.p2align	2
	.type	f77_wu_begin,@function
f77_wu_begin:                           # @f77_wu_begin
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r4, %hi(fio_busy)
	ldbu r5, r4+%lo(fio_busy)
	addi r1, r0, 1
	beq r5, r1, .LBB132_13
.LBB132_1:
	stb r4+%lo(fio_busy), r1
	lui r4, %hi(fio_uend_init)
	ldbu r5, r4+%lo(fio_uend_init)
	bne r5, r0, .LBB132_5
.LBB132_2:
	add r8, r0, r0
	lui r5, %hi(fio_uend)
	addi r5, r5, %lo(fio_uend)
	addi r6, r0, -1
	lui r7, 1
	addi r7, r7, -96
.LBB132_3:
	add r9, r8, r5
	stw r9+0, r6
	addi r9, r8, 4
	add r8, r9, r0
	bne r9, r7, .LBB132_3
.LBB132_4:
	stb r4+%lo(fio_uend_init), r1
.LBB132_5:
	lui r4, %hi(fio_flags_next)
	ldw r5, r4+%lo(fio_flags_next)
	lui r6, %hi(fio_flags)
	stw r6+%lo(fio_flags), r5
	stw r4+%lo(fio_flags_next), r0
	lui r12, %hi(fio_stat)
	stw r12+%lo(fio_stat), r0
	lui r13, %hi(fio_in_guard)
	stb r13+%lo(fio_in_guard), r0
	beq r5, r0, .LBB132_10
.LBB132_6:
	add r11, r3, r0
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB132_9
.LBB132_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB132_14
.LBB132_8:
	add r3, r11, r0
	jal r31, fio_xwu_begin
.LBB132_9:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB132_12
.LBB132_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r4, r0, -1
	ble r1, r4, .LBB132_14
.LBB132_11:
	jal r31, fio_xwu_begin
.LBB132_12:
	ldw r1, r12+%lo(fio_stat)
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB132_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.LBB132_14:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end132:
	.size	f77_wu_begin, .Lfunc_end132-f77_wu_begin
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwu_begin
	.type	fio_xwu_begin,@function
fio_xwu_begin:                          # @fio_xwu_begin
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB133_4
.LBB133_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r4, r0, -1
	lui r5, 1
	addi r5, r5, -96
	add r6, r0, r0
.LBB133_2:
	add r7, r6, r3
	stw r7+0, r4
	addi r6, r6, 4
	bne r6, r5, .LBB133_2
.LBB133_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB133_4:
	addi r12, r0, 1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_out)
	stw r3+%lo(fio_out), r1
	addi r13, r11, -1
	addi r14, r0, 998
	bgtu r13, r14, .LBB133_8
.LBB133_5:
	slli r3, r11, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB133_7
.LBB133_6:
	lui r4, %hi(fio_uform)
	addi r4, r4, %lo(fio_uform)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r12, .LBB133_23
.LBB133_7:
	lui r4, %hi(fio_unit)
	stw r4+%lo(fio_unit), r11
	lui r4, %hi(fio_uunf)
	addi r4, r4, %lo(fio_uunf)
	add r4, r3, r4
	stw r4+0, r12
	lui r4, %hi(fio_uaeof)
	addi r4, r4, %lo(fio_uaeof)
	add r3, r3, r4
	stw r3+0, r0
	jal r0, .LBB133_9
.LBB133_8:
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r11
.LBB133_9:
	addi r3, r11, -1000
	addi r4, r0, -999
	bltu r3, r4, .LBB133_12
.LBB133_10:
	slli r5, r11, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB133_12
.LBB133_11:
	lui r6, %hi(fio_uaction)
	addi r6, r6, %lo(fio_uaction)
	add r5, r5, r6
	ldw r5, r5+0
	beq r5, r12, .LBB133_24
.LBB133_12:
	lui r6, %hi(fio_rec_next)
	ldw r5, r6+%lo(fio_rec_next)
	stw r6+%lo(fio_rec_next), r0
	bltu r3, r4, .LBB133_16
.LBB133_13:
	slli r3, r11, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB133_16
.LBB133_14:
	ble r5, r0, .LBB133_26
.LBB133_15:
	addi r4, r5, -1
	lui r5, %hi(fio_urecl)
	addi r5, r5, %lo(fio_urecl)
	add r3, r3, r5
	ldw r3, r3+0
	mul r4, r3, r4
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB133_17
.LBB133_16:
	bne r5, r0, .LBB133_22
.LBB133_17:
	bgtu r13, r14, .LBB133_21
.LBB133_18:
	slli r1, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB133_21
.LBB133_19:
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	bne r3, r0, .LBB133_21
.LBB133_20:
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	stw r1+0, r12
.LBB133_21:
	lui r1, %hi(fio_ulen)
	stw r1+%lo(fio_ulen), r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB133_22:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.LBB133_23:
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	lui r5, %hi(.L.str.62)
	addi r5, r5, %lo(.L.str.62)
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	jal r0, .LBB133_25
.LBB133_24:
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	lui r5, %hi(.L.str.65)
	addi r5, r5, %lo(.L.str.65)
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
.LBB133_25:
	addi r3, r0, 2
	add r6, r11, r0
	jal r31, fio_die
.LBB133_26:
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end133:
	.size	fio_xwu_begin, .Lfunc_end133-fio_xwu_begin
                                        # -- End function
	.globl	f77_rd_begin                    # -- Begin function f77_rd_begin
	.p2align	2
	.type	f77_rd_begin,@function
f77_rd_begin:                           # @f77_rd_begin
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	lui r6, %hi(fio_busy)
	ldbu r7, r6+%lo(fio_busy)
	addi r1, r0, 1
	beq r7, r1, .LBB134_13
.LBB134_1:
	stb r6+%lo(fio_busy), r1
	lui r6, %hi(fio_uend_init)
	ldbu r7, r6+%lo(fio_uend_init)
	bne r7, r0, .LBB134_5
.LBB134_2:
	add r10, r0, r0
	lui r7, %hi(fio_uend)
	addi r7, r7, %lo(fio_uend)
	addi r8, r0, -1
	lui r9, 1
	addi r9, r9, -96
.LBB134_3:
	add lr, r10, r7
	stw lr+0, r8
	addi lr, r10, 4
	add r10, lr, r0
	bne lr, r9, .LBB134_3
.LBB134_4:
	stb r6+%lo(fio_uend_init), r1
.LBB134_5:
	lui r6, %hi(fio_flags_next)
	ldw r7, r6+%lo(fio_flags_next)
	lui r8, %hi(fio_flags)
	stw r8+%lo(fio_flags), r7
	stw r6+%lo(fio_flags_next), r0
	lui r14, %hi(fio_stat)
	stw r14+%lo(fio_stat), r0
	lui r15, %hi(fio_in_guard)
	stb r15+%lo(fio_in_guard), r0
	beq r7, r0, .LBB134_10
.LBB134_6:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	stb r15+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB134_9
.LBB134_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB134_14
.LBB134_8:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xrd_begin
.LBB134_9:
	stb r15+%lo(fio_in_guard), r0
	jal r0, .LBB134_12
.LBB134_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r6, r0, -1
	ble r1, r6, .LBB134_14
.LBB134_11:
	jal r31, fio_xrd_begin
.LBB134_12:
	ldw r1, r14+%lo(fio_stat)
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB134_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.LBB134_14:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end134:
	.size	f77_rd_begin, .Lfunc_end134-f77_rd_begin
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_begin
	.type	fio_xrd_begin,@function
fio_xrd_begin:                          # @fio_xrd_begin
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB135_4
.LBB135_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r4, r0, -1
	lui r5, 1
	addi r5, r5, -96
	add r6, r0, r0
.LBB135_2:
	add r7, r6, r3
	stw r7+0, r4
	addi r6, r6, 4
	bne r6, r5, .LBB135_2
.LBB135_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB135_4:
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r0
	add r3, r13, r0
	add r4, r0, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_in)
	stw r3+%lo(fio_in), r1
	addi r3, r13, -1
	addi r4, r0, 998
	bgtu r3, r4, .LBB135_7
.LBB135_5:
	slli r5, r13, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB135_7
.LBB135_6:
	lui r6, %hi(fio_uform)
	addi r6, r6, %lo(fio_uform)
	add r5, r5, r6
	ldw r5, r5+0
	addi r6, r0, 2
	beq r5, r6, .LBB135_24
.LBB135_7:
	lui r5, %hi(fio_unit)
	stw r5+%lo(fio_unit), r13
	addi r5, r13, -1000
	addi r6, r0, -999
	bltu r5, r6, .LBB135_10
.LBB135_8:
	slli r7, r13, 2
	lui r8, %hi(fio_ufile)
	addi r8, r8, %lo(fio_ufile)
	add r8, r7, r8
	ldw r8, r8+0
	beq r8, r0, .LBB135_10
.LBB135_9:
	lui r8, %hi(fio_uaction)
	addi r8, r8, %lo(fio_uaction)
	add r7, r7, r8
	ldw r7, r7+0
	addi r8, r0, 2
	beq r7, r8, .LBB135_25
.LBB135_10:
	bgtu r3, r4, .LBB135_15
.LBB135_11:
	slli r14, r13, 2
	lui r3, %hi(fio_uunf)
	addi r3, r3, %lo(fio_uunf)
	add r3, r14, r3
	stw r3+0, r0
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r3, r14, r3
	stw r3+0, r0
	lui r4, %hi(fio_rec_next)
	ldw r3, r4+%lo(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	bltu r5, r6, .LBB135_19
.LBB135_12:
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r14, r4
	ldw r4, r4+0
	beq r4, r0, .LBB135_19
.LBB135_13:
	ble r3, r0, .LBB135_27
.LBB135_14:
	addi r3, r3, -1
	lui r4, %hi(fio_urecl)
	addi r4, r4, %lo(fio_urecl)
	add r4, r14, r4
	ldw r4, r4+0
	mul r4, r4, r3
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB135_20
.LBB135_15:
	lui r4, %hi(fio_rec_next)
	ldw r3, r4+%lo(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	bltu r5, r6, .LBB135_21
.LBB135_16:
	slli r4, r13, 2
	lui r5, %hi(fio_udirect)
	addi r5, r5, %lo(fio_udirect)
	add r5, r4, r5
	ldw r5, r5+0
	beq r5, r0, .LBB135_21
.LBB135_17:
	ble r3, r0, .LBB135_27
.LBB135_18:
	addi r3, r3, -1
	lui r5, %hi(fio_urecl)
	addi r5, r5, %lo(fio_urecl)
	add r4, r4, r5
	ldw r4, r4+0
	mul r4, r4, r3
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	add r1, r0, r0
	jal r0, .LBB135_22
.LBB135_19:
	bne r3, r0, .LBB135_23
.LBB135_20:
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r14, r1
	ldw r1, r1+0
	jal r0, .LBB135_22
.LBB135_21:
	add r1, r0, r0
	bne r3, r0, .LBB135_23
.LBB135_22:
	lui r3, %hi(fio_bz)
	stw r3+%lo(fio_bz), r1
	add r3, r12, r0
	add r4, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fio_rd_setup
.LBB135_23:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB135_24:
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	lui r5, %hi(.L.str.63)
	addi r5, r5, %lo(.L.str.63)
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	jal r0, .LBB135_26
.LBB135_25:
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	lui r5, %hi(.L.str.66)
	addi r5, r5, %lo(.L.str.66)
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
.LBB135_26:
	addi r3, r0, 2
	add r6, r13, r0
	jal r31, fio_die
.LBB135_27:
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end135:
	.size	fio_xrd_begin, .Lfunc_end135-fio_xrd_begin
                                        # -- End function
	.globl	f77_rd_begin_int                # -- Begin function f77_rd_begin_int
	.p2align	2
	.type	f77_rd_begin_int,@function
f77_rd_begin_int:                       # @f77_rd_begin_int
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	stw sp+12, r17
	stw sp+8, r18
	stw sp+4, r19
	add r15, r3, r0
	lui r1, %hi(fio_busy)
	ldbu r3, r1+%lo(fio_busy)
	addi r17, r0, 1
	beq r3, r17, .LBB136_21
.LBB136_1:
	add r11, r7, r0
	add r12, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	stb r1+%lo(fio_busy), r17
	lui r18, %hi(fio_uend_init)
	ldbu r1, r18+%lo(fio_uend_init)
	bne r1, r0, .LBB136_5
.LBB136_2:
	add r5, r0, r0
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	addi r3, r0, -1
	lui r4, 1
	addi r4, r4, -96
.LBB136_3:
	add r6, r5, r1
	stw r6+0, r3
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB136_3
.LBB136_4:
	stb r18+%lo(fio_uend_init), r17
.LBB136_5:
	lui r1, %hi(fio_flags_next)
	ldw r3, r1+%lo(fio_flags_next)
	lui r4, %hi(fio_flags)
	stw r4+%lo(fio_flags), r3
	stw r1+%lo(fio_flags_next), r0
	lui r16, %hi(fio_stat)
	stw r16+%lo(fio_stat), r0
	lui r19, %hi(fio_in_guard)
	stb r19+%lo(fio_in_guard), r0
	beq r3, r0, .LBB136_14
.LBB136_6:
	stb r19+%lo(fio_in_guard), r17
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB136_13
.LBB136_7:
	lui r1, %hi(fio_noadv)
	ldw r3, r1+%lo(fio_noadv)
	addi r1, r0, -1
	ble r3, r1, .LBB136_22
.LBB136_8:
	ldbu r3, r18+%lo(fio_uend_init)
	bne r3, r0, .LBB136_12
.LBB136_9:
	add r5, r0, r0
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	lui r4, 1
	addi r4, r4, -96
.LBB136_10:
	add r6, r5, r3
	stw r6+0, r1
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB136_10
.LBB136_11:
	stb r18+%lo(fio_uend_init), r17
.LBB136_12:
	lui r3, %hi(stdin)
	ldw r3, r3+%lo(stdin)
	lui r4, %hi(fio_in)
	stw r4+%lo(fio_in), r3
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r1
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r15
	lui r1, %hi(fio_ilen)
	stw r1+%lo(fio_ilen), r14
	lui r1, %hi(fio_inrec)
	stw r1+%lo(fio_inrec), r13
	lui r1, %hi(fio_irec)
	stw r1+%lo(fio_irec), r0
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_rd_setup
.LBB136_13:
	stb r19+%lo(fio_in_guard), r0
	jal r0, .LBB136_20
.LBB136_14:
	lui r1, %hi(fio_noadv)
	ldw r3, r1+%lo(fio_noadv)
	addi r1, r0, -1
	ble r3, r1, .LBB136_22
.LBB136_15:
	ldbu r3, r18+%lo(fio_uend_init)
	bne r3, r0, .LBB136_19
.LBB136_16:
	add r5, r0, r0
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	lui r4, 1
	addi r4, r4, -96
.LBB136_17:
	add r6, r5, r3
	stw r6+0, r1
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB136_17
.LBB136_18:
	stb r18+%lo(fio_uend_init), r17
.LBB136_19:
	lui r3, %hi(stdin)
	ldw r3, r3+%lo(stdin)
	lui r4, %hi(fio_in)
	stw r4+%lo(fio_in), r3
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r1
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r15
	lui r1, %hi(fio_ilen)
	stw r1+%lo(fio_ilen), r14
	lui r1, %hi(fio_inrec)
	stw r1+%lo(fio_inrec), r13
	lui r1, %hi(fio_irec)
	stw r1+%lo(fio_irec), r0
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_rd_setup
.LBB136_20:
	ldw r1, r16+%lo(fio_stat)
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r17, sp+12
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.LBB136_21:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.LBB136_22:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end136:
	.size	f77_rd_begin_int, .Lfunc_end136-f77_rd_begin_int
                                        # -- End function
	.globl	f77_ru_begin                    # -- Begin function f77_ru_begin
	.p2align	2
	.type	f77_ru_begin,@function
f77_ru_begin:                           # @f77_ru_begin
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r4, %hi(fio_busy)
	ldbu r5, r4+%lo(fio_busy)
	addi r1, r0, 1
	beq r5, r1, .LBB137_11
.LBB137_1:
	stb r4+%lo(fio_busy), r1
	lui r4, %hi(fio_uend_init)
	ldbu r5, r4+%lo(fio_uend_init)
	bne r5, r0, .LBB137_5
.LBB137_2:
	add r8, r0, r0
	lui r5, %hi(fio_uend)
	addi r5, r5, %lo(fio_uend)
	addi r6, r0, -1
	lui r7, 1
	addi r7, r7, -96
.LBB137_3:
	add r9, r8, r5
	stw r9+0, r6
	addi r9, r8, 4
	add r8, r9, r0
	bne r9, r7, .LBB137_3
.LBB137_4:
	stb r4+%lo(fio_uend_init), r1
.LBB137_5:
	lui r4, %hi(fio_flags_next)
	ldw r5, r4+%lo(fio_flags_next)
	lui r6, %hi(fio_flags)
	stw r6+%lo(fio_flags), r5
	stw r4+%lo(fio_flags_next), r0
	lui r12, %hi(fio_stat)
	stw r12+%lo(fio_stat), r0
	lui r13, %hi(fio_in_guard)
	stb r13+%lo(fio_in_guard), r0
	beq r5, r0, .LBB137_9
.LBB137_6:
	add r11, r3, r0
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB137_8
.LBB137_7:
	add r3, r11, r0
	jal r31, fio_ru_begin
.LBB137_8:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB137_10
.LBB137_9:
	jal r31, fio_ru_begin
.LBB137_10:
	ldw r1, r12+%lo(fio_stat)
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB137_11:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.Lfunc_end137:
	.size	f77_ru_begin, .Lfunc_end137-f77_ru_begin
                                        # -- End function
	.p2align	2                               # -- Begin function fio_ru_begin
	.type	fio_ru_begin,@function
fio_ru_begin:                           # @fio_ru_begin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	add r12, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	lui r13, %hi(fio_uend)
	addi r13, r13, %lo(fio_uend)
	bne r3, r0, .LBB138_4
.LBB138_1:
	addi r3, r0, -1
	lui r4, 1
	addi r4, r4, -96
	add r5, r0, r0
.LBB138_2:
	add r6, r5, r13
	stw r6+0, r3
	addi r5, r5, 4
	bne r5, r4, .LBB138_2
.LBB138_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB138_4:
	add r3, r12, r0
	add r4, r0, r0
	jal r31, fio_resolve
	add r11, r1, r0
	addi r15, r12, -1
	addi r16, r0, 998
	slli r14, r12, 2
	bgtu r15, r16, .LBB138_7
.LBB138_5:
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB138_7
.LBB138_6:
	lui r1, %hi(fio_uform)
	addi r1, r1, %lo(fio_uform)
	add r1, r14, r1
	ldw r1, r1+0
	addi r3, r0, 1
	beq r1, r3, .LBB138_48
.LBB138_7:
	addi r1, r12, -1000
	addi r3, r0, -999
	bltu r1, r3, .LBB138_10
.LBB138_8:
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r14, r4
	ldw r4, r4+0
	beq r4, r0, .LBB138_10
.LBB138_9:
	lui r4, %hi(fio_uaction)
	addi r4, r4, %lo(fio_uaction)
	add r4, r14, r4
	ldw r4, r4+0
	addi r5, r0, 2
	beq r4, r5, .LBB138_49
.LBB138_10:
	lui r5, %hi(fio_in)
	lui r4, %hi(fio_unit)
	bgtu r15, r16, .LBB138_12
.LBB138_11:
	lui r6, %hi(fio_uwrote)
	addi r6, r6, %lo(fio_uwrote)
	add r6, r14, r6
	stw r6+0, r0
	stw r5+%lo(fio_in), r11
	stw r4+%lo(fio_unit), r12
	lui r4, %hi(fio_uunf)
	addi r4, r4, %lo(fio_uunf)
	add r4, r14, r4
	addi r5, r0, 1
	stw r4+0, r5
	jal r0, .LBB138_13
.LBB138_12:
	stw r5+%lo(fio_in), r11
	stw r4+%lo(fio_unit), r12
.LBB138_13:
	lui r5, %hi(fio_rec_next)
	ldw r4, r5+%lo(fio_rec_next)
	stw r5+%lo(fio_rec_next), r0
	bltu r1, r3, .LBB138_17
.LBB138_14:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB138_17
.LBB138_15:
	ble r4, r0, .LBB138_51
.LBB138_16:
	addi r1, r4, -1
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r3, r14, r3
	ldw r3, r3+0
	mul r4, r3, r1
	add r3, r11, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB138_18
.LBB138_17:
	bne r4, r0, .LBB138_42
.LBB138_18:
	lui r1, %hi(fio_upos)
	stw r1+%lo(fio_upos), r0
	bgtu r15, r16, .LBB138_29
.LBB138_19:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB138_29
.LBB138_20:
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r15, r14, r1
	ldw r13, r15+0
	lui r16, %hi(fio_ureccap)
	ldw r12, r16+%lo(fio_ureccap)
	ble r13, r12, .LBB138_27
.LBB138_21:
	lui r1, 262144
	addi r1, r1, -1
.LBB138_22:
	sgt r3, r12, r1
	slli r4, r12, 1
	xor r5, r13, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r12, r4, r3
	blt r12, r13, .LBB138_22
.LBB138_23:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB138_52
.LBB138_24:
	add r14, r1, r0
	lui r13, %hi(fio_urec)
	ldw r4, r13+%lo(fio_urec)
	ldw r5, r16+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r13+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB138_26
.LBB138_25:
	jal r31, free
.LBB138_26:
	stw r13+%lo(fio_urec), r14
	stw r16+%lo(fio_ureccap), r12
.LBB138_27:
	lui r1, %hi(fio_urec)
	ldw r3, r1+%lo(fio_urec)
	ldw r5, r15+0
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fread
	lui r3, %hi(fio_ulen)
	stw r3+%lo(fio_ulen), r1
	bne r1, r0, .LBB138_41
.LBB138_28:
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	addi r3, r0, 2
	jal r31, fio_die
.LBB138_29:
	add r12, r14, r13
	ldw r1, r12+0
	blt r1, r0, .LBB138_31
.LBB138_30:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r12+0
	bge r1, r3, .LBB138_45
.LBB138_31:
	addi r3, sp, 4
	addi r12, r0, 1
	addi r13, r0, 4
	add r4, r12, r0
	add r5, r13, r0
	add r6, r11, r0
	jal r31, fread
	bne r1, r13, .LBB138_43
.LBB138_32:
	addi r3, sp, 4
	addi r1, r3, 3
	ldbu r1, r1+0
	slli r1, r1, 24
	addi r4, r0, -1
	ble r1, r4, .LBB138_44
.LBB138_33:
	ldhu r4, sp+4
	addi r3, r3, 2
	ldbu r3, r3+0
	slli r3, r3, 16
	or  r3, r4, r3
	or  r12, r3, r1
	lui r15, %hi(fio_ureccap)
	ldw r13, r15+%lo(fio_ureccap)
	lui r16, %hi(fio_urec)
	ble r12, r13, .LBB138_40
.LBB138_34:
	lui r1, 262144
	addi r1, r1, -1
.LBB138_35:
	sgt r3, r13, r1
	slli r4, r13, 1
	xor r5, r12, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r13, r4, r3
	blt r13, r12, .LBB138_35
.LBB138_36:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB138_46
.LBB138_37:
	add r14, r1, r0
	ldw r4, r16+%lo(fio_urec)
	ldw r5, r15+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r16+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB138_39
.LBB138_38:
	jal r31, free
.LBB138_39:
	stw r16+%lo(fio_urec), r14
	stw r15+%lo(fio_ureccap), r13
.LBB138_40:
	ldw r3, r16+%lo(fio_urec)
	addi r13, r0, 1
	add r4, r13, r0
	add r5, r12, r0
	add r6, r11, r0
	jal r31, fread
	lui r3, %hi(fio_ulen)
	stw r3+%lo(fio_ulen), r1
	addi r3, sp, 4
	addi r5, r0, 4
	add r4, r13, r0
	add r6, r11, r0
	jal r31, fread
.LBB138_41:
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB138_42:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	jal r0, .LBB138_47
.LBB138_43:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	stw r1+0, r12
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	add r3, r12, r0
	jal r31, fio_die
.LBB138_44:
	lui r4, %hi(.L.str.93)
	addi r4, r4, %lo(.L.str.93)
	addi r3, r0, 2
	jal r31, fio_die
.LBB138_45:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	addi r3, r0, 1
	stw r1+0, r3
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	jal r31, fio_die
.LBB138_46:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
.LBB138_47:
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.LBB138_48:
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	lui r5, %hi(.L.str.62)
	addi r5, r5, %lo(.L.str.62)
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	jal r0, .LBB138_50
.LBB138_49:
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	lui r5, %hi(.L.str.66)
	addi r5, r5, %lo(.L.str.66)
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
.LBB138_50:
	addi r3, r0, 2
	add r6, r12, r0
	jal r31, fio_die
.LBB138_51:
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	addi r3, r0, 2
	jal r31, fio_die
.LBB138_52:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.Lfunc_end138:
	.size	fio_ru_begin, .Lfunc_end138-fio_ru_begin
                                        # -- End function
	.globl	f77_wr_i                        # -- Begin function f77_wr_i
	.p2align	2
	.type	f77_wr_i,@function
f77_wr_i:                               # @f77_wr_i
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB139_8
.LBB139_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB139_6
.LBB139_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB139_6
.LBB139_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB139_5
.LBB139_4:
	add r3, r11, r0
	jal r31, fio_xwr_i
.LBB139_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB139_7
.LBB139_6:
	jal r31, fio_xwr_i
.LBB139_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB139_8:
	jalr r0, r31, 0
.Lfunc_end139:
	.size	f77_wr_i, .Lfunc_end139-f77_wr_i
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_i
	.type	fio_xwr_i,@function
fio_xwr_i:                              # @fio_xwr_i
# %bb.0:
	addi sp, sp, -1088
	stw sp+0, lr
	stw sp+1084, r11
	stw sp+1080, r12
	stw sp+1076, r13
	stw sp+1072, r14
	stw sp+1068, r15
	add r11, r3, r0
	stw sp+1064, r3
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB140_5
.LBB140_1:
	lui r5, %hi(.L.str.100)
	addi r5, r5, %lo(.L.str.100)
	addi r3, sp, 40
	addi r4, r0, 32
	addi r6, r0, 12
	add r7, r11, r0
	jal r31, snprintf
	ldbu r1, sp+40
	beq r1, r0, .LBB140_4
.LBB140_2:
	addi r3, sp, 40
	addi r11, r3, 1
.LBB140_3:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB140_3
.LBB140_4:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	jal r0, .LBB140_42
.LBB140_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB140_9
.LBB140_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB140_8
.LBB140_7:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	bgt r4, r0, .LBB140_9
.LBB140_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB140_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB140_23
.LBB140_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI140_0)
	addi r4, r4, %lo(.LJTI140_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB140_11:
	addi r3, r0, 79
	seq r3, r1, r3
	addi r4, r0, 66
	seq r1, r1, r4
	sub r3, r0, r3
	andi r3, r3, 7
	xori r4, r3, 4
	sub r1, r0, r1
	xori r3, r3, 5
	and r1, r3, r1
	xor r12, r4, r1
	lui r1, %hi(fio_d)
	ldw r13, r1+%lo(fio_d)
	xori r3, r12, 63
	add r4, r12, r0
	jal r31, __udivsi3
	addi r3, r1, 1
	addi r1, r0, 31
	add r5, r12, r0
	add r4, r0, r0
.LBB140_12:
	sgtu r6, r5, r1
	sub r6, r0, r6
	srl r7, r11, r5
	and r6, r7, r6
	xor r6, r7, r6
	beq r6, r0, .LBB140_14
.LBB140_13:
	addi r4, r4, 1
	add r5, r5, r12
	bne r3, r4, .LBB140_12
.LBB140_14:
	addi r3, r4, 1
	xor r4, r3, r13
	sgt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	xori r4, r3, 1023
	addi r5, r0, 1023
	slt r3, r3, r5
	sub r3, r0, r3
	and r3, r4, r3
	xori r6, r3, 1023
	addi r3, r0, -1
	sll r4, r3, r12
	xor r5, r4, r3
	addi r4, sp, 40
	add r4, r4, r6
	addi r6, r6, -1
	addi r7, r0, 48
	addi r8, r0, 63
	lui r9, %hi(.L.str.110)
	addi r9, r9, %lo(.L.str.110)
	add r10, r0, r0
	jal r0, .LBB140_16
.LBB140_15:
	addi r14, sp, 40
	add r14, r14, r6
	stb r14+0, lr
	addi r6, r6, -1
	add r10, r10, r12
	beq r6, r3, .LBB140_18
.LBB140_16:
	add lr, r7, r0
	bgtu r10, r8, .LBB140_15
.LBB140_17:
	sgtu lr, r10, r1
	sub lr, r0, lr
	srl r14, r11, r10
	and lr, r14, lr
	xor lr, r14, lr
	and lr, lr, r5
	add lr, lr, r9
	ldbu lr, lr+0
	jal r0, .LBB140_15
.LBB140_18:
	stb r4+0, r0
	or  r1, r11, r13
	bne r1, r0, .LBB140_22
.LBB140_19:
	lui r1, %hi(fio_fmt)
	ldw r1, r1+%lo(fio_fmt)
	lui r3, %hi(fio_pos)
	ldw r3, r3+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+-1
	addi r4, r0, 48
	bne r3, r4, .LBB140_22
.LBB140_20:
	ldbu r1, r1+-2
	addi r3, r0, 46
	bne r1, r3, .LBB140_22
.LBB140_21:
	stb sp+40, r0
.LBB140_22:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 40
	jal r31, fio_field
	jal r0, .LBB140_38
.LBB140_23:
	beq r1, r0, .LBB140_42
.LBB140_24:
	stb sp+40, r1
	addi r6, sp, 40
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB140_26
.LBB140_25:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB140_26:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.94)
	addi r7, r7, %lo(.L.str.94)
	addi r3, r0, 2
	jal r31, fio_die
.LBB140_27:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB140_32
.LBB140_28:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB140_31
.LBB140_29:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB140_30:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB140_30
.LBB140_31:
	add r11, r12, r0
.LBB140_32:
	addi r12, sp, 1064
.LBB140_33:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB140_33
	jal r0, .LBB140_38
.LBB140_34:
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	addi r13, r0, 2
	blt r1, r13, .LBB140_37
.LBB140_35:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB140_36:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB140_36
.LBB140_37:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	andi r1, r1, 18
	xori r3, r1, 84
	jal r31, fio_putc
.LBB140_38:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB140_40
.LBB140_39:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB140_40:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB140_42
.LBB140_41:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB140_42:
	ldw r15, sp+1068
	ldw r14, sp+1072
	ldw r13, sp+1076
	ldw r12, sp+1080
	ldw r11, sp+1084
	ldw lr, sp+0
	addi sp, sp, 1088
	jalr r0, r31, 0
.LBB140_43:
	lui r3, %hi(fio_d)
	stw r3+%lo(fio_d), r0
.LBB140_44:
	lui r15, %hi(fio_d)
	ldw r3, r15+%lo(fio_d)
	addi r14, r0, 1
	blt r3, r14, .LBB140_47
.LBB140_45:
	srai r1, r11, 31
	xor r3, r11, r1
	sub r6, r3, r1
	lui r5, %hi(.L.str.95)
	addi r5, r5, %lo(.L.str.95)
	addi r12, sp, 8
	addi r4, r0, 32
	add r3, r12, r0
	jal r31, snprintf
	add r3, r12, r0
	jal r31, strlen
	add r13, r1, r0
	addi r1, r0, 0
	slt r1, r11, r1
	lui r3, %hi(.L.str.69)
	addi r3, r3, %lo(.L.str.69)
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r11, r3, r1
	ldw r1, r15+%lo(fio_d)
	sgt r3, r1, r13
	sub r1, r1, r13
	sub r3, r0, r3
	and r7, r1, r3
	lui r5, %hi(.L.str.96)
	addi r5, r5, %lo(.L.str.96)
	addi r3, sp, 40
	addi r4, r0, 1024
	add r6, r11, r0
	add r8, r0, r0
	add r9, r12, r0
	jal r31, snprintf
	ldw r1, r15+%lo(fio_d)
	blt r13, r1, .LBB140_54
.LBB140_46:
	lui r5, %hi(.L.str.98)
	addi r5, r5, %lo(.L.str.98)
	addi r3, sp, 40
	addi r4, r0, 1024
	addi r7, sp, 8
	jal r0, .LBB140_53
.LBB140_47:
	addi r3, r0, 73
	bne r1, r3, .LBB140_52
.LBB140_48:
	lui r1, %hi(fio_fmt)
	ldw r1, r1+%lo(fio_fmt)
	lui r3, %hi(fio_pos)
	ldw r3, r3+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+-1
	addi r4, r0, 48
	bne r3, r4, .LBB140_52
.LBB140_49:
	bne r11, r0, .LBB140_52
.LBB140_50:
	ldbu r1, r1+-2
	andi r1, r1, 255
	addi r3, r0, 46
	bne r1, r3, .LBB140_52
.LBB140_51:
	stb sp+40, r0
	jal r0, .LBB140_54
.LBB140_52:
	lui r5, %hi(.L.str.99)
	addi r5, r5, %lo(.L.str.99)
	addi r3, sp, 40
	addi r4, r0, 1024
.LBB140_53:
	add r6, r11, r0
	jal r31, snprintf
.LBB140_54:
	lui r1, %hi(fio_sp)
	ldbu r1, r1+%lo(fio_sp)
	bne r1, r14, .LBB140_59
.LBB140_55:
	ldbu r1, sp+40
	beq r1, r0, .LBB140_59
.LBB140_56:
	addi r13, r0, 43
	beq r1, r13, .LBB140_59
.LBB140_57:
	addi r3, r0, 45
	beq r1, r3, .LBB140_59
.LBB140_58:
	addi r11, sp, 40
	addi r12, r11, 1
	add r3, r11, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r11, r0
	jal r31, memmove
	stb sp+40, r13
.LBB140_59:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 40
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r14, .LBB140_39
	jal r0, .LBB140_40
.Lfunc_end140:
	.size	fio_xwr_i, .Lfunc_end140-fio_xwr_i
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI140_0,@object
.LJTI140_0:
	.word	.LBB140_27
	.word	.LBB140_11
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_43
	.word	.LBB140_24
	.word	.LBB140_44
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_34
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_11
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_24
	.word	.LBB140_11
	.size	.LJTI140_0, 104
                                        # -- End function
	.text
	.globl	f77_wr_in                       # -- Begin function f77_wr_in
	.p2align	2
	.type	f77_wr_in,@function
f77_wr_in:                              # @f77_wr_in
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB141_8
.LBB141_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB141_6
.LBB141_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB141_6
.LBB141_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB141_5
.LBB141_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_in
.LBB141_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB141_7
.LBB141_6:
	jal r31, fio_xwr_in
.LBB141_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB141_8:
	jalr r0, r31, 0
.Lfunc_end141:
	.size	f77_wr_in, .Lfunc_end141-f77_wr_in
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_in
	.type	fio_xwr_in,@function
fio_xwr_in:                             # @fio_xwr_in
# %bb.0:
	addi sp, sp, -52
	stw sp+0, lr
	stw sp+48, r11
	stw sp+44, r12
	stw sp+40, r13
	stw sp+36, r14
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	addi r13, r0, 2
	bne r4, r13, .LBB142_7
.LBB142_1:
	beq r1, r0, .LBB142_7
.LBB142_2:
	lui r5, %hi(.L.str.100)
	addi r5, r5, %lo(.L.str.100)
	addi r3, sp, 4
	addi r4, r0, 32
	addi r6, r0, 7
	add r7, r11, r0
	jal r31, snprintf
	ldbu r1, sp+4
	beq r1, r0, .LBB142_5
.LBB142_3:
	addi r3, sp, 4
	addi r11, r3, 1
.LBB142_4:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB142_4
.LBB142_5:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
.LBB142_6:
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jalr r0, r31, 0
.LBB142_7:
	bne r1, r0, .LBB142_21
.LBB142_8:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB142_11
.LBB142_9:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB142_20
.LBB142_10:
	lui r5, %hi(fio_rep)
	ldw r5, r5+%lo(fio_rep)
	ble r5, r0, .LBB142_20
.LBB142_11:
	addi r3, r0, 65
	bne r1, r3, .LBB142_21
.LBB142_12:
	sth sp+4, r11
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	bne r4, r13, .LBB142_22
.LBB142_13:
	addi r11, r0, 1
	beq r1, r11, .LBB142_18
.LBB142_14:
	addi r3, r0, 3
	blt r1, r3, .LBB142_17
.LBB142_15:
	addi r12, r1, -1
	addi r11, r0, 32
	addi r14, r0, 1
.LBB142_16:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r14, .LBB142_16
.LBB142_17:
	add r11, r13, r0
.LBB142_18:
	addi r12, sp, 4
.LBB142_19:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB142_19
	jal r0, .LBB142_26
.LBB142_20:
	stw r3+%lo(fio_desc), r0
	add r12, r4, r0
	jal r31, fio_next_desc
	add r4, r12, r0
	addi r3, r0, 65
	beq r1, r3, .LBB142_12
.LBB142_21:
	add r3, r11, r0
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jal r0, fio_xwr_i
.LBB142_22:
	blt r1, r13, .LBB142_25
.LBB142_23:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB142_24:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB142_24
.LBB142_25:
	slli r1, r11, 24
	srai r3, r1, 24
	jal r31, fio_putc
.LBB142_26:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB142_28
.LBB142_27:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB142_28:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB142_6
.LBB142_29:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB142_6
.Lfunc_end142:
	.size	fio_xwr_in, .Lfunc_end142-fio_xwr_in
                                        # -- End function
	.globl	f77_wr_d                        # -- Begin function f77_wr_d
	.p2align	2
	.type	f77_wr_d,@function
f77_wr_d:                               # @f77_wr_d
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB143_8
.LBB143_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB143_6
.LBB143_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB143_6
.LBB143_3:
	add r13, r3, r0
	add r12, r4, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB143_5
.LBB143_4:
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_xwr_d
.LBB143_5:
	stb r11+%lo(fio_in_guard), r0
	jal r0, .LBB143_7
.LBB143_6:
	jal r31, fio_xwr_d
.LBB143_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB143_8:
	jalr r0, r31, 0
.Lfunc_end143:
	.size	f77_wr_d, .Lfunc_end143-f77_wr_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_xwr_d
	.type	.LCPI144_0,@object
.LCPI144_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI144_0, 8
	.text
	.p2align	2
	.type	fio_xwr_d,@function
fio_xwr_d:                              # @fio_xwr_d
# %bb.0:
	addi sp, sp, -1088
	stw sp+0, lr
	stw sp+1084, r11
	stw sp+1080, r12
	stw sp+1076, r13
	stw sp+1072, r14
	stw sp+1068, r15
	stw sp+1064, r16
	stw sp+1060, r17
	stw sp+1056, r4
	stw sp+1052, r3
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB144_5
.LBB144_1:
	add r12, r4, r0
	add r13, r3, r0
	addi r3, r0, 32
	jal r31, fio_putc
	addi r14, sp, 28
	addi r4, r0, 64
	addi r11, r0, 1
	add r3, r14, r0
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, fio_list_real_text
	add r12, r1, r0
	add r3, r14, r0
	jal r31, strlen
	beq r12, r0, .LBB144_21
.LBB144_2:
	addi r13, r0, 21
	blt r1, r13, .LBB144_24
.LBB144_3:
	addi r12, r0, 42
.LBB144_4:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB144_4
	jal r0, .LBB144_30
.LBB144_5:
	lui r1, %hi(fio_eor)
	ldbu r1, r1+%lo(fio_eor)
	add r11, r0, r0
	bne r1, r0, .LBB144_8
.LBB144_6:
	lui r1, %hi(fio_desc)
	ldw r11, r1+%lo(fio_desc)
	beq r11, r0, .LBB144_40
.LBB144_7:
	lui r3, %hi(fio_rep)
	ldw r3, r3+%lo(fio_rep)
	ble r3, r0, .LBB144_40
.LBB144_8:
	addi r1, r0, 64
	ble r11, r1, .LBB144_41
.LBB144_9:
	addi r1, r0, 65
	bne r11, r1, .LBB144_42
.LBB144_10:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 7
	bltu r1, r3, .LBB144_15
.LBB144_11:
	addi r12, r0, 8
	addi r1, r0, 9
	blt r11, r1, .LBB144_14
.LBB144_12:
	addi r13, r11, -7
	addi r11, r0, 32
	addi r14, r0, 1
.LBB144_13:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB144_13
.LBB144_14:
	add r11, r12, r0
.LBB144_15:
	addi r12, sp, 1052
.LBB144_16:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB144_16
.LBB144_17:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB144_19
.LBB144_18:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB144_19:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB144_33
.LBB144_20:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB144_33
.LBB144_21:
	addi r13, r0, 26
	blt r1, r13, .LBB144_34
.LBB144_22:
	addi r12, r0, 42
.LBB144_23:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB144_23
	jal r0, .LBB144_32
.LBB144_24:
	addi r3, r0, 20
	beq r1, r3, .LBB144_27
.LBB144_25:
	sub r13, r13, r1
	addi r12, r0, 32
.LBB144_26:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r11, .LBB144_26
.LBB144_27:
	ldbu r1, sp+28
	beq r1, r0, .LBB144_30
.LBB144_28:
	addi r3, sp, 28
	addi r12, r3, 1
.LBB144_29:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r12+0
	addi r12, r12, 1
	bne r1, r0, .LBB144_29
.LBB144_30:
	addi r13, r0, 6
	addi r12, r0, 32
.LBB144_31:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB144_31
.LBB144_32:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
.LBB144_33:
	ldw r17, sp+1060
	ldw r16, sp+1064
	ldw r15, sp+1068
	ldw r14, sp+1072
	ldw r13, sp+1076
	ldw r12, sp+1080
	ldw r11, sp+1084
	ldw lr, sp+0
	addi sp, sp, 1088
	jalr r0, r31, 0
.LBB144_34:
	addi r3, r0, 25
	beq r1, r3, .LBB144_37
.LBB144_35:
	sub r13, r13, r1
	addi r12, r0, 32
.LBB144_36:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r11, .LBB144_36
.LBB144_37:
	ldbu r1, sp+28
	beq r1, r0, .LBB144_32
.LBB144_38:
	addi r3, sp, 28
	addi r11, r3, 1
.LBB144_39:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB144_39
	jal r0, .LBB144_32
.LBB144_40:
	stw r1+%lo(fio_desc), r0
	jal r31, fio_next_desc
	add r11, r1, r0
	addi r1, r0, 64
	bgt r11, r1, .LBB144_9
.LBB144_41:
	beq r11, r0, .LBB144_33
	jal r0, .LBB144_44
.LBB144_42:
	addi r1, r0, 73
	beq r11, r1, .LBB144_111
.LBB144_43:
	addi r1, r0, 76
	beq r11, r1, .LBB144_111
.LBB144_44:
	addi r1, r11, -66
	addi r3, r0, 24
	bgtu r1, r3, .LBB144_57
.LBB144_45:
	addi r12, r0, 1
	sll r1, r12, r1
	lui r3, 4098
	addi r3, r3, 1
	and r1, r1, r3
	beq r1, r0, .LBB144_57
.LBB144_46:
	lui r1, %hi(fio_single)
	ldbu r1, r1+%lo(fio_single)
	bne r1, r12, .LBB144_48
.LBB144_47:
	ldw r5, sp+1056
	ldw r4, sp+1052
	fcvt.s.d r1, r4
	stw sp+28, r1
	addi r3, sp, 8
	addi r4, sp, 28
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+8
	stw sp+16, r0
	stw sp+12, r1
	jal r0, .LBB144_49
.LBB144_48:
	addi r3, sp, 12
	addi r4, sp, 1052
	addi r5, r0, 8
	jal r31, memcpy
.LBB144_49:
	addi r1, r0, 79
	seq r1, r11, r1
	addi r3, r0, 66
	seq r3, r11, r3
	ldw r13, sp+16
	ldw r14, sp+12
	sub r1, r0, r1
	andi r1, r1, 7
	xori r4, r1, 4
	sub r3, r0, r3
	xori r1, r1, 5
	and r1, r1, r3
	xor r11, r4, r1
	lui r1, %hi(fio_d)
	ldw r15, r1+%lo(fio_d)
	xori r3, r11, 63
	add r4, r11, r0
	jal r31, __udivsi3
	addi r4, r1, 1
	slli r1, r13, 1
	addi r3, r0, 31
	add r6, r11, r0
	add r5, r0, r0
.LBB144_50:
	srl r7, r14, r6
	xori r8, r6, 31
	sll r8, r1, r8
	or  r7, r7, r8
	addi r8, r6, -32
	srl r8, r13, r8
	xor r8, r8, r7
	sgtu r9, r6, r3
	sub r9, r0, r9
	and r8, r8, r9
	xor r7, r7, r8
	srl r8, r13, r6
	and r9, r8, r9
	xor r8, r8, r9
	or  r7, r7, r8
	beq r7, r0, .LBB144_52
.LBB144_51:
	addi r5, r5, 1
	add r6, r6, r11
	bne r4, r5, .LBB144_50
.LBB144_52:
	addi r4, r5, 1
	xor r5, r4, r15
	sgt r4, r4, r15
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r15, r4
	xori r5, r4, 1023
	addi r6, r0, 1023
	slt r4, r4, r6
	sub r4, r0, r4
	and r4, r5, r4
	xori r7, r4, 1023
	addi r4, r0, -1
	sll r5, r4, r11
	xor r6, r5, r4
	addi r5, sp, 28
	add r5, r5, r7
	addi r7, r7, -1
	addi r8, r0, 48
	addi r9, r0, 63
	lui r10, %hi(.L.str.110)
	addi r10, r10, %lo(.L.str.110)
	add lr, r0, r0
	jal r0, .LBB144_54
.LBB144_53:
	addi r16, sp, 28
	add r16, r16, r7
	stb r16+0, r15
	addi r7, r7, -1
	add lr, lr, r11
	beq r7, r4, .LBB144_56
.LBB144_54:
	add r15, r8, r0
	bgtu lr, r9, .LBB144_53
.LBB144_55:
	srl r15, r14, lr
	xori r16, lr, 31
	sll r16, r1, r16
	or  r15, r15, r16
	addi r16, lr, -32
	srl r16, r13, r16
	xor r16, r16, r15
	sgtu r17, lr, r3
	sub r17, r0, r17
	and r16, r16, r17
	xor r15, r15, r16
	and r15, r15, r6
	add r15, r15, r10
	ldbu r15, r15+0
	jal r0, .LBB144_53
.LBB144_56:
	stb r5+0, r0
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 28
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r12, .LBB144_18
	jal r0, .LBB144_19
.LBB144_57:
	ldw r7, sp+1056
	ldw r6, sp+1052
	feq.d r1, r6, r6
	and r3, r1, r1
	xori r4, r3, 1
	lui r1, %hi(.LCPI144_0)
	addi r1, r1, %lo(.LCPI144_0)
	bne r4, r0, .LBB144_62
.LBB144_58:
	fsub.d r4, r6, r6
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r4, r4, r16
	beq r4, r0, .LBB144_62
.LBB144_59:
	addi r1, r0, 70
	bne r11, r1, .LBB144_65
.LBB144_60:
	lui r1, %hi(fio_scale)
	ldw r4, r1+%lo(fio_scale)
	lui r12, %hi(fio_d)
	ldw r1, r12+%lo(fio_d)
	beq r4, r0, .LBB144_75
.LBB144_61:
	addi r3, sp, 28
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	jal r31, fio_fscaled
	jal r0, .LBB144_77
.LBB144_62:
	lui r4, %hi(fio_w)
	ldw r11, r4+%lo(fio_w)
	beq r3, r0, .LBB144_114
.LBB144_63:
	ldw r5, r1+4
	ldw r4, r1+0
	flt.d r3, r6, r4
	lui r1, %hi(fio_sp)
	ldbu r4, r1+%lo(fio_sp)
	andi r1, r4, 1
	sub r1, r0, r1
	andi r1, r1, 43
	sub r5, r0, r3
	xori r6, r1, 45
	and r5, r6, r5
	xor r1, r1, r5
	or  r3, r3, r4
	andi r3, r3, 1
	sub r3, r11, r3
	addi r4, r0, 7
	sgt r3, r3, r4
	lui r4, %hi(.L.str.114)
	addi r4, r4, %lo(.L.str.114)
	lui r5, %hi(.L.str.113)
	addi r5, r5, %lo(.L.str.113)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r4, r4, r3
	beq r1, r0, .LBB144_115
.LBB144_64:
	stb sp+28, r1
	addi r1, sp, 28
	addi r3, r1, 1
	jal r0, .LBB144_116
.LBB144_65:
	lui r13, %hi(fio_w)
	addi r1, r0, 71
	bne r11, r1, .LBB144_72
.LBB144_66:
	ldw r3, r13+%lo(fio_w)
	bne r3, r0, .LBB144_72
.LBB144_67:
	lui r3, %hi(fio_dgiven)
	ldbu r3, r3+%lo(fio_dgiven)
	andi r3, r3, 1
	bne r3, r0, .LBB144_72
.LBB144_68:
	lui r11, %hi(fio_single)
	ldbu r1, r11+%lo(fio_single)
	addi r3, r0, -1
	xor r1, r1, r3
	andi r1, r1, 1
	addi r3, sp, 28
	addi r4, r0, 1024
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	jal r31, fio_list_real_text
	bne r1, r0, .LBB144_79
.LBB144_69:
	ldw r9, sp+1056
	ldw r8, sp+1052
	feq.d r1, r8, r8
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB144_79
.LBB144_70:
	fsub.d r4, r8, r8
	feq.d r1, r4, r16
	xori r1, r1, 1
	bne r1, r0, .LBB144_79
.LBB144_71:
	lui r12, %hi(fio_scale)
	ldw r13, r12+%lo(fio_scale)
	lui r14, %hi(fio_e)
	ldw r15, r14+%lo(fio_e)
	stw r12+%lo(fio_scale), r0
	ldbu r1, r11+%lo(fio_single)
	sub r3, r0, r1
	addi r1, r1, -1
	andi r1, r1, 3
	stw r14+%lo(fio_e), r1
	andi r1, r3, 24
	xori r4, r1, 17
	addi r3, sp, 28
	addi r7, r0, 69
	add r5, r8, r0
	add r6, r9, r0
	jal r31, fio_efmt
	stw r12+%lo(fio_scale), r13
	stw r14+%lo(fio_e), r15
	jal r0, .LBB144_79
.LBB144_72:
	beq r11, r1, .LBB144_85
.LBB144_73:
	addi r1, r0, -2
	and r1, r11, r1
	addi r3, r0, 68
	bne r1, r3, .LBB144_88
.LBB144_74:
	lui r1, %hi(fio_d)
	ldw r4, r1+%lo(fio_d)
	addi r12, sp, 28
	add r3, r12, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r11, r0
	jal r31, fio_efmt
	add r3, r12, r0
	jal r31, fio_plus
	ldw r1, r13+%lo(fio_w)
	addi r3, r0, 0
	sgt r3, r1, r3
	addi r4, r0, -1
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r1, r4
	add r3, r12, r0
	jal r0, .LBB144_78
.LBB144_75:
	lui r5, %hi(.L.str.115)
	addi r5, r5, %lo(.L.str.115)
	addi r11, sp, 12
	addi r4, r0, 16
	add r3, r11, r0
	add r6, r1, r0
	jal r31, snprintf
	ldw r7, sp+1056
	ldw r6, sp+1052
	addi r3, sp, 28
	addi r4, r0, 1024
	add r5, r11, r0
	jal r31, snprintf
	ldw r1, r12+%lo(fio_d)
	bne r1, r0, .LBB144_77
.LBB144_76:
	lui r4, %hi(.L.str.116)
	addi r4, r4, %lo(.L.str.116)
	addi r3, sp, 28
	jal r31, strcat
.LBB144_77:
	addi r11, sp, 28
	add r3, r11, r0
	jal r31, fio_plus
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	add r3, r11, r0
.LBB144_78:
	jal r31, fio_drop_zero
.LBB144_79:
	lui r1, %hi(fio_eover)
	ldbu r3, r1+%lo(fio_eover)
	addi r13, r0, 1
	bne r3, r13, .LBB144_84
.LBB144_80:
	stb r1+%lo(fio_eover), r0
	lui r4, %hi(.L.str.119)
	addi r4, r4, %lo(.L.str.119)
	addi r11, sp, 28
	add r3, r11, r0
	jal r31, strcpy
	add r3, r11, r0
	jal r31, strlen
	lui r14, %hi(fio_w)
	ldw r3, r14+%lo(fio_w)
	bgt r1, r3, .LBB144_84
.LBB144_81:
	addi r15, r0, 1022
	lui r11, %hi(.L.str.120)
	addi r11, r11, %lo(.L.str.120)
.LBB144_82:
	addi r3, sp, 28
	jal r31, strlen
	bgtu r1, r15, .LBB144_84
.LBB144_83:
	addi r12, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, strlen
	ldw r3, r14+%lo(fio_w)
	ble r1, r3, .LBB144_82
.LBB144_84:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 28
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r13, .LBB144_18
	jal r0, .LBB144_19
.LBB144_85:
	lui r15, %hi(fio_d)
	ldw r3, r15+%lo(fio_d)
	addi r14, r0, 1
	sgt r1, r3, r14
	sub r1, r0, r1
	xori r4, r3, 1
	and r1, r4, r1
	xori r12, r1, 1
	addi r1, r0, -1
	beq r3, r0, .LBB144_93
.LBB144_86:
	feq.d r3, r6, r16
	beq r3, r0, .LBB144_91
.LBB144_87:
	add r14, r0, r0
	jal r0, .LBB144_93
.LBB144_88:
	addi r1, r0, 339
	beq r11, r1, .LBB144_90
.LBB144_89:
	addi r1, r0, 334
	bne r11, r1, .LBB144_110
.LBB144_90:
	addi r1, r0, 334
	seq r1, r11, r1
	lui r3, %hi(fio_d)
	ldw r4, r3+%lo(fio_d)
	addi r11, sp, 28
	add r3, r11, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	jal r31, fio_esn
	add r3, r11, r0
	jal r31, fio_plus
	jal r0, .LBB144_79
.LBB144_91:
	flt.d r3, r6, r16
	fneg.d r4, r6
	xor r8, r5, r7
	sub r3, r0, r3
	and r8, r8, r3
	xor r9, r7, r8
	xor r4, r4, r6
	and r3, r4, r3
	xor r8, r6, r3
	fsub.d r4, r8, r8
	feq.d r3, r4, r16
	xori r3, r3, 1
	bne r3, r0, .LBB144_93
.LBB144_92:
	addi r6, r12, -1
	lui r5, %hi(.L.str.117)
	addi r5, r5, %lo(.L.str.117)
	addi r11, sp, 28
	addi r4, r0, 48
	add r3, r11, r0
	add r7, r8, r0
	add r8, r9, r0
	jal r31, snprintf
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, strchr
	addi r3, r1, 1
	jal r31, atoi
	addi r3, r0, -1
	slt r4, r1, r3
	sge r5, r1, r12
	or  r14, r4, r5
	xor r1, r1, r3
	sub r3, r0, r14
	or  r1, r3, r1
.LBB144_93:
	beq r14, r0, .LBB144_95
.LBB144_94:
	ldw r6, sp+1056
	ldw r5, sp+1052
	ldw r4, r15+%lo(fio_d)
	addi r11, sp, 28
	addi r7, r0, 69
	add r3, r11, r0
	jal r31, fio_efmt
	add r3, r11, r0
	jal r31, fio_plus
	ldw r1, r13+%lo(fio_w)
	addi r3, r0, 0
	sgt r3, r1, r3
	addi r4, r0, -1
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r1, r4
	add r3, r11, r0
	jal r31, fio_drop_zero
	jal r0, .LBB144_108
.LBB144_95:
	lui r3, %hi(fio_e)
	ldw r3, r3+%lo(fio_e)
	addi r15, r0, 0
	sgt r4, r3, r15
	addi r3, r3, 2
	sub r4, r0, r4
	xori r3, r3, 4
	and r3, r3, r4
	xori r16, r3, 4
	ldw r3, r13+%lo(fio_w)
	sgt r4, r3, r15
	sub r3, r3, r16
	sub r4, r0, r4
	and r11, r3, r4
	add r17, r1, r12
	sgt r1, r17, r15
	sub r1, r0, r1
	and r6, r17, r1
	lui r5, %hi(.L.str.115)
	addi r5, r5, %lo(.L.str.115)
	addi r12, sp, 12
	addi r4, r0, 16
	add r3, r12, r0
	jal r31, snprintf
	ldw r7, sp+1056
	ldw r6, sp+1052
	addi r3, sp, 28
	addi r4, r0, 1024
	add r5, r12, r0
	jal r31, snprintf
	bgt r17, r0, .LBB144_97
.LBB144_96:
	lui r4, %hi(.L.str.116)
	addi r4, r4, %lo(.L.str.116)
	addi r3, sp, 28
	jal r31, strcat
.LBB144_97:
	addi r12, sp, 28
	add r3, r12, r0
	jal r31, fio_plus
	ldw r1, r13+%lo(fio_w)
	sgt r1, r1, r15
	addi r3, r0, -1
	xor r4, r11, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r1, r3
	add r3, r12, r0
	jal r31, fio_drop_zero
	ldw r1, r13+%lo(fio_w)
	addi r12, r0, 1
	blt r1, r12, .LBB144_102
.LBB144_98:
	addi r3, sp, 28
	jal r31, strlen
	ble r1, r11, .LBB144_102
.LBB144_99:
	ldw r1, r13+%lo(fio_w)
	blt r1, r12, .LBB144_105
.LBB144_100:
	addi r11, r0, 42
	add r15, r0, r0
.LBB144_101:
	add r3, r11, r0
	jal r31, fio_putc
	addi r15, r15, 1
	ldw r1, r13+%lo(fio_w)
	blt r15, r1, .LBB144_101
	jal r0, .LBB144_105
.LBB144_102:
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, fio_field
	ldw r1, r13+%lo(fio_w)
	sgt r1, r1, r15
	sub r1, r0, r1
	and r1, r16, r1
	blt r1, r12, .LBB144_105
.LBB144_103:
	addi r13, r1, 1
	addi r11, r0, 32
.LBB144_104:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r12, .LBB144_104
.LBB144_105:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	blt r3, r12, .LBB144_107
.LBB144_106:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB144_107:
	ldw r1, r1+%lo(fio_rep)
	beq r1, r0, .LBB144_109
.LBB144_108:
	beq r14, r0, .LBB144_33
	jal r0, .LBB144_79
.LBB144_109:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	beq r14, r0, .LBB144_33
	jal r0, .LBB144_79
.LBB144_110:
	lui r5, %hi(.L.str.118)
	addi r5, r5, %lo(.L.str.118)
	addi r3, sp, 28
	addi r4, r0, 1024
	jal r31, snprintf
	jal r0, .LBB144_79
.LBB144_111:
	stb sp+28, r11
	addi r6, sp, 28
	addi r1, r6, 1
	stb r1+0, r0
	lui r1, %hi(fio_reading)
	ldbu r1, r1+%lo(fio_reading)
	addi r3, r0, 256
	blt r11, r3, .LBB144_113
.LBB144_112:
	addi r3, r0, 339
	seq r3, r11, r3
	slli r3, r3, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r3, r3, r4
	ldw r6, r3+0
.LBB144_113:
	lui r3, %hi(.L.str.43)
	addi r3, r3, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r3
	andi r1, r1, 1
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r3, r1
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.111)
	addi r7, r7, %lo(.L.str.111)
	addi r3, r0, 2
	jal r31, fio_die
.LBB144_114:
	lui r4, %hi(.L.str.112)
	addi r4, r4, %lo(.L.str.112)
.LBB144_115:
	addi r3, sp, 28
.LBB144_116:
	jal r31, strcpy
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, fio_field
	jal r0, .LBB144_17
.Lfunc_end144:
	.size	fio_xwr_d, .Lfunc_end144-fio_xwr_d
                                        # -- End function
	.globl	f77_wr_r                        # -- Begin function f77_wr_r
	.p2align	2
	.type	f77_wr_r,@function
f77_wr_r:                               # @f77_wr_r
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB145_8
.LBB145_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB145_6
.LBB145_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB145_6
.LBB145_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB145_5
.LBB145_4:
	add r3, r11, r0
	jal r31, fio_xwr_r
.LBB145_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB145_7
.LBB145_6:
	jal r31, fio_xwr_r
.LBB145_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB145_8:
	jalr r0, r31, 0
.Lfunc_end145:
	.size	f77_wr_r, .Lfunc_end145-f77_wr_r
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_r
	.type	fio_xwr_r,@function
fio_xwr_r:                              # @fio_xwr_r
# %bb.0:
	addi sp, sp, -88
	stw sp+0, lr
	stw sp+84, r11
	stw sp+80, r12
	stw sp+76, r13
	stw sp+72, r14
	stw sp+4, r3
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB146_5
.LBB146_1:
	fcvt.d.s r12, r3
	addi r3, r0, 32
	jal r31, fio_putc
	addi r11, sp, 8
	addi r4, r0, 64
	add r3, r11, r0
	add r5, r12, r0
	add r6, r13, r0
	add r7, r0, r0
	jal r31, fio_list_real_text
	add r12, r1, r0
	add r3, r11, r0
	jal r31, strlen
	beq r12, r0, .LBB146_20
.LBB146_2:
	addi r12, r0, 13
	blt r1, r12, .LBB146_23
.LBB146_3:
	addi r11, r0, 42
	addi r13, r0, 1
.LBB146_4:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB146_4
	jal r0, .LBB146_29
.LBB146_5:
	lui r1, %hi(fio_eor)
	ldbu r4, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r4, r0, .LBB146_8
.LBB146_6:
	lui r4, %hi(fio_desc)
	ldw r1, r4+%lo(fio_desc)
	beq r1, r0, .LBB146_38
.LBB146_7:
	lui r5, %hi(fio_rep)
	ldw r5, r5+%lo(fio_rep)
	ble r5, r0, .LBB146_38
.LBB146_8:
	addi r4, r0, 65
	bne r1, r4, .LBB146_39
.LBB146_9:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB146_14
.LBB146_10:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB146_13
.LBB146_11:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB146_12:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB146_12
.LBB146_13:
	add r11, r12, r0
.LBB146_14:
	addi r12, sp, 4
.LBB146_15:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB146_15
.LBB146_16:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB146_18
.LBB146_17:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB146_18:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB146_40
.LBB146_19:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB146_40
.LBB146_20:
	addi r12, r0, 17
	blt r1, r12, .LBB146_32
.LBB146_21:
	addi r11, r0, 42
	addi r13, r0, 1
.LBB146_22:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB146_22
	jal r0, .LBB146_31
.LBB146_23:
	addi r3, r0, 12
	beq r1, r3, .LBB146_26
.LBB146_24:
	sub r12, r12, r1
	addi r11, r0, 32
	addi r13, r0, 1
.LBB146_25:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB146_25
.LBB146_26:
	ldbu r1, sp+8
	beq r1, r0, .LBB146_29
.LBB146_27:
	addi r3, sp, 8
	addi r11, r3, 1
.LBB146_28:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB146_28
.LBB146_29:
	addi r12, r0, 5
	addi r11, r0, 32
	addi r13, r0, 1
.LBB146_30:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB146_30
.LBB146_31:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	jal r0, .LBB146_40
.LBB146_32:
	addi r3, r0, 16
	beq r1, r3, .LBB146_35
.LBB146_33:
	sub r12, r12, r1
	addi r11, r0, 32
	addi r13, r0, 1
.LBB146_34:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB146_34
.LBB146_35:
	ldbu r1, sp+8
	beq r1, r0, .LBB146_31
.LBB146_36:
	addi r3, sp, 8
	addi r11, r3, 1
.LBB146_37:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB146_37
	jal r0, .LBB146_31
.LBB146_38:
	stw r4+%lo(fio_desc), r0
	add r11, r3, r0
	jal r31, fio_next_desc
	add r3, r11, r0
	addi r4, r0, 65
	beq r1, r4, .LBB146_9
.LBB146_39:
	lui r11, %hi(fio_single)
	addi r1, r0, 1
	stb r11+%lo(fio_single), r1
	fcvt.d.s r4, r3
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	stb r11+%lo(fio_single), r0
.LBB146_40:
	ldw r14, sp+72
	ldw r13, sp+76
	ldw r12, sp+80
	ldw r11, sp+84
	ldw lr, sp+0
	addi sp, sp, 88
	jalr r0, r31, 0
.Lfunc_end146:
	.size	fio_xwr_r, .Lfunc_end146-fio_xwr_r
                                        # -- End function
	.globl	f77_wr_c                        # -- Begin function f77_wr_c
	.p2align	2
	.type	f77_wr_c,@function
f77_wr_c:                               # @f77_wr_c
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB147_12
.LBB147_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB147_6
.LBB147_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB147_6
.LBB147_3:
	add r13, r3, r0
	add r12, r4, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB147_10
.LBB147_4:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	fcvt.d.s r4, r13
	beq r1, r0, .LBB147_9
.LBB147_5:
	fcvt.d.s r6, r12
	add r3, r4, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r0, r0
	jal r31, fio_list_cplx
	jal r0, .LBB147_10
.LBB147_6:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	fcvt.d.s r6, r3
	beq r1, r0, .LBB147_8
.LBB147_7:
	fcvt.d.s r8, r4
	add r3, r6, r0
	add r4, r7, r0
	add r5, r8, r0
	add r6, r9, r0
	add r7, r0, r0
	jal r31, fio_list_cplx
	jal r0, .LBB147_11
.LBB147_8:
	add r3, r6, r0
	add r11, r4, r0
	add r4, r7, r0
	jal r31, fio_xwr_d
	fcvt.d.s r4, r11
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	jal r0, .LBB147_11
.LBB147_9:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	fcvt.d.s r4, r12
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
.LBB147_10:
	stb r11+%lo(fio_in_guard), r0
.LBB147_11:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB147_12:
	jalr r0, r31, 0
.Lfunc_end147:
	.size	f77_wr_c, .Lfunc_end147-f77_wr_c
                                        # -- End function
	.globl	f77_wr_z                        # -- Begin function f77_wr_z
	.p2align	2
	.type	f77_wr_z,@function
f77_wr_z:                               # @f77_wr_z
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB148_12
.LBB148_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB148_6
.LBB148_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB148_6
.LBB148_3:
	add r12, r3, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB148_10
.LBB148_4:
	add r1, r12, r0
	ldw r4, r12+4
	ldw r3, r12+0
	ldw r12, r12+12
	ldw r13, r1+8
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB148_9
.LBB148_5:
	add r5, r13, r0
	add r6, r12, r0
	addi r7, r0, 1
	jal r31, fio_list_cplx
	jal r0, .LBB148_10
.LBB148_6:
	ldw r4, r3+4
	ldw r1, r3+0
	ldw r11, r3+12
	ldw r12, r3+8
	lui r3, %hi(fio_listed)
	ldw r3, r3+%lo(fio_listed)
	beq r3, r0, .LBB148_8
.LBB148_7:
	add r3, r1, r0
	add r5, r12, r0
	add r6, r11, r0
	addi r7, r0, 1
	jal r31, fio_list_cplx
	jal r0, .LBB148_11
.LBB148_8:
	add r3, r1, r0
	jal r31, fio_xwr_d
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_d
	jal r0, .LBB148_11
.LBB148_9:
	jal r31, fio_xwr_d
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_xwr_d
.LBB148_10:
	stb r11+%lo(fio_in_guard), r0
.LBB148_11:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB148_12:
	jalr r0, r31, 0
.Lfunc_end148:
	.size	f77_wr_z, .Lfunc_end148-f77_wr_z
                                        # -- End function
	.globl	f77_wr_a                        # -- Begin function f77_wr_a
	.p2align	2
	.type	f77_wr_a,@function
f77_wr_a:                               # @f77_wr_a
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB149_8
.LBB149_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB149_6
.LBB149_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB149_6
.LBB149_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB149_5
.LBB149_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_a
.LBB149_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB149_7
.LBB149_6:
	jal r31, fio_xwr_a
.LBB149_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB149_8:
	jalr r0, r31, 0
.Lfunc_end149:
	.size	f77_wr_a, .Lfunc_end149-f77_wr_a
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_a
	.type	fio_xwr_a,@function
fio_xwr_a:                              # @fio_xwr_a
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	add r12, r4, r0
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB150_4
.LBB150_1:
	lui r1, %hi(fio_unit)
	ldw r1, r1+%lo(fio_unit)
	addi r3, r1, -1000
	addi r4, r0, -999
	bltu r3, r4, .LBB150_24
.LBB150_2:
	lui r3, %hi(fio_ibuf)
	ldw r3, r3+%lo(fio_ibuf)
	add r13, r0, r0
	bne r3, r0, .LBB150_25
.LBB150_3:
	slli r1, r1, 2
	lui r3, %hi(fio_udelim)
	addi r3, r3, %lo(fio_udelim)
	add r1, r1, r3
	ldw r13, r1+0
	jal r0, .LBB150_25
.LBB150_4:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r14, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB150_8
.LBB150_5:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB150_7
.LBB150_6:
	ldw r4, r14+%lo(fio_rep)
	bgt r4, r0, .LBB150_8
.LBB150_7:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB150_8:
	beq r1, r0, .LBB150_37
.LBB150_9:
	addi r3, r0, 65
	beq r1, r3, .LBB150_11
.LBB150_10:
	addi r3, r0, 71
	bne r1, r3, .LBB150_38
.LBB150_11:
	lui r1, %hi(fio_w)
	ldw r13, r1+%lo(fio_w)
	addi r15, r0, 1
	blt r13, r15, .LBB150_13
.LBB150_12:
	blt r13, r12, .LBB150_18
.LBB150_13:
	ble r13, r12, .LBB150_17
.LBB150_14:
	sub r1, r13, r12
	blt r1, r15, .LBB150_17
.LBB150_15:
	addi r16, r1, 1
	addi r13, r0, 32
.LBB150_16:
	add r3, r13, r0
	jal r31, fio_putc
	addi r16, r16, -1
	bgt r16, r15, .LBB150_16
.LBB150_17:
	add r13, r12, r0
.LBB150_18:
	blt r13, r15, .LBB150_20
.LBB150_19:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r13, r13, -1
	addi r11, r11, 1
	bne r13, r0, .LBB150_19
.LBB150_20:
	ldw r1, r14+%lo(fio_rep)
	blt r1, r15, .LBB150_22
.LBB150_21:
	addi r1, r1, -1
	stw r14+%lo(fio_rep), r1
.LBB150_22:
	ldw r1, r14+%lo(fio_rep)
	bne r1, r0, .LBB150_37
.LBB150_23:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB150_37
.LBB150_24:
	add r13, r0, r0
.LBB150_25:
	lui r14, %hi(fio_first_item)
	lui r15, %hi(fio_prev_char)
	beq r13, r0, .LBB150_31
.LBB150_26:
	addi r3, r0, 32
	jal r31, fio_putc
	add r3, r13, r0
	jal r31, fio_putc
	addi r1, r0, 1
	bge r12, r1, .LBB150_29
.LBB150_27:
	add r3, r13, r0
	jal r31, fio_putc
	jal r0, .LBB150_36
.LBB150_28:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r12, r12, -1
	addi r11, r11, 1
	beq r12, r0, .LBB150_27
.LBB150_29:
	ldb r1, r11+0
	bne r13, r1, .LBB150_28
.LBB150_30:
	add r3, r13, r0
	jal r31, fio_putc
	jal r0, .LBB150_28
.LBB150_31:
	ldbu r1, r14+%lo(fio_first_item)
	bne r1, r0, .LBB150_33
.LBB150_32:
	ldbu r1, r15+%lo(fio_prev_char)
	andi r1, r1, 1
	bne r1, r0, .LBB150_34
.LBB150_33:
	addi r3, r0, 32
	jal r31, fio_putc
.LBB150_34:
	addi r1, r0, 1
	blt r12, r1, .LBB150_36
.LBB150_35:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB150_35
.LBB150_36:
	addi r1, r0, 0
	seq r1, r13, r1
	stb r14+%lo(fio_first_item), r0
	stb r15+%lo(fio_prev_char), r1
.LBB150_37:
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB150_38:
	stb sp+4, r1
	addi r6, sp, 4
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB150_40
.LBB150_39:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB150_40:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.130)
	addi r7, r7, %lo(.L.str.130)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end150:
	.size	fio_xwr_a, .Lfunc_end150-fio_xwr_a
                                        # -- End function
	.globl	f77_wr_l                        # -- Begin function f77_wr_l
	.p2align	2
	.type	f77_wr_l,@function
f77_wr_l:                               # @f77_wr_l
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB151_8
.LBB151_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB151_6
.LBB151_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB151_6
.LBB151_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB151_5
.LBB151_4:
	add r3, r11, r0
	jal r31, fio_xwr_l
.LBB151_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB151_7
.LBB151_6:
	jal r31, fio_xwr_l
.LBB151_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB151_8:
	jalr r0, r31, 0
.Lfunc_end151:
	.size	f77_wr_l, .Lfunc_end151-f77_wr_l
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwr_l
	.type	fio_xwr_l,@function
fio_xwr_l:                              # @fio_xwr_l
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	add r11, r3, r0
	stw sp+4, r3
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB152_2
.LBB152_1:
	addi r3, r0, 32
	jal r31, fio_putc
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	andi r1, r1, 18
	xori r3, r1, 84
	jal r31, fio_putc
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	jal r0, .LBB152_26
.LBB152_2:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB152_5
.LBB152_3:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB152_15
.LBB152_4:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB152_15
.LBB152_5:
	addi r3, r0, 70
	bgt r1, r3, .LBB152_16
.LBB152_6:
	beq r1, r0, .LBB152_26
.LBB152_7:
	addi r3, r0, 65
	bne r1, r3, .LBB152_27
.LBB152_8:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB152_13
.LBB152_9:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB152_12
.LBB152_10:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB152_11:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB152_11
.LBB152_12:
	add r11, r12, r0
.LBB152_13:
	addi r12, sp, 4
.LBB152_14:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB152_14
	jal r0, .LBB152_22
.LBB152_15:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r3, r0, 70
	ble r1, r3, .LBB152_6
.LBB152_16:
	addi r3, r0, 71
	beq r1, r3, .LBB152_18
.LBB152_17:
	addi r3, r0, 76
	bne r1, r3, .LBB152_27
.LBB152_18:
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	addi r13, r0, 2
	blt r1, r13, .LBB152_21
.LBB152_19:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB152_20:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB152_20
.LBB152_21:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	andi r1, r1, 18
	xori r3, r1, 84
	jal r31, fio_putc
.LBB152_22:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB152_24
.LBB152_23:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB152_24:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB152_26
.LBB152_25:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB152_26:
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB152_27:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB152_29
.LBB152_28:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB152_29:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.131)
	addi r7, r7, %lo(.L.str.131)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end152:
	.size	fio_xwr_l, .Lfunc_end152-fio_xwr_l
                                        # -- End function
	.globl	f77_wu                          # -- Begin function f77_wu
	.p2align	2
	.type	f77_wu,@function
f77_wu:                                 # @f77_wu
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB153_8
.LBB153_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB153_6
.LBB153_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB153_6
.LBB153_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB153_5
.LBB153_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwu
.LBB153_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB153_7
.LBB153_6:
	jal r31, fio_xwu
.LBB153_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB153_8:
	jalr r0, r31, 0
.Lfunc_end153:
	.size	f77_wu, .Lfunc_end153-f77_wu
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwu
	.type	fio_xwu,@function
fio_xwu:                                # @fio_xwu
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	stw sp+4, r18
	addi r1, r0, 1
	blt r4, r1, .LBB154_9
.LBB154_1:
	add r11, r4, r0
	add r12, r3, r0
	lui r16, %hi(fio_ulen)
	ldw r1, r16+%lo(fio_ulen)
	add r14, r1, r4
	lui r17, %hi(fio_ureccap)
	ldw r13, r17+%lo(fio_ureccap)
	lui r18, %hi(fio_urec)
	ble r14, r13, .LBB154_8
.LBB154_2:
	lui r1, 262144
	addi r1, r1, -1
.LBB154_3:
	sgt r3, r13, r1
	slli r4, r13, 1
	xor r5, r14, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r13, r4, r3
	blt r13, r14, .LBB154_3
.LBB154_4:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB154_10
.LBB154_5:
	add r15, r1, r0
	ldw r4, r18+%lo(fio_urec)
	ldw r5, r17+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB154_7
.LBB154_6:
	jal r31, free
.LBB154_7:
	stw r18+%lo(fio_urec), r15
	stw r17+%lo(fio_ureccap), r13
.LBB154_8:
	ldw r1, r18+%lo(fio_urec)
	ldw r3, r16+%lo(fio_ulen)
	add r3, r1, r3
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r16+%lo(fio_ulen)
	add r1, r1, r11
	stw r16+%lo(fio_ulen), r1
.LBB154_9:
	ldw r18, sp+4
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.LBB154_10:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r14, r0
	jal r31, fio_die
.Lfunc_end154:
	.size	fio_xwu, .Lfunc_end154-fio_xwu
                                        # -- End function
	.globl	f77_ru                          # -- Begin function f77_ru
	.p2align	2
	.type	f77_ru,@function
f77_ru:                                 # @f77_ru
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB155_11
.LBB155_1:
	add r11, r4, r0
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB155_8
.LBB155_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB155_8
.LBB155_3:
	add r12, r3, r0
	addi r14, r0, 1
	stb r13+%lo(fio_in_guard), r14
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	blt r11, r14, .LBB155_7
.LBB155_4:
	bne r1, r0, .LBB155_7
.LBB155_5:
	lui r14, %hi(fio_upos)
	ldw r1, r14+%lo(fio_upos)
	add r3, r1, r11
	lui r4, %hi(fio_ulen)
	ldw r4, r4+%lo(fio_ulen)
	bgt r3, r4, .LBB155_12
.LBB155_6:
	lui r3, %hi(fio_urec)
	ldw r3, r3+%lo(fio_urec)
	add r4, r3, r1
	add r3, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r14+%lo(fio_upos)
	add r1, r1, r11
	stw r14+%lo(fio_upos), r1
.LBB155_7:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB155_11
.LBB155_8:
	addi r1, r0, 1
	blt r11, r1, .LBB155_11
.LBB155_9:
	lui r12, %hi(fio_upos)
	ldw r1, r12+%lo(fio_upos)
	add r4, r1, r11
	lui r5, %hi(fio_ulen)
	ldw r5, r5+%lo(fio_ulen)
	bgt r4, r5, .LBB155_12
.LBB155_10:
	lui r4, %hi(fio_urec)
	ldw r4, r4+%lo(fio_urec)
	add r4, r4, r1
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r12+%lo(fio_upos)
	add r1, r1, r11
	stw r12+%lo(fio_upos), r1
.LBB155_11:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB155_12:
	lui r4, %hi(.L.str.132)
	addi r4, r4, %lo(.L.str.132)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end155:
	.size	f77_ru, .Lfunc_end155-f77_ru
                                        # -- End function
	.globl	f77_rd_i                        # -- Begin function f77_rd_i
	.p2align	2
	.type	f77_rd_i,@function
f77_rd_i:                               # @f77_rd_i
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB156_8
.LBB156_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB156_6
.LBB156_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB156_6
.LBB156_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB156_5
.LBB156_4:
	add r3, r11, r0
	jal r31, fio_xrd_i
.LBB156_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB156_7
.LBB156_6:
	jal r31, fio_xrd_i
.LBB156_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB156_8:
	jalr r0, r31, 0
.Lfunc_end156:
	.size	f77_rd_i, .Lfunc_end156-f77_rd_i
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_i
	.type	fio_xrd_i,@function
fio_xrd_i:                              # @fio_xrd_i
# %bb.0:
	addi sp, sp, -1048
	stw sp+0, lr
	stw sp+1044, r11
	stw sp+1040, r12
	stw sp+1036, r13
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB157_5
.LBB157_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB157_36
.LBB157_2:
	jal r31, fio_list_tok
	beq r1, r0, .LBB157_12
.LBB157_3:
	addi r3, r0, 1
	bne r1, r3, .LBB157_36
.LBB157_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB157_36
.LBB157_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB157_9
.LBB157_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB157_8
.LBB157_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB157_9
.LBB157_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB157_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB157_22
.LBB157_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI157_0)
	addi r4, r4, %lo(.LJTI157_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB157_11:
	addi r3, r0, 79
	seq r4, r1, r3
	addi r3, r0, 66
	seq r1, r1, r3
	lui r3, %hi(fio_w)
	ldw r3, r3+%lo(fio_w)
	sub r4, r0, r4
	andi r4, r4, 24
	xori r4, r4, 16
	sub r1, r0, r1
	ori  r5, r4, 2
	and r1, r5, r1
	xor r4, r4, r1
	addi r5, r0, 4
	jal r31, fio_in_base
	jal r0, .LBB157_32
.LBB157_12:
	lui r13, %hi(errno)
	stw r13+%lo(errno), r0
	lui r12, %hi(fio_ltok)
	ldw r3, r12+%lo(fio_ltok)
	addi r4, sp, 12
	addi r5, r0, 10
	jal r31, strtol
	lui r3, %hi(fio_l_quoted)
	ldbu r3, r3+%lo(fio_l_quoted)
	addi r4, r0, 1
	beq r3, r4, .LBB157_37
.LBB157_13:
	ldw r3, r13+%lo(errno)
	addi r4, r0, 34
	beq r3, r4, .LBB157_39
.LBB157_14:
	ldw r3, sp+12
	ldw r5, r12+%lo(fio_ltok)
	beq r3, r5, .LBB157_38
.LBB157_15:
	ldbu r3, r3+0
	bne r3, r0, .LBB157_38
.LBB157_16:
	stw r11+0, r1
	jal r0, .LBB157_36
.LBB157_17:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 12
	jal r31, fio_field_in
	ldbu r1, sp+12
	beq r1, r0, .LBB157_31
.LBB157_18:
	lui r12, %hi(errno)
	stw r12+%lo(errno), r0
	addi r3, sp, 12
	addi r4, sp, 8
	addi r5, r0, 10
	jal r31, strtol
	ldw r3, r12+%lo(errno)
	addi r4, r0, 34
	beq r3, r4, .LBB157_40
.LBB157_19:
	ldw r3, sp+8
	addi r4, sp, 12
	beq r3, r4, .LBB157_21
.LBB157_20:
	ldbu r3, r3+0
	beq r3, r0, .LBB157_32
.LBB157_21:
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	jal r0, .LBB157_41
.LBB157_22:
	beq r1, r0, .LBB157_36
.LBB157_23:
	lui r3, %hi(.L.str.94)
	addi r3, r3, %lo(.L.str.94)
	add r4, r1, r0
	jal r31, fio_no_match
.LBB157_24:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r12, sp, 12
	add r3, r12, r0
	jal r31, fio_field_in
	ldbu r1, sp+12
	addi r3, r0, 46
	seq r1, r1, r3
	or  r1, r12, r1
	ldbu r3, r1+0
	addi r1, r0, 83
	ble r3, r1, .LBB157_29
.LBB157_25:
	addi r1, r0, 1
	addi r4, r0, 84
	beq r3, r4, .LBB157_32
.LBB157_26:
	addi r4, r0, 116
	beq r3, r4, .LBB157_32
.LBB157_27:
	addi r1, r0, 102
	beq r3, r1, .LBB157_31
	jal r0, .LBB157_42
.LBB157_28:
	addi r4, r0, 4
	add r3, r11, r0
	ldw r13, sp+1036
	ldw r12, sp+1040
	ldw r11, sp+1044
	ldw lr, sp+0
	addi sp, sp, 1048
	jal r0, fio_xrd_s
.LBB157_29:
	beq r3, r0, .LBB157_31
.LBB157_30:
	addi r1, r0, 70
	bne r3, r1, .LBB157_42
.LBB157_31:
	add r1, r0, r0
.LBB157_32:
	stw r11+0, r1
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB157_34
.LBB157_33:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB157_34:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB157_36
.LBB157_35:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB157_36:
	ldw r13, sp+1036
	ldw r12, sp+1040
	ldw r11, sp+1044
	ldw lr, sp+0
	addi sp, sp, 1048
	jalr r0, r31, 0
.LBB157_37:
	ldw r5, r12+%lo(fio_ltok)
.LBB157_38:
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	addi r3, r0, 2
	jal r31, fio_die
.LBB157_39:
	ldw r5, r12+%lo(fio_ltok)
	lui r4, %hi(.L.str.133)
	addi r4, r4, %lo(.L.str.133)
	addi r3, r0, 2
	jal r31, fio_die
.LBB157_40:
	lui r4, %hi(.L.str.133)
	addi r4, r4, %lo(.L.str.133)
.LBB157_41:
	addi r3, r0, 2
	addi r5, sp, 12
	jal r31, fio_die
.LBB157_42:
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
	jal r0, .LBB157_41
.Lfunc_end157:
	.size	fio_xrd_i, .Lfunc_end157-fio_xrd_i
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI157_0,@object
.LJTI157_0:
	.word	.LBB157_28
	.word	.LBB157_11
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_17
	.word	.LBB157_23
	.word	.LBB157_17
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_24
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_11
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_23
	.word	.LBB157_11
	.size	.LJTI157_0, 104
                                        # -- End function
	.text
	.globl	f77_rd_l                        # -- Begin function f77_rd_l
	.p2align	2
	.type	f77_rd_l,@function
f77_rd_l:                               # @f77_rd_l
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB158_8
.LBB158_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB158_6
.LBB158_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB158_6
.LBB158_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB158_5
.LBB158_4:
	add r3, r11, r0
	jal r31, fio_xrd_l
.LBB158_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB158_7
.LBB158_6:
	jal r31, fio_xrd_l
.LBB158_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB158_8:
	jalr r0, r31, 0
.Lfunc_end158:
	.size	f77_rd_l, .Lfunc_end158-f77_rd_l
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_l
	.type	fio_xrd_l,@function
fio_xrd_l:                              # @fio_xrd_l
# %bb.0:
	addi sp, sp, -1044
	stw sp+0, lr
	stw sp+1040, r11
	stw sp+1036, r12
	stw sp+1032, r13
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB159_5
.LBB159_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB159_31
.LBB159_2:
	jal r31, fio_list_tok
	beq r1, r0, .LBB159_12
.LBB159_3:
	addi r3, r0, 1
	bne r1, r3, .LBB159_31
.LBB159_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB159_31
.LBB159_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB159_8
.LBB159_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB159_16
.LBB159_7:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB159_16
.LBB159_8:
	addi r13, r0, 70
	bgt r1, r13, .LBB159_17
.LBB159_9:
	beq r1, r0, .LBB159_31
.LBB159_10:
	addi r3, r0, 65
	bne r1, r3, .LBB159_33
.LBB159_11:
	addi r4, r0, 4
	add r3, r11, r0
	ldw r13, sp+1032
	ldw r12, sp+1036
	ldw r11, sp+1040
	ldw lr, sp+0
	addi sp, sp, 1044
	jal r0, fio_xrd_s
.LBB159_12:
	lui r1, %hi(fio_l_quoted)
	ldbu r3, r1+%lo(fio_l_quoted)
	lui r1, %hi(fio_ltok)
	ldw r5, r1+%lo(fio_ltok)
	addi r1, r0, 1
	beq r3, r1, .LBB159_32
.LBB159_13:
	ldbu r3, r5+0
	addi r4, r0, 46
	seq r3, r3, r4
	add r3, r5, r3
	ldbu r3, r3+0
	addi r3, r3, -70
	andi r4, r3, 254
	slli r3, r3, 7
	srli r4, r4, 1
	or  r3, r3, r4
	andi r3, r3, 255
	addi r4, r0, 23
	bgtu r3, r4, .LBB159_32
.LBB159_14:
	slli r3, r3, 2
	lui r4, %hi(.LJTI159_0)
	addi r4, r4, %lo(.LJTI159_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB159_15:
	stw r11+0, r0
	jal r0, .LBB159_31
.LBB159_16:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r13, r0, 70
	ble r1, r13, .LBB159_9
.LBB159_17:
	addi r3, r0, 71
	beq r1, r3, .LBB159_19
.LBB159_18:
	addi r3, r0, 76
	bne r1, r3, .LBB159_33
.LBB159_19:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r12, sp, 8
	add r3, r12, r0
	jal r31, fio_field_in
	ldbu r1, sp+8
	addi r3, r0, 46
	seq r1, r1, r3
	or  r1, r12, r1
	ldbu r3, r1+0
	addi r1, r0, 1
	addi r4, r0, 83
	ble r3, r4, .LBB159_23
.LBB159_20:
	addi r5, r0, 84
	add r4, r1, r0
	beq r3, r5, .LBB159_26
.LBB159_21:
	addi r5, r0, 116
	add r4, r1, r0
	beq r3, r5, .LBB159_26
.LBB159_22:
	addi r4, r0, 102
	beq r3, r4, .LBB159_25
	jal r0, .LBB159_36
.LBB159_23:
	beq r3, r0, .LBB159_25
.LBB159_24:
	bne r3, r13, .LBB159_36
.LBB159_25:
	add r4, r0, r0
.LBB159_26:
	stw r11+0, r4
	lui r3, %hi(fio_rep)
	ldw r4, r3+%lo(fio_rep)
	blt r4, r1, .LBB159_28
.LBB159_27:
	addi r1, r4, -1
	stw r3+%lo(fio_rep), r1
.LBB159_28:
	ldw r1, r3+%lo(fio_rep)
	bne r1, r0, .LBB159_31
.LBB159_29:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB159_31
.LBB159_30:
	stw r11+0, r1
.LBB159_31:
	ldw r13, sp+1032
	ldw r12, sp+1036
	ldw r11, sp+1040
	ldw lr, sp+0
	addi sp, sp, 1044
	jalr r0, r31, 0
.LBB159_32:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r3, r0, 2
	jal r31, fio_die
.LBB159_33:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB159_35
.LBB159_34:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB159_35:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.131)
	addi r7, r7, %lo(.L.str.131)
	addi r3, r0, 2
	jal r31, fio_die
.LBB159_36:
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
	addi r3, r0, 2
	addi r5, sp, 8
	jal r31, fio_die
.Lfunc_end159:
	.size	fio_xrd_l, .Lfunc_end159-fio_xrd_l
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI159_0,@object
.LJTI159_0:
	.word	.LBB159_15
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_30
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_15
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_32
	.word	.LBB159_30
	.size	.LJTI159_0, 96
                                        # -- End function
	.text
	.globl	f77_rd_in                       # -- Begin function f77_rd_in
	.p2align	2
	.type	f77_rd_in,@function
f77_rd_in:                              # @f77_rd_in
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB160_8
.LBB160_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB160_6
.LBB160_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB160_6
.LBB160_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB160_5
.LBB160_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xrd_in
.LBB160_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB160_7
.LBB160_6:
	jal r31, fio_xrd_in
.LBB160_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB160_8:
	jalr r0, r31, 0
.Lfunc_end160:
	.size	f77_rd_in, .Lfunc_end160-f77_rd_in
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_in
	.type	fio_xrd_in,@function
fio_xrd_in:                             # @fio_xrd_in
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	add r12, r4, r0
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	bne r1, r0, .LBB161_7
.LBB161_1:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB161_4
.LBB161_2:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB161_6
.LBB161_3:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB161_6
.LBB161_4:
	addi r3, r0, 65
	bne r1, r3, .LBB161_7
.LBB161_5:
	add r3, r11, r0
	add r4, r12, r0
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fio_xrd_s
.LBB161_6:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r3, r0, 65
	beq r1, r3, .LBB161_5
.LBB161_7:
	addi r13, r0, 2
	bne r12, r13, .LBB161_9
.LBB161_8:
	ldh r1, r11+0
	jal r0, .LBB161_10
.LBB161_9:
	ldbu r1, r11+0
.LBB161_10:
	stw sp+4, r1
	addi r3, sp, 4
	addi r1, r0, 1
	bne r12, r1, .LBB161_13
.LBB161_11:
	jal r31, fio_xrd_l
	ldw r1, sp+4
	beq r12, r13, .LBB161_14
.LBB161_12:
	stb r11+0, r1
	jal r0, .LBB161_15
.LBB161_13:
	jal r31, fio_xrd_i
	ldw r1, sp+4
	bne r12, r13, .LBB161_12
.LBB161_14:
	sth r11+0, r1
.LBB161_15:
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end161:
	.size	fio_xrd_in, .Lfunc_end161-fio_xrd_in
                                        # -- End function
	.globl	f77_rd_d                        # -- Begin function f77_rd_d
	.p2align	2
	.type	f77_rd_d,@function
f77_rd_d:                               # @f77_rd_d
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB162_8
.LBB162_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB162_6
.LBB162_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB162_6
.LBB162_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB162_5
.LBB162_4:
	add r3, r11, r0
	jal r31, fio_xrd_d
.LBB162_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB162_7
.LBB162_6:
	jal r31, fio_xrd_d
.LBB162_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB162_8:
	jalr r0, r31, 0
.Lfunc_end162:
	.size	f77_rd_d, .Lfunc_end162-f77_rd_d
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_d
	.type	fio_xrd_d,@function
fio_xrd_d:                              # @fio_xrd_d
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB163_5
.LBB163_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB163_22
.LBB163_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB163_22
.LBB163_3:
	addi r3, r0, 1
	bne r1, r3, .LBB163_12
.LBB163_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB163_22
.LBB163_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB163_9
.LBB163_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB163_8
.LBB163_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB163_9
.LBB163_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB163_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB163_16
.LBB163_10:
	addi r4, r0, 1
	sll r4, r4, r3
	lui r5, 8196
	addi r5, r5, 2
	and r5, r4, r5
	beq r5, r0, .LBB163_13
.LBB163_11:
	addi r3, r0, 79
	seq r4, r1, r3
	addi r3, r0, 66
	seq r1, r1, r3
	lui r3, %hi(fio_w)
	ldw r3, r3+%lo(fio_w)
	sub r4, r0, r4
	andi r4, r4, 24
	xori r4, r4, 16
	sub r1, r0, r1
	ori  r5, r4, 2
	and r1, r5, r1
	xor r4, r4, r1
	addi r12, r0, 8
	add r5, r12, r0
	jal r31, fio_in_base
	stw sp+8, r2
	stw sp+4, r1
	addi r4, sp, 4
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	jal r0, .LBB163_18
.LBB163_12:
	jal r31, fio_list_real
	stw r11+4, r2
	stw r11+0, r1
	jal r0, .LBB163_22
.LBB163_13:
	bne r3, r0, .LBB163_15
.LBB163_14:
	addi r4, r0, 8
	add r3, r11, r0
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jal r0, fio_xrd_s
.LBB163_15:
	andi r3, r4, 2304
	bne r3, r0, .LBB163_23
.LBB163_16:
	beq r1, r0, .LBB163_22
.LBB163_17:
	lui r1, %hi(fio_w)
	ldw r3, r1+%lo(fio_w)
	lui r1, %hi(fio_d)
	ldw r4, r1+%lo(fio_d)
	jal r31, fio_in_real
	stw r11+4, r2
	stw r11+0, r1
.LBB163_18:
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB163_20
.LBB163_19:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB163_20:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB163_22
.LBB163_21:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB163_22:
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB163_23:
	stb sp+12, r1
	addi r6, sp, 12
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB163_25
.LBB163_24:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB163_25:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.111)
	addi r7, r7, %lo(.L.str.111)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end163:
	.size	fio_xrd_d, .Lfunc_end163-fio_xrd_d
                                        # -- End function
	.globl	f77_rd_r                        # -- Begin function f77_rd_r
	.p2align	2
	.type	f77_rd_r,@function
f77_rd_r:                               # @f77_rd_r
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB164_8
.LBB164_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB164_6
.LBB164_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB164_6
.LBB164_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB164_5
.LBB164_4:
	add r3, r11, r0
	jal r31, fio_xrd_r
.LBB164_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB164_7
.LBB164_6:
	jal r31, fio_xrd_r
.LBB164_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB164_8:
	jalr r0, r31, 0
.Lfunc_end164:
	.size	f77_rd_r, .Lfunc_end164-f77_rd_r
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_r
	.type	fio_xrd_r,@function
fio_xrd_r:                              # @fio_xrd_r
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	add r11, r3, r0
	lui r13, %hi(fio_rd_single)
	addi r14, r0, 1
	stb r13+%lo(fio_rd_single), r14
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB165_5
.LBB165_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB165_20
.LBB165_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB165_20
.LBB165_3:
	bne r1, r14, .LBB165_15
.LBB165_4:
	stb r12+%lo(fio_ldone), r14
	jal r0, .LBB165_20
.LBB165_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r15, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB165_9
.LBB165_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB165_8
.LBB165_7:
	ldw r4, r15+%lo(fio_rep)
	bgt r4, r0, .LBB165_9
.LBB165_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB165_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB165_19
.LBB165_10:
	sll r4, r14, r3
	lui r5, 8196
	addi r5, r5, 2
	and r5, r4, r5
	beq r5, r0, .LBB165_16
.LBB165_11:
	addi r3, r0, 79
	seq r4, r1, r3
	addi r3, r0, 66
	seq r1, r1, r3
	lui r3, %hi(fio_w)
	ldw r3, r3+%lo(fio_w)
	sub r4, r0, r4
	andi r4, r4, 24
	xori r4, r4, 16
	sub r1, r0, r1
	ori  r5, r4, 2
	and r1, r5, r1
	xor r4, r4, r1
	addi r12, r0, 4
	add r5, r12, r0
	jal r31, fio_in_base
	stw sp+4, r1
	addi r4, sp, 4
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	ldw r1, r15+%lo(fio_rep)
	blt r1, r14, .LBB165_13
.LBB165_12:
	addi r1, r1, -1
	stw r15+%lo(fio_rep), r1
.LBB165_13:
	ldw r1, r15+%lo(fio_rep)
	bne r1, r0, .LBB165_20
.LBB165_14:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB165_20
.LBB165_15:
	jal r31, fio_list_real
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	stw r11+0, r1
	jal r0, .LBB165_20
.LBB165_16:
	bne r3, r0, .LBB165_18
.LBB165_17:
	addi r4, r0, 4
	add r3, r11, r0
	jal r31, fio_xrd_s
	jal r0, .LBB165_20
.LBB165_18:
	andi r3, r4, 2304
	bne r3, r0, .LBB165_22
.LBB165_19:
	bne r1, r0, .LBB165_21
.LBB165_20:
	stb r13+%lo(fio_rd_single), r0
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB165_21:
	lui r1, %hi(fio_w)
	ldw r3, r1+%lo(fio_w)
	lui r1, %hi(fio_d)
	ldw r4, r1+%lo(fio_d)
	jal r31, fio_in_real
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	stw r11+0, r1
	ldw r1, r15+%lo(fio_rep)
	bge r1, r14, .LBB165_12
	jal r0, .LBB165_13
.LBB165_22:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB165_24
.LBB165_23:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB165_24:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.111)
	addi r7, r7, %lo(.L.str.111)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end165:
	.size	fio_xrd_r, .Lfunc_end165-fio_xrd_r
                                        # -- End function
	.globl	f77_rd_s                        # -- Begin function f77_rd_s
	.p2align	2
	.type	f77_rd_s,@function
f77_rd_s:                               # @f77_rd_s
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB166_8
.LBB166_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB166_6
.LBB166_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB166_6
.LBB166_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB166_5
.LBB166_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xrd_s
.LBB166_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB166_7
.LBB166_6:
	jal r31, fio_xrd_s
.LBB166_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB166_8:
	jalr r0, r31, 0
.Lfunc_end166:
	.size	f77_rd_s, .Lfunc_end166-f77_rd_s
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_s
	.type	fio_xrd_s,@function
fio_xrd_s:                              # @fio_xrd_s
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	add r12, r4, r0
	add r11, r3, r0
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB167_5
.LBB167_1:
	lui r13, %hi(fio_ldone)
	ldbu r1, r13+%lo(fio_ldone)
	bne r1, r0, .LBB167_37
.LBB167_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB167_37
.LBB167_3:
	addi r14, r0, 1
	bne r1, r14, .LBB167_32
.LBB167_4:
	stb r13+%lo(fio_ldone), r14
	jal r0, .LBB167_37
.LBB167_5:
	lui r14, %hi(fio_eor)
	ldbu r3, r14+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB167_9
.LBB167_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB167_8
.LBB167_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB167_9
.LBB167_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB167_9:
	beq r1, r0, .LBB167_37
.LBB167_10:
	addi r3, r0, 65
	beq r1, r3, .LBB167_12
.LBB167_11:
	addi r3, r0, 71
	bne r1, r3, .LBB167_38
.LBB167_12:
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	addi r4, r0, 0
	sgt r3, r1, r4
	xor r1, r1, r12
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r12, r1
	lui r3, %hi(fio_rpos)
	addi r5, r0, 1
	bge r1, r12, .LBB167_19
.LBB167_13:
	blt r12, r5, .LBB167_24
.LBB167_14:
	ldw r5, r3+%lo(fio_rpos)
	lui r6, %hi(fio_rlen)
	ldw r6, r6+%lo(fio_rlen)
	lui r7, %hi(fio_rec)
	ldw r7, r7+%lo(fio_rec)
	add r7, r7, r5
	addi r8, r0, 32
	add r9, r0, r0
	jal r0, .LBB167_16
.LBB167_15:
	add lr, r11, r9
	stb lr+0, r10
	addi r9, r9, 1
	beq r12, r9, .LBB167_24
.LBB167_16:
	add r10, r8, r0
	bge r9, r1, .LBB167_15
.LBB167_17:
	add lr, r5, r9
	add r10, r8, r0
	bge lr, r6, .LBB167_15
.LBB167_18:
	add r10, r7, r9
	ldbu r10, r10+0
	jal r0, .LBB167_15
.LBB167_19:
	blt r12, r5, .LBB167_24
.LBB167_20:
	ldw r6, r3+%lo(fio_rpos)
	lui r5, %hi(fio_rlen)
	ldw r5, r5+%lo(fio_rlen)
	lui r7, %hi(fio_rec)
	ldw r7, r7+%lo(fio_rec)
	sub r9, r0, r12
	add r6, r1, r6
	add r7, r7, r6
	addi r8, r0, 32
	jal r0, .LBB167_22
.LBB167_21:
	stb r11+0, r10
	addi r10, r9, 1
	sltu lr, r10, r9
	addi r11, r11, 1
	add r9, r10, r0
	bne lr, r0, .LBB167_24
.LBB167_22:
	add lr, r6, r9
	add r10, r8, r0
	bge lr, r5, .LBB167_21
.LBB167_23:
	add r10, r7, r9
	ldbu r10, r10+0
	jal r0, .LBB167_21
.LBB167_24:
	lui r5, %hi(fio_noadv)
	ldw r5, r5+%lo(fio_noadv)
	beq r5, r0, .LBB167_28
.LBB167_25:
	lui r5, %hi(fio_reading)
	ldbu r5, r5+%lo(fio_reading)
	andi r5, r5, 1
	beq r5, r0, .LBB167_28
.LBB167_26:
	lui r5, %hi(fio_rlen)
	ldw r5, r5+%lo(fio_rlen)
	ldw r6, r3+%lo(fio_rpos)
	sub r5, r5, r6
	sgt r4, r5, r4
	sub r4, r0, r4
	and r4, r5, r4
	xor r5, r1, r4
	slt r6, r1, r4
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r4, r5
	lui r6, %hi(fio_size)
	ldw r7, r6+%lo(fio_size)
	add r5, r5, r7
	stw r6+%lo(fio_size), r5
	ble r1, r4, .LBB167_28
.LBB167_27:
	addi r4, r0, 1
	stb r14+%lo(fio_eor), r4
.LBB167_28:
	ldw r4, r3+%lo(fio_rpos)
	add r1, r4, r1
	stw r3+%lo(fio_rpos), r1
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB167_30
.LBB167_29:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB167_30:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB167_37
.LBB167_31:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB167_37
.LBB167_32:
	lui r13, %hi(fio_ltok)
	ldw r3, r13+%lo(fio_ltok)
	jal r31, strlen
	blt r12, r14, .LBB167_37
.LBB167_33:
	ldw r3, r13+%lo(fio_ltok)
	addi r4, r0, 32
	add r5, r0, r0
	jal r0, .LBB167_35
.LBB167_34:
	add r7, r11, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r12, r5, .LBB167_37
.LBB167_35:
	add r6, r4, r0
	bge r5, r1, .LBB167_34
.LBB167_36:
	add r6, r3, r5
	ldbu r6, r6+0
	jal r0, .LBB167_34
.LBB167_37:
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB167_38:
	stb sp+4, r1
	addi r6, sp, 4
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB167_40
.LBB167_39:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB167_40:
	lui r1, %hi(.L.str.43)
	addi r1, r1, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	lui r7, %hi(.L.str.130)
	addi r7, r7, %lo(.L.str.130)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end167:
	.size	fio_xrd_s, .Lfunc_end167-fio_xrd_s
                                        # -- End function
	.globl	f77_rd_c                        # -- Begin function f77_rd_c
	.p2align	2
	.type	f77_rd_c,@function
f77_rd_c:                               # @f77_rd_c
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB168_20
.LBB168_1:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB168_9
.LBB168_2:
	lui r12, %hi(fio_in_guard)
	addi r12, r12, %lo(fio_in_guard)
	ldbu r1, r12+0
	andi r1, r1, 1
	bne r1, r0, .LBB168_9
.LBB168_3:
	add r11, r3, r0
	addi r14, r0, 1
	stb r12+0, r14
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB168_19
.LBB168_4:
	lui r13, %hi(fio_rd_single)
	stb r13+%lo(fio_rd_single), r14
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB168_15
.LBB168_5:
	lui r15, %hi(fio_ldone)
	ldbu r1, r15+%lo(fio_ldone)
	bne r1, r0, .LBB168_18
.LBB168_6:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB168_18
.LBB168_7:
	bne r1, r14, .LBB168_17
.LBB168_8:
	stb r15+%lo(fio_ldone), r14
	jal r0, .LBB168_18
.LBB168_9:
	lui r12, %hi(fio_rd_single)
	addi r12, r12, %lo(fio_rd_single)
	addi r11, r0, 1
	stb r12+0, r11
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB168_14
.LBB168_10:
	lui r13, %hi(fio_ldone)
	ldbu r1, r13+%lo(fio_ldone)
	bne r1, r0, .LBB168_19
.LBB168_11:
	add r14, r3, r0
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB168_19
.LBB168_12:
	bne r1, r11, .LBB168_16
.LBB168_13:
	stb r13+%lo(fio_ldone), r11
	jal r0, .LBB168_19
.LBB168_14:
	add r11, r3, r0
	jal r31, fio_xrd_r
	addi r3, r11, 4
	jal r31, fio_xrd_r
	jal r0, .LBB168_19
.LBB168_15:
	add r3, r11, r0
	jal r31, fio_xrd_r
	addi r3, r11, 4
	jal r31, fio_xrd_r
	jal r0, .LBB168_18
.LBB168_16:
	addi r3, sp, 12
	addi r4, sp, 4
	jal r31, fio_list_cplx_in
	ldw r1, sp+16
	ldw r3, sp+12
	add r4, r3, r0
	add r5, r1, r0
	fcvt.s.d r1, r4
	stw r14+0, r1
	ldw r1, sp+8
	ldw r3, sp+4
	add r4, r3, r0
	add r5, r1, r0
	fcvt.s.d r1, r4
	stw r14+4, r1
	jal r0, .LBB168_19
.LBB168_17:
	addi r3, sp, 12
	addi r4, sp, 4
	jal r31, fio_list_cplx_in
	ldw r1, sp+16
	ldw r3, sp+12
	add r4, r3, r0
	add r5, r1, r0
	fcvt.s.d r1, r4
	stw r11+0, r1
	ldw r1, sp+8
	ldw r3, sp+4
	add r4, r3, r0
	add r5, r1, r0
	fcvt.s.d r1, r4
	stw r11+4, r1
.LBB168_18:
	stb r13+%lo(fio_rd_single), r0
.LBB168_19:
	stb r12+0, r0
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
.LBB168_20:
	jalr r0, r31, 0
.Lfunc_end168:
	.size	f77_rd_c, .Lfunc_end168-f77_rd_c
                                        # -- End function
	.globl	f77_rd_z                        # -- Begin function f77_rd_z
	.p2align	2
	.type	f77_rd_z,@function
f77_rd_z:                               # @f77_rd_z
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB169_19
.LBB169_1:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB169_5
.LBB169_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB169_5
.LBB169_3:
	add r11, r3, r0
	addi r13, r0, 1
	stb r12+%lo(fio_in_guard), r13
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	beq r1, r0, .LBB169_11
.LBB169_4:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB169_18
.LBB169_5:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB169_10
.LBB169_6:
	lui r11, %hi(fio_ldone)
	ldbu r1, r11+%lo(fio_ldone)
	bne r1, r0, .LBB169_18
.LBB169_7:
	add r12, r3, r0
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB169_18
.LBB169_8:
	add r3, r1, r0
	addi r1, r0, 1
	bne r3, r1, .LBB169_17
.LBB169_9:
	stb r11+%lo(fio_ldone), r1
	jal r0, .LBB169_18
.LBB169_10:
	add r11, r3, r0
	jal r31, fio_xrd_d
	addi r3, r11, 8
	jal r31, fio_xrd_d
	jal r0, .LBB169_18
.LBB169_11:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB169_16
.LBB169_12:
	lui r14, %hi(fio_ldone)
	ldbu r1, r14+%lo(fio_ldone)
	bne r1, r0, .LBB169_4
.LBB169_13:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB169_4
.LBB169_14:
	bne r1, r13, .LBB169_20
.LBB169_15:
	stb r14+%lo(fio_ldone), r13
	jal r0, .LBB169_4
.LBB169_16:
	add r3, r11, r0
	jal r31, fio_xrd_d
	addi r3, r11, 8
	jal r31, fio_xrd_d
	jal r0, .LBB169_4
.LBB169_17:
	addi r3, sp, 12
	addi r4, sp, 4
	jal r31, fio_list_cplx_in
	ldw r1, sp+16
	ldw r3, sp+12
	stw r12+4, r1
	stw r12+0, r3
	ldw r1, sp+8
	ldw r3, sp+4
	stw r12+12, r1
	stw r12+8, r3
.LBB169_18:
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
.LBB169_19:
	jalr r0, r31, 0
.LBB169_20:
	addi r3, sp, 12
	addi r4, sp, 4
	jal r31, fio_list_cplx_in
	ldw r1, sp+16
	ldw r3, sp+12
	stw r11+4, r1
	stw r11+0, r3
	ldw r1, sp+8
	ldw r3, sp+4
	stw r11+12, r1
	stw r11+8, r3
	jal r0, .LBB169_4
.Lfunc_end169:
	.size	f77_rd_z, .Lfunc_end169-f77_rd_z
                                        # -- End function
	.globl	f77_wr_end                      # -- Begin function f77_wr_end
	.p2align	2
	.type	f77_wr_end,@function
f77_wr_end:                             # @f77_wr_end
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	stw sp+4, r18
	lui r15, %hi(fio_stat)
	ldw r1, r15+%lo(fio_stat)
	lui r16, %hi(fio_flags)
	lui r11, %hi(fio_noadv)
	lui r14, %hi(fio_ibuf)
	lui r12, %hi(fio_open_rec)
	lui r13, %hi(fio_draining)
	bne r1, r0, .LBB170_15
.LBB170_1:
	ldw r1, r16+%lo(fio_flags)
	beq r1, r0, .LBB170_10
.LBB170_2:
	lui r17, %hi(fio_in_guard)
	ldbu r1, r17+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB170_10
.LBB170_3:
	addi r18, r0, 1
	stb r17+%lo(fio_in_guard), r18
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB170_9
.LBB170_4:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	bne r1, r0, .LBB170_8
.LBB170_5:
	lui r1, %hi(fio_desc)
	ldw r4, r1+%lo(fio_desc)
	lui r3, %hi(fio_rep)
	beq r4, r0, .LBB170_7
.LBB170_6:
	ldw r4, r3+%lo(fio_rep)
	bgt r4, r0, .LBB170_8
.LBB170_7:
	stb r13+%lo(fio_draining), r18
	add r18, r0, r0
	stw r1+%lo(fio_desc), r0
	stw r3+%lo(fio_rep), r0
	jal r31, fio_next_desc
	stb r13+%lo(fio_draining), r18
.LBB170_8:
	ldw r1, r11+%lo(fio_noadv)
	addi r3, r0, 0
	sne r1, r1, r3
	ldw r4, r14+%lo(fio_ibuf)
	seq r3, r4, r3
	and r1, r1, r3
	stw r12+%lo(fio_open_rec), r1
	add r18, r0, r0
	stw r11+%lo(fio_noadv), r0
	jal r31, fio_flush_line
	stw r12+%lo(fio_open_rec), r18
	stw r14+%lo(fio_ibuf), r18
.LBB170_9:
	stb r17+%lo(fio_in_guard), r0
	jal r0, .LBB170_15
.LBB170_10:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	bne r1, r0, .LBB170_14
.LBB170_11:
	lui r1, %hi(fio_desc)
	ldw r4, r1+%lo(fio_desc)
	lui r3, %hi(fio_rep)
	beq r4, r0, .LBB170_13
.LBB170_12:
	ldw r4, r3+%lo(fio_rep)
	bgt r4, r0, .LBB170_14
.LBB170_13:
	addi r4, r0, 1
	stb r13+%lo(fio_draining), r4
	add r17, r0, r0
	stw r1+%lo(fio_desc), r0
	stw r3+%lo(fio_rep), r0
	jal r31, fio_next_desc
	stb r13+%lo(fio_draining), r17
.LBB170_14:
	ldw r1, r11+%lo(fio_noadv)
	addi r3, r0, 0
	sne r1, r1, r3
	ldw r4, r14+%lo(fio_ibuf)
	seq r3, r4, r3
	and r1, r1, r3
	stw r12+%lo(fio_open_rec), r1
	add r17, r0, r0
	stw r11+%lo(fio_noadv), r0
	jal r31, fio_flush_line
	stw r12+%lo(fio_open_rec), r17
	stw r14+%lo(fio_ibuf), r17
.LBB170_15:
	ldw r1, r15+%lo(fio_stat)
	stw r15+%lo(fio_stat), r0
	stw r16+%lo(fio_flags), r0
	lui r4, %hi(fio_busy)
	stb r4+%lo(fio_busy), r0
	lui r4, %hi(fio_reading)
	stb r4+%lo(fio_reading), r0
	stw r14+%lo(fio_ibuf), r0
	stw r11+%lo(fio_noadv), r0
	stw r12+%lo(fio_open_rec), r0
	stb r13+%lo(fio_draining), r0
	lui r4, %hi(fio_sizep)
	stw r4+%lo(fio_sizep), r0
	lui r4, %hi(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	lui r4, %hi(fio_rd_single)
	stb r4+%lo(fio_rd_single), r0
	beq r1, r0, .LBB170_17
.LBB170_16:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB170_17:
	ldw r18, sp+4
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.Lfunc_end170:
	.size	f77_wr_end, .Lfunc_end170-f77_wr_end
                                        # -- End function
	.globl	f77_wu_end                      # -- Begin function f77_wu_end
	.p2align	2
	.type	f77_wu_end,@function
f77_wu_end:                             # @f77_wu_end
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r11, %hi(fio_stat)
	ldw r1, r11+%lo(fio_stat)
	lui r12, %hi(fio_flags)
	bne r1, r0, .LBB171_7
.LBB171_1:
	ldw r1, r12+%lo(fio_flags)
	beq r1, r0, .LBB171_6
.LBB171_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB171_6
.LBB171_3:
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB171_5
.LBB171_4:
	jal r31, fio_xwu_end
.LBB171_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB171_7
.LBB171_6:
	jal r31, fio_xwu_end
.LBB171_7:
	ldw r1, r11+%lo(fio_stat)
	stw r11+%lo(fio_stat), r0
	stw r12+%lo(fio_flags), r0
	lui r4, %hi(fio_busy)
	stb r4+%lo(fio_busy), r0
	lui r4, %hi(fio_reading)
	stb r4+%lo(fio_reading), r0
	lui r4, %hi(fio_ibuf)
	stw r4+%lo(fio_ibuf), r0
	lui r4, %hi(fio_noadv)
	stw r4+%lo(fio_noadv), r0
	lui r4, %hi(fio_open_rec)
	stw r4+%lo(fio_open_rec), r0
	lui r4, %hi(fio_draining)
	stb r4+%lo(fio_draining), r0
	lui r4, %hi(fio_sizep)
	stw r4+%lo(fio_sizep), r0
	lui r4, %hi(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	lui r4, %hi(fio_rd_single)
	stb r4+%lo(fio_rd_single), r0
	beq r1, r0, .LBB171_9
.LBB171_8:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB171_9:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end171:
	.size	f77_wu_end, .Lfunc_end171-f77_wu_end
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xwu_end
	.type	fio_xwu_end,@function
fio_xwu_end:                            # @fio_xwu_end
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	lui r1, %hi(fio_out)
	ldw r1, r1+%lo(fio_out)
	addi r3, r0, 0
	seq r3, r1, r3
	lui r4, %hi(stdout)
	ldw r4, r4+%lo(stdout)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r11, r1, r3
	lui r16, %hi(fio_unit)
	ldw r1, r16+%lo(fio_unit)
	addi r3, r1, -1
	addi r17, r0, 998
	bgtu r3, r17, .LBB172_5
.LBB172_1:
	slli r1, r1, 2
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB172_5
.LBB172_2:
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r1, r1, r3
	ldw r12, r1+0
	lui r13, %hi(fio_ulen)
	ldw r1, r13+%lo(fio_ulen)
	bgt r1, r12, .LBB172_8
.LBB172_3:
	lui r1, %hi(fio_urec)
	ldw r3, r1+%lo(fio_urec)
	ldw r5, r13+%lo(fio_ulen)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	ldw r1, r13+%lo(fio_ulen)
	bge r1, r12, .LBB172_7
.LBB172_4:
	add r3, r0, r0
	add r4, r11, r0
	jal r31, fputc
	ldw r1, r13+%lo(fio_ulen)
	addi r1, r1, 1
	stw r13+%lo(fio_ulen), r1
	blt r1, r12, .LBB172_4
	jal r0, .LBB172_7
.LBB172_5:
	lui r1, %hi(fio_ulen)
	ldw r12, r1+%lo(fio_ulen)
	stw sp+4, r12
	addi r13, sp, 4
	addi r14, r0, 1
	addi r15, r0, 4
	add r3, r13, r0
	add r4, r14, r0
	add r5, r15, r0
	add r6, r11, r0
	jal r31, fwrite
	lui r1, %hi(fio_urec)
	ldw r3, r1+%lo(fio_urec)
	add r4, r14, r0
	add r5, r12, r0
	add r6, r11, r0
	jal r31, fwrite
	add r3, r13, r0
	add r4, r14, r0
	add r5, r15, r0
	add r6, r11, r0
	jal r31, fwrite
	ldw r1, r16+%lo(fio_unit)
	addi r1, r1, -1
	bgtu r1, r17, .LBB172_7
.LBB172_6:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r16+%lo(fio_unit)
	slli r3, r3, 2
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	add r3, r3, r4
	stw r3+0, r1
.LBB172_7:
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.LBB172_8:
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end172:
	.size	fio_xwu_end, .Lfunc_end172-fio_xwu_end
                                        # -- End function
	.globl	f77_rd_end                      # -- Begin function f77_rd_end
	.p2align	2
	.type	f77_rd_end,@function
f77_rd_end:                             # @f77_rd_end
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r11, %hi(fio_stat)
	ldw r1, r11+%lo(fio_stat)
	lui r12, %hi(fio_flags)
	bne r1, r0, .LBB173_7
.LBB173_1:
	ldw r1, r12+%lo(fio_flags)
	beq r1, r0, .LBB173_6
.LBB173_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB173_6
.LBB173_3:
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB173_5
.LBB173_4:
	jal r31, fio_xrd_end
.LBB173_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB173_7
.LBB173_6:
	jal r31, fio_xrd_end
.LBB173_7:
	ldw r1, r11+%lo(fio_stat)
	stw r11+%lo(fio_stat), r0
	stw r12+%lo(fio_flags), r0
	lui r4, %hi(fio_busy)
	stb r4+%lo(fio_busy), r0
	lui r4, %hi(fio_reading)
	stb r4+%lo(fio_reading), r0
	lui r4, %hi(fio_ibuf)
	stw r4+%lo(fio_ibuf), r0
	lui r4, %hi(fio_noadv)
	stw r4+%lo(fio_noadv), r0
	lui r4, %hi(fio_open_rec)
	stw r4+%lo(fio_open_rec), r0
	lui r4, %hi(fio_draining)
	stb r4+%lo(fio_draining), r0
	lui r4, %hi(fio_sizep)
	stw r4+%lo(fio_sizep), r0
	lui r4, %hi(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	lui r4, %hi(fio_rd_single)
	stb r4+%lo(fio_rd_single), r0
	beq r1, r0, .LBB173_9
.LBB173_8:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB173_9:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end173:
	.size	f77_rd_end, .Lfunc_end173-f77_rd_end
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrd_end
	.type	fio_xrd_end,@function
fio_xrd_end:                            # @fio_xrd_end
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	beq r1, r0, .LBB174_7
.LBB174_1:
	lui r11, %hi(fio_eor)
	ldbu r1, r11+%lo(fio_eor)
	bne r1, r0, .LBB174_3
.LBB174_2:
	lui r1, %hi(fio_unit)
	ldw r1, r1+%lo(fio_unit)
	addi r3, r1, -1
	addi r4, r0, 999
	sltu r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	slli r12, r1, 2
	lui r1, %hi(fio_psave)
	addi r1, r1, %lo(fio_psave)
	add r13, r12, r1
	ldw r3, r13+0
	jal r31, free
	lui r14, %hi(fio_rlen)
	ldw r1, r14+%lo(fio_rlen)
	addi r3, r1, 1
	jal r31, malloc
	stw r13+0, r1
	lui r3, %hi(fio_rec)
	ldw r4, r3+%lo(fio_rec)
	ldw r5, r14+%lo(fio_rlen)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r14+%lo(fio_rlen)
	lui r3, %hi(fio_plen)
	addi r3, r3, %lo(fio_plen)
	add r3, r12, r3
	stw r3+0, r1
	lui r1, %hi(fio_rpos)
	ldw r1, r1+%lo(fio_rpos)
	lui r3, %hi(fio_ppos)
	addi r3, r3, %lo(fio_ppos)
	add r3, r12, r3
	stw r3+0, r1
	lui r1, %hi(fio_pend)
	addi r1, r1, %lo(fio_pend)
	add r1, r12, r1
	addi r3, r0, 1
	stw r1+0, r3
.LBB174_3:
	lui r1, %hi(fio_sizep)
	ldw r1, r1+%lo(fio_sizep)
	beq r1, r0, .LBB174_5
.LBB174_4:
	lui r3, %hi(fio_size)
	ldw r3, r3+%lo(fio_size)
	stw r1+0, r3
.LBB174_5:
	ldbu r1, r11+%lo(fio_eor)
	addi r3, r0, 1
	bne r1, r3, .LBB174_7
.LBB174_6:
	lui r1, %hi(fio_flags)
	ldbu r3, r1+%lo(fio_flags)
	andi r3, r3, 12
	beq r3, r0, .LBB174_8
.LBB174_7:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB174_8:
	stw r1+%lo(fio_flags), r0
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end174:
	.size	fio_xrd_end, .Lfunc_end174-fio_xrd_end
                                        # -- End function
	.globl	f77_ru_end                      # -- Begin function f77_ru_end
	.p2align	2
	.type	f77_ru_end,@function
f77_ru_end:                             # @f77_ru_end
# %bb.0:
	lui r3, %hi(fio_stat)
	ldw r1, r3+%lo(fio_stat)
	stw r3+%lo(fio_stat), r0
	lui r3, %hi(fio_flags)
	stw r3+%lo(fio_flags), r0
	lui r3, %hi(fio_busy)
	stb r3+%lo(fio_busy), r0
	lui r3, %hi(fio_reading)
	stb r3+%lo(fio_reading), r0
	lui r3, %hi(fio_ibuf)
	stw r3+%lo(fio_ibuf), r0
	lui r3, %hi(fio_noadv)
	stw r3+%lo(fio_noadv), r0
	lui r3, %hi(fio_open_rec)
	stw r3+%lo(fio_open_rec), r0
	lui r3, %hi(fio_draining)
	stb r3+%lo(fio_draining), r0
	lui r3, %hi(fio_sizep)
	stw r3+%lo(fio_sizep), r0
	lui r3, %hi(fio_rec_next)
	stw r3+%lo(fio_rec_next), r0
	lui r3, %hi(fio_rd_single)
	stb r3+%lo(fio_rd_single), r0
	beq r1, r0, .LBB175_2
.LBB175_1:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB175_2:
	jalr r0, r31, 0
.Lfunc_end175:
	.size	f77_ru_end, .Lfunc_end175-f77_ru_end
                                        # -- End function
	.globl	f77_iolen_begin                 # -- Begin function f77_iolen_begin
	.p2align	2
	.type	f77_iolen_begin,@function
f77_iolen_begin:                        # @f77_iolen_begin
# %bb.0:
	lui r3, %hi(fio_busy)
	ldbu r4, r3+%lo(fio_busy)
	addi r1, r0, 1
	beq r4, r1, .LBB176_6
.LBB176_1:
	stb r3+%lo(fio_busy), r1
	lui r3, %hi(fio_uend_init)
	ldbu r4, r3+%lo(fio_uend_init)
	bne r4, r0, .LBB176_5
.LBB176_2:
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	addi r5, r0, -1
	lui r6, 1
	addi r6, r6, -96
	add r7, r0, r0
.LBB176_3:
	add r8, r7, r4
	stw r8+0, r5
	addi r7, r7, 4
	bne r7, r6, .LBB176_3
.LBB176_4:
	stb r3+%lo(fio_uend_init), r1
.LBB176_5:
	lui r1, %hi(fio_flags_next)
	ldw r3, r1+%lo(fio_flags_next)
	lui r4, %hi(fio_flags)
	stw r4+%lo(fio_flags), r3
	stw r1+%lo(fio_flags_next), r0
	lui r1, %hi(fio_stat)
	stw r1+%lo(fio_stat), r0
	lui r1, %hi(fio_in_guard)
	stb r1+%lo(fio_in_guard), r0
	lui r1, %hi(fio_ulen)
	stw r1+%lo(fio_ulen), r0
	jalr r0, r31, 0
.LBB176_6:
	addi sp, sp, -4
	stw sp+0, lr
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r3, %hi(.L.str.55)
	addi r3, r3, %lo(.L.str.55)
	jal r31, f77_die
.Lfunc_end176:
	.size	f77_iolen_begin, .Lfunc_end176-f77_iolen_begin
                                        # -- End function
	.globl	f77_iolen_end                   # -- Begin function f77_iolen_end
	.p2align	2
	.type	f77_iolen_end,@function
f77_iolen_end:                          # @f77_iolen_end
# %bb.0:
	lui r1, %hi(fio_ulen)
	ldw r1, r1+%lo(fio_ulen)
	lui r3, %hi(fio_stat)
	ldw r4, r3+%lo(fio_stat)
	stw r3+%lo(fio_stat), r0
	lui r3, %hi(fio_flags)
	stw r3+%lo(fio_flags), r0
	lui r3, %hi(fio_busy)
	stb r3+%lo(fio_busy), r0
	lui r3, %hi(fio_reading)
	stb r3+%lo(fio_reading), r0
	lui r3, %hi(fio_ibuf)
	stw r3+%lo(fio_ibuf), r0
	lui r3, %hi(fio_noadv)
	stw r3+%lo(fio_noadv), r0
	lui r3, %hi(fio_open_rec)
	stw r3+%lo(fio_open_rec), r0
	lui r3, %hi(fio_draining)
	stb r3+%lo(fio_draining), r0
	lui r3, %hi(fio_sizep)
	stw r3+%lo(fio_sizep), r0
	lui r3, %hi(fio_rec_next)
	stw r3+%lo(fio_rec_next), r0
	lui r3, %hi(fio_rd_single)
	stb r3+%lo(fio_rd_single), r0
	beq r4, r0, .LBB177_2
.LBB177_1:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB177_2:
	jalr r0, r31, 0
.Lfunc_end177:
	.size	f77_iolen_end, .Lfunc_end177-f77_iolen_end
                                        # -- End function
	.globl	f77_nml_begin                   # -- Begin function f77_nml_begin
	.p2align	2
	.type	f77_nml_begin,@function
f77_nml_begin:                          # @f77_nml_begin
# %bb.0:
	addi sp, sp, -168
	stw sp+0, lr
	stw sp+4, fp
	stw sp+164, r11
	stw sp+160, r12
	stw sp+156, r13
	stw sp+152, r14
	stw sp+148, r15
	stw sp+144, r16
	stw sp+140, r17
	stw sp+136, r18
	stw sp+132, r19
	stw sp+128, r20
	stw sp+124, r21
	stw sp+120, r22
	stw sp+116, r23
	stw sp+112, r24
	stw sp+108, r25
	stw sp+104, r26
	stw sp+100, r27
	stw sp+96, r28
	add r14, r6, r0
	lui r27, %hi(nml_unit)
	stw r27+%lo(nml_unit), r3
	lui r1, %hi(nml_reading)
	stw r1+%lo(nml_reading), r6
	lui r28, %hi(nml_flags)
	stw r28+%lo(nml_flags), r7
	lui fp, %hi(fio_flags_next)
	stw fp+%lo(fio_flags_next), r0
	lui r1, %hi(nml_status)
	stw sp+20, r1
	stw r1+%lo(nml_status), r0
	lui r1, %hi(nml_ndim)
	stw r1+%lo(nml_ndim), r0
	lui r1, %hi(nml_err)
	stb r1+%lo(nml_err), r0
	addi r1, r0, 31
	slt r1, r5, r1
	sub r1, r0, r1
	xori r3, r5, 31
	and r1, r3, r1
	xori r12, r1, 31
	addi r19, r0, 1
	lui r11, %hi(nml_grp)
	addi r11, r11, %lo(nml_grp)
	blt r5, r19, .LBB178_3
.LBB178_1:
	add r13, r4, r0
	add r15, r0, r0
.LBB178_2:
	add r1, r13, r15
	ldbu r3, r1+0
	jal r31, toupper
	add r3, r15, r11
	stb r3+0, r1
	addi r15, r15, 1
	bne r12, r15, .LBB178_2
.LBB178_3:
	add r1, r12, r11
	stb r1+0, r0
	beq r14, r0, .LBB178_84
.LBB178_4:
	lui r1, %hi(nml_nasg)
	stw sp+12, r1
	stw r1+%lo(nml_nasg), r0
	lui r1, %hi(nml_nval)
	stw sp+16, r1
	stw r1+%lo(nml_nval), r0
	lui r3, %hi(nml_grp)
	addi r3, r3, %lo(nml_grp)
	stw sp+36, r3
	jal r31, strlen
	stw sp+40, r1
	lui r22, %hi(nml_tlen)
	stw r22+%lo(nml_tlen), r0
	lui r21, %hi(nml_tcap)
	ldw r1, r21+%lo(nml_tcap)
	addi r26, r0, 0
	lui r3, 1
	stw sp+44, r3
	lui r24, %hi(nml_text)
	bgt r1, r19, .LBB178_9
.LBB178_5:
	seq r3, r1, r26
	slli r1, r1, 1
	ldw r4, sp+44
	xor r4, r1, r4
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r1, r3
	addi r1, r0, 2
.LBB178_6:
	add r13, r3, r0
	slli r3, r3, 1
	blt r13, r1, .LBB178_6
.LBB178_7:
	ldw r3, r24+%lo(nml_text)
	add r4, r13, r0
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_8:
	stw r24+%lo(nml_text), r1
	stw r21+%lo(nml_tcap), r13
.LBB178_9:
	ldw r1, r24+%lo(nml_text)
	ldw r3, r22+%lo(nml_tlen)
	add r3, r1, r3
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	add r5, r0, r0
	jal r31, memcpy
	ldw r1, r22+%lo(nml_tlen)
	ldw r3, r24+%lo(nml_text)
	add r1, r3, r1
	stb r1+0, r0
	ldw r1, r28+%lo(nml_flags)
	stw fp+%lo(fio_flags_next), r1
	ldw r3, r27+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	stw sp+24, r5
	jal r31, f77_rd_begin
	lui r13, %hi(fio_rlen)
	ldw r11, r13+%lo(fio_rlen)
	add r3, r0, r0
	jal r31, free
	addi r3, r11, 5
	jal r31, malloc
	beq r1, r0, .LBB178_241
.LBB178_10:
	add r14, r1, r0
	ldw r1, sp+40
	addi r1, r1, 1
	stw sp+8, r1
	addi r25, r0, 32
	addi r12, r0, 2
	addi r1, r0, 38
	stw sp+28, r1
	stw sp+48, r0
	add r20, r0, r0
                                        # implicit-def: $r18
	stw sp+32, r26
	jal r0, .LBB178_12
.LBB178_11:
	ldw r1, r28+%lo(nml_flags)
	stw fp+%lo(fio_flags_next), r1
	ldw r3, r27+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	jal r31, f77_rd_begin
	ldw r11, r13+%lo(fio_rlen)
	add r3, r14, r0
	jal r31, free
	addi r3, r11, 5
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB178_241
.LBB178_12:
	addi r23, r11, 1
	add r3, r14, r0
	add r4, r23, r0
	jal r31, f77_rd_s
	jal r31, f77_rd_end
	beq r1, r0, .LBB178_14
.LBB178_13:
	add r16, r1, r0
	add r3, r14, r0
	jal r31, free
	addi r1, r0, 1
	add r18, r16, r0
	jal r0, .LBB178_75
.LBB178_14:
	blt r11, r19, .LBB178_19
.LBB178_15:
	add r1, r14, r11
	ldbu r1, r1+0
	bne r1, r25, .LBB178_18
.LBB178_16:
	addi r1, r11, -1
	addi r3, r11, 1
	add r11, r1, r0
	bgt r3, r12, .LBB178_15
.LBB178_17:
	add r23, r19, r0
	jal r0, .LBB178_19
.LBB178_18:
	addi r23, r11, 1
.LBB178_19:
	ldw r1, sp+48
	seq r15, r1, r26
	beq r20, r0, .LBB178_21
.LBB178_20:
	add r20, r19, r0
	jal r0, .LBB178_39
.LBB178_21:
	ldbu r1, r14+0
	ori  r1, r1, 2
	ldw r3, sp+28
	bne r1, r3, .LBB178_23
.LBB178_22:
	stw sp+48, r19
	add r15, r0, r0
.LBB178_23:
	bge r15, r23, .LBB178_36
.LBB178_24:
	add r11, r14, r15
	ldbu r1, r11+0
	bne r1, r25, .LBB178_27
.LBB178_25:
	addi r15, r15, 1
	bne r23, r15, .LBB178_24
.LBB178_26:
	add r20, r0, r0
	add r15, r23, r0
	jal r0, .LBB178_37
.LBB178_27:
	addi r3, r0, 36
	beq r1, r3, .LBB178_29
.LBB178_28:
	ldw r3, sp+28
	bne r1, r3, .LBB178_36
.LBB178_29:
	addi r20, r0, 1
	ldw r1, sp+40
	blt r1, r20, .LBB178_34
.LBB178_30:
	add r16, r0, r0
.LBB178_31:
	add r1, r15, r16
	addi r1, r1, 1
	bge r1, r23, .LBB178_36
.LBB178_32:
	add r1, r11, r16
	ldbu r3, r1+1
	jal r31, toupper
	ldw r3, sp+36
	add r3, r16, r3
	ldb r3, r3+0
	bne r1, r3, .LBB178_36
.LBB178_33:
	addi r16, r16, 1
	ldw r1, sp+40
	bne r1, r16, .LBB178_31
.LBB178_34:
	ldw r1, sp+8
	add r11, r1, r15
	bge r11, r23, .LBB178_81
.LBB178_35:
	add r1, r14, r1
	add r1, r1, r15
	ldbu r16, r1+0
	add r3, r16, r0
	jal r31, isalnum
	beq r1, r0, .LBB178_77
.LBB178_36:
	add r20, r0, r0
.LBB178_37:
	add r3, r0, r0
	ldw r1, sp+24
.LBB178_38:
	beq r3, r0, .LBB178_75
.LBB178_39:
	add r16, r14, r15
	bge r15, r23, .LBB178_64
.LBB178_40:
	add r1, r0, r0
	add r11, r15, r0
	jal r0, .LBB178_42
.LBB178_41:
	addi r11, r11, 1
	add r1, r3, r0
	bge r11, r23, .LBB178_64
.LBB178_42:
	add r17, r14, r11
	ldb r3, r17+0
	beq r1, r0, .LBB178_44
.LBB178_43:
	seq r3, r1, r3
	sub r3, r0, r3
	and r3, r1, r3
	xor r3, r1, r3
	addi r1, r0, 13
	bne r1, r0, .LBB178_61
	jal r0, .LBB178_41
.LBB178_44:
	andi r1, r3, 255
	addi r4, r1, -33
	addi r1, r0, 14
	bgtu r4, r1, .LBB178_47
.LBB178_45:
	addi r1, r0, 13
	slli r4, r4, 2
	lui r5, %hi(.LJTI178_0)
	addi r5, r5, %lo(.LJTI178_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB178_46:
	addi r1, r0, 11
	add r23, r11, r0
	jal r0, .LBB178_59
.LBB178_47:
	addi r1, r0, -3
	and r1, r3, r1
	addi r3, r0, 36
	bne r1, r3, .LBB178_58
.LBB178_48:
	addi r26, r11, 3
	bge r26, r23, .LBB178_62
.LBB178_49:
	ldbu r3, r17+1
	jal r31, toupper
	addi r3, r0, 69
	bne r1, r3, .LBB178_62
.LBB178_50:
	ldbu r3, r17+2
	jal r31, toupper
	addi r3, r0, 78
	bne r1, r3, .LBB178_62
.LBB178_51:
	add r1, r14, r26
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r0, 68
	ldw r26, sp+32
	bne r1, r3, .LBB178_58
.LBB178_52:
	sub r17, r11, r15
	ldw r1, r22+%lo(nml_tlen)
	add r1, r17, r1
	addi r1, r1, 2
	ldw r3, r21+%lo(nml_tcap)
	ble r1, r3, .LBB178_57
.LBB178_53:
	seq r4, r3, r26
	slli r3, r3, 1
	ldw r5, sp+44
	xor r5, r3, r5
	sub r4, r0, r4
	and r4, r5, r4
	xor r3, r3, r4
.LBB178_54:
	add r18, r3, r0
	slli r3, r3, 1
	blt r18, r1, .LBB178_54
.LBB178_55:
	ldw r3, r24+%lo(nml_text)
	add r4, r18, r0
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_56:
	stw r24+%lo(nml_text), r1
	stw r21+%lo(nml_tcap), r18
.LBB178_57:
	ldw r1, r24+%lo(nml_text)
	ldw r3, r22+%lo(nml_tlen)
	add r3, r1, r3
	add r4, r16, r0
	add r5, r17, r0
	jal r31, memcpy
	ldw r1, r22+%lo(nml_tlen)
	add r1, r1, r17
	stw r22+%lo(nml_tlen), r1
	ldw r3, r24+%lo(nml_text)
	add r1, r3, r1
	stb r1+0, r0
	add r3, r14, r0
	jal r31, free
	addi r1, r0, 1
	add r18, r0, r0
	jal r0, .LBB178_59
.LBB178_58:
	add r1, r0, r0
.LBB178_59:
	add r3, r0, r0
.LBB178_60:
	beq r1, r0, .LBB178_41
.LBB178_61:
	addi r4, r0, 13
	beq r1, r4, .LBB178_41
	jal r0, .LBB178_63
.LBB178_62:
	add r1, r0, r0
	add r3, r0, r0
	ldw r26, sp+32
	bne r1, r0, .LBB178_61
	jal r0, .LBB178_41
.LBB178_63:
	addi r3, r0, 11
	bne r1, r3, .LBB178_75
.LBB178_64:
	sub r15, r23, r15
	ldw r1, r22+%lo(nml_tlen)
	add r1, r15, r1
	addi r1, r1, 2
	ldw r3, r21+%lo(nml_tcap)
	ble r1, r3, .LBB178_69
.LBB178_65:
	seq r4, r3, r26
	slli r3, r3, 1
	ldw r5, sp+44
	xor r5, r3, r5
	sub r4, r0, r4
	and r4, r5, r4
	xor r3, r3, r4
.LBB178_66:
	add r17, r3, r0
	slli r3, r3, 1
	blt r17, r1, .LBB178_66
.LBB178_67:
	ldw r3, r24+%lo(nml_text)
	add r4, r17, r0
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_68:
	stw r24+%lo(nml_text), r1
	stw r21+%lo(nml_tcap), r17
.LBB178_69:
	ldw r1, r24+%lo(nml_text)
	ldw r3, r22+%lo(nml_tlen)
	add r3, r1, r3
	add r4, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	ldw r1, r22+%lo(nml_tlen)
	add r1, r1, r15
	stw r22+%lo(nml_tlen), r1
	ldw r3, r24+%lo(nml_text)
	add r4, r3, r1
	stb r4+0, r0
	addi r1, r1, 3
	ldw r4, r21+%lo(nml_tcap)
	ble r1, r4, .LBB178_74
.LBB178_70:
	seq r5, r4, r26
	slli r4, r4, 1
	ldw r6, sp+44
	xor r6, r4, r6
	sub r5, r0, r5
	and r5, r6, r5
	xor r4, r4, r5
.LBB178_71:
	add r15, r4, r0
	slli r4, r4, 1
	blt r15, r1, .LBB178_71
.LBB178_72:
	add r4, r15, r0
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_73:
	stw r24+%lo(nml_text), r1
	stw r21+%lo(nml_tcap), r15
.LBB178_74:
	ldw r1, r24+%lo(nml_text)
	ldw r3, r22+%lo(nml_tlen)
	add r3, r1, r3
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r5, r0, 1
	jal r31, memcpy
	ldw r1, r22+%lo(nml_tlen)
	addi r1, r1, 1
	stw r22+%lo(nml_tlen), r1
	ldw r3, r24+%lo(nml_text)
	add r1, r3, r1
	stb r1+0, r0
	add r1, r0, r0
.LBB178_75:
	addi r3, r0, 3
	beq r1, r3, .LBB178_11
.LBB178_76:
	beq r1, r0, .LBB178_11
	jal r0, .LBB178_82
.LBB178_77:
	addi r1, r16, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB178_36
.LBB178_78:
	addi r1, r0, 64
	beq r16, r1, .LBB178_36
.LBB178_79:
	addi r4, r0, 95
	add r20, r0, r0
	add r3, r0, r0
	ldw r1, sp+24
	beq r16, r4, .LBB178_38
.LBB178_80:
	addi r20, r0, 1
.LBB178_81:
	add r15, r11, r0
	add r3, r20, r0
	add r1, r0, r0
	jal r0, .LBB178_38
.LBB178_82:
	beq r18, r0, .LBB178_91
.LBB178_83:
	ldw r1, sp+20
	stw r1+%lo(nml_status), r18
	jal r0, .LBB178_90
.LBB178_84:
	lui r1, 2
	addi r1, r1, 1568
	sth sp+52, r1
	addi r1, sp, 52
	addi r3, r1, 2
	lui r4, %hi(nml_grp)
	addi r4, r4, %lo(nml_grp)
	add r5, r12, r0
	jal r31, memcpy
	ldw r13, sp+20
	ldw r1, r13+%lo(nml_status)
	bne r1, r0, .LBB178_86
.LBB178_85:
	addi r11, r12, 2
	ldw r1, r28+%lo(nml_flags)
	stw fp+%lo(fio_flags_next), r1
	ldw r3, r27+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	addi r3, sp, 52
	add r4, r11, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r13+%lo(nml_status), r1
.LBB178_86:
	lui r1, %hi(nml_width)
	addi r12, r0, 1
	stb r1+%lo(nml_width), r12
	lui r13, %hi(nml_linecap)
	ldw r1, r13+%lo(nml_linecap)
	addi r3, r0, 1023
	lui r14, %hi(nml_line)
	bgt r1, r3, .LBB178_89
.LBB178_87:
	ldw r3, r14+%lo(nml_line)
	lui r1, 1
	addi r11, r1, -2048
	add r4, r11, r0
	jal r31, realloc
	stw r14+%lo(nml_line), r1
	beq r1, r0, .LBB178_242
.LBB178_88:
	stw r13+%lo(nml_linecap), r11
.LBB178_89:
	ldw r1, r14+%lo(nml_line)
	addi r3, r0, 32
	stb r1+0, r3
	lui r1, %hi(nml_len)
	stw r1+%lo(nml_len), r12
	lui r1, %hi(nml_npend)
	addi r3, r0, -1
	stw r1+%lo(nml_npend), r3
.LBB178_90:
	ldw r28, sp+96
	ldw r27, sp+100
	ldw r26, sp+104
	ldw r25, sp+108
	ldw r24, sp+112
	ldw r23, sp+116
	ldw r22, sp+120
	ldw r21, sp+124
	ldw r20, sp+128
	ldw r19, sp+132
	ldw r18, sp+136
	ldw r17, sp+140
	ldw r16, sp+144
	ldw r15, sp+148
	ldw r14, sp+152
	ldw r13, sp+156
	ldw r12, sp+160
	ldw r11, sp+164
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 168
	jalr r0, r31, 0
.LBB178_91:
	ldw r1, sp+12
	stw r1+%lo(nml_nasg), r0
	ldw r1, sp+16
	stw r1+%lo(nml_nval), r0
	ldw r1, r22+%lo(nml_tlen)
	addi r15, r0, 1
	ldw r14, sp+20
	blt r1, r15, .LBB178_90
.LBB178_92:
	ldw r1, r14+%lo(nml_status)
	bne r1, r0, .LBB178_90
.LBB178_93:
	addi r16, r0, 44
	lui r17, %hi(nml_cval)
	lui r18, %hi(nml_val)
	addi r27, r0, 12
	lui r1, %hi(nml_err)
	addi r1, r1, %lo(nml_err)
	stw sp+48, r1
	lui r1, %hi(.L.str.152)
	addi r1, r1, %lo(.L.str.152)
	stw sp+44, r1
	addi r13, r0, 95
	lui r28, %hi(nml_err+95)
	add r20, r15, r0
	add fp, r0, r0
	add r11, r0, r0
.LBB178_94:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r11
	ldbu r3, r1+0
	beq r3, r16, .LBB178_97
.LBB178_95:
	bne r3, r25, .LBB178_104
.LBB178_96:
	addi r19, r11, 1
	add r26, r12, r0
	jal r0, .LBB178_230
.LBB178_97:
	beq r20, r0, .LBB178_103
.LBB178_98:
	beq fp, r0, .LBB178_103
.LBB178_99:
	ldw r1, sp+16
	ldw r3, r1+%lo(nml_nval)
	ldw r1, r17+%lo(nml_cval)
	blt r3, r1, .LBB178_102
.LBB178_100:
	seq r3, r1, r26
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 64
	and r3, r4, r3
	xor r1, r1, r3
	stw r17+%lo(nml_cval), r1
	ldw r3, r18+%lo(nml_val)
	mul r4, r1, r27
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_101:
	stw r18+%lo(nml_val), r1
.LBB178_102:
	ldw r1, r18+%lo(nml_val)
	ldw r5, sp+16
	ldw r3, r5+%lo(nml_nval)
	mul r4, r3, r27
	add r1, r1, r4
	stw r1+0, r11
	stw r1+4, r0
	stw r1+8, r15
	addi r1, r3, 1
	stw r5+%lo(nml_nval), r1
	ldw r1, fp+68
	addi r1, r1, 1
	stw fp+68, r1
.LBB178_103:
	addi r19, r11, 1
	add r20, r15, r0
	add r26, r12, r0
	jal r0, .LBB178_230
.LBB178_104:
	jal r31, isalpha
                                        # implicit-def: $r19
	add r5, r15, r0
	beq r1, r0, .LBB178_126
.LBB178_105:
	ldw r1, r22+%lo(nml_tlen)
	add r21, r11, r0
	bge r11, r1, .LBB178_112
.LBB178_106:
	add r21, r11, r0
	jal r0, .LBB178_108
.LBB178_107:
	addi r21, r21, 1
	ldw r1, r22+%lo(nml_tlen)
	bge r21, r1, .LBB178_112
.LBB178_108:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r21
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	bne r1, r0, .LBB178_107
.LBB178_109:
	addi r1, r14, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB178_107
.LBB178_110:
	beq r14, r13, .LBB178_107
.LBB178_111:
	addi r1, r0, 64
	beq r14, r1, .LBB178_107
.LBB178_112:
	ldw r1, r22+%lo(nml_tlen)
	bge r21, r1, .LBB178_117
.LBB178_113:
	ldw r3, r24+%lo(nml_text)
	ldw r14, sp+20
.LBB178_114:
	add r4, r3, r21
	ldbu r4, r4+0
	bne r4, r25, .LBB178_118
.LBB178_115:
	addi r21, r21, 1
	bne r1, r21, .LBB178_114
.LBB178_116:
	add r4, r1, r0
	jal r0, .LBB178_124
.LBB178_117:
	add r4, r21, r0
	ldw r14, sp+20
	jal r0, .LBB178_124
.LBB178_118:
	addi r5, r0, 40
	bne r4, r5, .LBB178_123
.LBB178_119:
                                        # implicit-def: $r19
	add r5, r15, r0
	bge r21, r1, .LBB178_126
.LBB178_120:
	add r5, r3, r21
	ldbu r6, r5+0
	addi r4, r21, 1
	addi r7, r0, 41
	beq r6, r7, .LBB178_236
.LBB178_121:
	add r21, r4, r0
	blt r4, r1, .LBB178_120
.LBB178_122:
                                        # implicit-def: $r19
	add r5, r15, r0
	jal r0, .LBB178_126
.LBB178_123:
	add r4, r21, r0
.LBB178_124:
                                        # implicit-def: $r19
	add r5, r15, r0
	bge r4, r1, .LBB178_126
.LBB178_125:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r4
	ldbu r1, r1+0
	addi r3, r0, 61
	sne r5, r1, r3
	addi r19, r4, 1
.LBB178_126:
	beq r5, r0, .LBB178_136
.LBB178_127:
	beq fp, r0, .LBB178_183
.LBB178_128:
	ldw r1, r22+%lo(nml_tlen)
	add r19, r11, r0
	bge r11, r1, .LBB178_131
.LBB178_129:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r19
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB178_131
.LBB178_130:
	addi r19, r19, 1
	ldw r1, r22+%lo(nml_tlen)
	blt r19, r1, .LBB178_129
.LBB178_131:
	ble r19, r11, .LBB178_150
.LBB178_132:
	ldw r1, r22+%lo(nml_tlen)
	bge r19, r1, .LBB178_150
.LBB178_133:
	ldw r1, r24+%lo(nml_text)
	add r3, r1, r19
	ldbu r3, r3+0
	addi r4, r0, 42
	bne r3, r4, .LBB178_150
.LBB178_134:
	add r3, r1, r11
	jal r31, atoi
	ble r1, r0, .LBB178_233
.LBB178_135:
	add r14, r1, r0
	addi r11, r19, 1
	jal r0, .LBB178_151
.LBB178_136:
	ldw r1, sp+12
	ldw r4, r1+%lo(nml_nasg)
	lui r1, %hi(nml_casg)
	ldw r3, r1+%lo(nml_casg)
	lui r14, %hi(nml_asg)
	blt r4, r3, .LBB178_139
.LBB178_137:
	seq r4, r3, r26
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 16
	and r4, r5, r4
	xor r4, r3, r4
	stw r1+%lo(nml_casg), r4
	ldw r3, r14+%lo(nml_asg)
	addi r1, r0, 76
	mul r4, r4, r1
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_138:
	stw r14+%lo(nml_asg), r1
.LBB178_139:
	ldw r1, r14+%lo(nml_asg)
	ldw r5, sp+12
	ldw r3, r5+%lo(nml_nasg)
	addi r4, r3, 1
	stw r5+%lo(nml_nasg), r4
	addi r4, r0, 76
	mul r3, r3, r4
	add fp, r1, r3
	ldw r1, r22+%lo(nml_tlen)
	bge r11, r1, .LBB178_149
.LBB178_140:
	add r23, r0, r0
.LBB178_141:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r11
	add r1, r1, r23
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	addi r3, r0, 1
	beq r1, r0, .LBB178_145
.LBB178_142:
	beq r3, r0, .LBB178_186
.LBB178_143:
	addi r1, r0, 30
	bgtu r23, r1, .LBB178_186
.LBB178_144:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r11
	add r1, r1, r23
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r23, 1
	add r4, fp, r23
	stb r4+0, r1
	ldw r1, r22+%lo(nml_tlen)
	add r21, r11, r3
	add r23, r3, r0
	blt r21, r1, .LBB178_141
	jal r0, .LBB178_187
.LBB178_145:
	addi r1, r14, -35
	addi r4, r0, 2
	bltu r1, r4, .LBB178_142
.LBB178_146:
	addi r1, r0, 64
	beq r14, r1, .LBB178_142
.LBB178_147:
	beq r14, r13, .LBB178_142
.LBB178_148:
	add r3, r0, r0
	jal r0, .LBB178_142
.LBB178_149:
	add r21, r11, r0
	add r23, r0, r0
	jal r0, .LBB178_188
.LBB178_150:
	add r14, r15, r0
.LBB178_151:
	add r20, r0, r0
	add r1, r0, r0
	add r19, r11, r0
	jal r0, .LBB178_156
.LBB178_152:
	add r1, r0, r0
.LBB178_153:
	add r4, r19, r0
.LBB178_154:
	addi r19, r4, 1
	add r3, r0, r0
.LBB178_155:
	bne r3, r0, .LBB178_179
.LBB178_156:
	ldw r3, r22+%lo(nml_tlen)
	bge r19, r3, .LBB178_179
.LBB178_157:
	ldw r6, r24+%lo(nml_text)
	add r4, r6, r19
	ldb r5, r4+0
	beq r1, r0, .LBB178_161
.LBB178_158:
	bne r1, r5, .LBB178_153
.LBB178_159:
	addi r4, r19, 1
	bge r4, r3, .LBB178_152
.LBB178_160:
	add r3, r6, r4
	ldb r3, r3+0
	bne r1, r3, .LBB178_152
	jal r0, .LBB178_154
.LBB178_161:
	andi r21, r5, 255
	addi r1, r21, -32
	addi r6, r0, 9
	bgtu r1, r6, .LBB178_171
.LBB178_162:
	slli r1, r1, 2
	lui r6, %hi(.LJTI178_1)
	addi r6, r6, %lo(.LJTI178_1)
	add r1, r6, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB178_163:
	addi r19, r19, 1
	add r3, r0, r0
	add r1, r5, r0
	ldw r26, sp+32
	jal r0, .LBB178_155
.LBB178_164:
	addi r1, r0, 2
	blt r19, r1, .LBB178_171
.LBB178_165:
	addi r23, r19, 1
	bge r23, r3, .LBB178_171
.LBB178_166:
	ldbu r3, r4+-1
	jal r31, toupper
	addi r1, r1, -70
	addi r3, r0, -2
	bltu r1, r3, .LBB178_171
.LBB178_167:
	ldw r1, r24+%lo(nml_text)
	addi r26, r19, -2
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	bne r1, r0, .LBB178_169
.LBB178_168:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r26
	ldbu r1, r1+0
	addi r3, r0, 46
	bne r1, r3, .LBB178_171
.LBB178_169:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r23
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB178_171
.LBB178_170:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r19
	addi r3, r0, 43
	stb r1+0, r3
	jal r0, .LBB178_176
.LBB178_171:
	bgt r20, r0, .LBB178_176
.LBB178_172:
	addi r3, r0, 1
	ldw r26, sp+32
	beq r21, r25, .LBB178_178
.LBB178_173:
	beq r21, r16, .LBB178_178
	jal r0, .LBB178_177
.LBB178_174:
	addi r20, r20, 1
	jal r0, .LBB178_176
.LBB178_175:
	addi r20, r20, -1
.LBB178_176:
	ldw r26, sp+32
.LBB178_177:
	addi r19, r19, 1
	add r3, r0, r0
.LBB178_178:
	add r1, r0, r0
	jal r0, .LBB178_155
.LBB178_179:
	ldw r1, sp+16
	ldw r3, r1+%lo(nml_nval)
	ldw r1, r17+%lo(nml_cval)
	blt r3, r1, .LBB178_182
.LBB178_180:
	seq r3, r1, r26
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 64
	and r3, r4, r3
	xor r1, r1, r3
	stw r17+%lo(nml_cval), r1
	ldw r3, r18+%lo(nml_val)
	mul r4, r1, r27
	jal r31, realloc
	beq r1, r0, .LBB178_241
.LBB178_181:
	stw r18+%lo(nml_val), r1
.LBB178_182:
	ldw r1, r18+%lo(nml_val)
	ldw r5, sp+16
	ldw r3, r5+%lo(nml_nval)
	mul r4, r3, r27
	add r1, r1, r4
	stw r1+0, r11
	sub r4, r19, r11
	stw r1+4, r4
	stw r1+8, r14
	addi r1, r3, 1
	stw r5+%lo(nml_nval), r1
	ldw r1, fp+68
	addi r1, r1, 1
	stw fp+68, r1
	add r20, r0, r0
	add r26, r0, r0
	jal r0, .LBB178_229
.LBB178_183:
	ldw r1, r14+%lo(nml_status)
	bne r1, r0, .LBB178_185
.LBB178_184:
	stw r14+%lo(nml_status), r12
	ldw r3, sp+48
	ldw r4, sp+44
	add r5, r13, r0
	jal r31, strncpy
	stb r28+%lo(nml_err+95), r0
.LBB178_185:
	add r19, r11, r0
	add fp, r0, r0
	add r26, r15, r0
	jal r0, .LBB178_230
.LBB178_186:
	add r21, r11, r23
	jal r0, .LBB178_188
.LBB178_187:
	add r23, r3, r0
.LBB178_188:
	add r1, fp, r23
	stb r1+0, r0
	jal r0, .LBB178_190
.LBB178_189:
	addi r21, r21, 1
.LBB178_190:
	ldw r1, r22+%lo(nml_tlen)
	bge r21, r1, .LBB178_195
.LBB178_191:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r21
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	bne r1, r0, .LBB178_189
.LBB178_192:
	addi r1, r14, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB178_189
.LBB178_193:
	beq r14, r13, .LBB178_189
.LBB178_194:
	addi r1, r0, 64
	beq r14, r1, .LBB178_189
.LBB178_195:
	ldw r1, r22+%lo(nml_tlen)
	bge r21, r1, .LBB178_200
.LBB178_196:
	ldw r3, r24+%lo(nml_text)
.LBB178_197:
	add r4, r3, r21
	ldbu r4, r4+0
	bne r4, r25, .LBB178_200
.LBB178_198:
	addi r21, r21, 1
	bne r1, r21, .LBB178_197
.LBB178_199:
	add r21, r1, r0
.LBB178_200:
	stw fp+32, r0
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r21
	ldbu r1, r1+0
	addi r3, r0, 40
	bne r1, r3, .LBB178_227
.LBB178_201:
	addi r21, r21, 1
	addi r14, fp, 36
	jal r0, .LBB178_204
.LBB178_202:
	ldw r1, r24+%lo(nml_text)
	add r1, r1, r21
	ldbu r1, r1+0
	seq r1, r1, r16
	ori  r26, r1, 10
	add r21, r21, r1
.LBB178_203:
	addi r1, r0, 11
	bne r26, r1, .LBB178_226
.LBB178_204:
	ldw r1, r24+%lo(nml_text)
.LBB178_205:
	add r3, r1, r21
	ldbu r4, r3+0
	bne r4, r25, .LBB178_207
.LBB178_206:
	addi r21, r21, 1
	jal r0, .LBB178_205
.LBB178_207:
	addi r23, r0, 58
	bne r4, r23, .LBB178_209
.LBB178_208:
	stw sp+52, r3
	lui r1, 524288
	jal r0, .LBB178_210
.LBB178_209:
	addi r4, sp, 52
	addi r5, r0, 10
	jal r31, strtol
	ldw r3, sp+52
	ldw r4, r24+%lo(nml_text)
	add r4, r4, r21
	beq r4, r3, .LBB178_221
.LBB178_210:
	ldw r3, fp+32
	addi r4, r0, 6
	bgt r3, r4, .LBB178_212
.LBB178_211:
	addi r4, r3, 1
	stw fp+32, r4
	slli r3, r3, 2
	add r3, r14, r3
	stw r3+0, r1
.LBB178_212:
	ldw r3, sp+52
	ldw r1, r24+%lo(nml_text)
	sub r21, r3, r1
.LBB178_213:
	add r3, r1, r21
	ldbu r3, r3+0
	bne r3, r25, .LBB178_215
.LBB178_214:
	addi r21, r21, 1
	jal r0, .LBB178_213
.LBB178_215:
	beq r3, r23, .LBB178_217
	jal r0, .LBB178_202
.LBB178_216:
	addi r3, r3, 1
	addi r4, sp, 92
	addi r5, r0, 10
	jal r31, strtol
	addi r26, r0, 1
	bne r1, r26, .LBB178_224
.LBB178_217:
	addi r21, r21, 1
	ldw r1, r22+%lo(nml_tlen)
	bge r21, r1, .LBB178_202
.LBB178_218:
	ldw r1, r24+%lo(nml_text)
	add r3, r1, r21
	ldbu r1, r3+0
	beq r1, r23, .LBB178_216
.LBB178_219:
	addi r3, r0, 41
	beq r1, r3, .LBB178_202
.LBB178_220:
	bne r1, r16, .LBB178_217
	jal r0, .LBB178_202
.LBB178_221:
	ldw r3, sp+20
	ldw r1, r3+%lo(nml_status)
	addi r26, r0, 1
	bne r1, r0, .LBB178_203
.LBB178_222:
	addi r1, r0, 2
	stw r3+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.150)
	addi r4, r4, %lo(.L.str.150)
.LBB178_223:
	addi r5, r0, 95
	jal r31, strncpy
	stb r28+%lo(nml_err+95), r0
	jal r0, .LBB178_203
.LBB178_224:
	ldw r1, sp+20
	ldw r1, r1+%lo(nml_status)
	bne r1, r0, .LBB178_203
.LBB178_225:
	addi r1, r0, 2
	ldw r3, sp+20
	stw r3+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.151)
	addi r4, r4, %lo(.L.str.151)
	jal r0, .LBB178_223
.LBB178_226:
	addi r1, r0, 10
	bne r26, r1, .LBB178_228
.LBB178_227:
	ldw r1, sp+16
	ldw r1, r1+%lo(nml_nval)
	stw fp+64, r1
	stw fp+68, r0
	stw fp+72, r0
	add r20, r15, r0
	add r26, r12, r0
	jal r0, .LBB178_229
.LBB178_228:
	add r19, r11, r0
.LBB178_229:
	ldw r14, sp+20
.LBB178_230:
	ori  r1, r26, 2
	ldw r26, sp+32
	bne r1, r12, .LBB178_90
.LBB178_231:
	ldw r1, r22+%lo(nml_tlen)
	bge r19, r1, .LBB178_90
.LBB178_232:
	ldw r1, r14+%lo(nml_status)
	add r11, r19, r0
	beq r1, r0, .LBB178_94
	jal r0, .LBB178_90
.LBB178_233:
	ldw r14, sp+20
	ldw r1, r14+%lo(nml_status)
	bne r1, r0, .LBB178_235
.LBB178_234:
	addi r1, r0, 2
	stw r14+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.153)
	addi r4, r4, %lo(.L.str.153)
	addi r5, r0, 95
	jal r31, strncpy
	stb r28+%lo(nml_err+95), r0
.LBB178_235:
	add r19, r11, r0
	add r26, r15, r0
	jal r0, .LBB178_230
.LBB178_236:
	bge r4, r1, .LBB178_124
.LBB178_237:
	add r3, r0, r0
.LBB178_238:
	add r4, r5, r3
	ldbu r4, r4+1
	bne r4, r25, .LBB178_240
.LBB178_239:
	addi r3, r3, 1
	add r4, r21, r3
	addi r4, r4, 1
	blt r4, r1, .LBB178_238
	jal r0, .LBB178_124
.LBB178_240:
	add r3, r21, r3
	addi r4, r3, 1
	jal r0, .LBB178_124
.LBB178_241:
	lui r3, %hi(.L.str.148)
	addi r3, r3, %lo(.L.str.148)
	jal r31, f77_die
.LBB178_242:
	lui r4, %hi(.L.str.147)
	addi r4, r4, %lo(.L.str.147)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end178:
	.size	f77_nml_begin, .Lfunc_end178-f77_nml_begin
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI178_0,@object
.LJTI178_0:
	.word	.LBB178_46
	.word	.LBB178_60
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_60
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_47
	.word	.LBB178_52
	.size	.LJTI178_0, 60
	.type	.LJTI178_1,@object
.LJTI178_1:
	.word	.LBB178_164
	.word	.LBB178_171
	.word	.LBB178_163
	.word	.LBB178_171
	.word	.LBB178_171
	.word	.LBB178_171
	.word	.LBB178_171
	.word	.LBB178_163
	.word	.LBB178_174
	.word	.LBB178_175
	.size	.LJTI178_1, 40
                                        # -- End function
	.text
	.globl	f77_nml_dim                     # -- Begin function f77_nml_dim
	.p2align	2
	.type	f77_nml_dim,@function
f77_nml_dim:                            # @f77_nml_dim
# %bb.0:
	lui r1, %hi(nml_ndim)
	ldw r5, r1+%lo(nml_ndim)
	addi r6, r0, 6
	bgt r5, r6, .LBB179_2
.LBB179_1:
	slli r6, r5, 2
	lui r7, %hi(nml_lo)
	addi r7, r7, %lo(nml_lo)
	add r7, r6, r7
	stw r7+0, r3
	lui r3, %hi(nml_ext)
	addi r3, r3, %lo(nml_ext)
	add r3, r6, r3
	stw r3+0, r4
	addi r3, r5, 1
	stw r1+%lo(nml_ndim), r3
.LBB179_2:
	jalr r0, r31, 0
.Lfunc_end179:
	.size	f77_nml_dim, .Lfunc_end179-f77_nml_dim
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_nml_item
	.type	.LCPI180_0,@object
.LCPI180_0:
	.word	0x00000000                      # float 0
	.size	.LCPI180_0, 4
	.text
	.globl	f77_nml_item
	.p2align	2
	.type	f77_nml_item,@function
f77_nml_item:                           # @f77_nml_item
# %bb.0:
	addi sp, sp, -1340
	stw sp+0, lr
	stw sp+4, fp
	stw sp+1336, r11
	stw sp+1332, r12
	stw sp+1328, r13
	stw sp+1324, r14
	stw sp+1320, r15
	stw sp+1316, r16
	stw sp+1312, r17
	stw sp+1308, r18
	stw sp+1304, r19
	stw sp+1300, r20
	stw sp+1296, r21
	stw sp+1292, r22
	stw sp+1288, r23
	stw sp+1284, r24
	stw sp+1280, r25
	stw sp+1276, r26
	stw sp+1272, r27
	stw sp+1268, r28
	add r18, r8, r0
	add r12, r7, r0
	add r25, r6, r0
	add r14, r5, r0
	add r16, r3, r0
	addi r1, r0, 31
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 31
	and r1, r3, r1
	xori r15, r1, 31
	addi r17, r0, 1
	addi r11, sp, 212
	blt r4, r17, .LBB180_3
.LBB180_1:
	add r13, r15, r0
.LBB180_2:
	ldbu r3, r16+0
	jal r31, toupper
	stb r11+0, r1
	addi r13, r13, -1
	addi r11, r11, 1
	addi r16, r16, 1
	bne r13, r0, .LBB180_2
.LBB180_3:
	addi r1, sp, 212
	add r1, r1, r15
	stb r1+0, r0
	addi r1, r0, 6
	stw sp+72, r1
	beq r14, r1, .LBB180_6
.LBB180_4:
	addi r1, r0, 2
	beq r14, r1, .LBB180_7
.LBB180_5:
	bne r14, r17, .LBB180_8
.LBB180_6:
	addi r1, r0, 0
	sgt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 4
	and r1, r3, r1
	xori r23, r1, 4
	jal r0, .LBB180_11
.LBB180_7:
	addi r23, r0, 4
	jal r0, .LBB180_11
.LBB180_8:
	addi r3, r14, -3
	bgeu r3, r1, .LBB180_10
.LBB180_9:
	addi r23, r0, 8
	jal r0, .LBB180_11
.LBB180_10:
	addi r1, r0, 5
	seq r1, r14, r1
	sub r1, r0, r1
	xori r3, r12, 16
	and r1, r3, r1
	xor r23, r12, r1
.LBB180_11:
	lui r1, %hi(nml_reading)
	ldw r1, r1+%lo(nml_reading)
	stw sp+64, r18
	beq r1, r0, .LBB180_14
.LBB180_12:
	stw sp+32, r17
	lui r26, %hi(nml_status)
	ldw r1, r26+%lo(nml_status)
	lui r3, %hi(nml_ndim)
	stw sp+36, r3
	beq r1, r0, .LBB180_61
.LBB180_13:
	ldw r1, sp+36
	jal r0, .LBB180_60
.LBB180_14:
	addi r16, sp, 108
	addi r4, sp, 212
	add r3, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	add r1, r16, r15
	addi r3, r0, 61
	stb r1+0, r3
	lui r11, %hi(nml_npend)
	ldw r1, r11+%lo(nml_npend)
	blt r1, r0, .LBB180_16
.LBB180_15:
	lui r3, %hi(nml_pend)
	ldw r3, r3+%lo(nml_pend)
	addi r4, r1, 1
	stw r11+%lo(nml_npend), r4
	add r1, r3, r1
	addi r5, r0, 44
	stb r1+0, r5
	jal r31, nml_put
	addi r1, r0, -1
	stw r11+%lo(nml_npend), r1
.LBB180_16:
	addi r4, r15, 1
	addi r3, sp, 108
	jal r31, nml_put
	addi r15, r0, 1
	blt r18, r15, .LBB180_59
.LBB180_17:
	addi r1, sp, 148
	addi r1, r1, 1
	stw sp+60, r1
	addi r24, r0, 5
	seq r3, r14, r24
	addi r1, r0, -2
	and r26, r14, r1
	slli r1, r12, 1
	addi r1, r1, 2
	stw sp+20, r1
	stw sp+44, r3
	sub r1, r0, r3
	andi r1, r1, 16
	addi r27, r1, 33
	addi r19, r0, 3
	addi r11, r0, 23
	addi r16, r0, 2
	lui r1, %hi(.LCPI180_0)
	ldw r17, r1+%lo(.LCPI180_0)
	addi r1, r0, 32
	stw sp+56, r1
	addi r22, r0, 15
	lui r1, %hi(.L.str.154)
	addi r1, r1, %lo(.L.str.154)
	stw sp+52, r1
	lui r1, %hi(.L.str.156)
	addi r1, r1, %lo(.L.str.156)
	stw sp+28, r1
	addi r1, r0, -1
	stw sp+24, r1
	lui r1, %hi(.L.str.18)
	addi r1, r1, %lo(.L.str.18)
	stw sp+68, r1
	addi r21, r0, 11
	add r13, r25, r0
	add r20, r0, r0
	stw sp+48, r24
	stw sp+40, r11
	stw sp+36, r17
	stw sp+32, r22
	jal r0, .LBB180_21
.LBB180_18:
	ldw r6, r1+4
	ldw r5, r1+0
	addi r28, sp, 148
	add r3, r28, r0
	add r4, r15, r0
	jal r31, nml_real
	add r3, r28, r0
	add r4, r11, r0
.LBB180_19:
	jal r31, nml_value
.LBB180_20:
	addi r20, r20, 1
	add r13, r13, r23
	beq r20, r18, .LBB180_59
.LBB180_21:
	mul r1, r20, r23
	add r1, r25, r1
	beq r14, r19, .LBB180_18
.LBB180_22:
	beq r14, r16, .LBB180_27
.LBB180_23:
	bne r14, r15, .LBB180_29
.LBB180_24:
	beq r12, r16, .LBB180_38
.LBB180_25:
	addi r3, r0, 1
	bne r12, r3, .LBB180_39
.LBB180_26:
	ldbu r28, r1+0
	jal r0, .LBB180_40
.LBB180_27:
	ldw r28, r1+0
	feq.s r1, r28, r17
	addi r3, sp, 148
	xori r1, r1, 1
	bne r1, r0, .LBB180_36
.LBB180_28:
	ldw r4, sp+56
	add r5, r22, r0
	jal r31, memset
	ldw r3, sp+60
	ldw r4, sp+52
	add r5, r19, r0
	jal r31, memcpy
	jal r0, .LBB180_37
.LBB180_29:
	addi r3, r0, 4
	bne r26, r3, .LBB180_32
.LBB180_30:
	bne r14, r24, .LBB180_41
.LBB180_31:
	ldw r7, r1+4
	ldw r6, r1+0
	jal r0, .LBB180_42
.LBB180_32:
	ldw r3, sp+72
	bne r14, r3, .LBB180_44
.LBB180_33:
	beq r12, r16, .LBB180_56
.LBB180_34:
	addi r3, r0, 1
	bne r12, r3, .LBB180_57
.LBB180_35:
	ldbu r1, r1+0
	jal r0, .LBB180_58
.LBB180_36:
	add r4, r22, r0
	add r5, r15, r0
	ldw r6, sp+28
	ldw r7, sp+24
	jal r31, f77_wr_begin_int
	add r3, r28, r0
	jal r31, f77_wr_r
	jal r31, f77_wr_end
.LBB180_37:
	stb sp+163, r0
	addi r3, sp, 148
	add r4, r22, r0
	jal r0, .LBB180_19
.LBB180_38:
	ldh r28, r1+0
	jal r0, .LBB180_40
.LBB180_39:
	ldw r28, r1+0
.LBB180_40:
	addi fp, sp, 148
	addi r5, r0, 1
	addi r7, r0, -1
	add r3, fp, r0
	add r4, r21, r0
	ldw r6, sp+68
	jal r31, f77_wr_begin_int
	add r3, r28, r0
	jal r31, f77_wr_i
	jal r31, f77_wr_end
	stb sp+159, r0
	add r3, fp, r0
	add r4, r21, r0
	jal r0, .LBB180_19
.LBB180_41:
	ldw r3, r1+0
	fcvt.d.s r6, r3
.LBB180_42:
	add r17, r27, r0
	add r11, r26, r0
	bne r14, r24, .LBB180_51
.LBB180_43:
	ldw r27, r1+12
	ldw r26, r1+8
	jal r0, .LBB180_52
.LBB180_44:
	ldw r3, sp+20
	jal r31, malloc
	beq r1, r0, .LBB180_142
.LBB180_45:
	add r28, r1, r0
	addi r1, r0, 39
	stb r28+0, r1
	add r3, r15, r0
	blt r12, r15, .LBB180_55
.LBB180_46:
	addi r3, r0, 1
	add r4, r13, r0
	add r5, r12, r0
	jal r0, .LBB180_49
.LBB180_47:
	addi r3, r3, 2
	add r6, r28, r6
	stb r6+0, r1
.LBB180_48:
	addi r5, r5, -1
	addi r4, r4, 1
	beq r5, r0, .LBB180_55
.LBB180_49:
	ldbu r7, r4+0
	addi r6, r3, 1
	add r8, r28, r3
	stb r8+0, r7
	ldbu r7, r4+0
	beq r7, r1, .LBB180_47
.LBB180_50:
	add r3, r6, r0
	jal r0, .LBB180_48
.LBB180_51:
	ldw r1, r1+4
	fcvt.d.s r26, r1
.LBB180_52:
	addi r1, r0, 40
	stb sp+244, r1
	addi r28, sp, 76
	add r3, r28, r0
	add r5, r6, r0
	add r6, r7, r0
	ldw r22, sp+44
	add r4, r22, r0
	jal r31, nml_real
	addi fp, sp, 244
	addi r18, r0, 1
	add r3, fp, r0
	add r4, r18, r0
	add r5, r28, r0
	jal r31, nml_trim_cat
	addi r24, r1, 1
	add r1, fp, r1
	addi r3, r0, 44
	stb r1+0, r3
	add r3, r28, r0
	add r5, r26, r0
	add r6, r27, r0
	add r4, r22, r0
	jal r31, nml_real
	add r3, fp, r0
	add r4, r24, r0
	add r5, r28, r0
	jal r31, nml_trim_cat
	addi r5, r1, 1
	add r1, fp, r1
	addi r3, r0, 41
	stb r1+0, r3
	add r27, r17, r0
	sub r28, r17, r5
	blt r28, r18, .LBB180_54
.LBB180_53:
	addi r18, sp, 244
	add r3, r18, r28
	add r4, r18, r0
	jal r31, memmove
	addi r4, r0, 32
	add r3, r18, r0
	add r5, r28, r0
	jal r31, memset
	add r5, r27, r0
.LBB180_54:
	ldw r18, sp+64
	add r26, r11, r0
	ldw r11, sp+40
	ldw r17, sp+36
	ldw r22, sp+32
	addi r3, sp, 244
	add r4, r5, r0
	jal r31, nml_value
	ldw r24, sp+48
	jal r0, .LBB180_20
.LBB180_55:
	addi r4, r3, 1
	add r3, r28, r3
	stb r3+0, r1
	add r3, r28, r0
	jal r31, nml_value
	add r3, r28, r0
	jal r31, free
	jal r0, .LBB180_20
.LBB180_56:
	ldh r1, r1+0
	jal r0, .LBB180_58
.LBB180_57:
	ldw r1, r1+0
.LBB180_58:
	addi r3, r0, 0
	seq r1, r1, r3
	lui r3, %hi(.L.str.19)
	addi r3, r3, %lo(.L.str.19)
	lui r4, %hi(.L.str.20)
	addi r4, r4, %lo(.L.str.20)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r3, r3, r1
	addi r4, r0, 1
	jal r0, .LBB180_19
.LBB180_59:
	lui r1, %hi(nml_ndim)
.LBB180_60:
	stw r1+%lo(nml_ndim), r0
	ldw r28, sp+1268
	ldw r27, sp+1272
	ldw r26, sp+1276
	ldw r25, sp+1280
	ldw r24, sp+1284
	ldw r23, sp+1288
	ldw r22, sp+1292
	ldw r21, sp+1296
	ldw r20, sp+1300
	ldw r19, sp+1304
	ldw r18, sp+1308
	ldw r17, sp+1312
	ldw r16, sp+1316
	ldw r15, sp+1320
	ldw r14, sp+1324
	ldw r13, sp+1328
	ldw r12, sp+1332
	ldw r11, sp+1336
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 1340
	jalr r0, r31, 0
.LBB180_61:
	lui r1, %hi(nml_nasg)
	stw sp+52, r1
	ldw r1, r1+%lo(nml_nasg)
	ldw r3, sp+32
	blt r1, r3, .LBB180_13
.LBB180_62:
	ldw r1, r26+%lo(nml_status)
	bne r1, r0, .LBB180_13
.LBB180_63:
	addi r1, r0, 36
	stw sp+60, r1
	lui r1, %hi(nml_asg)
	stw sp+48, r1
	addi r1, r0, 76
	stw sp+44, r1
	addi r1, r0, 13
	stw sp+40, r1
	lui r1, 524288
	stw sp+28, r1
	addi r15, r0, 2
	lui r1, %hi(nml_err)
	addi r1, r1, %lo(nml_err)
	stw sp+24, r1
	lui r1, %hi(.L.str.23)
	addi r1, r1, %lo(.L.str.23)
	stw sp+20, r1
	addi r1, r0, 95
	stw sp+16, r1
	lui r1, %hi(nml_err+95)
	stw sp+68, r1
	lui r1, %hi(nml_ext)
	addi r1, r1, %lo(nml_ext)
	stw sp+12, r1
	add r4, r0, r0
.LBB180_64:
	ldw r1, sp+48
	ldw r13, r1+%lo(nml_asg)
	ldw r1, sp+44
	stw sp+56, r4
	mul r1, r4, r1
	add r18, r13, r1
	addi r4, sp, 212
	add r3, r18, r0
	jal r31, strcmp
	ldw r11, sp+40
	beq r1, r0, .LBB180_68
.LBB180_65:
	addi r1, r0, 11
	ldw r4, sp+56
	beq r11, r1, .LBB180_13
.LBB180_66:
	addi r4, r4, 1
	ldw r1, sp+52
	ldw r1, r1+%lo(nml_nasg)
	bge r4, r1, .LBB180_13
.LBB180_67:
	ldw r1, r26+%lo(nml_status)
	ldw r3, sp+60
	addi r3, r3, 76
	stw sp+60, r3
	beq r1, r0, .LBB180_64
	jal r0, .LBB180_13
.LBB180_68:
	ldw r19, sp+32
	stw r18+72, r19
	ldw r1, r18+32
	blt r1, r19, .LBB180_81
.LBB180_69:
	ldw r3, sp+36
	ldw r3, r3+%lo(nml_ndim)
	bne r1, r3, .LBB180_82
.LBB180_70:
	ldw r1, r18+32
	blt r1, r19, .LBB180_85
.LBB180_71:
	ldw r1, sp+60
	add r11, r13, r1
	add r13, r0, r0
	add r16, r0, r0
	add r17, r19, r0
	add r28, r0, r0
	ldw r20, sp+28
	ldw r21, sp+24
	ldw r22, sp+20
	ldw r24, sp+16
	ldw r27, sp+12
	jal r0, .LBB180_74
.LBB180_72:
	mul r1, r1, r17
	add r28, r1, r28
	mul r17, r3, r17
	add r1, r19, r0
	beq r1, r0, .LBB180_86
.LBB180_73:
	addi r16, r16, 1
	ldw r1, r18+32
	addi r13, r13, 4
	bge r16, r1, .LBB180_86
.LBB180_74:
	add r1, r11, r13
	ldw r1, r1+0
	bne r1, r20, .LBB180_76
.LBB180_75:
	add r1, r0, r0
	bge r1, r0, .LBB180_77
	jal r0, .LBB180_78
.LBB180_76:
	lui r3, %hi(nml_lo)
	addi r3, r3, %lo(nml_lo)
	add r3, r13, r3
	ldw r3, r3+0
	sub r1, r1, r3
	blt r1, r0, .LBB180_78
.LBB180_77:
	add r3, r13, r27
	ldw r3, r3+0
	blt r1, r3, .LBB180_72
.LBB180_78:
	ldw r1, r26+%lo(nml_status)
	beq r1, r0, .LBB180_80
.LBB180_79:
	add r1, r0, r0
	bne r1, r0, .LBB180_73
	jal r0, .LBB180_86
.LBB180_80:
	stw r26+%lo(nml_status), r15
	add r3, r21, r0
	add r4, r22, r0
	add r5, r24, r0
	jal r31, strncpy
	ldw r1, sp+68
	stb r1+%lo(nml_err+95), r0
	add r1, r0, r0
	bne r1, r0, .LBB180_73
	jal r0, .LBB180_86
.LBB180_81:
	add r28, r0, r0
	jal r0, .LBB180_87
.LBB180_82:
	ldw r1, r26+%lo(nml_status)
	addi r11, r0, 11
	bne r1, r0, .LBB180_84
.LBB180_83:
	stw r26+%lo(nml_status), r15
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.22)
	addi r4, r4, %lo(.L.str.22)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+68
	stb r1+%lo(nml_err+95), r0
.LBB180_84:
	add r1, r0, r0
	add r28, r0, r0
	beq r1, r0, .LBB180_65
	jal r0, .LBB180_87
.LBB180_85:
	add r28, r0, r0
.LBB180_86:
	ldw r1, r26+%lo(nml_status)
	addi r3, r0, 0
	seq r1, r1, r3
	addi r3, r1, -1
	andi r11, r3, 11
	beq r1, r0, .LBB180_65
.LBB180_87:
	ldw r1, r18+68
	addi r27, r0, 1
	blt r1, r27, .LBB180_141
.LBB180_88:
	ldw r1, r26+%lo(nml_status)
	add r11, r0, r0
	bne r1, r0, .LBB180_65
.LBB180_89:
	ldw r24, r18+64
.LBB180_90:
	lui r16, %hi(nml_val)
	ldw r1, r16+%lo(nml_val)
	addi r3, r0, 12
	mul fp, r24, r3
	add r3, r1, fp
	ldw r1, r3+8
	blt r1, r27, .LBB180_139
.LBB180_91:
	ldw r5, sp+64
	bge r28, r5, .LBB180_137
.LBB180_92:
	xor r1, r28, r5
	sgt r4, r28, r5
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r5, r1
	sub r13, r1, r28
	mul r1, r23, r28
	add r11, r25, r1
	add r17, r0, r0
.LBB180_93:
	ldw r1, r3+4
	blt r1, r27, .LBB180_135
.LBB180_94:
	mul r4, r28, r23
	add r19, r25, r4
	lui r4, %hi(nml_text)
	ldw r4, r4+%lo(nml_text)
	ldw r3, r3+0
	add r4, r4, r3
	addi r20, r0, 7
	beq r14, r20, .LBB180_105
.LBB180_95:
	ldw r3, sp+72
	bne r14, r3, .LBB180_117
.LBB180_96:
	ldbu r3, r4+0
	addi r5, r0, 46
	seq r3, r3, r5
	ble r1, r3, .LBB180_99
.LBB180_97:
	add r20, r4, r3
	ldbu r3, r20+0
	jal r31, toupper
	addi r4, r0, 84
	add r3, r27, r0
	beq r1, r4, .LBB180_102
.LBB180_98:
	ldbu r3, r20+0
	jal r31, toupper
	addi r3, r0, 70
	beq r1, r3, .LBB180_101
.LBB180_99:
	ldw r1, r26+%lo(nml_status)
	add r3, r0, r0
	bne r1, r0, .LBB180_102
.LBB180_100:
	stw r26+%lo(nml_status), r15
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.157)
	addi r4, r4, %lo(.L.str.157)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+68
	stb r1+%lo(nml_err+95), r0
.LBB180_101:
	add r3, r0, r0
.LBB180_102:
	beq r12, r15, .LBB180_122
.LBB180_103:
	bne r12, r27, .LBB180_123
.LBB180_104:
	stb r19+0, r3
	jal r0, .LBB180_135
.LBB180_105:
	ldbu r3, r4+0
	addi r5, r0, 34
	beq r3, r5, .LBB180_107
.LBB180_106:
	addi r5, r0, 39
	bne r3, r5, .LBB180_124
.LBB180_107:
	add r5, r0, r0
	addi r6, r0, 1
	bne r1, r6, .LBB180_112
.LBB180_108:
	ble r12, r5, .LBB180_135
.LBB180_109:
	add r1, r11, r5
	sub r3, r12, r5
.LBB180_110:
	addi r4, r0, 32
	stb r1+0, r4
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB180_110
	jal r0, .LBB180_135
.LBB180_111:
	addi r6, r6, 1
	bge r6, r1, .LBB180_108
.LBB180_112:
	add r7, r4, r6
	ldbu r7, r7+0
	bne r7, r3, .LBB180_115
.LBB180_113:
	addi r6, r6, 1
	bge r6, r1, .LBB180_108
.LBB180_114:
	add r7, r4, r6
	ldbu r7, r7+0
	bne r7, r3, .LBB180_108
.LBB180_115:
	bge r5, r12, .LBB180_111
.LBB180_116:
	add r7, r4, r6
	ldbu r7, r7+0
	addi r8, r5, 1
	add r5, r19, r5
	stb r5+0, r7
	add r5, r8, r0
	jal r0, .LBB180_111
.LBB180_117:
	addi r3, r0, 1023
	slt r3, r1, r3
	sub r3, r0, r3
	xori r1, r1, 1023
	and r1, r1, r3
	xori r21, r1, 1023
	addi r22, sp, 244
	add r3, r22, r0
	add r5, r21, r0
	jal r31, memcpy
	add r1, r22, r21
	stb r1+0, r0
	lui r1, %hi(fio_flags_next)
	stw r1+%lo(fio_flags_next), r20
	addi r20, r0, 1
	add r3, r22, r0
	add r4, r21, r0
	add r5, r20, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, f77_rd_begin_int
	addi r1, r14, -1
	addi r3, r0, 3
	bgtu r1, r3, .LBB180_129
.LBB180_118:
	slli r1, r1, 2
	lui r3, %hi(.LJTI180_0)
	addi r3, r3, %lo(.LJTI180_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB180_119:
	stw sp+148, r0
	addi r3, sp, 148
	jal r31, f77_rd_i
	ldw r1, sp+148
	beq r12, r15, .LBB180_130
.LBB180_120:
	bne r12, r20, .LBB180_131
.LBB180_121:
	stb r19+0, r1
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_122:
	sth r19+0, r3
	jal r0, .LBB180_135
.LBB180_123:
	stw r19+0, r3
	jal r0, .LBB180_135
.LBB180_124:
	ldw r1, r26+%lo(nml_status)
	bne r1, r0, .LBB180_135
.LBB180_125:
	stw r26+%lo(nml_status), r15
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.158)
	addi r4, r4, %lo(.L.str.158)
	jal r0, .LBB180_134
.LBB180_126:
	add r3, r19, r0
	jal r31, f77_rd_d
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_127:
	add r3, r19, r0
	jal r31, f77_rd_c
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_128:
	add r3, r19, r0
	jal r31, f77_rd_r
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_129:
	add r3, r19, r0
	jal r31, f77_rd_z
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_130:
	sth r19+0, r1
	jal r31, f77_rd_end
	bne r1, r0, .LBB180_132
	jal r0, .LBB180_135
.LBB180_131:
	stw r19+0, r1
	jal r31, f77_rd_end
	beq r1, r0, .LBB180_135
.LBB180_132:
	ldw r1, r26+%lo(nml_status)
	bne r1, r0, .LBB180_135
.LBB180_133:
	stw r26+%lo(nml_status), r15
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.159)
	addi r4, r4, %lo(.L.str.159)
.LBB180_134:
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+68
	stb r1+%lo(nml_err+95), r0
.LBB180_135:
	addi r28, r28, 1
	addi r17, r17, 1
	ldw r1, r16+%lo(nml_val)
	add r3, r1, fp
	ldw r1, r3+8
	bge r17, r1, .LBB180_139
.LBB180_136:
	add r11, r11, r23
	bne r17, r13, .LBB180_93
.LBB180_137:
	ldw r1, r26+%lo(nml_status)
	bne r1, r0, .LBB180_139
.LBB180_138:
	stw r26+%lo(nml_status), r15
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.24)
	addi r4, r4, %lo(.L.str.24)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+68
	stb r1+%lo(nml_err+95), r0
.LBB180_139:
	addi r24, r24, 1
	ldw r1, r18+64
	ldw r3, r18+68
	add r1, r3, r1
	bge r24, r1, .LBB180_141
.LBB180_140:
	ldw r1, r26+%lo(nml_status)
	add r11, r0, r0
	beq r1, r0, .LBB180_90
	jal r0, .LBB180_65
.LBB180_141:
	add r11, r0, r0
	jal r0, .LBB180_65
.LBB180_142:
	lui r4, %hi(.L.str.21)
	addi r4, r4, %lo(.L.str.21)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end180:
	.size	f77_nml_item, .Lfunc_end180-f77_nml_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI180_0,@object
.LJTI180_0:
	.word	.LBB180_119
	.word	.LBB180_128
	.word	.LBB180_126
	.word	.LBB180_127
	.size	.LJTI180_0, 16
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function nml_put
	.type	nml_put,@function
nml_put:                                # @nml_put
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r11, r4, r0
	add r12, r3, r0
	lui r15, %hi(nml_len)
	ldw r13, r15+%lo(nml_len)
	addi r1, r0, 2
	lui r16, %hi(nml_line)
	blt r13, r1, .LBB181_5
.LBB181_1:
	add r1, r13, r11
	lui r3, %hi(nml_width)
	ldbu r3, r3+%lo(nml_width)
	sub r3, r0, r3
	andi r3, r3, 133
	ble r1, r3, .LBB181_5
.LBB181_2:
	lui r17, %hi(nml_status)
	ldw r1, r17+%lo(nml_status)
	bne r1, r0, .LBB181_4
.LBB181_3:
	ldw r14, r16+%lo(nml_line)
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	add r3, r14, r0
	add r4, r13, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r17+%lo(nml_status), r1
.LBB181_4:
	ldw r1, r16+%lo(nml_line)
	addi r3, r0, 32
	stb r1+0, r3
	addi r1, r0, 1
	stw r15+%lo(nml_len), r1
.LBB181_5:
	ldw r1, r15+%lo(nml_len)
	add r1, r1, r11
	lui r14, %hi(nml_linecap)
	ldw r3, r14+%lo(nml_linecap)
	ble r1, r3, .LBB181_8
.LBB181_6:
	addi r13, r1, 1024
	ldw r3, r16+%lo(nml_line)
	add r4, r13, r0
	jal r31, realloc
	stw r16+%lo(nml_line), r1
	beq r1, r0, .LBB181_9
.LBB181_7:
	stw r14+%lo(nml_linecap), r13
.LBB181_8:
	ldw r1, r16+%lo(nml_line)
	ldw r3, r15+%lo(nml_len)
	add r3, r1, r3
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r15+%lo(nml_len)
	add r1, r1, r11
	stw r15+%lo(nml_len), r1
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB181_9:
	lui r4, %hi(.L.str.147)
	addi r4, r4, %lo(.L.str.147)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end181:
	.size	nml_put, .Lfunc_end181-nml_put
                                        # -- End function
	.p2align	2                               # -- Begin function nml_value
	.type	nml_value,@function
nml_value:                              # @nml_value
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r4, r0
	add r12, r3, r0
	lui r14, %hi(nml_npend)
	ldw r1, r14+%lo(nml_npend)
	lui r15, %hi(nml_pend)
	blt r1, r0, .LBB182_2
.LBB182_1:
	ldw r3, r15+%lo(nml_pend)
	addi r4, r1, 1
	stw r14+%lo(nml_npend), r4
	add r1, r3, r1
	addi r5, r0, 44
	stb r1+0, r5
	jal r31, nml_put
	addi r1, r0, -1
	stw r14+%lo(nml_npend), r1
.LBB182_2:
	lui r16, %hi(nml_pendcap)
	ldw r1, r16+%lo(nml_pendcap)
	blt r11, r1, .LBB182_5
.LBB182_3:
	addi r13, r11, 1025
	ldw r3, r15+%lo(nml_pend)
	add r4, r13, r0
	jal r31, realloc
	stw r15+%lo(nml_pend), r1
	beq r1, r0, .LBB182_6
.LBB182_4:
	stw r16+%lo(nml_pendcap), r13
.LBB182_5:
	ldw r3, r15+%lo(nml_pend)
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r14+%lo(nml_npend), r11
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB182_6:
	lui r4, %hi(.L.str.147)
	addi r4, r4, %lo(.L.str.147)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end182:
	.size	nml_value, .Lfunc_end182-nml_value
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function nml_real
	.type	.LCPI183_0,@object
.LCPI183_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI183_0, 8
	.text
	.p2align	2
	.type	nml_real,@function
nml_real:                               # @nml_real
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r15, r6, r0
	add r14, r5, r0
	add r11, r3, r0
	addi r1, r0, 0
	seq r1, r4, r1
	sub r1, r0, r1
	andi r1, r1, 24
	xori r12, r1, 23
	lui r1, %hi(.LCPI183_0)
	addi r1, r1, %lo(.LCPI183_0)
	ldw r7, r1+4
	ldw r6, r1+0
	feq.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB183_4
.LBB183_1:
	addi r4, r0, 32
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memset
	addi r3, r11, 1
	lui r4, %hi(.L.str.154)
	addi r4, r4, %lo(.L.str.154)
	addi r5, r0, 3
	jal r31, memcpy
.LBB183_2:
	add r1, r11, r12
	stb r1+0, r0
.LBB183_3:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB183_4:
	beq r4, r0, .LBB183_9
.LBB183_5:
	lui r6, %hi(.L.str.155)
	addi r6, r6, %lo(.L.str.155)
	addi r5, r0, 1
	addi r7, r0, -1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, f77_wr_begin_int
	add r3, r14, r0
	add r4, r15, r0
	jal r31, f77_wr_d
	jal r31, f77_wr_end
	add r1, r11, r12
	stb r1+0, r0
	addi r1, r0, 69
	addi r3, r0, 68
	jal r0, .LBB183_7
.LBB183_6:
	addi r12, r12, -1
	addi r11, r11, 1
	beq r12, r0, .LBB183_3
.LBB183_7:
	ldbu r4, r11+0
	bne r4, r1, .LBB183_6
.LBB183_8:
	stb r11+0, r3
	jal r0, .LBB183_6
.LBB183_9:
	fcvt.s.d r13, r14
	lui r6, %hi(.L.str.156)
	addi r6, r6, %lo(.L.str.156)
	addi r5, r0, 1
	addi r7, r0, -1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, f77_wr_begin_int
	add r3, r13, r0
	jal r31, f77_wr_r
	jal r31, f77_wr_end
	jal r0, .LBB183_2
.Lfunc_end183:
	.size	nml_real, .Lfunc_end183-nml_real
                                        # -- End function
	.p2align	2                               # -- Begin function nml_trim_cat
	.type	nml_trim_cat,@function
nml_trim_cat:                           # @nml_trim_cat
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	add r3, r5, r0
	jal r31, strlen
	add r13, r1, r0
	addi r1, r0, 1
	addi r17, r0, 32
	add r16, r0, r0
	blt r13, r1, .LBB184_4
.LBB184_1:
	add r1, r14, r16
	ldbu r1, r1+0
	bne r1, r17, .LBB184_4
.LBB184_2:
	addi r16, r16, 1
	bne r13, r16, .LBB184_1
.LBB184_3:
	add r16, r13, r0
.LBB184_4:
	sub r1, r13, r16
	addi r3, r0, 3
	add r15, r14, r16
	blt r1, r3, .LBB184_6
.LBB184_5:
	lui r4, %hi(.L.str.154)
	addi r4, r4, %lo(.L.str.154)
	addi r5, r0, 3
	add r3, r15, r0
	jal r31, memcmp
	beq r1, r0, .LBB184_11
.LBB184_6:
	ble r13, r16, .LBB184_12
.LBB184_7:
	addi r1, r13, -1
	xor r3, r16, r1
	slt r4, r16, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r1, r1, r3
	addi r3, r14, -1
.LBB184_8:
	add r4, r3, r13
	ldbu r4, r4+0
	bne r4, r17, .LBB184_12
.LBB184_9:
	addi r13, r13, -1
	bgt r13, r16, .LBB184_8
.LBB184_10:
	add r13, r1, r0
	jal r0, .LBB184_12
.LBB184_11:
	addi r1, r16, 3
	bne r1, r13, .LBB184_13
.LBB184_12:
	add r3, r12, r11
	sub r12, r13, r16
	add r4, r15, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r12, r11
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB184_13:
	add r1, r14, r1
	ldbu r1, r1+0
	bne r1, r17, .LBB184_6
	jal r0, .LBB184_12
.Lfunc_end184:
	.size	nml_trim_cat, .Lfunc_end184-nml_trim_cat
                                        # -- End function
	.p2align	2                               # -- Begin function fio_die
	.type	fio_die,@function
fio_die:                                # @fio_die
# %bb.0:
	addi sp, sp, -44
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	add r11, r4, r0
	stw sp+40, r10
	stw sp+36, r9
	stw sp+32, r8
	stw sp+28, r7
	stw sp+24, r6
	stw sp+20, r5
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	addi r4, r0, 1
	seq r4, r3, r4
	sub r4, r0, r4
	andi r4, r4, 3
	xori r4, r4, 6
	and r1, r1, r4
	beq r1, r0, .LBB185_2
.LBB185_1:
	lui r1, %hi(fio_stat)
	stw r1+%lo(fio_stat), r3
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	addi r4, r0, 1
	jal r31, longjmp
.LBB185_2:
	addi r12, sp, 20
	stw sp+4, r12
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	lui r4, %hi(.L.str.51)
	addi r4, r4, %lo(.L.str.51)
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	add r4, r11, r0
	add r5, r12, r0
	jal r31, vfprintf
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end185:
	.size	fio_die, .Lfunc_end185-fio_die
                                        # -- End function
	.globl	f77_nml_end                     # -- Begin function f77_nml_end
	.p2align	2
	.type	f77_nml_end,@function
f77_nml_end:                            # @f77_nml_end
# %bb.0:
	addi sp, sp, -120
	stw sp+0, lr
	stw sp+116, r11
	stw sp+112, r12
	stw sp+108, r13
	stw sp+104, r14
	stw sp+100, r15
	lui r1, %hi(nml_reading)
	ldw r1, r1+%lo(nml_reading)
	lui r13, %hi(nml_status)
	beq r1, r0, .LBB186_5
.LBB186_1:
	ldw r1, r13+%lo(nml_status)
	beq r1, r0, .LBB186_13
.LBB186_2:
	ldw r1, r13+%lo(nml_status)
	addi r3, r0, 2
	bne r1, r3, .LBB186_12
.LBB186_3:
	lui r1, %hi(nml_flags)
	ldbu r1, r1+%lo(nml_flags)
	andi r1, r1, 6
	bne r1, r0, .LBB186_12
.LBB186_4:
	lui r1, %hi(nml_unit)
	ldw r5, r1+%lo(nml_unit)
	lui r3, %hi(.L.str.27)
	addi r3, r3, %lo(.L.str.27)
	lui r4, %hi(nml_grp)
	addi r4, r4, %lo(nml_grp)
	lui r6, %hi(nml_err)
	addi r6, r6, %lo(nml_err)
	jal r31, f77_die
.LBB186_5:
	lui r11, %hi(nml_npend)
	ldw r4, r11+%lo(nml_npend)
	blt r4, r0, .LBB186_7
.LBB186_6:
	lui r1, %hi(nml_pend)
	ldw r3, r1+%lo(nml_pend)
	jal r31, nml_put
	addi r1, r0, -1
	stw r11+%lo(nml_npend), r1
.LBB186_7:
	lui r14, %hi(nml_len)
	ldw r11, r14+%lo(nml_len)
	addi r1, r0, 2
	lui r15, %hi(nml_line)
	blt r11, r1, .LBB186_10
.LBB186_8:
	ldw r1, r13+%lo(nml_status)
	bne r1, r0, .LBB186_10
.LBB186_9:
	ldw r12, r15+%lo(nml_line)
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	add r3, r12, r0
	add r4, r11, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r13+%lo(nml_status), r1
.LBB186_10:
	ldw r1, r15+%lo(nml_line)
	addi r3, r0, 32
	stb r1+0, r3
	addi r1, r0, 1
	stw r14+%lo(nml_len), r1
	ldw r1, r13+%lo(nml_status)
	bne r1, r0, .LBB186_12
.LBB186_11:
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	lui r3, %hi(.L.str.25)
	addi r3, r3, %lo(.L.str.25)
	addi r4, r0, 5
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r13+%lo(nml_status), r1
.LBB186_12:
	ldw r1, r13+%lo(nml_status)
	ldw r15, sp+100
	ldw r14, sp+104
	ldw r13, sp+108
	ldw r12, sp+112
	ldw r11, sp+116
	ldw lr, sp+0
	addi sp, sp, 120
	jalr r0, r31, 0
.LBB186_13:
	lui r1, %hi(nml_nasg)
	ldw r1, r1+%lo(nml_nasg)
	addi r3, r0, 1
	blt r1, r3, .LBB186_2
.LBB186_14:
	lui r3, %hi(nml_asg)
	ldw r5, r3+%lo(nml_asg)
.LBB186_15:
	ldw r3, r5+72
	beq r3, r0, .LBB186_17
.LBB186_16:
	addi r5, r5, 76
	addi r1, r1, -1
	bne r1, r0, .LBB186_15
	jal r0, .LBB186_2
.LBB186_17:
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	addi r3, sp, 4
	jal r31, sprintf
	ldw r1, r13+%lo(nml_status)
	bne r1, r0, .LBB186_2
.LBB186_18:
	addi r1, r0, 2
	stw r13+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	addi r4, sp, 4
	addi r5, r0, 95
	jal r31, strncpy
	lui r1, %hi(nml_err+95)
	stb r1+%lo(nml_err+95), r0
	jal r0, .LBB186_2
.Lfunc_end186:
	.size	f77_nml_end, .Lfunc_end186-f77_nml_end
                                        # -- End function
	.globl	f77_ipow                        # -- Begin function f77_ipow
	.p2align	2
	.type	f77_ipow,@function
f77_ipow:                               # @f77_ipow
# %bb.0:
	addi r1, r0, 1
	blt r4, r0, .LBB187_4
.LBB187_1:
	beq r4, r0, .LBB187_9
.LBB187_2:
	addi r5, r0, 0
.LBB187_3:
	andi r6, r4, 1
	seq r6, r6, r5
	sub r6, r0, r6
	xori r7, r3, 1
	and r6, r7, r6
	xor r6, r3, r6
	mul r1, r6, r1
	srli r4, r4, 1
	seq r6, r4, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r3, r6
	mul r3, r6, r3
	bne r4, r0, .LBB187_3
	jal r0, .LBB187_9
.LBB187_4:
	beq r3, r1, .LBB187_7
.LBB187_5:
	addi r1, r0, -1
	bne r3, r1, .LBB187_8
.LBB187_6:
	andi r1, r4, 1
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB187_9
.LBB187_7:
	add r1, r3, r0
	jal r0, .LBB187_9
.LBB187_8:
	add r1, r0, r0
.LBB187_9:
	jalr r0, r31, 0
.Lfunc_end187:
	.size	f77_ipow, .Lfunc_end187-f77_ipow
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_dpow_i
	.type	.LCPI188_0,@object
.LCPI188_0:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI188_0, 8
	.type	.LCPI188_1,@object
.LCPI188_1:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI188_1, 8
	.type	.LCPI188_2,@object
.LCPI188_2:
	.quad	0x43abc16d674ec800              # double 1.0E+18
	.size	.LCPI188_2, 8
	.type	.LCPI188_3,@object
.LCPI188_3:
	.quad	0x7fefdcf158adbb99              # double 1.79E+308
	.size	.LCPI188_3, 8
	.text
	.globl	f77_dpow_i
	.p2align	2
	.type	f77_dpow_i,@function
f77_dpow_i:                             # @f77_dpow_i
# %bb.0:
	addi sp, sp, -64
	stw sp+0, lr
	stw sp+60, r11
	stw sp+56, r12
	stw sp+52, r13
	stw sp+48, r14
	stw sp+44, r15
	stw sp+40, r16
	stw sp+36, r17
	stw sp+32, r18
	stw sp+28, r19
	stw sp+24, r20
	stw sp+20, r21
	stw sp+16, r22
	stw sp+12, r23
	stw sp+8, r24
	stw sp+4, r25
	add r7, r4, r0
	add r6, r3, r0
	blt r5, r0, .LBB188_3
.LBB188_1:
	andi r3, r5, 1
	addi r1, r0, 0
	seq r3, r3, r1
	lui r4, %hi(.LCPI188_0)
	addi r4, r4, %lo(.LCPI188_0)
	ldw r8, r4+4
	ldw r4, r4+0
	xor r8, r8, r7
	sub r3, r0, r3
	and r8, r8, r3
	xor r9, r7, r8
	xor r4, r4, r6
	and r3, r4, r3
	xor r8, r6, r3
	srli r3, r5, 1
	beq r3, r0, .LBB188_16
.LBB188_2:
	fmul.d r6, r6, r6
	andi r4, r3, 1
	seq r4, r4, r1
	fmul.d r10, r6, r8
	xor r5, r9, r11
	sub r4, r0, r4
	and r5, r5, r4
	xor r9, r11, r5
	xor r5, r8, r10
	and r4, r5, r4
	xor r8, r10, r4
	srli r3, r3, 1
	bne r3, r0, .LBB188_2
	jal r0, .LBB188_16
.LBB188_3:
	sub r1, r0, r5
	lui r3, %hi(.LCPI188_0)
	addi r3, r3, %lo(.LCPI188_0)
	ldw r5, r3+4
	ldw r4, r3+0
	lui r3, %hi(.LCPI188_1)
	addi r3, r3, %lo(.LCPI188_1)
	ldw r9, r3+4
	ldw r8, r3+0
	lui r3, %hi(.LCPI188_3)
	addi r3, r3, %lo(.LCPI188_3)
	ldw r11, r3+4
	ldw r10, r3+0
	lui r3, %hi(.LCPI188_2)
	addi r3, r3, %lo(.LCPI188_2)
	ldw r15, r3+4
	ldw r14, r3+0
	add r16, r6, r0
	add r17, r7, r0
	add r3, r1, r0
	add r12, r4, r0
	add r13, r5, r0
	jal r0, .LBB188_5
.LBB188_4:
	fmul.d r16, r16, r16
.LBB188_5:
	andi lr, r3, 1
	fneg.d r18, r16
	beq lr, r0, .LBB188_10
.LBB188_6:
	flt.d lr, r12, r8
	fneg.d r22, r12
	xor r20, r23, r13
	sub lr, r0, lr
	and r20, r20, lr
	xor r21, r13, r20
	xor r22, r22, r12
	and lr, r22, lr
	xor r20, r12, lr
	flt.d lr, r16, r8
	xor r22, r19, r17
	sub lr, r0, lr
	and r22, r22, lr
	xor r23, r17, r22
	xor r24, r18, r16
	and lr, r24, lr
	xor r22, r16, lr
	fdiv.d r24, r10, r20
	fle.d lr, r22, r24
	bne lr, r0, .LBB188_9
.LBB188_7:
	fle.d lr, r20, r4
	bne lr, r0, .LBB188_9
.LBB188_8:
	fle.d lr, r20, r14
	xori lr, lr, 1
	fle.d r20, r22, r14
	xori r20, r20, 1
	or  lr, r20, lr
	bne lr, r0, .LBB188_13
.LBB188_9:
	fmul.d r12, r16, r12
.LBB188_10:
	srli r3, r3, 1
	beq r3, r0, .LBB188_15
.LBB188_11:
	flt.d lr, r16, r8
	xor r20, r19, r17
	sub lr, r0, lr
	and r20, r20, lr
	xor r21, r17, r20
	xor r18, r18, r16
	and lr, r18, lr
	xor r20, r16, lr
	fle.d lr, r20, r14
	bne lr, r0, .LBB188_4
.LBB188_12:
	fdiv.d r18, r10, r20
	fle.d lr, r20, r18
	xori lr, lr, 1
	beq lr, r0, .LBB188_4
.LBB188_13:
	fdiv.d r6, r4, r6
	andi r8, r1, 1
	addi r3, r0, 0
	seq r8, r8, r3
	xor r9, r5, r7
	sub r10, r0, r8
	and r8, r9, r10
	xor r9, r7, r8
	xor r4, r4, r6
	and r4, r4, r10
	xor r8, r6, r4
	srli r1, r1, 1
	beq r1, r0, .LBB188_16
.LBB188_14:
	fmul.d r6, r6, r6
	andi r4, r1, 1
	seq r4, r4, r3
	fmul.d r10, r6, r8
	xor r5, r9, r11
	sub r4, r0, r4
	and r5, r5, r4
	xor r9, r11, r5
	xor r5, r8, r10
	and r4, r5, r4
	xor r8, r10, r4
	srli r1, r1, 1
	bne r1, r0, .LBB188_14
	jal r0, .LBB188_16
.LBB188_15:
	fdiv.d r8, r4, r12
.LBB188_16:
	add r1, r8, r0
	add r2, r9, r0
	ldw r25, sp+4
	ldw r24, sp+8
	ldw r23, sp+12
	ldw r22, sp+16
	ldw r21, sp+20
	ldw r20, sp+24
	ldw r19, sp+28
	ldw r18, sp+32
	ldw r17, sp+36
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end188:
	.size	f77_dpow_i, .Lfunc_end188-f77_dpow_i
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_rpow_i
	.type	.LCPI189_0,@object
.LCPI189_0:
	.word	0x3f800000                      # float 1
	.size	.LCPI189_0, 4
	.type	.LCPI189_1,@object
.LCPI189_1:
	.word	0x00000000                      # float 0
	.size	.LCPI189_1, 4
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0
	.type	.LCPI189_2,@object
.LCPI189_2:
	.quad	0x43abc16d674ec800              # double 1.0E+18
	.size	.LCPI189_2, 8
	.type	.LCPI189_3,@object
.LCPI189_3:
	.quad	0x47eff933c78cdfad              # double 3.4E+38
	.size	.LCPI189_3, 8
	.type	.LCPI189_4,@object
.LCPI189_4:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI189_4, 8
	.text
	.globl	f77_rpow_i
	.p2align	2
	.type	f77_rpow_i,@function
f77_rpow_i:                             # @f77_rpow_i
# %bb.0:
	addi sp, sp, -52
	stw sp+0, lr
	stw sp+48, r11
	stw sp+44, r12
	stw sp+40, r13
	stw sp+36, r14
	stw sp+32, r15
	stw sp+28, r16
	stw sp+24, r17
	stw sp+20, r18
	stw sp+16, r19
	stw sp+12, r20
	stw sp+8, r21
	stw sp+4, r22
	blt r4, r0, .LBB189_3
.LBB189_1:
	andi r1, r4, 1
	addi r5, r0, 0
	seq r1, r1, r5
	lui r6, 260096
	xor r6, r3, r6
	sub r1, r0, r1
	and r1, r6, r1
	xor r1, r3, r1
	srli r4, r4, 1
	beq r4, r0, .LBB189_17
.LBB189_2:
	fmul.s r3, r3, r3
	andi r6, r4, 1
	seq r6, r6, r5
	fmul.s r7, r3, r1
	xor r1, r1, r7
	sub r6, r0, r6
	and r1, r1, r6
	xor r1, r7, r1
	srli r4, r4, 1
	bne r4, r0, .LBB189_2
	jal r0, .LBB189_17
.LBB189_3:
	sub r4, r0, r4
	lui r1, %hi(.LCPI189_0)
	ldw r5, r1+%lo(.LCPI189_0)
	lui r6, %hi(.LCPI189_1)
	ldw r6, r6+%lo(.LCPI189_1)
	lui r7, %hi(.LCPI189_3)
	addi r7, r7, %lo(.LCPI189_3)
	ldw r9, r7+4
	ldw r8, r7+0
	lui r7, %hi(.LCPI189_2)
	addi r7, r7, %lo(.LCPI189_2)
	ldw r11, r7+4
	ldw r10, r7+0
	add r7, r3, r0
	add lr, r4, r0
	jal r0, .LBB189_5
.LBB189_4:
	fmul.s r7, r7, r7
.LBB189_5:
	andi r15, lr, 1
	fcvt.d.s r12, r7
	flt.s r14, r7, r6
	beq r15, r0, .LBB189_10
.LBB189_6:
	fcvt.d.s r18, r5
	flt.s r15, r5, r6
	fneg.d r20, r18
	xor r16, r21, r19
	sub r15, r0, r15
	and r16, r16, r15
	xor r17, r19, r16
	xor r20, r20, r18
	and r15, r20, r15
	xor r16, r18, r15
	fneg.d r20, r12
	xor r15, r21, r13
	sub r22, r0, r14
	and r15, r15, r22
	xor r19, r13, r15
	xor r15, r20, r12
	and r15, r15, r22
	xor r18, r12, r15
	fdiv.d r20, r8, r16
	fle.d r15, r18, r20
	bne r15, r0, .LBB189_9
.LBB189_7:
	lui r15, %hi(.LCPI189_4)
	addi r15, r15, %lo(.LCPI189_4)
	ldw r21, r15+4
	ldw r20, r15+0
	fle.d r15, r16, r20
	bne r15, r0, .LBB189_9
.LBB189_8:
	fle.d r15, r16, r10
	xori r15, r15, 1
	fle.d r16, r18, r10
	xori r16, r16, 1
	or  r15, r16, r15
	bne r15, r0, .LBB189_13
.LBB189_9:
	fmul.s r5, r7, r5
.LBB189_10:
	srli lr, lr, 1
	beq lr, r0, .LBB189_16
.LBB189_11:
	fneg.d r16, r12
	xor r15, r17, r13
	sub r18, r0, r14
	and r14, r15, r18
	xor r15, r13, r14
	xor r16, r16, r12
	and r16, r16, r18
	xor r14, r12, r16
	fle.d r12, r14, r10
	bne r12, r0, .LBB189_4
.LBB189_12:
	fdiv.d r12, r8, r14
	fle.d r12, r14, r12
	xori r12, r12, 1
	beq r12, r0, .LBB189_4
.LBB189_13:
	ldw r1, r1+%lo(.LCPI189_0)
	fdiv.s r3, r1, r3
	andi r1, r4, 1
	addi r5, r0, 0
	seq r1, r1, r5
	lui r6, 260096
	xor r6, r3, r6
	sub r1, r0, r1
	and r1, r6, r1
	xor r1, r3, r1
.LBB189_14:
	srli r4, r4, 1
	beq r4, r0, .LBB189_17
.LBB189_15:
	fmul.s r3, r3, r3
	andi r6, r4, 1
	seq r6, r6, r5
	fmul.s r7, r3, r1
	xor r1, r1, r7
	sub r6, r0, r6
	and r1, r1, r6
	xor r1, r7, r1
	jal r0, .LBB189_14
.LBB189_16:
	ldw r1, r1+%lo(.LCPI189_0)
	fdiv.s r1, r1, r5
.LBB189_17:
	ldw r22, sp+4
	ldw r21, sp+8
	ldw r20, sp+12
	ldw r19, sp+16
	ldw r18, sp+20
	ldw r17, sp+24
	ldw r16, sp+28
	ldw r15, sp+32
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jalr r0, r31, 0
.Lfunc_end189:
	.size	f77_rpow_i, .Lfunc_end189-f77_rpow_i
                                        # -- End function
	.globl	f77_open_f90                    # -- Begin function f77_open_f90
	.p2align	2
	.type	f77_open_f90,@function
f77_open_f90:                           # @f77_open_f90
# %bb.0:
	lui r1, %hi(fio_o_pos)
	stw r1+%lo(fio_o_pos), r3
	lui r1, %hi(fio_o_poslen)
	stw r1+%lo(fio_o_poslen), r4
	lui r1, %hi(fio_o_act)
	stw r1+%lo(fio_o_act), r5
	lui r1, %hi(fio_o_actlen)
	stw r1+%lo(fio_o_actlen), r6
	lui r1, %hi(fio_o_pad)
	stw r1+%lo(fio_o_pad), r7
	lui r1, %hi(fio_o_padlen)
	stw r1+%lo(fio_o_padlen), r8
	lui r1, %hi(fio_o_delim)
	stw r1+%lo(fio_o_delim), r9
	lui r1, %hi(fio_o_delimlen)
	stw r1+%lo(fio_o_delimlen), r10
	jalr r0, r31, 0
.Lfunc_end190:
	.size	f77_open_f90, .Lfunc_end190-f77_open_f90
                                        # -- End function
	.globl	f77_open                        # -- Begin function f77_open
	.p2align	2
	.type	f77_open,@function
f77_open:                               # @f77_open
# %bb.0:
	addi sp, sp, -76
	stw sp+0, lr
	stw sp+72, r11
	stw sp+68, r12
	stw sp+64, r13
	stw sp+60, r14
	stw sp+56, r15
	stw sp+52, r16
	stw sp+48, r17
	stw sp+44, r18
	stw sp+40, r19
	stw sp+36, r20
	stw sp+32, r21
	stw sp+28, r22
	stw sp+24, r23
	stw sp+20, r24
	stw sp+16, r25
	stw sp+12, r26
	stw sp+8, r27
	stw sp+4, r28
	lui r20, %hi(fio_flags)
	lui r21, %hi(fio_stat)
	lui r19, %hi(fio_in_guard)
	lui r1, %hi(fio_uend_init)
	ldbu lr, r1+%lo(fio_uend_init)
	bne lr, r0, .LBB191_4
.LBB191_1:
	add r13, r0, r0
	lui lr, %hi(fio_uend)
	addi lr, lr, %lo(fio_uend)
	addi r11, r0, -1
	lui r12, 1
	addi r12, r12, -96
.LBB191_2:
	add r14, r13, lr
	stw r14+0, r11
	addi r14, r13, 4
	add r13, r14, r0
	bne r14, r12, .LBB191_2
.LBB191_3:
	addi lr, r0, 1
	stb r1+%lo(fio_uend_init), lr
.LBB191_4:
	ldw r25, sp+88
	ldw r26, sp+84
	ldw r27, sp+80
	ldw r28, sp+76
	ldw r22, r20+%lo(fio_flags)
	ldw r23, r21+%lo(fio_stat)
	ldbu r24, r19+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw lr, r1+%lo(fio_flags_next)
	stw r20+%lo(fio_flags), lr
	stw r1+%lo(fio_flags_next), r0
	stw r21+%lo(fio_stat), r0
	stb r19+%lo(fio_in_guard), r0
	beq lr, r0, .LBB191_8
.LBB191_5:
	add r18, r3, r0
	add r17, r4, r0
	add r16, r5, r0
	add r15, r6, r0
	add r14, r7, r0
	add r13, r8, r0
	add r12, r9, r0
	add r11, r10, r0
	addi r1, r0, 1
	stb r19+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB191_7
.LBB191_6:
	addi sp, sp, -16
	add r1, sp, r0
	stw r1+0, r28
	stw r1+4, r27
	stw r1+8, r26
	stw r1+12, r25
	add r3, r18, r0
	add r4, r17, r0
	add r5, r16, r0
	add r6, r15, r0
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	add r10, r11, r0
	jal r31, fio_xopen
	addi sp, sp, 16
.LBB191_7:
	stb r19+%lo(fio_in_guard), r0
	jal r0, .LBB191_9
.LBB191_8:
	addi sp, sp, -16
	add r1, sp, r0
	stw r1+0, r28
	stw r1+4, r27
	stw r1+8, r26
	stw r1+12, r25
	jal r31, fio_xopen
	addi sp, sp, 16
.LBB191_9:
	ldw r1, r21+%lo(fio_stat)
	stw r20+%lo(fio_flags), r22
	stw r21+%lo(fio_stat), r23
	andi r3, r24, 1
	stb r19+%lo(fio_in_guard), r3
	ldw r28, sp+4
	ldw r27, sp+8
	ldw r26, sp+12
	ldw r25, sp+16
	ldw r24, sp+20
	ldw r23, sp+24
	ldw r22, sp+28
	ldw r21, sp+32
	ldw r20, sp+36
	ldw r19, sp+40
	ldw r18, sp+44
	ldw r17, sp+48
	ldw r16, sp+52
	ldw r15, sp+56
	ldw r14, sp+60
	ldw r13, sp+64
	ldw r12, sp+68
	ldw r11, sp+72
	ldw lr, sp+0
	addi sp, sp, 76
	jalr r0, r31, 0
.Lfunc_end191:
	.size	f77_open, .Lfunc_end191-f77_open
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xopen
	.type	fio_xopen,@function
fio_xopen:                              # @fio_xopen
# %bb.0:
	addi sp, sp, -1120
	stw sp+0, lr
	stw sp+4, fp
	stw sp+1116, r11
	stw sp+1112, r12
	stw sp+1108, r13
	stw sp+1104, r14
	stw sp+1100, r15
	stw sp+1096, r16
	stw sp+1092, r17
	stw sp+1088, r18
	stw sp+1084, r19
	stw sp+1080, r20
	stw sp+1076, r21
	stw sp+1072, r22
	stw sp+1068, r23
	stw sp+1064, r24
	stw sp+1060, r25
	stw sp+1056, r26
	stw sp+1052, r27
	stw sp+1048, r28
	add r15, r5, r0
	add r14, r4, r0
	add r13, r3, r0
	lui r1, %hi(fio_o_pos)
	ldw fp, r1+%lo(fio_o_pos)
	lui r3, %hi(fio_o_act)
	ldw r17, r3+%lo(fio_o_act)
	lui r4, %hi(fio_o_pad)
	ldw r25, r4+%lo(fio_o_pad)
	lui r5, %hi(fio_o_delim)
	ldw r23, r5+%lo(fio_o_delim)
	stw r5+%lo(fio_o_delim), r0
	stw r4+%lo(fio_o_pad), r0
	stw r3+%lo(fio_o_act), r0
	stw r1+%lo(fio_o_pos), r0
	addi r1, r13, -1000
	addi r3, r0, -999
	bgeu r1, r3, .LBB192_1
	jal r0, .LBB192_317
.LBB192_1:
	addi r1, r13, -5
	addi r4, r0, 1
	bgtu r1, r4, .LBB192_2
	jal r0, .LBB192_317
.LBB192_2:
	add r11, r7, r0
	add r12, r6, r0
	ldw r1, sp+1120
	beq r8, r0, .LBB192_10
.LBB192_3:
	addi r5, r0, 1
	add r3, r4, r0
	add r18, r0, r0
	blt r9, r5, .LBB192_17
.LBB192_4:
	addi r3, r0, 6
	lui r6, %hi(.L.str.33)
	addi r6, r6, %lo(.L.str.33)
	addi r7, r0, 26
	add lr, r0, r0
.LBB192_5:
	beq lr, r3, .LBB192_11
.LBB192_6:
	add r16, lr, r6
	ldb r16, r16+0
	add r18, r8, lr
	ldb r18, r18+0
	addi r19, r18, -97
	andi r19, r19, 255
	sltu r19, r19, r7
	addi r20, r18, -32
	xor r20, r20, r18
	sub r19, r0, r19
	and r19, r20, r19
	xor r18, r18, r19
	bne r18, r16, .LBB192_9
.LBB192_7:
	addi lr, lr, 1
	bne r9, lr, .LBB192_5
.LBB192_8:
	add r6, r9, r0
	beq r6, r3, .LBB192_12
.LBB192_9:
	add r3, r0, r0
	add r18, r0, r0
	jal r0, .LBB192_17
.LBB192_10:
	add r3, r4, r0
	add r18, r0, r0
	jal r0, .LBB192_17
.LBB192_11:
	add r6, r3, r0
	bne r6, r3, .LBB192_9
.LBB192_12:
	addi r6, r0, 7
	add r3, r5, r0
	add r18, r5, r0
	blt r9, r6, .LBB192_17
.LBB192_13:
	addi lr, r9, -7
	addi r5, r8, 6
	addi r6, r0, 32
	addi r7, r0, 1
.LBB192_14:
	ldbu r16, r5+0
	seq r3, r16, r6
	addi r18, lr, -1
	sltu lr, r18, lr
	bne lr, r7, .LBB192_16
.LBB192_15:
	addi r5, r5, 1
	add lr, r18, r0
	add r18, r3, r0
	beq r16, r6, .LBB192_14
	jal r0, .LBB192_17
.LBB192_16:
	add r18, r3, r0
.LBB192_17:
	addi r20, r0, 0
	seq r5, r10, r20
	slt r4, r1, r4
	or  r4, r5, r4
	add r19, r18, r0
	beq r4, r0, .LBB192_19
.LBB192_18:
	bne r3, r0, .LBB192_42
	jal r0, .LBB192_30
.LBB192_19:
	addi r5, r0, 11
	lui r6, %hi(.L.str.38)
	addi r6, r6, %lo(.L.str.38)
	addi r7, r0, 26
	add lr, r0, r0
.LBB192_20:
	beq lr, r5, .LBB192_24
.LBB192_21:
	add r16, lr, r6
	ldb r16, r16+0
	add r19, r10, lr
	ldb r19, r19+0
	addi r21, r19, -97
	andi r21, r21, 255
	sltu r21, r21, r7
	addi r22, r19, -32
	xor r22, r22, r19
	sub r21, r0, r21
	and r21, r22, r21
	xor r19, r19, r21
	bne r19, r16, .LBB192_29
.LBB192_22:
	addi lr, lr, 1
	bne r1, lr, .LBB192_20
.LBB192_23:
	add r6, r1, r0
	beq r6, r5, .LBB192_25
	jal r0, .LBB192_29
.LBB192_24:
	add r6, r5, r0
	bne r6, r5, .LBB192_29
.LBB192_25:
	addi r19, r0, 1
	addi r5, r0, 12
	blt r1, r5, .LBB192_18
.LBB192_26:
	addi r5, r10, 11
	addi r6, r1, -11
	addi r7, r0, 32
.LBB192_27:
	ldbu lr, r5+0
	bne lr, r7, .LBB192_29
.LBB192_28:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB192_27
	jal r0, .LBB192_18
.LBB192_29:
	add r19, r0, r0
	bne r3, r0, .LBB192_42
.LBB192_30:
	addi r5, r0, 1
	blt r9, r5, .LBB192_296
.LBB192_31:
	addi r5, r0, 10
	lui r6, %hi(.L.str.34)
	addi r6, r6, %lo(.L.str.34)
	addi r7, r0, 26
	add lr, r0, r0
.LBB192_32:
	beq lr, r5, .LBB192_36
.LBB192_33:
	add r16, lr, r6
	ldb r16, r16+0
	add r21, r8, lr
	ldb r21, r21+0
	addi r22, r21, -97
	andi r22, r22, 255
	sltu r22, r22, r7
	addi r24, r21, -32
	xor r24, r24, r21
	sub r22, r0, r22
	and r22, r24, r22
	xor r21, r21, r22
	bne r21, r16, .LBB192_296
.LBB192_34:
	addi lr, lr, 1
	bne r9, lr, .LBB192_32
.LBB192_35:
	add r6, r9, r0
	jal r0, .LBB192_37
.LBB192_36:
	add r6, r5, r0
.LBB192_37:
	bne r6, r5, .LBB192_296
.LBB192_38:
	addi r5, r0, 11
	blt r9, r5, .LBB192_42
.LBB192_39:
	addi r5, r8, 10
	addi r6, r9, -10
	addi r7, r0, 32
.LBB192_40:
	ldbu lr, r5+0
	bne lr, r7, .LBB192_296
.LBB192_41:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB192_40
.LBB192_42:
	or  r4, r4, r19
	bne r4, r0, .LBB192_54
.LBB192_43:
	addi r4, r0, 9
	lui r5, %hi(.L.str.39)
	addi r5, r5, %lo(.L.str.39)
	addi r6, r0, 26
	add r7, r0, r0
.LBB192_44:
	beq r7, r4, .LBB192_48
.LBB192_45:
	add lr, r7, r5
	ldb lr, lr+0
	add r16, r10, r7
	ldb r16, r16+0
	addi r21, r16, -97
	andi r21, r21, 255
	sltu r21, r21, r6
	addi r22, r16, -32
	xor r22, r22, r16
	sub r21, r0, r21
	and r21, r22, r21
	xor r16, r16, r21
	bne r16, lr, .LBB192_296
.LBB192_46:
	addi r7, r7, 1
	bne r1, r7, .LBB192_44
.LBB192_47:
	add r5, r1, r0
	jal r0, .LBB192_49
.LBB192_48:
	add r5, r4, r0
.LBB192_49:
	bne r5, r4, .LBB192_296
.LBB192_50:
	addi r4, r0, 10
	blt r1, r4, .LBB192_54
.LBB192_51:
	addi r4, r10, 9
	addi r5, r1, -9
	addi r6, r0, 32
.LBB192_52:
	ldbu r7, r4+0
	bne r7, r6, .LBB192_296
.LBB192_53:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB192_52
.LBB192_54:
	ldw r26, sp+1132
	sne r1, r12, r20
	sgt r3, r11, r20
	and r28, r1, r3
	addi r21, r0, 1
	bne r28, r21, .LBB192_60
.LBB192_55:
	addi r1, r0, 7
	lui r3, %hi(.L.str.164)
	addi r3, r3, %lo(.L.str.164)
	addi r4, r0, 26
	add r5, r0, r0
.LBB192_56:
	beq r5, r1, .LBB192_82
.LBB192_57:
	add r6, r5, r3
	ldb r6, r6+0
	add r7, r12, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r4
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_60
.LBB192_58:
	addi r5, r5, 1
	bne r11, r5, .LBB192_56
.LBB192_59:
	add r3, r11, r0
	beq r3, r1, .LBB192_83
.LBB192_60:
	add r22, r0, r0
.LBB192_61:
	sgt r1, r26, r20
	xori r3, r18, 1
	or  r1, r1, r3
	beq r1, r0, .LBB192_318
.LBB192_62:
	beq r14, r0, .LBB192_68
.LBB192_63:
	addi r1, r0, 1
	blt r15, r1, .LBB192_68
.LBB192_64:
	addi r3, r0, 32
.LBB192_65:
	add r4, r15, r0
	add r5, r14, r15
	ldbu r5, r5+-1
	bne r5, r3, .LBB192_69
.LBB192_66:
	addi r15, r4, -1
	bgt r4, r1, .LBB192_65
.LBB192_67:
	add r15, r0, r0
	jal r0, .LBB192_70
.LBB192_68:
	lui r5, %hi(.L.str.57)
	addi r5, r5, %lo(.L.str.57)
	addi r3, sp, 24
	addi r4, r0, 1024
	add r6, r13, r0
	jal r31, snprintf
	jal r0, .LBB192_72
.LBB192_69:
	add r15, r4, r0
.LBB192_70:
	addi r1, r0, 1024
	bge r15, r1, .LBB192_320
.LBB192_71:
	addi r16, sp, 24
	add r3, r16, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	add r1, r16, r15
	stb r1+0, r0
.LBB192_72:
	ldw r1, sp+1128
	ldw r3, sp+1124
	beq r3, r0, .LBB192_80
.LBB192_73:
	addi r4, r0, 1
	add r24, r0, r0
	blt r1, r4, .LBB192_81
.LBB192_74:
	addi r5, r0, 4
	lui r6, %hi(.L.str.40)
	addi r6, r6, %lo(.L.str.40)
	addi r7, r0, 26
	add r8, r0, r0
.LBB192_75:
	beq r8, r5, .LBB192_87
.LBB192_76:
	add r9, r8, r6
	ldb r9, r9+0
	add r10, r3, r8
	ldb r10, r10+0
	addi lr, r10, -97
	andi lr, lr, 255
	sltu lr, lr, r7
	addi r16, r10, -32
	xor r16, r16, r10
	sub lr, r0, lr
	and lr, r16, lr
	xor r10, r10, lr
	bne r10, r9, .LBB192_79
.LBB192_77:
	addi r8, r8, 1
	bne r1, r8, .LBB192_75
.LBB192_78:
	add r6, r1, r0
	beq r6, r5, .LBB192_88
.LBB192_79:
	add r21, r0, r0
	jal r0, .LBB192_92
.LBB192_80:
	add r24, r0, r0
.LBB192_81:
	beq r21, r0, .LBB192_93
	jal r0, .LBB192_105
.LBB192_82:
	add r3, r1, r0
	bne r3, r1, .LBB192_60
.LBB192_83:
	addi r1, r0, 8
	blt r11, r1, .LBB192_239
.LBB192_84:
	addi r5, r11, -8
	addi r1, r12, 7
	addi r3, r0, 32
	addi r4, r0, 1
.LBB192_85:
	ldbu r6, r1+0
	seq r22, r6, r3
	addi r7, r5, -1
	sltu r5, r7, r5
	bne r5, r4, .LBB192_61
.LBB192_86:
	addi r1, r1, 1
	add r5, r7, r0
	beq r6, r3, .LBB192_85
	jal r0, .LBB192_61
.LBB192_87:
	add r6, r5, r0
	bne r6, r5, .LBB192_79
.LBB192_88:
	addi r5, r0, 5
	add r21, r4, r0
	blt r1, r5, .LBB192_92
.LBB192_89:
	addi r7, r1, -5
	addi r4, r3, 4
	addi r5, r0, 32
	addi r6, r0, 1
.LBB192_90:
	ldbu r8, r4+0
	seq r21, r8, r5
	addi r9, r7, -1
	sltu r7, r9, r7
	bne r7, r6, .LBB192_92
.LBB192_91:
	addi r4, r4, 1
	add r7, r9, r0
	beq r8, r5, .LBB192_90
.LBB192_92:
	add r24, r21, r0
	bne r21, r0, .LBB192_105
.LBB192_93:
	addi r4, r0, 1
	blt r1, r4, .LBB192_298
.LBB192_94:
	addi r4, r0, 4
	lui r5, %hi(.L.str.41)
	addi r5, r5, %lo(.L.str.41)
	addi r6, r0, 26
	add r7, r0, r0
.LBB192_95:
	beq r7, r4, .LBB192_99
.LBB192_96:
	add r8, r7, r5
	ldb r8, r8+0
	add r9, r3, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r6
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB192_298
.LBB192_97:
	addi r7, r7, 1
	bne r1, r7, .LBB192_95
.LBB192_98:
	add r5, r1, r0
	jal r0, .LBB192_100
.LBB192_99:
	add r5, r4, r0
.LBB192_100:
	bne r5, r4, .LBB192_298
.LBB192_101:
	addi r4, r0, 5
	blt r1, r4, .LBB192_105
.LBB192_102:
	addi r3, r3, 4
	addi r1, r1, -4
	addi r4, r0, 32
.LBB192_103:
	ldbu r5, r3+0
	bne r5, r4, .LBB192_298
.LBB192_104:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB192_103
.LBB192_105:
	lui lr, %hi(fio_o_actlen)
	lui r16, %hi(.L.str.44)
	addi r16, r16, %lo(.L.str.44)
	addi r3, r0, 1
	beq r17, r0, .LBB192_112
.LBB192_106:
	ldw r1, lr+%lo(fio_o_actlen)
	addi r27, r0, 1
	blt r1, r27, .LBB192_112
.LBB192_107:
	addi r4, r0, 4
	lui r5, %hi(.L.str.42)
	addi r5, r5, %lo(.L.str.42)
	addi r3, r0, 26
	add r6, r0, r0
.LBB192_108:
	beq r6, r4, .LBB192_113
.LBB192_109:
	add r7, r6, r5
	ldb r7, r7+0
	add r8, r17, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r3
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_119
.LBB192_110:
	addi r6, r6, 1
	bne r1, r6, .LBB192_108
.LBB192_111:
	add r5, r1, r0
	beq r5, r4, .LBB192_114
	jal r0, .LBB192_119
.LBB192_112:
	add r27, r3, r0
	jal r0, .LBB192_140
.LBB192_113:
	add r5, r4, r0
	bne r5, r4, .LBB192_119
.LBB192_114:
	addi r4, r0, 1
	stw sp+16, r4
	addi r4, r0, 5
	blt r1, r4, .LBB192_118
.LBB192_115:
	addi r4, r17, 4
	addi r5, r1, -4
	addi r6, r0, 32
.LBB192_116:
	ldbu r7, r4+0
	bne r7, r6, .LBB192_119
.LBB192_117:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB192_116
.LBB192_118:
	add r27, r0, r0
	jal r0, .LBB192_141
.LBB192_119:
	addi r4, r0, 5
	lui r16, %hi(.L.str.43)
	addi r16, r16, %lo(.L.str.43)
	add r5, r0, r0
.LBB192_120:
	beq r5, r4, .LBB192_124
.LBB192_121:
	add r6, r5, r16
	ldb r6, r6+0
	add r7, r17, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r3
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_129
.LBB192_122:
	addi r5, r5, 1
	bne r1, r5, .LBB192_120
.LBB192_123:
	add r5, r1, r0
	beq r5, r4, .LBB192_125
	jal r0, .LBB192_129
.LBB192_124:
	add r5, r4, r0
	bne r5, r4, .LBB192_129
.LBB192_125:
	addi r4, r0, 2
	stw sp+16, r4
	addi r4, r0, 6
	blt r1, r4, .LBB192_141
.LBB192_126:
	addi r4, r17, 5
	addi r5, r1, -5
	addi r6, r0, 32
.LBB192_127:
	ldbu r7, r4+0
	bne r7, r6, .LBB192_129
.LBB192_128:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB192_127
	jal r0, .LBB192_141
.LBB192_129:
	addi r4, r0, 9
	lui r16, %hi(.L.str.44)
	addi r16, r16, %lo(.L.str.44)
	add r5, r0, r0
.LBB192_130:
	beq r5, r4, .LBB192_134
.LBB192_131:
	add r6, r5, r16
	ldb r6, r6+0
	add r7, r17, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r3
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_306
.LBB192_132:
	addi r5, r5, 1
	bne r1, r5, .LBB192_130
.LBB192_133:
	add r3, r1, r0
	jal r0, .LBB192_135
.LBB192_134:
	add r3, r4, r0
.LBB192_135:
	bne r3, r4, .LBB192_306
.LBB192_136:
	addi r3, r0, 10
	blt r1, r3, .LBB192_140
.LBB192_137:
	addi r3, r17, 9
	addi r1, r1, -9
	addi r4, r0, 32
.LBB192_138:
	ldbu r5, r3+0
	bne r5, r4, .LBB192_306
.LBB192_139:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB192_138
.LBB192_140:
	stw sp+16, r0
.LBB192_141:
	stw sp+12, lr
	stw sp+20, r26
	beq fp, r0, .LBB192_175
.LBB192_142:
	lui r1, %hi(fio_o_poslen)
	ldw r1, r1+%lo(fio_o_poslen)
	addi r4, r0, 1
	add r21, r0, r0
	add r26, r0, r0
	blt r1, r4, .LBB192_176
.LBB192_143:
	addi r5, r0, 6
	lui r6, %hi(.L.str.45)
	addi r6, r6, %lo(.L.str.45)
	addi r3, r0, 26
	add r7, r0, r0
.LBB192_144:
	beq r7, r5, .LBB192_148
.LBB192_145:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, fp, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r3
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB192_153
.LBB192_146:
	addi r7, r7, 1
	bne r1, r7, .LBB192_144
.LBB192_147:
	add r6, r1, r0
	beq r6, r5, .LBB192_149
	jal r0, .LBB192_153
.LBB192_148:
	add r6, r5, r0
	bne r6, r5, .LBB192_153
.LBB192_149:
	addi r26, r0, 2
	addi r21, r0, 1
	addi r5, r0, 7
	blt r1, r5, .LBB192_176
.LBB192_150:
	addi r5, fp, 6
	addi r6, r1, -6
	addi r7, r0, 32
.LBB192_151:
	ldbu r8, r5+0
	bne r8, r7, .LBB192_153
.LBB192_152:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB192_151
	jal r0, .LBB192_176
.LBB192_153:
	addi r5, r0, 6
	lui r6, %hi(.L.str.46)
	addi r6, r6, %lo(.L.str.46)
	add r7, r0, r0
.LBB192_154:
	beq r7, r5, .LBB192_158
.LBB192_155:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, fp, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r3
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB192_164
.LBB192_156:
	addi r7, r7, 1
	bne r1, r7, .LBB192_154
.LBB192_157:
	add r6, r1, r0
	beq r6, r5, .LBB192_159
	jal r0, .LBB192_164
.LBB192_158:
	add r6, r5, r0
	bne r6, r5, .LBB192_164
.LBB192_159:
	addi r5, r0, 7
	blt r1, r5, .LBB192_163
.LBB192_160:
	addi r5, fp, 6
	addi r6, r1, -6
	addi r7, r0, 32
.LBB192_161:
	ldbu r8, r5+0
	bne r8, r7, .LBB192_164
.LBB192_162:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB192_161
.LBB192_163:
	add r21, r0, r0
	add r26, r4, r0
	jal r0, .LBB192_176
.LBB192_164:
	addi r4, r0, 4
	lui r5, %hi(.L.str.47)
	addi r5, r5, %lo(.L.str.47)
	add r6, r0, r0
.LBB192_165:
	beq r6, r4, .LBB192_169
.LBB192_166:
	add r7, r6, r5
	ldb r7, r7+0
	add r8, fp, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r3
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_307
.LBB192_167:
	addi r6, r6, 1
	bne r1, r6, .LBB192_165
.LBB192_168:
	add r3, r1, r0
	jal r0, .LBB192_170
.LBB192_169:
	add r3, r4, r0
.LBB192_170:
	bne r3, r4, .LBB192_307
.LBB192_171:
	addi r3, r0, 5
	blt r1, r3, .LBB192_175
.LBB192_172:
	addi r3, fp, 4
	addi r1, r1, -4
	addi r4, r0, 32
.LBB192_173:
	ldbu r5, r3+0
	bne r5, r4, .LBB192_307
.LBB192_174:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB192_173
.LBB192_175:
	add r21, r0, r0
	add r26, r0, r0
.LBB192_176:
	beq r25, r0, .LBB192_189
.LBB192_177:
	lui r1, %hi(fio_o_padlen)
	ldw r1, r1+%lo(fio_o_padlen)
	addi r3, r0, 1
	blt r1, r3, .LBB192_189
.LBB192_178:
	addi r3, r0, 3
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	addi r5, r0, 26
	add r6, r0, r0
.LBB192_179:
	beq r6, r3, .LBB192_183
.LBB192_180:
	add r7, r6, r4
	ldb r7, r7+0
	add r8, r25, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r5
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_305
.LBB192_181:
	addi r6, r6, 1
	bne r1, r6, .LBB192_179
.LBB192_182:
	add r4, r1, r0
	jal r0, .LBB192_184
.LBB192_183:
	add r4, r3, r0
.LBB192_184:
	bne r4, r3, .LBB192_305
.LBB192_185:
	addi r3, r0, 4
	blt r1, r3, .LBB192_189
.LBB192_186:
	addi r3, r25, 3
	addi r1, r1, -3
	addi r4, r0, 32
.LBB192_187:
	ldbu r5, r3+0
	bne r5, r4, .LBB192_305
.LBB192_188:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB192_187
.LBB192_189:
	beq r23, r0, .LBB192_223
.LBB192_190:
	lui r1, %hi(fio_o_delimlen)
	ldw r1, r1+%lo(fio_o_delimlen)
	addi r3, r0, 1
	add r25, r0, r0
	blt r1, r3, .LBB192_211
.LBB192_191:
	addi r4, r0, 10
	lui r5, %hi(.L.str.48)
	addi r5, r5, %lo(.L.str.48)
	addi r3, r0, 26
	add r6, r0, r0
.LBB192_192:
	beq r6, r4, .LBB192_196
.LBB192_193:
	add r7, r6, r5
	ldb r7, r7+0
	add r8, r23, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r3
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_201
.LBB192_194:
	addi r6, r6, 1
	bne r1, r6, .LBB192_192
.LBB192_195:
	add r5, r1, r0
	beq r5, r4, .LBB192_197
	jal r0, .LBB192_201
.LBB192_196:
	add r5, r4, r0
	bne r5, r4, .LBB192_201
.LBB192_197:
	addi r25, r0, 39
	addi r4, r0, 11
	blt r1, r4, .LBB192_211
.LBB192_198:
	addi r4, r23, 10
	addi r5, r1, -10
	addi r6, r0, 32
.LBB192_199:
	ldbu r7, r4+0
	bne r7, r6, .LBB192_201
.LBB192_200:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB192_199
	jal r0, .LBB192_211
.LBB192_201:
	addi r4, r0, 5
	lui r5, %hi(.L.str.49)
	addi r5, r5, %lo(.L.str.49)
	add r6, r0, r0
.LBB192_202:
	beq r6, r4, .LBB192_206
.LBB192_203:
	add r7, r6, r5
	ldb r7, r7+0
	add r8, r23, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r3
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_212
.LBB192_204:
	addi r6, r6, 1
	bne r1, r6, .LBB192_202
.LBB192_205:
	add r5, r1, r0
	beq r5, r4, .LBB192_207
	jal r0, .LBB192_212
.LBB192_206:
	add r5, r4, r0
	bne r5, r4, .LBB192_212
.LBB192_207:
	addi r25, r0, 34
	addi r4, r0, 6
	blt r1, r4, .LBB192_211
.LBB192_208:
	addi r4, r23, 5
	addi r5, r1, -5
	addi r6, r0, 32
.LBB192_209:
	ldbu r7, r4+0
	bne r7, r6, .LBB192_212
.LBB192_210:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB192_209
.LBB192_211:
	bne r14, r0, .LBB192_224
	jal r0, .LBB192_225
.LBB192_212:
	addi r4, r0, 4
	lui r5, %hi(.L.str.50)
	addi r5, r5, %lo(.L.str.50)
	add r6, r0, r0
.LBB192_213:
	beq r6, r4, .LBB192_217
.LBB192_214:
	add r7, r6, r5
	ldb r7, r7+0
	add r8, r23, r6
	ldb r8, r8+0
	addi r9, r8, -97
	andi r9, r9, 255
	sltu r9, r9, r3
	addi r10, r8, -32
	xor r10, r10, r8
	sub r9, r0, r9
	and r9, r10, r9
	xor r8, r8, r9
	bne r8, r7, .LBB192_308
.LBB192_215:
	addi r6, r6, 1
	bne r1, r6, .LBB192_213
.LBB192_216:
	add r3, r1, r0
	jal r0, .LBB192_218
.LBB192_217:
	add r3, r4, r0
.LBB192_218:
	bne r3, r4, .LBB192_308
.LBB192_219:
	addi r3, r0, 5
	blt r1, r3, .LBB192_223
.LBB192_220:
	addi r3, r23, 4
	addi r1, r1, -4
	addi r4, r0, 32
.LBB192_221:
	ldbu r5, r3+0
	bne r5, r4, .LBB192_308
.LBB192_222:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB192_221
.LBB192_223:
	add r25, r0, r0
	beq r14, r0, .LBB192_225
.LBB192_224:
	sgt r1, r15, r20
	and r1, r22, r1
	bne r1, r0, .LBB192_319
.LBB192_225:
	slli r14, r13, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add fp, r14, r1
	ldw r1, fp+0
	lui r15, %hi(fio_unamep)
	addi r15, r15, %lo(fio_unamep)
	beq r1, r0, .LBB192_228
.LBB192_226:
	add r1, r14, r15
	ldw r1, r1+0
	seq r3, r1, r20
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r1, r3
	addi r4, sp, 24
	jal r31, strcmp
	sne r1, r1, r20
	or  r1, r22, r1
	beq r1, r0, .LBB192_237
.LBB192_227:
	add r3, r13, r0
	add r4, r0, r0
	add r5, r0, r0
	jal r31, fio_xclose
.LBB192_228:
	beq r22, r0, .LBB192_231
.LBB192_229:
	jal r31, tmpfile
	bne r1, r0, .LBB192_261
.LBB192_230:
	lui r4, %hi(.L.str.173)
	addi r4, r4, %lo(.L.str.173)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_231:
	beq r28, r0, .LBB192_262
.LBB192_232:
	addi r3, r0, 3
	lui r4, %hi(.L.str.174)
	addi r4, r4, %lo(.L.str.174)
	addi r1, r0, 26
	add r5, r0, r0
.LBB192_233:
	beq r5, r3, .LBB192_240
.LBB192_234:
	add r6, r5, r4
	ldb r6, r6+0
	add r7, r12, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r1
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_247
.LBB192_235:
	addi r5, r5, 1
	bne r11, r5, .LBB192_233
.LBB192_236:
	add r4, r11, r0
	beq r4, r3, .LBB192_241
	jal r0, .LBB192_247
.LBB192_237:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	stw r1+0, r18
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r14, r1
	stw r1+0, r19
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r14, r1
	ldw r3, sp+20
	stw r1+0, r3
	seq r1, r19, r20
	sub r1, r0, r1
	andi r1, r1, 3
	xori r1, r1, 2
	lui r3, %hi(fio_uform)
	addi r3, r3, %lo(fio_uform)
	add r3, r14, r3
	stw r3+0, r1
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r14, r1
	stw r1+0, r24
	beq r23, r0, .LBB192_291
.LBB192_238:
	lui r1, %hi(fio_udelim)
	addi r1, r1, %lo(fio_udelim)
	add r24, r25, r0
	jal r0, .LBB192_290
.LBB192_239:
	addi r22, r0, 1
	jal r0, .LBB192_61
.LBB192_240:
	add r4, r3, r0
	bne r4, r3, .LBB192_247
.LBB192_241:
	addi r3, r0, 4
	blt r11, r3, .LBB192_245
.LBB192_242:
	addi r3, r12, 3
	addi r4, r11, -3
	addi r5, r0, 32
.LBB192_243:
	ldbu r6, r3+0
	bne r6, r5, .LBB192_247
.LBB192_244:
	addi r3, r3, 1
	addi r4, r4, -1
	bne r4, r0, .LBB192_243
.LBB192_245:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	addi r3, sp, 24
	jal r31, fopen
	beq r1, r0, .LBB192_293
.LBB192_246:
	add r11, r0, r0
	jal r0, .LBB192_294
.LBB192_247:
	addi r3, r0, 3
	lui r4, %hi(.L.str.176)
	addi r4, r4, %lo(.L.str.176)
	add r5, r0, r0
.LBB192_248:
	beq r5, r3, .LBB192_252
.LBB192_249:
	add r6, r5, r4
	ldb r6, r6+0
	add r7, r12, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r1
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_259
.LBB192_250:
	addi r5, r5, 1
	bne r11, r5, .LBB192_248
.LBB192_251:
	add r1, r11, r0
	beq r1, r3, .LBB192_253
	jal r0, .LBB192_259
.LBB192_252:
	add r1, r3, r0
	bne r1, r3, .LBB192_259
.LBB192_253:
	addi r1, r0, 4
	blt r11, r1, .LBB192_257
.LBB192_254:
	addi r1, r12, 3
	addi r3, r11, -3
	addi r4, r0, 32
.LBB192_255:
	ldbu r5, r1+0
	bne r5, r4, .LBB192_259
.LBB192_256:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB192_255
.LBB192_257:
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	addi r3, sp, 24
	jal r31, fopen
	beq r1, r0, .LBB192_260
.LBB192_258:
	add r3, r1, r0
	jal r31, fclose
	lui r4, %hi(.L.str.177)
	addi r4, r4, %lo(.L.str.177)
	jal r0, .LBB192_324
.LBB192_259:
	lui r5, %hi(.L.str.179)
	addi r5, r5, %lo(.L.str.179)
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_str_is
	beq r1, r0, .LBB192_262
.LBB192_260:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 24
	jal r31, fopen
	beq r1, r0, .LBB192_323
.LBB192_261:
	add r11, r0, r0
	jal r0, .LBB192_279
.LBB192_262:
	beq r12, r0, .LBB192_275
.LBB192_263:
	addi r1, r0, 1
	blt r11, r1, .LBB192_275
.LBB192_264:
	addi r1, r0, 7
	lui r3, %hi(.L.str.35)
	addi r3, r3, %lo(.L.str.35)
	addi r4, r0, 26
	add r5, r0, r0
.LBB192_265:
	beq r5, r1, .LBB192_269
.LBB192_266:
	add r6, r5, r3
	ldb r6, r6+0
	add r7, r12, r5
	ldb r7, r7+0
	addi r8, r7, -97
	andi r8, r8, 255
	sltu r8, r8, r4
	addi r9, r7, -32
	xor r9, r9, r7
	sub r8, r0, r8
	and r8, r9, r8
	xor r7, r7, r8
	bne r7, r6, .LBB192_309
.LBB192_267:
	addi r5, r5, 1
	bne r11, r5, .LBB192_265
.LBB192_268:
	add r3, r11, r0
	jal r0, .LBB192_270
.LBB192_269:
	add r3, r1, r0
.LBB192_270:
	bne r3, r1, .LBB192_309
.LBB192_271:
	addi r1, r0, 8
	blt r11, r1, .LBB192_275
.LBB192_272:
	addi r1, r12, 7
	addi r3, r11, -7
	addi r4, r0, 32
.LBB192_273:
	ldbu r5, r1+0
	bne r5, r4, .LBB192_309
.LBB192_274:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB192_273
.LBB192_275:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	addi r3, sp, 24
	jal r31, fopen
	beq r1, r0, .LBB192_292
.LBB192_276:
	add r11, r0, r0
	bne r1, r0, .LBB192_278
.LBB192_277:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 24
	jal r31, fopen
.LBB192_278:
	beq r1, r0, .LBB192_322
.LBB192_279:
	seq r3, r11, r20
	xori r4, r27, 1
	or  r3, r4, r3
	ldw r5, sp+16
	bne r3, r0, .LBB192_282
.LBB192_280:
	addi r5, r0, 1
	beq r17, r0, .LBB192_282
.LBB192_281:
	ldw r3, sp+12
	ldw r3, r3+%lo(fio_o_actlen)
	addi r4, r0, 1
	bge r3, r4, .LBB192_321
.LBB192_282:
	stw fp+0, r1
	lui r3, %hi(fio_udelim)
	addi r3, r3, %lo(fio_udelim)
	add r3, r14, r3
	stw r3+0, r25
	lui r3, %hi(fio_uaction)
	addi r3, r3, %lo(fio_uaction)
	add r3, r14, r3
	stw r3+0, r5
	lui r3, %hi(fio_uposn)
	addi r3, r3, %lo(fio_uposn)
	add r3, r14, r3
	stw r3+0, r26
	beq r21, r0, .LBB192_284
.LBB192_283:
	addi r5, r0, 2
	add r3, r1, r0
	add r4, r0, r0
	jal r31, fseek
.LBB192_284:
	lui r1, %hi(fio_pend)
	addi r1, r1, %lo(fio_pend)
	add r1, r14, r1
	stw r1+0, r0
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	stw r1+0, r0
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	stw r1+0, r0
	seq r1, r19, r20
	sub r1, r0, r1
	andi r1, r1, 3
	xori r1, r1, 2
	lui r3, %hi(fio_uform)
	addi r3, r3, %lo(fio_uform)
	add r3, r14, r3
	stw r3+0, r1
	lui r1, %hi(fio_exit_set.done)
	ldbu r3, r1+%lo(fio_exit_set.done)
	ldw r13, sp+20
	bne r3, r0, .LBB192_286
.LBB192_285:
	addi r3, r0, 1
	stb r1+%lo(fio_exit_set.done), r3
	lui r3, %hi(fio_at_exit)
	addi r3, r3, %lo(fio_at_exit)
	jal r31, atexit
.LBB192_286:
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	addi r3, sp, 24
	xor r1, r1, r3
	sub r4, r0, r22
	and r1, r1, r4
	xor r11, r3, r1
	add r12, r14, r15
	ldw r3, r12+0
	jal r31, free
	ldbu r1, r11+0
	beq r1, r0, .LBB192_288
.LBB192_287:
	add r3, r11, r0
	jal r31, strdup
	jal r0, .LBB192_289
.LBB192_288:
	add r1, r0, r0
.LBB192_289:
	stw r12+0, r1
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r14, r1
	addi r3, r0, -1
	stw r1+0, r3
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	stw r1+0, r18
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r14, r1
	stw r1+0, r19
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r14, r1
	stw r1+0, r13
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
.LBB192_290:
	add r1, r1, r14
	stw r1+0, r24
.LBB192_291:
	ldw r28, sp+1048
	ldw r27, sp+1052
	ldw r26, sp+1056
	ldw r25, sp+1060
	ldw r24, sp+1064
	ldw r23, sp+1068
	ldw r22, sp+1072
	ldw r21, sp+1076
	ldw r20, sp+1080
	ldw r19, sp+1084
	ldw r18, sp+1088
	ldw r17, sp+1092
	ldw r16, sp+1096
	ldw r15, sp+1100
	ldw r14, sp+1104
	ldw r13, sp+1108
	ldw r12, sp+1112
	ldw r11, sp+1116
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 1120
	jalr r0, r31, 0
.LBB192_292:
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	addi r3, sp, 24
	jal r31, fopen
	sne r11, r1, r20
	bne r1, r0, .LBB192_278
	jal r0, .LBB192_277
.LBB192_293:
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	addi r3, sp, 24
	jal r31, fopen
	sne r11, r1, r20
.LBB192_294:
	bne r1, r0, .LBB192_279
.LBB192_295:
	lui r4, %hi(.L.str.175)
	addi r4, r4, %lo(.L.str.175)
	jal r0, .LBB192_324
.LBB192_296:
	beq r3, r0, .LBB192_299
.LBB192_297:
	add r3, r0, r0
	jal r0, .LBB192_316
.LBB192_298:
	lui r4, %hi(.L.str.167)
	addi r4, r4, %lo(.L.str.167)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_299:
	addi r3, r0, 1
	blt r9, r3, .LBB192_316
.LBB192_300:
	addi r4, r0, 10
	lui r5, %hi(.L.str.34)
	addi r5, r5, %lo(.L.str.34)
	addi r6, r0, 26
	add r7, r0, r0
.LBB192_301:
	beq r7, r4, .LBB192_310
.LBB192_302:
	add lr, r7, r5
	ldb lr, lr+0
	add r11, r8, r7
	ldb r11, r11+0
	addi r12, r11, -97
	andi r12, r12, 255
	sltu r12, r12, r6
	addi r13, r11, -32
	xor r13, r13, r11
	sub r12, r0, r12
	and r12, r13, r12
	xor r11, r11, r12
	bne r11, lr, .LBB192_316
.LBB192_303:
	addi r7, r7, 1
	bne r9, r7, .LBB192_301
.LBB192_304:
	add r5, r9, r0
	jal r0, .LBB192_311
.LBB192_305:
	lui r4, %hi(.L.str.170)
	addi r4, r4, %lo(.L.str.170)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_306:
	lui r4, %hi(.L.str.168)
	addi r4, r4, %lo(.L.str.168)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_307:
	lui r4, %hi(.L.str.169)
	addi r4, r4, %lo(.L.str.169)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_308:
	lui r4, %hi(.L.str.171)
	addi r4, r4, %lo(.L.str.171)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_309:
	lui r4, %hi(.L.str.181)
	addi r4, r4, %lo(.L.str.181)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_310:
	add r5, r4, r0
.LBB192_311:
	bne r5, r4, .LBB192_316
.LBB192_312:
	addi r3, r0, 11
	blt r9, r3, .LBB192_297
.LBB192_313:
	addi r7, r9, -11
	addi r4, r8, 10
	addi r5, r0, 32
.LBB192_314:
	add r6, r7, r0
	ldbu r7, r4+0
	sne r3, r7, r5
	bne r7, r5, .LBB192_316
.LBB192_315:
	addi r7, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB192_314
.LBB192_316:
	lui r4, %hi(.L.str.163)
	addi r4, r4, %lo(.L.str.163)
	lui r5, %hi(.L.str.162)
	addi r5, r5, %lo(.L.str.162)
	xor r5, r5, r4
	sub r3, r0, r3
	and r5, r5, r3
	xor r5, r4, r5
	xor r4, r9, r1
	and r4, r4, r3
	xor r6, r1, r4
	xor r1, r8, r10
	and r1, r1, r3
	xor r7, r10, r1
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_317:
	lui r4, %hi(.L.str.160)
	addi r4, r4, %lo(.L.str.160)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB192_318:
	lui r4, %hi(.L.str.165)
	addi r4, r4, %lo(.L.str.165)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_319:
	lui r4, %hi(.L.str.172)
	addi r4, r4, %lo(.L.str.172)
	addi r3, r0, 2
	jal r31, fio_die
.LBB192_320:
	lui r4, %hi(.L.str.166)
	addi r4, r4, %lo(.L.str.166)
	addi r3, r0, 2
	addi r5, r0, 1023
	jal r31, fio_die
.LBB192_321:
	add r3, r1, r0
	jal r31, fclose
	lui r4, %hi(.L.str.182)
	addi r4, r4, %lo(.L.str.182)
	addi r3, r0, 2
	addi r6, sp, 24
	add r5, r16, r0
	jal r31, fio_die
.LBB192_322:
	lui r4, %hi(.L.str.180)
	addi r4, r4, %lo(.L.str.180)
	jal r0, .LBB192_324
.LBB192_323:
	lui r4, %hi(.L.str.178)
	addi r4, r4, %lo(.L.str.178)
.LBB192_324:
	addi r3, r0, 2
	addi r5, sp, 24
	jal r31, fio_die
.Lfunc_end192:
	.size	fio_xopen, .Lfunc_end192-fio_xopen
                                        # -- End function
	.globl	f77_close                       # -- Begin function f77_close
	.p2align	2
	.type	f77_close,@function
f77_close:                              # @f77_close
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	stw sp+12, r17
	stw sp+8, r18
	stw sp+4, r19
	lui r15, %hi(fio_flags)
	lui r16, %hi(fio_stat)
	lui r14, %hi(fio_in_guard)
	lui r1, %hi(fio_uend_init)
	ldbu r6, r1+%lo(fio_uend_init)
	bne r6, r0, .LBB193_4
.LBB193_1:
	add r9, r0, r0
	lui r6, %hi(fio_uend)
	addi r6, r6, %lo(fio_uend)
	addi r7, r0, -1
	lui r8, 1
	addi r8, r8, -96
.LBB193_2:
	add r10, r9, r6
	stw r10+0, r7
	addi r10, r9, 4
	add r9, r10, r0
	bne r10, r8, .LBB193_2
.LBB193_3:
	addi r6, r0, 1
	stb r1+%lo(fio_uend_init), r6
.LBB193_4:
	ldw r17, r15+%lo(fio_flags)
	ldw r18, r16+%lo(fio_stat)
	ldbu r19, r14+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r6, r1+%lo(fio_flags_next)
	stw r15+%lo(fio_flags), r6
	stw r1+%lo(fio_flags_next), r0
	stw r16+%lo(fio_stat), r0
	stb r14+%lo(fio_in_guard), r0
	beq r6, r0, .LBB193_8
.LBB193_5:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	addi r1, r0, 1
	stb r14+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB193_7
.LBB193_6:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xclose
.LBB193_7:
	stb r14+%lo(fio_in_guard), r0
	jal r0, .LBB193_9
.LBB193_8:
	jal r31, fio_xclose
.LBB193_9:
	ldw r1, r16+%lo(fio_stat)
	stw r15+%lo(fio_flags), r17
	stw r16+%lo(fio_stat), r18
	andi r3, r19, 1
	stb r14+%lo(fio_in_guard), r3
	ldw r19, sp+4
	ldw r18, sp+8
	ldw r17, sp+12
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.Lfunc_end193:
	.size	f77_close, .Lfunc_end193-f77_close
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xclose
	.type	fio_xclose,@function
fio_xclose:                             # @fio_xclose
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r6, r4, r0
	addi r4, r3, -1
	addi r1, r0, 999
	sltu r4, r4, r1
	sub r4, r0, r4
	and r4, r3, r4
	slli r4, r4, 2
	lui r7, %hi(fio_pend)
	addi r7, r7, %lo(fio_pend)
	add r4, r4, r7
	stw r4+0, r0
	add r13, r0, r0
	addi r4, r0, 1
	beq r6, r0, .LBB194_13
.LBB194_1:
	addi r7, r0, 1
	blt r5, r7, .LBB194_13
.LBB194_2:
	addi r4, r0, 6
	lui r8, %hi(.L.str.183)
	addi r8, r8, %lo(.L.str.183)
	addi r9, r0, 26
	add r10, r0, r0
.LBB194_3:
	beq r10, r4, .LBB194_8
.LBB194_4:
	add lr, r10, r8
	ldb lr, lr+0
	add r11, r6, r10
	ldb r11, r11+0
	addi r12, r11, -97
	andi r12, r12, 255
	sltu r12, r12, r9
	addi r13, r11, -32
	xor r13, r13, r11
	sub r12, r0, r12
	and r12, r13, r12
	xor r11, r11, r12
	bne r11, lr, .LBB194_7
.LBB194_5:
	addi r10, r10, 1
	bne r5, r10, .LBB194_3
.LBB194_6:
	add r8, r5, r0
	beq r8, r4, .LBB194_9
.LBB194_7:
	add r4, r0, r0
	add r13, r0, r0
	beq r4, r0, .LBB194_14
	jal r0, .LBB194_26
.LBB194_8:
	add r8, r4, r0
	bne r8, r4, .LBB194_7
.LBB194_9:
	addi r8, r0, 7
	add r4, r7, r0
	add r13, r7, r0
	blt r5, r8, .LBB194_13
.LBB194_10:
	addi r10, r5, -7
	addi r7, r6, 6
	addi r8, r0, 32
	addi r9, r0, 1
.LBB194_11:
	ldbu lr, r7+0
	seq r4, lr, r8
	addi r11, r10, -1
	sltu r10, r11, r10
	bne r10, r9, .LBB194_38
.LBB194_12:
	addi r7, r7, 1
	add r10, r11, r0
	add r13, r4, r0
	beq lr, r8, .LBB194_11
.LBB194_13:
	bne r4, r0, .LBB194_26
.LBB194_14:
	addi r7, r0, 1
	blt r5, r7, .LBB194_39
.LBB194_15:
	addi r7, r0, 4
	lui r8, %hi(.L.str.184)
	addi r8, r8, %lo(.L.str.184)
	addi r9, r0, 26
	add r10, r0, r0
.LBB194_16:
	beq r10, r7, .LBB194_20
.LBB194_17:
	add lr, r10, r8
	ldb lr, lr+0
	add r11, r6, r10
	ldb r11, r11+0
	addi r12, r11, -97
	andi r12, r12, 255
	sltu r12, r12, r9
	addi r14, r11, -32
	xor r14, r14, r11
	sub r12, r0, r12
	and r12, r14, r12
	xor r11, r11, r12
	bne r11, lr, .LBB194_39
.LBB194_18:
	addi r10, r10, 1
	bne r5, r10, .LBB194_16
.LBB194_19:
	add r8, r5, r0
	jal r0, .LBB194_21
.LBB194_20:
	add r8, r7, r0
.LBB194_21:
	bne r8, r7, .LBB194_39
.LBB194_22:
	addi r7, r0, 5
	blt r5, r7, .LBB194_26
.LBB194_23:
	addi r7, r6, 4
	addi r8, r5, -4
	addi r9, r0, 32
.LBB194_24:
	ldbu r10, r7+0
	bne r10, r9, .LBB194_39
.LBB194_25:
	addi r7, r7, 1
	addi r8, r8, -1
	bne r8, r0, .LBB194_24
.LBB194_26:
	bgtu r3, r1, .LBB194_37
.LBB194_27:
	slli r14, r3, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r16, r14, r1
	ldw r1, r16+0
	beq r1, r0, .LBB194_37
.LBB194_28:
	lui r15, %hi(fio_unamep)
	addi r15, r15, %lo(fio_unamep)
	bne r4, r0, .LBB194_30
.LBB194_29:
	add r1, r14, r15
	ldw r1, r1+0
	beq r1, r0, .LBB194_40
.LBB194_30:
	beq r3, r0, .LBB194_33
.LBB194_31:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	ldw r3, r1+0
	beq r3, r0, .LBB194_33
.LBB194_32:
	ldw r11, r16+0
	stw r1+0, r0
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, fileno
	add r12, r1, r0
	add r3, r11, r0
	jal r31, ftell
	add r3, r12, r0
	add r4, r1, r0
	jal r31, ftruncate
.LBB194_33:
	ldw r3, r16+0
	jal r31, fclose
	stw r16+0, r0
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r14, r1
	addi r3, r0, -1
	stw r1+0, r3
	beq r13, r0, .LBB194_36
.LBB194_34:
	add r1, r14, r15
	ldw r3, r1+0
	beq r3, r0, .LBB194_36
.LBB194_35:
	jal r31, remove
.LBB194_36:
	add r11, r14, r15
	ldw r3, r11+0
	jal r31, free
	stw r11+0, r0
.LBB194_37:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB194_38:
	add r13, r4, r0
	beq r4, r0, .LBB194_14
	jal r0, .LBB194_26
.LBB194_39:
	lui r4, %hi(.L.str.185)
	addi r4, r4, %lo(.L.str.185)
	addi r3, r0, 2
	jal r31, fio_die
.LBB194_40:
	lui r4, %hi(.L.str.186)
	addi r4, r4, %lo(.L.str.186)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end194:
	.size	fio_xclose, .Lfunc_end194-fio_xclose
                                        # -- End function
	.globl	f77_inquire                     # -- Begin function f77_inquire
	.p2align	2
	.type	f77_inquire,@function
f77_inquire:                            # @f77_inquire
# %bb.0:
	addi sp, sp, -1104
	stw sp+0, lr
	stw sp+1100, r11
	stw sp+1096, r12
	stw sp+1092, r13
	stw sp+1088, r14
	stw sp+1084, r15
	stw sp+1080, r16
	stw sp+1076, r17
	stw sp+1072, r18
	stw sp+1068, r19
	stw sp+1064, r20
	stw sp+1060, r21
	stw sp+1056, r22
	stw sp+1052, r23
	stw sp+1048, r24
	stw sp+1044, r25
	stw sp+1040, r26
	stw sp+1036, r27
	stw sp+1032, r28
	add r11, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB195_4
.LBB195_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r6, r0, -1
	lui r7, 1
	addi r7, r7, -96
	add r8, r0, r0
.LBB195_2:
	add r9, r8, r3
	stw r9+0, r6
	addi r8, r8, 4
	bne r8, r7, .LBB195_2
.LBB195_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB195_4:
	lui r23, %hi(inq_unit)
	addi r1, r0, -1
	stw r23+%lo(inq_unit), r1
	lui r26, %hi(inq_exist)
	stb r26+%lo(inq_exist), r0
	lui r22, %hi(inq_opened)
	stb r22+%lo(inq_opened), r0
	lui r12, %hi(inq_name)
	addi r12, r12, %lo(inq_name)
	stb r12+0, r0
	lui r24, %hi(inq_named)
	stw r24+%lo(inq_named), r0
	lui r16, %hi(inq_direct)
	stw r16+%lo(inq_direct), r0
	lui r21, %hi(inq_unf)
	stw r21+%lo(inq_unf), r0
	lui r15, %hi(inq_recl)
	stw r15+%lo(inq_recl), r0
	lui r14, %hi(inq_nextrec)
	stw r14+%lo(inq_nextrec), r0
	lui r20, %hi(inq_bz)
	stw r20+%lo(inq_bz), r0
	lui r18, %hi(inq_action)
	stw r18+%lo(inq_action), r0
	lui r17, %hi(inq_posn)
	stw r17+%lo(inq_posn), r0
	lui r19, %hi(inq_delim)
	stw r19+%lo(inq_delim), r0
	beq r4, r0, .LBB195_21
.LBB195_5:
	addi r25, r0, 1
	blt r5, r25, .LBB195_21
.LBB195_6:
	addi r1, r0, 1023
	slt r1, r5, r1
	sub r1, r0, r1
	xori r3, r5, 1023
	and r1, r3, r1
	xori r12, r1, 1023
	addi r13, sp, 8
	add r3, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r13, r12
	stb r1+0, r0
	addi r3, r12, -1
	addi r1, r0, 32
.LBB195_7:
	addi r4, sp, 8
	add r4, r4, r3
	ldbu r5, r4+0
	bne r5, r1, .LBB195_9
.LBB195_8:
	stb r4+0, r0
	addi r4, r3, -1
	addi r5, r3, 1
	add r3, r4, r0
	bgt r5, r25, .LBB195_7
.LBB195_9:
	lui r3, %hi(inq_name)
	addi r3, r3, %lo(inq_name)
	addi r12, sp, 8
	add r4, r12, r0
	jal r31, strcpy
	stw r24+%lo(inq_named), r25
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	add r3, r12, r0
	jal r31, fopen
	beq r1, r0, .LBB195_11
.LBB195_10:
	stb r26+%lo(inq_exist), r25
	add r3, r1, r0
	jal r31, fclose
.LBB195_11:
	addi r12, r0, 4
	lui r13, %hi(fio_ufile)
	addi r13, r13, %lo(fio_ufile)
	lui r1, 1
	addi r24, r1, -96
	lui r26, %hi(fio_unamep)
	addi r26, r26, %lo(fio_unamep)
	addi r27, r0, 0
	lui r28, %hi(.L.str.69)
	addi r28, r28, %lo(.L.str.69)
	jal r0, .LBB195_13
.LBB195_12:
	addi r25, r25, 1
	addi r12, r12, 4
	beq r12, r24, .LBB195_16
.LBB195_13:
	add r1, r12, r13
	ldw r1, r1+0
	beq r1, r0, .LBB195_12
.LBB195_14:
	add r1, r12, r26
	ldw r1, r1+0
	seq r3, r1, r27
	xor r4, r28, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r1, r3
	addi r4, sp, 8
	jal r31, strcmp
	bne r1, r0, .LBB195_12
.LBB195_15:
	addi r1, r0, 1
	stb r22+%lo(inq_opened), r1
	stw r23+%lo(inq_unit), r25
.LBB195_16:
	ldbu r1, r22+%lo(inq_opened)
	beq r1, r0, .LBB195_32
.LBB195_17:
	ldw r3, r23+%lo(inq_unit)
	xor r3, r3, r11
	sub r1, r0, r1
	and r1, r3, r1
	xor r11, r11, r1
.LBB195_18:
	slli r22, r11, 2
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r22, r1
	ldw r1, r1+0
	stw r16+%lo(inq_direct), r1
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r22, r1
	ldw r1, r1+0
	stw r21+%lo(inq_unf), r1
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r22, r1
	ldw r1, r1+0
	stw r15+%lo(inq_recl), r1
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r22, r1
	ldw r1, r1+0
	stw r20+%lo(inq_bz), r1
	lui r1, %hi(fio_uaction)
	addi r1, r1, %lo(fio_uaction)
	add r1, r22, r1
	ldw r1, r1+0
	stw r18+%lo(inq_action), r1
	lui r1, %hi(fio_uposn)
	addi r1, r1, %lo(fio_uposn)
	add r1, r22, r1
	ldw r1, r1+0
	stw r17+%lo(inq_posn), r1
	lui r3, %hi(fio_udelim)
	addi r3, r3, %lo(fio_udelim)
	add r3, r22, r3
	ldw r3, r3+0
	stw r19+%lo(inq_delim), r3
	beq r1, r0, .LBB195_29
.LBB195_19:
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r1, r22, r1
	ldw r12, r1+0
	add r3, r12, r0
	jal r31, ftell
	add r11, r1, r0
	ldw r1, r17+%lo(inq_posn)
	addi r3, r0, 2
	bne r1, r3, .LBB195_26
.LBB195_20:
	addi r5, r0, 2
	add r3, r12, r0
	add r4, r0, r0
	jal r31, fseek
	add r3, r12, r0
	jal r31, ftell
	add r13, r1, r0
	add r3, r12, r0
	add r4, r11, r0
	add r5, r0, r0
	jal r31, fseek
	seq r1, r11, r13
	jal r0, .LBB195_27
.LBB195_21:
	addi r1, r0, 1000
	bltu r11, r1, .LBB195_23
.LBB195_22:
	stb r26+%lo(inq_exist), r0
	jal r0, .LBB195_32
.LBB195_23:
	addi r1, r0, 1
	stb r26+%lo(inq_exist), r1
	stw r23+%lo(inq_unit), r11
	addi r3, r0, 6
	bgtu r11, r3, .LBB195_35
.LBB195_24:
	sll r4, r1, r11
	andi r4, r4, 97
	beq r4, r0, .LBB195_35
.LBB195_25:
	seq r3, r11, r3
	addi r4, r0, 5
	seq r4, r11, r4
	stb r22+%lo(inq_opened), r1
	lui r1, %hi(.L.str.31)
	addi r1, r1, %lo(.L.str.31)
	lui r5, %hi(.L.str.30)
	addi r5, r5, %lo(.L.str.30)
	xor r5, r5, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r1, r1, r3
	sub r3, r0, r4
	andi r4, r3, 3
	xori r11, r4, 2
	lui r4, %hi(.L.str.29)
	addi r4, r4, %lo(.L.str.29)
	xor r4, r4, r1
	and r3, r4, r3
	xor r4, r1, r3
	lui r3, %hi(inq_name)
	addi r3, r3, %lo(inq_name)
	jal r31, strcpy
	stw r24+%lo(inq_named), r0
	stw r18+%lo(inq_action), r11
	jal r0, .LBB195_32
.LBB195_26:
	addi r1, r0, 1
.LBB195_27:
	lui r3, %hi(fio_pend)
	addi r3, r3, %lo(fio_pend)
	add r3, r22, r3
	ldw r3, r3+0
	beq r3, r0, .LBB195_33
.LBB195_28:
	stw r17+%lo(inq_posn), r0
.LBB195_29:
	ldw r1, r16+%lo(inq_direct)
	beq r1, r0, .LBB195_32
.LBB195_30:
	ldw r1, r15+%lo(inq_recl)
	addi r3, r0, 1
	blt r1, r3, .LBB195_32
.LBB195_31:
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r11, r22, r1
	ldw r3, r11+0
	jal r31, fflush
	ldw r3, r11+0
	jal r31, ftell
	ldw r3, r15+%lo(inq_recl)
	div r1, r1, r3
	addi r1, r1, 1
	stw r14+%lo(inq_nextrec), r1
.LBB195_32:
	add r1, r0, r0
	ldw r28, sp+1032
	ldw r27, sp+1036
	ldw r26, sp+1040
	ldw r25, sp+1044
	ldw r24, sp+1048
	ldw r23, sp+1052
	ldw r22, sp+1056
	ldw r21, sp+1060
	ldw r20, sp+1064
	ldw r19, sp+1068
	ldw r18, sp+1072
	ldw r17, sp+1076
	ldw r16, sp+1080
	ldw r15, sp+1084
	ldw r14, sp+1088
	ldw r13, sp+1092
	ldw r12, sp+1096
	ldw r11, sp+1100
	ldw lr, sp+0
	addi sp, sp, 1104
	jalr r0, r31, 0
.LBB195_33:
	ldw r3, r17+%lo(inq_posn)
	addi r4, r0, 1
	bne r3, r4, .LBB195_37
.LBB195_34:
	bne r11, r0, .LBB195_28
	jal r0, .LBB195_29
.LBB195_35:
	slli r3, r11, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB195_38
.LBB195_36:
	stb r22+%lo(inq_opened), r1
	lui r1, %hi(fio_unamep)
	addi r1, r1, %lo(fio_unamep)
	add r1, r3, r1
	ldw r1, r1+0
	addi r13, r0, 0
	seq r3, r1, r13
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r4, r1, r3
	add r3, r12, r0
	jal r31, strcpy
	ldbu r1, r12+0
	sne r1, r1, r13
	stw r24+%lo(inq_named), r1
	jal r0, .LBB195_18
.LBB195_37:
	beq r1, r0, .LBB195_28
	jal r0, .LBB195_29
.LBB195_38:
	stb r22+%lo(inq_opened), r0
	jal r0, .LBB195_32
.Lfunc_end195:
	.size	f77_inquire, .Lfunc_end195-f77_inquire
                                        # -- End function
	.globl	f77_inq                         # -- Begin function f77_inq
	.p2align	2
	.type	f77_inq,@function
f77_inq:                                # @f77_inq
# %bb.0:
	addi r1, r3, -1
	addi r3, r0, 20
	bgtu r1, r3, .LBB196_42
.LBB196_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r12, r5, r0
	add r11, r4, r0
	slli r1, r1, 2
	lui r3, %hi(.LJTI196_0)
	addi r3, r3, %lo(.LJTI196_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB196_2:
	lui r1, %hi(inq_exist)
	ldbu r1, r1+%lo(inq_exist)
	jal r0, .LBB196_40
.LBB196_3:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r4, r0, 2
	seq r3, r3, r4
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_4:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_6
.LBB196_5:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_6:
	add r5, r3, r0
	bge r4, r1, .LBB196_5
.LBB196_7:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_5
.LBB196_8:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r14, r0, 1
	bne r1, r14, .LBB196_87
.LBB196_9:
	lui r1, %hi(inq_action)
	ldw r1, r1+%lo(inq_action)
	bne r1, r14, .LBB196_88
.LBB196_10:
	lui r13, %hi(.L.str.42)
	addi r13, r13, %lo(.L.str.42)
	jal r0, .LBB196_89
.LBB196_11:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r3, r0, 1
	bne r1, r3, .LBB196_41
.LBB196_12:
	lui r1, %hi(inq_recl)
	ldw r1, r1+%lo(inq_recl)
	addi r3, r0, 0
	sgt r3, r1, r3
	lui r4, 524288
	addi r4, r4, -1
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r1, r4
	jal r0, .LBB196_40
.LBB196_13:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r14, r0, 1
	bne r1, r14, .LBB196_41
.LBB196_14:
	lui r1, %hi(inq_named)
	ldw r1, r1+%lo(inq_named)
	beq r1, r0, .LBB196_41
.LBB196_15:
	lui r13, %hi(inq_name)
	addi r13, r13, %lo(inq_name)
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB196_41
.LBB196_16:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_18
.LBB196_17:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_18:
	add r5, r3, r0
	bge r4, r1, .LBB196_17
.LBB196_19:
	add r5, r4, r13
	ldbu r5, r5+0
	jal r0, .LBB196_17
.LBB196_20:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r3, r0, 1
	bne r1, r3, .LBB196_41
.LBB196_21:
	lui r1, %hi(inq_direct)
	ldw r1, r1+%lo(inq_direct)
	beq r1, r0, .LBB196_41
.LBB196_22:
	lui r1, %hi(inq_nextrec)
	ldw r1, r1+%lo(inq_nextrec)
	jal r0, .LBB196_40
.LBB196_23:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.37)
	addi r5, r5, %lo(.L.str.37)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_24:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_26
.LBB196_25:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_26:
	add r5, r3, r0
	bge r4, r1, .LBB196_25
.LBB196_27:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_25
.LBB196_28:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unit)
	ldw r3, r3+%lo(inq_unit)
	srai r4, r3, 31
	or  r4, r3, r4
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	jal r0, .LBB196_40
.LBB196_29:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r13, %hi(.L.str.32)
	addi r13, r13, %lo(.L.str.32)
	addi r14, r0, 1
	bne r1, r14, .LBB196_95
.LBB196_30:
	lui r1, %hi(inq_direct)
	ldw r1, r1+%lo(inq_direct)
	bne r1, r0, .LBB196_95
.LBB196_31:
	lui r1, %hi(inq_posn)
	ldw r1, r1+%lo(inq_posn)
	addi r3, r0, 2
	bne r1, r3, .LBB196_94
.LBB196_32:
	lui r13, %hi(.L.str.45)
	addi r13, r13, %lo(.L.str.45)
	jal r0, .LBB196_95
.LBB196_33:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_named)
	ldw r3, r3+%lo(inq_named)
	sub r1, r0, r1
	and r1, r3, r1
	jal r0, .LBB196_40
.LBB196_34:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_35:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_37
.LBB196_36:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_37:
	add r5, r3, r0
	bge r4, r1, .LBB196_36
.LBB196_38:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_36
.LBB196_39:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
.LBB196_40:
	stw r11+0, r1
.LBB196_41:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB196_42:
	jalr r0, r31, 0
.LBB196_43:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r14, r0, 1
	seq r3, r3, r14
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB196_41
.LBB196_44:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_46
.LBB196_45:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_46:
	add r5, r3, r0
	bge r4, r1, .LBB196_45
.LBB196_47:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_45
.LBB196_48:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	lui r5, %hi(.L.str.37)
	addi r5, r5, %lo(.L.str.37)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_49:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_51
.LBB196_50:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_51:
	add r5, r3, r0
	bge r4, r1, .LBB196_50
.LBB196_52:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_50
.LBB196_53:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.33)
	addi r4, r4, %lo(.L.str.33)
	lui r5, %hi(.L.str.34)
	addi r5, r5, %lo(.L.str.34)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_54:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_56
.LBB196_55:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_56:
	add r5, r3, r0
	bge r4, r1, .LBB196_55
.LBB196_57:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_55
.LBB196_58:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r5, %hi(inq_bz)
	ldw r5, r5+%lo(inq_bz)
	seq r4, r5, r4
	lui r5, %hi(.L.str.40)
	addi r5, r5, %lo(.L.str.40)
	lui r6, %hi(.L.str.41)
	addi r6, r6, %lo(.L.str.41)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.32)
	addi r5, r5, %lo(.L.str.32)
	xor r4, r4, r5
	sub r3, r0, r3
	and r3, r4, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r5, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_59:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_61
.LBB196_60:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_61:
	add r5, r3, r0
	bge r4, r1, .LBB196_60
.LBB196_62:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_60
.LBB196_63:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.37)
	addi r5, r5, %lo(.L.str.37)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_64:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_66
.LBB196_65:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_66:
	add r5, r3, r0
	bge r4, r1, .LBB196_65
.LBB196_67:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_65
.LBB196_68:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.37)
	addi r5, r5, %lo(.L.str.37)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_69:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_71
.LBB196_70:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_71:
	add r5, r3, r0
	bge r4, r1, .LBB196_70
.LBB196_72:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_70
.LBB196_73:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_74:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_76
.LBB196_75:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_76:
	add r5, r3, r0
	bge r4, r1, .LBB196_75
.LBB196_77:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_75
.LBB196_78:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.38)
	addi r4, r4, %lo(.L.str.38)
	lui r5, %hi(.L.str.39)
	addi r5, r5, %lo(.L.str.39)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB196_41
.LBB196_79:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_81
.LBB196_80:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_81:
	add r5, r3, r0
	bge r4, r1, .LBB196_80
.LBB196_82:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_80
.LBB196_83:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r13, %hi(.L.str.32)
	addi r13, r13, %lo(.L.str.32)
	addi r14, r0, 1
	bne r1, r14, .LBB196_101
.LBB196_84:
	lui r1, %hi(inq_unf)
	ldw r1, r1+%lo(inq_unf)
	bne r1, r0, .LBB196_101
.LBB196_85:
	lui r1, %hi(inq_delim)
	ldw r1, r1+%lo(inq_delim)
	addi r3, r0, 39
	bne r1, r3, .LBB196_100
.LBB196_86:
	lui r13, %hi(.L.str.48)
	addi r13, r13, %lo(.L.str.48)
	jal r0, .LBB196_101
.LBB196_87:
	lui r13, %hi(.L.str.32)
	addi r13, r13, %lo(.L.str.32)
	jal r0, .LBB196_89
.LBB196_88:
	addi r3, r0, 2
	seq r1, r1, r3
	lui r3, %hi(.L.str.44)
	addi r3, r3, %lo(.L.str.44)
	lui r4, %hi(.L.str.43)
	addi r4, r4, %lo(.L.str.43)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB196_89:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB196_41
.LBB196_90:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_92
.LBB196_91:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_92:
	add r5, r3, r0
	bge r4, r1, .LBB196_91
.LBB196_93:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_91
.LBB196_94:
	seq r1, r1, r14
	lui r3, %hi(.L.str.47)
	addi r3, r3, %lo(.L.str.47)
	lui r4, %hi(.L.str.46)
	addi r4, r4, %lo(.L.str.46)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB196_95:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB196_41
.LBB196_96:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_98
.LBB196_97:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_98:
	add r5, r3, r0
	bge r4, r1, .LBB196_97
.LBB196_99:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_97
.LBB196_100:
	addi r3, r0, 34
	seq r1, r1, r3
	lui r3, %hi(.L.str.50)
	addi r3, r3, %lo(.L.str.50)
	lui r4, %hi(.L.str.49)
	addi r4, r4, %lo(.L.str.49)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB196_101:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB196_41
.LBB196_102:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB196_104
.LBB196_103:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB196_41
.LBB196_104:
	add r5, r3, r0
	bge r4, r1, .LBB196_103
.LBB196_105:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB196_103
.Lfunc_end196:
	.size	f77_inq, .Lfunc_end196-f77_inq
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI196_0,@object
.LJTI196_0:
	.word	.LBB196_2
	.word	.LBB196_39
	.word	.LBB196_28
	.word	.LBB196_33
	.word	.LBB196_13
	.word	.LBB196_53
	.word	.LBB196_63
	.word	.LBB196_34
	.word	.LBB196_78
	.word	.LBB196_23
	.word	.LBB196_73
	.word	.LBB196_11
	.word	.LBB196_20
	.word	.LBB196_58
	.word	.LBB196_8
	.word	.LBB196_29
	.word	.LBB196_3
	.word	.LBB196_43
	.word	.LBB196_68
	.word	.LBB196_83
	.word	.LBB196_48
	.size	.LJTI196_0, 84
                                        # -- End function
	.text
	.globl	f77_rewind                      # -- Begin function f77_rewind
	.p2align	2
	.type	f77_rewind,@function
f77_rewind:                             # @f77_rewind
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	lui r13, %hi(fio_flags)
	lui r14, %hi(fio_stat)
	lui r12, %hi(fio_in_guard)
	lui r1, %hi(fio_uend_init)
	ldbu r4, r1+%lo(fio_uend_init)
	bne r4, r0, .LBB197_4
.LBB197_1:
	add r7, r0, r0
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	addi r5, r0, -1
	lui r6, 1
	addi r6, r6, -96
.LBB197_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB197_2
.LBB197_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB197_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB197_8
.LBB197_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB197_7
.LBB197_6:
	add r3, r11, r0
	jal r31, fio_xrewind
.LBB197_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB197_9
.LBB197_8:
	jal r31, fio_xrewind
.LBB197_9:
	ldw r1, r14+%lo(fio_stat)
	stw r13+%lo(fio_flags), r15
	stw r14+%lo(fio_stat), r16
	andi r3, r17, 1
	stb r12+%lo(fio_in_guard), r3
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end197:
	.size	f77_rewind, .Lfunc_end197-f77_rewind
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xrewind
	.type	fio_xrewind,@function
fio_xrewind:                            # @fio_xrewind
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r3, r0
	addi r1, r3, -1
	addi r3, r0, 999
	sltu r1, r1, r3
	sub r1, r0, r1
	and r1, r11, r1
	slli r1, r1, 2
	lui r3, %hi(fio_pend)
	addi r3, r3, %lo(fio_pend)
	add r1, r1, r3
	stw r1+0, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB198_4
.LBB198_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r4, r0, -1
	lui r5, 1
	addi r5, r5, -96
	add r6, r0, r0
.LBB198_2:
	add r7, r6, r3
	stw r7+0, r4
	addi r6, r6, 4
	bne r6, r5, .LBB198_2
.LBB198_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB198_4:
	addi r1, r11, -1000
	addi r3, r0, -999
	bltu r1, r3, .LBB198_9
.LBB198_5:
	addi r1, r11, -5
	addi r3, r0, 1
	bleu r1, r3, .LBB198_9
.LBB198_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, fio_resolve
	add r12, r1, r0
	slli r13, r11, 2
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r13, r1
	ldw r3, r1+0
	beq r3, r0, .LBB198_8
.LBB198_7:
	stw r1+0, r0
	add r3, r12, r0
	jal r31, fflush
	add r3, r12, r0
	jal r31, fileno
	add r11, r1, r0
	add r3, r12, r0
	jal r31, ftell
	add r3, r11, r0
	add r4, r1, r0
	jal r31, ftruncate
.LBB198_8:
	add r3, r12, r0
	jal r31, fflush
	add r3, r12, r0
	add r4, r0, r0
	add r5, r0, r0
	jal r31, fseek
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r13, r1
	stw r1+0, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB198_9:
	lui r4, %hi(.L.str.187)
	addi r4, r4, %lo(.L.str.187)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.Lfunc_end198:
	.size	fio_xrewind, .Lfunc_end198-fio_xrewind
                                        # -- End function
	.globl	f77_backspace                   # -- Begin function f77_backspace
	.p2align	2
	.type	f77_backspace,@function
f77_backspace:                          # @f77_backspace
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	lui r13, %hi(fio_flags)
	lui r14, %hi(fio_stat)
	lui r12, %hi(fio_in_guard)
	lui r1, %hi(fio_uend_init)
	ldbu r4, r1+%lo(fio_uend_init)
	bne r4, r0, .LBB199_4
.LBB199_1:
	add r7, r0, r0
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	addi r5, r0, -1
	lui r6, 1
	addi r6, r6, -96
.LBB199_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB199_2
.LBB199_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB199_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB199_8
.LBB199_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB199_7
.LBB199_6:
	add r3, r11, r0
	jal r31, fio_xbackspace
.LBB199_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB199_9
.LBB199_8:
	jal r31, fio_xbackspace
.LBB199_9:
	ldw r1, r14+%lo(fio_stat)
	stw r13+%lo(fio_flags), r15
	stw r14+%lo(fio_stat), r16
	andi r3, r17, 1
	stb r12+%lo(fio_in_guard), r3
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end199:
	.size	f77_backspace, .Lfunc_end199-f77_backspace
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xbackspace
	.type	fio_xbackspace,@function
fio_xbackspace:                         # @fio_xbackspace
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	addi r1, r3, -1
	addi r4, r0, 999
	sltu r1, r1, r4
	sub r1, r0, r1
	and r1, r3, r1
	slli r1, r1, 2
	lui r4, %hi(fio_pend)
	addi r4, r4, %lo(fio_pend)
	add r1, r1, r4
	stw r1+0, r0
	lui r1, %hi(fio_uend_init)
	ldbu r4, r1+%lo(fio_uend_init)
	bne r4, r0, .LBB200_4
.LBB200_1:
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	addi r5, r0, -1
	lui r6, 1
	addi r6, r6, -96
	add r7, r0, r0
.LBB200_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r7, r7, 4
	bne r7, r6, .LBB200_2
.LBB200_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB200_4:
	addi r1, r3, -1000
	addi r4, r0, -999
	bltu r1, r4, .LBB200_10
.LBB200_5:
	addi r1, r3, -5
	addi r4, r0, 2
	bltu r1, r4, .LBB200_10
.LBB200_6:
	addi r12, r0, 1
	add r13, r3, r0
	add r4, r12, r0
	jal r31, fio_resolve
	add r11, r1, r0
	slli r14, r13, 2
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	ldw r3, r1+0
	beq r3, r0, .LBB200_8
.LBB200_7:
	stw r1+0, r0
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, fileno
	add r13, r1, r0
	add r3, r11, r0
	jal r31, ftell
	add r3, r13, r0
	add r4, r1, r0
	jal r31, ftruncate
.LBB200_8:
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, ftell
	lui r3, %hi(fio_uaeof)
	addi r3, r3, %lo(fio_uaeof)
	add r3, r14, r3
	ldw r4, r3+0
	beq r4, r0, .LBB200_11
.LBB200_9:
	stw r3+0, r0
.LBB200_10:
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB200_11:
	blt r1, r12, .LBB200_10
.LBB200_12:
	lui r3, %hi(fio_uunf)
	addi r3, r3, %lo(fio_uunf)
	add r3, r14, r3
	ldw r3, r3+0
	beq r3, r0, .LBB200_16
.LBB200_13:
	add r13, r1, r0
	addi r4, r1, -4
	add r3, r11, r0
	add r5, r0, r0
	jal r31, fseek
	addi r3, sp, 4
	addi r4, r0, 1
	addi r12, r0, 4
	add r5, r12, r0
	add r6, r11, r0
	jal r31, fread
	add r4, r0, r0
	bne r1, r12, .LBB200_15
.LBB200_14:
	ldw r1, sp+4
	sub r1, r13, r1
	addi r4, r1, -8
.LBB200_15:
	add r3, r11, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB200_10
.LBB200_16:
	addi r13, r1, -1
	addi r15, r0, 10
.LBB200_17:
	blt r13, r12, .LBB200_19
.LBB200_18:
	addi r14, r13, -1
	add r3, r11, r0
	add r4, r14, r0
	add r5, r0, r0
	jal r31, fseek
	add r3, r11, r0
	jal r31, fgetc
	seq r3, r1, r15
	xor r4, r13, r14
	sub r3, r0, r3
	and r3, r4, r3
	xor r13, r14, r3
	bne r1, r15, .LBB200_17
	jal r0, .LBB200_20
.LBB200_19:
	add r13, r0, r0
.LBB200_20:
	add r3, r11, r0
	add r4, r13, r0
	add r5, r0, r0
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jal r0, fseek
.Lfunc_end200:
	.size	fio_xbackspace, .Lfunc_end200-fio_xbackspace
                                        # -- End function
	.globl	f77_endfile                     # -- Begin function f77_endfile
	.p2align	2
	.type	f77_endfile,@function
f77_endfile:                            # @f77_endfile
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	lui r13, %hi(fio_flags)
	lui r14, %hi(fio_stat)
	lui r12, %hi(fio_in_guard)
	lui r1, %hi(fio_uend_init)
	ldbu r4, r1+%lo(fio_uend_init)
	bne r4, r0, .LBB201_4
.LBB201_1:
	add r7, r0, r0
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	addi r5, r0, -1
	lui r6, 1
	addi r6, r6, -96
.LBB201_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB201_2
.LBB201_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB201_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB201_8
.LBB201_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB201_7
.LBB201_6:
	add r3, r11, r0
	jal r31, fio_xendfile
.LBB201_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB201_9
.LBB201_8:
	jal r31, fio_xendfile
.LBB201_9:
	ldw r1, r14+%lo(fio_stat)
	stw r13+%lo(fio_flags), r15
	stw r14+%lo(fio_stat), r16
	andi r3, r17, 1
	stb r12+%lo(fio_in_guard), r3
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end201:
	.size	f77_endfile, .Lfunc_end201-f77_endfile
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xendfile
	.type	fio_xendfile,@function
fio_xendfile:                           # @fio_xendfile
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r13, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB202_4
.LBB202_1:
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	addi r4, r0, -1
	lui r5, 1
	addi r5, r5, -96
	add r6, r0, r0
.LBB202_2:
	add r7, r6, r3
	stw r7+0, r4
	addi r6, r6, 4
	bne r6, r5, .LBB202_2
.LBB202_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB202_4:
	addi r12, r0, 1
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_resolve
	add r11, r1, r0
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r11, r1, .LBB202_14
.LBB202_5:
	lui r1, %hi(stderr)
	ldw r1, r1+%lo(stderr)
	beq r11, r1, .LBB202_14
.LBB202_6:
	addi r1, r13, -1
	addi r3, r0, 998
	bgtu r1, r3, .LBB202_15
.LBB202_7:
	slli r14, r13, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB202_10
.LBB202_8:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	bne r1, r0, .LBB202_10
.LBB202_9:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	stw r1+0, r12
.LBB202_10:
	addi r1, r13, -1000
	addi r3, r0, -999
	bltu r1, r3, .LBB202_13
.LBB202_11:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	ldw r3, r1+0
	beq r3, r0, .LBB202_13
.LBB202_12:
	stw r1+0, r0
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, fileno
	add r13, r1, r0
	add r3, r11, r0
	jal r31, ftell
	add r3, r13, r0
	add r4, r1, r0
	jal r31, ftruncate
.LBB202_13:
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, ftell
	lui r3, %hi(fio_uend)
	addi r3, r3, %lo(fio_uend)
	add r3, r14, r3
	stw r3+0, r1
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	stw r1+0, r12
.LBB202_14:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB202_15:
	addi r1, r13, -1000
	addi r3, r0, -999
	bltu r1, r3, .LBB202_18
.LBB202_16:
	slli r1, r13, 2
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	ldw r3, r1+0
	beq r3, r0, .LBB202_18
.LBB202_17:
	stw r1+0, r0
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, fileno
	add r12, r1, r0
	add r3, r11, r0
	jal r31, ftell
	add r3, r12, r0
	add r4, r1, r0
	jal r31, ftruncate
.LBB202_18:
	add r3, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fflush
.Lfunc_end202:
	.size	fio_xendfile, .Lfunc_end202-fio_xendfile
                                        # -- End function
	.p2align	2                               # -- Begin function fio_resolve
	.type	fio_resolve,@function
fio_resolve:                            # @fio_resolve
# %bb.0:
	addi sp, sp, -1048
	stw sp+0, lr
	stw sp+1044, r11
	stw sp+1040, r12
	stw sp+1036, r13
	stw sp+1032, r14
	add r11, r3, r0
	addi r1, r0, 999
	bgtu r3, r1, .LBB203_2
.LBB203_1:
	slli r1, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r1, r1, r3
	ldw r1, r1+0
	bne r1, r0, .LBB203_23
.LBB203_2:
	beq r4, r0, .LBB203_7
.LBB203_3:
	beq r11, r0, .LBB203_17
.LBB203_4:
	addi r1, r0, 5
	beq r11, r1, .LBB203_6
.LBB203_5:
	addi r1, r0, 6
	bne r11, r1, .LBB203_10
.LBB203_6:
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	jal r0, .LBB203_23
.LBB203_7:
	addi r1, r0, 5
	beq r11, r1, .LBB203_9
.LBB203_8:
	bne r11, r0, .LBB203_10
.LBB203_9:
	lui r1, %hi(stdin)
	ldw r1, r1+%lo(stdin)
	jal r0, .LBB203_23
.LBB203_10:
	add r13, r4, r0
	addi r1, r11, -1
	addi r3, r0, 998
	bgtu r1, r3, .LBB203_24
.LBB203_11:
	lui r5, %hi(.L.str.57)
	addi r5, r5, %lo(.L.str.57)
	addi r12, sp, 8
	addi r4, r0, 1024
	add r3, r12, r0
	add r6, r11, r0
	jal r31, snprintf
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	add r3, r12, r0
	jal r31, fopen
	beq r1, r0, .LBB203_18
.LBB203_12:
	add r12, r0, r0
	bne r1, r0, .LBB203_14
.LBB203_13:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 8
	jal r31, fopen
.LBB203_14:
	beq r1, r0, .LBB203_24
.LBB203_15:
	slli r11, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r11, r3
	add r13, r1, r0
	stw r3+0, r1
	lui r1, %hi(fio_unamep)
	addi r1, r1, %lo(fio_unamep)
	add r14, r11, r1
	ldw r3, r14+0
	jal r31, free
	ldbu r1, sp+8
	beq r1, r0, .LBB203_19
.LBB203_16:
	addi r3, sp, 8
	jal r31, strdup
	jal r0, .LBB203_20
.LBB203_17:
	lui r1, %hi(stderr)
	ldw r1, r1+%lo(stderr)
	jal r0, .LBB203_23
.LBB203_18:
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	addi r3, sp, 8
	jal r31, fopen
	addi r3, r0, 0
	sne r12, r1, r3
	bne r1, r0, .LBB203_14
	jal r0, .LBB203_13
.LBB203_19:
	add r1, r0, r0
.LBB203_20:
	stw r14+0, r1
	lui r1, %hi(fio_exit_set.done)
	ldbu r3, r1+%lo(fio_exit_set.done)
	bne r3, r0, .LBB203_22
.LBB203_21:
	addi r3, r0, 1
	stb r1+%lo(fio_exit_set.done), r3
	lui r3, %hi(fio_at_exit)
	addi r3, r3, %lo(fio_at_exit)
	jal r31, atexit
.LBB203_22:
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r11, r1
	addi r3, r0, -1
	stw r1+0, r3
	lui r1, %hi(fio_uform)
	addi r1, r1, %lo(fio_uform)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_uaction)
	addi r1, r1, %lo(fio_uaction)
	add r1, r11, r1
	stw r1+0, r12
	lui r1, %hi(fio_uposn)
	addi r1, r1, %lo(fio_uposn)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_udelim)
	addi r1, r1, %lo(fio_udelim)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r11, r1
	stw r1+0, r0
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r11, r1
	stw r1+0, r0
	add r1, r13, r0
.LBB203_23:
	ldw r14, sp+1032
	ldw r13, sp+1036
	ldw r12, sp+1040
	ldw r11, sp+1044
	ldw lr, sp+0
	addi sp, sp, 1048
	jalr r0, r31, 0
.LBB203_24:
	addi r1, r0, 0
	seq r1, r13, r1
	lui r3, %hi(.L.str.43)
	addi r3, r3, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r6, r3, r1
	lui r4, %hi(.L.str.59)
	addi r4, r4, %lo(.L.str.59)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.Lfunc_end203:
	.size	fio_resolve, .Lfunc_end203-fio_resolve
                                        # -- End function
	.p2align	2                               # -- Begin function fio_at_exit
	.type	fio_at_exit,@function
fio_at_exit:                            # @fio_at_exit
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	addi r13, r0, 4
	lui r14, %hi(fio_ufile)
	addi r14, r14, %lo(fio_ufile)
	lui r1, 1
	addi r15, r1, -96
	lui r16, %hi(fio_uwrote)
	addi r16, r16, %lo(fio_uwrote)
	jal r0, .LBB204_2
.LBB204_1:
	addi r13, r13, 4
	beq r13, r15, .LBB204_5
.LBB204_2:
	add r1, r13, r14
	ldw r11, r1+0
	beq r11, r0, .LBB204_1
.LBB204_3:
	add r1, r13, r16
	ldw r3, r1+0
	beq r3, r0, .LBB204_1
.LBB204_4:
	stw r1+0, r0
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, fileno
	add r12, r1, r0
	add r3, r11, r0
	jal r31, ftell
	add r3, r12, r0
	add r4, r1, r0
	jal r31, ftruncate
	jal r0, .LBB204_1
.LBB204_5:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end204:
	.size	fio_at_exit, .Lfunc_end204-fio_at_exit
                                        # -- End function
	.p2align	2                               # -- Begin function fio_fmt_use
	.type	fio_fmt_use,@function
fio_fmt_use:                            # @fio_fmt_use
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+4, fp
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	stw sp+92, r15
	stw sp+88, r16
	stw sp+84, r17
	stw sp+80, r18
	stw sp+76, r19
	stw sp+72, r20
	stw sp+68, r21
	stw sp+64, r22
	stw sp+60, r23
	stw sp+56, r24
	stw sp+52, r25
	stw sp+48, r26
	stw sp+44, r27
	stw sp+40, r28
	lui r15, %hi(fio_fbuf)
	addi r15, r15, %lo(fio_fbuf)
	beq r3, r15, .LBB205_200
.LBB205_1:
	add r12, r4, r0
	add r11, r3, r0
	lui r10, %hi(fio_ftext)
	addi r5, r0, -1
	stw r10+%lo(fio_ftext), r5
	addi r19, r0, 32
	add r3, r0, r0
	jal r0, .LBB205_3
.LBB205_2:
	ldbu r4, r1+0
	addi r3, r20, 1
	bne r4, r19, .LBB205_5
.LBB205_3:
	add r20, r3, r0
	add r1, r11, r3
	blt r12, r0, .LBB205_2
.LBB205_4:
	bltu r20, r12, .LBB205_2
.LBB205_5:
	lui r13, %hi(.L.str.70)
	addi r13, r13, %lo(.L.str.70)
	lui r14, %hi(fio_fmt_why)
	blt r12, r0, .LBB205_7
.LBB205_6:
	bgeu r20, r12, .LBB205_203
.LBB205_7:
	ldbu r1, r1+0
	addi r9, r0, 40
	bne r1, r9, .LBB205_203
.LBB205_8:
	stw sp+24, r5
	lui r21, 4
	addi fp, r21, -2
	lui r23, %hi(.L.str.71)
	addi r23, r23, %lo(.L.str.71)
	addi r1, r0, 1
	stw sp+28, r1
	slli r1, r1, 2
	lui r18, %hi(.LJTI205_1)
	addi r18, r18, %lo(.LJTI205_1)
	add r24, r18, r1
	addi r27, r0, 39
	addi lr, r0, 246
	addi r13, r0, 64
	lui r1, %hi(.L.str.77)
	addi r1, r1, %lo(.L.str.77)
	stw sp+8, r1
	addi r25, r0, 41
	addi r1, r0, 0
	stw sp+32, r1
	add r22, r0, r0
	add r26, r0, r0
	stw sp+20, r13
	stw sp+16, r25
	stw sp+12, r19
	lui r17, %hi(fio_fbuf+1)
	addi r17, r17, %lo(fio_fbuf+1)
.LBB205_9:
	blt r12, r0, .LBB205_13
.LBB205_10:
	add r16, r0, r0
	bltu r20, r12, .LBB205_13
.LBB205_11:
	blt r22, fp, .LBB205_14
.LBB205_12:
	stw r14+%lo(fio_fmt_why), r23
	ldw r1, r24+0
	jalr r0, r1, 0
.LBB205_13:
	add r1, r11, r20
	ldbu r16, r1+0
	bge r22, fp, .LBB205_12
.LBB205_14:
	andi r28, r16, 255
	bgtu r28, r27, .LBB205_38
.LBB205_15:
	slli r1, r28, 2
	lui r3, %hi(.LJTI205_0)
	addi r3, r3, %lo(.LJTI205_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_16:
	add r1, r22, r0
	add r5, r27, r0
	jal r0, .LBB205_18
.LBB205_17:
	ldbu r5, r4+0
	add r1, r22, r0
.LBB205_18:
	add r3, r20, r0
.LBB205_19:
	add r4, r1, r15
	stb r4+0, r5
	addi r20, r3, 1
	blt r12, r0, .LBB205_21
.LBB205_20:
	add r4, r0, r0
	bgeu r20, r12, .LBB205_22
.LBB205_21:
	add r4, r11, r20
	ldbu r4, r4+0
.LBB205_22:
	addi r22, r1, 1
	andi r4, r4, 255
	beq r4, r0, .LBB205_35
.LBB205_23:
	addi r5, r21, -4
	bge r1, r5, .LBB205_35
.LBB205_24:
	bne r4, r28, .LBB205_29
.LBB205_25:
	addi r20, r3, 2
	blt r12, r0, .LBB205_27
.LBB205_26:
	add r3, r0, r0
	bgeu r20, r12, .LBB205_28
.LBB205_27:
	add r3, r11, r20
	ldbu r3, r3+0
.LBB205_28:
	andi r3, r3, 255
	bne r3, r28, .LBB205_46
.LBB205_29:
	add r4, r11, r20
	blt r12, r0, .LBB205_31
.LBB205_30:
	bgeu r20, r12, .LBB205_33
.LBB205_31:
	ldbu r5, r4+0
	addi r3, r0, 39
	bne r5, r3, .LBB205_33
.LBB205_32:
	addi r22, r1, 2
	add r1, r1, r17
	stb r1+0, r3
.LBB205_33:
	blt r12, r0, .LBB205_17
.LBB205_34:
	add r1, r22, r0
	add r5, r0, r0
	add r3, r20, r0
	bgeu r20, r12, .LBB205_19
	jal r0, .LBB205_17
.LBB205_35:
	lui r1, %hi(.L.str.73)
	addi r1, r1, %lo(.L.str.73)
	stw r14+%lo(fio_fmt_why), r1
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_36:
	addi r20, r20, 1
	addi r1, r0, 5
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_37:
	lui r1, %hi(.L.str.72)
	addi r1, r1, %lo(.L.str.72)
	stw r14+%lo(fio_fmt_why), r1
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_38:
	addi r1, r16, -58
	andi r1, r1, 255
	bltu r1, lr, .LBB205_49
.LBB205_39:
	beq r22, r0, .LBB205_47
.LBB205_40:
	ldw r3, r10+%lo(fio_ftext)
	add r1, r0, r0
	beq r22, r3, .LBB205_48
.LBB205_41:
	stw sp+36, r26
	add r19, r24, r0
	add r26, r23, r0
	add r23, r18, r0
	add r25, r14, r0
	add r14, lr, r0
	add r24, r10, r0
	add r18, r9, r0
	lui r1, %hi(fio_fbuf-1)
	addi r1, r1, %lo(fio_fbuf-1)
	add r1, r22, r1
	ldbu r3, r1+0
	jal r31, toupper
	add r8, r1, r0
	addi r3, r0, 2
	ldw r1, sp+28
	blt r22, r3, .LBB205_43
.LBB205_42:
	lui r1, %hi(fio_fbuf-2)
	addi r1, r1, %lo(fio_fbuf-2)
	add r1, r22, r1
	ldbu r3, r1+0
	add r13, r8, r0
	jal r31, toupper
	add r8, r13, r0
	addi r3, r0, 66
	sne r1, r1, r3
.LBB205_43:
	addi r3, r8, -65
	addi r4, r0, 25
	add r9, r18, r0
	add r10, r24, r0
	add lr, r14, r0
	add r14, r25, r0
	add r18, r23, r0
	add r23, r26, r0
	add r24, r19, r0
	ldw r19, sp+12
	ldw r13, sp+20
	ldw r25, sp+16
	ldw r26, sp+36
	bgtu r3, r4, .LBB205_88
.LBB205_44:
	addi r5, r0, 1
	sll r6, r5, r3
	lui r7, 165
	addi r7, r7, -1669
	and r6, r6, r7
	beq r6, r0, .LBB205_87
.LBB205_45:
	add r1, r5, r0
	jal r0, .LBB205_48
.LBB205_46:
	addi r22, r1, 2
	add r1, r1, r17
	addi r3, r0, 39
	stb r1+0, r3
	stw r10+%lo(fio_ftext), r22
	addi r1, r0, 5
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_47:
	add r1, r0, r0
.LBB205_48:
	beq r1, r0, .LBB205_57
.LBB205_49:
	addi r1, r22, 1
	add r3, r22, r15
	stb r3+0, r16
	addi r20, r20, 1
	bne r28, r9, .LBB205_53
.LBB205_50:
	addi r3, r26, 1
	blt r26, r13, .LBB205_52
.LBB205_51:
	ldw r4, sp+8
	stw r14+%lo(fio_fmt_why), r4
	ldw r4, r24+0
	add r22, r1, r0
	add r26, r3, r0
	jalr r0, r4, 0
.LBB205_52:
	add r26, r3, r0
.LBB205_53:
	bne r28, r25, .LBB205_55
.LBB205_54:
	addi r26, r26, -1
	ldw r3, sp+32
	seq r3, r26, r3
	sub r3, r0, r3
	andi r5, r3, 4
	add r22, r1, r0
	jal r0, .LBB205_56
.LBB205_55:
	add r22, r1, r0
	add r5, r0, r0
.LBB205_56:
	slli r1, r5, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_57:
	add r1, r20, r0
	add r4, r0, r0
	jal r0, .LBB205_61
.LBB205_58:
	ldbu r6, r3+0
.LBB205_59:
	addi r3, r0, 10
	mul r3, r4, r3
	add r3, r3, r5
	addi r4, r3, -48
	addi r3, r22, 1
	add r5, r22, r15
	stb r5+0, r6
	add r22, r3, r0
.LBB205_60:
	addi r1, r1, 1
.LBB205_61:
	add r3, r11, r1
	blt r12, r0, .LBB205_63
.LBB205_62:
	bgeu r1, r12, .LBB205_64
.LBB205_63:
	ldbu r5, r3+0
	addi r5, r5, -58
	andi r5, r5, 255
	addi r6, r0, 245
	bgtu r5, r6, .LBB205_67
.LBB205_64:
	blt r12, r0, .LBB205_66
.LBB205_65:
	bgeu r1, r12, .LBB205_76
.LBB205_66:
	ldbu r5, r3+0
	bne r5, r19, .LBB205_76
.LBB205_67:
	blt r12, r0, .LBB205_69
.LBB205_68:
	bgeu r1, r12, .LBB205_70
.LBB205_69:
	ldbu r5, r3+0
	beq r5, r19, .LBB205_60
.LBB205_70:
	bge r22, fp, .LBB205_86
.LBB205_71:
	blt r12, r0, .LBB205_73
.LBB205_72:
	add r5, r0, r0
	bgeu r1, r12, .LBB205_74
.LBB205_73:
	ldbu r5, r3+0
.LBB205_74:
	blt r12, r0, .LBB205_58
.LBB205_75:
	add r6, r0, r0
	bgeu r1, r12, .LBB205_59
	jal r0, .LBB205_58
.LBB205_76:
	blt r12, r0, .LBB205_78
.LBB205_77:
	bgeu r1, r12, .LBB205_79
.LBB205_78:
	ldbu r5, r3+0
	addi r6, r0, 72
	beq r5, r6, .LBB205_82
.LBB205_79:
	addi r5, r0, 5
	blt r12, r0, .LBB205_81
.LBB205_80:
	bgeu r1, r12, .LBB205_85
.LBB205_81:
	ldbu r6, r3+0
	addi r7, r0, 104
	bne r6, r7, .LBB205_85
.LBB205_82:
	beq r4, r0, .LBB205_89
.LBB205_83:
	add r5, r4, r22
	addi r6, r21, -2
	blt r5, r6, .LBB205_90
.LBB205_84:
	lui r3, %hi(.L.str.74)
	addi r3, r3, %lo(.L.str.74)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	jalr r0, r3, 0
.LBB205_85:
	add r20, r1, r0
	jal r0, .LBB205_56
.LBB205_86:
	lui r3, %hi(.L.str.74)
	addi r3, r3, %lo(.L.str.74)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	add r22, fp, r0
	jalr r0, r3, 0
.LBB205_87:
	beq r3, r4, .LBB205_48
.LBB205_88:
	addi r1, r0, 46
	seq r1, r8, r1
	jal r0, .LBB205_48
.LBB205_89:
	lui r3, %hi(.L.str.75)
	addi r3, r3, %lo(.L.str.75)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	jalr r0, r3, 0
.LBB205_90:
	blt r12, r0, .LBB205_92
.LBB205_91:
	add r5, r0, r0
	bgeu r1, r12, .LBB205_93
.LBB205_92:
	ldbu r5, r3+0
.LBB205_93:
	add r6, r22, r15
	stb r6+0, r5
	addi r22, r22, 1
	addi r5, r0, 1
	blt r4, r5, .LBB205_103
.LBB205_94:
	addi r6, r4, 1
	add r4, r0, r0
	jal r0, .LBB205_97
.LBB205_95:
	ldbu r8, r7+1
.LBB205_96:
	add r7, r22, r4
	add r7, r7, r15
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	ble r6, r5, .LBB205_104
.LBB205_97:
	add r7, r1, r4
	addi r20, r7, 1
	blt r12, r0, .LBB205_99
.LBB205_98:
	bgeu r20, r12, .LBB205_102
.LBB205_99:
	add r7, r3, r4
	ldbu r8, r7+1
	beq r8, r0, .LBB205_102
.LBB205_100:
	blt r12, r0, .LBB205_95
.LBB205_101:
	add r8, r0, r0
	bgeu r20, r12, .LBB205_96
	jal r0, .LBB205_95
.LBB205_102:
	lui r1, %hi(.L.str.76)
	addi r1, r1, %lo(.L.str.76)
	stw r14+%lo(fio_fmt_why), r1
	add r22, r22, r4
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_103:
	addi r20, r1, 1
	jal r0, .LBB205_105
.LBB205_104:
	add r1, r1, r4
	addi r20, r1, 1
	add r22, r22, r4
.LBB205_105:
	stw r10+%lo(fio_ftext), r22
	addi r1, r0, 5
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB205_106:
	add r1, r22, r15
	stb r1+0, r0
	addi r13, r0, 1
	addi r18, r0, 58
	addi r19, r0, -10
	addi r20, r0, 9
	addi r21, r0, 10
	addi r23, r0, 72
	lui r1, %hi(.L.str.79)
	addi r1, r1, %lo(.L.str.79)
	stw sp+16, r1
	lui r1, %hi(.L.str.80)
	addi r1, r1, %lo(.L.str.80)
	stw sp+12, r1
	addi r25, r0, 80
	addi r26, r0, 50
	lui r27, %hi(.LJTI205_4)
	addi r27, r27, %lo(.LJTI205_4)
	addi r1, r0, -4
	stw sp+20, r1
	addi fp, r0, 68
	addi r1, r0, 69
	stw sp+36, r1
	addi r1, r0, 83
	stw sp+32, r1
	addi r1, r0, 78
	stw sp+28, r1
	jal r0, .LBB205_108
.LBB205_107:
	addi r13, r28, 2
.LBB205_108:
	ldw r24, sp+24
	jal r0, .LBB205_110
.LBB205_109:
	addi r13, r13, 1
.LBB205_110:
	add r1, r13, r15
	ldbu r1, r1+0
	bgtu r1, r18, .LBB205_122
.LBB205_111:
	slli r3, r1, 2
	lui r4, %hi(.LJTI205_2)
	addi r4, r4, %lo(.LJTI205_2)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB205_112:
	addi r28, r13, 1
	add r1, r13, r17
	ldb r1, r1+0
	addi r3, r1, -58
	bgeu r3, r19, .LBB205_118
.LBB205_113:
	addi r16, r0, -1
	jal r0, .LBB205_120
.LBB205_114:
	addi r13, r13, 1
.LBB205_115:
	add r1, r13, r0
	add r3, r13, r15
	ldbu r4, r3+0
	addi r13, r13, 1
	addi r3, r0, 39
	bne r4, r3, .LBB205_115
.LBB205_116:
	add r4, r13, r15
	ldbu r4, r4+0
	bne r4, r3, .LBB205_110
.LBB205_117:
	addi r13, r1, 2
	jal r0, .LBB205_115
.LBB205_118:
	add r16, r0, r0
	addi r1, r1, -48
	bgtu r1, r20, .LBB205_120
.LBB205_119:
	add r3, r28, r0
	mul r4, r16, r21
	add r16, r4, r1
	addi r28, r28, 1
	add r1, r3, r17
	ldb r1, r1+0
	addi r1, r1, -48
	bltu r1, r21, .LBB205_119
.LBB205_120:
	lui r13, %hi(.L.str.78)
	addi r13, r13, %lo(.L.str.78)
	blt r16, r0, .LBB205_203
.LBB205_121:
	add r1, r28, r15
	ldbu r3, r1+0
	jal r31, toupper
	beq r1, r25, .LBB205_128
	jal r0, .LBB205_203
.LBB205_122:
	slli r1, r1, 24
	srai r1, r1, 24
	addi r3, r1, -58
	bgeu r3, r19, .LBB205_124
.LBB205_123:
	add r28, r13, r0
	add r16, r24, r0
	jal r0, .LBB205_128
.LBB205_124:
	addi r1, r1, -48
	bleu r1, r20, .LBB205_126
.LBB205_125:
	add r28, r13, r0
	add r16, r0, r0
	jal r0, .LBB205_128
.LBB205_126:
	add r16, r0, r0
	add r28, r13, r0
.LBB205_127:
	add r3, r28, r0
	mul r4, r16, r21
	add r16, r4, r1
	addi r28, r28, 1
	add r1, r3, r17
	ldb r1, r1+0
	addi r1, r1, -48
	bltu r1, r21, .LBB205_127
.LBB205_128:
	add r13, r28, r15
	ldbu r3, r13+0
	jal r31, toupper
	bne r1, r23, .LBB205_131
.LBB205_129:
	blt r16, r0, .LBB205_202
.LBB205_130:
	add r1, r28, r16
	addi r13, r1, 1
	jal r0, .LBB205_110
.LBB205_131:
	bne r16, r0, .LBB205_133
.LBB205_132:
	bne r1, r25, .LBB205_201
.LBB205_133:
	blt r16, r0, .LBB205_137
.LBB205_134:
	addi r3, r1, -40
	bgtu r3, r26, .LBB205_157
.LBB205_135:
	slli r3, r3, 2
	add r3, r27, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB205_136:
	addi r13, r28, 1
	jal r0, .LBB205_110
.LBB205_137:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB205_157
.LBB205_138:
	slli r3, r3, 2
	lui r4, %hi(.LJTI205_3)
	addi r4, r4, %lo(.LJTI205_3)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB205_139:
	addi r13, r28, 1
	add r3, r28, r17
	ldb r3, r3+0
	addi r3, r3, -58
	bltu r3, r19, .LBB205_141
.LBB205_140:
	add r3, r13, r0
	addi r13, r13, 1
	add r3, r3, r17
	ldb r3, r3+0
	addi r3, r3, -58
	addi r4, r0, -11
	bgtu r3, r4, .LBB205_140
.LBB205_141:
	addi r3, r0, 65
	beq r1, r3, .LBB205_110
.LBB205_142:
	add r1, r13, r15
	ldbu r1, r1+0
	addi r3, r0, 46
	bne r1, r3, .LBB205_110
.LBB205_143:
	addi r1, r13, 1
	add r3, r13, r17
	ldb r3, r3+0
	addi r3, r3, -58
	add r13, r1, r0
	bltu r3, r19, .LBB205_110
.LBB205_144:
	add r13, r1, r0
.LBB205_145:
	add r1, r13, r0
	addi r13, r13, 1
	add r1, r1, r17
	ldb r1, r1+0
	addi r1, r1, -58
	bgeu r1, r19, .LBB205_145
	jal r0, .LBB205_110
.LBB205_146:
	addi r13, r28, 1
	jal r0, .LBB205_110
.LBB205_147:
	add r1, r28, r17
	ldbu r3, r1+0
	jal r31, toupper
	ldw r3, sp+32
	beq r1, r3, .LBB205_149
.LBB205_148:
	addi r13, r28, 1
	bne r1, r25, .LBB205_110
.LBB205_149:
	addi r13, r28, 2
	jal r0, .LBB205_110
.LBB205_150:
	add r1, r28, r17
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r0, 82
	beq r1, r3, .LBB205_152
.LBB205_151:
	addi r3, r0, 76
	bne r1, r3, .LBB205_168
.LBB205_152:
	addi r13, r28, 2
	jal r0, .LBB205_169
.LBB205_153:
	add r24, r1, r0
	add r22, r28, r17
	ldbu r3, r22+0
	jal r31, toupper
	ldw r3, sp+28
	beq r1, r3, .LBB205_107
.LBB205_154:
	ldbu r3, r22+0
	jal r31, toupper
	addi r3, r0, 90
	beq r1, r3, .LBB205_107
.LBB205_155:
	add r1, r24, r0
	addi r3, r24, -65
	addi r4, r0, 25
	ldw r24, sp+24
	bgtu r3, r4, .LBB205_157
.LBB205_156:
	addi r4, r0, 1
	sll r3, r4, r3
	lui r4, 8196
	addi r4, r4, 3
	and r3, r3, r4
	bne r3, r0, .LBB205_139
.LBB205_157:
	ldw r3, sp+20
	and r3, r1, r3
	beq r3, fp, .LBB205_160
.LBB205_158:
	addi r3, r0, 76
	beq r1, r3, .LBB205_160
.LBB205_159:
	addi r3, r0, 73
	bne r1, r3, .LBB205_220
.LBB205_160:
	addi r16, r28, 1
	ldw r3, sp+36
	bne r1, r3, .LBB205_164
.LBB205_161:
	add r22, r16, r15
	ldbu r3, r22+0
	add r13, r1, r0
	jal r31, toupper
	add r3, r1, r0
	add r1, r13, r0
	ldw r4, sp+32
	beq r3, r4, .LBB205_163
.LBB205_162:
	ldbu r3, r22+0
	jal r31, toupper
	add r3, r1, r0
	add r1, r13, r0
	ldw r4, sp+28
	bne r3, r4, .LBB205_164
.LBB205_163:
	addi r16, r28, 2
.LBB205_164:
	add r3, r16, r15
	ldb r3, r3+0
	addi r5, r3, -58
	addi r4, r0, -1
	bgeu r5, r19, .LBB205_166
.LBB205_165:
	add r3, r4, r0
	jal r0, .LBB205_176
.LBB205_166:
	addi r5, r3, -48
	bleu r5, r20, .LBB205_174
.LBB205_167:
	add r3, r0, r0
	jal r0, .LBB205_176
.LBB205_168:
	addi r13, r28, 1
.LBB205_169:
	add r1, r13, r15
	ldb r1, r1+0
	addi r3, r1, -58
	bgeu r3, r19, .LBB205_171
.LBB205_170:
	addi r1, r0, 1
	beq r1, r0, .LBB205_110
	jal r0, .LBB205_217
.LBB205_171:
	addi r3, r1, -48
	add r1, r0, r0
.LBB205_172:
	add r4, r13, r0
	mul r1, r1, r21
	add r1, r1, r3
	addi r13, r13, 1
	add r3, r4, r17
	ldb r3, r3+0
	addi r3, r3, -48
	bltu r3, r21, .LBB205_172
.LBB205_173:
	addi r3, r0, 1
	slt r1, r1, r3
	beq r1, r0, .LBB205_110
	jal r0, .LBB205_217
.LBB205_174:
	add r3, r0, r0
.LBB205_175:
	add r6, r16, r0
	mul r3, r3, r21
	add r3, r3, r5
	addi r16, r16, 1
	add r5, r6, r17
	ldb r5, r5+0
	addi r5, r5, -48
	bltu r5, r21, .LBB205_175
.LBB205_176:
	ble r3, r4, .LBB205_215
.LBB205_177:
	add r4, r16, r15
	ldbu r4, r4+0
	addi r5, r0, 46
	bne r4, r5, .LBB205_180
.LBB205_178:
	addi r13, r16, 1
	add r4, r16, r17
	ldb r4, r4+0
	addi r5, r4, -58
	bgeu r5, r19, .LBB205_181
.LBB205_179:
	addi r4, r0, -1
	jal r0, .LBB205_185
.LBB205_180:
	add r13, r16, r0
	jal r0, .LBB205_189
.LBB205_181:
	addi r5, r4, -48
	bleu r5, r20, .LBB205_183
.LBB205_182:
	add r4, r0, r0
	jal r0, .LBB205_185
.LBB205_183:
	add r4, r0, r0
.LBB205_184:
	add r6, r13, r0
	mul r4, r4, r21
	add r4, r4, r5
	addi r13, r13, 1
	add r5, r6, r17
	ldb r5, r5+0
	addi r5, r5, -48
	bltu r5, r21, .LBB205_184
.LBB205_185:
	blt r4, r0, .LBB205_219
.LBB205_186:
	addi r5, r0, 73
	bne r1, r5, .LBB205_189
.LBB205_187:
	beq r3, r0, .LBB205_189
.LBB205_188:
	bgt r4, r3, .LBB205_218
.LBB205_189:
	addi r3, r0, 71
	beq r1, r3, .LBB205_191
.LBB205_190:
	andi r1, r1, 78
	bne r1, fp, .LBB205_110
.LBB205_191:
	add r1, r13, r15
	ldbu r3, r1+0
	jal r31, toupper
	ldw r3, sp+36
	bne r1, r3, .LBB205_110
.LBB205_192:
	addi r1, r13, 1
	add r3, r13, r17
	ldb r3, r3+0
	addi r4, r3, -58
	bgeu r4, r19, .LBB205_194
.LBB205_193:
	addi r3, r0, 1
	add r13, r1, r0
	beq r3, r0, .LBB205_110
	jal r0, .LBB205_199
.LBB205_194:
	addi r3, r3, -48
	bleu r3, r20, .LBB205_196
.LBB205_195:
	add r13, r1, r0
	add r3, r0, r0
	beq r3, r0, .LBB205_110
	jal r0, .LBB205_199
.LBB205_196:
	add r4, r0, r0
.LBB205_197:
	add r5, r1, r0
	mul r1, r4, r21
	add r4, r1, r3
	addi r1, r5, 1
	add r3, r5, r17
	ldb r3, r3+0
	addi r3, r3, -48
	bltu r3, r21, .LBB205_197
.LBB205_198:
	srli r3, r4, 31
	add r13, r1, r0
	beq r3, r0, .LBB205_110
.LBB205_199:
	lui r13, %hi(.L.str.85)
	addi r13, r13, %lo(.L.str.85)
	jal r0, .LBB205_203
.LBB205_200:
	lui r1, %hi(fio_fmt)
	stw r1+%lo(fio_fmt), r15
	add r1, r0, r0
	ldw r28, sp+40
	ldw r27, sp+44
	ldw r26, sp+48
	ldw r25, sp+52
	ldw r24, sp+56
	ldw r23, sp+60
	ldw r22, sp+64
	ldw r21, sp+68
	ldw r20, sp+72
	ldw r19, sp+76
	ldw r18, sp+80
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 112
	jalr r0, r31, 0
.LBB205_201:
	ldw r13, sp+12
	jal r0, .LBB205_203
.LBB205_202:
	ldw r13, sp+16
.LBB205_203:
	stw r14+%lo(fio_fmt_why), r13
.LBB205_204:
	addi r1, r0, 79
	addi r3, r0, 40
	addi r4, r0, 41
	add r6, r0, r0
	add r5, r0, r0
	jal r0, .LBB205_206
.LBB205_205:
	addi r6, r6, 1
.LBB205_206:
	blt r12, r0, .LBB205_208
.LBB205_207:
	add r7, r0, r0
	bgeu r6, r12, .LBB205_209
.LBB205_208:
	add r7, r11, r6
	ldbu r7, r7+0
.LBB205_209:
	andi r7, r7, 255
	beq r7, r0, .LBB205_214
.LBB205_210:
	bgtu r6, r1, .LBB205_214
.LBB205_211:
	seq r8, r7, r3
	add r5, r5, r8
	bne r7, r4, .LBB205_205
.LBB205_212:
	addi r5, r5, -1
	bne r5, r0, .LBB205_205
.LBB205_213:
	addi r6, r6, 1
.LBB205_214:
	ldw r5, r14+%lo(fio_fmt_why)
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, r0, 2
	add r7, r11, r0
	jal r31, fio_die
.LBB205_215:
	lui r13, %hi(fio_fmt_check.why)
	addi r13, r13, %lo(fio_fmt_check.why)
	lui r4, %hi(.L.str.82)
	addi r4, r4, %lo(.L.str.82)
	add r3, r13, r0
	add r5, r1, r0
.LBB205_216:
	jal r31, sprintf
	jal r0, .LBB205_203
.LBB205_217:
	lui r13, %hi(.L.str.81)
	addi r13, r13, %lo(.L.str.81)
	jal r0, .LBB205_203
.LBB205_218:
	lui r13, %hi(.L.str.84)
	addi r13, r13, %lo(.L.str.84)
	jal r0, .LBB205_203
.LBB205_219:
	lui r13, %hi(.L.str.83)
	addi r13, r13, %lo(.L.str.83)
	jal r0, .LBB205_203
.LBB205_220:
	blt r16, r0, .LBB205_223
.LBB205_221:
	addi r1, r1, -41
	addi r3, r0, 17
	bgtu r1, r3, .LBB205_224
.LBB205_222:
	slli r1, r1, 2
	lui r3, %hi(.Lswitch.table.fio_fmt_use)
	addi r3, r3, %lo(.Lswitch.table.fio_fmt_use)
	add r1, r1, r3
	ldw r13, r1+0
	jal r0, .LBB205_203
.LBB205_223:
	ldb r5, r13+0
	lui r13, %hi(fio_fmt_check.why)
	addi r13, r13, %lo(fio_fmt_check.why)
	lui r4, %hi(.L.str.88)
	addi r4, r4, %lo(.L.str.88)
	add r3, r13, r0
	jal r0, .LBB205_216
.LBB205_224:
	lui r13, %hi(.L.str.87)
	addi r13, r13, %lo(.L.str.87)
	jal r0, .LBB205_203
.LBB205_225:
.Lfunc_end205:
	.size	fio_fmt_use, .Lfunc_end205-fio_fmt_use
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI205_0,@object
.LJTI205_0:
	.word	.LBB205_37
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_36
	.word	.LBB205_38
	.word	.LBB205_16
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_16
	.size	.LJTI205_0, 160
	.type	.LJTI205_1,@object
.LJTI205_1:
	.word	.LBB205_9
	.word	.LBB205_204
	.word	.LBB205_225
	.word	.LBB205_225
	.word	.LBB205_106
	.word	.LBB205_9
	.size	.LJTI205_1, 24
	.type	.LJTI205_2,@object
.LJTI205_2:
	.word	.LBB205_200
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_114
	.word	.LBB205_109
	.word	.LBB205_109
	.word	.LBB205_122
	.word	.LBB205_112
	.word	.LBB205_109
	.word	.LBB205_112
	.word	.LBB205_122
	.word	.LBB205_109
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_122
	.word	.LBB205_109
	.size	.LJTI205_2, 236
	.type	.LJTI205_3,@object
.LJTI205_3:
	.word	.LBB205_139
	.word	.LBB205_153
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_139
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_147
	.word	.LBB205_150
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_146
	.word	.LBB205_157
	.word	.LBB205_139
	.size	.LJTI205_3, 104
	.type	.LJTI205_4,@object
.LJTI205_4:
	.word	.LBB205_136
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_136
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_139
	.word	.LBB205_153
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_139
	.word	.LBB205_146
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_147
	.word	.LBB205_150
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_157
	.word	.LBB205_146
	.word	.LBB205_157
	.word	.LBB205_139
	.size	.LJTI205_4, 204
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function fio_rd_setup
	.type	fio_rd_setup,@function
fio_rd_setup:                           # @fio_rd_setup
# %bb.0:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	stw sp+16, r15
	stw sp+12, r16
	stw sp+8, r17
	stw sp+4, r18
	lui r11, %hi(fio_unit)
	ldw r1, r11+%lo(fio_unit)
	bgt r1, r0, .LBB206_2
.LBB206_1:
	lui r1, %hi(fio_bz)
	stw r1+%lo(fio_bz), r0
.LBB206_2:
	lui r1, %hi(fio_l_nulls)
	stw r1+%lo(fio_l_nulls), r0
	lui r1, %hi(fio_l_after)
	stb r1+%lo(fio_l_after), r0
	lui r1, %hi(fio_l_quoted)
	stb r1+%lo(fio_l_quoted), r0
	lui r1, %hi(fio_reading)
	addi r5, r0, 1
	stb r1+%lo(fio_reading), r5
	lui r1, %hi(fio_ldone)
	stb r1+%lo(fio_ldone), r0
	lui r1, %hi(fio_l_pending)
	stw r1+%lo(fio_l_pending), r0
	lui r1, %hi(fio_gdepth)
	stw r1+%lo(fio_gdepth), r0
	lui r1, %hi(fio_scale)
	stw r1+%lo(fio_scale), r0
	lui r1, %hi(fio_rep)
	stw r1+%lo(fio_rep), r0
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	lui r1, %hi(fio_len)
	stw r1+%lo(fio_len), r0
	addi r1, r0, 0
	seq r1, r3, r1
	lui r15, %hi(fio_listed)
	stw r15+%lo(fio_listed), r1
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	lui r14, %hi(fio_fmt)
	stw r14+%lo(fio_fmt), r1
	lui r12, %hi(fio_pos)
	stw r12+%lo(fio_pos), r0
	lui r13, %hi(fio_revert)
	addi r1, r0, -1
	stw r13+%lo(fio_revert), r1
	lui r1, %hi(fio_since_data)
	stb r1+%lo(fio_since_data), r0
	beq r3, r0, .LBB206_4
.LBB206_3:
	jal r31, fio_fmt_use
	blt r1, r0, .LBB206_22
.LBB206_4:
	ldw r1, r15+%lo(fio_listed)
	bne r1, r0, .LBB206_10
.LBB206_5:
	ldw r3, r14+%lo(fio_fmt)
	ldw r1, r12+%lo(fio_pos)
	addi r4, r0, 32
.LBB206_6:
	add r5, r3, r1
	ldbu r5, r5+0
	bne r5, r4, .LBB206_8
.LBB206_7:
	addi r1, r1, 1
	stw r12+%lo(fio_pos), r1
	jal r0, .LBB206_6
.LBB206_8:
	addi r3, r0, 40
	bne r5, r3, .LBB206_10
.LBB206_9:
	addi r1, r1, 1
	stw r12+%lo(fio_pos), r1
	stw r13+%lo(fio_revert), r1
.LBB206_10:
	lui r1, %hi(fio_ibuf)
	ldw r1, r1+%lo(fio_ibuf)
	beq r1, r0, .LBB206_13
.LBB206_11:
	jal r31, fio_getrec
	beq r1, r0, .LBB206_22
.LBB206_12:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 1
	jal r31, fio_die
.LBB206_13:
	ldw r1, r11+%lo(fio_unit)
	addi r3, r1, -1
	addi r4, r0, 999
	sltu r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	slli r15, r1, 2
	lui r1, %hi(fio_pend)
	addi r1, r1, %lo(fio_pend)
	add r14, r15, r1
	ldw r1, r14+0
	beq r1, r0, .LBB206_11
.LBB206_14:
	lui r1, %hi(fio_plen)
	addi r1, r1, %lo(fio_plen)
	add r16, r15, r1
	ldw r1, r16+0
	lui r17, %hi(fio_reccap)
	ldw r11, r17+%lo(fio_reccap)
	lui r18, %hi(fio_rec)
	blt r1, r11, .LBB206_21
.LBB206_15:
	addi r12, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB206_16:
	sgt r4, r11, r3
	slli r5, r11, 1
	xor r6, r12, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r11, r5, r4
	ble r11, r1, .LBB206_16
.LBB206_17:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB206_23
.LBB206_18:
	add r13, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r17+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB206_20
.LBB206_19:
	jal r31, free
.LBB206_20:
	stw r18+%lo(fio_rec), r13
	stw r17+%lo(fio_reccap), r11
.LBB206_21:
	ldw r3, r18+%lo(fio_rec)
	lui r1, %hi(fio_psave)
	addi r1, r1, %lo(fio_psave)
	add r1, r15, r1
	ldw r4, r1+0
	ldw r5, r16+0
	jal r31, memcpy
	ldw r1, r16+0
	lui r3, %hi(fio_rlen)
	stw r3+%lo(fio_rlen), r1
	lui r1, %hi(fio_ppos)
	addi r1, r1, %lo(fio_ppos)
	add r1, r15, r1
	ldw r1, r1+0
	lui r3, %hi(fio_rpos)
	stw r3+%lo(fio_rpos), r1
	stw r14+0, r0
.LBB206_22:
	ldw r18, sp+4
	ldw r17, sp+8
	ldw r16, sp+12
	ldw r15, sp+16
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
	jalr r0, r31, 0
.LBB206_23:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end206:
	.size	fio_rd_setup, .Lfunc_end206-fio_rd_setup
                                        # -- End function
	.p2align	2                               # -- Begin function fio_getrec
	.type	fio_getrec,@function
fio_getrec:                             # @fio_getrec
# %bb.0:
	addi sp, sp, -60
	stw sp+0, lr
	stw sp+56, r11
	stw sp+52, r12
	stw sp+48, r13
	stw sp+44, r14
	stw sp+40, r15
	stw sp+36, r16
	stw sp+32, r17
	stw sp+28, r18
	stw sp+24, r19
	stw sp+20, r20
	stw sp+16, r21
	stw sp+12, r22
	stw sp+8, r23
	stw sp+4, r24
	lui r15, %hi(fio_ibuf)
	ldw r1, r15+%lo(fio_ibuf)
	beq r1, r0, .LBB207_10
.LBB207_1:
	lui r14, %hi(fio_irec)
	ldw r1, r14+%lo(fio_irec)
	lui r3, %hi(fio_inrec)
	ldw r3, r3+%lo(fio_inrec)
	bge r1, r3, .LBB207_49
.LBB207_2:
	lui r16, %hi(fio_ilen)
	ldw r1, r16+%lo(fio_ilen)
	lui r17, %hi(fio_reccap)
	ldw r11, r17+%lo(fio_reccap)
	lui r18, %hi(fio_rec)
	blt r1, r11, .LBB207_9
.LBB207_3:
	addi r12, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB207_4:
	sgt r4, r11, r3
	slli r5, r11, 1
	xor r6, r12, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r11, r5, r4
	ble r11, r1, .LBB207_4
.LBB207_5:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB207_53
.LBB207_6:
	add r13, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r17+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB207_8
.LBB207_7:
	jal r31, free
.LBB207_8:
	stw r18+%lo(fio_rec), r13
	stw r17+%lo(fio_reccap), r11
.LBB207_9:
	ldw r3, r18+%lo(fio_rec)
	ldw r1, r15+%lo(fio_ibuf)
	ldw r4, r14+%lo(fio_irec)
	ldw r5, r16+%lo(fio_ilen)
	mul r4, r5, r4
	add r4, r1, r4
	jal r31, memcpy
	ldw r1, r16+%lo(fio_ilen)
	lui r3, %hi(fio_rlen)
	stw r3+%lo(fio_rlen), r1
	lui r1, %hi(fio_rpos)
	stw r1+%lo(fio_rpos), r0
	ldw r1, r14+%lo(fio_irec)
	addi r1, r1, 1
	stw r14+%lo(fio_irec), r1
	jal r0, .LBB207_48
.LBB207_10:
	lui r15, %hi(fio_unit)
	ldw r1, r15+%lo(fio_unit)
	addi r3, r1, -1
	addi r16, r0, 998
	lui r17, %hi(fio_in)
	bgtu r3, r16, .LBB207_14
.LBB207_11:
	slli r1, r1, 2
	lui r11, %hi(fio_uend)
	addi r11, r11, %lo(fio_uend)
	add r1, r1, r11
	ldw r1, r1+0
	blt r1, r0, .LBB207_14
.LBB207_12:
	ldw r3, r17+%lo(fio_in)
	beq r3, r0, .LBB207_14
.LBB207_13:
	jal r31, ftell
	ldw r3, r15+%lo(fio_unit)
	slli r3, r3, 2
	add r4, r3, r11
	ldw r4, r4+0
	bge r1, r4, .LBB207_51
.LBB207_14:
	ldw r1, r15+%lo(fio_unit)
	addi r3, r1, -1
	bgtu r3, r16, .LBB207_25
.LBB207_15:
	slli r1, r1, 2
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB207_25
.LBB207_16:
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r1, r1, r3
	ldw r11, r1+0
	lui r15, %hi(fio_reccap)
	ldw r12, r15+%lo(fio_reccap)
	blt r11, r12, .LBB207_23
.LBB207_17:
	addi r13, r11, 1
	lui r1, 262144
	addi r1, r1, -1
.LBB207_18:
	sgt r3, r12, r1
	slli r4, r12, 1
	xor r5, r13, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r12, r4, r3
	ble r12, r11, .LBB207_18
.LBB207_19:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB207_52
.LBB207_20:
	add r14, r1, r0
	lui r13, %hi(fio_rec)
	ldw r4, r13+%lo(fio_rec)
	ldw r5, r15+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r13+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB207_22
.LBB207_21:
	jal r31, free
.LBB207_22:
	stw r13+%lo(fio_rec), r14
	stw r15+%lo(fio_reccap), r12
.LBB207_23:
	lui r1, %hi(fio_rec)
	ldw r3, r1+%lo(fio_rec)
	ldw r6, r17+%lo(fio_in)
	addi r12, r0, 1
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fread
	add r3, r1, r0
	add r1, r12, r0
	beq r3, r0, .LBB207_50
.LBB207_24:
	lui r1, %hi(fio_rlen)
	stw r1+%lo(fio_rlen), r3
	jal r0, .LBB207_47
.LBB207_25:
	ldw r1, r17+%lo(fio_in)
	addi r3, r0, 0
	seq r3, r1, r3
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r11, r1, r3
	addi r19, r0, -1
	lui r20, %hi(fio_reccap)
	lui r18, %hi(fio_rec)
	addi r17, r0, 10
	lui r1, 262144
	addi r21, r1, -1
	lui r22, %hi(fio_rec0)
	addi r22, r22, %lo(fio_rec0)
	add r3, r0, r0
	jal r0, .LBB207_28
.LBB207_26:
	stw r18+%lo(fio_rec), r14
	stw r20+%lo(fio_reccap), r12
	add r1, r24, r0
.LBB207_27:
	ldw r4, r18+%lo(fio_rec)
	addi r3, r23, 1
	add r4, r4, r23
	stb r4+0, r1
	beq r1, r17, .LBB207_37
.LBB207_28:
	add r23, r3, r0
	add r3, r11, r0
	jal r31, getc
	beq r1, r19, .LBB207_36
.LBB207_29:
	ldw r12, r20+%lo(fio_reccap)
	addi r3, r12, -1
	blt r23, r3, .LBB207_27
.LBB207_30:
	addi r13, r23, 2
	ble r13, r12, .LBB207_27
.LBB207_31:
	add r24, r1, r0
.LBB207_32:
	sgt r1, r12, r21
	slli r3, r12, 1
	xor r4, r13, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r12, r3, r1
	blt r12, r13, .LBB207_32
.LBB207_33:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB207_52
.LBB207_34:
	add r14, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r20+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	beq r3, r22, .LBB207_26
.LBB207_35:
	jal r31, free
	jal r0, .LBB207_26
.LBB207_36:
	add r3, r23, r0
.LBB207_37:
	beq r3, r0, .LBB207_39
.LBB207_38:
	ldw r1, r18+%lo(fio_rec)
	add r1, r1, r3
	stb r1+0, r0
	lui r1, %hi(fio_rlen)
	stw r1+%lo(fio_rlen), r3
	jal r0, .LBB207_41
.LBB207_39:
	ldw r1, r15+%lo(fio_unit)
	addi r4, r1, -1
	bgtu r4, r16, .LBB207_41
.LBB207_40:
	slli r1, r1, 2
	lui r4, %hi(fio_uaeof)
	addi r4, r4, %lo(fio_uaeof)
	add r1, r1, r4
	addi r4, r0, 1
	stw r1+0, r4
.LBB207_41:
	beq r3, r0, .LBB207_49
.LBB207_42:
	lui r1, %hi(fio_rlen)
	ldw r5, r1+%lo(fio_rlen)
	addi r3, r0, 1
	blt r5, r3, .LBB207_47
.LBB207_43:
	ldw r4, r18+%lo(fio_rec)
	addi r6, r5, -1
	addi r5, r0, 13
	jal r0, .LBB207_45
.LBB207_44:
	stw r1+%lo(fio_rlen), r6
	addi r7, r6, -1
	addi r8, r6, 1
	add r6, r7, r0
	ble r8, r3, .LBB207_47
.LBB207_45:
	add r7, r4, r6
	ldbu r7, r7+0
	beq r7, r5, .LBB207_44
.LBB207_46:
	beq r7, r17, .LBB207_44
.LBB207_47:
	lui r1, %hi(fio_rpos)
	stw r1+%lo(fio_rpos), r0
.LBB207_48:
	add r1, r0, r0
	jal r0, .LBB207_50
.LBB207_49:
	addi r1, r0, 1
.LBB207_50:
	ldw r24, sp+4
	ldw r23, sp+8
	ldw r22, sp+12
	ldw r21, sp+16
	ldw r20, sp+20
	ldw r19, sp+24
	ldw r18, sp+28
	ldw r17, sp+32
	ldw r16, sp+36
	ldw r15, sp+40
	ldw r14, sp+44
	ldw r13, sp+48
	ldw r12, sp+52
	ldw r11, sp+56
	ldw lr, sp+0
	addi sp, sp, 60
	jalr r0, r31, 0
.LBB207_51:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r3, r3, r1
	addi r1, r0, 1
	stw r3+0, r1
	jal r0, .LBB207_50
.LBB207_52:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB207_53:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end207:
	.size	fio_getrec, .Lfunc_end207-fio_getrec
                                        # -- End function
	.p2align	2                               # -- Begin function fio_no_match
	.type	fio_no_match,@function
fio_no_match:                           # @fio_no_match
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	add r7, r3, r0
	stb sp+4, r4
	addi r6, sp, 4
	addi r1, r6, 1
	stb r1+0, r0
	lui r1, %hi(fio_reading)
	ldbu r1, r1+%lo(fio_reading)
	addi r3, r0, 256
	blt r4, r3, .LBB208_2
.LBB208_1:
	addi r3, r0, 339
	seq r3, r4, r3
	slli r3, r3, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r3, r3, r4
	ldw r6, r3+0
.LBB208_2:
	lui r3, %hi(.L.str.43)
	addi r3, r3, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r3
	andi r1, r1, 1
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r3, r1
	lui r4, %hi(.L.str.109)
	addi r4, r4, %lo(.L.str.109)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end208:
	.size	fio_no_match, .Lfunc_end208-fio_no_match
                                        # -- End function
	.p2align	2                               # -- Begin function fio_putc
	.type	fio_putc,@function
fio_putc:                               # @fio_putc
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	lui r14, %hi(fio_col)
	ldw r1, r14+%lo(fio_col)
	lui r16, %hi(fio_linecap)
	ldw r11, r16+%lo(fio_linecap)
	addi r4, r11, -1
	lui r15, %hi(fio_line)
	blt r1, r4, .LBB209_8
.LBB209_1:
	addi r12, r1, 2
	ble r12, r11, .LBB209_8
.LBB209_2:
	add r17, r3, r0
	lui r1, 262144
	addi r1, r1, -1
.LBB209_3:
	sgt r3, r11, r1
	slli r4, r11, 1
	xor r5, r12, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r11, r4, r3
	blt r11, r12, .LBB209_3
.LBB209_4:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB209_15
.LBB209_5:
	add r13, r1, r0
	ldw r4, r15+%lo(fio_line)
	ldw r5, r16+%lo(fio_linecap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r15+%lo(fio_line)
	lui r1, %hi(fio_line0)
	addi r1, r1, %lo(fio_line0)
	beq r3, r1, .LBB209_7
.LBB209_6:
	jal r31, free
.LBB209_7:
	stw r15+%lo(fio_line), r13
	stw r16+%lo(fio_linecap), r11
	add r3, r17, r0
.LBB209_8:
	ldw r4, r14+%lo(fio_col)
	lui r1, %hi(fio_len)
	ldw r5, r1+%lo(fio_len)
	bge r5, r4, .LBB209_12
.LBB209_9:
	ldw r6, r15+%lo(fio_line)
	addi r7, r0, 32
.LBB209_10:
	addi r8, r5, 1
	add r5, r6, r5
	stb r5+0, r7
	add r5, r8, r0
	bne r4, r8, .LBB209_10
.LBB209_11:
	stw r1+%lo(fio_len), r4
	add r5, r4, r0
.LBB209_12:
	ldw r6, r15+%lo(fio_line)
	add r6, r6, r4
	stb r6+0, r3
	addi r3, r4, 1
	stw r14+%lo(fio_col), r3
	blt r4, r5, .LBB209_14
.LBB209_13:
	stw r1+%lo(fio_len), r3
.LBB209_14:
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB209_15:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end209:
	.size	fio_putc, .Lfunc_end209-fio_putc
                                        # -- End function
	.p2align	2                               # -- Begin function fio_field
	.type	fio_field,@function
fio_field:                              # @fio_field
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r12, r4, r0
	add r11, r3, r0
	jal r31, strlen
	ble r12, r0, .LBB210_4
.LBB210_1:
	bge r12, r1, .LBB210_7
.LBB210_2:
	addi r12, r12, 1
	addi r11, r0, 42
	addi r13, r0, 1
.LBB210_3:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB210_3
	jal r0, .LBB210_13
.LBB210_4:
	ldbu r1, r11+0
	beq r1, r0, .LBB210_13
.LBB210_5:
	addi r11, r11, 1
.LBB210_6:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB210_6
	jal r0, .LBB210_13
.LBB210_7:
	sub r1, r12, r1
	addi r13, r0, 1
	blt r1, r13, .LBB210_10
.LBB210_8:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB210_9:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB210_9
.LBB210_10:
	ldbu r1, r11+0
	beq r1, r0, .LBB210_13
.LBB210_11:
	addi r11, r11, 1
.LBB210_12:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB210_12
.LBB210_13:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end210:
	.size	fio_field, .Lfunc_end210-fio_field
                                        # -- End function
	.p2align	2                               # -- Begin function fio_plus
	.type	fio_plus,@function
fio_plus:                               # @fio_plus
# %bb.0:
	lui r1, %hi(fio_sp)
	ldbu r1, r1+%lo(fio_sp)
	addi r4, r0, 1
	bne r1, r4, .LBB211_6
.LBB211_1:
	ldbu r1, r3+0
	beq r1, r0, .LBB211_6
.LBB211_2:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	addi r13, r0, 43
	beq r1, r13, .LBB211_5
.LBB211_3:
	addi r4, r0, 45
	beq r1, r4, .LBB211_5
.LBB211_4:
	addi r11, r3, 1
	add r12, r3, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, memmove
	stb r12+0, r13
.LBB211_5:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB211_6:
	jalr r0, r31, 0
.Lfunc_end211:
	.size	fio_plus, .Lfunc_end211-fio_plus
                                        # -- End function
	.p2align	2                               # -- Begin function fio_next_desc
	.type	fio_next_desc,@function
fio_next_desc:                          # @fio_next_desc
# %bb.0:
	addi sp, sp, -108
	stw sp+0, lr
	stw sp+4, fp
	stw sp+104, r11
	stw sp+100, r12
	stw sp+96, r13
	stw sp+92, r14
	stw sp+88, r15
	stw sp+84, r16
	stw sp+80, r17
	stw sp+76, r18
	stw sp+72, r19
	stw sp+68, r20
	stw sp+64, r21
	stw sp+60, r22
	stw sp+56, r23
	stw sp+52, r24
	stw sp+48, r25
	stw sp+44, r26
	stw sp+40, r27
	stw sp+36, r28
	addi r11, r0, 1
	lui r16, %hi(fio_fmt)
	lui r15, %hi(fio_pos)
	addi r18, r0, 44
	lui r1, 24
	addi r19, r1, 1695
	addi r20, r0, 32
	lui r21, %hi(fio_gdepth)
	lui r22, %hi(fio_draining)
	lui r23, %hi(fio_revert)
	lui r13, %hi(fio_since_data)
	lui r14, %hi(fio_reading)
	addi r24, r0, -33
	addi r12, r0, 83
	addi r25, r0, 35
	lui r26, %hi(fio_sp)
	lui r1, %hi(.LJTI212_4)
	addi r1, r1, %lo(.LJTI212_4)
	stw sp+32, r1
	addi r28, r0, 58
	addi r1, r0, 66
	stw sp+28, r1
	addi r1, r0, 11
	stw sp+20, r1
	addi r1, r0, 90
	stw sp+16, r1
	lui r1, %hi(fio_bz)
	stw sp+12, r1
	addi r1, r0, 8
	stw sp+24, r1
	add r17, r11, r0
	jal r0, .LBB212_5
.LBB212_1:
	addi r1, r1, 1
.LBB212_2:
	stw r15+%lo(fio_pos), r1
.LBB212_3:
	bgtu r17, r19, .LBB212_100
.LBB212_4:
	addi r17, r17, 1
.LBB212_5:
	ldw lr, r16+%lo(fio_fmt)
	ldw r1, r15+%lo(fio_pos)
	add r6, lr, r1
	ldb r5, r6+0
	andi r4, r5, 255
	beq r4, r18, .LBB212_1
.LBB212_6:
	beq r4, r20, .LBB212_1
.LBB212_7:
	bne r4, r0, .LBB212_16
.LBB212_8:
	ldw r1, r21+%lo(fio_gdepth)
	blt r1, r11, .LBB212_10
.LBB212_9:
	stw r21+%lo(fio_gdepth), r0
.LBB212_10:
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB212_100
.LBB212_11:
	ldw r4, r23+%lo(fio_revert)
	add r1, r0, r0
	blt r4, r0, .LBB212_101
.LBB212_12:
	ldbu r1, r13+%lo(fio_since_data)
	beq r1, r0, .LBB212_125
.LBB212_13:
	stb r13+%lo(fio_since_data), r0
	stw r15+%lo(fio_pos), r4
	add r1, lr, r4
	ldbu r1, r1+0
	beq r1, r0, .LBB212_100
.LBB212_14:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r11, .LBB212_80
.LBB212_15:
	jal r31, fio_getrec
	beq r1, r0, .LBB212_3
	jal r0, .LBB212_126
.LBB212_16:
	and r7, r5, r24
	bne r7, r12, .LBB212_20
.LBB212_17:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r3, lr, r4
	ldbu r3, r3+0
	addi r3, r3, -80
	bgtu r3, r25, .LBB212_41
.LBB212_18:
	slli r3, r3, 2
	ldw r4, sp+32
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB212_19:
	stb r26+%lo(fio_sp), r11
	jal r0, .LBB212_28
.LBB212_20:
	bne r5, r28, .LBB212_23
.LBB212_21:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB212_100
.LBB212_22:
	add r1, r0, r0
	bleu r17, r19, .LBB212_4
	jal r0, .LBB212_101
.LBB212_23:
	andi r7, r5, 223
	ldw r8, sp+28
	bne r7, r8, .LBB212_29
.LBB212_24:
	ldbu r7, r6+1
	addi r8, r7, -78
	andi r9, r8, 252
	slli r8, r8, 6
	srli r9, r9, 2
	or  r8, r8, r9
	andi r8, r8, 255
	ldw r9, sp+20
	bgtu r8, r9, .LBB212_29
.LBB212_25:
	sll r8, r11, r8
	andi r8, r8, 2313
	beq r8, r0, .LBB212_29
.LBB212_26:
	andi r3, r7, 223
	ldw r4, sp+16
	seq r3, r3, r4
	ldw r4, sp+12
	stw r4+%lo(fio_bz), r3
	jal r0, .LBB212_28
.LBB212_27:
	stb r26+%lo(fio_sp), r0
.LBB212_28:
	addi r1, r1, 2
	jal r0, .LBB212_2
.LBB212_29:
	addi r4, r4, -39
	ldw r7, sp+24
	bgtu r4, r7, .LBB212_44
.LBB212_30:
	slli r4, r4, 2
	lui r7, %hi(.LJTI212_0)
	addi r7, r7, %lo(.LJTI212_0)
	add r4, r7, r4
	ldw r7, r4+0
	add r4, r11, r0
	jalr r0, r7, 0
.LBB212_31:
	ldbu r1, r14+%lo(fio_reading)
	addi fp, r0, 1
	beq r1, fp, .LBB212_127
.LBB212_32:
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	jal r0, .LBB212_35
.LBB212_33:
	jal r31, fio_putc
.LBB212_34:
	ldw r1, r15+%lo(fio_pos)
	add r1, r1, r27
.LBB212_35:
	stw r15+%lo(fio_pos), r1
	ldw r5, r16+%lo(fio_fmt)
	add r3, r5, r1
	ldbu r4, r3+0
	beq r4, r0, .LBB212_3
.LBB212_36:
	andi r6, r4, 255
	addi r3, r0, 39
	bne r6, r3, .LBB212_39
.LBB212_37:
	addi r1, r1, 1
	add r4, r5, r1
	ldbu r4, r4+0
	bne r4, r3, .LBB212_2
.LBB212_38:
	ldbu r1, r14+%lo(fio_reading)
	addi r27, r0, 2
	beq r1, r0, .LBB212_33
	jal r0, .LBB212_34
.LBB212_39:
	ldbu r1, r14+%lo(fio_reading)
	add r27, fp, r0
	bne r1, r0, .LBB212_34
.LBB212_40:
	slli r1, r4, 24
	srai r3, r1, 24
	add r27, fp, r0
	jal r0, .LBB212_33
.LBB212_41:
	stb r26+%lo(fio_sp), r0
	jal r0, .LBB212_3
.LBB212_42:
	ldb r4, r6+1
	addi r4, r4, -58
	addi r5, r0, -10
	bgeu r4, r5, .LBB212_49
.LBB212_43:
	addi r5, r0, 45
.LBB212_44:
	add r4, r11, r0
	jal r0, .LBB212_50
.LBB212_45:
	ldw r4, r21+%lo(fio_gdepth)
	beq r4, r0, .LBB212_75
.LBB212_46:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	addi r1, r4, -1
	stw r21+%lo(fio_gdepth), r1
	slli r1, r1, 2
	lui r3, %hi(fio_gcount)
	addi r3, r3, %lo(fio_gcount)
	add r3, r1, r3
	ldw r5, r3+0
	addi r6, r5, -1
	stw r3+0, r6
	addi r3, r0, 2
	blt r5, r3, .LBB212_3
.LBB212_47:
	lui r3, %hi(fio_gstart)
	addi r3, r3, %lo(fio_gstart)
	add r1, r1, r3
	ldw r1, r1+0
	stw r15+%lo(fio_pos), r1
	stw r21+%lo(fio_gdepth), r4
	jal r0, .LBB212_3
.LBB212_48:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB212_79
.LBB212_49:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r4, lr, r4
	ldb r5, r4+0
	add r4, r0, r0
.LBB212_50:
	addi r5, r5, -58
	addi r27, r0, -10
	add fp, r11, r0
	bltu r5, r27, .LBB212_56
.LBB212_51:
	ldw r5, r15+%lo(fio_pos)
	add r6, lr, r5
	ldb r6, r6+0
	addi r6, r6, -48
	addi r7, r0, 9
	bleu r6, r7, .LBB212_53
.LBB212_52:
	add fp, r0, r0
	jal r0, .LBB212_56
.LBB212_53:
	addi r7, lr, 1
	add fp, r0, r0
.LBB212_54:
	addi r9, r0, 10
	mul r10, fp, r9
	addi r8, r5, 1
	add fp, r10, r6
	add r5, r7, r5
	ldb r5, r5+0
	addi r6, r5, -48
	add r5, r8, r0
	bltu r6, r9, .LBB212_54
.LBB212_55:
	stw r15+%lo(fio_pos), r8
.LBB212_56:
	ldw r5, r15+%lo(fio_pos)
	add r6, lr, r5
	ldbu r3, r6+0
	addi r6, r0, 47
	beq r3, r6, .LBB212_61
.LBB212_57:
	addi r6, r0, 40
	bne r3, r6, .LBB212_67
.LBB212_58:
	addi r4, r5, 1
	stw r15+%lo(fio_pos), r4
	ldw r3, r21+%lo(fio_gdepth)
	addi r5, r0, 63
	bgt r3, r5, .LBB212_3
.LBB212_59:
	slli r5, r3, 2
	lui r6, %hi(fio_gstart)
	addi r6, r6, %lo(fio_gstart)
	add r6, r5, r6
	stw r6+0, r4
	lui r4, %hi(fio_gcount)
	addi r4, r4, %lo(fio_gcount)
	add r4, r5, r4
	stw r4+0, fp
	addi r4, r3, 1
	stw r21+%lo(fio_gdepth), r4
	bne r3, r0, .LBB212_3
.LBB212_60:
	stw r23+%lo(fio_revert), r1
	jal r0, .LBB212_3
.LBB212_61:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r27, r0, 1
	blt fp, r27, .LBB212_3
.LBB212_62:
	addi fp, fp, 1
	jal r0, .LBB212_65
.LBB212_63:
	jal r31, fio_flush_line
.LBB212_64:
	addi fp, fp, -1
	ble fp, r27, .LBB212_3
.LBB212_65:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r27, .LBB212_63
.LBB212_66:
	jal r31, fio_getrec
	beq r1, r0, .LBB212_64
	jal r0, .LBB212_126
.LBB212_67:
	andi r7, r3, 223
	addi r1, r7, -72
	addi r6, r0, 16
	bgtu r1, r6, .LBB212_92
.LBB212_68:
	slli r1, r1, 2
	lui r6, %hi(.LJTI212_1)
	addi r6, r6, %lo(.LJTI212_1)
	add r1, r6, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB212_69:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r27, r0, 1
	blt fp, r27, .LBB212_3
.LBB212_70:
	addi fp, fp, 1
	jal r0, .LBB212_72
.LBB212_71:
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	addi fp, fp, -1
	ble fp, r27, .LBB212_3
.LBB212_72:
	ldw r3, r16+%lo(fio_fmt)
	add r1, r3, r1
	ldb r3, r1+0
	beq r3, r0, .LBB212_3
.LBB212_73:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r0, .LBB212_71
.LBB212_74:
	jal r31, fio_putc
	jal r0, .LBB212_71
.LBB212_75:
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB212_100
.LBB212_76:
	ldw r4, r23+%lo(fio_revert)
	add r1, r0, r0
	blt r4, r0, .LBB212_101
.LBB212_77:
	ldbu r1, r13+%lo(fio_since_data)
	beq r1, r0, .LBB212_125
.LBB212_78:
	stb r13+%lo(fio_since_data), r0
	stw r15+%lo(fio_pos), r4
	add r1, lr, r4
	ldbu r1, r1+0
	beq r1, r0, .LBB212_100
.LBB212_79:
	ldbu r1, r14+%lo(fio_reading)
	addi r3, r0, 1
	beq r1, r3, .LBB212_15
.LBB212_80:
	jal r31, fio_flush_line
	jal r0, .LBB212_3
.LBB212_81:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	add r1, lr, r1
	ldbu r1, r1+0
	add r7, r0, r0
	addi fp, r0, 1
	addi r4, r1, -76
	addi r1, r0, 38
	bgtu r4, r1, .LBB212_99
.LBB212_82:
	addi r1, r0, -1
	slli r4, r4, 2
	lui r6, %hi(.LJTI212_2)
	addi r6, r6, %lo(.LJTI212_2)
	add r4, r6, r4
	ldw r4, r4+0
	add r6, fp, r0
	jalr r0, r4, 0
.LBB212_83:
	addi r1, r0, 1
.LBB212_84:
	addi r4, r5, 2
	stw r15+%lo(fio_pos), r4
	add r6, r0, r0
	add r7, r1, r0
.LBB212_85:
	ldw r1, r15+%lo(fio_pos)
	add r1, lr, r1
	ldb r1, r1+0
	addi r3, r1, -58
	add r1, fp, r0
	bltu r3, r27, .LBB212_87
.LBB212_86:
	stw sp+8, r6
	add r27, r7, r0
	jal r31, fio_number
	add r7, r27, r0
	ldw r6, sp+8
.LBB212_87:
	ldbu r4, r14+%lo(fio_reading)
	mul r3, r1, r7
	addi r1, r1, -1
	bne r4, fp, .LBB212_96
.LBB212_88:
	lui r4, %hi(fio_rpos)
	ldw r5, r4+%lo(fio_rpos)
	add r3, r5, r3
	xor r1, r1, r3
	sub r5, r0, r6
	and r1, r1, r5
	xor r1, r3, r1
	addi r3, r0, 0
	sgt r3, r1, r3
	sub r3, r0, r3
	and r1, r1, r3
	stw r4+%lo(fio_rpos), r1
	jal r0, .LBB212_3
.LBB212_89:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	sub r1, r0, fp
	xor r3, fp, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r1, r1, r3
	lui r3, %hi(fio_scale)
	stw r3+%lo(fio_scale), r1
	jal r0, .LBB212_3
.LBB212_90:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	ldbu r3, r14+%lo(fio_reading)
	addi r1, r0, 1
	bne r3, r1, .LBB212_97
.LBB212_91:
	lui r1, %hi(fio_rpos)
	ldw r3, r1+%lo(fio_rpos)
	add r3, r3, fp
	stw r1+%lo(fio_rpos), r3
	jal r0, .LBB212_3
.LBB212_92:
	andi r1, r3, 222
	addi r4, r0, 68
	beq r1, r4, .LBB212_102
.LBB212_93:
	addi r1, r3, -65
	addi r4, r0, 57
	bgtu r1, r4, .LBB212_95
.LBB212_94:
	slli r1, r1, 2
	lui r4, %hi(.LJTI212_3)
	addi r4, r4, %lo(.LJTI212_3)
	add r1, r4, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB212_95:
	addi r1, r5, 1
	jal r0, .LBB212_2
.LBB212_96:
	lui r4, %hi(fio_col)
	ldw r5, r4+%lo(fio_col)
	add r3, r5, r3
	xor r1, r1, r3
	sub r5, r0, r6
	and r1, r1, r5
	xor r1, r3, r1
	addi r3, r0, 0
	sgt r3, r1, r3
	sub r3, r0, r3
	and r1, r1, r3
	stw r4+%lo(fio_col), r1
	jal r0, .LBB212_3
.LBB212_97:
	blt fp, r1, .LBB212_3
.LBB212_98:
	lui r1, %hi(fio_col)
	ldw r3, r1+%lo(fio_col)
	add r3, r3, fp
	stw r1+%lo(fio_col), r3
	jal r0, .LBB212_3
.LBB212_99:
	add r6, fp, r0
	jal r0, .LBB212_85
.LBB212_100:
	add r1, r0, r0
.LBB212_101:
	ldw r28, sp+36
	ldw r27, sp+40
	ldw r26, sp+44
	ldw r25, sp+48
	ldw r24, sp+52
	ldw r23, sp+56
	ldw r22, sp+60
	ldw r21, sp+64
	ldw r20, sp+68
	ldw r19, sp+72
	ldw r18, sp+76
	ldw r17, sp+80
	ldw r16, sp+84
	ldw r15, sp+88
	ldw r14, sp+92
	ldw r13, sp+96
	ldw r12, sp+100
	ldw r11, sp+104
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 108
	jalr r0, r31, 0
.LBB212_102:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r4, r0, 69
	add r19, r3, r0
	add r20, r7, r0
	bne r7, r4, .LBB212_106
.LBB212_103:
	add r1, lr, r1
	ldbu r3, r1+0
	jal r31, toupper
	beq r1, r12, .LBB212_105
.LBB212_104:
	ldw r1, r16+%lo(fio_fmt)
	ldw r3, r15+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r0, 78
	bne r1, r3, .LBB212_107
.LBB212_105:
	ldw r1, r16+%lo(fio_fmt)
	ldw r3, r15+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+0
	jal r31, toupper
	add r12, r1, r0
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB212_108
.LBB212_106:
	add r12, r0, r0
	jal r0, .LBB212_109
.LBB212_107:
	add r12, r0, r0
.LBB212_108:
	add r3, r19, r0
	add r7, r20, r0
.LBB212_109:
	ldw r1, r16+%lo(fio_fmt)
	ldw r4, r15+%lo(fio_pos)
	add r1, r1, r4
	ldb r1, r1+0
	addi r1, r1, -58
	bgeu r1, r27, .LBB212_111
.LBB212_110:
	add r1, r0, r0
	jal r0, .LBB212_112
.LBB212_111:
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
.LBB212_112:
	lui r11, %hi(fio_w)
	stw r11+%lo(fio_w), r1
	lui r17, %hi(fio_d)
	stw r17+%lo(fio_d), r0
	lui r18, %hi(fio_dgiven)
	stb r18+%lo(fio_dgiven), r0
	ldw r4, r16+%lo(fio_fmt)
	ldw r1, r15+%lo(fio_pos)
	add r4, r4, r1
	ldbu r5, r4+0
	addi r4, r0, 46
	bne r5, r4, .LBB212_114
.LBB212_113:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
	stw r17+%lo(fio_d), r1
	addi r1, r0, 1
	stb r18+%lo(fio_dgiven), r1
.LBB212_114:
	lui r17, %hi(fio_e)
	stw r17+%lo(fio_e), r0
	ldw r6, r16+%lo(fio_fmt)
	ldw r1, r15+%lo(fio_pos)
	add r4, r6, r1
	ldbu r4, r4+0
	ori  r4, r4, 32
	addi r5, r0, 101
	bne r4, r5, .LBB212_118
.LBB212_115:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r4, r6, r4
	ldb r4, r4+0
	addi r4, r4, -58
	bgeu r4, r27, .LBB212_117
.LBB212_116:
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB212_118
.LBB212_117:
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
	stw r17+%lo(fio_e), r1
.LBB212_118:
	addi r1, r0, 65
	beq r7, r1, .LBB212_121
.LBB212_119:
	ldbu r1, r14+%lo(fio_reading)
	andi r1, r1, 1
	beq r1, r0, .LBB212_121
.LBB212_120:
	ldw r1, r11+%lo(fio_w)
	beq r1, r0, .LBB212_128
.LBB212_121:
	lui r1, %hi(fio_rep)
	stw r1+%lo(fio_rep), fp
	beq r12, r0, .LBB212_123
.LBB212_122:
	addi r1, r12, 256
	jal r0, .LBB212_124
.LBB212_123:
	jal r31, toupper
.LBB212_124:
	lui r3, %hi(fio_desc)
	stw r3+%lo(fio_desc), r1
	addi r3, r0, 1
	stb r13+%lo(fio_since_data), r3
	jal r0, .LBB212_101
.LBB212_125:
	jal r31, fio_flush_line
	lui r4, %hi(.L.str.103)
	addi r4, r4, %lo(.L.str.103)
	addi r3, r0, 2
	jal r31, fio_die
.LBB212_126:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 1
	jal r31, fio_die
.LBB212_127:
	lui r4, %hi(.L.str.101)
	addi r4, r4, %lo(.L.str.101)
	addi r3, r0, 2
	jal r31, fio_die
.LBB212_128:
	lui r4, %hi(.L.str.102)
	addi r4, r4, %lo(.L.str.102)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end212:
	.size	fio_next_desc, .Lfunc_end212-fio_next_desc
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI212_0,@object
.LJTI212_0:
	.word	.LBB212_31
	.word	.LBB212_50
	.word	.LBB212_45
	.word	.LBB212_50
	.word	.LBB212_50
	.word	.LBB212_50
	.word	.LBB212_42
	.word	.LBB212_50
	.word	.LBB212_48
	.size	.LJTI212_0, 36
	.type	.LJTI212_1,@object
.LJTI212_1:
	.word	.LBB212_69
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_89
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_81
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_92
	.word	.LBB212_90
	.size	.LJTI212_1, 68
	.type	.LJTI212_2,@object
.LJTI212_2:
	.word	.LBB212_84
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_83
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_84
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_85
	.word	.LBB212_83
	.size	.LJTI212_2, 156
	.type	.LJTI212_3,@object
.LJTI212_3:
	.word	.LBB212_102
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_95
	.word	.LBB212_102
	.size	.LJTI212_3, 232
	.type	.LJTI212_4,@object
.LJTI212_4:
	.word	.LBB212_19
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_27
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_19
	.word	.LBB212_41
	.word	.LBB212_41
	.word	.LBB212_27
	.size	.LJTI212_4, 144
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function fio_flush_line
	.type	fio_flush_line,@function
fio_flush_line:                         # @fio_flush_line
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r1, %hi(fio_out)
	ldw r3, r1+%lo(fio_out)
	lui r1, %hi(stdout)
	ldw r4, r1+%lo(stdout)
	lui r1, %hi(fio_line)
	ldw r6, r1+%lo(fio_line)
	lui r13, %hi(fio_len)
	ldw r5, r13+%lo(fio_len)
	add r6, r6, r5
	stb r6+0, r0
	lui r6, %hi(fio_col)
	stw r6+%lo(fio_col), r0
	lui r12, %hi(fio_ibuf)
	ldw r6, r12+%lo(fio_ibuf)
	beq r6, r0, .LBB213_9
.LBB213_1:
	lui r11, %hi(fio_irec)
	ldw r3, r11+%lo(fio_irec)
	lui r4, %hi(fio_inrec)
	ldw r4, r4+%lo(fio_inrec)
	bge r3, r4, .LBB213_21
.LBB213_2:
	ldw r5, r13+%lo(fio_len)
	lui r14, %hi(fio_ilen)
	ldw r6, r14+%lo(fio_ilen)
	bgt r5, r6, .LBB213_22
.LBB213_3:
	ldw r3, r12+%lo(fio_ibuf)
	ldw r4, r11+%lo(fio_irec)
	ldw r5, r14+%lo(fio_ilen)
	mul r4, r5, r4
	add r3, r3, r4
	ldw r4, r1+%lo(fio_line)
	ldw r5, r13+%lo(fio_len)
	jal r31, memcpy
	ldw r3, r13+%lo(fio_len)
	ldw r1, r14+%lo(fio_ilen)
	ble r1, r3, .LBB213_6
.LBB213_4:
	ldw r4, r12+%lo(fio_ibuf)
	ldw r5, r11+%lo(fio_irec)
	mul r5, r5, r1
	sub r1, r1, r3
	add r3, r3, r5
	add r3, r4, r3
	addi r4, r0, 32
.LBB213_5:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB213_5
.LBB213_6:
	ldw r1, r11+%lo(fio_irec)
	addi r1, r1, 1
	stw r11+%lo(fio_irec), r1
.LBB213_7:
	stw r13+%lo(fio_len), r0
.LBB213_8:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB213_9:
	addi r6, r0, 0
	seq r6, r3, r6
	xor r4, r4, r3
	sub r6, r0, r6
	and r4, r4, r6
	xor r11, r3, r4
	lui r12, %hi(fio_unit)
	ldw r3, r12+%lo(fio_unit)
	addi r4, r3, -1
	addi r14, r0, 998
	bgtu r4, r14, .LBB213_15
.LBB213_10:
	slli r3, r3, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB213_15
.LBB213_11:
	lui r4, %hi(fio_urecl)
	addi r4, r4, %lo(fio_urecl)
	add r3, r3, r4
	ldw r12, r3+0
	bgt r5, r12, .LBB213_23
.LBB213_12:
	ldw r3, r1+%lo(fio_line)
	ldw r5, r13+%lo(fio_len)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	ldw r1, r13+%lo(fio_len)
	ble r12, r1, .LBB213_7
.LBB213_13:
	sub r14, r12, r1
	addi r12, r0, 32
.LBB213_14:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fputc
	addi r14, r14, -1
	bne r14, r0, .LBB213_14
	jal r0, .LBB213_7
.LBB213_15:
	ldw r3, r1+%lo(fio_line)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	lui r1, %hi(fio_open_rec)
	ldw r3, r1+%lo(fio_open_rec)
	beq r3, r0, .LBB213_17
.LBB213_16:
	stw r1+%lo(fio_open_rec), r0
	jal r0, .LBB213_18
.LBB213_17:
	addi r3, r0, 10
	add r4, r11, r0
	jal r31, fputc
.LBB213_18:
	stw r13+%lo(fio_len), r0
	ldw r1, r12+%lo(fio_unit)
	addi r3, r1, -1
	bgtu r3, r14, .LBB213_8
.LBB213_19:
	addi r1, r1, -7
	addi r3, r0, -3
	bgtu r1, r3, .LBB213_8
.LBB213_20:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r12+%lo(fio_unit)
	slli r3, r3, 2
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	add r3, r3, r4
	stw r3+0, r1
	jal r0, .LBB213_8
.LBB213_21:
	lui r4, %hi(.L.str.104)
	addi r4, r4, %lo(.L.str.104)
	addi r3, r0, 2
	jal r31, fio_die
.LBB213_22:
	lui r4, %hi(.L.str.105)
	addi r4, r4, %lo(.L.str.105)
	addi r3, r0, 2
	jal r31, fio_die
.LBB213_23:
	lui r4, %hi(.L.str.106)
	addi r4, r4, %lo(.L.str.106)
	addi r3, r0, 2
	add r6, r12, r0
	jal r31, fio_die
.Lfunc_end213:
	.size	fio_flush_line, .Lfunc_end213-fio_flush_line
                                        # -- End function
	.p2align	2                               # -- Begin function fio_number
	.type	fio_number,@function
fio_number:                             # @fio_number
# %bb.0:
	lui r1, %hi(fio_fmt)
	ldw r1, r1+%lo(fio_fmt)
	lui r3, %hi(fio_pos)
	ldw r4, r3+%lo(fio_pos)
	add r5, r1, r4
	ldb r5, r5+0
	addi r5, r5, -48
	addi r6, r0, 9
	bleu r5, r6, .LBB214_2
.LBB214_1:
	add r1, r0, r0
	jal r0, .LBB214_5
.LBB214_2:
	addi r6, r1, 1
	addi r7, r0, 10
	add r1, r0, r0
.LBB214_3:
	mul r1, r1, r7
	addi r8, r4, 1
	add r1, r5, r1
	add r4, r6, r4
	ldb r4, r4+0
	addi r5, r4, -48
	add r4, r8, r0
	bltu r5, r7, .LBB214_3
.LBB214_4:
	stw r3+%lo(fio_pos), r8
.LBB214_5:
	jalr r0, r31, 0
.Lfunc_end214:
	.size	fio_number, .Lfunc_end214-fio_number
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_fscaled
	.type	.LCPI215_0,@object
.LCPI215_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI215_0, 8
	.type	.LCPI215_1,@object
.LCPI215_1:
	.quad	0x4014000000000000              # double 5
	.size	.LCPI215_1, 8
	.type	.LCPI215_2,@object
.LCPI215_2:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI215_2, 8
	.type	.LCPI215_3,@object
.LCPI215_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI215_3, 8
	.text
	.p2align	2
	.type	fio_fscaled,@function
fio_fscaled:                            # @fio_fscaled
# %bb.0:
	addi sp, sp, -1076
	stw sp+0, lr
	stw sp+1072, r11
	stw sp+1068, r12
	stw sp+1064, r13
	stw sp+1060, r14
	stw sp+1056, r15
	stw sp+1052, r16
	stw sp+1048, r17
	stw sp+1044, r18
	stw sp+1040, r19
	stw sp+1036, r20
	stw sp+1032, r21
	add r12, r7, r0
	add r13, r4, r0
	add r19, r6, r0
	add r18, r5, r0
	add r11, r3, r0
	add r14, r7, r4
	add r3, r5, r0
	add r4, r19, r0
	jal r31, fabs
	lui r20, %hi(.LCPI215_0)
	addi r20, r20, %lo(.LCPI215_0)
	blt r14, r0, .LBB215_5
.LBB215_1:
	lui r5, %hi(.L.str.121)
	addi r5, r5, %lo(.L.str.121)
	addi r3, sp, 8
	addi r4, r0, 1024
	add r6, r14, r0
	add r7, r1, r0
	add r8, r2, r0
	jal r31, snprintf
	addi r3, r0, -11
	add r1, r0, r0
.LBB215_2:
	addi r4, sp, 8
	add r4, r4, r1
	ldb r4, r4+0
	addi r5, r4, -58
	addi r1, r1, 1
	bgtu r5, r3, .LBB215_2
.LBB215_3:
	addi r16, r1, -1
	addi r3, sp, 8
	addi r5, r0, 46
	bne r4, r5, .LBB215_10
.LBB215_4:
	add r14, r16, r3
	add r15, r3, r1
	add r3, r15, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, memmove
	jal r0, .LBB215_10
.LBB215_5:
	lui r5, %hi(.L.str.122)
	addi r5, r5, %lo(.L.str.122)
	addi r3, sp, 8
	addi r4, r0, 1024
	add r6, r1, r0
	add r7, r2, r0
	jal r31, snprintf
	ldw r5, r20+4
	ldw r4, r20+0
	feq.d r1, r18, r4
	bne r1, r0, .LBB215_7
.LBB215_6:
	addi r3, sp, 8
	addi r4, r0, 101
	jal r31, strchr
	addi r3, r1, 1
	jal r31, atoi
	add r16, r1, r14
	addi r3, r0, -2
	bgt r16, r3, .LBB215_39
.LBB215_7:
	lui r4, %hi(.L.str.123)
	addi r4, r4, %lo(.L.str.123)
.LBB215_8:
	addi r3, sp, 8
	jal r31, strcpy
.LBB215_9:
	addi r3, sp, 8
	jal r31, strlen
	sub r16, r1, r14
.LBB215_10:
	addi r3, sp, 8
	jal r31, strlen
	add r3, r16, r13
	ldw r5, r20+4
	ldw r4, r20+0
	flt.d r6, r18, r4
	bne r6, r0, .LBB215_13
.LBB215_11:
	feq.d r6, r18, r4
	xori r6, r6, 1
	bne r6, r0, .LBB215_38
.LBB215_12:
	lui r6, %hi(.LCPI215_3)
	addi r6, r6, %lo(.LCPI215_3)
	ldw r9, r6+4
	ldw r8, r6+0
	fdiv.d r6, r8, r18
	flt.d r4, r6, r4
	xori r5, r4, 1
	add r4, r0, r0
	bne r5, r0, .LBB215_14
.LBB215_13:
	addi r4, r0, 45
	stb r11+0, r4
	addi r4, r0, 1
.LBB215_14:
	addi r5, r3, -1
	xor r6, r5, r1
	slt r5, r5, r1
	sub r5, r0, r5
	and r5, r6, r5
	xor r7, r1, r5
	addi r5, r0, 1
	blt r7, r5, .LBB215_21
.LBB215_15:
	addi r8, r0, 48
	add r6, r0, r0
.LBB215_16:
	addi r9, sp, 8
	add r9, r9, r6
	ldbu r9, r9+0
	bne r9, r8, .LBB215_19
.LBB215_17:
	addi r6, r6, 1
	bne r7, r6, .LBB215_16
.LBB215_18:
	add r6, r7, r0
.LBB215_19:
	ble r3, r0, .LBB215_22
.LBB215_20:
	add r7, r11, r4
	blt r6, r3, .LBB215_23
	jal r0, .LBB215_29
.LBB215_21:
	add r6, r0, r0
	bgt r3, r0, .LBB215_20
.LBB215_22:
	add r7, r11, r4
	addi r4, r4, 1
	addi r8, r0, 48
	stb r7+0, r8
	add r7, r11, r4
	bge r6, r3, .LBB215_29
.LBB215_23:
	addi r8, r0, 1021
	addi r9, r0, 48
	jal r0, .LBB215_26
.LBB215_24:
	addi r4, r4, 1
	stb r7+0, r10
.LBB215_25:
	addi r6, r6, 1
	add r7, r11, r4
	beq r3, r6, .LBB215_29
.LBB215_26:
	bgtu r4, r8, .LBB215_25
.LBB215_27:
	add r10, r9, r0
	bge r6, r1, .LBB215_24
.LBB215_28:
	addi r10, sp, 8
	add r10, r10, r6
	ldbu r10, r10+0
	jal r0, .LBB215_24
.LBB215_29:
	addi r4, r4, 1
	addi r6, r0, 46
	stb r7+0, r6
	add r6, r11, r4
	blt r12, r5, .LBB215_37
.LBB215_30:
	addi r5, r0, 48
	add r7, r3, r12
	addi r8, r0, 1022
	jal r0, .LBB215_33
.LBB215_31:
	addi r4, r4, 1
	stb r6+0, r9
.LBB215_32:
	addi r3, r3, 1
	add r6, r11, r4
	bge r3, r7, .LBB215_37
.LBB215_33:
	bgt r4, r8, .LBB215_32
.LBB215_34:
	add r9, r5, r0
	blt r3, r0, .LBB215_31
.LBB215_35:
	add r9, r5, r0
	bge r3, r1, .LBB215_31
.LBB215_36:
	addi r9, sp, 8
	add r9, r9, r3
	ldbu r9, r9+0
	jal r0, .LBB215_31
.LBB215_37:
	stb r6+0, r0
	ldw r21, sp+1032
	ldw r20, sp+1036
	ldw r19, sp+1040
	ldw r18, sp+1044
	ldw r17, sp+1048
	ldw r16, sp+1052
	ldw r15, sp+1056
	ldw r14, sp+1060
	ldw r13, sp+1064
	ldw r12, sp+1068
	ldw r11, sp+1072
	ldw lr, sp+0
	addi sp, sp, 1076
	jalr r0, r31, 0
.LBB215_38:
	add r4, r0, r0
	jal r0, .LBB215_14
.LBB215_39:
	addi r3, r0, -1
	beq r16, r3, .LBB215_44
.LBB215_40:
	add r21, r1, r0
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	lui r5, %hi(.L.str.125)
	addi r5, r5, %lo(.L.str.125)
	addi r15, sp, 8
	addi r4, r0, 1024
	add r3, r15, r0
	add r6, r16, r0
	add r7, r1, r0
	add r8, r2, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r15, r0
	jal r31, strchr
	add r17, r1, r0
	addi r3, r1, 1
	jal r31, atoi
	add r16, r1, r0
	stb r17+0, r0
	ldbu r1, sp+9
	addi r3, r0, 46
	bne r1, r3, .LBB215_42
.LBB215_41:
	addi r15, r15, 1
	addi r1, sp, 8
	addi r17, r1, 2
	add r3, r17, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r15, r0
	add r4, r17, r0
	jal r31, memmove
.LBB215_42:
	ble r16, r21, .LBB215_9
.LBB215_43:
	lui r4, %hi(.L.str.123)
	addi r4, r4, %lo(.L.str.123)
	addi r3, sp, 8
	jal r31, strcat
	jal r0, .LBB215_9
.LBB215_44:
	lui r3, %hi(.LCPI215_1)
	addi r3, r3, %lo(.LCPI215_1)
	ldw r17, r3+4
	ldw r16, r3+0
	addi r3, r0, 1
	blt r1, r3, .LBB215_47
.LBB215_45:
	lui r3, %hi(.LCPI215_2)
	addi r3, r3, %lo(.LCPI215_2)
	ldw r5, r3+4
	ldw r4, r3+0
.LBB215_46:
	fmul.d r16, r16, r4
	addi r1, r1, -1
	bne r1, r0, .LBB215_46
.LBB215_47:
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	flt.d r1, r16, r4
	lui r3, %hi(.L.str.123)
	addi r3, r3, %lo(.L.str.123)
	lui r4, %hi(.L.str.124)
	addi r4, r4, %lo(.L.str.124)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	jal r0, .LBB215_8
.Lfunc_end215:
	.size	fio_fscaled, .Lfunc_end215-fio_fscaled
                                        # -- End function
	.p2align	2                               # -- Begin function fio_drop_zero
	.type	fio_drop_zero,@function
fio_drop_zero:                          # @fio_drop_zero
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r12, r4, r0
	add r11, r3, r0
	jal r31, strlen
	blt r12, r0, .LBB216_4
.LBB216_1:
	beq r12, r0, .LBB216_3
.LBB216_2:
	addi r3, r12, 1
	bne r1, r3, .LBB216_4
.LBB216_3:
	addi r5, r1, -1
	add r3, r11, r5
	ldb r3, r3+0
	addi r3, r3, -58
	addi r4, r0, -10
	bgeu r3, r4, .LBB216_5
.LBB216_4:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB216_5:
	ldbu r3, r11+0
	addi r4, r0, 43
	beq r3, r4, .LBB216_10
.LBB216_6:
	addi r4, r0, 45
	beq r3, r4, .LBB216_10
.LBB216_7:
	addi r4, r0, 48
	bne r3, r4, .LBB216_4
.LBB216_8:
	ldbu r3, r11+1
	addi r4, r0, 46
	bne r3, r4, .LBB216_4
.LBB216_9:
	addi r4, r11, 1
	add r3, r11, r0
	add r5, r1, r0
	jal r0, .LBB216_13
.LBB216_10:
	ldbu r1, r11+1
	addi r3, r0, 48
	bne r1, r3, .LBB216_4
.LBB216_11:
	ldbu r1, r11+2
	addi r3, r0, 46
	bne r1, r3, .LBB216_4
.LBB216_12:
	addi r3, r11, 1
	addi r4, r11, 2
.LBB216_13:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, memmove
.Lfunc_end216:
	.size	fio_drop_zero, .Lfunc_end216-fio_drop_zero
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_list_real_text
	.type	.LCPI217_0,@object
.LCPI217_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI217_0, 8
	.type	.LCPI217_2,@object
.LCPI217_2:
	.quad	0x3fb999999999999a              # double 0.10000000000000001
	.size	.LCPI217_2, 8
	.type	.LCPI217_3,@object
.LCPI217_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI217_3, 8
	.type	.LCPI217_4,@object
.LCPI217_4:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI217_4, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI217_1,@object
.LCPI217_1:
	.quad	0x41cdcd6500000000              # double 1.0E+9
	.quad	0x4376345785d8a000              # double 1.0E+17
	.size	.LCPI217_1, 16
	.text
	.p2align	2
	.type	fio_list_real_text,@function
fio_list_real_text:                     # @fio_list_real_text
# %bb.0:
	addi sp, sp, -64
	stw sp+0, lr
	stw sp+60, r11
	stw sp+56, r12
	stw sp+52, r13
	stw sp+48, r14
	stw sp+44, r15
	stw sp+40, r16
	stw sp+36, r17
	stw sp+32, r18
	stw sp+28, r19
	stw sp+24, r20
	stw sp+20, r21
	add r15, r6, r0
	add r14, r5, r0
	add r11, r3, r0
	lui r1, %hi(.LCPI217_0)
	addi r1, r1, %lo(.LCPI217_0)
	ldw r17, r1+4
	ldw r16, r1+0
	flt.d r1, r14, r16
	sub r1, r0, r1
	feq.d r3, r14, r14
	and r3, r3, r3
	xori r3, r3, 1
	bne r3, r0, .LBB217_14
.LBB217_1:
	add r12, r4, r0
	fsub.d r4, r14, r14
	feq.d r4, r4, r16
	beq r4, r0, .LBB217_14
.LBB217_2:
	fneg.d r8, r14
	xor r3, r9, r15
	and r3, r3, r1
	xor r5, r15, r3
	xor r3, r8, r14
	and r1, r3, r1
	xor r4, r14, r1
	addi r1, r0, 0
	sne r1, r7, r1
	sub r1, r0, r1
	andi r3, r1, 24
	xori r18, r3, 9
	feq.d r3, r14, r16
	bne r3, r0, .LBB217_5
.LBB217_3:
	lui r3, %hi(.LCPI217_2)
	addi r3, r3, %lo(.LCPI217_2)
	ldw r9, r3+4
	ldw r8, r3+0
	fle.d r3, r8, r4
	xori r3, r3, 1
	bne r3, r0, .LBB217_17
.LBB217_4:
	andi r1, r1, 8
	lui r3, %hi(.LCPI217_1)
	addi r3, r3, %lo(.LCPI217_1)
	add r1, r3, r1
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r4, r8
	xori r1, r1, 1
	bne r1, r0, .LBB217_17
.LBB217_5:
	addi r19, r0, 1
	lui r1, %hi(.LCPI217_3)
	addi r1, r1, %lo(.LCPI217_3)
	ldw r7, r1+4
	ldw r6, r1+0
	fle.d r1, r6, r4
	xori r3, r1, 1
	add r1, r19, r0
	bne r3, r0, .LBB217_8
.LBB217_6:
	lui r1, %hi(.LCPI217_4)
	addi r1, r1, %lo(.LCPI217_4)
	ldw r9, r1+4
	ldw r8, r1+0
	add r20, r4, r0
	add r21, r5, r0
	add r1, r0, r0
.LBB217_7:
	fdiv.d r20, r20, r8
	addi r1, r1, 1
	fle.d r3, r6, r20
	bne r3, r0, .LBB217_7
.LBB217_8:
	flt.d r3, r4, r6
	feq.d r4, r14, r16
	xori r4, r4, 1
	and r20, r4, r3
	sub r3, r0, r20
	and r3, r1, r3
	xor r1, r1, r3
	sub r6, r18, r1
	lui r5, %hi(.L.str.115)
	addi r5, r5, %lo(.L.str.115)
	addi r13, sp, 4
	addi r4, r0, 16
	add r3, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r12, r0
	add r5, r13, r0
	add r6, r14, r0
	add r7, r15, r0
	jal r31, snprintf
	bne r20, r19, .LBB217_11
.LBB217_9:
	flt.d r13, r14, r16
	add r3, r11, r0
	jal r31, strlen
	add r3, r13, r18
	addi r3, r3, 2
	bleu r1, r3, .LBB217_11
.LBB217_10:
	add r1, r11, r3
	stb r1+0, r0
.LBB217_11:
	addi r4, r0, 46
	add r3, r11, r0
	jal r31, strchr
	add r3, r1, r0
	addi r1, r0, 1
	bne r3, r0, .LBB217_16
.LBB217_12:
	add r13, r1, r0
	add r3, r11, r0
	jal r31, strlen
	addi r1, r1, 1
	bgeu r1, r12, .LBB217_21
.LBB217_13:
	lui r4, %hi(.L.str.116)
	addi r4, r4, %lo(.L.str.116)
	add r3, r11, r0
	jal r31, strcat
	add r1, r13, r0
	jal r0, .LBB217_16
.LBB217_14:
	lui r4, %hi(.L.str.113)
	addi r4, r4, %lo(.L.str.113)
	lui r5, %hi(.L.str.126)
	addi r5, r5, %lo(.L.str.126)
	xor r5, r5, r4
	and r1, r5, r1
	xor r1, r4, r1
	lui r4, %hi(.L.str.112)
	addi r4, r4, %lo(.L.str.112)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r4, r1, r3
	add r3, r11, r0
	jal r31, strcpy
.LBB217_15:
	add r1, r0, r0
.LBB217_16:
	ldw r21, sp+20
	ldw r20, sp+24
	ldw r19, sp+28
	ldw r18, sp+32
	ldw r17, sp+36
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.LBB217_17:
	addi r6, r18, -1
	lui r5, %hi(.L.str.127)
	addi r5, r5, %lo(.L.str.127)
	addi r13, sp, 4
	addi r4, r0, 16
	add r3, r13, r0
	add r16, r7, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r12, r0
	add r5, r13, r0
	add r6, r14, r0
	add r7, r15, r0
	jal r31, snprintf
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, strchr
	beq r16, r0, .LBB217_15
.LBB217_18:
	add r3, r1, r0
	add r1, r0, r0
	beq r3, r0, .LBB217_16
.LBB217_19:
	addi r11, r3, 2
	add r3, r11, r0
	jal r31, strlen
	addi r3, r0, 2
	bgt r1, r3, .LBB217_15
.LBB217_20:
	addi r3, r0, 3
	sub r12, r3, r1
	add r3, r11, r12
	addi r5, r1, 1
	add r4, r11, r0
	jal r31, memmove
	addi r4, r0, 48
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memset
	jal r0, .LBB217_15
.LBB217_21:
	add r1, r13, r0
	jal r0, .LBB217_16
.Lfunc_end217:
	.size	fio_list_real_text, .Lfunc_end217-fio_list_real_text
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_efmt
	.type	.LCPI218_0,@object
.LCPI218_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI218_0, 8
	.text
	.p2align	2
	.type	fio_efmt,@function
fio_efmt:                               # @fio_efmt
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -84
	stw sp+0, lr
	addi r1, sp, 2047
	stw r1+81, r11
	stw r1+77, r12
	stw r1+73, r13
	stw r1+69, r14
	stw r1+65, r15
	stw r1+61, r16
	stw r1+57, r17
	stw r1+53, r18
	stw r1+49, r19
	stw r1+45, r20
	stw r1+41, r21
	add r11, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	add r14, r3, r0
	lui r1, %hi(fio_scale)
	ldw r1, r1+%lo(fio_scale)
	bgt r4, r0, .LBB218_2
.LBB218_1:
	ble r1, r0, .LBB218_53
.LBB218_2:
	addi r18, r0, 0
	sgt r3, r4, r18
	sub r3, r0, r3
	and r3, r4, r3
	sub r4, r0, r3
	sgt r4, r1, r4
	addi r5, r3, 2
	slt r5, r1, r5
	sub r5, r0, r5
	and r1, r1, r5
	sub r4, r0, r4
	and r19, r1, r4
	sgt r1, r19, r18
	add r4, r19, r3
	xori r5, r4, 1
	addi r17, r0, 1
	sgt r4, r4, r17
	sub r4, r0, r4
	and r4, r5, r4
	xori r4, r4, 1
	addi r4, r4, -1
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r6, r4, r1
	lui r5, %hi(.L.str.127)
	addi r5, r5, %lo(.L.str.127)
	addi r15, sp, 8
	addi r4, r0, 16
	add r3, r15, r0
	jal r31, snprintf
	addi r16, sp, 1048
	addi r4, r0, 1024
	add r3, r16, r0
	add r5, r15, r0
	add r6, r12, r0
	add r7, r13, r0
	jal r31, snprintf
	ldbu r21, sp+1048
	addi r20, r0, 45
	seq r1, r21, r20
	addi r3, r0, 43
	seq r3, r21, r3
	or  r1, r1, r3
	or  r1, r1, r16
	addi r3, r1, 1
	addi r1, r0, 69
	addi r4, r0, 101
	addi r16, r0, 46
	addi r5, r0, 1023
	add r15, r0, r0
	jal r0, .LBB218_4
.LBB218_3:
	addi r3, r3, 1
.LBB218_4:
	ldbu r6, r3+-1
	beq r6, r0, .LBB218_22
.LBB218_5:
	beq r6, r1, .LBB218_10
.LBB218_6:
	beq r6, r4, .LBB218_10
.LBB218_7:
	beq r6, r16, .LBB218_3
.LBB218_8:
	bgt r15, r5, .LBB218_3
.LBB218_9:
	addi r7, sp, 24
	add r7, r7, r15
	stb r7+0, r6
	addi r15, r15, 1
	jal r0, .LBB218_3
.LBB218_10:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	addi r1, r1, 1
	add r4, r14, r0
	bne r21, r20, .LBB218_12
.LBB218_11:
	addi r4, r14, 1
	stb r14+0, r20
.LBB218_12:
	blt r19, r17, .LBB218_17
.LBB218_13:
	blt r15, r17, .LBB218_23
.LBB218_14:
	xor r3, r19, r15
	slt r5, r19, r15
	sub r5, r0, r5
	and r3, r3, r5
	xor r3, r15, r3
	add r5, r0, r0
.LBB218_15:
	add r6, r4, r5
	addi r7, sp, 24
	add r7, r7, r5
	ldbu r7, r7+0
	stb r6+0, r7
	addi r5, r5, 1
	bne r3, r5, .LBB218_15
.LBB218_16:
	add r4, r4, r5
	jal r0, .LBB218_24
.LBB218_17:
	addi r6, r0, 48
	stb r4+0, r6
	addi r7, r4, 2
	stb r4+1, r16
	addi r5, r0, 1015
	beq r19, r0, .LBB218_29
.LBB218_18:
	sub r3, r7, r14
	bgt r3, r5, .LBB218_29
.LBB218_19:
	sub r3, r4, r14
	addi r10, r3, 3
	addi r4, r0, -2
	addi r8, r0, 1016
	add r9, r19, r0
.LBB218_20:
	addi r3, r7, 1
	stb r7+0, r6
	bgt r9, r4, .LBB218_30
.LBB218_21:
	add lr, r10, r0
	addi r9, r9, 1
	addi r10, r10, 1
	add r7, r3, r0
	blt lr, r8, .LBB218_20
	jal r0, .LBB218_30
.LBB218_22:
	add r1, r17, r0
	add r4, r14, r0
	beq r21, r20, .LBB218_11
	jal r0, .LBB218_12
.LBB218_23:
	add r5, r0, r0
.LBB218_24:
	stb r4+0, r16
	addi r3, r4, 1
	bge r5, r15, .LBB218_36
.LBB218_25:
	sub r6, r3, r14
	addi r7, r0, 1015
	bgt r6, r7, .LBB218_36
.LBB218_26:
	sub r4, r4, r14
	addi r6, r4, 2
	addi r4, r0, 1016
.LBB218_27:
	add r7, r6, r0
	addi r6, sp, 24
	add r6, r6, r5
	ldbu r6, r6+0
	stb r3+0, r6
	addi r5, r5, 1
	addi r3, r3, 1
	bge r5, r15, .LBB218_36
.LBB218_28:
	addi r6, r7, 1
	blt r7, r4, .LBB218_27
	jal r0, .LBB218_36
.LBB218_29:
	add r3, r7, r0
.LBB218_30:
	blt r15, r17, .LBB218_36
.LBB218_31:
	sub r4, r3, r14
	bgt r4, r5, .LBB218_36
.LBB218_32:
	addi r4, r4, 1
	addi r5, r0, 1016
	add r6, r0, r0
.LBB218_33:
	add r7, r3, r6
	addi r8, sp, 24
	add r8, r8, r6
	ldbu r8, r8+0
	stb r7+0, r8
	addi r7, r6, 1
	bge r7, r15, .LBB218_35
.LBB218_34:
	add r8, r4, r6
	add r6, r7, r0
	blt r8, r5, .LBB218_33
.LBB218_35:
	add r3, r3, r7
.LBB218_36:
	lui r4, %hi(.LCPI218_0)
	addi r4, r4, %lo(.LCPI218_0)
	ldw r7, r4+4
	ldw r6, r4+0
	feq.d r4, r12, r6
	sub r1, r1, r19
	sub r4, r0, r4
	and r4, r1, r4
	xor r7, r1, r4
	srai r1, r7, 31
	xor r4, r7, r1
	sub r5, r4, r1
	lui r1, %hi(fio_e)
	ldw r1, r1+%lo(fio_e)
	addi r4, r0, 100
	sltu r6, r5, r4
	bne r1, r0, .LBB218_39
.LBB218_37:
	addi r4, r5, -100
	addi r8, r0, 900
	bgeu r4, r8, .LBB218_39
.LBB218_38:
	add r4, r3, r0
	jal r0, .LBB218_40
.LBB218_39:
	addi r4, r3, 1
	stb r3+0, r11
.LBB218_40:
	xori r6, r6, 3
	slt r3, r7, r18
	sub r3, r0, r3
	andi r3, r3, 6
	xori r3, r3, 43
	stb r4+0, r3
	lui r3, 838861
	addi r7, r3, -819
	addi r8, r0, 10
	addi r9, r0, 14
	add r3, r0, r0
.LBB218_41:
	add r10, r3, r0
	mulhu r3, r5, r7
	srli lr, r3, 3
	mul r3, lr, r8
	sub r3, r5, r3
	ori  r11, r3, 48
	addi r3, r10, 1
	addi r13, sp, 2047
	addi r12, r13, 25
	add r12, r12, r10
	stb r12+0, r11
	bltu r5, r8, .LBB218_43
.LBB218_42:
	add r5, lr, r0
	bltu r10, r9, .LBB218_41
.LBB218_43:
	sgt r5, r1, r18
	addi r7, r0, 15
	slt r7, r1, r7
	sub r7, r0, r7
	xori r8, r1, 15
	and r7, r8, r7
	xor r7, r7, r6
	sub r5, r0, r5
	xori r7, r7, 15
	and r5, r7, r5
	xor r5, r6, r5
	addi r7, sp, 2047
	addi r6, r7, 25
	bge r3, r5, .LBB218_47
.LBB218_44:
	add r6, r6, r3
	addi r7, r0, 48
	add r8, r5, r0
.LBB218_45:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r3, r8, .LBB218_45
.LBB218_46:
	add r3, r5, r0
.LBB218_47:
	blt r1, r17, .LBB218_50
.LBB218_48:
	ble r3, r1, .LBB218_50
.LBB218_49:
	lui r1, %hi(fio_eover)
	stb r1+%lo(fio_eover), r17
.LBB218_50:
	addi r1, r4, 1
	addi r5, sp, 2047
	addi r4, r5, 25
	addi r4, r4, -1
.LBB218_51:
	add r5, r3, r0
	addi r3, r3, -1
	add r6, r4, r5
	ldbu r6, r6+0
	stb r1+0, r6
	addi r1, r1, 1
	bgt r5, r17, .LBB218_51
.LBB218_52:
	stb r1+0, r0
	addi r1, sp, 2047
	ldw r21, r1+41
	ldw r20, r1+45
	ldw r19, r1+49
	ldw r18, r1+53
	ldw r17, r1+57
	ldw r16, r1+61
	ldw r15, r1+65
	ldw r14, r1+69
	ldw r13, r1+73
	ldw r12, r1+77
	ldw r11, r1+81
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 85
	jalr r0, r31, 0
.LBB218_53:
	jal r31, fio_flush_line
	lui r4, %hi(.L.str.128)
	addi r4, r4, %lo(.L.str.128)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end218:
	.size	fio_efmt, .Lfunc_end218-fio_efmt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_esn
	.type	.LCPI219_0,@object
.LCPI219_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI219_0, 8
	.text
	.p2align	2
	.type	fio_esn,@function
fio_esn:                                # @fio_esn
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -104
	stw sp+0, lr
	addi r1, sp, 2047
	stw r1+101, r11
	stw r1+97, r12
	stw r1+93, r13
	stw r1+89, r14
	stw r1+85, r15
	stw r1+81, r16
	stw r1+77, r17
	stw r1+73, r18
	stw r1+69, r19
	stw r1+65, r20
	stw r1+61, r21
	stw r1+57, r22
	stw r1+53, r23
	stw r1+49, r24
	stw r1+45, r26
	stw r1+41, r27
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r12, r3, r0
	addi r19, r0, 0
	sgt r1, r4, r19
	sub r1, r0, r1
	and r1, r4, r1
	xori r3, r1, 500
	addi r4, r0, 500
	slt r1, r1, r4
	sub r1, r0, r1
	and r17, r3, r1
	lui r5, %hi(.L.str.129)
	addi r5, r5, %lo(.L.str.129)
	addi r16, sp, 1048
	addi r4, r0, 1024
	add r3, r16, r0
	add r6, r14, r0
	add r7, r15, r0
	jal r31, snprintf
	addi r11, r0, 69
	add r3, r16, r0
	add r4, r11, r0
	jal r31, strchr
	add r16, r0, r0
	lui r3, %hi(.LCPI219_0)
	addi r3, r3, %lo(.LCPI219_0)
	ldw r27, r3+4
	ldw r26, r3+0
	feq.d r3, r14, r26
	bne r3, r0, .LBB219_3
.LBB219_1:
	beq r1, r0, .LBB219_3
.LBB219_2:
	addi r3, r1, 1
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	add r16, r1, r0
.LBB219_3:
	xori r24, r17, 500
	lui r20, 699051
	beq r13, r0, .LBB219_6
.LBB219_4:
	addi r1, r0, -2
	blt r16, r0, .LBB219_7
.LBB219_5:
	addi r3, r20, -1365
	mulhu r3, r16, r3
	and r1, r3, r1
	srli r3, r3, 1
	add r1, r1, r3
	sub r1, r16, r1
	sub r1, r1, r16
	jal r0, .LBB219_8
.LBB219_6:
	addi r21, r0, 1
	jal r0, .LBB219_9
.LBB219_7:
	addi r3, r0, 2
	sub r3, r3, r16
	addi r4, r20, -1365
	mulhu r3, r3, r4
	and r1, r3, r1
	srli r3, r3, 1
	add r1, r1, r3
.LBB219_8:
	add r1, r16, r1
	addi r21, r1, 1
.LBB219_9:
	add r1, r24, r21
	addi r6, r1, -1
	lui r5, %hi(.L.str.127)
	addi r5, r5, %lo(.L.str.127)
	addi r17, sp, 1032
	addi r4, r0, 16
	add r3, r17, r0
	jal r31, snprintf
	addi r18, sp, 1048
	addi r4, r0, 1024
	add r3, r18, r0
	add r5, r17, r0
	add r6, r14, r0
	add r7, r15, r0
	jal r31, snprintf
	ldbu r23, sp+1048
	addi r22, r0, 45
	seq r1, r23, r22
	or  r1, r1, r18
	addi r3, r1, 1
	addi r18, r0, 46
	addi r1, r0, 1022
	add r17, r0, r0
	jal r0, .LBB219_11
.LBB219_10:
	addi r3, r3, 1
.LBB219_11:
	ldbu r4, r3+-1
	beq r4, r0, .LBB219_17
.LBB219_12:
	beq r4, r11, .LBB219_16
.LBB219_13:
	beq r4, r18, .LBB219_10
.LBB219_14:
	bgt r17, r1, .LBB219_10
.LBB219_15:
	addi r5, r17, 1
	addi r6, sp, 8
	add r6, r6, r17
	stb r6+0, r4
	add r17, r5, r0
	jal r0, .LBB219_10
.LBB219_16:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	jal r0, .LBB219_18
.LBB219_17:
	add r1, r0, r0
.LBB219_18:
	feq.d r3, r14, r26
	sub r3, r0, r3
	and r3, r1, r3
	xor r1, r1, r3
	beq r13, r0, .LBB219_29
.LBB219_19:
	beq r1, r16, .LBB219_27
.LBB219_20:
	blt r1, r0, .LBB219_22
.LBB219_21:
	addi r3, r20, -1365
	mulhu r3, r1, r3
	addi r4, r0, -2
	and r4, r3, r4
	srli r3, r3, 1
	add r3, r4, r3
	sub r3, r1, r3
	sub r3, r3, r1
	jal r0, .LBB219_23
.LBB219_22:
	addi r3, r0, 2
	sub r3, r3, r1
	addi r4, r20, -1365
	mulhu r3, r3, r4
	addi r4, r0, -2
	and r4, r3, r4
	srli r3, r3, 1
	add r3, r4, r3
.LBB219_23:
	add r3, r1, r3
	addi r21, r3, 1
	add r3, r21, r24
	xori r4, r3, 1023
	addi r5, r0, 1023
	slt r5, r3, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r4, r4, 1023
	bge r17, r4, .LBB219_26
.LBB219_24:
	addi r5, r0, 48
.LBB219_25:
	add r6, r17, r0
	addi r17, r17, 1
	addi r7, sp, 8
	add r6, r7, r6
	stb r6+0, r5
	bne r4, r17, .LBB219_25
.LBB219_26:
	xor r4, r17, r3
	slt r5, r17, r3
	sub r5, r0, r5
	and r4, r4, r5
	xor r17, r3, r4
.LBB219_27:
	blt r1, r0, .LBB219_57
.LBB219_28:
	addi r3, r20, -1365
	mulhu r1, r1, r3
	addi r3, r0, -2
	and r3, r1, r3
	srli r1, r1, 1
	add r1, r3, r1
.LBB219_29:
	add r5, r12, r0
	bne r23, r22, .LBB219_31
.LBB219_30:
	addi r5, r12, 1
	stb r12+0, r22
.LBB219_31:
	xor r3, r21, r17
	slt r4, r21, r17
	sub r4, r0, r4
	and r3, r3, r4
	xor r6, r17, r3
	add r4, r0, r0
	addi r3, r0, 1
	blt r6, r3, .LBB219_34
.LBB219_32:
	add r7, r5, r4
	addi r8, sp, 8
	add r8, r8, r4
	ldbu r8, r8+0
	stb r7+0, r8
	addi r4, r4, 1
	bne r6, r4, .LBB219_32
.LBB219_33:
	add r5, r5, r4
.LBB219_34:
	stb r5+0, r18
	addi r6, r5, 1
	bge r4, r17, .LBB219_40
.LBB219_35:
	sub r7, r6, r12
	addi r8, r0, 1015
	bgt r7, r8, .LBB219_40
.LBB219_36:
	sub r5, r5, r12
	addi r7, r5, 2
	addi r5, r0, 1016
.LBB219_37:
	add r8, r7, r0
	addi r7, sp, 8
	add r7, r7, r4
	ldbu r7, r7+0
	stb r6+0, r7
	addi r4, r4, 1
	addi r6, r6, 1
	bge r4, r17, .LBB219_39
.LBB219_38:
	addi r7, r8, 1
	blt r8, r5, .LBB219_37
.LBB219_39:
	addi r5, r6, -1
.LBB219_40:
	srai r4, r1, 31
	xor r7, r1, r4
	sub r7, r7, r4
	lui r4, %hi(fio_e)
	ldw r4, r4+%lo(fio_e)
	addi r8, r0, 100
	sltu r8, r7, r8
	bne r4, r0, .LBB219_43
.LBB219_41:
	addi r9, r7, -100
	addi r10, r0, 900
	bgeu r9, r10, .LBB219_43
.LBB219_42:
	add r5, r6, r0
	jal r0, .LBB219_44
.LBB219_43:
	addi r5, r5, 2
	stb r6+0, r11
.LBB219_44:
	xori r6, r8, 3
	slt r1, r1, r19
	sub r1, r0, r1
	andi r1, r1, 6
	xori r1, r1, 43
	stb r5+0, r1
	lui r1, 838861
	addi r8, r1, -819
	addi r9, r0, 10
	addi r10, r0, 14
	add r1, r0, r0
.LBB219_45:
	add lr, r1, r0
	mulhu r1, r7, r8
	srli r11, r1, 3
	mul r1, r11, r9
	sub r1, r7, r1
	ori  r12, r1, 48
	addi r1, lr, 1
	addi r14, sp, 2047
	addi r13, r14, 25
	add r13, r13, lr
	stb r13+0, r12
	bltu r7, r9, .LBB219_47
.LBB219_46:
	add r7, r11, r0
	bltu lr, r10, .LBB219_45
.LBB219_47:
	sgt r7, r4, r19
	addi r8, r0, 15
	slt r8, r4, r8
	sub r8, r0, r8
	xori r9, r4, 15
	and r8, r9, r8
	xor r8, r8, r6
	sub r7, r0, r7
	xori r8, r8, 15
	and r7, r8, r7
	xor r6, r6, r7
	addi r8, sp, 2047
	addi r7, r8, 25
	bge r1, r6, .LBB219_51
.LBB219_48:
	add r7, r7, r1
	addi r8, r0, 48
	add r9, r6, r0
.LBB219_49:
	stb r7+0, r8
	addi r7, r7, 1
	addi r9, r9, -1
	bne r1, r9, .LBB219_49
.LBB219_50:
	add r1, r6, r0
.LBB219_51:
	blt r4, r3, .LBB219_54
.LBB219_52:
	ble r1, r4, .LBB219_54
.LBB219_53:
	lui r4, %hi(fio_eover)
	stb r4+%lo(fio_eover), r3
.LBB219_54:
	addi r4, r5, 1
	addi r6, sp, 2047
	addi r5, r6, 25
	addi r5, r5, -1
.LBB219_55:
	add r6, r1, r0
	addi r1, r1, -1
	add r7, r5, r6
	ldbu r7, r7+0
	stb r4+0, r7
	addi r4, r4, 1
	bgt r6, r3, .LBB219_55
.LBB219_56:
	stb r4+0, r0
	addi r1, sp, 2047
	ldw r27, r1+41
	ldw r26, r1+45
	ldw r24, r1+49
	ldw r23, r1+53
	ldw r22, r1+57
	ldw r21, r1+61
	ldw r20, r1+65
	ldw r19, r1+69
	ldw r18, r1+73
	ldw r17, r1+77
	ldw r16, r1+81
	ldw r15, r1+85
	ldw r14, r1+89
	ldw r13, r1+93
	ldw r12, r1+97
	ldw r11, r1+101
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 105
	jalr r0, r31, 0
.LBB219_57:
	addi r3, r0, 2
	sub r1, r3, r1
	addi r3, r20, -1365
	mulhu r3, r1, r3
	addi r4, r0, -2
	and r4, r3, r4
	srli r3, r3, 1
	add r3, r4, r3
	sub r3, r1, r3
	sub r1, r3, r1
	add r5, r12, r0
	beq r23, r22, .LBB219_30
	jal r0, .LBB219_31
.Lfunc_end219:
	.size	fio_esn, .Lfunc_end219-fio_esn
                                        # -- End function
	.p2align	2                               # -- Begin function fio_list_cplx
	.type	fio_list_cplx,@function
fio_list_cplx:                          # @fio_list_cplx
# %bb.0:
	addi sp, sp, -104
	stw sp+0, lr
	stw sp+100, r11
	stw sp+96, r12
	stw sp+92, r13
	stw sp+88, r14
	stw sp+84, r15
	stw sp+80, r16
	stw sp+76, r17
	stw sp+72, r18
	stw sp+68, r19
	add r11, r7, r0
	add r12, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r15, r3, r0
	addi r3, r0, 32
	jal r31, fio_putc
	lui r16, %hi(fio_len)
	ldw r17, r16+%lo(fio_len)
	addi r3, r0, 40
	jal r31, fio_putc
	addi r3, sp, 4
	addi r4, r0, 64
	add r5, r15, r0
	add r6, r14, r0
	add r7, r11, r0
	jal r31, fio_list_real_text
	ldbu r1, sp+4
	beq r1, r0, .LBB220_3
.LBB220_1:
	addi r3, sp, 4
	addi r14, r3, 1
.LBB220_2:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r14+0
	addi r14, r14, 1
	bne r1, r0, .LBB220_2
.LBB220_3:
	addi r3, r0, 44
	jal r31, fio_putc
	addi r3, sp, 4
	addi r4, r0, 64
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, fio_list_real_text
	ldbu r1, sp+4
	beq r1, r0, .LBB220_6
.LBB220_4:
	addi r3, sp, 4
	addi r12, r3, 1
.LBB220_5:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r12+0
	addi r12, r12, 1
	bne r1, r0, .LBB220_5
.LBB220_6:
	addi r3, r0, 41
	jal r31, fio_putc
	ldw r1, r16+%lo(fio_len)
	sub r12, r1, r17
	addi r3, r0, 0
	seq r3, r11, r3
	sub r3, r0, r3
	andi r3, r3, 22
	xori r3, r3, 53
	sub r11, r3, r12
	addi r3, r0, 1
	blt r11, r3, .LBB220_15
.LBB220_7:
	add r1, r11, r1
	lui r19, %hi(fio_linecap)
	ldw r13, r19+%lo(fio_linecap)
	lui r18, %hi(fio_line)
	blt r1, r13, .LBB220_14
.LBB220_8:
	addi r14, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB220_9:
	sgt r4, r13, r3
	slli r5, r13, 1
	xor r6, r14, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r13, r5, r4
	ble r13, r1, .LBB220_9
.LBB220_10:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB220_16
.LBB220_11:
	add r15, r1, r0
	ldw r4, r18+%lo(fio_line)
	ldw r5, r19+%lo(fio_linecap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_line)
	lui r1, %hi(fio_line0)
	addi r1, r1, %lo(fio_line0)
	beq r3, r1, .LBB220_13
.LBB220_12:
	jal r31, free
.LBB220_13:
	stw r18+%lo(fio_line), r15
	stw r19+%lo(fio_linecap), r13
.LBB220_14:
	ldw r1, r18+%lo(fio_line)
	add r4, r1, r17
	add r3, r4, r11
	add r5, r12, r0
	jal r31, memmove
	ldw r1, r18+%lo(fio_line)
	add r3, r1, r17
	addi r4, r0, 32
	add r5, r11, r0
	jal r31, memset
	ldw r1, r16+%lo(fio_len)
	add r1, r1, r11
	stw r16+%lo(fio_len), r1
.LBB220_15:
	ldw r1, r16+%lo(fio_len)
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r1
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	ldw r19, sp+68
	ldw r18, sp+72
	ldw r17, sp+76
	ldw r16, sp+80
	ldw r15, sp+84
	ldw r14, sp+88
	ldw r13, sp+92
	ldw r12, sp+96
	ldw r11, sp+100
	ldw lr, sp+0
	addi sp, sp, 104
	jalr r0, r31, 0
.LBB220_16:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r14, r0
	jal r31, fio_die
.Lfunc_end220:
	.size	fio_list_cplx, .Lfunc_end220-fio_list_cplx
                                        # -- End function
	.p2align	2                               # -- Begin function fio_in_base
	.type	fio_in_base,@function
fio_in_base:                            # @fio_in_base
# %bb.0:
	addi sp, sp, -1072
	stw sp+0, lr
	stw sp+1068, r11
	stw sp+1064, r12
	stw sp+1060, r13
	stw sp+1056, r14
	stw sp+1052, r15
	stw sp+1048, r16
	stw sp+1044, r17
	stw sp+1040, r18
	stw sp+1036, r19
	stw sp+1032, r20
	add r12, r5, r0
	add r11, r4, r0
	add r4, r3, r0
	addi r3, sp, 8
	jal r31, fio_field_in
	ldbu r1, sp+8
	beq r1, r0, .LBB221_7
.LBB221_1:
	addi r3, r0, 8
	seq r3, r12, r3
	sub r13, r0, r3
	addi r14, r0, -1
	addi r3, sp, 8
	addi r15, r3, 1
	addi r16, r0, 32
	addi r17, r0, 10
	addi r18, r0, 6
	add r12, r0, r0
	add r19, r0, r0
	jal r0, .LBB221_3
.LBB221_2:
	ldbu r1, r15+0
	addi r15, r15, 1
	beq r1, r0, .LBB221_8
.LBB221_3:
	andi r3, r1, 255
	jal r31, toupper
	beq r1, r16, .LBB221_2
.LBB221_4:
	addi r3, r1, -48
	sltu r4, r3, r17
	addi r5, r1, -65
	sltu r5, r5, r18
	addi r1, r1, -55
	sub r5, r0, r5
	xori r1, r1, 99
	and r1, r1, r5
	xori r1, r1, 99
	xor r3, r3, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r20, r1, r3
	bge r20, r11, .LBB221_10
.LBB221_5:
	sub r3, r14, r20
	sltu r1, r14, r20
	sub r4, r13, r1
	add r5, r11, r0
	add r6, r0, r0
	jal r31, __udivdi3
	sleu r3, r19, r2
	sleu r1, r12, r1
	xor r1, r1, r3
	seq r4, r19, r2
	and r1, r1, r4
	xor r1, r3, r1
	beq r1, r0, .LBB221_9
.LBB221_6:
	mulhu r1, r12, r11
	mul r3, r19, r11
	mul r4, r12, r11
	add r12, r4, r20
	sltu r4, r12, r4
	add r1, r1, r3
	add r19, r1, r4
	jal r0, .LBB221_2
.LBB221_7:
	add r12, r0, r0
	add r19, r0, r0
.LBB221_8:
	add r1, r12, r0
	add r2, r19, r0
	ldw r20, sp+1032
	ldw r19, sp+1036
	ldw r18, sp+1040
	ldw r17, sp+1044
	ldw r16, sp+1048
	ldw r15, sp+1052
	ldw r14, sp+1056
	ldw r13, sp+1060
	ldw r12, sp+1064
	ldw r11, sp+1068
	ldw lr, sp+0
	addi sp, sp, 1072
	jalr r0, r31, 0
.LBB221_9:
	lui r4, %hi(.L.str.138)
	addi r4, r4, %lo(.L.str.138)
	addi r3, r0, 2
	addi r5, sp, 8
	jal r31, fio_die
.LBB221_10:
	ldb r5, r15+-1
	lui r4, %hi(.L.str.137)
	addi r4, r4, %lo(.L.str.137)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end221:
	.size	fio_in_base, .Lfunc_end221-fio_in_base
                                        # -- End function
	.p2align	2                               # -- Begin function fio_list_tok
	.type	fio_list_tok,@function
fio_list_tok:                           # @fio_list_tok
# %bb.0:
	addi sp, sp, -76
	stw sp+0, lr
	stw sp+72, r11
	stw sp+68, r12
	stw sp+64, r13
	stw sp+60, r14
	stw sp+56, r15
	stw sp+52, r16
	stw sp+48, r17
	stw sp+44, r18
	stw sp+40, r19
	stw sp+36, r20
	stw sp+32, r21
	stw sp+28, r22
	stw sp+24, r23
	stw sp+20, r24
	stw sp+16, r25
	stw sp+12, r26
	stw sp+8, r27
	stw sp+4, r28
	lui r19, %hi(fio_l_nulls)
	ldw r1, r19+%lo(fio_l_nulls)
	addi r12, r0, 1
	blt r1, r12, .LBB222_2
.LBB222_1:
	addi r1, r1, -1
	stw r19+%lo(fio_l_nulls), r1
	addi r11, r0, 2
	jal r0, .LBB222_5
.LBB222_2:
	lui r20, %hi(fio_l_pending)
	ldw r1, r20+%lo(fio_l_pending)
	blt r1, r12, .LBB222_6
.LBB222_3:
	addi r1, r1, -1
	stw r20+%lo(fio_l_pending), r1
	lui r1, %hi(fio_l_rep)
	addi r3, r0, 1
	stb r1+%lo(fio_l_rep), r3
.LBB222_4:
	add r11, r0, r0
.LBB222_5:
	add r1, r11, r0
	ldw r28, sp+4
	ldw r27, sp+8
	ldw r26, sp+12
	ldw r25, sp+16
	ldw r24, sp+20
	ldw r23, sp+24
	ldw r22, sp+28
	ldw r21, sp+32
	ldw r20, sp+36
	ldw r19, sp+40
	ldw r18, sp+44
	ldw r17, sp+48
	ldw r16, sp+52
	ldw r15, sp+56
	ldw r14, sp+60
	ldw r13, sp+64
	ldw r12, sp+68
	ldw r11, sp+72
	ldw lr, sp+0
	addi sp, sp, 76
	jalr r0, r31, 0
.LBB222_6:
	lui r1, %hi(fio_l_rep)
	stb r1+%lo(fio_l_rep), r0
	lui r16, %hi(fio_rpos)
	lui r17, %hi(fio_rlen)
	lui r18, %hi(fio_rec)
	addi r21, r0, 38
	lui r13, %hi(.LJTI222_0)
	addi r13, r13, %lo(.LJTI222_0)
	lui r15, %hi(fio_l_after)
	addi r11, r0, 2
	jal r0, .LBB222_8
.LBB222_7:
	jal r31, fio_getrec
	bne r1, r0, .LBB222_70
.LBB222_8:
	ldw r6, r16+%lo(fio_rpos)
	ldw r5, r17+%lo(fio_rlen)
	bge r6, r5, .LBB222_7
.LBB222_9:
	ldw r4, r18+%lo(fio_rec)
	add r1, r4, r6
	ldbu r3, r1+0
	addi r1, r3, -9
	bgtu r1, r21, .LBB222_14
.LBB222_10:
	slli r1, r1, 2
	add r1, r13, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB222_11:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	jal r0, .LBB222_8
.LBB222_12:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	ldbu r1, r15+%lo(fio_l_after)
	bne r1, r12, .LBB222_5
.LBB222_13:
	stb r15+%lo(fio_l_after), r0
	jal r0, .LBB222_8
.LBB222_14:
	lui r1, %hi(fio_l_quoted)
	stb r1+%lo(fio_l_quoted), r0
	add r8, r6, r0
	add r7, r0, r0
	bge r6, r5, .LBB222_19
.LBB222_15:
	addi r9, r0, 9
	lui r7, 24414
	addi r10, r7, 256
	addi lr, r0, 10
	add r7, r0, r0
	add r8, r6, r0
.LBB222_16:
	add r12, r4, r8
	ldb r12, r12+0
	addi r12, r12, -48
	bgtu r12, r9, .LBB222_19
.LBB222_17:
	slt r13, r7, r10
	mul r14, r7, lr
	add r12, r12, r14
	xor r12, r12, r7
	sub r13, r0, r13
	and r12, r12, r13
	xor r7, r7, r12
	addi r8, r8, 1
	bne r5, r8, .LBB222_16
.LBB222_18:
	add r8, r5, r0
.LBB222_19:
	ble r8, r6, .LBB222_26
.LBB222_20:
	addi r6, r8, 1
	bge r6, r5, .LBB222_26
.LBB222_21:
	add r5, r4, r8
	ldbu r5, r5+0
	addi r8, r0, 42
	bne r5, r8, .LBB222_26
.LBB222_22:
	add r4, r4, r6
	ldbu r4, r4+0
	addi r5, r0, 39
	beq r4, r5, .LBB222_24
.LBB222_23:
	addi r5, r0, 34
	bne r4, r5, .LBB222_26
.LBB222_24:
	beq r7, r0, .LBB222_73
.LBB222_25:
	addi r3, r7, -1
	stw r20+%lo(fio_l_pending), r3
	stw r16+%lo(fio_rpos), r6
	ldw r3, r18+%lo(fio_rec)
	add r3, r3, r6
	ldbu r3, r3+0
.LBB222_26:
	andi r14, r3, 255
	addi r3, r0, 34
	beq r14, r3, .LBB222_28
.LBB222_27:
	addi r3, r0, 39
	bne r14, r3, .LBB222_46
.LBB222_28:
	addi r19, r0, 1
	stb r1+%lo(fio_l_quoted), r19
	ldw r1, r16+%lo(fio_rpos)
	addi r1, r1, 1
	stw r16+%lo(fio_rpos), r1
	lui r21, %hi(fio_ltokcap)
	lui r20, %hi(fio_ltok)
	lui r1, 262144
	addi r22, r1, -1
	lui r23, %hi(fio_ltok0)
	addi r23, r23, %lo(fio_ltok0)
	add r1, r0, r0
	jal r0, .LBB222_31
.LBB222_29:
	stw r20+%lo(fio_ltok), r13
	stw r21+%lo(fio_ltokcap), r11
.LBB222_30:
	ldw r3, r20+%lo(fio_ltok)
	addi r1, r24, 1
	add r3, r3, r24
	stb r3+0, r25
.LBB222_31:
	add r24, r1, r0
.LBB222_32:
	ldw r1, r16+%lo(fio_rpos)
	ldw r3, r17+%lo(fio_rlen)
	blt r1, r3, .LBB222_34
.LBB222_33:
	jal r31, fio_getrec
	beq r1, r0, .LBB222_32
	jal r0, .LBB222_70
.LBB222_34:
	ldw r4, r18+%lo(fio_rec)
	addi r5, r1, 1
	stw r16+%lo(fio_rpos), r5
	add r6, r4, r1
	ldbu r25, r6+0
	bne r25, r14, .LBB222_38
.LBB222_35:
	bge r5, r3, .LBB222_45
.LBB222_36:
	add r3, r4, r5
	ldbu r3, r3+0
	bne r3, r14, .LBB222_45
.LBB222_37:
	addi r1, r1, 2
	stw r16+%lo(fio_rpos), r1
.LBB222_38:
	ldw r11, r21+%lo(fio_ltokcap)
	addi r1, r11, -1
	blt r24, r1, .LBB222_30
.LBB222_39:
	addi r12, r24, 2
	ble r12, r11, .LBB222_30
.LBB222_40:
	sgt r1, r11, r22
	slli r3, r11, 1
	xor r4, r12, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r11, r3, r1
	blt r11, r12, .LBB222_40
.LBB222_41:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB222_71
.LBB222_42:
	add r13, r1, r0
	ldw r4, r20+%lo(fio_ltok)
	ldw r5, r21+%lo(fio_ltokcap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r20+%lo(fio_ltok)
	beq r3, r23, .LBB222_29
.LBB222_43:
	jal r31, free
	jal r0, .LBB222_29
.LBB222_44:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	add r11, r12, r0
	jal r0, .LBB222_5
.LBB222_45:
	ldw r1, r20+%lo(fio_ltok)
	add r1, r1, r24
	stb r1+0, r0
	stb r15+%lo(fio_l_after), r19
	jal r0, .LBB222_4
.LBB222_46:
	ldw r1, r16+%lo(fio_rpos)
	ldw r3, r17+%lo(fio_rlen)
	lui r22, %hi(fio_ltok)
	bge r1, r3, .LBB222_58
.LBB222_47:
	lui r23, %hi(fio_ltokcap)
	lui r3, 262144
	addi r24, r3, -1
	lui r25, %hi(fio_ltok0)
	addi r25, r25, %lo(fio_ltok0)
	lui r26, %hi(.LJTI222_1)
	addi r26, r26, %lo(.LJTI222_1)
	add r4, r0, r0
	jal r0, .LBB222_50
.LBB222_48:
	stw r22+%lo(fio_ltok), r14
	stw r23+%lo(fio_ltokcap), r12
.LBB222_49:
	ldw r1, r22+%lo(fio_ltok)
	addi r4, r27, 1
	add r1, r1, r27
	stb r1+0, r28
	ldw r1, r16+%lo(fio_rpos)
	addi r1, r1, 1
	stw r16+%lo(fio_rpos), r1
	ldw r3, r17+%lo(fio_rlen)
	bge r1, r3, .LBB222_59
.LBB222_50:
	add r27, r4, r0
	ldw r3, r18+%lo(fio_rec)
	add r1, r3, r1
	ldbu r28, r1+0
	addi r1, r28, -9
	bgtu r1, r21, .LBB222_52
.LBB222_51:
	slli r1, r1, 2
	add r1, r26, r1
	ldw r1, r1+0
	add r4, r27, r0
	jalr r0, r1, 0
.LBB222_52:
	ldw r12, r23+%lo(fio_ltokcap)
	addi r1, r12, -1
	blt r27, r1, .LBB222_49
.LBB222_53:
	addi r13, r27, 2
	ble r13, r12, .LBB222_49
.LBB222_54:
	sgt r1, r12, r24
	slli r3, r12, 1
	xor r4, r13, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r12, r3, r1
	blt r12, r13, .LBB222_54
.LBB222_55:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB222_72
.LBB222_56:
	add r14, r1, r0
	ldw r4, r22+%lo(fio_ltok)
	ldw r5, r23+%lo(fio_ltokcap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r22+%lo(fio_ltok)
	beq r3, r25, .LBB222_48
.LBB222_57:
	jal r31, free
	jal r0, .LBB222_48
.LBB222_58:
	add r4, r0, r0
.LBB222_59:
	ldw r3, r22+%lo(fio_ltok)
	add r1, r3, r4
	stb r1+0, r0
	addi r1, r0, 1
	stb r15+%lo(fio_l_after), r1
	addi r4, r0, -11
	add r13, r0, r0
.LBB222_60:
	add r5, r3, r13
	ldb r5, r5+0
	addi r6, r5, -58
	addi r13, r13, 1
	bgtu r6, r4, .LBB222_60
.LBB222_61:
	beq r13, r1, .LBB222_4
.LBB222_62:
	addi r1, r0, 42
	bne r5, r1, .LBB222_4
.LBB222_63:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	beq r1, r0, .LBB222_73
.LBB222_64:
	ldw r12, r22+%lo(fio_ltok)
	add r13, r12, r13
	ldbu r14, r13+0
	beq r14, r0, .LBB222_68
.LBB222_65:
	addi r3, r0, 2
	blt r1, r3, .LBB222_67
.LBB222_66:
	addi r1, r1, -1
	stw r20+%lo(fio_l_pending), r1
.LBB222_67:
	add r3, r13, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r13, r0
	jal r31, memmove
	jal r0, .LBB222_69
.LBB222_68:
	addi r1, r1, -1
	stw r19+%lo(fio_l_nulls), r1
.LBB222_69:
	bne r14, r0, .LBB222_4
	jal r0, .LBB222_5
.LBB222_70:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 1
	jal r31, fio_die
.LBB222_71:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.LBB222_72:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB222_73:
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end222:
	.size	fio_list_tok, .Lfunc_end222-fio_list_tok
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI222_0,@object
.LJTI222_0:
	.word	.LBB222_11
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_11
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_12
	.word	.LBB222_14
	.word	.LBB222_14
	.word	.LBB222_44
	.size	.LJTI222_0, 156
	.type	.LJTI222_1,@object
.LJTI222_1:
	.word	.LBB222_59
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_59
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_59
	.word	.LBB222_52
	.word	.LBB222_52
	.word	.LBB222_59
	.size	.LJTI222_1, 156
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function fio_field_in
	.type	fio_field_in,@function
fio_field_in:                           # @fio_field_in
# %bb.0:
	addi sp, sp, -44
	stw sp+0, lr
	stw sp+40, r11
	stw sp+36, r12
	stw sp+32, r13
	stw sp+28, r14
	stw sp+24, r15
	stw sp+20, r16
	stw sp+16, r17
	stw sp+12, r18
	stw sp+8, r19
	stw sp+4, r20
	addi r5, r0, 1
	lui r1, %hi(fio_rpos)
	lui r6, %hi(fio_rlen)
	blt r4, r5, .LBB223_14
.LBB223_1:
	ldw r7, r1+%lo(fio_rpos)
	ldw r8, r6+%lo(fio_rlen)
	lui r9, %hi(fio_bz)
	ldw r10, r9+%lo(fio_bz)
	lui r9, %hi(fio_rec)
	ldw r9, r9+%lo(fio_rec)
	add lr, r9, r7
	addi r11, r0, 32
	addi r12, r0, 9
	addi r13, r0, 48
	addi r14, r0, 1023
	addi r15, r0, 44
	addi r16, r0, 1022
	add r18, r0, r0
	add r9, r0, r0
	add r17, r0, r0
	jal r0, .LBB223_5
.LBB223_2:
	addi r18, r9, 1
	add r9, r3, r9
	stb r9+0, r19
	add r9, r18, r0
.LBB223_3:
	add r18, r5, r0
.LBB223_4:
	addi r17, r17, 1
	beq r4, r17, .LBB223_16
.LBB223_5:
	add r20, r7, r17
	add r19, r11, r0
	bge r20, r8, .LBB223_7
.LBB223_6:
	add r19, lr, r17
	ldb r19, r19+0
.LBB223_7:
	beq r19, r12, .LBB223_11
.LBB223_8:
	beq r19, r11, .LBB223_11
.LBB223_9:
	beq r19, r15, .LBB223_15
.LBB223_10:
	ble r9, r16, .LBB223_2
	jal r0, .LBB223_3
.LBB223_11:
	beq r10, r0, .LBB223_4
.LBB223_12:
	beq r18, r0, .LBB223_4
.LBB223_13:
	add r19, r13, r0
	blt r9, r14, .LBB223_2
	jal r0, .LBB223_4
.LBB223_14:
	add r9, r0, r0
	jal r0, .LBB223_16
.LBB223_15:
	addi r4, r17, 1
.LBB223_16:
	add r3, r3, r9
	stb r3+0, r0
	lui r3, %hi(fio_noadv)
	ldw r3, r3+%lo(fio_noadv)
	beq r3, r0, .LBB223_20
.LBB223_17:
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	andi r3, r3, 1
	beq r3, r0, .LBB223_20
.LBB223_18:
	ldw r3, r6+%lo(fio_rlen)
	ldw r6, r1+%lo(fio_rpos)
	sub r3, r3, r6
	addi r6, r0, 0
	sgt r6, r3, r6
	sub r6, r0, r6
	and r3, r3, r6
	xor r6, r4, r3
	slt r7, r4, r3
	sub r7, r0, r7
	and r6, r6, r7
	xor r6, r3, r6
	lui r7, %hi(fio_size)
	ldw r8, r7+%lo(fio_size)
	add r6, r6, r8
	stw r7+%lo(fio_size), r6
	ble r4, r3, .LBB223_20
.LBB223_19:
	lui r3, %hi(fio_eor)
	stb r3+%lo(fio_eor), r5
.LBB223_20:
	ldw r3, r1+%lo(fio_rpos)
	add r3, r3, r4
	stw r1+%lo(fio_rpos), r3
	ldw r20, sp+4
	ldw r19, sp+8
	ldw r18, sp+12
	ldw r17, sp+16
	ldw r16, sp+20
	ldw r15, sp+24
	ldw r14, sp+28
	ldw r13, sp+32
	ldw r12, sp+36
	ldw r11, sp+40
	ldw lr, sp+0
	addi sp, sp, 44
	jalr r0, r31, 0
.Lfunc_end223:
	.size	fio_field_in, .Lfunc_end223-fio_field_in
                                        # -- End function
	.p2align	2                               # -- Begin function fio_list_real
	.type	fio_list_real,@function
fio_list_real:                          # @fio_list_real
# %bb.0:
	addi sp, sp, -1060
	stw sp+0, lr
	stw sp+1056, r11
	stw sp+1052, r12
	stw sp+1048, r13
	stw sp+1044, r14
	stw sp+1040, r15
	lui r1, %hi(fio_l_quoted)
	ldbu r1, r1+%lo(fio_l_quoted)
	lui r13, %hi(fio_ltok)
	bne r1, r0, .LBB224_21
.LBB224_1:
	ldw r3, r13+%lo(fio_ltok)
	jal r31, strlen
	addi r3, r0, 1023
	bgtu r1, r3, .LBB224_21
.LBB224_2:
	ldw r1, r13+%lo(fio_ltok)
	addi r3, r0, 9
	addi r4, r0, 32
	addi r5, r0, 68
	addi r6, r0, 81
	add r7, r0, r0
	jal r0, .LBB224_4
.LBB224_3:
	addi r1, r1, 1
.LBB224_4:
	ldbu r8, r1+0
	beq r8, r3, .LBB224_3
.LBB224_5:
	beq r8, r4, .LBB224_3
.LBB224_6:
	beq r8, r0, .LBB224_8
.LBB224_7:
	andi r9, r8, 223
	seq r10, r9, r5
	seq r9, r9, r6
	sub r10, r0, r10
	sub r9, r0, r9
	xori lr, r8, 69
	and r9, lr, r9
	xor r8, r8, r9
	xori r9, r8, 69
	and r9, r9, r10
	xor r8, r8, r9
	addi r9, r7, 1
	addi r10, sp, 15
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
	jal r0, .LBB224_3
.LBB224_8:
	addi r1, sp, 15
	add r1, r1, r7
	stb r1+0, r0
	lui r14, %hi(fio_rd_single)
	ldbu r1, r14+%lo(fio_rd_single)
	addi r3, sp, 15
	addi r4, sp, 8
	addi r15, r0, 1
	bne r1, r15, .LBB224_10
.LBB224_9:
	jal r31, strtof
	fcvt.d.s r4, r1
	jal r0, .LBB224_11
.LBB224_10:
	jal r31, strtod
	add r4, r1, r0
	add r5, r2, r0
.LBB224_11:
	ldw r11, sp+8
	addi r1, sp, 15
	beq r11, r1, .LBB224_18
.LBB224_12:
	ldbu r1, r11+0
	addi r3, r0, 45
	beq r1, r3, .LBB224_14
.LBB224_13:
	addi r3, r0, 43
	bne r1, r3, .LBB224_18
.LBB224_14:
	ldb r1, r11+1
	addi r1, r1, -58
	addi r3, r0, -10
	bltu r1, r3, .LBB224_18
.LBB224_15:
	addi r12, r11, 1
	add r3, r11, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r11, r0
	jal r31, memmove
	ldw r1, sp+8
	addi r3, r0, 69
	stb r1+0, r3
	ldbu r1, r14+%lo(fio_rd_single)
	bne r1, r15, .LBB224_17
.LBB224_16:
	addi r3, sp, 15
	addi r4, sp, 8
	jal r31, strtof
	fcvt.d.s r4, r1
	jal r0, .LBB224_18
.LBB224_17:
	addi r3, sp, 15
	addi r4, sp, 8
	jal r31, strtod
	add r4, r1, r0
	add r5, r2, r0
.LBB224_18:
	ldw r1, sp+8
	addi r3, sp, 15
	beq r1, r3, .LBB224_21
.LBB224_19:
	ldbu r1, r1+0
	bne r1, r0, .LBB224_21
.LBB224_20:
	add r1, r4, r0
	add r2, r5, r0
	ldw r15, sp+1040
	ldw r14, sp+1044
	ldw r13, sp+1048
	ldw r12, sp+1052
	ldw r11, sp+1056
	ldw lr, sp+0
	addi sp, sp, 1060
	jalr r0, r31, 0
.LBB224_21:
	ldw r5, r13+%lo(fio_ltok)
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end224:
	.size	fio_list_real, .Lfunc_end224-fio_list_real
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_in_real
	.type	.LCPI225_0,@object
.LCPI225_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI225_0, 8
	.type	.LCPI225_1,@object
.LCPI225_1:
	.quad	0x7ff0000000000000              # double +Inf
	.size	.LCPI225_1, 8
	.type	.LCPI225_2,@object
.LCPI225_2:
	.quad	0xfff0000000000000              # double -Inf
	.size	.LCPI225_2, 8
	.text
	.p2align	2
	.type	fio_in_real,@function
fio_in_real:                            # @fio_in_real
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -1092
	stw sp+0, lr
	addi r1, sp, 2047
	stw r1+1089, r11
	stw r1+1085, r12
	stw r1+1081, r13
	stw r1+1077, r14
	stw r1+1073, r15
	stw r1+1069, r16
	stw r1+1065, r17
	stw r1+1061, r18
	stw r1+1057, r19
	stw r1+1053, r20
	stw r1+1049, r21
	add r11, r4, r0
	add r4, r3, r0
	addi r3, r1, 25
	jal r31, fio_field_in
	addi r1, sp, 2047
	ldbu r3, r1+25
	addi r12, sp, 8
	lui r1, %hi(.LCPI225_0)
	addi r1, r1, %lo(.LCPI225_0)
	ldw r15, r1+4
	ldw r14, r1+0
	beq r3, r0, .LBB225_8
.LBB225_1:
	addi r4, sp, 2047
	addi r1, r4, 25
	addi r13, r0, 45
	beq r3, r13, .LBB225_9
.LBB225_2:
	lui r4, %hi(.LCPI225_1)
	addi r4, r4, %lo(.LCPI225_1)
	ldw r17, r4+4
	ldw r16, r4+0
	addi r4, r0, 43
	bne r3, r4, .LBB225_4
.LBB225_3:
	addi r3, sp, 2047
	addi r1, r3, 25
	addi r1, r1, 1
.LBB225_4:
	ldbu r3, r1+0
	beq r3, r0, .LBB225_10
.LBB225_5:
	addi r18, r1, 1
	addi r19, r0, 14
	add r1, r0, r0
.LBB225_6:
	add r20, r1, r0
	andi r3, r3, 255
	jal r31, toupper
	addi r3, sp, 1048
	add r3, r3, r20
	stb r3+0, r1
	addi r1, r20, 1
	add r3, r18, r20
	ldbu r3, r3+0
	beq r3, r0, .LBB225_11
.LBB225_7:
	bltu r20, r19, .LBB225_6
	jal r0, .LBB225_11
.LBB225_8:
	add r16, r14, r0
	add r17, r15, r0
	jal r0, .LBB225_74
.LBB225_9:
	addi r3, sp, 2047
	addi r1, r3, 25
	addi r1, r1, 1
	lui r3, %hi(.LCPI225_2)
	addi r3, r3, %lo(.LCPI225_2)
	ldw r17, r3+4
	ldw r16, r3+0
	ldbu r3, r1+0
	bne r3, r0, .LBB225_5
.LBB225_10:
	add r1, r0, r0
.LBB225_11:
	addi r3, sp, 1048
	add r1, r3, r1
	stb r1+0, r0
	lui r4, %hi(.L.str.141)
	addi r4, r4, %lo(.L.str.141)
	jal r31, strcmp
	beq r1, r0, .LBB225_18
.LBB225_12:
	lui r4, %hi(.L.str.142)
	addi r4, r4, %lo(.L.str.142)
	addi r3, sp, 1048
	jal r31, strcmp
	beq r1, r0, .LBB225_18
.LBB225_13:
	lui r4, %hi(.L.str.143)
	addi r4, r4, %lo(.L.str.143)
	addi r3, sp, 1048
	addi r5, r0, 3
	jal r31, strncmp
	addi r3, r0, 1
	beq r1, r0, .LBB225_15
.LBB225_14:
                                        # implicit-def: $r16_r17
	jal r0, .LBB225_19
.LBB225_15:
	ldbu r1, sp+1051
	addi r4, r0, 40
	beq r1, r4, .LBB225_17
.LBB225_16:
                                        # implicit-def: $r16_r17
	bne r1, r0, .LBB225_19
.LBB225_17:
	lui r3, %hi(.L.str.69)
	addi r3, r3, %lo(.L.str.69)
	jal r31, nan
	add r16, r1, r0
	add r17, r2, r0
.LBB225_18:
	add r3, r0, r0
.LBB225_19:
	beq r3, r0, .LBB225_74
.LBB225_20:
	addi r3, sp, 2047
	ldbu r1, r3+25
	addi r4, r0, 1
	addi r6, r0, 43
	beq r1, r6, .LBB225_23
.LBB225_21:
	bne r1, r13, .LBB225_24
.LBB225_22:
	addi r5, r0, 1
	add r3, r0, r0
	jal r0, .LBB225_26
.LBB225_23:
	add r5, r4, r0
	jal r0, .LBB225_25
.LBB225_24:
	add r5, r0, r0
.LBB225_25:
	add r3, r4, r0
.LBB225_26:
	addi r7, sp, 2047
	addi r1, r7, 25
	or  r1, r1, r5
	ldbu r21, r1+0
	beq r21, r0, .LBB225_45
.LBB225_27:
	addi r7, r0, 1
	addi r9, r0, 46
	addi r10, r0, -10
	addi lr, r0, 70
	lui r16, %hi(.LJTI225_0)
	addi r16, r16, %lo(.LJTI225_0)
	addi r17, r0, -1
	add r4, r7, r0
	add r8, r0, r0
	add r19, r0, r0
	add r1, r0, r0
.LBB225_28:
	andi r18, r21, 255
	bne r18, r9, .LBB225_30
.LBB225_29:
	add r20, r7, r0
	add r18, r7, r0
	beq r19, r0, .LBB225_42
	jal r0, .LBB225_75
.LBB225_30:
	slli r20, r21, 24
	srai r20, r20, 24
	addi r20, r20, -58
	bgeu r20, r10, .LBB225_37
.LBB225_31:
	addi r18, r18, -43
	bgtu r18, lr, .LBB225_75
.LBB225_32:
	slli r18, r18, 2
	add r18, r16, r18
	ldw r21, r18+0
	add r20, r19, r0
	add r18, r0, r0
	jalr r0, r21, 0
.LBB225_33:
	addi r18, r5, 1
	addi r21, sp, 2047
	addi r20, r21, 25
	add r20, r20, r18
	ldbu r20, r20+0
	beq r20, r6, .LBB225_40
.LBB225_34:
	bne r20, r13, .LBB225_41
.LBB225_35:
	add r5, r18, r0
.LBB225_36:
	add r20, r19, r0
	add r18, r0, r0
	add r4, r17, r0
	jal r0, .LBB225_42
.LBB225_37:
	addi r18, r0, 1022
	bgt r1, r18, .LBB225_39
.LBB225_38:
	addi r18, r1, 1
	addi r20, sp, 1048
	add r1, r20, r1
	stb r1+0, r21
	add r1, r18, r0
.LBB225_39:
	addi r18, r0, 0
	sne r18, r19, r18
	add r8, r8, r18
	add r20, r19, r0
	add r18, r7, r0
	jal r0, .LBB225_42
.LBB225_40:
	add r5, r18, r0
.LBB225_41:
	add r20, r19, r0
	add r18, r0, r0
.LBB225_42:
	addi r5, r5, 1
	addi r21, sp, 2047
	addi r19, r21, 25
	add r19, r19, r5
	ldbu r21, r19+0
	beq r21, r0, .LBB225_44
.LBB225_43:
	add r19, r20, r0
	bne r18, r0, .LBB225_28
.LBB225_44:
	addi r7, r0, 0
	seq r6, r21, r7
	seq r7, r20, r7
	xor r9, r11, r8
	sub r7, r0, r7
	and r7, r9, r7
	xor r11, r8, r7
	beq r18, r0, .LBB225_46
	jal r0, .LBB225_52
.LBB225_45:
	add r1, r0, r0
	add r6, r4, r0
	add r18, r4, r0
	bne r18, r0, .LBB225_52
.LBB225_46:
	addi r7, r0, 0
	sgt r7, r1, r7
	and r6, r7, r6
	bne r6, r0, .LBB225_75
.LBB225_47:
	addi r7, sp, 2047
	addi r6, r7, 25
	add r6, r6, r5
	ldbu r6, r6+0
	beq r6, r0, .LBB225_52
.LBB225_48:
	addi r8, sp, 2047
	addi r7, r8, 25
	add r5, r5, r7
	addi r5, r5, 1
	addi r7, r0, 10
	add r8, r0, r0
.LBB225_49:
	slli r6, r6, 24
	srai r6, r6, 24
	addi r6, r6, -48
	bgeu r6, r7, .LBB225_75
.LBB225_50:
	mul r8, r8, r7
	add r8, r6, r8
	ldbu r6, r5+0
	addi r5, r5, 1
	bne r6, r0, .LBB225_49
.LBB225_51:
	mul r6, r8, r4
	jal r0, .LBB225_53
.LBB225_52:
	add r6, r0, r0
.LBB225_53:
	addi r4, sp, 1048
	add r4, r4, r1
	stb r4+0, r0
	add r16, r14, r0
	add r17, r15, r0
	beq r1, r0, .LBB225_74
.LBB225_54:
	sub r5, r1, r11
	lui r4, %hi(fio_scale)
	ldw r4, r4+%lo(fio_scale)
	sub r7, r0, r18
	and r8, r4, r7
	addi r7, sp, 8
	add r4, r0, r0
	bne r3, r0, .LBB225_56
.LBB225_55:
	addi r7, r12, 1
	stb sp+8, r13
	addi r4, r0, 1
.LBB225_56:
	sub r6, r6, r8
	addi r12, r0, 1
	blt r5, r12, .LBB225_61
.LBB225_57:
	blt r1, r12, .LBB225_67
.LBB225_58:
	xor r3, r5, r1
	slt r5, r5, r1
	sub r5, r0, r5
	and r3, r3, r5
	xor r5, r1, r3
	addi r3, sp, 8
	or  r7, r3, r4
	add r3, r0, r0
.LBB225_59:
	addi r8, sp, 1048
	add r8, r8, r3
	ldbu r8, r8+0
	add r9, r7, r3
	stb r9+0, r8
	addi r3, r3, 1
	bne r5, r3, .LBB225_59
.LBB225_60:
	add r4, r4, r3
	jal r0, .LBB225_68
.LBB225_61:
	addi r3, sp, 8
	or  r8, r3, r4
	addi r3, r0, 48
	stb r8+0, r3
	addi r4, r4, 2
	addi r8, r0, 46
	stb r7+1, r8
	addi r7, r0, -1
	bgt r5, r7, .LBB225_64
.LBB225_62:
	sub r5, r11, r1
.LBB225_63:
	add r7, r4, r0
	addi r4, r4, 1
	addi r8, sp, 8
	add r7, r8, r7
	stb r7+0, r3
	addi r5, r5, -1
	bne r5, r0, .LBB225_63
.LBB225_64:
	blt r1, r12, .LBB225_71
.LBB225_65:
	addi r3, sp, 1048
.LBB225_66:
	add r5, r4, r0
	ldbu r7, r3+0
	addi r4, r4, 1
	addi r8, sp, 8
	add r5, r8, r5
	stb r5+0, r7
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB225_66
	jal r0, .LBB225_71
.LBB225_67:
	add r3, r0, r0
.LBB225_68:
	addi r5, sp, 8
	add r5, r5, r4
	addi r7, r0, 46
	stb r5+0, r7
	addi r4, r4, 1
	ble r1, r3, .LBB225_71
.LBB225_69:
	sub r1, r1, r3
	addi r5, sp, 1048
	add r3, r5, r3
.LBB225_70:
	ldbu r5, r3+0
	addi r7, sp, 8
	add r7, r7, r4
	stb r7+0, r5
	addi r4, r4, 1
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB225_70
.LBB225_71:
	addi r1, sp, 8
	add r3, r1, r4
	addi r1, r0, 1040
	sub r4, r1, r4
	lui r5, %hi(.L.str.140)
	addi r5, r5, %lo(.L.str.140)
	jal r31, snprintf
	lui r1, %hi(fio_rd_single)
	ldbu r1, r1+%lo(fio_rd_single)
	bne r1, r12, .LBB225_73
.LBB225_72:
	addi r3, sp, 8
	add r4, r0, r0
	jal r31, strtof
	fcvt.d.s r16, r1
	jal r0, .LBB225_74
.LBB225_73:
	addi r3, sp, 8
	add r4, r0, r0
	jal r31, strtod
	add r16, r1, r0
	add r17, r2, r0
.LBB225_74:
	add r1, r16, r0
	add r2, r17, r0
	addi r3, sp, 2047
	ldw r21, r3+1049
	ldw r20, r3+1053
	ldw r19, r3+1057
	ldw r18, r3+1061
	ldw r17, r3+1065
	ldw r16, r3+1069
	ldw r15, r3+1073
	ldw r14, r3+1077
	ldw r13, r3+1081
	ldw r12, r3+1085
	ldw r11, r3+1089
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 1093
	jalr r0, r31, 0
.LBB225_75:
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	addi r3, r0, 2
	addi r1, sp, 2047
	addi r5, r1, 25
	jal r31, fio_die
.Lfunc_end225:
	.size	fio_in_real, .Lfunc_end225-fio_in_real
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI225_0,@object
.LJTI225_0:
	.word	.LBB225_42
	.word	.LBB225_75
	.word	.LBB225_36
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_33
	.word	.LBB225_33
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_33
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_33
	.word	.LBB225_33
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_75
	.word	.LBB225_33
	.size	.LJTI225_0, 284
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_list_cplx_in
	.type	.LCPI226_0,@object
.LCPI226_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI226_0, 8
	.text
	.p2align	2
	.type	fio_list_cplx_in,@function
fio_list_cplx_in:                       # @fio_list_cplx_in
# %bb.0:
	addi sp, sp, -1088
	stw sp+0, lr
	stw sp+1084, r11
	stw sp+1080, r12
	stw sp+1076, r13
	stw sp+1072, r14
	stw sp+1068, r15
	stw sp+1064, r16
	stw sp+1060, r17
	stw sp+1056, r18
	stw sp+1052, r19
	stw sp+1048, r20
	stw sp+1044, r21
	stw sp+1040, r22
	stw sp+1036, r23
	stw sp+1032, r24
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(fio_l_rep)
	ldbu r1, r1+%lo(fio_l_rep)
	lui r15, %hi(fio_l_re+4)
	lui r16, %hi(fio_l_re)
	lui r13, %hi(fio_l_im+4)
	lui r14, %hi(fio_l_im)
	bne r1, r0, .LBB226_21
.LBB226_1:
	lui r17, %hi(fio_ltok)
	ldw r1, r17+%lo(fio_ltok)
	ldbu r3, r1+0
	addi r4, r0, 40
	bne r3, r4, .LBB226_7
.LBB226_2:
	ldbu r4, r1+1
	beq r4, r0, .LBB226_8
.LBB226_3:
	addi r1, r1, 2
	addi r3, r0, 1022
	add r18, r0, r0
	jal r0, .LBB226_5
.LBB226_4:
	ldbu r4, r1+0
	addi r1, r1, 1
	beq r4, r0, .LBB226_9
.LBB226_5:
	bgt r18, r3, .LBB226_4
.LBB226_6:
	addi r5, r18, 1
	addi r6, sp, 8
	add r6, r6, r18
	stb r6+0, r4
	add r18, r5, r0
	jal r0, .LBB226_4
.LBB226_7:
	jal r31, fio_list_real
	stw r16+%lo(fio_l_re), r1
	stw r15+%lo(fio_l_re+4), r2
	stw r13+%lo(fio_l_im+4), r0
	stw r14+%lo(fio_l_im), r0
	jal r0, .LBB226_21
.LBB226_8:
	add r18, r0, r0
.LBB226_9:
	lui r19, %hi(fio_rpos)
	lui r20, %hi(fio_rlen)
	lui r21, %hi(fio_rec)
	addi r22, r0, 1022
	addi r23, r0, 41
.LBB226_10:
	addi r1, sp, 8
	add r24, r1, r18
	jal r0, .LBB226_12
.LBB226_11:
	jal r31, fio_getrec
	bne r1, r0, .LBB226_22
.LBB226_12:
	beq r18, r0, .LBB226_14
.LBB226_13:
	ldbu r1, r24+-1
	beq r1, r23, .LBB226_17
.LBB226_14:
	ldw r1, r19+%lo(fio_rpos)
	ldw r3, r20+%lo(fio_rlen)
	bge r1, r3, .LBB226_11
.LBB226_15:
	ldw r3, r21+%lo(fio_rec)
	addi r4, r1, 1
	stw r19+%lo(fio_rpos), r4
	bgt r18, r22, .LBB226_12
.LBB226_16:
	add r1, r3, r1
	ldbu r1, r1+0
	addi r3, r18, 1
	addi r4, sp, 8
	add r4, r4, r18
	stb r4+0, r1
	add r18, r3, r0
	jal r0, .LBB226_10
.LBB226_17:
	stb r24+-1, r0
	addi r3, sp, 8
	addi r4, r0, 44
	jal r31, strchr
	beq r1, r0, .LBB226_19
.LBB226_18:
	stb r1+0, r0
	ldw r3, r17+%lo(fio_ltok)
	addi r4, sp, 8
	add r18, r1, r0
	jal r31, strcpy
	jal r31, fio_list_real
	stw r16+%lo(fio_l_re), r1
	stw r15+%lo(fio_l_re+4), r2
	ldw r3, r17+%lo(fio_ltok)
	addi r4, r18, 1
	jal r31, strcpy
	jal r31, fio_list_real
	add r4, r1, r0
	add r5, r2, r0
	jal r0, .LBB226_20
.LBB226_19:
	ldw r3, r17+%lo(fio_ltok)
	addi r4, sp, 8
	jal r31, strcpy
	jal r31, fio_list_real
	stw r16+%lo(fio_l_re), r1
	stw r15+%lo(fio_l_re+4), r2
	lui r1, %hi(.LCPI226_0)
	addi r1, r1, %lo(.LCPI226_0)
	ldw r5, r1+4
	ldw r4, r1+0
.LBB226_20:
	stw r14+%lo(fio_l_im), r4
	stw r13+%lo(fio_l_im+4), r5
	lui r1, %hi(fio_l_after)
	addi r3, r0, 1
	stb r1+%lo(fio_l_after), r3
.LBB226_21:
	ldw r1, r15+%lo(fio_l_re+4)
	ldw r3, r16+%lo(fio_l_re)
	stw r12+4, r1
	stw r12+0, r3
	ldw r1, r13+%lo(fio_l_im+4)
	ldw r3, r14+%lo(fio_l_im)
	stw r11+4, r1
	stw r11+0, r3
	ldw r24, sp+1032
	ldw r23, sp+1036
	ldw r22, sp+1040
	ldw r21, sp+1044
	ldw r20, sp+1048
	ldw r19, sp+1052
	ldw r18, sp+1056
	ldw r17, sp+1060
	ldw r16, sp+1064
	ldw r15, sp+1068
	ldw r14, sp+1072
	ldw r13, sp+1076
	ldw r12, sp+1080
	ldw r11, sp+1084
	ldw lr, sp+0
	addi sp, sp, 1088
	jalr r0, r31, 0
.LBB226_22:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 1
	jal r31, fio_die
.Lfunc_end226:
	.size	fio_list_cplx_in, .Lfunc_end226-fio_list_cplx_in
                                        # -- End function
	.p2align	2                               # -- Begin function fio_str_is
	.type	fio_str_is,@function
fio_str_is:                             # @fio_str_is
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB227_6
.LBB227_1:
	addi r7, r0, 26
	add r6, r0, r0
.LBB227_2:
	add r8, r5, r6
	ldb r8, r8+0
	beq r8, r0, .LBB227_7
.LBB227_3:
	add r9, r3, r6
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r7
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB227_8
.LBB227_4:
	addi r6, r6, 1
	bne r4, r6, .LBB227_2
.LBB227_5:
	add r6, r4, r0
	jal r0, .LBB227_7
.LBB227_6:
	add r6, r0, r0
.LBB227_7:
	add r5, r5, r6
	ldbu r5, r5+0
	beq r5, r0, .LBB227_10
.LBB227_8:
	add r1, r0, r0
.LBB227_9:
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.LBB227_10:
	ble r4, r6, .LBB227_9
.LBB227_11:
	add r3, r3, r6
	sub r4, r4, r6
	addi r5, r0, 32
.LBB227_12:
	ldbu r6, r3+0
	bne r6, r5, .LBB227_8
.LBB227_13:
	addi r3, r3, 1
	addi r4, r4, -1
	bne r4, r0, .LBB227_12
	jal r0, .LBB227_9
.Lfunc_end227:
	.size	fio_str_is, .Lfunc_end227-fio_str_is
                                        # -- End function
	.type	f77_absent,@object              # @f77_absent
	.section	.rodata,"a",@progbits
	.globl	f77_absent
	.p2align	2, 0x0
f77_absent:
	.zero	16
	.size	f77_absent, 16

	.type	fio_flags_next,@object          # @fio_flags_next
	.local	fio_flags_next
	.comm	fio_flags_next,4,4
	.type	fio_noadv,@object               # @fio_noadv
	.local	fio_noadv
	.comm	fio_noadv,4,4
	.type	fio_sizep,@object               # @fio_sizep
	.local	fio_sizep
	.comm	fio_sizep,4,4
	.type	fio_eor,@object                 # @fio_eor
	.local	fio_eor
	.comm	fio_eor,1,4
	.type	fio_size,@object                # @fio_size
	.local	fio_size
	.comm	fio_size,4,4
	.type	fio_rec_next,@object            # @fio_rec_next
	.local	fio_rec_next
	.comm	fio_rec_next,4,4
	.type	.L.str,@object                  # @.str
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str:
	.asciz	"ALLOCATE of an array already allocated"
	.size	.L.str, 39

	.type	.L.str.1,@object                # @.str.1
.L.str.1:
	.asciz	"ALLOCATE: out of memory (2 GB or more)"
	.size	.L.str.1, 39

	.type	.L.str.2,@object                # @.str.2
.L.str.2:
	.asciz	"ALLOCATE: out of memory (%d bytes)"
	.size	.L.str.2, 35

	.type	.L.str.3,@object                # @.str.3
.L.str.3:
	.asciz	"DEALLOCATE of an array not allocated"
	.size	.L.str.3, 37

	.type	.L.str.4,@object                # @.str.4
.L.str.4:
	.asciz	"DEALLOCATE of a POINTER whose target ALLOCATE did not make"
	.size	.L.str.4, 59

	.type	.L.str.5,@object                # @.str.5
.L.str.5:
	.asciz	"%.*s is not allocated: Fortran 95 does not allocate an array by assigning to it (Fortran 2003 does)"
	.size	.L.str.5, 100

	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"out of memory copying an ALLOCATABLE component"
	.size	.L.str.6, 47

	.type	.L.str.7,@object                # @.str.7
.L.str.7:
	.asciz	"out of memory for an array argument (%d bytes)"
	.size	.L.str.7, 47

	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"NEAREST with S = 0"
	.size	.L.str.8, 19

	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"MODULO with P = 0"
	.size	.L.str.9, 18

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"%04d%02d%02d"
	.size	.L.str.10, 13

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"%02d%02d%02d.%03d"
	.size	.L.str.11, 18

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	"+0000"
	.size	.L.str.12, 6

	.type	f77_rng,@object                 # @f77_rng
	.data
	.p2align	2, 0x0
f77_rng:
	.word	2654435769                      # 0x9e3779b9
	.word	608135816                       # 0x243f6a88
	.word	3084996962                      # 0xb7e15162
	.word	2242054355                      # 0x85a308d3
	.size	f77_rng, 16

	.type	.L.str.13,@object               # @.str.13
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.13:
	.asciz	"RANDOM_SEED's PUT and GET have 4 elements at least"
	.size	.L.str.13, 51

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"DATE_AND_TIME's VALUES has 8 elements at least"
	.size	.L.str.14, 47

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"REPEAT with NCOPIES %d, less than 0"
	.size	.L.str.15, 36

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"STOP %.*s\n"
	.size	.L.str.16, 11

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"PAUSE %.*s\n"
	.size	.L.str.17, 12

	.type	fio_stat,@object                # @fio_stat
	.local	fio_stat
	.comm	fio_stat,4,4
	.type	fio_flags,@object               # @fio_flags
	.local	fio_flags
	.comm	fio_flags,4,4
	.type	fio_in_guard,@object            # @fio_in_guard
	.local	fio_in_guard
	.comm	fio_in_guard,1,4
	.type	fio_jb,@object                  # @fio_jb
	.local	fio_jb
	.comm	fio_jb,84,4
	.type	fio_ulen,@object                # @fio_ulen
	.local	fio_ulen
	.comm	fio_ulen,4,4
	.type	nml_unit,@object                # @nml_unit
	.local	nml_unit
	.comm	nml_unit,4,4
	.type	nml_reading,@object             # @nml_reading
	.local	nml_reading
	.comm	nml_reading,4,4
	.type	nml_flags,@object               # @nml_flags
	.local	nml_flags
	.comm	nml_flags,4,4
	.type	nml_status,@object              # @nml_status
	.local	nml_status
	.comm	nml_status,4,4
	.type	nml_ndim,@object                # @nml_ndim
	.local	nml_ndim
	.comm	nml_ndim,4,4
	.type	nml_err,@object                 # @nml_err
	.local	nml_err
	.comm	nml_err,96,4
	.type	nml_grp,@object                 # @nml_grp
	.local	nml_grp
	.comm	nml_grp,32,1
	.type	nml_width,@object               # @nml_width
	.local	nml_width
	.comm	nml_width,1,4
	.type	nml_line,@object                # @nml_line
	.local	nml_line
	.comm	nml_line,4,4
	.type	nml_linecap,@object             # @nml_linecap
	.local	nml_linecap
	.comm	nml_linecap,4,4
	.type	nml_len,@object                 # @nml_len
	.local	nml_len
	.comm	nml_len,4,4
	.type	nml_npend,@object               # @nml_npend
	.local	nml_npend
	.comm	nml_npend,4,4
	.type	nml_nasg,@object                # @nml_nasg
	.local	nml_nasg
	.comm	nml_nasg,4,4
	.type	nml_nval,@object                # @nml_nval
	.local	nml_nval
	.comm	nml_nval,4,4
	.type	nml_lo,@object                  # @nml_lo
	.local	nml_lo
	.comm	nml_lo,28,4
	.type	nml_ext,@object                 # @nml_ext
	.local	nml_ext
	.comm	nml_ext,28,4
	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"(I11)"
	.size	.L.str.18, 6

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"T"
	.size	.L.str.19, 2

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"F"
	.size	.L.str.20, 2

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"out of memory for a NAMELIST value"
	.size	.L.str.21, 35

	.type	nml_asg,@object                 # @nml_asg
	.local	nml_asg
	.comm	nml_asg,4,4
	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"the subscripts do not match the array"
	.size	.L.str.22, 38

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"a subscript is out of range"
	.size	.L.str.23, 28

	.type	nml_val,@object                 # @nml_val
	.local	nml_val
	.comm	nml_val,4,4
	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"more values than the item has elements"
	.size	.L.str.24, 39

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	" &END"
	.size	.L.str.25, 6

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"%s is no item of the NAMELIST"
	.size	.L.str.26, 30

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"NAMELIST &%s on unit %d: %s"
	.size	.L.str.27, 28

	.type	fio_o_pos,@object               # @fio_o_pos
	.local	fio_o_pos
	.comm	fio_o_pos,4,4
	.type	fio_o_poslen,@object            # @fio_o_poslen
	.local	fio_o_poslen
	.comm	fio_o_poslen,4,4
	.type	fio_o_act,@object               # @fio_o_act
	.local	fio_o_act
	.comm	fio_o_act,4,4
	.type	fio_o_actlen,@object            # @fio_o_actlen
	.local	fio_o_actlen
	.comm	fio_o_actlen,4,4
	.type	fio_o_pad,@object               # @fio_o_pad
	.local	fio_o_pad
	.comm	fio_o_pad,4,4
	.type	fio_o_padlen,@object            # @fio_o_padlen
	.local	fio_o_padlen
	.comm	fio_o_padlen,4,4
	.type	fio_o_delim,@object             # @fio_o_delim
	.local	fio_o_delim
	.comm	fio_o_delim,4,4
	.type	fio_o_delimlen,@object          # @fio_o_delimlen
	.local	fio_o_delimlen
	.comm	fio_o_delimlen,4,4
	.type	inq_unit,@object                # @inq_unit
	.local	inq_unit
	.comm	inq_unit,4,4
	.type	inq_exist,@object               # @inq_exist
	.local	inq_exist
	.comm	inq_exist,1,4
	.type	inq_opened,@object              # @inq_opened
	.local	inq_opened
	.comm	inq_opened,1,4
	.type	inq_name,@object                # @inq_name
	.local	inq_name
	.comm	inq_name,1024,4
	.type	inq_named,@object               # @inq_named
	.local	inq_named
	.comm	inq_named,4,4
	.type	inq_direct,@object              # @inq_direct
	.local	inq_direct
	.comm	inq_direct,4,4
	.type	inq_unf,@object                 # @inq_unf
	.local	inq_unf
	.comm	inq_unf,4,4
	.type	inq_recl,@object                # @inq_recl
	.local	inq_recl
	.comm	inq_recl,4,4
	.type	inq_nextrec,@object             # @inq_nextrec
	.local	inq_nextrec
	.comm	inq_nextrec,4,4
	.type	inq_bz,@object                  # @inq_bz
	.local	inq_bz
	.comm	inq_bz,4,4
	.type	inq_action,@object              # @inq_action
	.local	inq_action
	.comm	inq_action,4,4
	.type	inq_posn,@object                # @inq_posn
	.local	inq_posn
	.comm	inq_posn,4,4
	.type	inq_delim,@object               # @inq_delim
	.local	inq_delim
	.comm	inq_delim,4,4
	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"r"
	.size	.L.str.28, 2

	.type	fio_ufile,@object               # @fio_ufile
	.local	fio_ufile
	.comm	fio_ufile,4000,4
	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"stdin"
	.size	.L.str.29, 6

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"stdout"
	.size	.L.str.30, 7

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"stderr"
	.size	.L.str.31, 7

	.type	fio_udirect,@object             # @fio_udirect
	.local	fio_udirect
	.comm	fio_udirect,4000,4
	.type	fio_uunf,@object                # @fio_uunf
	.local	fio_uunf
	.comm	fio_uunf,4000,4
	.type	fio_urecl,@object               # @fio_urecl
	.local	fio_urecl
	.comm	fio_urecl,4000,4
	.type	fio_ubz,@object                 # @fio_ubz
	.local	fio_ubz
	.comm	fio_ubz,4000,4
	.type	fio_uaction,@object             # @fio_uaction
	.local	fio_uaction
	.comm	fio_uaction,4000,4
	.type	fio_uposn,@object               # @fio_uposn
	.local	fio_uposn
	.comm	fio_uposn,4000,4
	.type	fio_udelim,@object              # @fio_udelim
	.local	fio_udelim
	.comm	fio_udelim,4000,4
	.type	fio_pend,@object                # @fio_pend
	.local	fio_pend
	.comm	fio_pend,4000,4
	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"UNDEFINED"
	.size	.L.str.32, 10

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"DIRECT"
	.size	.L.str.33, 7

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"SEQUENTIAL"
	.size	.L.str.34, 11

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"UNKNOWN"
	.size	.L.str.35, 8

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"NO"
	.size	.L.str.36, 3

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"YES"
	.size	.L.str.37, 4

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"UNFORMATTED"
	.size	.L.str.38, 12

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"FORMATTED"
	.size	.L.str.39, 10

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"ZERO"
	.size	.L.str.40, 5

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"NULL"
	.size	.L.str.41, 5

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"READ"
	.size	.L.str.42, 5

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"WRITE"
	.size	.L.str.43, 6

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"READWRITE"
	.size	.L.str.44, 10

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"APPEND"
	.size	.L.str.45, 7

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"REWIND"
	.size	.L.str.46, 7

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"ASIS"
	.size	.L.str.47, 5

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"APOSTROPHE"
	.size	.L.str.48, 11

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"QUOTE"
	.size	.L.str.49, 6

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"NONE"
	.size	.L.str.50, 5

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"f77: "
	.size	.L.str.51, 6

	.type	al_used,@object                 # @al_used
	.local	al_used
	.comm	al_used,4,4
	.type	al_cap,@object                  # @al_cap
	.local	al_cap
	.comm	al_cap,4,4
	.type	al_set,@object                  # @al_set
	.local	al_set
	.comm	al_set,4,4
	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"ALLOCATE: out of memory"
	.size	.L.str.52, 24

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"out of memory for an array constructor"
	.size	.L.str.53, 39

	.type	fio_blks,@object                # @fio_blks
	.local	fio_blks
	.comm	fio_blks,4,4
	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"out of memory for a CHARACTER value of %d bytes"
	.size	.L.str.54, 48

	.type	fio_busy,@object                # @fio_busy
	.local	fio_busy
	.comm	fio_busy,1,4
	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"an I/O statement in a function referenced in another's I/O list"
	.size	.L.str.55, 64

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"ADVANCE= is 'YES' or 'NO'"
	.size	.L.str.56, 26

	.type	fio_ibuf,@object                # @fio_ibuf
	.local	fio_ibuf
	.comm	fio_ibuf,4,4
	.type	fio_out,@object                 # @fio_out
	.local	fio_out
	.comm	fio_out,4,4
	.type	fio_unit,@object                # @fio_unit
	.local	fio_unit
	.comm	fio_unit,4,4
	.type	fio_uaeof,@object               # @fio_uaeof
	.local	fio_uaeof
	.comm	fio_uaeof,4000,4
	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"fort.%d"
	.size	.L.str.57, 8

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"w+"
	.size	.L.str.58, 3

	.type	fio_uend,@object                # @fio_uend
	.local	fio_uend
	.comm	fio_uend,4000,4
	.type	fio_uform,@object               # @fio_uform
	.local	fio_uform
	.comm	fio_uform,4000,4
	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"unit %d is not open for %s"
	.size	.L.str.59, 27

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"r+"
	.size	.L.str.60, 3

	.type	fio_unamep,@object              # @fio_unamep
	.local	fio_unamep
	.comm	fio_unamep,4000,4
	.type	fio_exit_set.done,@object       # @fio_exit_set.done
	.local	fio_exit_set.done
	.comm	fio_exit_set.done,1,4
	.type	fio_uwrote,@object              # @fio_uwrote
	.local	fio_uwrote
	.comm	fio_uwrote,4000,4
	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"%s I/O on unit %d, opened %s"
	.size	.L.str.61, 29

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"unformatted"
	.size	.L.str.62, 12

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"formatted"
	.size	.L.str.63, 10

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"%s unit %d, opened with ACTION='%s'"
	.size	.L.str.64, 36

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"WRITE to"
	.size	.L.str.65, 9

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"READ from"
	.size	.L.str.66, 10

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"REC= on unit %d, which is not open for direct access"
	.size	.L.str.67, 53

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"a direct-access unit needs REC="
	.size	.L.str.68, 32

	.type	fio_reading,@object             # @fio_reading
	.local	fio_reading
	.comm	fio_reading,1,4
	.type	fio_len,@object                 # @fio_len
	.local	fio_len
	.comm	fio_len,4,4
	.type	fio_col,@object                 # @fio_col
	.local	fio_col
	.comm	fio_col,4,4
	.type	fio_sp,@object                  # @fio_sp
	.local	fio_sp
	.comm	fio_sp,1,4
	.type	fio_gdepth,@object              # @fio_gdepth
	.local	fio_gdepth
	.comm	fio_gdepth,4,4
	.type	fio_scale,@object               # @fio_scale
	.local	fio_scale
	.comm	fio_scale,4,4
	.type	fio_rep,@object                 # @fio_rep
	.local	fio_rep
	.comm	fio_rep,4,4
	.type	fio_desc,@object                # @fio_desc
	.local	fio_desc
	.comm	fio_desc,4,4
	.type	fio_first_item,@object          # @fio_first_item
	.local	fio_first_item
	.comm	fio_first_item,1,4
	.type	fio_prev_char,@object           # @fio_prev_char
	.local	fio_prev_char
	.comm	fio_prev_char,1,4
	.type	fio_listed,@object              # @fio_listed
	.local	fio_listed
	.comm	fio_listed,4,4
	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.zero	1
	.size	.L.str.69, 1

	.type	fio_fmt,@object                 # @fio_fmt
	.local	fio_fmt
	.comm	fio_fmt,4,4
	.type	fio_pos,@object                 # @fio_pos
	.local	fio_pos
	.comm	fio_pos,4,4
	.type	fio_revert,@object              # @fio_revert
	.local	fio_revert
	.comm	fio_revert,4,4
	.type	fio_since_data,@object          # @fio_since_data
	.local	fio_since_data
	.comm	fio_since_data,1,4
	.type	fio_fbuf,@object                # @fio_fbuf
	.local	fio_fbuf
	.comm	fio_fbuf,16384,1
	.type	fio_ftext,@object               # @fio_ftext
	.local	fio_ftext
	.comm	fio_ftext,4,4
	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"a format begins with ("
	.size	.L.str.70, 23

	.type	fio_fmt_why,@object             # @fio_fmt_why
	.local	fio_fmt_why
	.comm	fio_fmt_why,4,4
	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"the format is too long, or ends without its )"
	.size	.L.str.71, 46

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"the format ends without its )"
	.size	.L.str.72, 30

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"a quoted string runs past the end of the format"
	.size	.L.str.73, 48

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"the format is too long"
	.size	.L.str.74, 23

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"0H is no Hollerith string"
	.size	.L.str.75, 26

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"nH wants more characters than the format has"
	.size	.L.str.76, 45

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"groups nested more than 63 deep"
	.size	.L.str.77, 32

	.type	fio_fmt_check.why,@object       # @fio_fmt_check.why
	.local	fio_fmt_check.why
	.comm	fio_fmt_check.why,64,1
	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"a sign belongs to a scale factor, nP"
	.size	.L.str.78, 37

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"H needs its count, nH"
	.size	.L.str.79, 22

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"a repeat count of zero"
	.size	.L.str.80, 23

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"T, TL and TR take a column"
	.size	.L.str.81, 27

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"%c needs a width"
	.size	.L.str.82, 17

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"a . needs digits after it"
	.size	.L.str.83, 26

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"Iw.m needs m no more than w"
	.size	.L.str.84, 28

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"Ee needs its digits"
	.size	.L.str.85, 20

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"a count with no descriptor after it"
	.size	.L.str.86, 36

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"a count before something that is no edit descriptor"
	.size	.L.str.87, 52

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"%c is no edit descriptor"
	.size	.L.str.88, 25

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"FORMAT: %s\n  in: %.*s"
	.size	.L.str.89, 22

	.type	fio_ilen,@object                # @fio_ilen
	.local	fio_ilen
	.comm	fio_ilen,4,4
	.type	fio_inrec,@object               # @fio_inrec
	.local	fio_inrec
	.comm	fio_inrec,4,4
	.type	fio_irec,@object                # @fio_irec
	.local	fio_irec
	.comm	fio_irec,4,4
	.type	fio_in,@object                  # @fio_in
	.local	fio_in
	.comm	fio_in,4,4
	.type	fio_bz,@object                  # @fio_bz
	.local	fio_bz
	.comm	fio_bz,4,4
	.type	fio_l_nulls,@object             # @fio_l_nulls
	.local	fio_l_nulls
	.comm	fio_l_nulls,4,4
	.type	fio_l_after,@object             # @fio_l_after
	.local	fio_l_after
	.comm	fio_l_after,1,4
	.type	fio_l_quoted,@object            # @fio_l_quoted
	.local	fio_l_quoted
	.comm	fio_l_quoted,1,4
	.type	fio_ldone,@object               # @fio_ldone
	.local	fio_ldone
	.comm	fio_ldone,1,4
	.type	fio_l_pending,@object           # @fio_l_pending
	.local	fio_l_pending
	.comm	fio_l_pending,4,4
	.type	fio_rec,@object                 # @fio_rec
	.data
	.p2align	2, 0x0
fio_rec:
	.word	fio_rec0
	.size	fio_rec, 4

	.type	fio_reccap,@object              # @fio_reccap
	.p2align	2, 0x0
fio_reccap:
	.word	1024                            # 0x400
	.size	fio_reccap, 4

	.type	fio_rec0,@object                # @fio_rec0
	.local	fio_rec0
	.comm	fio_rec0,1024,1
	.type	fio_plen,@object                # @fio_plen
	.local	fio_plen
	.comm	fio_plen,4000,4
	.type	fio_psave,@object               # @fio_psave
	.local	fio_psave
	.comm	fio_psave,4000,4
	.type	fio_rlen,@object                # @fio_rlen
	.local	fio_rlen
	.comm	fio_rlen,4,4
	.type	fio_ppos,@object                # @fio_ppos
	.local	fio_ppos
	.comm	fio_ppos,4000,4
	.type	fio_rpos,@object                # @fio_rpos
	.local	fio_rpos
	.comm	fio_rpos,4,4
	.type	.L.str.90,@object               # @.str.90
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.90:
	.asciz	"end of file on READ"
	.size	.L.str.90, 20

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"out of memory for a record of %d characters"
	.size	.L.str.91, 44

	.type	fio_upos,@object                # @fio_upos
	.local	fio_upos
	.comm	fio_upos,4,4
	.type	fio_urec,@object                # @fio_urec
	.data
	.p2align	2, 0x0
fio_urec:
	.word	fio_urec0
	.size	fio_urec, 4

	.type	fio_ureccap,@object             # @fio_ureccap
	.p2align	2, 0x0
fio_ureccap:
	.word	1024                            # 0x400
	.size	fio_ureccap, 4

	.type	fio_urec0,@object               # @fio_urec0
	.local	fio_urec0
	.comm	fio_urec0,1024,1
	.type	.L.str.92,@object               # @.str.92
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.92:
	.asciz	"READ past the end of a direct-access file"
	.size	.L.str.92, 42

	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"bad unformatted record"
	.size	.L.str.93, 23

	.type	fio_d,@object                   # @fio_d
	.local	fio_d
	.comm	fio_d,4,4
	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"an INTEGER"
	.size	.L.str.94, 11

	.type	fio_w,@object                   # @fio_w
	.local	fio_w
	.comm	fio_w,4,4
	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"%u"
	.size	.L.str.95, 3

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"%s%0*d%s"
	.size	.L.str.96, 9

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"-"
	.size	.L.str.97, 2

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"%s%s"
	.size	.L.str.98, 5

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"%d"
	.size	.L.str.99, 3

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"%*d"
	.size	.L.str.100, 4

	.type	fio_draining,@object            # @fio_draining
	.local	fio_draining
	.comm	fio_draining,1,4
	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"READ: a quoted string in a format is for output"
	.size	.L.str.101, 48

	.type	fio_gcount,@object              # @fio_gcount
	.local	fio_gcount
	.comm	fio_gcount,256,4
	.type	fio_gstart,@object              # @fio_gstart
	.local	fio_gstart
	.comm	fio_gstart,256,4
	.type	fio_dgiven,@object              # @fio_dgiven
	.local	fio_dgiven
	.comm	fio_dgiven,1,4
	.type	fio_e,@object                   # @fio_e
	.local	fio_e
	.comm	fio_e,4,4
	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"FORMAT: a width of 0 is for output"
	.size	.L.str.102, 35

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"FORMAT: no data edit descriptor for the items left"
	.size	.L.str.103, 51

	.type	fio_line,@object                # @fio_line
	.data
	.p2align	2, 0x0
fio_line:
	.word	fio_line0
	.size	fio_line, 4

	.type	.L.str.104,@object              # @.str.104
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.104:
	.asciz	"WRITE past the end of an internal file"
	.size	.L.str.104, 39

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"record longer than the internal file (%d > %d)"
	.size	.L.str.105, 47

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"record longer than RECL (%d > %d)"
	.size	.L.str.106, 34

	.type	fio_open_rec,@object            # @fio_open_rec
	.local	fio_open_rec
	.comm	fio_open_rec,4,4
	.type	fio_line0,@object               # @fio_line0
	.local	fio_line0
	.comm	fio_line0,1024,1
	.type	fio_no_match.esn,@object        # @fio_no_match.esn
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
fio_no_match.esn:
	.word	.L.str.107
	.word	.L.str.108
	.size	fio_no_match.esn, 8

	.type	.L.str.107,@object              # @.str.107
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.107:
	.asciz	"EN"
	.size	.L.str.107, 3

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"ES"
	.size	.L.str.108, 3

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"%s: %s editing is not for %s item"
	.size	.L.str.109, 34

	.type	fio_linecap,@object             # @fio_linecap
	.data
	.p2align	2, 0x0
fio_linecap:
	.word	1024                            # 0x400
	.size	fio_linecap, 4

	.type	.L.str.110,@object              # @.str.110
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.110:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.110, 17

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"a REAL"
	.size	.L.str.111, 7

	.type	fio_single,@object              # @fio_single
	.local	fio_single
	.comm	fio_single,1,4
	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"NaN"
	.size	.L.str.112, 4

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"Infinity"
	.size	.L.str.113, 9

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"Inf"
	.size	.L.str.114, 4

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"%%.%df"
	.size	.L.str.115, 7

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"."
	.size	.L.str.116, 2

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"%.*E"
	.size	.L.str.117, 5

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"%g"
	.size	.L.str.118, 3

	.type	fio_eover,@object               # @fio_eover
	.local	fio_eover
	.comm	fio_eover,1,4
	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"**"
	.size	.L.str.119, 3

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"*"
	.size	.L.str.120, 2

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"%.*f"
	.size	.L.str.121, 5

	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"%.17e"
	.size	.L.str.122, 6

	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"0"
	.size	.L.str.123, 2

	.type	.L.str.124,@object              # @.str.124
.L.str.124:
	.asciz	"1"
	.size	.L.str.124, 2

	.type	.L.str.125,@object              # @.str.125
.L.str.125:
	.asciz	"%.*e"
	.size	.L.str.125, 5

	.type	.L.str.126,@object              # @.str.126
.L.str.126:
	.asciz	"-Infinity"
	.size	.L.str.126, 10

	.type	.L.str.127,@object              # @.str.127
.L.str.127:
	.asciz	"%%.%dE"
	.size	.L.str.127, 7

	.type	.L.str.128,@object              # @.str.128
.L.str.128:
	.asciz	"FORMAT: E, D and G with no digits (d = 0) need a positive scale factor"
	.size	.L.str.128, 71

	.type	.L.str.129,@object              # @.str.129
.L.str.129:
	.asciz	"%.17E"
	.size	.L.str.129, 6

	.type	.L.str.130,@object              # @.str.130
.L.str.130:
	.asciz	"a CHARACTER"
	.size	.L.str.130, 12

	.type	.L.str.131,@object              # @.str.131
.L.str.131:
	.asciz	"a LOGICAL"
	.size	.L.str.131, 10

	.type	.L.str.132,@object              # @.str.132
.L.str.132:
	.asciz	"unformatted READ past the end of the record"
	.size	.L.str.132, 44

	.type	fio_ltok,@object                # @fio_ltok
	.data
	.p2align	2, 0x0
fio_ltok:
	.word	fio_ltok0
	.size	fio_ltok, 4

	.type	.L.str.133,@object              # @.str.133
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.133:
	.asciz	"READ: %s is too large for an INTEGER"
	.size	.L.str.133, 37

	.type	fio_l_rep,@object               # @fio_l_rep
	.local	fio_l_rep
	.comm	fio_l_rep,1,4
	.type	.L.str.134,@object              # @.str.134
.L.str.134:
	.asciz	"zero repeat count in list-directed input"
	.size	.L.str.134, 41

	.type	fio_ltokcap,@object             # @fio_ltokcap
	.data
	.p2align	2, 0x0
fio_ltokcap:
	.word	128                             # 0x80
	.size	fio_ltokcap, 4

	.type	fio_ltok0,@object               # @fio_ltok0
	.local	fio_ltok0
	.comm	fio_ltok0,128,1
	.type	.L.str.135,@object              # @.str.135
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.135:
	.asciz	"READ: '%s' is no number"
	.size	.L.str.135, 24

	.type	.L.str.136,@object              # @.str.136
.L.str.136:
	.asciz	"bad LOGICAL input field '%s'"
	.size	.L.str.136, 29

	.type	.L.str.137,@object              # @.str.137
.L.str.137:
	.asciz	"bad digit '%c' in a B, O or Z input field"
	.size	.L.str.137, 42

	.type	.L.str.138,@object              # @.str.138
.L.str.138:
	.asciz	"READ: %s is too many bits for its item"
	.size	.L.str.138, 39

	.type	.L.str.139,@object              # @.str.139
.L.str.139:
	.asciz	"READ: '%s' is neither T nor F"
	.size	.L.str.139, 30

	.type	fio_rd_single,@object           # @fio_rd_single
	.local	fio_rd_single
	.comm	fio_rd_single,1,4
	.type	.L.str.140,@object              # @.str.140
.L.str.140:
	.asciz	"E%d"
	.size	.L.str.140, 4

	.type	.L.str.141,@object              # @.str.141
.L.str.141:
	.asciz	"INF"
	.size	.L.str.141, 4

	.type	.L.str.142,@object              # @.str.142
.L.str.142:
	.asciz	"INFINITY"
	.size	.L.str.142, 9

	.type	.L.str.143,@object              # @.str.143
.L.str.143:
	.asciz	"NAN"
	.size	.L.str.143, 4

	.type	fio_l_re,@object                # @fio_l_re
	.local	fio_l_re
	.comm	fio_l_re,8,4
	.type	fio_l_im,@object                # @fio_l_im
	.local	fio_l_im
	.comm	fio_l_im,8,4
	.type	.L.str.144,@object              # @.str.144
.L.str.144:
	.asciz	"unformatted record longer than RECL"
	.size	.L.str.144, 36

	.type	.L.str.145,@object              # @.str.145
.L.str.145:
	.asciz	"end of record on a READ with ADVANCE='NO'"
	.size	.L.str.145, 42

	.type	.L.str.146,@object              # @.str.146
.L.str.146:
	.asciz	"(A)"
	.size	.L.str.146, 4

	.type	.L.str.147,@object              # @.str.147
.L.str.147:
	.asciz	"out of memory for a NAMELIST record"
	.size	.L.str.147, 36

	.type	nml_tlen,@object                # @nml_tlen
	.local	nml_tlen
	.comm	nml_tlen,4,4
	.type	.L.str.148,@object              # @.str.148
.L.str.148:
	.asciz	"out of storage for a NAMELIST"
	.size	.L.str.148, 30

	.type	.L.str.149,@object              # @.str.149
.L.str.149:
	.asciz	" "
	.size	.L.str.149, 2

	.type	nml_tcap,@object                # @nml_tcap
	.local	nml_tcap
	.comm	nml_tcap,4,4
	.type	nml_text,@object                # @nml_text
	.local	nml_text
	.comm	nml_text,4,4
	.type	.L.str.150,@object              # @.str.150
.L.str.150:
	.asciz	"a subscript is no integer"
	.size	.L.str.150, 26

	.type	.L.str.151,@object              # @.str.151
.L.str.151:
	.asciz	"a section with a stride other than 1 is not supported"
	.size	.L.str.151, 54

	.type	.L.str.152,@object              # @.str.152
.L.str.152:
	.asciz	"a value before the first NAME="
	.size	.L.str.152, 31

	.type	.L.str.153,@object              # @.str.153
.L.str.153:
	.asciz	"a repeat count is not positive"
	.size	.L.str.153, 31

	.type	nml_cval,@object                # @nml_cval
	.local	nml_cval
	.comm	nml_cval,4,4
	.type	nml_casg,@object                # @nml_casg
	.local	nml_casg
	.comm	nml_casg,4,4
	.type	nml_pend,@object                # @nml_pend
	.local	nml_pend
	.comm	nml_pend,4,4
	.type	nml_pendcap,@object             # @nml_pendcap
	.local	nml_pendcap
	.comm	nml_pendcap,4,4
	.type	.L.str.154,@object              # @.str.154
.L.str.154:
	.asciz	"0.0"
	.size	.L.str.154, 4

	.type	.L.str.155,@object              # @.str.155
.L.str.155:
	.asciz	"(G23.16)"
	.size	.L.str.155, 9

	.type	.L.str.156,@object              # @.str.156
.L.str.156:
	.asciz	"(G15.8)"
	.size	.L.str.156, 8

	.type	.L.str.157,@object              # @.str.157
.L.str.157:
	.asciz	"a LOGICAL value is not T or F"
	.size	.L.str.157, 30

	.type	.L.str.158,@object              # @.str.158
.L.str.158:
	.asciz	"a CHARACTER value is not in quotes"
	.size	.L.str.158, 35

	.type	.L.str.159,@object              # @.str.159
.L.str.159:
	.asciz	"a value is no number"
	.size	.L.str.159, 21

	.type	fio_uend_init,@object           # @fio_uend_init
	.local	fio_uend_init
	.comm	fio_uend_init,1,4
	.type	.L.str.160,@object              # @.str.160
.L.str.160:
	.asciz	"cannot OPEN unit %d"
	.size	.L.str.160, 20

	.type	.L.str.161,@object              # @.str.161
.L.str.161:
	.asciz	"OPEN %s='%.*s' is not supported"
	.size	.L.str.161, 32

	.type	.L.str.162,@object              # @.str.162
.L.str.162:
	.asciz	"ACCESS"
	.size	.L.str.162, 7

	.type	.L.str.163,@object              # @.str.163
.L.str.163:
	.asciz	"FORM"
	.size	.L.str.163, 5

	.type	.L.str.164,@object              # @.str.164
.L.str.164:
	.asciz	"SCRATCH"
	.size	.L.str.164, 8

	.type	.L.str.165,@object              # @.str.165
.L.str.165:
	.asciz	"OPEN ACCESS='DIRECT' needs RECL="
	.size	.L.str.165, 33

	.type	.L.str.166,@object              # @.str.166
.L.str.166:
	.asciz	"FILE= names more than %d characters in OPEN"
	.size	.L.str.166, 44

	.type	.L.str.167,@object              # @.str.167
.L.str.167:
	.asciz	"OPEN BLANK= is NULL or ZERO"
	.size	.L.str.167, 28

	.type	.L.str.168,@object              # @.str.168
.L.str.168:
	.asciz	"OPEN ACTION= is READ, WRITE or READWRITE"
	.size	.L.str.168, 41

	.type	.L.str.169,@object              # @.str.169
.L.str.169:
	.asciz	"OPEN POSITION= is ASIS, REWIND or APPEND"
	.size	.L.str.169, 41

	.type	.L.str.170,@object              # @.str.170
.L.str.170:
	.asciz	"OPEN PAD='NO' is not supported"
	.size	.L.str.170, 31

	.type	.L.str.171,@object              # @.str.171
.L.str.171:
	.asciz	"OPEN DELIM= is APOSTROPHE, QUOTE or NONE"
	.size	.L.str.171, 41

	.type	.L.str.172,@object              # @.str.172
.L.str.172:
	.asciz	"OPEN STATUS='SCRATCH' has no FILE="
	.size	.L.str.172, 35

	.type	.L.str.173,@object              # @.str.173
.L.str.173:
	.asciz	"OPEN cannot create a scratch file"
	.size	.L.str.173, 34

	.type	.L.str.174,@object              # @.str.174
.L.str.174:
	.asciz	"OLD"
	.size	.L.str.174, 4

	.type	.L.str.175,@object              # @.str.175
.L.str.175:
	.asciz	"OPEN STATUS='OLD': no such file '%s'"
	.size	.L.str.175, 37

	.type	.L.str.176,@object              # @.str.176
.L.str.176:
	.asciz	"NEW"
	.size	.L.str.176, 4

	.type	.L.str.177,@object              # @.str.177
.L.str.177:
	.asciz	"OPEN STATUS='NEW': '%s' already exists"
	.size	.L.str.177, 39

	.type	.L.str.178,@object              # @.str.178
.L.str.178:
	.asciz	"OPEN cannot create '%s'"
	.size	.L.str.178, 24

	.type	.L.str.179,@object              # @.str.179
.L.str.179:
	.asciz	"REPLACE"
	.size	.L.str.179, 8

	.type	.L.str.180,@object              # @.str.180
.L.str.180:
	.asciz	"OPEN cannot open '%s'"
	.size	.L.str.180, 22

	.type	.L.str.181,@object              # @.str.181
.L.str.181:
	.asciz	"OPEN STATUS value is not supported"
	.size	.L.str.181, 35

	.type	.L.str.182,@object              # @.str.182
.L.str.182:
	.asciz	"OPEN ACTION='%s': '%s' can only be read"
	.size	.L.str.182, 40

	.type	.L.str.183,@object              # @.str.183
.L.str.183:
	.asciz	"DELETE"
	.size	.L.str.183, 7

	.type	.L.str.184,@object              # @.str.184
.L.str.184:
	.asciz	"KEEP"
	.size	.L.str.184, 5

	.type	.L.str.185,@object              # @.str.185
.L.str.185:
	.asciz	"CLOSE STATUS='%.*s' is not supported"
	.size	.L.str.185, 37

	.type	.L.str.186,@object              # @.str.186
.L.str.186:
	.asciz	"CLOSE STATUS='KEEP' of a scratch file"
	.size	.L.str.186, 38

	.type	.L.str.187,@object              # @.str.187
.L.str.187:
	.asciz	"REWIND: unit %d cannot be rewound"
	.size	.L.str.187, 34

	.type	.Lswitch.table.fio_fmt_use,@object # @switch.table.fio_fmt_use
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.Lswitch.table.fio_fmt_use:
	.word	.L.str.86
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.86
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.86
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.87
	.word	.L.str.86
	.size	.Lswitch.table.fio_fmt_use, 72

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git ff21dcaf16033c08d9d404c51fe5a1e1b353237f)"
	.section	".note.GNU-stack","",@progbits
