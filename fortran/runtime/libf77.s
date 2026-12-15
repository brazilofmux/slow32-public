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
	.globl	f77_allocate                    # -- Begin function f77_allocate
	.p2align	2
	.type	f77_allocate,@function
f77_allocate:                           # @f77_allocate
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	beq r5, r0, .LBB17_2
.LBB17_1:
	ldw r1, r5+0
	bne r1, r0, .LBB17_9
.LBB17_2:
	beq r3, r0, .LBB17_5
.LBB17_3:
	beq r5, r0, .LBB17_10
.LBB17_4:
	lui r1, 1
	addi r1, r1, 918
	stw r5+0, r1
	jal r0, .LBB17_9
.LBB17_5:
	add r12, r5, r0
	addi r1, r0, 1
	sgt r1, r4, r1
	sub r1, r0, r1
	add r11, r4, r0
	xori r3, r4, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB17_7
.LBB17_6:
	add r3, r1, r0
	add r11, r1, r0
	jal r31, al_add
	add r3, r11, r0
	jal r0, .LBB17_9
.LBB17_7:
	beq r12, r0, .LBB17_12
.LBB17_8:
	lui r1, 1
	addi r1, r1, 918
	stw r12+0, r1
	add r3, r0, r0
.LBB17_9:
	add r1, r3, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB17_10:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str)
	addi r4, r4, %lo(.L.str)
.LBB17_11:
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB17_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.1)
	addi r4, r4, %lo(.L.str.1)
	add r5, r11, r0
	jal r0, .LBB17_11
.Lfunc_end17:
	.size	f77_allocate, .Lfunc_end17-f77_allocate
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
	ble r1, r16, .LBB18_8
.LBB18_1:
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
	beq r1, r0, .LBB18_13
.LBB18_2:
	stw r13+%lo(al_used), r0
	addi r1, r0, 1
	blt r16, r1, .LBB18_7
.LBB18_3:
	addi r17, r0, 2
	add r18, r12, r0
	jal r0, .LBB18_5
.LBB18_4:
	addi r16, r16, -1
	addi r18, r18, 4
	beq r16, r0, .LBB18_7
.LBB18_5:
	ldw r3, r18+0
	bltu r3, r17, .LBB18_4
.LBB18_6:
	jal r31, al_add
	jal r0, .LBB18_4
.LBB18_7:
	add r3, r12, r0
	jal r31, free
.LBB18_8:
	srli r1, r11, 3
	lui r3, 648056
	addi r3, r3, -1615
	mul r6, r1, r3
	ldw r1, r14+%lo(al_cap)
	addi r3, r1, -1
	ldw r4, r15+%lo(al_set)
	addi r5, r0, 1
.LBB18_9:
	and r6, r6, r3
	slli r1, r6, 2
	add r1, r4, r1
	ldw r7, r1+0
	addi r6, r6, 1
	bgtu r7, r5, .LBB18_9
.LBB18_10:
	bne r7, r0, .LBB18_12
.LBB18_11:
	ldw r3, r13+%lo(al_used)
	addi r3, r3, 1
	stw r13+%lo(al_used), r3
.LBB18_12:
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
.LBB18_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.50)
	addi r4, r4, %lo(.L.str.50)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end18:
	.size	al_add, .Lfunc_end18-al_add
                                        # -- End function
	.globl	f77_deallocate                  # -- Begin function f77_deallocate
	.p2align	2
	.type	f77_deallocate,@function
f77_deallocate:                         # @f77_deallocate
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	beq r4, r0, .LBB19_2
.LBB19_1:
	ldw r1, r4+0
	bne r1, r0, .LBB19_14
.LBB19_2:
	beq r3, r0, .LBB19_11
.LBB19_3:
	lui r1, %hi(al_cap)
	ldw r1, r1+%lo(al_cap)
	beq r1, r0, .LBB19_9
.LBB19_4:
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
	beq r8, r0, .LBB19_9
.LBB19_5:
	beq r8, r3, .LBB19_8
.LBB19_6:
	addi r6, r6, 1
	and r6, r6, r1
	slli r7, r6, 2
	add r7, r5, r7
	ldw r8, r7+0
	beq r8, r0, .LBB19_9
.LBB19_7:
	bne r8, r3, .LBB19_6
.LBB19_8:
	addi r1, r0, 1
	stw r7+0, r1
	jal r31, free
	jal r0, .LBB19_13
.LBB19_9:
	beq r4, r0, .LBB19_15
.LBB19_10:
	addi r1, r0, 2
	stw r4+0, r1
	jal r0, .LBB19_14
.LBB19_11:
	beq r4, r0, .LBB19_16
.LBB19_12:
	addi r1, r0, 1
	stw r4+0, r1
.LBB19_13:
	add r3, r0, r0
.LBB19_14:
	add r1, r3, r0
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.LBB19_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.3)
	addi r4, r4, %lo(.L.str.3)
	jal r0, .LBB19_17
.LBB19_16:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.2)
	addi r4, r4, %lo(.L.str.2)
.LBB19_17:
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end19:
	.size	f77_deallocate, .Lfunc_end19-f77_deallocate
                                        # -- End function
	.globl	f77_need_allocated              # -- Begin function f77_need_allocated
	.p2align	2
	.type	f77_need_allocated,@function
f77_need_allocated:                     # @f77_need_allocated
# %bb.0:
	beq r3, r0, .LBB20_2
.LBB20_1:
	jalr r0, r31, 0
.LBB20_2:
	addi sp, sp, -4
	stw sp+0, lr
	add r6, r4, r0
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.4)
	addi r4, r4, %lo(.L.str.4)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end20:
	.size	f77_need_allocated, .Lfunc_end20-f77_need_allocated
                                        # -- End function
	.globl	f77_dealloc_auto                # -- Begin function f77_dealloc_auto
	.p2align	2
	.type	f77_dealloc_auto,@function
f77_dealloc_auto:                       # @f77_dealloc_auto
# %bb.0:
	beq r3, r0, .LBB21_8
.LBB21_1:
	lui r1, %hi(al_cap)
	ldw r1, r1+%lo(al_cap)
	beq r1, r0, .LBB21_7
.LBB21_2:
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
	beq r7, r0, .LBB21_7
.LBB21_3:
	beq r7, r3, .LBB21_6
.LBB21_4:
	addi r5, r5, 1
	and r5, r5, r1
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB21_7
.LBB21_5:
	bne r7, r3, .LBB21_4
.LBB21_6:
	addi r1, r0, 1
	stw r6+0, r1
.LBB21_7:
	jal r0, free
.LBB21_8:
	jalr r0, r31, 0
.Lfunc_end21:
	.size	f77_dealloc_auto, .Lfunc_end21-f77_dealloc_auto
                                        # -- End function
	.globl	f77_dfl_fill                    # -- Begin function f77_dfl_fill
	.p2align	2
	.type	f77_dfl_fill,@function
f77_dfl_fill:                           # @f77_dfl_fill
# %bb.0:
	beq r3, r0, .LBB22_8
.LBB22_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r6, r0
	addi r1, r0, 1
	blt r6, r1, .LBB22_7
.LBB22_2:
	add r12, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	jal r0, .LBB22_5
.LBB22_3:
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
.LBB22_4:
	addi r11, r11, -1
	add r14, r14, r12
	beq r11, r0, .LBB22_7
.LBB22_5:
	add r3, r14, r0
	beq r13, r0, .LBB22_3
.LBB22_6:
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	jal r0, .LBB22_4
.LBB22_7:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB22_8:
	jalr r0, r31, 0
.Lfunc_end22:
	.size	f77_dfl_fill, .Lfunc_end22-f77_dfl_fill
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
	blt r4, r14, .LBB23_11
.LBB23_1:
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r15, %hi(al_cap)
	lui r1, 648056
	addi r16, r1, -1615
	lui r17, %hi(al_set)
	add r18, r0, r0
	jal r0, .LBB23_5
.LBB23_2:
	stw r6+0, r14
.LBB23_3:
	ldw r3, r19+0
	jal r31, free
	stw r19+0, r0
.LBB23_4:
	addi r18, r18, 1
	beq r18, r12, .LBB23_11
.LBB23_5:
	mul r1, r18, r11
	add r19, r13, r1
	ldw r1, r19+0
	beq r1, r0, .LBB23_4
.LBB23_6:
	ldw r3, r15+%lo(al_cap)
	beq r3, r0, .LBB23_3
.LBB23_7:
	srli r4, r1, 3
	mul r5, r4, r16
	addi r3, r3, -1
	ldw r4, r17+%lo(al_set)
	and r5, r3, r5
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB23_3
.LBB23_8:
	beq r7, r1, .LBB23_2
.LBB23_9:
	addi r5, r5, 1
	and r5, r5, r3
	slli r6, r5, 2
	add r6, r4, r6
	ldw r7, r6+0
	beq r7, r0, .LBB23_3
.LBB23_10:
	bne r7, r1, .LBB23_9
	jal r0, .LBB23_2
.LBB23_11:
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
.Lfunc_end23:
	.size	f77_dta_free, .Lfunc_end23-f77_dta_free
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
	beq r1, r0, .LBB24_20
.LBB24_1:
	add r13, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r1, r0, 1
	add r15, r1, r0
	blt r4, r1, .LBB24_4
.LBB24_2:
	addi r3, r12, 4
	addi r15, r0, 1
	addi r4, r0, 0
	add r5, r11, r0
.LBB24_3:
	ldw r6, r3+0
	sgt r7, r6, r4
	mul r6, r6, r15
	sub r7, r0, r7
	and r15, r6, r7
	addi r5, r5, -1
	addi r3, r3, 8
	bne r5, r0, .LBB24_3
.LBB24_4:
	mul r3, r15, r13
	xori r4, r3, 1
	sgt r1, r3, r1
	sub r1, r0, r1
	and r1, r4, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB24_21
.LBB24_5:
	add r14, r1, r0
	add r3, r1, r0
	jal r31, al_add
	addi r3, sp, 4
	addi r5, r0, 28
	add r4, r0, r0
	jal r31, memset
	addi r16, r0, 1
	blt r15, r16, .LBB24_17
.LBB24_6:
	addi r17, r12, 8
	addi r18, r12, 4
	addi r19, r0, 1
	add r20, r0, r0
	jal r0, .LBB24_8
.LBB24_7:
	addi r20, r20, 1
	beq r20, r15, .LBB24_17
.LBB24_8:
	blt r11, r19, .LBB24_12
.LBB24_9:
	addi r1, sp, 4
	add r3, r17, r0
	add r5, r11, r0
	add r4, r0, r0
.LBB24_10:
	ldw r6, r1+0
	ldw r7, r3+0
	mul r6, r7, r6
	add r4, r6, r4
	addi r5, r5, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r5, r0, .LBB24_10
.LBB24_11:
	mul r1, r4, r13
	jal r0, .LBB24_13
.LBB24_12:
	add r1, r0, r0
.LBB24_13:
	mul r3, r20, r13
	add r3, r14, r3
	ldw r4, r12+0
	add r4, r4, r1
	add r5, r13, r0
	jal r31, memcpy
	blt r11, r19, .LBB24_7
.LBB24_14:
	addi r1, sp, 4
	add r3, r18, r0
	add r4, r11, r0
.LBB24_15:
	ldw r5, r1+0
	addi r5, r5, 1
	stw r1+0, r5
	ldw r6, r3+0
	blt r5, r6, .LBB24_7
.LBB24_16:
	stw r1+0, r0
	addi r4, r4, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r4, r0, .LBB24_15
	jal r0, .LBB24_7
.LBB24_17:
	stw r12+0, r14
	blt r11, r16, .LBB24_20
.LBB24_18:
	addi r1, r12, 4
.LBB24_19:
	stw r1+4, r16
	ldw r3, r1+0
	mul r16, r3, r16
	addi r11, r11, -1
	addi r1, r1, 8
	bne r11, r0, .LBB24_19
.LBB24_20:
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
.LBB24_21:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.5)
	addi r4, r4, %lo(.L.str.5)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end24:
	.size	f77_dta_dup, .Lfunc_end24-f77_dta_dup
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
	beq r3, r0, .LBB25_11
.LBB25_1:
	addi r1, r0, 1
	blt r4, r1, .LBB25_10
.LBB25_2:
	addi r6, r3, 4
	addi r7, r0, 2
	add r8, r4, r0
	jal r0, .LBB25_4
.LBB25_3:
	mul r1, r9, r1
	addi r8, r8, -1
	addi r6, r6, 8
	beq r8, r0, .LBB25_10
.LBB25_4:
	ldw r9, r6+0
	blt r9, r7, .LBB25_3
.LBB25_5:
	ldw r10, r6+4
	beq r10, r1, .LBB25_3
.LBB25_6:
	add r11, r3, r0
	addi r3, r3, 4
	addi r1, r0, 1
	add r12, r4, r0
.LBB25_7:
	ldw r6, r3+0
	mul r1, r6, r1
	addi r4, r4, -1
	addi r3, r3, 8
	bne r4, r0, .LBB25_7
.LBB25_8:
	add r14, r5, r0
	mul r13, r1, r5
	xori r1, r13, 1
	addi r3, r0, 1
	sgt r3, r13, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB25_13
.LBB25_9:
	addi r7, r0, 1
	add r3, r11, r0
	add r4, r12, r0
	add r5, r14, r0
	add r6, r1, r0
	add r11, r1, r0
	jal r31, f77_as_walk
	add r1, r11, r0
	jal r0, .LBB25_12
.LBB25_10:
	ldw r1, r3+0
	jal r0, .LBB25_12
.LBB25_11:
	add r1, r0, r0
.LBB25_12:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB25_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	add r5, r13, r0
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end25:
	.size	f77_as_pack, .Lfunc_end25-f77_as_pack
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
	blt r14, r1, .LBB26_3
.LBB26_1:
	addi r5, r3, 4
	addi r15, r0, 1
	add r6, r14, r0
.LBB26_2:
	stw r4+0, r0
	ldw r7, r5+0
	mul r15, r7, r15
	addi r6, r6, -1
	addi r5, r5, 8
	addi r4, r4, 4
	bne r6, r0, .LBB26_2
.LBB26_3:
	blt r15, r1, .LBB26_18
.LBB26_4:
	ldw r16, r3+0
	addi r17, r3, 4
	addi r18, r3, 8
	addi r19, r0, 1
	add r20, r0, r0
	jal r0, .LBB26_6
.LBB26_5:
	addi r20, r20, 1
	beq r20, r15, .LBB26_18
.LBB26_6:
	addi r1, sp, 4
	blt r14, r19, .LBB26_10
.LBB26_7:
	add r3, r18, r0
	add r5, r14, r0
	add r4, r0, r0
.LBB26_8:
	ldw r6, r1+0
	ldw r7, r3+0
	mul r6, r7, r6
	add r4, r6, r4
	addi r5, r5, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r5, r0, .LBB26_8
.LBB26_9:
	mul r1, r4, r13
	jal r0, .LBB26_11
.LBB26_10:
	add r1, r0, r0
.LBB26_11:
	add r4, r16, r1
	mul r1, r20, r13
	beq r11, r0, .LBB26_13
.LBB26_12:
	add r3, r12, r1
	jal r0, .LBB26_14
.LBB26_13:
	add r1, r12, r1
	add r3, r4, r0
	add r4, r1, r0
.LBB26_14:
	add r5, r13, r0
	jal r31, memcpy
	blt r14, r19, .LBB26_5
.LBB26_15:
	addi r1, sp, 4
	add r3, r17, r0
	add r4, r14, r0
.LBB26_16:
	ldw r5, r1+0
	addi r5, r5, 1
	stw r1+0, r5
	ldw r6, r3+0
	blt r5, r6, .LBB26_5
.LBB26_17:
	stw r1+0, r0
	addi r4, r4, -1
	addi r3, r3, 8
	addi r1, r1, 4
	bne r4, r0, .LBB26_16
	jal r0, .LBB26_5
.LBB26_18:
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
.Lfunc_end26:
	.size	f77_as_walk, .Lfunc_end26-f77_as_walk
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
	beq r1, r0, .LBB27_3
.LBB27_1:
	add r12, r1, r0
	addi r3, r0, 256
	jal r31, malloc
	stw r12+0, r1
	beq r1, r0, .LBB27_3
.LBB27_2:
	stw r12+4, r0
	stw r12+8, r11
	stw r12+12, r11
	add r1, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB27_3:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.51)
	addi r4, r4, %lo(.L.str.51)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end27:
	.size	f77_vec_new, .Lfunc_end27-f77_vec_new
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
	bne r1, r0, .LBB28_4
.LBB28_1:
	ldw r1, r11+12
	beq r5, r1, .LBB28_4
.LBB28_2:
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
	beq r1, r0, .LBB28_8
.LBB28_3:
	stw r11+0, r1
	stw r11+12, r13
	add r4, r12, r0
.LBB28_4:
	ldw r3, r11+4
	ldw r1, r11+8
	bne r3, r1, .LBB28_7
.LBB28_5:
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
	beq r1, r0, .LBB28_8
.LBB28_6:
	stw r11+0, r1
	ldw r1, r11+8
	slli r1, r1, 1
	stw r11+8, r1
	add r4, r12, r0
.LBB28_7:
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
.LBB28_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.51)
	addi r4, r4, %lo(.L.str.51)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end28:
	.size	f77_vec_pushn, .Lfunc_end28-f77_vec_pushn
                                        # -- End function
	.globl	f77_vec_push                    # -- Begin function f77_vec_push
	.p2align	2
	.type	f77_vec_push,@function
f77_vec_push:                           # @f77_vec_push
# %bb.0:
	addi r5, r0, 16
	jal r0, f77_vec_pushn
.Lfunc_end29:
	.size	f77_vec_push, .Lfunc_end29-f77_vec_push
                                        # -- End function
	.globl	f77_vec_count                   # -- Begin function f77_vec_count
	.p2align	2
	.type	f77_vec_count,@function
f77_vec_count:                          # @f77_vec_count
# %bb.0:
	ldw r1, r3+4
	jalr r0, r31, 0
.Lfunc_end30:
	.size	f77_vec_count, .Lfunc_end30-f77_vec_count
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
.Lfunc_end31:
	.size	f77_vec_take, .Lfunc_end31-f77_vec_take
                                        # -- End function
	.globl	f77_as_unpack                   # -- Begin function f77_as_unpack
	.p2align	2
	.type	f77_as_unpack,@function
f77_as_unpack:                          # @f77_as_unpack
# %bb.0:
	beq r3, r0, .LBB32_3
.LBB32_1:
	ldw r1, r3+0
	beq r6, r1, .LBB32_3
.LBB32_2:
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
.LBB32_3:
	jalr r0, r31, 0
.Lfunc_end32:
	.size	f77_as_unpack, .Lfunc_end32-f77_as_unpack
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cpu_time_r
	.type	.LCPI33_0,@object
.LCPI33_0:
	.quad	0x412e848000000000              # double 1.0E+6
	.size	.LCPI33_0, 8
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
	lui r1, %hi(.LCPI33_0)
	addi r1, r1, %lo(.LCPI33_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	fcvt.s.d r1, r4
	stw r11+0, r1
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end33:
	.size	f77_cpu_time_r, .Lfunc_end33-f77_cpu_time_r
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_cpu_time_d
	.type	.LCPI34_0,@object
.LCPI34_0:
	.quad	0x412e848000000000              # double 1.0E+6
	.size	.LCPI34_0, 8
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
	lui r1, %hi(.LCPI34_0)
	addi r1, r1, %lo(.LCPI34_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	stw r11+4, r5
	stw r11+0, r4
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end34:
	.size	f77_cpu_time_d, .Lfunc_end34-f77_cpu_time_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_fraction
	.type	.LCPI35_0,@object
.LCPI35_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI35_0, 8
	.text
	.globl	f77_fraction
	.p2align	2
	.type	f77_fraction,@function
f77_fraction:                           # @f77_fraction
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI35_0)
	addi r1, r1, %lo(.LCPI35_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r6, r4
	bne r1, r0, .LBB35_2
.LBB35_1:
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
.LBB35_2:
	add r1, r6, r0
	add r2, r7, r0
	jalr r0, r31, 0
.Lfunc_end35:
	.size	f77_fraction, .Lfunc_end35-f77_fraction
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_set_exponent
	.type	.LCPI36_0,@object
.LCPI36_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI36_0, 8
	.text
	.globl	f77_set_exponent
	.p2align	2
	.type	f77_set_exponent,@function
f77_set_exponent:                       # @f77_set_exponent
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI36_0)
	addi r1, r1, %lo(.LCPI36_0)
	ldw r9, r1+4
	ldw r8, r1+0
	feq.d r1, r6, r8
	bne r1, r0, .LBB36_2
.LBB36_1:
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
.LBB36_2:
	add r1, r6, r0
	add r2, r7, r0
	jalr r0, r31, 0
.Lfunc_end36:
	.size	f77_set_exponent, .Lfunc_end36-f77_set_exponent
                                        # -- End function
	.globl	f77_scale                       # -- Begin function f77_scale
	.p2align	2
	.type	f77_scale,@function
f77_scale:                              # @f77_scale
# %bb.0:
	add r9, r4, r0
	add r8, r3, r0
	beq r6, r0, .LBB37_2
.LBB37_1:
	add r3, r8, r0
	add r4, r9, r0
	jal r0, ldexp
.LBB37_2:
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
.Lfunc_end37:
	.size	f77_scale, .Lfunc_end37-f77_scale
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_nearest
	.type	.LCPI38_0,@object
.LCPI38_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI38_0, 8
	.type	.LCPI38_2,@object
.LCPI38_2:
	.word	0xff800000                      # float -Inf
	.word	0x7f800000                      # float +Inf
	.size	.LCPI38_2, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI38_1,@object
.LCPI38_1:
	.quad	0xfff0000000000000              # double -Inf
	.quad	0x7ff0000000000000              # double +Inf
	.size	.LCPI38_1, 16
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
	lui r1, %hi(.LCPI38_0)
	addi r1, r1, %lo(.LCPI38_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r10, r4
	xori r1, r1, 1
	beq r1, r0, .LBB38_4
.LBB38_1:
	add r8, r3, r0
	beq r7, r0, .LBB38_3
.LBB38_2:
	flt.d r1, r4, r10
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI38_1)
	addi r3, r3, %lo(.LCPI38_1)
	add r1, r3, r1
	ldw r6, r1+4
	ldw r5, r1+0
	add r3, r8, r0
	add r4, r9, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jal r0, nextafter
.LBB38_3:
	fcvt.s.d r3, r8
	flt.d r1, r4, r10
	sub r1, r0, r1
	andi r1, r1, 4
	lui r4, %hi(.LCPI38_2)
	addi r4, r4, %lo(.LCPI38_2)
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
.LBB38_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.7)
	addi r4, r4, %lo(.L.str.7)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end38:
	.size	f77_nearest, .Lfunc_end38-f77_nearest
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_spacing
	.type	.LCPI39_0,@object
.LCPI39_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI39_0, 8
	.type	.LCPI39_1,@object
.LCPI39_1:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI39_1, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI39_2,@object
.LCPI39_2:
	.quad	0x0010000000000000              # double 2.2250738585072014E-308
	.quad	0x3810000000000000              # double 1.1754943508222875E-38
	.size	.LCPI39_2, 16
	.text
	.globl	f77_spacing
	.p2align	2
	.type	f77_spacing,@function
f77_spacing:                            # @f77_spacing
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI39_0)
	addi r1, r1, %lo(.LCPI39_0)
	ldw r9, r1+4
	ldw r8, r1+0
	feq.d r1, r6, r8
	xori r1, r1, 1
	bne r1, r0, .LBB39_2
.LBB39_1:
	addi r1, r0, 0
	seq r1, r5, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI39_2)
	addi r3, r3, %lo(.LCPI39_2)
	add r1, r3, r1
	ldw r5, r1+4
	ldw r4, r1+0
	jal r0, .LBB39_6
.LBB39_2:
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
	bge r5, r1, .LBB39_4
.LBB39_3:
	andi r1, r11, 8
	lui r3, %hi(.LCPI39_2)
	addi r3, r3, %lo(.LCPI39_2)
	add r1, r3, r1
	ldw r5, r1+4
	ldw r4, r1+0
	jal r0, .LBB39_5
.LBB39_4:
	lui r1, %hi(.LCPI39_1)
	addi r1, r1, %lo(.LCPI39_1)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, ldexp
	add r4, r1, r0
	add r5, r2, r0
.LBB39_5:
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB39_6:
	add r1, r4, r0
	add r2, r5, r0
	jalr r0, r31, 0
.Lfunc_end39:
	.size	f77_spacing, .Lfunc_end39-f77_spacing
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_rrspacing
	.type	.LCPI40_0,@object
.LCPI40_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI40_0, 8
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
	lui r1, %hi(.LCPI40_0)
	addi r1, r1, %lo(.LCPI40_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r6, r4
	bne r1, r0, .LBB40_2
.LBB40_1:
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
.LBB40_2:
	add r1, r4, r0
	add r2, r5, r0
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end40:
	.size	f77_rrspacing, .Lfunc_end40-f77_rrspacing
                                        # -- End function
	.globl	f77_modulo_i                    # -- Begin function f77_modulo_i
	.p2align	2
	.type	f77_modulo_i,@function
f77_modulo_i:                           # @f77_modulo_i
# %bb.0:
	beq r4, r0, .LBB41_2
.LBB41_1:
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
.LBB41_2:
	addi sp, sp, -4
	stw sp+0, lr
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.8)
	addi r4, r4, %lo(.L.str.8)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end41:
	.size	f77_modulo_i, .Lfunc_end41-f77_modulo_i
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_modulo_d
	.type	.LCPI42_0,@object
.LCPI42_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI42_0, 8
	.type	.LCPI42_2,@object
.LCPI42_2:
	.quad	0xb690000000000000              # double -7.0064923216240854E-46
	.size	.LCPI42_2, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI42_1,@object
.LCPI42_1:
	.word	0x00000000                      # float 0
	.size	.LCPI42_1, 4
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
	beq r7, r0, .LBB42_3
.LBB42_1:
	add r3, r4, r0
	add r4, r5, r0
	add r5, r12, r0
	add r6, r13, r0
	jal r31, fmod
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI42_0)
	addi r1, r1, %lo(.LCPI42_0)
	ldw r7, r1+4
	ldw r6, r1+0
	feq.d r1, r4, r6
	xori r1, r1, 1
	bne r1, r0, .LBB42_6
.LBB42_2:
	add r3, r6, r0
	add r4, r7, r0
	jal r0, .LBB42_5
.LBB42_3:
	fcvt.s.d r3, r4
	fcvt.s.d r11, r12
	add r4, r11, r0
	jal r31, fmodf
	lui r3, %hi(.LCPI42_1)
	ldw r3, r3+%lo(.LCPI42_1)
	feq.s r4, r1, r3
	xori r4, r4, 1
	bne r4, r0, .LBB42_7
.LBB42_4:
	lui r1, %hi(.LCPI42_0)
	addi r1, r1, %lo(.LCPI42_0)
	ldw r4, r1+4
	ldw r3, r1+0
.LBB42_5:
	add r5, r12, r0
	add r6, r13, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jal r0, copysign
.LBB42_6:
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
	jal r0, .LBB42_8
.LBB42_7:
	flt.s r3, r1, r3
	lui r4, %hi(.LCPI42_2)
	addi r4, r4, %lo(.LCPI42_2)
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
.LBB42_8:
	add r1, r6, r0
	add r2, r7, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end42:
	.size	f77_modulo_d, .Lfunc_end42-f77_modulo_d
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
	beq r18, r0, .LBB43_6
.LBB43_1:
	ldw r1, r14+20
	addi r6, r1, 1900
	ldw r1, r14+16
	addi r7, r1, 1
	ldw r8, r14+12
	lui r5, %hi(.L.str.9)
	addi r5, r5, %lo(.L.str.9)
	addi r3, sp, 4
	addi r4, r0, 16
	jal r31, snprintf
	addi r1, r0, 1
	blt r17, r1, .LBB43_6
.LBB43_2:
	addi r1, r0, 32
	addi r3, r0, 7
	add r4, r0, r0
	jal r0, .LBB43_4
.LBB43_3:
	add r6, r18, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r17, r4, .LBB43_6
.LBB43_4:
	add r5, r1, r0
	bgtu r4, r3, .LBB43_3
.LBB43_5:
	addi r5, sp, 4
	add r5, r5, r4
	ldbu r5, r5+0
	jal r0, .LBB43_3
.LBB43_6:
	lui r17, 67109
	beq r16, r0, .LBB43_12
.LBB43_7:
	ldw r6, r14+8
	ldw r7, r14+4
	ldw r8, r14+0
	ldw r1, sp+36
	addi r3, r17, -557
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 6
	add r9, r1, r3
	lui r5, %hi(.L.str.10)
	addi r5, r5, %lo(.L.str.10)
	addi r3, sp, 4
	addi r4, r0, 16
	jal r31, snprintf
	addi r1, r0, 1
	blt r15, r1, .LBB43_12
.LBB43_8:
	addi r1, r0, 32
	addi r3, r0, 9
	add r4, r0, r0
	jal r0, .LBB43_10
.LBB43_9:
	add r6, r16, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r15, r4, .LBB43_12
.LBB43_10:
	add r5, r1, r0
	bgtu r4, r3, .LBB43_9
.LBB43_11:
	addi r5, sp, 4
	add r5, r5, r4
	ldbu r5, r5+0
	jal r0, .LBB43_9
.LBB43_12:
	beq r13, r0, .LBB43_18
.LBB43_13:
	addi r1, r0, 1
	blt r12, r1, .LBB43_18
.LBB43_14:
	addi r1, r0, 32
	addi r3, r0, 4
	lui r4, %hi(.L.str.11)
	addi r4, r4, %lo(.L.str.11)
	add r5, r0, r0
	jal r0, .LBB43_16
.LBB43_15:
	add r7, r13, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r12, r5, .LBB43_18
.LBB43_16:
	add r6, r1, r0
	bgtu r5, r3, .LBB43_15
.LBB43_17:
	add r6, r5, r4
	ldbu r6, r6+0
	jal r0, .LBB43_15
.LBB43_18:
	beq r11, r0, .LBB43_20
.LBB43_19:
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
.LBB43_20:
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
.Lfunc_end43:
	.size	f77_date_and_time, .Lfunc_end43-f77_date_and_time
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
	beq r13, r0, .LBB44_2
.LBB44_1:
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
.LBB44_2:
	beq r12, r0, .LBB44_4
.LBB44_3:
	addi r1, r0, 1000
	stw r12+0, r1
.LBB44_4:
	beq r11, r0, .LBB44_6
.LBB44_5:
	addi r1, r14, -1
	stw r11+0, r1
.LBB44_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end44:
	.size	f77_system_clock, .Lfunc_end44-f77_system_clock
                                        # -- End function
	.globl	f77_random_seed                 # -- Begin function f77_random_seed
	.p2align	2
	.type	f77_random_seed,@function
f77_random_seed:                        # @f77_random_seed
# %bb.0:
	beq r3, r0, .LBB45_2
.LBB45_1:
	addi r1, r0, 4
	stw r3+0, r1
.LBB45_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r11, %hi(f77_rng)
	addi r11, r11, %lo(f77_rng)
	addi r1, r0, 16
	beq r5, r0, .LBB45_5
.LBB45_3:
	add r6, r0, r0
.LBB45_4:
	add r7, r6, r11
	ldw r7, r7+0
	add r8, r5, r6
	stw r8+0, r7
	addi r6, r6, 4
	bne r6, r1, .LBB45_4
.LBB45_5:
	lui r12, %hi(f77_rng+4)
	lui r13, %hi(f77_rng+8)
	lui r14, %hi(f77_rng+12)
	beq r4, r0, .LBB45_10
.LBB45_6:
	add r6, r0, r0
.LBB45_7:
	add r7, r4, r6
	ldw r7, r7+0
	add r8, r6, r11
	stw r8+0, r7
	addi r6, r6, 4
	bne r6, r1, .LBB45_7
.LBB45_8:
	ldw r1, r11+0
	ldw r6, r12+%lo(f77_rng+4)
	or  r1, r6, r1
	ldw r6, r13+%lo(f77_rng+8)
	or  r1, r1, r6
	ldw r6, r14+%lo(f77_rng+12)
	or  r1, r1, r6
	bne r1, r0, .LBB45_10
.LBB45_9:
	addi r1, r0, 1
	stw r11+0, r1
.LBB45_10:
	bne r3, r0, .LBB45_15
.LBB45_11:
	bne r4, r0, .LBB45_15
.LBB45_12:
	bne r5, r0, .LBB45_15
.LBB45_13:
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
	bne r1, r0, .LBB45_15
.LBB45_14:
	addi r1, r0, 1
	stw r11+0, r1
.LBB45_15:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end45:
	.size	f77_random_seed, .Lfunc_end45-f77_random_seed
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
	beq r4, r0, .LBB46_2
.LBB46_1:
	ldw r1, r4+4
	addi r5, r0, 4
	blt r1, r5, .LBB46_12
.LBB46_2:
	beq r11, r0, .LBB46_4
.LBB46_3:
	ldw r1, r11+4
	addi r5, r0, 3
	ble r1, r5, .LBB46_12
.LBB46_4:
	beq r4, r0, .LBB46_7
.LBB46_5:
	ldw r1, r4+0
	ldw r4, r4+8
	slli r5, r4, 2
	addi r6, r0, 16
	add r7, r0, r0
.LBB46_6:
	ldw r8, r1+0
	addi r4, sp, 20
	add r9, r4, r7
	stw r9+0, r8
	addi r7, r7, 4
	add r1, r1, r5
	bne r7, r6, .LBB46_6
	jal r0, .LBB46_8
.LBB46_7:
	add r4, r0, r0
.LBB46_8:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	addi r5, sp, 4
	and r1, r5, r1
	xor r5, r5, r1
	jal r31, f77_random_seed
	beq r11, r0, .LBB46_11
.LBB46_9:
	addi r1, sp, 4
	addi r3, r0, 4
	add r4, r0, r0
.LBB46_10:
	ldw r5, r1+0
	ldw r6, r11+0
	ldw r7, r11+8
	mul r7, r7, r4
	slli r7, r7, 2
	add r6, r6, r7
	stw r6+0, r5
	addi r4, r4, 1
	addi r1, r1, 4
	bne r4, r3, .LBB46_10
.LBB46_11:
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.LBB46_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.12)
	addi r4, r4, %lo(.L.str.12)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end46:
	.size	f77_random_seed_d, .Lfunc_end46-f77_random_seed_d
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
	beq r9, r0, .LBB47_5
.LBB47_1:
	add r11, r9, r0
	ldw r1, r9+4
	addi r9, r0, 7
	ble r1, r9, .LBB47_6
.LBB47_2:
	addi r12, sp, 4
	add r9, r12, r0
	jal r31, f77_date_and_time
	addi r1, r0, 8
	add r3, r0, r0
.LBB47_3:
	ldw r4, r12+0
	ldw r5, r11+0
	ldw r6, r11+8
	mul r6, r6, r3
	slli r6, r6, 2
	add r5, r5, r6
	stw r5+0, r4
	addi r3, r3, 1
	addi r12, r12, 4
	bne r3, r1, .LBB47_3
.LBB47_4:
	ldw r12, sp+36
	ldw r11, sp+40
	ldw lr, sp+0
	addi sp, sp, 44
	jalr r0, r31, 0
.LBB47_5:
	add r9, r0, r0
	ldw r12, sp+36
	ldw r11, sp+40
	ldw lr, sp+0
	addi sp, sp, 44
	jal r0, f77_date_and_time
.LBB47_6:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.13)
	addi r4, r4, %lo(.L.str.13)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end47:
	.size	f77_date_and_time_d, .Lfunc_end47-f77_date_and_time_d
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_random_r
	.type	.LCPI48_0,@object
.LCPI48_0:
	.word	0x33800000                      # float 5.96046448E-8
	.size	.LCPI48_0, 4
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
	lui r4, %hi(.LCPI48_0)
	ldw r4, r4+%lo(.LCPI48_0)
	fmul.s r1, r1, r4
	stw r3+0, r1
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end48:
	.size	f77_random_r, .Lfunc_end48-f77_random_r
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_random_d
	.type	.LCPI49_0,@object
.LCPI49_0:
	.quad	0x4190000000000000              # double 67108864
	.size	.LCPI49_0, 8
	.type	.LCPI49_1,@object
.LCPI49_1:
	.quad	0x3ca0000000000000              # double 1.1102230246251565E-16
	.size	.LCPI49_1, 8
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
	lui r6, %hi(.LCPI49_0)
	addi r6, r6, %lo(.LCPI49_0)
	ldw r9, r6+4
	ldw r8, r6+0
	fmul.d r4, r4, r8
	fcvt.d.wu r6, r1
	fadd.d r4, r4, r6
	lui r1, %hi(.LCPI49_1)
	addi r1, r1, %lo(.LCPI49_1)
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
.Lfunc_end49:
	.size	f77_random_d, .Lfunc_end49-f77_random_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_random_desc
	.type	.LCPI50_0,@object
.LCPI50_0:
	.quad	0x4190000000000000              # double 67108864
	.size	.LCPI50_0, 8
	.type	.LCPI50_1,@object
.LCPI50_1:
	.quad	0x3ca0000000000000              # double 1.1102230246251565E-16
	.size	.LCPI50_1, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI50_2,@object
.LCPI50_2:
	.word	0x33800000                      # float 5.96046448E-8
	.size	.LCPI50_2, 4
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
	blt r12, r3, .LBB50_3
.LBB50_1:
	addi r4, r13, 4
	addi r1, r0, 1
	addi r5, r0, 0
	add r6, r12, r0
.LBB50_2:
	ldw r7, r4+0
	sgt r8, r7, r5
	mul r1, r7, r1
	sub r7, r0, r8
	and r1, r1, r7
	addi r6, r6, -1
	addi r4, r4, 8
	bne r6, r0, .LBB50_2
.LBB50_3:
	blt r1, r3, .LBB50_17
.LBB50_4:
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
	jal r0, .LBB50_6
.LBB50_5:
	addi r16, r16, 1
	beq r16, r1, .LBB50_16
.LBB50_6:
	blt r12, r14, .LBB50_9
.LBB50_7:
	addi r18, sp, 4
	add r19, r10, r0
	add r20, r12, r0
	add r17, r0, r0
.LBB50_8:
	ldw r21, r18+0
	ldw r22, r19+0
	mul r21, r22, r21
	add r17, r21, r17
	addi r20, r20, -1
	addi r19, r19, 8
	addi r18, r18, 4
	bne r20, r0, .LBB50_8
	jal r0, .LBB50_10
.LBB50_9:
	add r17, r0, r0
.LBB50_10:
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
	beq r11, r0, .LBB50_12
.LBB50_11:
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
	lui r18, %hi(.LCPI50_0)
	addi r18, r18, %lo(.LCPI50_0)
	ldw r23, r18+4
	ldw r22, r18+0
	fmul.d r20, r20, r22
	fcvt.d.wu r18, r19
	fadd.d r18, r20, r18
	lui r20, %hi(.LCPI50_1)
	addi r20, r20, %lo(.LCPI50_1)
	ldw r23, r20+4
	ldw r22, r20+0
	fmul.d r18, r18, r22
	ldw r20, r13+0
	slli r17, r17, 3
	add r17, r20, r17
	stw r17+4, r19
	stw r17+0, r18
	bge r12, r14, .LBB50_13
	jal r0, .LBB50_5
.LBB50_12:
	srli r18, r18, 8
	fcvt.s.wu r18, r18
	lui r19, %hi(.LCPI50_2)
	ldw r19, r19+%lo(.LCPI50_2)
	fmul.s r18, r18, r19
	ldw r19, r13+0
	slli r17, r17, 2
	add r17, r19, r17
	stw r17+0, r18
	blt r12, r14, .LBB50_5
.LBB50_13:
	addi r17, sp, 4
	add r18, r4, r0
	add r19, r12, r0
.LBB50_14:
	ldw r20, r17+0
	addi r20, r20, 1
	stw r17+0, r20
	ldw r21, r18+0
	blt r20, r21, .LBB50_5
.LBB50_15:
	stw r17+0, r0
	addi r19, r19, -1
	addi r18, r18, 8
	addi r17, r17, 4
	bne r19, r0, .LBB50_14
	jal r0, .LBB50_5
.LBB50_16:
	stw r3+%lo(f77_rng+4), r6
	stw r5+%lo(f77_rng), r8
	stw r7+%lo(f77_rng+8), lr
	stw r9+%lo(f77_rng+12), r15
.LBB50_17:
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
.Lfunc_end50:
	.size	f77_random_desc, .Lfunc_end50-f77_random_desc
                                        # -- End function
	.globl	f77_len_trim                    # -- Begin function f77_len_trim
	.p2align	2
	.type	f77_len_trim,@function
f77_len_trim:                           # @f77_len_trim
# %bb.0:
	srai r1, r4, 31
	and r1, r4, r1
	addi r5, r0, 1
	blt r4, r5, .LBB51_5
.LBB51_1:
	addi r3, r3, -1
	addi r5, r0, 32
	addi r6, r0, 2
.LBB51_2:
	add r7, r4, r0
	add r4, r3, r4
	ldbu r4, r4+0
	bne r4, r5, .LBB51_4
.LBB51_3:
	addi r4, r7, -1
	bge r7, r6, .LBB51_2
	jal r0, .LBB51_5
.LBB51_4:
	add r1, r7, r0
.LBB51_5:
	jalr r0, r31, 0
.Lfunc_end51:
	.size	f77_len_trim, .Lfunc_end51-f77_len_trim
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_exponent
	.type	.LCPI52_0,@object
.LCPI52_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI52_0, 8
	.text
	.globl	f77_exponent
	.p2align	2
	.type	f77_exponent,@function
f77_exponent:                           # @f77_exponent
# %bb.0:
	add r7, r4, r0
	add r6, r3, r0
	lui r1, %hi(.LCPI52_0)
	addi r1, r1, %lo(.LCPI52_0)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r3, r6, r4
	add r1, r0, r0
	bne r3, r0, .LBB52_2
.LBB52_1:
	addi sp, sp, -8
	stw sp+0, lr
	addi r5, sp, 4
	add r3, r6, r0
	add r4, r7, r0
	jal r31, frexp
	ldw r1, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
.LBB52_2:
	jalr r0, r31, 0
.Lfunc_end52:
	.size	f77_exponent, .Lfunc_end52-f77_exponent
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_zsqrt
	.type	.LCPI53_0,@object
.LCPI53_0:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI53_0, 8
	.type	.LCPI53_1,@object
.LCPI53_1:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI53_1, 8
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
	lui r1, %hi(.LCPI53_0)
	addi r1, r1, %lo(.LCPI53_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r14, r1, r0
	add r15, r2, r0
	lui r1, %hi(.LCPI53_1)
	addi r1, r1, %lo(.LCPI53_1)
	ldw r17, r1+4
	ldw r16, r1+0
	fle.d r1, r16, r18
	xori r1, r1, 1
	beq r1, r0, .LBB53_4
.LBB53_1:
	feq.d r1, r14, r16
	add r4, r16, r0
	add r5, r17, r0
	bne r1, r0, .LBB53_3
.LBB53_2:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r14, r14
	fdiv.d r4, r4, r6
.LBB53_3:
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
	jal r0, .LBB53_6
.LBB53_4:
	stw r11+4, r15
	stw r11+0, r14
	feq.d r1, r14, r16
	bne r1, r0, .LBB53_6
.LBB53_5:
	fadd.d r4, r14, r14
	fdiv.d r16, r12, r4
.LBB53_6:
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
.Lfunc_end53:
	.size	f77_zsqrt, .Lfunc_end53-f77_zsqrt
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
.Lfunc_end54:
	.size	f77_zexp, .Lfunc_end54-f77_zexp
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
.Lfunc_end55:
	.size	f77_zlog, .Lfunc_end55-f77_zlog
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
.Lfunc_end56:
	.size	f77_zsin, .Lfunc_end56-f77_zsin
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
.Lfunc_end57:
	.size	f77_zcos, .Lfunc_end57-f77_zcos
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
.Lfunc_end58:
	.size	f77i_iabs, .Lfunc_end58-f77i_iabs
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77i_abs
	.type	.LCPI59_0,@object
.LCPI59_0:
	.word	0x00000000                      # float 0
	.size	.LCPI59_0, 4
	.text
	.globl	f77i_abs
	.p2align	2
	.type	f77i_abs,@function
f77i_abs:                               # @f77i_abs
# %bb.0:
	ldw r1, r3+0
	lui r3, %hi(.LCPI59_0)
	ldw r3, r3+%lo(.LCPI59_0)
	flt.s r3, r1, r3
	sub r3, r0, r3
	lui r4, 524288
	and r3, r3, r4
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end59:
	.size	f77i_abs, .Lfunc_end59-f77i_abs
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_dabs
	.type	.LCPI60_0,@object
.LCPI60_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI60_0, 8
	.text
	.globl	f77i_dabs
	.p2align	2
	.type	f77i_dabs,@function
f77i_dabs:                              # @f77i_dabs
# %bb.0:
	ldw r5, r3+4
	ldw r4, r3+0
	lui r1, %hi(.LCPI60_0)
	addi r1, r1, %lo(.LCPI60_0)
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
.Lfunc_end60:
	.size	f77i_dabs, .Lfunc_end60-f77i_dabs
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
.Lfunc_end61:
	.size	f77i_sqrt, .Lfunc_end61-f77i_sqrt
                                        # -- End function
	.globl	f77i_dsqrt                      # -- Begin function f77i_dsqrt
	.p2align	2
	.type	f77i_dsqrt,@function
f77i_dsqrt:                             # @f77i_dsqrt
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sqrt
.Lfunc_end62:
	.size	f77i_dsqrt, .Lfunc_end62-f77i_dsqrt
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
.Lfunc_end63:
	.size	f77i_exp, .Lfunc_end63-f77i_exp
                                        # -- End function
	.globl	f77i_dexp                       # -- Begin function f77i_dexp
	.p2align	2
	.type	f77i_dexp,@function
f77i_dexp:                              # @f77i_dexp
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, exp
.Lfunc_end64:
	.size	f77i_dexp, .Lfunc_end64-f77i_dexp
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
.Lfunc_end65:
	.size	f77i_alog, .Lfunc_end65-f77i_alog
                                        # -- End function
	.globl	f77i_dlog                       # -- Begin function f77i_dlog
	.p2align	2
	.type	f77i_dlog,@function
f77i_dlog:                              # @f77i_dlog
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, log
.Lfunc_end66:
	.size	f77i_dlog, .Lfunc_end66-f77i_dlog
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
.Lfunc_end67:
	.size	f77i_alog10, .Lfunc_end67-f77i_alog10
                                        # -- End function
	.globl	f77i_dlog10                     # -- Begin function f77i_dlog10
	.p2align	2
	.type	f77i_dlog10,@function
f77i_dlog10:                            # @f77i_dlog10
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, log10
.Lfunc_end68:
	.size	f77i_dlog10, .Lfunc_end68-f77i_dlog10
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
.Lfunc_end69:
	.size	f77i_sin, .Lfunc_end69-f77i_sin
                                        # -- End function
	.globl	f77i_dsin                       # -- Begin function f77i_dsin
	.p2align	2
	.type	f77i_dsin,@function
f77i_dsin:                              # @f77i_dsin
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sin
.Lfunc_end70:
	.size	f77i_dsin, .Lfunc_end70-f77i_dsin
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
.Lfunc_end71:
	.size	f77i_cos, .Lfunc_end71-f77i_cos
                                        # -- End function
	.globl	f77i_dcos                       # -- Begin function f77i_dcos
	.p2align	2
	.type	f77i_dcos,@function
f77i_dcos:                              # @f77i_dcos
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, cos
.Lfunc_end72:
	.size	f77i_dcos, .Lfunc_end72-f77i_dcos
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
.Lfunc_end73:
	.size	f77i_tan, .Lfunc_end73-f77i_tan
                                        # -- End function
	.globl	f77i_dtan                       # -- Begin function f77i_dtan
	.p2align	2
	.type	f77i_dtan,@function
f77i_dtan:                              # @f77i_dtan
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, tan
.Lfunc_end74:
	.size	f77i_dtan, .Lfunc_end74-f77i_dtan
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
.Lfunc_end75:
	.size	f77i_asin, .Lfunc_end75-f77i_asin
                                        # -- End function
	.globl	f77i_dasin                      # -- Begin function f77i_dasin
	.p2align	2
	.type	f77i_dasin,@function
f77i_dasin:                             # @f77i_dasin
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, asin
.Lfunc_end76:
	.size	f77i_dasin, .Lfunc_end76-f77i_dasin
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
.Lfunc_end77:
	.size	f77i_acos, .Lfunc_end77-f77i_acos
                                        # -- End function
	.globl	f77i_dacos                      # -- Begin function f77i_dacos
	.p2align	2
	.type	f77i_dacos,@function
f77i_dacos:                             # @f77i_dacos
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, acos
.Lfunc_end78:
	.size	f77i_dacos, .Lfunc_end78-f77i_dacos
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
.Lfunc_end79:
	.size	f77i_atan, .Lfunc_end79-f77i_atan
                                        # -- End function
	.globl	f77i_datan                      # -- Begin function f77i_datan
	.p2align	2
	.type	f77i_datan,@function
f77i_datan:                             # @f77i_datan
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, atan
.Lfunc_end80:
	.size	f77i_datan, .Lfunc_end80-f77i_datan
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
.Lfunc_end81:
	.size	f77i_atan2, .Lfunc_end81-f77i_atan2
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
.Lfunc_end82:
	.size	f77i_datan2, .Lfunc_end82-f77i_datan2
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
.Lfunc_end83:
	.size	f77i_sinh, .Lfunc_end83-f77i_sinh
                                        # -- End function
	.globl	f77i_dsinh                      # -- Begin function f77i_dsinh
	.p2align	2
	.type	f77i_dsinh,@function
f77i_dsinh:                             # @f77i_dsinh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, sinh
.Lfunc_end84:
	.size	f77i_dsinh, .Lfunc_end84-f77i_dsinh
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
.Lfunc_end85:
	.size	f77i_cosh, .Lfunc_end85-f77i_cosh
                                        # -- End function
	.globl	f77i_dcosh                      # -- Begin function f77i_dcosh
	.p2align	2
	.type	f77i_dcosh,@function
f77i_dcosh:                             # @f77i_dcosh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, cosh
.Lfunc_end86:
	.size	f77i_dcosh, .Lfunc_end86-f77i_dcosh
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
.Lfunc_end87:
	.size	f77i_tanh, .Lfunc_end87-f77i_tanh
                                        # -- End function
	.globl	f77i_dtanh                      # -- Begin function f77i_dtanh
	.p2align	2
	.type	f77i_dtanh,@function
f77i_dtanh:                             # @f77i_dtanh
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, tanh
.Lfunc_end88:
	.size	f77i_dtanh, .Lfunc_end88-f77i_dtanh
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
.Lfunc_end89:
	.size	f77i_aint, .Lfunc_end89-f77i_aint
                                        # -- End function
	.globl	f77i_dint                       # -- Begin function f77i_dint
	.p2align	2
	.type	f77i_dint,@function
f77i_dint:                              # @f77i_dint
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, trunc
.Lfunc_end90:
	.size	f77i_dint, .Lfunc_end90-f77i_dint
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
.Lfunc_end91:
	.size	f77i_anint, .Lfunc_end91-f77i_anint
                                        # -- End function
	.globl	f77i_dnint                      # -- Begin function f77i_dnint
	.p2align	2
	.type	f77i_dnint,@function
f77i_dnint:                             # @f77i_dnint
# %bb.0:
	ldw r4, r3+4
	ldw r3, r3+0
	jal r0, round
.Lfunc_end92:
	.size	f77i_dnint, .Lfunc_end92-f77i_dnint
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
.Lfunc_end93:
	.size	f77i_nint, .Lfunc_end93-f77i_nint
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
.Lfunc_end94:
	.size	f77i_idnint, .Lfunc_end94-f77i_idnint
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
.Lfunc_end95:
	.size	f77i_mod, .Lfunc_end95-f77i_mod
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
.Lfunc_end96:
	.size	f77i_amod, .Lfunc_end96-f77i_amod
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
.Lfunc_end97:
	.size	f77i_dmod, .Lfunc_end97-f77i_dmod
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
.Lfunc_end98:
	.size	f77i_isign, .Lfunc_end98-f77i_isign
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77i_sign
	.type	.LCPI99_0,@object
.LCPI99_0:
	.word	0x00000000                      # float 0
	.size	.LCPI99_0, 4
	.text
	.globl	f77i_sign
	.p2align	2
	.type	f77i_sign,@function
f77i_sign:                              # @f77i_sign
# %bb.0:
	ldw r1, r3+0
	lui r3, %hi(.LCPI99_0)
	ldw r3, r3+%lo(.LCPI99_0)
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
.Lfunc_end99:
	.size	f77i_sign, .Lfunc_end99-f77i_sign
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_dsign
	.type	.LCPI100_0,@object
.LCPI100_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI100_0, 8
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
	lui r1, %hi(.LCPI100_0)
	addi r1, r1, %lo(.LCPI100_0)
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
.Lfunc_end100:
	.size	f77i_dsign, .Lfunc_end100-f77i_dsign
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
.Lfunc_end101:
	.size	f77i_idim, .Lfunc_end101-f77i_idim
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
.Lfunc_end102:
	.size	f77i_dim, .Lfunc_end102-f77i_dim
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_ddim
	.type	.LCPI103_0,@object
.LCPI103_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI103_0, 8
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
	lui r3, %hi(.LCPI103_0)
	addi r3, r3, %lo(.LCPI103_0)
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
.Lfunc_end103:
	.size	f77i_ddim, .Lfunc_end103-f77i_ddim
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
.Lfunc_end104:
	.size	f77i_dprod, .Lfunc_end104-f77i_dprod
                                        # -- End function
	.globl	f77i_len                        # -- Begin function f77i_len
	.p2align	2
	.type	f77i_len,@function
f77i_len:                               # @f77i_len
# %bb.0:
	add r1, r4, r0
	jalr r0, r31, 0
.Lfunc_end105:
	.size	f77i_len, .Lfunc_end105-f77i_len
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
	beq r6, r0, .LBB106_6
.LBB106_1:
	add r12, r6, r0
	bgt r6, r11, .LBB106_5
.LBB106_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r0, r0
.LBB106_3:
	add r3, r14, r15
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcmp
	beq r1, r0, .LBB106_7
.LBB106_4:
	addi r15, r15, 1
	add r1, r12, r15
	ble r1, r11, .LBB106_3
.LBB106_5:
	add r1, r0, r0
	jal r0, .LBB106_8
.LBB106_6:
	addi r1, r0, 0
	sgt r1, r11, r1
	jal r0, .LBB106_8
.LBB106_7:
	addi r1, r15, 1
.LBB106_8:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end106:
	.size	f77i_index, .Lfunc_end106-f77i_index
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
	beq r6, r0, .LBB107_6
.LBB107_1:
	add r12, r6, r0
	bgt r6, r11, .LBB107_5
.LBB107_2:
	add r13, r5, r0
	add r14, r3, r0
	add r15, r0, r0
.LBB107_3:
	add r3, r14, r15
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcmp
	beq r1, r0, .LBB107_7
.LBB107_4:
	addi r15, r15, 1
	add r1, r12, r15
	ble r1, r11, .LBB107_3
.LBB107_5:
	add r1, r0, r0
	jal r0, .LBB107_8
.LBB107_6:
	addi r1, r0, 0
	sgt r1, r11, r1
	jal r0, .LBB107_8
.LBB107_7:
	addi r1, r15, 1
.LBB107_8:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end107:
	.size	f77_index, .Lfunc_end107-f77_index
                                        # -- End function
	.globl	f77i_aimag                      # -- Begin function f77i_aimag
	.p2align	2
	.type	f77i_aimag,@function
f77i_aimag:                             # @f77i_aimag
# %bb.0:
	ldw r1, r3+4
	jalr r0, r31, 0
.Lfunc_end108:
	.size	f77i_aimag, .Lfunc_end108-f77i_aimag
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
.Lfunc_end109:
	.size	f77i_cabs, .Lfunc_end109-f77i_cabs
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77i_csqrt
	.type	.LCPI110_0,@object
.LCPI110_0:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI110_0, 8
	.type	.LCPI110_2,@object
.LCPI110_2:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI110_2, 8
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0
	.type	.LCPI110_1,@object
.LCPI110_1:
	.word	0x00000000                      # float 0
	.size	.LCPI110_1, 4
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
	lui r1, %hi(.LCPI110_0)
	addi r1, r1, %lo(.LCPI110_0)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r14, r1, r0
	add r15, r2, r0
	lui r1, %hi(.LCPI110_1)
	ldw r3, r1+%lo(.LCPI110_1)
	fle.s r4, r3, r16
	xori r4, r4, 1
	beq r4, r0, .LBB110_4
.LBB110_1:
	ldw r16, r1+%lo(.LCPI110_1)
	lui r1, %hi(.LCPI110_2)
	addi r1, r1, %lo(.LCPI110_2)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r3, r14, r4
	add r1, r16, r0
	bne r3, r0, .LBB110_3
.LBB110_2:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r14, r14
	fdiv.d r4, r4, r6
	fcvt.s.d r1, r4
.LBB110_3:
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
	jal r0, .LBB110_6
.LBB110_4:
	fcvt.s.d r1, r14
	lui r4, %hi(.LCPI110_2)
	addi r4, r4, %lo(.LCPI110_2)
	ldw r7, r4+4
	ldw r6, r4+0
	feq.d r4, r14, r6
	bne r4, r0, .LBB110_6
.LBB110_5:
	fadd.d r4, r14, r14
	fdiv.d r4, r12, r4
	fcvt.s.d r3, r4
.LBB110_6:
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
.Lfunc_end110:
	.size	f77i_csqrt, .Lfunc_end110-f77i_csqrt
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
.Lfunc_end111:
	.size	f77i_cexp, .Lfunc_end111-f77i_cexp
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
.Lfunc_end112:
	.size	f77i_clog, .Lfunc_end112-f77i_clog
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
.Lfunc_end113:
	.size	f77i_csin, .Lfunc_end113-f77i_csin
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
.Lfunc_end114:
	.size	f77i_ccos, .Lfunc_end114-f77i_ccos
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
.Lfunc_end115:
	.size	f77i_conjg, .Lfunc_end115-f77i_conjg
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
	blt r14, r1, .LBB116_2
.LBB116_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB116_2:
	bge r13, r11, .LBB116_5
.LBB116_3:
	add r1, r12, r14
	sub r3, r11, r14
	addi r4, r0, 32
.LBB116_4:
	stb r1+0, r4
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB116_4
.LBB116_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end116:
	.size	f77_strcpy, .Lfunc_end116-f77_strcpy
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
	blt r7, r1, .LBB117_8
.LBB117_1:
	addi r8, r0, 32
	add r9, r0, r0
                                        # implicit-def: $r1
.LBB117_2:
	add r10, r8, r0
	bge r9, r4, .LBB117_4
.LBB117_3:
	add r10, r3, r9
	ldbu r10, r10+0
.LBB117_4:
	add lr, r8, r0
	bge r9, r6, .LBB117_6
.LBB117_5:
	add lr, r5, r9
	ldbu lr, lr+0
.LBB117_6:
	seq r11, r10, lr
	sltu r12, r10, lr
	sub r12, r0, r12
	ori  r12, r12, 1
	xor r1, r1, r12
	sub r11, r0, r11
	and r1, r1, r11
	xor r1, r12, r1
	bne r10, lr, .LBB117_9
.LBB117_7:
	addi r9, r9, 1
	bne r7, r9, .LBB117_2
.LBB117_8:
	add r1, r0, r0
.LBB117_9:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end117:
	.size	f77_strcmp, .Lfunc_end117-f77_strcmp
                                        # -- End function
	.globl	f77_cat                         # -- Begin function f77_cat
	.p2align	2
	.type	f77_cat,@function
f77_cat:                                # @f77_cat
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r6, r0
	add r12, r5, r0
	add r1, r4, r0
	add r4, r3, r0
	addi r3, r0, 0
	sgt r5, r1, r3
	sub r5, r0, r5
	and r14, r1, r5
	sgt r3, r6, r3
	sub r3, r0, r3
	and r3, r6, r3
	add r5, r3, r14
	lui r3, 16
	addi r6, r3, 1
	bgeu r5, r6, .LBB118_8
.LBB118_1:
	lui r3, %hi(fio_catpos)
	ldw r7, r3+%lo(fio_catpos)
	add r7, r7, r5
	blt r7, r6, .LBB118_3
.LBB118_2:
	stw r3+%lo(fio_catpos), r0
.LBB118_3:
	ldw r6, r3+%lo(fio_catpos)
	lui r7, %hi(fio_catring)
	addi r7, r7, %lo(fio_catring)
	add r13, r6, r7
	addi r5, r5, 3
	lui r7, 64
	addi r7, r7, -4
	and r5, r5, r7
	add r5, r6, r5
	stw r3+%lo(fio_catpos), r5
	addi r15, r0, 1
	blt r1, r15, .LBB118_5
.LBB118_4:
	add r3, r13, r0
	add r5, r1, r0
	jal r31, memmove
.LBB118_5:
	blt r11, r15, .LBB118_7
.LBB118_6:
	add r3, r13, r14
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memmove
.LBB118_7:
	add r1, r13, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB118_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.14)
	addi r4, r4, %lo(.L.str.14)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end118:
	.size	f77_cat, .Lfunc_end118-f77_cat
                                        # -- End function
	.globl	f77_repeat                      # -- Begin function f77_repeat
	.p2align	2
	.type	f77_repeat,@function
f77_repeat:                             # @f77_repeat
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r5, r0
	addi r1, r0, -1
	ble r5, r1, .LBB119_8
.LBB119_1:
	add r12, r3, r0
	addi r1, r0, 0
	sgt r1, r4, r1
	sub r1, r0, r1
	and r13, r4, r1
	mul r5, r13, r11
	lui r1, 16
	addi r3, r1, 1
	bge r5, r3, .LBB119_9
.LBB119_2:
	lui r1, %hi(fio_catpos)
	ldw r4, r1+%lo(fio_catpos)
	add r4, r4, r5
	blt r4, r3, .LBB119_4
.LBB119_3:
	stw r1+%lo(fio_catpos), r0
.LBB119_4:
	ldw r3, r1+%lo(fio_catpos)
	lui r4, %hi(fio_catring)
	addi r4, r4, %lo(fio_catring)
	add r14, r3, r4
	addi r4, r5, 3
	lui r5, 524288
	addi r5, r5, -4
	and r4, r4, r5
	add r3, r3, r4
	stw r1+%lo(fio_catpos), r3
	beq r11, r0, .LBB119_7
.LBB119_5:
	add r15, r14, r0
.LBB119_6:
	add r3, r15, r0
	add r4, r12, r0
	add r5, r13, r0
	jal r31, memmove
	addi r11, r11, -1
	add r15, r15, r13
	bne r11, r0, .LBB119_6
.LBB119_7:
	add r1, r14, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB119_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.15)
	addi r4, r4, %lo(.L.str.15)
	add r5, r11, r0
	jal r0, .LBB119_10
.LBB119_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.52)
	addi r4, r4, %lo(.L.str.52)
.LBB119_10:
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end119:
	.size	f77_repeat, .Lfunc_end119-f77_repeat
                                        # -- End function
	.globl	f77_adjust                      # -- Begin function f77_adjust
	.p2align	2
	.type	f77_adjust,@function
f77_adjust:                             # @f77_adjust
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r4, r0
	add r13, r3, r0
	lui r1, 16
	addi r3, r1, 1
	bge r4, r3, .LBB120_18
.LBB120_1:
	lui r1, %hi(fio_catpos)
	ldw r4, r1+%lo(fio_catpos)
	add r4, r4, r11
	blt r4, r3, .LBB120_3
.LBB120_2:
	stw r1+%lo(fio_catpos), r0
.LBB120_3:
	ldw r3, r1+%lo(fio_catpos)
	lui r4, %hi(fio_catring)
	addi r4, r4, %lo(fio_catring)
	add r12, r3, r4
	addi r4, r11, 3
	addi r6, r0, -4
	and r4, r4, r6
	add r3, r3, r4
	stw r1+%lo(fio_catpos), r3
	addi r1, r0, 1
	beq r5, r0, .LBB120_10
.LBB120_4:
	add r14, r11, r0
	blt r11, r1, .LBB120_9
.LBB120_5:
	addi r3, r0, 32
	addi r4, r13, -1
	add r5, r11, r0
.LBB120_6:
	add r14, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r3, .LBB120_9
.LBB120_7:
	addi r5, r14, -1
	bgt r14, r1, .LBB120_6
.LBB120_8:
	add r14, r0, r0
.LBB120_9:
	sub r5, r11, r14
	addi r4, r0, 32
	add r3, r12, r0
	jal r31, memset
	add r1, r12, r11
	sub r3, r1, r14
	add r4, r13, r0
	add r5, r14, r0
	jal r31, memmove
	jal r0, .LBB120_17
.LBB120_10:
	blt r11, r1, .LBB120_15
.LBB120_11:
	addi r1, r0, 32
	add r14, r0, r0
.LBB120_12:
	add r3, r13, r14
	ldbu r3, r3+0
	bne r3, r1, .LBB120_16
.LBB120_13:
	addi r14, r14, 1
	bne r11, r14, .LBB120_12
.LBB120_14:
	add r14, r11, r0
	jal r0, .LBB120_16
.LBB120_15:
	add r14, r0, r0
.LBB120_16:
	add r4, r13, r14
	sub r5, r11, r14
	add r3, r12, r0
	jal r31, memmove
	add r1, r12, r11
	sub r3, r1, r14
	addi r4, r0, 32
	add r5, r14, r0
	jal r31, memset
.LBB120_17:
	add r1, r12, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB120_18:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.52)
	addi r4, r4, %lo(.L.str.52)
	add r5, r11, r0
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end120:
	.size	f77_adjust, .Lfunc_end120-f77_adjust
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
	blt r4, r16, .LBB121_7
.LBB121_1:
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
.LBB121_2:
	xor r1, r21, r17
	and r1, r1, r19
	xor r22, r17, r1
	blt r12, r16, .LBB121_4
.LBB121_3:
	add r1, r14, r22
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r12, r0
	jal r31, memchr
	sne r1, r1, r18
	jal r0, .LBB121_5
.LBB121_4:
	add r1, r0, r0
.LBB121_5:
	seq r3, r1, r11
	addi r4, r22, 1
	xor r5, r15, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r15, r4, r3
	bne r1, r11, .LBB121_8
.LBB121_6:
	addi r21, r21, 1
	addi r17, r17, -1
	bne r17, r20, .LBB121_2
.LBB121_7:
	add r15, r0, r0
.LBB121_8:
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
.Lfunc_end121:
	.size	f77_scanset, .Lfunc_end121-f77_scanset
                                        # -- End function
	.globl	f77_index_back                  # -- Begin function f77_index_back
	.p2align	2
	.type	f77_index_back,@function
f77_index_back:                         # @f77_index_back
# %bb.0:
	ble r6, r0, .LBB122_6
.LBB122_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r6, r0
	sub r1, r4, r6
	blt r1, r0, .LBB122_5
.LBB122_2:
	add r12, r5, r0
	add r13, r3, r0
.LBB122_3:
	add r14, r1, r0
	add r3, r13, r1
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB122_7
.LBB122_4:
	addi r1, r14, -1
	bgt r14, r0, .LBB122_3
.LBB122_5:
	add r1, r0, r0
	jal r0, .LBB122_8
.LBB122_6:
	addi r1, r0, 0
	sgt r1, r4, r1
	sub r1, r0, r1
	and r1, r4, r1
	addi r1, r1, 1
	jal r0, .LBB122_9
.LBB122_7:
	addi r1, r14, 1
.LBB122_8:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB122_9:
	jalr r0, r31, 0
.Lfunc_end122:
	.size	f77_index_back, .Lfunc_end122-f77_index_back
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
.Lfunc_end123:
	.size	f77_stop, .Lfunc_end123-f77_stop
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
.Lfunc_end124:
	.size	f77_pause, .Lfunc_end124-f77_pause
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
	beq r7, r1, .LBB125_13
.LBB125_1:
	stb r6+%lo(fio_busy), r1
	lui r6, %hi(fio_uend_init)
	ldbu r7, r6+%lo(fio_uend_init)
	bne r7, r0, .LBB125_5
.LBB125_2:
	addi r10, r0, -400
	lui r7, %hi(fio_uend+400)
	addi r7, r7, %lo(fio_uend+400)
	addi r8, r0, -1
	add r9, r0, r0
.LBB125_3:
	add lr, r10, r7
	stw lr+0, r8
	addi lr, r10, 4
	add r10, lr, r0
	bne lr, r9, .LBB125_3
.LBB125_4:
	stb r6+%lo(fio_uend_init), r1
.LBB125_5:
	lui r6, %hi(fio_flags_next)
	ldw r7, r6+%lo(fio_flags_next)
	lui r8, %hi(fio_flags)
	stw r8+%lo(fio_flags), r7
	stw r6+%lo(fio_flags_next), r0
	lui r14, %hi(fio_stat)
	stw r14+%lo(fio_stat), r0
	lui r15, %hi(fio_in_guard)
	stb r15+%lo(fio_in_guard), r0
	beq r7, r0, .LBB125_10
.LBB125_6:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	stb r15+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB125_9
.LBB125_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB125_14
.LBB125_8:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xwr_begin
.LBB125_9:
	stb r15+%lo(fio_in_guard), r0
	jal r0, .LBB125_12
.LBB125_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r6, r0, -1
	ble r1, r6, .LBB125_14
.LBB125_11:
	jal r31, fio_xwr_begin
.LBB125_12:
	ldw r1, r14+%lo(fio_stat)
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB125_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB125_14:
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end125:
	.size	f77_wr_begin, .Lfunc_end125-f77_wr_begin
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
	bne r3, r0, .LBB126_4
.LBB126_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB126_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB126_2
.LBB126_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB126_4:
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r0
	addi r14, r0, 1
	add r3, r13, r0
	add r4, r14, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_out)
	stw r3+%lo(fio_out), r1
	addi r15, r13, -1
	addi r16, r0, 98
	bgtu r15, r16, .LBB126_8
.LBB126_5:
	slli r3, r13, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB126_7
.LBB126_6:
	lui r4, %hi(fio_uform)
	addi r4, r4, %lo(fio_uform)
	add r4, r3, r4
	ldw r4, r4+0
	addi r5, r0, 2
	beq r4, r5, .LBB126_32
.LBB126_7:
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
	jal r0, .LBB126_9
.LBB126_8:
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r13
.LBB126_9:
	addi r3, r13, -100
	addi r4, r0, -99
	bltu r3, r4, .LBB126_12
.LBB126_10:
	slli r5, r13, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB126_12
.LBB126_11:
	lui r6, %hi(fio_uaction)
	addi r6, r6, %lo(fio_uaction)
	add r5, r5, r6
	ldw r5, r5+0
	beq r5, r14, .LBB126_33
.LBB126_12:
	lui r6, %hi(fio_rec_next)
	ldw r5, r6+%lo(fio_rec_next)
	stw r6+%lo(fio_rec_next), r0
	bltu r3, r4, .LBB126_16
.LBB126_13:
	slli r3, r13, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB126_16
.LBB126_14:
	ble r5, r0, .LBB126_35
.LBB126_15:
	addi r4, r5, -1
	lui r5, %hi(fio_urecl)
	addi r5, r5, %lo(fio_urecl)
	add r3, r3, r5
	ldw r3, r3+0
	mul r4, r3, r4
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB126_17
.LBB126_16:
	bne r5, r0, .LBB126_31
.LBB126_17:
	bgtu r15, r16, .LBB126_21
.LBB126_18:
	slli r1, r13, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB126_21
.LBB126_19:
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	bne r3, r0, .LBB126_21
.LBB126_20:
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	stw r1+0, r14
.LBB126_21:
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
	beq r12, r0, .LBB126_28
.LBB126_22:
	stw r1+%lo(fio_listed), r0
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_fmt_use
	blt r1, r0, .LBB126_30
.LBB126_23:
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
.LBB126_24:
	add r6, r4, r3
	ldbu r6, r6+0
	bne r6, r5, .LBB126_26
.LBB126_25:
	addi r3, r3, 1
	stw r1+%lo(fio_pos), r3
	jal r0, .LBB126_24
.LBB126_26:
	addi r1, r0, 40
	bne r6, r1, .LBB126_30
.LBB126_27:
	addi r3, r3, 1
	add r1, r3, r0
	jal r0, .LBB126_29
.LBB126_28:
	stw r1+%lo(fio_listed), r14
	lui r1, %hi(.L.str.68)
	addi r1, r1, %lo(.L.str.68)
	lui r3, %hi(fio_fmt)
	stw r3+%lo(fio_fmt), r1
	addi r1, r0, -1
	add r3, r0, r0
.LBB126_29:
	lui r4, %hi(fio_pos)
	stw r4+%lo(fio_pos), r3
	lui r3, %hi(fio_revert)
	stw r3+%lo(fio_revert), r1
.LBB126_30:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB126_31:
	lui r4, %hi(.L.str.66)
	addi r4, r4, %lo(.L.str.66)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB126_32:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	lui r5, %hi(.L.str.62)
	addi r5, r5, %lo(.L.str.62)
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	jal r0, .LBB126_34
.LBB126_33:
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	lui r5, %hi(.L.str.64)
	addi r5, r5, %lo(.L.str.64)
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
.LBB126_34:
	addi r3, r0, 2
	add r6, r13, r0
	jal r31, fio_die
.LBB126_35:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end126:
	.size	fio_xwr_begin, .Lfunc_end126-fio_xwr_begin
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
	beq r9, r1, .LBB127_13
.LBB127_1:
	stb r8+%lo(fio_busy), r1
	lui r8, %hi(fio_uend_init)
	ldbu r9, r8+%lo(fio_uend_init)
	bne r9, r0, .LBB127_5
.LBB127_2:
	addi r11, r0, -400
	lui r9, %hi(fio_uend+400)
	addi r9, r9, %lo(fio_uend+400)
	addi r10, r0, -1
	add lr, r0, r0
.LBB127_3:
	add r12, r11, r9
	stw r12+0, r10
	addi r12, r11, 4
	add r11, r12, r0
	bne r12, lr, .LBB127_3
.LBB127_4:
	stb r8+%lo(fio_uend_init), r1
.LBB127_5:
	lui r8, %hi(fio_flags_next)
	ldw r9, r8+%lo(fio_flags_next)
	lui r10, %hi(fio_flags)
	stw r10+%lo(fio_flags), r9
	stw r8+%lo(fio_flags_next), r0
	lui r16, %hi(fio_stat)
	stw r16+%lo(fio_stat), r0
	lui r17, %hi(fio_in_guard)
	stb r17+%lo(fio_in_guard), r0
	beq r9, r0, .LBB127_10
.LBB127_6:
	add r15, r3, r0
	add r14, r4, r0
	add r13, r5, r0
	add r12, r6, r0
	add r11, r7, r0
	stb r17+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB127_9
.LBB127_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB127_14
.LBB127_8:
	add r3, r15, r0
	add r4, r14, r0
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, fio_xwr_begin_int
.LBB127_9:
	stb r17+%lo(fio_in_guard), r0
	jal r0, .LBB127_12
.LBB127_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r8, r0, -1
	ble r1, r8, .LBB127_14
.LBB127_11:
	jal r31, fio_xwr_begin_int
.LBB127_12:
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
.LBB127_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB127_14:
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end127:
	.size	f77_wr_begin_int, .Lfunc_end127-f77_wr_begin_int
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
	bne r8, r0, .LBB128_4
.LBB128_1:
	addi r8, r0, -400
	lui r9, %hi(fio_uend+400)
	addi r9, r9, %lo(fio_uend+400)
	addi r10, r0, -1
.LBB128_2:
	add lr, r8, r9
	stw lr+0, r10
	addi r8, r8, 4
	bne r8, r0, .LBB128_2
.LBB128_3:
	addi r8, r0, 1
	stb r1+%lo(fio_uend_init), r8
.LBB128_4:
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
	beq r6, r0, .LBB128_11
.LBB128_5:
	lui r1, %hi(fio_listed)
	stw r1+%lo(fio_listed), r0
	add r3, r6, r0
	add r4, r7, r0
	jal r31, fio_fmt_use
	blt r1, r0, .LBB128_13
.LBB128_6:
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
.LBB128_7:
	add r6, r4, r3
	ldbu r6, r6+0
	bne r6, r5, .LBB128_9
.LBB128_8:
	addi r3, r3, 1
	stw r1+%lo(fio_pos), r3
	jal r0, .LBB128_7
.LBB128_9:
	addi r1, r0, 40
	bne r6, r1, .LBB128_13
.LBB128_10:
	addi r1, r3, 1
	add r11, r1, r0
	jal r0, .LBB128_12
.LBB128_11:
	lui r3, %hi(fio_listed)
	stw r3+%lo(fio_listed), r1
	lui r1, %hi(.L.str.68)
	addi r1, r1, %lo(.L.str.68)
	lui r3, %hi(fio_fmt)
	stw r3+%lo(fio_fmt), r1
	add r1, r0, r0
.LBB128_12:
	lui r3, %hi(fio_pos)
	stw r3+%lo(fio_pos), r1
	lui r1, %hi(fio_revert)
	stw r1+%lo(fio_revert), r11
.LBB128_13:
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end128:
	.size	fio_xwr_begin_int, .Lfunc_end128-fio_xwr_begin_int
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
	beq r5, r1, .LBB129_13
.LBB129_1:
	stb r4+%lo(fio_busy), r1
	lui r4, %hi(fio_uend_init)
	ldbu r5, r4+%lo(fio_uend_init)
	bne r5, r0, .LBB129_5
.LBB129_2:
	addi r8, r0, -400
	lui r5, %hi(fio_uend+400)
	addi r5, r5, %lo(fio_uend+400)
	addi r6, r0, -1
	add r7, r0, r0
.LBB129_3:
	add r9, r8, r5
	stw r9+0, r6
	addi r9, r8, 4
	add r8, r9, r0
	bne r9, r7, .LBB129_3
.LBB129_4:
	stb r4+%lo(fio_uend_init), r1
.LBB129_5:
	lui r4, %hi(fio_flags_next)
	ldw r5, r4+%lo(fio_flags_next)
	lui r6, %hi(fio_flags)
	stw r6+%lo(fio_flags), r5
	stw r4+%lo(fio_flags_next), r0
	lui r12, %hi(fio_stat)
	stw r12+%lo(fio_stat), r0
	lui r13, %hi(fio_in_guard)
	stb r13+%lo(fio_in_guard), r0
	beq r5, r0, .LBB129_10
.LBB129_6:
	add r11, r3, r0
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB129_9
.LBB129_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB129_14
.LBB129_8:
	add r3, r11, r0
	jal r31, fio_xwu_begin
.LBB129_9:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB129_12
.LBB129_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r4, r0, -1
	ble r1, r4, .LBB129_14
.LBB129_11:
	jal r31, fio_xwu_begin
.LBB129_12:
	ldw r1, r12+%lo(fio_stat)
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB129_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB129_14:
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end129:
	.size	f77_wu_begin, .Lfunc_end129-f77_wu_begin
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
	bne r3, r0, .LBB130_4
.LBB130_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB130_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB130_2
.LBB130_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB130_4:
	addi r12, r0, 1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_out)
	stw r3+%lo(fio_out), r1
	addi r13, r11, -1
	addi r14, r0, 98
	bgtu r13, r14, .LBB130_8
.LBB130_5:
	slli r3, r11, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB130_7
.LBB130_6:
	lui r4, %hi(fio_uform)
	addi r4, r4, %lo(fio_uform)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r12, .LBB130_23
.LBB130_7:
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
	jal r0, .LBB130_9
.LBB130_8:
	lui r3, %hi(fio_unit)
	stw r3+%lo(fio_unit), r11
.LBB130_9:
	addi r3, r11, -100
	addi r4, r0, -99
	bltu r3, r4, .LBB130_12
.LBB130_10:
	slli r5, r11, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB130_12
.LBB130_11:
	lui r6, %hi(fio_uaction)
	addi r6, r6, %lo(fio_uaction)
	add r5, r5, r6
	ldw r5, r5+0
	beq r5, r12, .LBB130_24
.LBB130_12:
	lui r6, %hi(fio_rec_next)
	ldw r5, r6+%lo(fio_rec_next)
	stw r6+%lo(fio_rec_next), r0
	bltu r3, r4, .LBB130_16
.LBB130_13:
	slli r3, r11, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB130_16
.LBB130_14:
	ble r5, r0, .LBB130_26
.LBB130_15:
	addi r4, r5, -1
	lui r5, %hi(fio_urecl)
	addi r5, r5, %lo(fio_urecl)
	add r3, r3, r5
	ldw r3, r3+0
	mul r4, r3, r4
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB130_17
.LBB130_16:
	bne r5, r0, .LBB130_22
.LBB130_17:
	bgtu r13, r14, .LBB130_21
.LBB130_18:
	slli r1, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB130_21
.LBB130_19:
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	bne r3, r0, .LBB130_21
.LBB130_20:
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	stw r1+0, r12
.LBB130_21:
	lui r1, %hi(fio_ulen)
	stw r1+%lo(fio_ulen), r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB130_22:
	lui r4, %hi(.L.str.66)
	addi r4, r4, %lo(.L.str.66)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.LBB130_23:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	lui r5, %hi(.L.str.61)
	addi r5, r5, %lo(.L.str.61)
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	jal r0, .LBB130_25
.LBB130_24:
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	lui r5, %hi(.L.str.64)
	addi r5, r5, %lo(.L.str.64)
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
.LBB130_25:
	addi r3, r0, 2
	add r6, r11, r0
	jal r31, fio_die
.LBB130_26:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end130:
	.size	fio_xwu_begin, .Lfunc_end130-fio_xwu_begin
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
	beq r7, r1, .LBB131_13
.LBB131_1:
	stb r6+%lo(fio_busy), r1
	lui r6, %hi(fio_uend_init)
	ldbu r7, r6+%lo(fio_uend_init)
	bne r7, r0, .LBB131_5
.LBB131_2:
	addi r10, r0, -400
	lui r7, %hi(fio_uend+400)
	addi r7, r7, %lo(fio_uend+400)
	addi r8, r0, -1
	add r9, r0, r0
.LBB131_3:
	add lr, r10, r7
	stw lr+0, r8
	addi lr, r10, 4
	add r10, lr, r0
	bne lr, r9, .LBB131_3
.LBB131_4:
	stb r6+%lo(fio_uend_init), r1
.LBB131_5:
	lui r6, %hi(fio_flags_next)
	ldw r7, r6+%lo(fio_flags_next)
	lui r8, %hi(fio_flags)
	stw r8+%lo(fio_flags), r7
	stw r6+%lo(fio_flags_next), r0
	lui r14, %hi(fio_stat)
	stw r14+%lo(fio_stat), r0
	lui r15, %hi(fio_in_guard)
	stb r15+%lo(fio_in_guard), r0
	beq r7, r0, .LBB131_10
.LBB131_6:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	stb r15+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB131_9
.LBB131_7:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r3, r0, -1
	ble r1, r3, .LBB131_14
.LBB131_8:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xrd_begin
.LBB131_9:
	stb r15+%lo(fio_in_guard), r0
	jal r0, .LBB131_12
.LBB131_10:
	lui r1, %hi(fio_noadv)
	ldw r1, r1+%lo(fio_noadv)
	addi r6, r0, -1
	ble r1, r6, .LBB131_14
.LBB131_11:
	jal r31, fio_xrd_begin
.LBB131_12:
	ldw r1, r14+%lo(fio_stat)
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB131_13:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB131_14:
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end131:
	.size	f77_rd_begin, .Lfunc_end131-f77_rd_begin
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
	bne r3, r0, .LBB132_4
.LBB132_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB132_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB132_2
.LBB132_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB132_4:
	lui r1, %hi(fio_ibuf)
	stw r1+%lo(fio_ibuf), r0
	add r3, r13, r0
	add r4, r0, r0
	jal r31, fio_resolve
	lui r3, %hi(fio_in)
	stw r3+%lo(fio_in), r1
	addi r3, r13, -1
	addi r4, r0, 98
	bgtu r3, r4, .LBB132_7
.LBB132_5:
	slli r5, r13, 2
	lui r6, %hi(fio_ufile)
	addi r6, r6, %lo(fio_ufile)
	add r6, r5, r6
	ldw r6, r6+0
	beq r6, r0, .LBB132_7
.LBB132_6:
	lui r6, %hi(fio_uform)
	addi r6, r6, %lo(fio_uform)
	add r5, r5, r6
	ldw r5, r5+0
	addi r6, r0, 2
	beq r5, r6, .LBB132_24
.LBB132_7:
	lui r5, %hi(fio_unit)
	stw r5+%lo(fio_unit), r13
	addi r5, r13, -100
	addi r6, r0, -99
	bltu r5, r6, .LBB132_10
.LBB132_8:
	slli r7, r13, 2
	lui r8, %hi(fio_ufile)
	addi r8, r8, %lo(fio_ufile)
	add r8, r7, r8
	ldw r8, r8+0
	beq r8, r0, .LBB132_10
.LBB132_9:
	lui r8, %hi(fio_uaction)
	addi r8, r8, %lo(fio_uaction)
	add r7, r7, r8
	ldw r7, r7+0
	addi r8, r0, 2
	beq r7, r8, .LBB132_25
.LBB132_10:
	bgtu r3, r4, .LBB132_15
.LBB132_11:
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
	bltu r5, r6, .LBB132_19
.LBB132_12:
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r14, r4
	ldw r4, r4+0
	beq r4, r0, .LBB132_19
.LBB132_13:
	ble r3, r0, .LBB132_27
.LBB132_14:
	addi r3, r3, -1
	lui r4, %hi(fio_urecl)
	addi r4, r4, %lo(fio_urecl)
	add r4, r14, r4
	ldw r4, r4+0
	mul r4, r4, r3
	add r3, r1, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB132_20
.LBB132_15:
	lui r4, %hi(fio_rec_next)
	ldw r3, r4+%lo(fio_rec_next)
	stw r4+%lo(fio_rec_next), r0
	bltu r5, r6, .LBB132_21
.LBB132_16:
	slli r4, r13, 2
	lui r5, %hi(fio_udirect)
	addi r5, r5, %lo(fio_udirect)
	add r5, r4, r5
	ldw r5, r5+0
	beq r5, r0, .LBB132_21
.LBB132_17:
	ble r3, r0, .LBB132_27
.LBB132_18:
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
	jal r0, .LBB132_22
.LBB132_19:
	bne r3, r0, .LBB132_23
.LBB132_20:
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r14, r1
	ldw r1, r1+0
	jal r0, .LBB132_22
.LBB132_21:
	add r1, r0, r0
	bne r3, r0, .LBB132_23
.LBB132_22:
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
.LBB132_23:
	lui r4, %hi(.L.str.66)
	addi r4, r4, %lo(.L.str.66)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB132_24:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	lui r5, %hi(.L.str.62)
	addi r5, r5, %lo(.L.str.62)
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	jal r0, .LBB132_26
.LBB132_25:
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	lui r5, %hi(.L.str.65)
	addi r5, r5, %lo(.L.str.65)
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
.LBB132_26:
	addi r3, r0, 2
	add r6, r13, r0
	jal r31, fio_die
.LBB132_27:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end132:
	.size	fio_xrd_begin, .Lfunc_end132-fio_xrd_begin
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
	beq r3, r17, .LBB133_21
.LBB133_1:
	add r11, r7, r0
	add r12, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	stb r1+%lo(fio_busy), r17
	lui r18, %hi(fio_uend_init)
	ldbu r1, r18+%lo(fio_uend_init)
	bne r1, r0, .LBB133_5
.LBB133_2:
	addi r5, r0, -400
	lui r1, %hi(fio_uend+400)
	addi r1, r1, %lo(fio_uend+400)
	addi r3, r0, -1
	add r4, r0, r0
.LBB133_3:
	add r6, r5, r1
	stw r6+0, r3
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB133_3
.LBB133_4:
	stb r18+%lo(fio_uend_init), r17
.LBB133_5:
	lui r1, %hi(fio_flags_next)
	ldw r3, r1+%lo(fio_flags_next)
	lui r4, %hi(fio_flags)
	stw r4+%lo(fio_flags), r3
	stw r1+%lo(fio_flags_next), r0
	lui r16, %hi(fio_stat)
	stw r16+%lo(fio_stat), r0
	lui r19, %hi(fio_in_guard)
	stb r19+%lo(fio_in_guard), r0
	beq r3, r0, .LBB133_14
.LBB133_6:
	stb r19+%lo(fio_in_guard), r17
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB133_13
.LBB133_7:
	lui r1, %hi(fio_noadv)
	ldw r3, r1+%lo(fio_noadv)
	addi r1, r0, -1
	ble r3, r1, .LBB133_22
.LBB133_8:
	ldbu r3, r18+%lo(fio_uend_init)
	bne r3, r0, .LBB133_12
.LBB133_9:
	addi r5, r0, -400
	lui r3, %hi(fio_uend+400)
	addi r3, r3, %lo(fio_uend+400)
	add r4, r0, r0
.LBB133_10:
	add r6, r5, r3
	stw r6+0, r1
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB133_10
.LBB133_11:
	stb r18+%lo(fio_uend_init), r17
.LBB133_12:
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
.LBB133_13:
	stb r19+%lo(fio_in_guard), r0
	jal r0, .LBB133_20
.LBB133_14:
	lui r1, %hi(fio_noadv)
	ldw r3, r1+%lo(fio_noadv)
	addi r1, r0, -1
	ble r3, r1, .LBB133_22
.LBB133_15:
	ldbu r3, r18+%lo(fio_uend_init)
	bne r3, r0, .LBB133_19
.LBB133_16:
	addi r5, r0, -400
	lui r3, %hi(fio_uend+400)
	addi r3, r3, %lo(fio_uend+400)
	add r4, r0, r0
.LBB133_17:
	add r6, r5, r3
	stw r6+0, r1
	addi r6, r5, 4
	add r5, r6, r0
	bne r6, r4, .LBB133_17
.LBB133_18:
	stb r18+%lo(fio_uend_init), r17
.LBB133_19:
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
.LBB133_20:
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
.LBB133_21:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB133_22:
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end133:
	.size	f77_rd_begin_int, .Lfunc_end133-f77_rd_begin_int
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
	beq r5, r1, .LBB134_11
.LBB134_1:
	stb r4+%lo(fio_busy), r1
	lui r4, %hi(fio_uend_init)
	ldbu r5, r4+%lo(fio_uend_init)
	bne r5, r0, .LBB134_5
.LBB134_2:
	addi r8, r0, -400
	lui r5, %hi(fio_uend+400)
	addi r5, r5, %lo(fio_uend+400)
	addi r6, r0, -1
	add r7, r0, r0
.LBB134_3:
	add r9, r8, r5
	stw r9+0, r6
	addi r9, r8, 4
	add r8, r9, r0
	bne r9, r7, .LBB134_3
.LBB134_4:
	stb r4+%lo(fio_uend_init), r1
.LBB134_5:
	lui r4, %hi(fio_flags_next)
	ldw r5, r4+%lo(fio_flags_next)
	lui r6, %hi(fio_flags)
	stw r6+%lo(fio_flags), r5
	stw r4+%lo(fio_flags_next), r0
	lui r12, %hi(fio_stat)
	stw r12+%lo(fio_stat), r0
	lui r13, %hi(fio_in_guard)
	stb r13+%lo(fio_in_guard), r0
	beq r5, r0, .LBB134_9
.LBB134_6:
	add r11, r3, r0
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB134_8
.LBB134_7:
	add r3, r11, r0
	jal r31, fio_ru_begin
.LBB134_8:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB134_10
.LBB134_9:
	jal r31, fio_ru_begin
.LBB134_10:
	ldw r1, r12+%lo(fio_stat)
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB134_11:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end134:
	.size	f77_ru_begin, .Lfunc_end134-f77_ru_begin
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
	bne r3, r0, .LBB135_4
.LBB135_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB135_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB135_2
.LBB135_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB135_4:
	add r3, r12, r0
	add r4, r0, r0
	jal r31, fio_resolve
	add r11, r1, r0
	addi r13, r12, -1
	addi r15, r0, 98
	slli r14, r12, 2
	bgtu r13, r15, .LBB135_7
.LBB135_5:
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB135_7
.LBB135_6:
	lui r1, %hi(fio_uform)
	addi r1, r1, %lo(fio_uform)
	add r1, r14, r1
	ldw r1, r1+0
	addi r3, r0, 1
	beq r1, r3, .LBB135_48
.LBB135_7:
	addi r1, r12, -100
	addi r3, r0, -99
	bltu r1, r3, .LBB135_10
.LBB135_8:
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r4, r14, r4
	ldw r4, r4+0
	beq r4, r0, .LBB135_10
.LBB135_9:
	lui r4, %hi(fio_uaction)
	addi r4, r4, %lo(fio_uaction)
	add r4, r14, r4
	ldw r4, r4+0
	addi r5, r0, 2
	beq r4, r5, .LBB135_49
.LBB135_10:
	lui r5, %hi(fio_in)
	lui r4, %hi(fio_unit)
	bgtu r13, r15, .LBB135_12
.LBB135_11:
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
	jal r0, .LBB135_13
.LBB135_12:
	stw r5+%lo(fio_in), r11
	stw r4+%lo(fio_unit), r12
.LBB135_13:
	lui r5, %hi(fio_rec_next)
	ldw r4, r5+%lo(fio_rec_next)
	stw r5+%lo(fio_rec_next), r0
	bltu r1, r3, .LBB135_17
.LBB135_14:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB135_17
.LBB135_15:
	ble r4, r0, .LBB135_51
.LBB135_16:
	addi r1, r4, -1
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r3, r14, r3
	ldw r3, r3+0
	mul r4, r3, r1
	add r3, r11, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB135_18
.LBB135_17:
	bne r4, r0, .LBB135_42
.LBB135_18:
	lui r1, %hi(fio_upos)
	stw r1+%lo(fio_upos), r0
	bgtu r13, r15, .LBB135_29
.LBB135_19:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB135_29
.LBB135_20:
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r15, r14, r1
	ldw r13, r15+0
	lui r16, %hi(fio_ureccap)
	ldw r12, r16+%lo(fio_ureccap)
	ble r13, r12, .LBB135_27
.LBB135_21:
	lui r1, 262144
	addi r1, r1, -1
.LBB135_22:
	sgt r3, r12, r1
	slli r4, r12, 1
	xor r5, r13, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r12, r4, r3
	blt r12, r13, .LBB135_22
.LBB135_23:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB135_52
.LBB135_24:
	add r14, r1, r0
	lui r13, %hi(fio_urec)
	ldw r4, r13+%lo(fio_urec)
	ldw r5, r16+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r13+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB135_26
.LBB135_25:
	jal r31, free
.LBB135_26:
	stw r13+%lo(fio_urec), r14
	stw r16+%lo(fio_ureccap), r12
.LBB135_27:
	lui r1, %hi(fio_urec)
	ldw r3, r1+%lo(fio_urec)
	ldw r5, r15+0
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fread
	lui r3, %hi(fio_ulen)
	stw r3+%lo(fio_ulen), r1
	bne r1, r0, .LBB135_41
.LBB135_28:
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	addi r3, r0, 2
	jal r31, fio_die
.LBB135_29:
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r12, r14, r1
	ldw r1, r12+0
	blt r1, r0, .LBB135_31
.LBB135_30:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r12+0
	bge r1, r3, .LBB135_45
.LBB135_31:
	addi r3, sp, 4
	addi r12, r0, 1
	addi r13, r0, 4
	add r4, r12, r0
	add r5, r13, r0
	add r6, r11, r0
	jal r31, fread
	bne r1, r13, .LBB135_43
.LBB135_32:
	addi r3, sp, 4
	addi r1, r3, 3
	ldbu r1, r1+0
	slli r1, r1, 24
	addi r4, r0, -1
	ble r1, r4, .LBB135_44
.LBB135_33:
	ldhu r4, sp+4
	addi r3, r3, 2
	ldbu r3, r3+0
	slli r3, r3, 16
	or  r3, r4, r3
	or  r12, r3, r1
	lui r15, %hi(fio_ureccap)
	ldw r13, r15+%lo(fio_ureccap)
	lui r16, %hi(fio_urec)
	ble r12, r13, .LBB135_40
.LBB135_34:
	lui r1, 262144
	addi r1, r1, -1
.LBB135_35:
	sgt r3, r13, r1
	slli r4, r13, 1
	xor r5, r12, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r13, r4, r3
	blt r13, r12, .LBB135_35
.LBB135_36:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB135_46
.LBB135_37:
	add r14, r1, r0
	ldw r4, r16+%lo(fio_urec)
	ldw r5, r15+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r16+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB135_39
.LBB135_38:
	jal r31, free
.LBB135_39:
	stw r16+%lo(fio_urec), r14
	stw r15+%lo(fio_ureccap), r13
.LBB135_40:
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
.LBB135_41:
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB135_42:
	lui r4, %hi(.L.str.66)
	addi r4, r4, %lo(.L.str.66)
	jal r0, .LBB135_47
.LBB135_43:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	stw r1+0, r12
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	add r3, r12, r0
	jal r31, fio_die
.LBB135_44:
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	addi r3, r0, 2
	jal r31, fio_die
.LBB135_45:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r1, r14, r1
	addi r3, r0, 1
	stw r1+0, r3
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	jal r31, fio_die
.LBB135_46:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
.LBB135_47:
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.LBB135_48:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	lui r5, %hi(.L.str.61)
	addi r5, r5, %lo(.L.str.61)
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	jal r0, .LBB135_50
.LBB135_49:
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	lui r5, %hi(.L.str.65)
	addi r5, r5, %lo(.L.str.65)
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
.LBB135_50:
	addi r3, r0, 2
	add r6, r12, r0
	jal r31, fio_die
.LBB135_51:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	addi r3, r0, 2
	jal r31, fio_die
.LBB135_52:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.Lfunc_end135:
	.size	fio_ru_begin, .Lfunc_end135-fio_ru_begin
                                        # -- End function
	.globl	f77_wr_i                        # -- Begin function f77_wr_i
	.p2align	2
	.type	f77_wr_i,@function
f77_wr_i:                               # @f77_wr_i
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB136_8
.LBB136_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB136_6
.LBB136_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB136_6
.LBB136_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB136_5
.LBB136_4:
	add r3, r11, r0
	jal r31, fio_xwr_i
.LBB136_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB136_7
.LBB136_6:
	jal r31, fio_xwr_i
.LBB136_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB136_8:
	jalr r0, r31, 0
.Lfunc_end136:
	.size	f77_wr_i, .Lfunc_end136-f77_wr_i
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
	beq r1, r0, .LBB137_5
.LBB137_1:
	lui r5, %hi(.L.str.99)
	addi r5, r5, %lo(.L.str.99)
	addi r3, sp, 40
	addi r4, r0, 32
	addi r6, r0, 12
	add r7, r11, r0
	jal r31, snprintf
	ldbu r1, sp+40
	beq r1, r0, .LBB137_4
.LBB137_2:
	addi r3, sp, 40
	addi r11, r3, 1
.LBB137_3:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB137_3
.LBB137_4:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	jal r0, .LBB137_42
.LBB137_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB137_9
.LBB137_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB137_8
.LBB137_7:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	bgt r4, r0, .LBB137_9
.LBB137_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB137_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB137_23
.LBB137_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI137_0)
	addi r4, r4, %lo(.LJTI137_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB137_11:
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
.LBB137_12:
	sgtu r6, r5, r1
	sub r6, r0, r6
	srl r7, r11, r5
	and r6, r7, r6
	xor r6, r7, r6
	beq r6, r0, .LBB137_14
.LBB137_13:
	addi r4, r4, 1
	add r5, r5, r12
	bne r3, r4, .LBB137_12
.LBB137_14:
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
	lui r9, %hi(.L.str.109)
	addi r9, r9, %lo(.L.str.109)
	add r10, r0, r0
	jal r0, .LBB137_16
.LBB137_15:
	addi r14, sp, 40
	add r14, r14, r6
	stb r14+0, lr
	addi r6, r6, -1
	add r10, r10, r12
	beq r6, r3, .LBB137_18
.LBB137_16:
	add lr, r7, r0
	bgtu r10, r8, .LBB137_15
.LBB137_17:
	sgtu lr, r10, r1
	sub lr, r0, lr
	srl r14, r11, r10
	and lr, r14, lr
	xor lr, r14, lr
	and lr, lr, r5
	add lr, lr, r9
	ldbu lr, lr+0
	jal r0, .LBB137_15
.LBB137_18:
	stb r4+0, r0
	or  r1, r11, r13
	bne r1, r0, .LBB137_22
.LBB137_19:
	lui r1, %hi(fio_fmt)
	ldw r1, r1+%lo(fio_fmt)
	lui r3, %hi(fio_pos)
	ldw r3, r3+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+-1
	addi r4, r0, 48
	bne r3, r4, .LBB137_22
.LBB137_20:
	ldbu r1, r1+-2
	addi r3, r0, 46
	bne r1, r3, .LBB137_22
.LBB137_21:
	stb sp+40, r0
.LBB137_22:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 40
	jal r31, fio_field
	jal r0, .LBB137_38
.LBB137_23:
	beq r1, r0, .LBB137_42
.LBB137_24:
	stb sp+40, r1
	addi r6, sp, 40
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB137_26
.LBB137_25:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB137_26:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.93)
	addi r7, r7, %lo(.L.str.93)
	addi r3, r0, 2
	jal r31, fio_die
.LBB137_27:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB137_32
.LBB137_28:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB137_31
.LBB137_29:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB137_30:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB137_30
.LBB137_31:
	add r11, r12, r0
.LBB137_32:
	addi r12, sp, 1064
.LBB137_33:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB137_33
	jal r0, .LBB137_38
.LBB137_34:
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	addi r13, r0, 2
	blt r1, r13, .LBB137_37
.LBB137_35:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB137_36:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB137_36
.LBB137_37:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	andi r1, r1, 18
	xori r3, r1, 84
	jal r31, fio_putc
.LBB137_38:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB137_40
.LBB137_39:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB137_40:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB137_42
.LBB137_41:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB137_42:
	ldw r15, sp+1068
	ldw r14, sp+1072
	ldw r13, sp+1076
	ldw r12, sp+1080
	ldw r11, sp+1084
	ldw lr, sp+0
	addi sp, sp, 1088
	jalr r0, r31, 0
.LBB137_43:
	lui r3, %hi(fio_d)
	stw r3+%lo(fio_d), r0
.LBB137_44:
	lui r15, %hi(fio_d)
	ldw r3, r15+%lo(fio_d)
	addi r14, r0, 1
	blt r3, r14, .LBB137_47
.LBB137_45:
	srai r1, r11, 31
	xor r3, r11, r1
	sub r6, r3, r1
	lui r5, %hi(.L.str.94)
	addi r5, r5, %lo(.L.str.94)
	addi r12, sp, 8
	addi r4, r0, 32
	add r3, r12, r0
	jal r31, snprintf
	add r3, r12, r0
	jal r31, strlen
	add r13, r1, r0
	addi r1, r0, 0
	slt r1, r11, r1
	lui r3, %hi(.L.str.68)
	addi r3, r3, %lo(.L.str.68)
	lui r4, %hi(.L.str.96)
	addi r4, r4, %lo(.L.str.96)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r11, r3, r1
	ldw r1, r15+%lo(fio_d)
	sgt r3, r1, r13
	sub r1, r1, r13
	sub r3, r0, r3
	and r7, r1, r3
	lui r5, %hi(.L.str.95)
	addi r5, r5, %lo(.L.str.95)
	addi r3, sp, 40
	addi r4, r0, 1024
	add r6, r11, r0
	add r8, r0, r0
	add r9, r12, r0
	jal r31, snprintf
	ldw r1, r15+%lo(fio_d)
	blt r13, r1, .LBB137_54
.LBB137_46:
	lui r5, %hi(.L.str.97)
	addi r5, r5, %lo(.L.str.97)
	addi r3, sp, 40
	addi r4, r0, 1024
	addi r7, sp, 8
	jal r0, .LBB137_53
.LBB137_47:
	addi r3, r0, 73
	bne r1, r3, .LBB137_52
.LBB137_48:
	lui r1, %hi(fio_fmt)
	ldw r1, r1+%lo(fio_fmt)
	lui r3, %hi(fio_pos)
	ldw r3, r3+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+-1
	addi r4, r0, 48
	bne r3, r4, .LBB137_52
.LBB137_49:
	bne r11, r0, .LBB137_52
.LBB137_50:
	ldbu r1, r1+-2
	andi r1, r1, 255
	addi r3, r0, 46
	bne r1, r3, .LBB137_52
.LBB137_51:
	stb sp+40, r0
	jal r0, .LBB137_54
.LBB137_52:
	lui r5, %hi(.L.str.98)
	addi r5, r5, %lo(.L.str.98)
	addi r3, sp, 40
	addi r4, r0, 1024
.LBB137_53:
	add r6, r11, r0
	jal r31, snprintf
.LBB137_54:
	lui r1, %hi(fio_sp)
	ldbu r1, r1+%lo(fio_sp)
	bne r1, r14, .LBB137_59
.LBB137_55:
	ldbu r1, sp+40
	beq r1, r0, .LBB137_59
.LBB137_56:
	addi r13, r0, 43
	beq r1, r13, .LBB137_59
.LBB137_57:
	addi r3, r0, 45
	beq r1, r3, .LBB137_59
.LBB137_58:
	addi r11, sp, 40
	addi r12, r11, 1
	add r3, r11, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r11, r0
	jal r31, memmove
	stb sp+40, r13
.LBB137_59:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 40
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r14, .LBB137_39
	jal r0, .LBB137_40
.Lfunc_end137:
	.size	fio_xwr_i, .Lfunc_end137-fio_xwr_i
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI137_0,@object
.LJTI137_0:
	.word	.LBB137_27
	.word	.LBB137_11
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_43
	.word	.LBB137_24
	.word	.LBB137_44
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_34
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_11
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_24
	.word	.LBB137_11
	.size	.LJTI137_0, 104
                                        # -- End function
	.text
	.globl	f77_wr_in                       # -- Begin function f77_wr_in
	.p2align	2
	.type	f77_wr_in,@function
f77_wr_in:                              # @f77_wr_in
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB138_8
.LBB138_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB138_6
.LBB138_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB138_6
.LBB138_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB138_5
.LBB138_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_in
.LBB138_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB138_7
.LBB138_6:
	jal r31, fio_xwr_in
.LBB138_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB138_8:
	jalr r0, r31, 0
.Lfunc_end138:
	.size	f77_wr_in, .Lfunc_end138-f77_wr_in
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
	bne r4, r13, .LBB139_7
.LBB139_1:
	beq r1, r0, .LBB139_7
.LBB139_2:
	lui r5, %hi(.L.str.99)
	addi r5, r5, %lo(.L.str.99)
	addi r3, sp, 4
	addi r4, r0, 32
	addi r6, r0, 7
	add r7, r11, r0
	jal r31, snprintf
	ldbu r1, sp+4
	beq r1, r0, .LBB139_5
.LBB139_3:
	addi r3, sp, 4
	addi r11, r3, 1
.LBB139_4:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB139_4
.LBB139_5:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
.LBB139_6:
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jalr r0, r31, 0
.LBB139_7:
	bne r1, r0, .LBB139_21
.LBB139_8:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB139_11
.LBB139_9:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB139_20
.LBB139_10:
	lui r5, %hi(fio_rep)
	ldw r5, r5+%lo(fio_rep)
	ble r5, r0, .LBB139_20
.LBB139_11:
	addi r3, r0, 65
	bne r1, r3, .LBB139_21
.LBB139_12:
	sth sp+4, r11
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	bne r4, r13, .LBB139_22
.LBB139_13:
	addi r11, r0, 1
	beq r1, r11, .LBB139_18
.LBB139_14:
	addi r3, r0, 3
	blt r1, r3, .LBB139_17
.LBB139_15:
	addi r12, r1, -1
	addi r11, r0, 32
	addi r14, r0, 1
.LBB139_16:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r14, .LBB139_16
.LBB139_17:
	add r11, r13, r0
.LBB139_18:
	addi r12, sp, 4
.LBB139_19:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB139_19
	jal r0, .LBB139_26
.LBB139_20:
	stw r3+%lo(fio_desc), r0
	add r12, r4, r0
	jal r31, fio_next_desc
	add r4, r12, r0
	addi r3, r0, 65
	beq r1, r3, .LBB139_12
.LBB139_21:
	add r3, r11, r0
	ldw r14, sp+36
	ldw r13, sp+40
	ldw r12, sp+44
	ldw r11, sp+48
	ldw lr, sp+0
	addi sp, sp, 52
	jal r0, fio_xwr_i
.LBB139_22:
	blt r1, r13, .LBB139_25
.LBB139_23:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB139_24:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB139_24
.LBB139_25:
	slli r1, r11, 24
	srai r3, r1, 24
	jal r31, fio_putc
.LBB139_26:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB139_28
.LBB139_27:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB139_28:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB139_6
.LBB139_29:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB139_6
.Lfunc_end139:
	.size	fio_xwr_in, .Lfunc_end139-fio_xwr_in
                                        # -- End function
	.globl	f77_wr_d                        # -- Begin function f77_wr_d
	.p2align	2
	.type	f77_wr_d,@function
f77_wr_d:                               # @f77_wr_d
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB140_8
.LBB140_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB140_6
.LBB140_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB140_6
.LBB140_3:
	add r13, r3, r0
	add r12, r4, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB140_5
.LBB140_4:
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_xwr_d
.LBB140_5:
	stb r11+%lo(fio_in_guard), r0
	jal r0, .LBB140_7
.LBB140_6:
	jal r31, fio_xwr_d
.LBB140_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB140_8:
	jalr r0, r31, 0
.Lfunc_end140:
	.size	f77_wr_d, .Lfunc_end140-f77_wr_d
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_xwr_d
	.type	.LCPI141_0,@object
.LCPI141_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI141_0, 8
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
	beq r1, r0, .LBB141_5
.LBB141_1:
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
	beq r12, r0, .LBB141_21
.LBB141_2:
	addi r13, r0, 21
	blt r1, r13, .LBB141_24
.LBB141_3:
	addi r12, r0, 42
.LBB141_4:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB141_4
	jal r0, .LBB141_30
.LBB141_5:
	lui r1, %hi(fio_eor)
	ldbu r1, r1+%lo(fio_eor)
	add r11, r0, r0
	bne r1, r0, .LBB141_8
.LBB141_6:
	lui r1, %hi(fio_desc)
	ldw r11, r1+%lo(fio_desc)
	beq r11, r0, .LBB141_40
.LBB141_7:
	lui r3, %hi(fio_rep)
	ldw r3, r3+%lo(fio_rep)
	ble r3, r0, .LBB141_40
.LBB141_8:
	addi r1, r0, 64
	ble r11, r1, .LBB141_41
.LBB141_9:
	addi r1, r0, 65
	bne r11, r1, .LBB141_42
.LBB141_10:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 7
	bltu r1, r3, .LBB141_15
.LBB141_11:
	addi r12, r0, 8
	addi r1, r0, 9
	blt r11, r1, .LBB141_14
.LBB141_12:
	addi r13, r11, -7
	addi r11, r0, 32
	addi r14, r0, 1
.LBB141_13:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB141_13
.LBB141_14:
	add r11, r12, r0
.LBB141_15:
	addi r12, sp, 1052
.LBB141_16:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB141_16
.LBB141_17:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB141_19
.LBB141_18:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB141_19:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB141_33
.LBB141_20:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB141_33
.LBB141_21:
	addi r13, r0, 26
	blt r1, r13, .LBB141_34
.LBB141_22:
	addi r12, r0, 42
.LBB141_23:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB141_23
	jal r0, .LBB141_32
.LBB141_24:
	addi r3, r0, 20
	beq r1, r3, .LBB141_27
.LBB141_25:
	sub r13, r13, r1
	addi r12, r0, 32
.LBB141_26:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r11, .LBB141_26
.LBB141_27:
	ldbu r1, sp+28
	beq r1, r0, .LBB141_30
.LBB141_28:
	addi r3, sp, 28
	addi r12, r3, 1
.LBB141_29:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r12+0
	addi r12, r12, 1
	bne r1, r0, .LBB141_29
.LBB141_30:
	addi r13, r0, 6
	addi r12, r0, 32
.LBB141_31:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgtu r13, r11, .LBB141_31
.LBB141_32:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
.LBB141_33:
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
.LBB141_34:
	addi r3, r0, 25
	beq r1, r3, .LBB141_37
.LBB141_35:
	sub r13, r13, r1
	addi r12, r0, 32
.LBB141_36:
	add r3, r12, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r11, .LBB141_36
.LBB141_37:
	ldbu r1, sp+28
	beq r1, r0, .LBB141_32
.LBB141_38:
	addi r3, sp, 28
	addi r11, r3, 1
.LBB141_39:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB141_39
	jal r0, .LBB141_32
.LBB141_40:
	stw r1+%lo(fio_desc), r0
	jal r31, fio_next_desc
	add r11, r1, r0
	addi r1, r0, 64
	bgt r11, r1, .LBB141_9
.LBB141_41:
	beq r11, r0, .LBB141_33
	jal r0, .LBB141_44
.LBB141_42:
	addi r1, r0, 73
	beq r11, r1, .LBB141_111
.LBB141_43:
	addi r1, r0, 76
	beq r11, r1, .LBB141_111
.LBB141_44:
	addi r1, r11, -66
	addi r3, r0, 24
	bgtu r1, r3, .LBB141_57
.LBB141_45:
	addi r12, r0, 1
	sll r1, r12, r1
	lui r3, 4098
	addi r3, r3, 1
	and r1, r1, r3
	beq r1, r0, .LBB141_57
.LBB141_46:
	lui r1, %hi(fio_single)
	ldbu r1, r1+%lo(fio_single)
	bne r1, r12, .LBB141_48
.LBB141_47:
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
	jal r0, .LBB141_49
.LBB141_48:
	addi r3, sp, 12
	addi r4, sp, 1052
	addi r5, r0, 8
	jal r31, memcpy
.LBB141_49:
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
.LBB141_50:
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
	beq r7, r0, .LBB141_52
.LBB141_51:
	addi r5, r5, 1
	add r6, r6, r11
	bne r4, r5, .LBB141_50
.LBB141_52:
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
	lui r10, %hi(.L.str.109)
	addi r10, r10, %lo(.L.str.109)
	add lr, r0, r0
	jal r0, .LBB141_54
.LBB141_53:
	addi r16, sp, 28
	add r16, r16, r7
	stb r16+0, r15
	addi r7, r7, -1
	add lr, lr, r11
	beq r7, r4, .LBB141_56
.LBB141_54:
	add r15, r8, r0
	bgtu lr, r9, .LBB141_53
.LBB141_55:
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
	jal r0, .LBB141_53
.LBB141_56:
	stb r5+0, r0
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 28
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r12, .LBB141_18
	jal r0, .LBB141_19
.LBB141_57:
	ldw r7, sp+1056
	ldw r6, sp+1052
	feq.d r1, r6, r6
	and r3, r1, r1
	xori r4, r3, 1
	lui r1, %hi(.LCPI141_0)
	addi r1, r1, %lo(.LCPI141_0)
	bne r4, r0, .LBB141_62
.LBB141_58:
	fsub.d r4, r6, r6
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r4, r4, r16
	beq r4, r0, .LBB141_62
.LBB141_59:
	addi r1, r0, 70
	bne r11, r1, .LBB141_65
.LBB141_60:
	lui r1, %hi(fio_scale)
	ldw r4, r1+%lo(fio_scale)
	lui r12, %hi(fio_d)
	ldw r1, r12+%lo(fio_d)
	beq r4, r0, .LBB141_75
.LBB141_61:
	addi r3, sp, 28
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	jal r31, fio_fscaled
	jal r0, .LBB141_77
.LBB141_62:
	lui r4, %hi(fio_w)
	ldw r11, r4+%lo(fio_w)
	beq r3, r0, .LBB141_114
.LBB141_63:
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
	lui r4, %hi(.L.str.113)
	addi r4, r4, %lo(.L.str.113)
	lui r5, %hi(.L.str.112)
	addi r5, r5, %lo(.L.str.112)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r4, r4, r3
	beq r1, r0, .LBB141_115
.LBB141_64:
	stb sp+28, r1
	addi r1, sp, 28
	addi r3, r1, 1
	jal r0, .LBB141_116
.LBB141_65:
	lui r13, %hi(fio_w)
	addi r1, r0, 71
	bne r11, r1, .LBB141_72
.LBB141_66:
	ldw r3, r13+%lo(fio_w)
	bne r3, r0, .LBB141_72
.LBB141_67:
	lui r3, %hi(fio_dgiven)
	ldbu r3, r3+%lo(fio_dgiven)
	andi r3, r3, 1
	bne r3, r0, .LBB141_72
.LBB141_68:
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
	bne r1, r0, .LBB141_79
.LBB141_69:
	ldw r9, sp+1056
	ldw r8, sp+1052
	feq.d r1, r8, r8
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB141_79
.LBB141_70:
	fsub.d r4, r8, r8
	feq.d r1, r4, r16
	xori r1, r1, 1
	bne r1, r0, .LBB141_79
.LBB141_71:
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
	jal r0, .LBB141_79
.LBB141_72:
	beq r11, r1, .LBB141_85
.LBB141_73:
	addi r1, r0, -2
	and r1, r11, r1
	addi r3, r0, 68
	bne r1, r3, .LBB141_88
.LBB141_74:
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
	jal r0, .LBB141_78
.LBB141_75:
	lui r5, %hi(.L.str.114)
	addi r5, r5, %lo(.L.str.114)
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
	bne r1, r0, .LBB141_77
.LBB141_76:
	lui r4, %hi(.L.str.115)
	addi r4, r4, %lo(.L.str.115)
	addi r3, sp, 28
	jal r31, strcat
.LBB141_77:
	addi r11, sp, 28
	add r3, r11, r0
	jal r31, fio_plus
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	add r3, r11, r0
.LBB141_78:
	jal r31, fio_drop_zero
.LBB141_79:
	lui r1, %hi(fio_eover)
	ldbu r3, r1+%lo(fio_eover)
	addi r13, r0, 1
	bne r3, r13, .LBB141_84
.LBB141_80:
	stb r1+%lo(fio_eover), r0
	lui r4, %hi(.L.str.118)
	addi r4, r4, %lo(.L.str.118)
	addi r11, sp, 28
	add r3, r11, r0
	jal r31, strcpy
	add r3, r11, r0
	jal r31, strlen
	lui r14, %hi(fio_w)
	ldw r3, r14+%lo(fio_w)
	bgt r1, r3, .LBB141_84
.LBB141_81:
	addi r15, r0, 1022
	lui r11, %hi(.L.str.119)
	addi r11, r11, %lo(.L.str.119)
.LBB141_82:
	addi r3, sp, 28
	jal r31, strlen
	bgtu r1, r15, .LBB141_84
.LBB141_83:
	addi r12, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, strlen
	ldw r3, r14+%lo(fio_w)
	ble r1, r3, .LBB141_82
.LBB141_84:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 28
	jal r31, fio_field
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	bge r3, r13, .LBB141_18
	jal r0, .LBB141_19
.LBB141_85:
	lui r15, %hi(fio_d)
	ldw r3, r15+%lo(fio_d)
	addi r14, r0, 1
	sgt r1, r3, r14
	sub r1, r0, r1
	xori r4, r3, 1
	and r1, r4, r1
	xori r12, r1, 1
	addi r1, r0, -1
	beq r3, r0, .LBB141_93
.LBB141_86:
	feq.d r3, r6, r16
	beq r3, r0, .LBB141_91
.LBB141_87:
	add r14, r0, r0
	jal r0, .LBB141_93
.LBB141_88:
	addi r1, r0, 339
	beq r11, r1, .LBB141_90
.LBB141_89:
	addi r1, r0, 334
	bne r11, r1, .LBB141_110
.LBB141_90:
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
	jal r0, .LBB141_79
.LBB141_91:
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
	bne r3, r0, .LBB141_93
.LBB141_92:
	addi r6, r12, -1
	lui r5, %hi(.L.str.116)
	addi r5, r5, %lo(.L.str.116)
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
.LBB141_93:
	beq r14, r0, .LBB141_95
.LBB141_94:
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
	jal r0, .LBB141_108
.LBB141_95:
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
	lui r5, %hi(.L.str.114)
	addi r5, r5, %lo(.L.str.114)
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
	bgt r17, r0, .LBB141_97
.LBB141_96:
	lui r4, %hi(.L.str.115)
	addi r4, r4, %lo(.L.str.115)
	addi r3, sp, 28
	jal r31, strcat
.LBB141_97:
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
	blt r1, r12, .LBB141_102
.LBB141_98:
	addi r3, sp, 28
	jal r31, strlen
	ble r1, r11, .LBB141_102
.LBB141_99:
	ldw r1, r13+%lo(fio_w)
	blt r1, r12, .LBB141_105
.LBB141_100:
	addi r11, r0, 42
	add r15, r0, r0
.LBB141_101:
	add r3, r11, r0
	jal r31, fio_putc
	addi r15, r15, 1
	ldw r1, r13+%lo(fio_w)
	blt r15, r1, .LBB141_101
	jal r0, .LBB141_105
.LBB141_102:
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, fio_field
	ldw r1, r13+%lo(fio_w)
	sgt r1, r1, r15
	sub r1, r0, r1
	and r1, r16, r1
	blt r1, r12, .LBB141_105
.LBB141_103:
	addi r13, r1, 1
	addi r11, r0, 32
.LBB141_104:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r12, .LBB141_104
.LBB141_105:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	blt r3, r12, .LBB141_107
.LBB141_106:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB141_107:
	ldw r1, r1+%lo(fio_rep)
	beq r1, r0, .LBB141_109
.LBB141_108:
	beq r14, r0, .LBB141_33
	jal r0, .LBB141_79
.LBB141_109:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	beq r14, r0, .LBB141_33
	jal r0, .LBB141_79
.LBB141_110:
	lui r5, %hi(.L.str.117)
	addi r5, r5, %lo(.L.str.117)
	addi r3, sp, 28
	addi r4, r0, 1024
	jal r31, snprintf
	jal r0, .LBB141_79
.LBB141_111:
	stb sp+28, r11
	addi r6, sp, 28
	addi r1, r6, 1
	stb r1+0, r0
	lui r1, %hi(fio_reading)
	ldbu r1, r1+%lo(fio_reading)
	addi r3, r0, 256
	blt r11, r3, .LBB141_113
.LBB141_112:
	addi r3, r0, 339
	seq r3, r11, r3
	slli r3, r3, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r3, r3, r4
	ldw r6, r3+0
.LBB141_113:
	lui r3, %hi(.L.str.42)
	addi r3, r3, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r3
	andi r1, r1, 1
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r3, r1
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.110)
	addi r7, r7, %lo(.L.str.110)
	addi r3, r0, 2
	jal r31, fio_die
.LBB141_114:
	lui r4, %hi(.L.str.111)
	addi r4, r4, %lo(.L.str.111)
.LBB141_115:
	addi r3, sp, 28
.LBB141_116:
	jal r31, strcpy
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, fio_field
	jal r0, .LBB141_17
.Lfunc_end141:
	.size	fio_xwr_d, .Lfunc_end141-fio_xwr_d
                                        # -- End function
	.globl	f77_wr_r                        # -- Begin function f77_wr_r
	.p2align	2
	.type	f77_wr_r,@function
f77_wr_r:                               # @f77_wr_r
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB142_8
.LBB142_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB142_6
.LBB142_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB142_6
.LBB142_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB142_5
.LBB142_4:
	add r3, r11, r0
	jal r31, fio_xwr_r
.LBB142_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB142_7
.LBB142_6:
	jal r31, fio_xwr_r
.LBB142_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB142_8:
	jalr r0, r31, 0
.Lfunc_end142:
	.size	f77_wr_r, .Lfunc_end142-f77_wr_r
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
	beq r1, r0, .LBB143_5
.LBB143_1:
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
	beq r12, r0, .LBB143_20
.LBB143_2:
	addi r12, r0, 13
	blt r1, r12, .LBB143_23
.LBB143_3:
	addi r11, r0, 42
	addi r13, r0, 1
.LBB143_4:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB143_4
	jal r0, .LBB143_29
.LBB143_5:
	lui r1, %hi(fio_eor)
	ldbu r4, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r4, r0, .LBB143_8
.LBB143_6:
	lui r4, %hi(fio_desc)
	ldw r1, r4+%lo(fio_desc)
	beq r1, r0, .LBB143_38
.LBB143_7:
	lui r5, %hi(fio_rep)
	ldw r5, r5+%lo(fio_rep)
	ble r5, r0, .LBB143_38
.LBB143_8:
	addi r4, r0, 65
	bne r1, r4, .LBB143_39
.LBB143_9:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB143_14
.LBB143_10:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB143_13
.LBB143_11:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB143_12:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB143_12
.LBB143_13:
	add r11, r12, r0
.LBB143_14:
	addi r12, sp, 4
.LBB143_15:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB143_15
.LBB143_16:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB143_18
.LBB143_17:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB143_18:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB143_40
.LBB143_19:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB143_40
.LBB143_20:
	addi r12, r0, 17
	blt r1, r12, .LBB143_32
.LBB143_21:
	addi r11, r0, 42
	addi r13, r0, 1
.LBB143_22:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB143_22
	jal r0, .LBB143_31
.LBB143_23:
	addi r3, r0, 12
	beq r1, r3, .LBB143_26
.LBB143_24:
	sub r12, r12, r1
	addi r11, r0, 32
	addi r13, r0, 1
.LBB143_25:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB143_25
.LBB143_26:
	ldbu r1, sp+8
	beq r1, r0, .LBB143_29
.LBB143_27:
	addi r3, sp, 8
	addi r11, r3, 1
.LBB143_28:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB143_28
.LBB143_29:
	addi r12, r0, 5
	addi r11, r0, 32
	addi r13, r0, 1
.LBB143_30:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgtu r12, r13, .LBB143_30
.LBB143_31:
	lui r1, %hi(fio_first_item)
	stb r1+%lo(fio_first_item), r0
	lui r1, %hi(fio_prev_char)
	stb r1+%lo(fio_prev_char), r0
	jal r0, .LBB143_40
.LBB143_32:
	addi r3, r0, 16
	beq r1, r3, .LBB143_35
.LBB143_33:
	sub r12, r12, r1
	addi r11, r0, 32
	addi r13, r0, 1
.LBB143_34:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB143_34
.LBB143_35:
	ldbu r1, sp+8
	beq r1, r0, .LBB143_31
.LBB143_36:
	addi r3, sp, 8
	addi r11, r3, 1
.LBB143_37:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB143_37
	jal r0, .LBB143_31
.LBB143_38:
	stw r4+%lo(fio_desc), r0
	add r11, r3, r0
	jal r31, fio_next_desc
	add r3, r11, r0
	addi r4, r0, 65
	beq r1, r4, .LBB143_9
.LBB143_39:
	lui r11, %hi(fio_single)
	addi r1, r0, 1
	stb r11+%lo(fio_single), r1
	fcvt.d.s r4, r3
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	stb r11+%lo(fio_single), r0
.LBB143_40:
	ldw r14, sp+72
	ldw r13, sp+76
	ldw r12, sp+80
	ldw r11, sp+84
	ldw lr, sp+0
	addi sp, sp, 88
	jalr r0, r31, 0
.Lfunc_end143:
	.size	fio_xwr_r, .Lfunc_end143-fio_xwr_r
                                        # -- End function
	.globl	f77_wr_c                        # -- Begin function f77_wr_c
	.p2align	2
	.type	f77_wr_c,@function
f77_wr_c:                               # @f77_wr_c
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB144_12
.LBB144_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB144_6
.LBB144_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB144_6
.LBB144_3:
	add r13, r3, r0
	add r12, r4, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB144_10
.LBB144_4:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	fcvt.d.s r4, r13
	beq r1, r0, .LBB144_9
.LBB144_5:
	fcvt.d.s r6, r12
	add r3, r4, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r0, r0
	jal r31, fio_list_cplx
	jal r0, .LBB144_10
.LBB144_6:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	fcvt.d.s r6, r3
	beq r1, r0, .LBB144_8
.LBB144_7:
	fcvt.d.s r8, r4
	add r3, r6, r0
	add r4, r7, r0
	add r5, r8, r0
	add r6, r9, r0
	add r7, r0, r0
	jal r31, fio_list_cplx
	jal r0, .LBB144_11
.LBB144_8:
	add r3, r6, r0
	add r11, r4, r0
	add r4, r7, r0
	jal r31, fio_xwr_d
	fcvt.d.s r4, r11
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	jal r0, .LBB144_11
.LBB144_9:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
	fcvt.d.s r4, r12
	add r3, r4, r0
	add r4, r5, r0
	jal r31, fio_xwr_d
.LBB144_10:
	stb r11+%lo(fio_in_guard), r0
.LBB144_11:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB144_12:
	jalr r0, r31, 0
.Lfunc_end144:
	.size	f77_wr_c, .Lfunc_end144-f77_wr_c
                                        # -- End function
	.globl	f77_wr_z                        # -- Begin function f77_wr_z
	.p2align	2
	.type	f77_wr_z,@function
f77_wr_z:                               # @f77_wr_z
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB145_12
.LBB145_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB145_6
.LBB145_2:
	lui r11, %hi(fio_in_guard)
	ldbu r1, r11+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB145_6
.LBB145_3:
	add r12, r3, r0
	addi r1, r0, 1
	stb r11+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB145_10
.LBB145_4:
	add r1, r12, r0
	ldw r4, r12+4
	ldw r3, r12+0
	ldw r12, r12+12
	ldw r13, r1+8
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB145_9
.LBB145_5:
	add r5, r13, r0
	add r6, r12, r0
	addi r7, r0, 1
	jal r31, fio_list_cplx
	jal r0, .LBB145_10
.LBB145_6:
	ldw r4, r3+4
	ldw r1, r3+0
	ldw r11, r3+12
	ldw r12, r3+8
	lui r3, %hi(fio_listed)
	ldw r3, r3+%lo(fio_listed)
	beq r3, r0, .LBB145_8
.LBB145_7:
	add r3, r1, r0
	add r5, r12, r0
	add r6, r11, r0
	addi r7, r0, 1
	jal r31, fio_list_cplx
	jal r0, .LBB145_11
.LBB145_8:
	add r3, r1, r0
	jal r31, fio_xwr_d
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_d
	jal r0, .LBB145_11
.LBB145_9:
	jal r31, fio_xwr_d
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_xwr_d
.LBB145_10:
	stb r11+%lo(fio_in_guard), r0
.LBB145_11:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB145_12:
	jalr r0, r31, 0
.Lfunc_end145:
	.size	f77_wr_z, .Lfunc_end145-f77_wr_z
                                        # -- End function
	.globl	f77_wr_a                        # -- Begin function f77_wr_a
	.p2align	2
	.type	f77_wr_a,@function
f77_wr_a:                               # @f77_wr_a
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB146_8
.LBB146_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB146_6
.LBB146_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB146_6
.LBB146_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB146_5
.LBB146_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwr_a
.LBB146_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB146_7
.LBB146_6:
	jal r31, fio_xwr_a
.LBB146_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB146_8:
	jalr r0, r31, 0
.Lfunc_end146:
	.size	f77_wr_a, .Lfunc_end146-f77_wr_a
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
	beq r1, r0, .LBB147_4
.LBB147_1:
	lui r1, %hi(fio_unit)
	ldw r1, r1+%lo(fio_unit)
	addi r3, r1, -100
	addi r4, r0, -99
	bltu r3, r4, .LBB147_24
.LBB147_2:
	lui r3, %hi(fio_ibuf)
	ldw r3, r3+%lo(fio_ibuf)
	add r13, r0, r0
	bne r3, r0, .LBB147_25
.LBB147_3:
	slli r1, r1, 2
	lui r3, %hi(fio_udelim)
	addi r3, r3, %lo(fio_udelim)
	add r1, r1, r3
	ldw r13, r1+0
	jal r0, .LBB147_25
.LBB147_4:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r14, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB147_8
.LBB147_5:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB147_7
.LBB147_6:
	ldw r4, r14+%lo(fio_rep)
	bgt r4, r0, .LBB147_8
.LBB147_7:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB147_8:
	beq r1, r0, .LBB147_37
.LBB147_9:
	addi r3, r0, 65
	beq r1, r3, .LBB147_11
.LBB147_10:
	addi r3, r0, 71
	bne r1, r3, .LBB147_38
.LBB147_11:
	lui r1, %hi(fio_w)
	ldw r13, r1+%lo(fio_w)
	addi r15, r0, 1
	blt r13, r15, .LBB147_13
.LBB147_12:
	blt r13, r12, .LBB147_18
.LBB147_13:
	ble r13, r12, .LBB147_17
.LBB147_14:
	sub r1, r13, r12
	blt r1, r15, .LBB147_17
.LBB147_15:
	addi r16, r1, 1
	addi r13, r0, 32
.LBB147_16:
	add r3, r13, r0
	jal r31, fio_putc
	addi r16, r16, -1
	bgt r16, r15, .LBB147_16
.LBB147_17:
	add r13, r12, r0
.LBB147_18:
	blt r13, r15, .LBB147_20
.LBB147_19:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r13, r13, -1
	addi r11, r11, 1
	bne r13, r0, .LBB147_19
.LBB147_20:
	ldw r1, r14+%lo(fio_rep)
	blt r1, r15, .LBB147_22
.LBB147_21:
	addi r1, r1, -1
	stw r14+%lo(fio_rep), r1
.LBB147_22:
	ldw r1, r14+%lo(fio_rep)
	bne r1, r0, .LBB147_37
.LBB147_23:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB147_37
.LBB147_24:
	add r13, r0, r0
.LBB147_25:
	lui r14, %hi(fio_first_item)
	lui r15, %hi(fio_prev_char)
	beq r13, r0, .LBB147_31
.LBB147_26:
	addi r3, r0, 32
	jal r31, fio_putc
	add r3, r13, r0
	jal r31, fio_putc
	addi r1, r0, 1
	bge r12, r1, .LBB147_29
.LBB147_27:
	add r3, r13, r0
	jal r31, fio_putc
	jal r0, .LBB147_36
.LBB147_28:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r12, r12, -1
	addi r11, r11, 1
	beq r12, r0, .LBB147_27
.LBB147_29:
	ldb r1, r11+0
	bne r13, r1, .LBB147_28
.LBB147_30:
	add r3, r13, r0
	jal r31, fio_putc
	jal r0, .LBB147_28
.LBB147_31:
	ldbu r1, r14+%lo(fio_first_item)
	bne r1, r0, .LBB147_33
.LBB147_32:
	ldbu r1, r15+%lo(fio_prev_char)
	andi r1, r1, 1
	bne r1, r0, .LBB147_34
.LBB147_33:
	addi r3, r0, 32
	jal r31, fio_putc
.LBB147_34:
	addi r1, r0, 1
	blt r12, r1, .LBB147_36
.LBB147_35:
	ldb r3, r11+0
	jal r31, fio_putc
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB147_35
.LBB147_36:
	addi r1, r0, 0
	seq r1, r13, r1
	stb r14+%lo(fio_first_item), r0
	stb r15+%lo(fio_prev_char), r1
.LBB147_37:
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB147_38:
	stb sp+4, r1
	addi r6, sp, 4
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB147_40
.LBB147_39:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB147_40:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.129)
	addi r7, r7, %lo(.L.str.129)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end147:
	.size	fio_xwr_a, .Lfunc_end147-fio_xwr_a
                                        # -- End function
	.globl	f77_wr_l                        # -- Begin function f77_wr_l
	.p2align	2
	.type	f77_wr_l,@function
f77_wr_l:                               # @f77_wr_l
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB148_8
.LBB148_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB148_6
.LBB148_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB148_6
.LBB148_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB148_5
.LBB148_4:
	add r3, r11, r0
	jal r31, fio_xwr_l
.LBB148_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB148_7
.LBB148_6:
	jal r31, fio_xwr_l
.LBB148_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB148_8:
	jalr r0, r31, 0
.Lfunc_end148:
	.size	f77_wr_l, .Lfunc_end148-f77_wr_l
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
	beq r1, r0, .LBB149_2
.LBB149_1:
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
	jal r0, .LBB149_26
.LBB149_2:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB149_5
.LBB149_3:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB149_15
.LBB149_4:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB149_15
.LBB149_5:
	addi r3, r0, 70
	bgt r1, r3, .LBB149_16
.LBB149_6:
	beq r1, r0, .LBB149_26
.LBB149_7:
	addi r3, r0, 65
	bne r1, r3, .LBB149_27
.LBB149_8:
	lui r1, %hi(fio_w)
	ldw r11, r1+%lo(fio_w)
	addi r1, r11, -1
	addi r3, r0, 3
	bltu r1, r3, .LBB149_13
.LBB149_9:
	addi r12, r0, 4
	addi r1, r0, 5
	blt r11, r1, .LBB149_12
.LBB149_10:
	addi r13, r11, -3
	addi r11, r0, 32
	addi r14, r0, 1
.LBB149_11:
	add r3, r11, r0
	jal r31, fio_putc
	addi r13, r13, -1
	bgt r13, r14, .LBB149_11
.LBB149_12:
	add r11, r12, r0
.LBB149_13:
	addi r12, sp, 4
.LBB149_14:
	ldb r3, r12+0
	jal r31, fio_putc
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB149_14
	jal r0, .LBB149_22
.LBB149_15:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r3, r0, 70
	ble r1, r3, .LBB149_6
.LBB149_16:
	addi r3, r0, 71
	beq r1, r3, .LBB149_18
.LBB149_17:
	addi r3, r0, 76
	bne r1, r3, .LBB149_27
.LBB149_18:
	lui r1, %hi(fio_w)
	ldw r1, r1+%lo(fio_w)
	addi r13, r0, 2
	blt r1, r13, .LBB149_21
.LBB149_19:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB149_20:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB149_20
.LBB149_21:
	addi r1, r0, 0
	seq r1, r11, r1
	sub r1, r0, r1
	andi r1, r1, 18
	xori r3, r1, 84
	jal r31, fio_putc
.LBB149_22:
	lui r1, %hi(fio_rep)
	ldw r3, r1+%lo(fio_rep)
	addi r4, r0, 1
	blt r3, r4, .LBB149_24
.LBB149_23:
	addi r3, r3, -1
	stw r1+%lo(fio_rep), r3
.LBB149_24:
	ldw r1, r1+%lo(fio_rep)
	bne r1, r0, .LBB149_26
.LBB149_25:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB149_26:
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB149_27:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB149_29
.LBB149_28:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB149_29:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.130)
	addi r7, r7, %lo(.L.str.130)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end149:
	.size	fio_xwr_l, .Lfunc_end149-fio_xwr_l
                                        # -- End function
	.globl	f77_wu                          # -- Begin function f77_wu
	.p2align	2
	.type	f77_wu,@function
f77_wu:                                 # @f77_wu
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB150_8
.LBB150_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB150_6
.LBB150_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB150_6
.LBB150_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB150_5
.LBB150_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xwu
.LBB150_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB150_7
.LBB150_6:
	jal r31, fio_xwu
.LBB150_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB150_8:
	jalr r0, r31, 0
.Lfunc_end150:
	.size	f77_wu, .Lfunc_end150-f77_wu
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
	blt r4, r1, .LBB151_9
.LBB151_1:
	add r11, r4, r0
	add r12, r3, r0
	lui r16, %hi(fio_ulen)
	ldw r1, r16+%lo(fio_ulen)
	add r14, r1, r4
	lui r17, %hi(fio_ureccap)
	ldw r13, r17+%lo(fio_ureccap)
	lui r18, %hi(fio_urec)
	ble r14, r13, .LBB151_8
.LBB151_2:
	lui r1, 262144
	addi r1, r1, -1
.LBB151_3:
	sgt r3, r13, r1
	slli r4, r13, 1
	xor r5, r14, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r13, r4, r3
	blt r13, r14, .LBB151_3
.LBB151_4:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB151_10
.LBB151_5:
	add r15, r1, r0
	ldw r4, r18+%lo(fio_urec)
	ldw r5, r17+%lo(fio_ureccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_urec)
	lui r1, %hi(fio_urec0)
	addi r1, r1, %lo(fio_urec0)
	beq r3, r1, .LBB151_7
.LBB151_6:
	jal r31, free
.LBB151_7:
	stw r18+%lo(fio_urec), r15
	stw r17+%lo(fio_ureccap), r13
.LBB151_8:
	ldw r1, r18+%lo(fio_urec)
	ldw r3, r16+%lo(fio_ulen)
	add r3, r1, r3
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r16+%lo(fio_ulen)
	add r1, r1, r11
	stw r16+%lo(fio_ulen), r1
.LBB151_9:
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
.LBB151_10:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r14, r0
	jal r31, fio_die
.Lfunc_end151:
	.size	fio_xwu, .Lfunc_end151-fio_xwu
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
	bne r1, r0, .LBB152_11
.LBB152_1:
	add r11, r4, r0
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB152_8
.LBB152_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB152_8
.LBB152_3:
	add r12, r3, r0
	addi r14, r0, 1
	stb r13+%lo(fio_in_guard), r14
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	blt r11, r14, .LBB152_7
.LBB152_4:
	bne r1, r0, .LBB152_7
.LBB152_5:
	lui r14, %hi(fio_upos)
	ldw r1, r14+%lo(fio_upos)
	add r3, r1, r11
	lui r4, %hi(fio_ulen)
	ldw r4, r4+%lo(fio_ulen)
	bgt r3, r4, .LBB152_12
.LBB152_6:
	lui r3, %hi(fio_urec)
	ldw r3, r3+%lo(fio_urec)
	add r4, r3, r1
	add r3, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r14+%lo(fio_upos)
	add r1, r1, r11
	stw r14+%lo(fio_upos), r1
.LBB152_7:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB152_11
.LBB152_8:
	addi r1, r0, 1
	blt r11, r1, .LBB152_11
.LBB152_9:
	lui r12, %hi(fio_upos)
	ldw r1, r12+%lo(fio_upos)
	add r4, r1, r11
	lui r5, %hi(fio_ulen)
	ldw r5, r5+%lo(fio_ulen)
	bgt r4, r5, .LBB152_12
.LBB152_10:
	lui r4, %hi(fio_urec)
	ldw r4, r4+%lo(fio_urec)
	add r4, r4, r1
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r12+%lo(fio_upos)
	add r1, r1, r11
	stw r12+%lo(fio_upos), r1
.LBB152_11:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB152_12:
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end152:
	.size	f77_ru, .Lfunc_end152-f77_ru
                                        # -- End function
	.globl	f77_rd_i                        # -- Begin function f77_rd_i
	.p2align	2
	.type	f77_rd_i,@function
f77_rd_i:                               # @f77_rd_i
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB153_8
.LBB153_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB153_6
.LBB153_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB153_6
.LBB153_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB153_5
.LBB153_4:
	add r3, r11, r0
	jal r31, fio_xrd_i
.LBB153_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB153_7
.LBB153_6:
	jal r31, fio_xrd_i
.LBB153_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB153_8:
	jalr r0, r31, 0
.Lfunc_end153:
	.size	f77_rd_i, .Lfunc_end153-f77_rd_i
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
	beq r1, r0, .LBB154_5
.LBB154_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB154_36
.LBB154_2:
	jal r31, fio_list_tok
	beq r1, r0, .LBB154_12
.LBB154_3:
	addi r3, r0, 1
	bne r1, r3, .LBB154_36
.LBB154_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB154_36
.LBB154_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB154_9
.LBB154_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB154_8
.LBB154_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB154_9
.LBB154_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB154_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB154_22
.LBB154_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI154_0)
	addi r4, r4, %lo(.LJTI154_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB154_11:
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
	jal r0, .LBB154_32
.LBB154_12:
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
	beq r3, r4, .LBB154_37
.LBB154_13:
	ldw r3, r13+%lo(errno)
	addi r4, r0, 34
	beq r3, r4, .LBB154_39
.LBB154_14:
	ldw r3, sp+12
	ldw r5, r12+%lo(fio_ltok)
	beq r3, r5, .LBB154_38
.LBB154_15:
	ldbu r3, r3+0
	bne r3, r0, .LBB154_38
.LBB154_16:
	stw r11+0, r1
	jal r0, .LBB154_36
.LBB154_17:
	lui r1, %hi(fio_w)
	ldw r4, r1+%lo(fio_w)
	addi r3, sp, 12
	jal r31, fio_field_in
	ldbu r1, sp+12
	beq r1, r0, .LBB154_31
.LBB154_18:
	lui r12, %hi(errno)
	stw r12+%lo(errno), r0
	addi r3, sp, 12
	addi r4, sp, 8
	addi r5, r0, 10
	jal r31, strtol
	ldw r3, r12+%lo(errno)
	addi r4, r0, 34
	beq r3, r4, .LBB154_40
.LBB154_19:
	ldw r3, sp+8
	addi r4, sp, 12
	beq r3, r4, .LBB154_21
.LBB154_20:
	ldbu r3, r3+0
	beq r3, r0, .LBB154_32
.LBB154_21:
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	jal r0, .LBB154_41
.LBB154_22:
	beq r1, r0, .LBB154_36
.LBB154_23:
	lui r3, %hi(.L.str.93)
	addi r3, r3, %lo(.L.str.93)
	add r4, r1, r0
	jal r31, fio_no_match
.LBB154_24:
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
	ble r3, r1, .LBB154_29
.LBB154_25:
	addi r1, r0, 1
	addi r4, r0, 84
	beq r3, r4, .LBB154_32
.LBB154_26:
	addi r4, r0, 116
	beq r3, r4, .LBB154_32
.LBB154_27:
	addi r1, r0, 102
	beq r3, r1, .LBB154_31
	jal r0, .LBB154_42
.LBB154_28:
	addi r4, r0, 4
	add r3, r11, r0
	ldw r13, sp+1036
	ldw r12, sp+1040
	ldw r11, sp+1044
	ldw lr, sp+0
	addi sp, sp, 1048
	jal r0, fio_xrd_s
.LBB154_29:
	beq r3, r0, .LBB154_31
.LBB154_30:
	addi r1, r0, 70
	bne r3, r1, .LBB154_42
.LBB154_31:
	add r1, r0, r0
.LBB154_32:
	stw r11+0, r1
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB154_34
.LBB154_33:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB154_34:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB154_36
.LBB154_35:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB154_36:
	ldw r13, sp+1036
	ldw r12, sp+1040
	ldw r11, sp+1044
	ldw lr, sp+0
	addi sp, sp, 1048
	jalr r0, r31, 0
.LBB154_37:
	ldw r5, r12+%lo(fio_ltok)
.LBB154_38:
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	addi r3, r0, 2
	jal r31, fio_die
.LBB154_39:
	ldw r5, r12+%lo(fio_ltok)
	lui r4, %hi(.L.str.132)
	addi r4, r4, %lo(.L.str.132)
	addi r3, r0, 2
	jal r31, fio_die
.LBB154_40:
	lui r4, %hi(.L.str.132)
	addi r4, r4, %lo(.L.str.132)
.LBB154_41:
	addi r3, r0, 2
	addi r5, sp, 12
	jal r31, fio_die
.LBB154_42:
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	jal r0, .LBB154_41
.Lfunc_end154:
	.size	fio_xrd_i, .Lfunc_end154-fio_xrd_i
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI154_0,@object
.LJTI154_0:
	.word	.LBB154_28
	.word	.LBB154_11
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_17
	.word	.LBB154_23
	.word	.LBB154_17
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_24
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_11
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_23
	.word	.LBB154_11
	.size	.LJTI154_0, 104
                                        # -- End function
	.text
	.globl	f77_rd_l                        # -- Begin function f77_rd_l
	.p2align	2
	.type	f77_rd_l,@function
f77_rd_l:                               # @f77_rd_l
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB155_8
.LBB155_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB155_6
.LBB155_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB155_6
.LBB155_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB155_5
.LBB155_4:
	add r3, r11, r0
	jal r31, fio_xrd_l
.LBB155_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB155_7
.LBB155_6:
	jal r31, fio_xrd_l
.LBB155_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB155_8:
	jalr r0, r31, 0
.Lfunc_end155:
	.size	f77_rd_l, .Lfunc_end155-f77_rd_l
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
	beq r1, r0, .LBB156_5
.LBB156_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB156_31
.LBB156_2:
	jal r31, fio_list_tok
	beq r1, r0, .LBB156_12
.LBB156_3:
	addi r3, r0, 1
	bne r1, r3, .LBB156_31
.LBB156_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB156_31
.LBB156_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB156_8
.LBB156_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB156_16
.LBB156_7:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB156_16
.LBB156_8:
	addi r13, r0, 70
	bgt r1, r13, .LBB156_17
.LBB156_9:
	beq r1, r0, .LBB156_31
.LBB156_10:
	addi r3, r0, 65
	bne r1, r3, .LBB156_33
.LBB156_11:
	addi r4, r0, 4
	add r3, r11, r0
	ldw r13, sp+1032
	ldw r12, sp+1036
	ldw r11, sp+1040
	ldw lr, sp+0
	addi sp, sp, 1044
	jal r0, fio_xrd_s
.LBB156_12:
	lui r1, %hi(fio_l_quoted)
	ldbu r3, r1+%lo(fio_l_quoted)
	lui r1, %hi(fio_ltok)
	ldw r5, r1+%lo(fio_ltok)
	addi r1, r0, 1
	beq r3, r1, .LBB156_32
.LBB156_13:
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
	bgtu r3, r4, .LBB156_32
.LBB156_14:
	slli r3, r3, 2
	lui r4, %hi(.LJTI156_0)
	addi r4, r4, %lo(.LJTI156_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB156_15:
	stw r11+0, r0
	jal r0, .LBB156_31
.LBB156_16:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r13, r0, 70
	ble r1, r13, .LBB156_9
.LBB156_17:
	addi r3, r0, 71
	beq r1, r3, .LBB156_19
.LBB156_18:
	addi r3, r0, 76
	bne r1, r3, .LBB156_33
.LBB156_19:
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
	ble r3, r4, .LBB156_23
.LBB156_20:
	addi r5, r0, 84
	add r4, r1, r0
	beq r3, r5, .LBB156_26
.LBB156_21:
	addi r5, r0, 116
	add r4, r1, r0
	beq r3, r5, .LBB156_26
.LBB156_22:
	addi r4, r0, 102
	beq r3, r4, .LBB156_25
	jal r0, .LBB156_36
.LBB156_23:
	beq r3, r0, .LBB156_25
.LBB156_24:
	bne r3, r13, .LBB156_36
.LBB156_25:
	add r4, r0, r0
.LBB156_26:
	stw r11+0, r4
	lui r3, %hi(fio_rep)
	ldw r4, r3+%lo(fio_rep)
	blt r4, r1, .LBB156_28
.LBB156_27:
	addi r1, r4, -1
	stw r3+%lo(fio_rep), r1
.LBB156_28:
	ldw r1, r3+%lo(fio_rep)
	bne r1, r0, .LBB156_31
.LBB156_29:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB156_31
.LBB156_30:
	stw r11+0, r1
.LBB156_31:
	ldw r13, sp+1032
	ldw r12, sp+1036
	ldw r11, sp+1040
	ldw lr, sp+0
	addi sp, sp, 1044
	jalr r0, r31, 0
.LBB156_32:
	lui r4, %hi(.L.str.138)
	addi r4, r4, %lo(.L.str.138)
	addi r3, r0, 2
	jal r31, fio_die
.LBB156_33:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB156_35
.LBB156_34:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB156_35:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.130)
	addi r7, r7, %lo(.L.str.130)
	addi r3, r0, 2
	jal r31, fio_die
.LBB156_36:
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	addi r3, r0, 2
	addi r5, sp, 8
	jal r31, fio_die
.Lfunc_end156:
	.size	fio_xrd_l, .Lfunc_end156-fio_xrd_l
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI156_0,@object
.LJTI156_0:
	.word	.LBB156_15
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_30
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_15
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_32
	.word	.LBB156_30
	.size	.LJTI156_0, 96
                                        # -- End function
	.text
	.globl	f77_rd_in                       # -- Begin function f77_rd_in
	.p2align	2
	.type	f77_rd_in,@function
f77_rd_in:                              # @f77_rd_in
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB157_8
.LBB157_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB157_6
.LBB157_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB157_6
.LBB157_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB157_5
.LBB157_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xrd_in
.LBB157_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB157_7
.LBB157_6:
	jal r31, fio_xrd_in
.LBB157_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB157_8:
	jalr r0, r31, 0
.Lfunc_end157:
	.size	f77_rd_in, .Lfunc_end157-f77_rd_in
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
	bne r1, r0, .LBB158_7
.LBB158_1:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	add r1, r0, r0
	bne r3, r0, .LBB158_4
.LBB158_2:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB158_6
.LBB158_3:
	lui r4, %hi(fio_rep)
	ldw r4, r4+%lo(fio_rep)
	ble r4, r0, .LBB158_6
.LBB158_4:
	addi r3, r0, 65
	bne r1, r3, .LBB158_7
.LBB158_5:
	add r3, r11, r0
	add r4, r12, r0
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fio_xrd_s
.LBB158_6:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
	addi r3, r0, 65
	beq r1, r3, .LBB158_5
.LBB158_7:
	addi r13, r0, 2
	bne r12, r13, .LBB158_9
.LBB158_8:
	ldh r1, r11+0
	jal r0, .LBB158_10
.LBB158_9:
	ldbu r1, r11+0
.LBB158_10:
	stw sp+4, r1
	addi r3, sp, 4
	addi r1, r0, 1
	bne r12, r1, .LBB158_13
.LBB158_11:
	jal r31, fio_xrd_l
	ldw r1, sp+4
	beq r12, r13, .LBB158_14
.LBB158_12:
	stb r11+0, r1
	jal r0, .LBB158_15
.LBB158_13:
	jal r31, fio_xrd_i
	ldw r1, sp+4
	bne r12, r13, .LBB158_12
.LBB158_14:
	sth r11+0, r1
.LBB158_15:
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end158:
	.size	fio_xrd_in, .Lfunc_end158-fio_xrd_in
                                        # -- End function
	.globl	f77_rd_d                        # -- Begin function f77_rd_d
	.p2align	2
	.type	f77_rd_d,@function
f77_rd_d:                               # @f77_rd_d
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB159_8
.LBB159_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB159_6
.LBB159_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB159_6
.LBB159_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB159_5
.LBB159_4:
	add r3, r11, r0
	jal r31, fio_xrd_d
.LBB159_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB159_7
.LBB159_6:
	jal r31, fio_xrd_d
.LBB159_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB159_8:
	jalr r0, r31, 0
.Lfunc_end159:
	.size	f77_rd_d, .Lfunc_end159-f77_rd_d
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
	beq r1, r0, .LBB160_5
.LBB160_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB160_22
.LBB160_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB160_22
.LBB160_3:
	addi r3, r0, 1
	bne r1, r3, .LBB160_12
.LBB160_4:
	stb r12+%lo(fio_ldone), r3
	jal r0, .LBB160_22
.LBB160_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB160_9
.LBB160_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB160_8
.LBB160_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB160_9
.LBB160_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB160_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB160_16
.LBB160_10:
	addi r4, r0, 1
	sll r4, r4, r3
	lui r5, 8196
	addi r5, r5, 2
	and r5, r4, r5
	beq r5, r0, .LBB160_13
.LBB160_11:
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
	jal r0, .LBB160_18
.LBB160_12:
	jal r31, fio_list_real
	stw r11+4, r2
	stw r11+0, r1
	jal r0, .LBB160_22
.LBB160_13:
	bne r3, r0, .LBB160_15
.LBB160_14:
	addi r4, r0, 8
	add r3, r11, r0
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jal r0, fio_xrd_s
.LBB160_15:
	andi r3, r4, 2304
	bne r3, r0, .LBB160_23
.LBB160_16:
	beq r1, r0, .LBB160_22
.LBB160_17:
	lui r1, %hi(fio_w)
	ldw r3, r1+%lo(fio_w)
	lui r1, %hi(fio_d)
	ldw r4, r1+%lo(fio_d)
	jal r31, fio_in_real
	stw r11+4, r2
	stw r11+0, r1
.LBB160_18:
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB160_20
.LBB160_19:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB160_20:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB160_22
.LBB160_21:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
.LBB160_22:
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB160_23:
	stb sp+12, r1
	addi r6, sp, 12
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB160_25
.LBB160_24:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB160_25:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.110)
	addi r7, r7, %lo(.L.str.110)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end160:
	.size	fio_xrd_d, .Lfunc_end160-fio_xrd_d
                                        # -- End function
	.globl	f77_rd_r                        # -- Begin function f77_rd_r
	.p2align	2
	.type	f77_rd_r,@function
f77_rd_r:                               # @f77_rd_r
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB161_8
.LBB161_1:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB161_6
.LBB161_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB161_6
.LBB161_3:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB161_5
.LBB161_4:
	add r3, r11, r0
	jal r31, fio_xrd_r
.LBB161_5:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB161_7
.LBB161_6:
	jal r31, fio_xrd_r
.LBB161_7:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB161_8:
	jalr r0, r31, 0
.Lfunc_end161:
	.size	f77_rd_r, .Lfunc_end161-f77_rd_r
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
	beq r1, r0, .LBB162_5
.LBB162_1:
	lui r12, %hi(fio_ldone)
	ldbu r1, r12+%lo(fio_ldone)
	bne r1, r0, .LBB162_20
.LBB162_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB162_20
.LBB162_3:
	bne r1, r14, .LBB162_15
.LBB162_4:
	stb r12+%lo(fio_ldone), r14
	jal r0, .LBB162_20
.LBB162_5:
	lui r1, %hi(fio_eor)
	ldbu r3, r1+%lo(fio_eor)
	lui r15, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB162_9
.LBB162_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB162_8
.LBB162_7:
	ldw r4, r15+%lo(fio_rep)
	bgt r4, r0, .LBB162_9
.LBB162_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB162_9:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB162_19
.LBB162_10:
	sll r4, r14, r3
	lui r5, 8196
	addi r5, r5, 2
	and r5, r4, r5
	beq r5, r0, .LBB162_16
.LBB162_11:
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
	blt r1, r14, .LBB162_13
.LBB162_12:
	addi r1, r1, -1
	stw r15+%lo(fio_rep), r1
.LBB162_13:
	ldw r1, r15+%lo(fio_rep)
	bne r1, r0, .LBB162_20
.LBB162_14:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB162_20
.LBB162_15:
	jal r31, fio_list_real
	add r4, r1, r0
	add r5, r2, r0
	fcvt.s.d r1, r4
	stw r11+0, r1
	jal r0, .LBB162_20
.LBB162_16:
	bne r3, r0, .LBB162_18
.LBB162_17:
	addi r4, r0, 4
	add r3, r11, r0
	jal r31, fio_xrd_s
	jal r0, .LBB162_20
.LBB162_18:
	andi r3, r4, 2304
	bne r3, r0, .LBB162_22
.LBB162_19:
	bne r1, r0, .LBB162_21
.LBB162_20:
	stb r13+%lo(fio_rd_single), r0
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB162_21:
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
	bge r1, r14, .LBB162_12
	jal r0, .LBB162_13
.LBB162_22:
	stb sp+8, r1
	addi r6, sp, 8
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB162_24
.LBB162_23:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB162_24:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.110)
	addi r7, r7, %lo(.L.str.110)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end162:
	.size	fio_xrd_r, .Lfunc_end162-fio_xrd_r
                                        # -- End function
	.globl	f77_rd_s                        # -- Begin function f77_rd_s
	.p2align	2
	.type	f77_rd_s,@function
f77_rd_s:                               # @f77_rd_s
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB163_8
.LBB163_1:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB163_6
.LBB163_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB163_6
.LBB163_3:
	add r12, r3, r0
	add r11, r4, r0
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB163_5
.LBB163_4:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_xrd_s
.LBB163_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB163_7
.LBB163_6:
	jal r31, fio_xrd_s
.LBB163_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB163_8:
	jalr r0, r31, 0
.Lfunc_end163:
	.size	f77_rd_s, .Lfunc_end163-f77_rd_s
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
	beq r1, r0, .LBB164_5
.LBB164_1:
	lui r13, %hi(fio_ldone)
	ldbu r1, r13+%lo(fio_ldone)
	bne r1, r0, .LBB164_37
.LBB164_2:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB164_37
.LBB164_3:
	addi r14, r0, 1
	bne r1, r14, .LBB164_32
.LBB164_4:
	stb r13+%lo(fio_ldone), r14
	jal r0, .LBB164_37
.LBB164_5:
	lui r14, %hi(fio_eor)
	ldbu r3, r14+%lo(fio_eor)
	lui r13, %hi(fio_rep)
	add r1, r0, r0
	bne r3, r0, .LBB164_9
.LBB164_6:
	lui r3, %hi(fio_desc)
	ldw r1, r3+%lo(fio_desc)
	beq r1, r0, .LBB164_8
.LBB164_7:
	ldw r4, r13+%lo(fio_rep)
	bgt r4, r0, .LBB164_9
.LBB164_8:
	stw r3+%lo(fio_desc), r0
	jal r31, fio_next_desc
.LBB164_9:
	beq r1, r0, .LBB164_37
.LBB164_10:
	addi r3, r0, 65
	beq r1, r3, .LBB164_12
.LBB164_11:
	addi r3, r0, 71
	bne r1, r3, .LBB164_38
.LBB164_12:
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
	bge r1, r12, .LBB164_19
.LBB164_13:
	blt r12, r5, .LBB164_24
.LBB164_14:
	ldw r5, r3+%lo(fio_rpos)
	lui r6, %hi(fio_rlen)
	ldw r6, r6+%lo(fio_rlen)
	lui r7, %hi(fio_rec)
	ldw r7, r7+%lo(fio_rec)
	add r7, r7, r5
	addi r8, r0, 32
	add r9, r0, r0
	jal r0, .LBB164_16
.LBB164_15:
	add lr, r11, r9
	stb lr+0, r10
	addi r9, r9, 1
	beq r12, r9, .LBB164_24
.LBB164_16:
	add r10, r8, r0
	bge r9, r1, .LBB164_15
.LBB164_17:
	add lr, r5, r9
	add r10, r8, r0
	bge lr, r6, .LBB164_15
.LBB164_18:
	add r10, r7, r9
	ldbu r10, r10+0
	jal r0, .LBB164_15
.LBB164_19:
	blt r12, r5, .LBB164_24
.LBB164_20:
	ldw r6, r3+%lo(fio_rpos)
	lui r5, %hi(fio_rlen)
	ldw r5, r5+%lo(fio_rlen)
	lui r7, %hi(fio_rec)
	ldw r7, r7+%lo(fio_rec)
	sub r9, r0, r12
	add r6, r1, r6
	add r7, r7, r6
	addi r8, r0, 32
	jal r0, .LBB164_22
.LBB164_21:
	stb r11+0, r10
	addi r10, r9, 1
	sltu lr, r10, r9
	addi r11, r11, 1
	add r9, r10, r0
	bne lr, r0, .LBB164_24
.LBB164_22:
	add lr, r6, r9
	add r10, r8, r0
	bge lr, r5, .LBB164_21
.LBB164_23:
	add r10, r7, r9
	ldbu r10, r10+0
	jal r0, .LBB164_21
.LBB164_24:
	lui r5, %hi(fio_noadv)
	ldw r5, r5+%lo(fio_noadv)
	beq r5, r0, .LBB164_28
.LBB164_25:
	lui r5, %hi(fio_reading)
	ldbu r5, r5+%lo(fio_reading)
	andi r5, r5, 1
	beq r5, r0, .LBB164_28
.LBB164_26:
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
	ble r1, r4, .LBB164_28
.LBB164_27:
	addi r4, r0, 1
	stb r14+%lo(fio_eor), r4
.LBB164_28:
	ldw r4, r3+%lo(fio_rpos)
	add r1, r4, r1
	stw r3+%lo(fio_rpos), r1
	ldw r1, r13+%lo(fio_rep)
	addi r3, r0, 1
	blt r1, r3, .LBB164_30
.LBB164_29:
	addi r1, r1, -1
	stw r13+%lo(fio_rep), r1
.LBB164_30:
	ldw r1, r13+%lo(fio_rep)
	bne r1, r0, .LBB164_37
.LBB164_31:
	lui r1, %hi(fio_desc)
	stw r1+%lo(fio_desc), r0
	jal r0, .LBB164_37
.LBB164_32:
	lui r13, %hi(fio_ltok)
	ldw r3, r13+%lo(fio_ltok)
	jal r31, strlen
	blt r12, r14, .LBB164_37
.LBB164_33:
	ldw r3, r13+%lo(fio_ltok)
	addi r4, r0, 32
	add r5, r0, r0
	jal r0, .LBB164_35
.LBB164_34:
	add r7, r11, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r12, r5, .LBB164_37
.LBB164_35:
	add r6, r4, r0
	bge r5, r1, .LBB164_34
.LBB164_36:
	add r6, r3, r5
	ldbu r6, r6+0
	jal r0, .LBB164_34
.LBB164_37:
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB164_38:
	stb sp+4, r1
	addi r6, sp, 4
	addi r3, r6, 1
	stb r3+0, r0
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	addi r4, r0, 256
	blt r1, r4, .LBB164_40
.LBB164_39:
	addi r4, r0, 339
	seq r1, r1, r4
	slli r1, r1, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r1, r1, r4
	ldw r6, r1+0
.LBB164_40:
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r1
	andi r3, r3, 1
	sub r3, r0, r3
	and r3, r4, r3
	xor r5, r1, r3
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	lui r7, %hi(.L.str.129)
	addi r7, r7, %lo(.L.str.129)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end164:
	.size	fio_xrd_s, .Lfunc_end164-fio_xrd_s
                                        # -- End function
	.globl	f77_rd_c                        # -- Begin function f77_rd_c
	.p2align	2
	.type	f77_rd_c,@function
f77_rd_c:                               # @f77_rd_c
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB165_20
.LBB165_1:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB165_9
.LBB165_2:
	lui r12, %hi(fio_in_guard)
	addi r12, r12, %lo(fio_in_guard)
	ldbu r1, r12+0
	andi r1, r1, 1
	bne r1, r0, .LBB165_9
.LBB165_3:
	add r11, r3, r0
	addi r14, r0, 1
	stb r12+0, r14
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB165_19
.LBB165_4:
	lui r13, %hi(fio_rd_single)
	stb r13+%lo(fio_rd_single), r14
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB165_15
.LBB165_5:
	lui r15, %hi(fio_ldone)
	ldbu r1, r15+%lo(fio_ldone)
	bne r1, r0, .LBB165_18
.LBB165_6:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB165_18
.LBB165_7:
	bne r1, r14, .LBB165_17
.LBB165_8:
	stb r15+%lo(fio_ldone), r14
	jal r0, .LBB165_18
.LBB165_9:
	lui r12, %hi(fio_rd_single)
	addi r12, r12, %lo(fio_rd_single)
	addi r11, r0, 1
	stb r12+0, r11
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB165_14
.LBB165_10:
	lui r13, %hi(fio_ldone)
	ldbu r1, r13+%lo(fio_ldone)
	bne r1, r0, .LBB165_19
.LBB165_11:
	add r14, r3, r0
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB165_19
.LBB165_12:
	bne r1, r11, .LBB165_16
.LBB165_13:
	stb r13+%lo(fio_ldone), r11
	jal r0, .LBB165_19
.LBB165_14:
	add r11, r3, r0
	jal r31, fio_xrd_r
	addi r3, r11, 4
	jal r31, fio_xrd_r
	jal r0, .LBB165_19
.LBB165_15:
	add r3, r11, r0
	jal r31, fio_xrd_r
	addi r3, r11, 4
	jal r31, fio_xrd_r
	jal r0, .LBB165_18
.LBB165_16:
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
	jal r0, .LBB165_19
.LBB165_17:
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
.LBB165_18:
	stb r13+%lo(fio_rd_single), r0
.LBB165_19:
	stb r12+0, r0
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
.LBB165_20:
	jalr r0, r31, 0
.Lfunc_end165:
	.size	f77_rd_c, .Lfunc_end165-f77_rd_c
                                        # -- End function
	.globl	f77_rd_z                        # -- Begin function f77_rd_z
	.p2align	2
	.type	f77_rd_z,@function
f77_rd_z:                               # @f77_rd_z
# %bb.0:
	lui r1, %hi(fio_stat)
	ldw r1, r1+%lo(fio_stat)
	bne r1, r0, .LBB166_19
.LBB166_1:
	addi sp, sp, -36
	stw sp+0, lr
	stw sp+32, r11
	stw sp+28, r12
	stw sp+24, r13
	stw sp+20, r14
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	beq r1, r0, .LBB166_5
.LBB166_2:
	lui r12, %hi(fio_in_guard)
	ldbu r1, r12+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB166_5
.LBB166_3:
	add r11, r3, r0
	addi r13, r0, 1
	stb r12+%lo(fio_in_guard), r13
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	beq r1, r0, .LBB166_11
.LBB166_4:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB166_18
.LBB166_5:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB166_10
.LBB166_6:
	lui r11, %hi(fio_ldone)
	ldbu r1, r11+%lo(fio_ldone)
	bne r1, r0, .LBB166_18
.LBB166_7:
	add r12, r3, r0
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB166_18
.LBB166_8:
	add r3, r1, r0
	addi r1, r0, 1
	bne r3, r1, .LBB166_17
.LBB166_9:
	stb r11+%lo(fio_ldone), r1
	jal r0, .LBB166_18
.LBB166_10:
	add r11, r3, r0
	jal r31, fio_xrd_d
	addi r3, r11, 8
	jal r31, fio_xrd_d
	jal r0, .LBB166_18
.LBB166_11:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	beq r1, r0, .LBB166_16
.LBB166_12:
	lui r14, %hi(fio_ldone)
	ldbu r1, r14+%lo(fio_ldone)
	bne r1, r0, .LBB166_4
.LBB166_13:
	jal r31, fio_list_tok
	addi r3, r0, 2
	beq r1, r3, .LBB166_4
.LBB166_14:
	bne r1, r13, .LBB166_20
.LBB166_15:
	stb r14+%lo(fio_ldone), r13
	jal r0, .LBB166_4
.LBB166_16:
	add r3, r11, r0
	jal r31, fio_xrd_d
	addi r3, r11, 8
	jal r31, fio_xrd_d
	jal r0, .LBB166_4
.LBB166_17:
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
.LBB166_18:
	ldw r14, sp+20
	ldw r13, sp+24
	ldw r12, sp+28
	ldw r11, sp+32
	ldw lr, sp+0
	addi sp, sp, 36
.LBB166_19:
	jalr r0, r31, 0
.LBB166_20:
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
	jal r0, .LBB166_4
.Lfunc_end166:
	.size	f77_rd_z, .Lfunc_end166-f77_rd_z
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
	bne r1, r0, .LBB167_15
.LBB167_1:
	ldw r1, r16+%lo(fio_flags)
	beq r1, r0, .LBB167_10
.LBB167_2:
	lui r17, %hi(fio_in_guard)
	ldbu r1, r17+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB167_10
.LBB167_3:
	addi r18, r0, 1
	stb r17+%lo(fio_in_guard), r18
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB167_9
.LBB167_4:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	bne r1, r0, .LBB167_8
.LBB167_5:
	lui r1, %hi(fio_desc)
	ldw r4, r1+%lo(fio_desc)
	lui r3, %hi(fio_rep)
	beq r4, r0, .LBB167_7
.LBB167_6:
	ldw r4, r3+%lo(fio_rep)
	bgt r4, r0, .LBB167_8
.LBB167_7:
	stb r13+%lo(fio_draining), r18
	add r18, r0, r0
	stw r1+%lo(fio_desc), r0
	stw r3+%lo(fio_rep), r0
	jal r31, fio_next_desc
	stb r13+%lo(fio_draining), r18
.LBB167_8:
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
.LBB167_9:
	stb r17+%lo(fio_in_guard), r0
	jal r0, .LBB167_15
.LBB167_10:
	lui r1, %hi(fio_listed)
	ldw r1, r1+%lo(fio_listed)
	bne r1, r0, .LBB167_14
.LBB167_11:
	lui r1, %hi(fio_desc)
	ldw r4, r1+%lo(fio_desc)
	lui r3, %hi(fio_rep)
	beq r4, r0, .LBB167_13
.LBB167_12:
	ldw r4, r3+%lo(fio_rep)
	bgt r4, r0, .LBB167_14
.LBB167_13:
	addi r4, r0, 1
	stb r13+%lo(fio_draining), r4
	add r17, r0, r0
	stw r1+%lo(fio_desc), r0
	stw r3+%lo(fio_rep), r0
	jal r31, fio_next_desc
	stb r13+%lo(fio_draining), r17
.LBB167_14:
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
.LBB167_15:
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
	beq r1, r0, .LBB167_17
.LBB167_16:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB167_17:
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
.Lfunc_end167:
	.size	f77_wr_end, .Lfunc_end167-f77_wr_end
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
	bne r1, r0, .LBB168_7
.LBB168_1:
	ldw r1, r12+%lo(fio_flags)
	beq r1, r0, .LBB168_6
.LBB168_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB168_6
.LBB168_3:
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB168_5
.LBB168_4:
	jal r31, fio_xwu_end
.LBB168_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB168_7
.LBB168_6:
	jal r31, fio_xwu_end
.LBB168_7:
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
	beq r1, r0, .LBB168_9
.LBB168_8:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB168_9:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end168:
	.size	f77_wu_end, .Lfunc_end168-f77_wu_end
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
	addi r17, r0, 98
	bgtu r3, r17, .LBB169_5
.LBB169_1:
	slli r1, r1, 2
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB169_5
.LBB169_2:
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r1, r1, r3
	ldw r12, r1+0
	lui r13, %hi(fio_ulen)
	ldw r1, r13+%lo(fio_ulen)
	bgt r1, r12, .LBB169_8
.LBB169_3:
	lui r1, %hi(fio_urec)
	ldw r3, r1+%lo(fio_urec)
	ldw r5, r13+%lo(fio_ulen)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	ldw r1, r13+%lo(fio_ulen)
	bge r1, r12, .LBB169_7
.LBB169_4:
	add r3, r0, r0
	add r4, r11, r0
	jal r31, fputc
	ldw r1, r13+%lo(fio_ulen)
	addi r1, r1, 1
	stw r13+%lo(fio_ulen), r1
	blt r1, r12, .LBB169_4
	jal r0, .LBB169_7
.LBB169_5:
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
	bgtu r1, r17, .LBB169_7
.LBB169_6:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r16+%lo(fio_unit)
	slli r3, r3, 2
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	add r3, r3, r4
	stw r3+0, r1
.LBB169_7:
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
.LBB169_8:
	lui r4, %hi(.L.str.143)
	addi r4, r4, %lo(.L.str.143)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end169:
	.size	fio_xwu_end, .Lfunc_end169-fio_xwu_end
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
	bne r1, r0, .LBB170_7
.LBB170_1:
	ldw r1, r12+%lo(fio_flags)
	beq r1, r0, .LBB170_6
.LBB170_2:
	lui r13, %hi(fio_in_guard)
	ldbu r1, r13+%lo(fio_in_guard)
	andi r1, r1, 1
	bne r1, r0, .LBB170_6
.LBB170_3:
	addi r1, r0, 1
	stb r13+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB170_5
.LBB170_4:
	jal r31, fio_xrd_end
.LBB170_5:
	stb r13+%lo(fio_in_guard), r0
	jal r0, .LBB170_7
.LBB170_6:
	jal r31, fio_xrd_end
.LBB170_7:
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
	beq r1, r0, .LBB170_9
.LBB170_8:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB170_9:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end170:
	.size	f77_rd_end, .Lfunc_end170-f77_rd_end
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
	beq r1, r0, .LBB171_7
.LBB171_1:
	lui r11, %hi(fio_eor)
	ldbu r1, r11+%lo(fio_eor)
	bne r1, r0, .LBB171_3
.LBB171_2:
	lui r1, %hi(fio_unit)
	ldw r1, r1+%lo(fio_unit)
	addi r3, r1, -1
	addi r4, r0, 99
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
.LBB171_3:
	lui r1, %hi(fio_sizep)
	ldw r1, r1+%lo(fio_sizep)
	beq r1, r0, .LBB171_5
.LBB171_4:
	lui r3, %hi(fio_size)
	ldw r3, r3+%lo(fio_size)
	stw r1+0, r3
.LBB171_5:
	ldbu r1, r11+%lo(fio_eor)
	addi r3, r0, 1
	bne r1, r3, .LBB171_7
.LBB171_6:
	lui r1, %hi(fio_flags)
	ldbu r3, r1+%lo(fio_flags)
	andi r3, r3, 12
	beq r3, r0, .LBB171_8
.LBB171_7:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB171_8:
	stw r1+%lo(fio_flags), r0
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end171:
	.size	fio_xrd_end, .Lfunc_end171-fio_xrd_end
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
	beq r1, r0, .LBB172_2
.LBB172_1:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB172_2:
	jalr r0, r31, 0
.Lfunc_end172:
	.size	f77_ru_end, .Lfunc_end172-f77_ru_end
                                        # -- End function
	.globl	f77_iolen_begin                 # -- Begin function f77_iolen_begin
	.p2align	2
	.type	f77_iolen_begin,@function
f77_iolen_begin:                        # @f77_iolen_begin
# %bb.0:
	lui r3, %hi(fio_busy)
	ldbu r4, r3+%lo(fio_busy)
	addi r1, r0, 1
	beq r4, r1, .LBB173_6
.LBB173_1:
	stb r3+%lo(fio_busy), r1
	lui r3, %hi(fio_uend_init)
	ldbu r4, r3+%lo(fio_uend_init)
	bne r4, r0, .LBB173_5
.LBB173_2:
	addi r4, r0, -400
	lui r5, %hi(fio_uend+400)
	addi r5, r5, %lo(fio_uend+400)
	addi r6, r0, -1
.LBB173_3:
	add r7, r4, r5
	stw r7+0, r6
	addi r4, r4, 4
	bne r4, r0, .LBB173_3
.LBB173_4:
	stb r3+%lo(fio_uend_init), r1
.LBB173_5:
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
.LBB173_6:
	addi sp, sp, -4
	stw sp+0, lr
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end173:
	.size	f77_iolen_begin, .Lfunc_end173-f77_iolen_begin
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
	beq r4, r0, .LBB174_2
.LBB174_1:
	lui r3, %hi(fio_col)
	stw r3+%lo(fio_col), r0
	lui r3, %hi(fio_len)
	stw r3+%lo(fio_len), r0
.LBB174_2:
	jalr r0, r31, 0
.Lfunc_end174:
	.size	f77_iolen_end, .Lfunc_end174-f77_iolen_end
                                        # -- End function
	.globl	f77_nml_begin                   # -- Begin function f77_nml_begin
	.p2align	2
	.type	f77_nml_begin,@function
f77_nml_begin:                          # @f77_nml_begin
# %bb.0:
	addi sp, sp, -152
	stw sp+0, lr
	stw sp+4, fp
	stw sp+148, r11
	stw sp+144, r12
	stw sp+140, r13
	stw sp+136, r14
	stw sp+132, r15
	stw sp+128, r16
	stw sp+124, r17
	stw sp+120, r18
	stw sp+116, r19
	stw sp+112, r20
	stw sp+108, r21
	stw sp+104, r22
	stw sp+100, r23
	stw sp+96, r24
	stw sp+92, r25
	stw sp+88, r26
	stw sp+84, r27
	stw sp+80, r28
	add r11, r6, r0
	lui r25, %hi(nml_unit)
	stw r25+%lo(nml_unit), r3
	lui r1, %hi(nml_reading)
	stw r1+%lo(nml_reading), r6
	lui r26, %hi(nml_flags)
	stw r26+%lo(nml_flags), r7
	lui r27, %hi(fio_flags_next)
	stw r27+%lo(fio_flags_next), r0
	lui r1, %hi(nml_status)
	stw sp+16, r1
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
	addi r24, r0, 1
	lui r14, %hi(nml_grp)
	addi r14, r14, %lo(nml_grp)
	blt r5, r24, .LBB175_3
.LBB175_1:
	add r13, r4, r0
	add r15, r0, r0
.LBB175_2:
	add r1, r13, r15
	ldbu r3, r1+0
	jal r31, toupper
	add r3, r15, r14
	stb r3+0, r1
	addi r15, r15, 1
	bne r12, r15, .LBB175_2
.LBB175_3:
	add r1, r12, r14
	stb r1+0, r0
	beq r11, r0, .LBB175_63
.LBB175_4:
	lui r1, %hi(nml_nasg)
	stw sp+12, r1
	stw r1+%lo(nml_nasg), r0
	lui r1, %hi(nml_nval)
	stw sp+20, r1
	stw r1+%lo(nml_nval), r0
	lui r11, %hi(nml_grp)
	addi r11, r11, %lo(nml_grp)
	add r3, r11, r0
	jal r31, strlen
	add r12, r1, r0
	lui r21, %hi(nml_tlen)
	stw r21+%lo(nml_tlen), r0
	lui r3, %hi(.L.str.68)
	addi r3, r3, %lo(.L.str.68)
	add r4, r0, r0
	jal r31, nml_text_add
	ldw r1, r26+%lo(nml_flags)
	stw r27+%lo(fio_flags_next), r1
	ldw r3, r25+%lo(nml_unit)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r5, r0, 3
	stw sp+24, r5
	jal r31, f77_rd_begin
	lui fp, %hi(fio_rlen)
	ldw r15, fp+%lo(fio_rlen)
	add r3, r0, r0
	jal r31, free
	addi r3, r15, 5
	jal r31, malloc
	beq r1, r0, .LBB175_216
.LBB175_5:
	add r14, r1, r0
	addi r1, r12, 1
	stw sp+8, r1
	addi r22, r0, 32
	addi r23, r0, 2
	addi r1, r0, 0
	stw sp+32, r1
	addi r1, r0, 38
	stw sp+28, r1
	add r13, r0, r0
	add r28, r0, r0
                                        # implicit-def: $r18
	jal r0, .LBB175_7
.LBB175_6:
	ldw r1, r26+%lo(nml_flags)
	stw r27+%lo(fio_flags_next), r1
	ldw r3, r25+%lo(nml_unit)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r5, r0, 3
	jal r31, f77_rd_begin
	ldw r15, fp+%lo(fio_rlen)
	add r3, r14, r0
	jal r31, free
	addi r3, r15, 5
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB175_216
.LBB175_7:
	addi r19, r15, 1
	add r3, r14, r0
	add r4, r19, r0
	jal r31, f77_rd_s
	jal r31, f77_rd_end
	beq r1, r0, .LBB175_9
.LBB175_8:
	add r16, r1, r0
	add r3, r14, r0
	jal r31, free
	addi r1, r0, 1
	add r18, r16, r0
	jal r0, .LBB175_54
.LBB175_9:
	blt r15, r24, .LBB175_14
.LBB175_10:
	add r1, r14, r15
	ldbu r1, r1+0
	bne r1, r22, .LBB175_13
.LBB175_11:
	addi r1, r15, -1
	addi r3, r15, 1
	add r15, r1, r0
	bgt r3, r23, .LBB175_10
.LBB175_12:
	add r19, r24, r0
	jal r0, .LBB175_14
.LBB175_13:
	addi r19, r15, 1
.LBB175_14:
	ldw r1, sp+32
	seq r15, r13, r1
	beq r28, r0, .LBB175_16
.LBB175_15:
	add r28, r24, r0
	jal r0, .LBB175_34
.LBB175_16:
	ldbu r1, r14+0
	ori  r1, r1, 2
	ldw r3, sp+28
	bne r1, r3, .LBB175_18
.LBB175_17:
	add r13, r24, r0
	add r15, r0, r0
.LBB175_18:
	bge r15, r19, .LBB175_31
.LBB175_19:
	add r16, r14, r15
	ldbu r1, r16+0
	bne r1, r22, .LBB175_22
.LBB175_20:
	addi r15, r15, 1
	bne r19, r15, .LBB175_19
.LBB175_21:
	add r28, r0, r0
	add r15, r19, r0
	jal r0, .LBB175_32
.LBB175_22:
	addi r3, r0, 36
	beq r1, r3, .LBB175_24
.LBB175_23:
	ldw r3, sp+28
	bne r1, r3, .LBB175_31
.LBB175_24:
	addi r28, r0, 1
	blt r12, r28, .LBB175_29
.LBB175_25:
	add r17, r0, r0
.LBB175_26:
	add r1, r15, r17
	addi r1, r1, 1
	bge r1, r19, .LBB175_31
.LBB175_27:
	add r1, r16, r17
	ldbu r3, r1+1
	jal r31, toupper
	add r3, r17, r11
	ldb r3, r3+0
	bne r1, r3, .LBB175_31
.LBB175_28:
	addi r17, r17, 1
	bne r12, r17, .LBB175_26
.LBB175_29:
	ldw r1, sp+8
	add r17, r1, r15
	bge r17, r19, .LBB175_60
.LBB175_30:
	add r1, r14, r1
	add r1, r1, r15
	ldbu r16, r1+0
	add r3, r16, r0
	jal r31, isalnum
	beq r1, r0, .LBB175_56
.LBB175_31:
	add r28, r0, r0
.LBB175_32:
	add r3, r0, r0
	ldw r1, sp+24
.LBB175_33:
	beq r3, r0, .LBB175_54
.LBB175_34:
	add r16, r14, r15
	bge r15, r19, .LBB175_53
.LBB175_35:
	add r17, r0, r0
	add r1, r0, r0
	jal r0, .LBB175_37
.LBB175_36:
	addi r17, r17, 1
	add r4, r15, r17
	add r1, r3, r0
	bge r4, r19, .LBB175_53
.LBB175_37:
	add r20, r16, r17
	ldb r3, r20+0
	beq r1, r0, .LBB175_39
.LBB175_38:
	seq r3, r1, r3
	sub r3, r0, r3
	and r3, r1, r3
	xor r3, r1, r3
	addi r1, r0, 13
	jal r0, .LBB175_50
.LBB175_39:
	andi r1, r3, 255
	addi r4, r1, -33
	addi r1, r0, 14
	bgtu r4, r1, .LBB175_42
.LBB175_40:
	addi r1, r0, 13
	slli r4, r4, 2
	lui r5, %hi(.LJTI175_0)
	addi r5, r5, %lo(.LJTI175_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB175_41:
	add r19, r15, r17
	addi r1, r0, 11
	jal r0, .LBB175_49
.LBB175_42:
	addi r1, r0, -3
	and r1, r3, r1
	addi r3, r0, 36
	bne r1, r3, .LBB175_48
.LBB175_43:
	add r1, r15, r17
	addi r1, r1, 3
	bge r1, r19, .LBB175_48
.LBB175_44:
	ldbu r3, r20+1
	jal r31, toupper
	addi r3, r0, 69
	bne r1, r3, .LBB175_48
.LBB175_45:
	ldbu r3, r20+2
	jal r31, toupper
	addi r3, r0, 78
	bne r1, r3, .LBB175_48
.LBB175_46:
	ldbu r3, r20+3
	jal r31, toupper
	addi r3, r0, 68
	bne r1, r3, .LBB175_48
.LBB175_47:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, nml_text_add
	add r3, r14, r0
	jal r31, free
	addi r1, r0, 1
	add r18, r0, r0
	jal r0, .LBB175_49
.LBB175_48:
	add r1, r0, r0
.LBB175_49:
	add r3, r0, r0
.LBB175_50:
	beq r1, r0, .LBB175_36
.LBB175_51:
	addi r4, r0, 13
	beq r1, r4, .LBB175_36
.LBB175_52:
	addi r3, r0, 11
	bne r1, r3, .LBB175_54
.LBB175_53:
	sub r4, r19, r15
	add r3, r16, r0
	jal r31, nml_text_add
	lui r3, %hi(.L.str.147)
	addi r3, r3, %lo(.L.str.147)
	addi r4, r0, 1
	jal r31, nml_text_add
	add r1, r0, r0
.LBB175_54:
	addi r3, r0, 3
	beq r1, r3, .LBB175_6
.LBB175_55:
	beq r1, r0, .LBB175_6
	jal r0, .LBB175_61
.LBB175_56:
	addi r1, r16, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB175_31
.LBB175_57:
	addi r1, r0, 64
	beq r16, r1, .LBB175_31
.LBB175_58:
	addi r4, r0, 95
	add r28, r0, r0
	add r3, r0, r0
	ldw r1, sp+24
	beq r16, r4, .LBB175_33
.LBB175_59:
	addi r28, r0, 1
.LBB175_60:
	add r15, r17, r0
	add r3, r28, r0
	add r1, r0, r0
	jal r0, .LBB175_33
.LBB175_61:
	beq r18, r0, .LBB175_67
.LBB175_62:
	ldw r1, sp+16
	stw r1+%lo(nml_status), r18
	jal r0, .LBB175_66
.LBB175_63:
	lui r1, 2
	addi r1, r1, 1568
	sth sp+36, r1
	addi r1, sp, 36
	addi r3, r1, 2
	lui r4, %hi(nml_grp)
	addi r4, r4, %lo(nml_grp)
	add r5, r12, r0
	jal r31, memcpy
	ldw r13, sp+16
	ldw r1, r13+%lo(nml_status)
	bne r1, r0, .LBB175_65
.LBB175_64:
	addi r11, r12, 2
	ldw r1, r26+%lo(nml_flags)
	stw r27+%lo(fio_flags_next), r1
	ldw r3, r25+%lo(nml_unit)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	addi r3, sp, 36
	add r4, r11, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r13+%lo(nml_status), r1
.LBB175_65:
	lui r1, %hi(nml_width)
	addi r3, r0, 1
	stb r1+%lo(nml_width), r3
	lui r1, %hi(nml_line)
	addi r4, r0, 32
	stb r1+%lo(nml_line), r4
	lui r1, %hi(nml_len)
	stw r1+%lo(nml_len), r3
	lui r1, %hi(nml_npend)
	addi r3, r0, -1
	stw r1+%lo(nml_npend), r3
.LBB175_66:
	ldw r28, sp+80
	ldw r27, sp+84
	ldw r26, sp+88
	ldw r25, sp+92
	ldw r24, sp+96
	ldw r23, sp+100
	ldw r22, sp+104
	ldw r21, sp+108
	ldw r20, sp+112
	ldw r19, sp+116
	ldw r18, sp+120
	ldw r17, sp+124
	ldw r16, sp+128
	ldw r15, sp+132
	ldw r14, sp+136
	ldw r13, sp+140
	ldw r12, sp+144
	ldw r11, sp+148
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 152
	jalr r0, r31, 0
.LBB175_67:
	ldw r1, sp+12
	stw r1+%lo(nml_nasg), r0
	ldw r1, sp+20
	stw r1+%lo(nml_nval), r0
	ldw r1, r21+%lo(nml_tlen)
	addi r15, r0, 1
	ldw r24, sp+16
	blt r1, r15, .LBB175_66
.LBB175_68:
	ldw r1, r24+%lo(nml_status)
	bne r1, r0, .LBB175_66
.LBB175_69:
	lui r16, %hi(nml_text)
	addi r17, r0, 44
	lui r25, %hi(nml_cval)
	lui r26, %hi(nml_val)
	addi r27, r0, 12
	lui r1, %hi(nml_err)
	addi r1, r1, %lo(nml_err)
	stw sp+24, r1
	lui r1, %hi(.L.str.150)
	addi r1, r1, %lo(.L.str.150)
	stw sp+8, r1
	addi r13, r0, 95
	lui r1, %hi(nml_err+95)
	stw sp+28, r1
	add r12, r15, r0
	add fp, r0, r0
	add r28, r0, r0
.LBB175_70:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r28
	ldbu r3, r1+0
	beq r3, r17, .LBB175_73
.LBB175_71:
	bne r3, r22, .LBB175_80
.LBB175_72:
	addi r11, r28, 1
	jal r0, .LBB175_203
.LBB175_73:
	beq r12, r0, .LBB175_79
.LBB175_74:
	beq fp, r0, .LBB175_79
.LBB175_75:
	ldw r1, sp+20
	ldw r3, r1+%lo(nml_nval)
	ldw r1, r25+%lo(nml_cval)
	blt r3, r1, .LBB175_78
.LBB175_76:
	ldw r3, sp+32
	seq r3, r1, r3
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 64
	and r3, r4, r3
	xor r1, r1, r3
	stw r25+%lo(nml_cval), r1
	ldw r3, r26+%lo(nml_val)
	mul r4, r1, r27
	jal r31, realloc
	beq r1, r0, .LBB175_216
.LBB175_77:
	stw r26+%lo(nml_val), r1
.LBB175_78:
	ldw r1, r26+%lo(nml_val)
	ldw r5, sp+20
	ldw r3, r5+%lo(nml_nval)
	mul r4, r3, r27
	add r1, r1, r4
	stw r1+0, r28
	stw r1+4, r0
	stw r1+8, r15
	addi r1, r3, 1
	stw r5+%lo(nml_nval), r1
	ldw r1, fp+68
	addi r1, r1, 1
	stw fp+68, r1
.LBB175_79:
	addi r11, r28, 1
	jal r0, .LBB175_202
.LBB175_80:
	jal r31, isalpha
                                        # implicit-def: $r11
	add r5, r15, r0
	beq r1, r0, .LBB175_101
.LBB175_81:
	ldw r1, r21+%lo(nml_tlen)
	add r18, r28, r0
	bge r28, r1, .LBB175_88
.LBB175_82:
	add r18, r28, r0
	jal r0, .LBB175_84
.LBB175_83:
	addi r18, r18, 1
	ldw r1, r21+%lo(nml_tlen)
	bge r18, r1, .LBB175_88
.LBB175_84:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r18
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	bne r1, r0, .LBB175_83
.LBB175_85:
	addi r1, r14, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB175_83
.LBB175_86:
	beq r14, r13, .LBB175_83
.LBB175_87:
	addi r1, r0, 64
	beq r14, r1, .LBB175_83
.LBB175_88:
	ldw r1, r21+%lo(nml_tlen)
	bge r18, r1, .LBB175_98
.LBB175_89:
	ldw r3, r16+%lo(nml_text)
.LBB175_90:
	add r4, r3, r18
	ldbu r4, r4+0
	bne r4, r22, .LBB175_93
.LBB175_91:
	addi r18, r18, 1
	bne r1, r18, .LBB175_90
.LBB175_92:
	add r4, r1, r0
	jal r0, .LBB175_99
.LBB175_93:
	addi r5, r0, 40
	bne r4, r5, .LBB175_98
.LBB175_94:
                                        # implicit-def: $r11
	add r5, r15, r0
	bge r18, r1, .LBB175_101
.LBB175_95:
	add r5, r3, r18
	ldbu r6, r5+0
	addi r4, r18, 1
	addi r7, r0, 41
	beq r6, r7, .LBB175_211
.LBB175_96:
	add r18, r4, r0
	blt r4, r1, .LBB175_95
.LBB175_97:
                                        # implicit-def: $r11
	add r5, r15, r0
	jal r0, .LBB175_101
.LBB175_98:
	add r4, r18, r0
.LBB175_99:
                                        # implicit-def: $r11
	add r5, r15, r0
	bge r4, r1, .LBB175_101
.LBB175_100:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r4
	ldbu r1, r1+0
	addi r3, r0, 61
	sne r5, r1, r3
	addi r11, r4, 1
.LBB175_101:
	beq r5, r0, .LBB175_111
.LBB175_102:
	beq fp, r0, .LBB175_157
.LBB175_103:
	ldw r1, r21+%lo(nml_tlen)
	add r11, r28, r0
	bge r28, r1, .LBB175_106
.LBB175_104:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r11
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB175_106
.LBB175_105:
	addi r11, r11, 1
	ldw r1, r21+%lo(nml_tlen)
	blt r11, r1, .LBB175_104
.LBB175_106:
	ble r11, r28, .LBB175_125
.LBB175_107:
	ldw r1, r21+%lo(nml_tlen)
	bge r11, r1, .LBB175_125
.LBB175_108:
	ldw r1, r16+%lo(nml_text)
	add r3, r1, r11
	ldbu r3, r3+0
	addi r4, r0, 42
	bne r3, r4, .LBB175_125
.LBB175_109:
	add r3, r1, r28
	jal r31, atoi
	ble r1, r0, .LBB175_208
.LBB175_110:
	add r14, r1, r0
	addi r28, r11, 1
	jal r0, .LBB175_126
.LBB175_111:
	ldw r1, sp+12
	ldw r4, r1+%lo(nml_nasg)
	lui r1, %hi(nml_casg)
	ldw r3, r1+%lo(nml_casg)
	lui r14, %hi(nml_asg)
	blt r4, r3, .LBB175_114
.LBB175_112:
	ldw r4, sp+32
	seq r4, r3, r4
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
	beq r1, r0, .LBB175_216
.LBB175_113:
	stw r14+%lo(nml_asg), r1
.LBB175_114:
	ldw r1, r14+%lo(nml_asg)
	ldw r5, sp+12
	ldw r3, r5+%lo(nml_nasg)
	addi r4, r3, 1
	stw r5+%lo(nml_nasg), r4
	addi r4, r0, 76
	mul r3, r3, r4
	add fp, r1, r3
	ldw r1, r21+%lo(nml_tlen)
	bge r28, r1, .LBB175_124
.LBB175_115:
	add r19, r0, r0
.LBB175_116:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r28
	add r1, r1, r19
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	addi r3, r0, 1
	beq r1, r0, .LBB175_120
.LBB175_117:
	beq r3, r0, .LBB175_160
.LBB175_118:
	addi r1, r0, 30
	bgtu r19, r1, .LBB175_160
.LBB175_119:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r28
	add r1, r1, r19
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r19, 1
	add r4, fp, r19
	stb r4+0, r1
	ldw r1, r21+%lo(nml_tlen)
	add r18, r28, r3
	add r19, r3, r0
	blt r18, r1, .LBB175_116
	jal r0, .LBB175_161
.LBB175_120:
	addi r1, r14, -35
	addi r4, r0, 2
	bltu r1, r4, .LBB175_117
.LBB175_121:
	addi r1, r0, 64
	beq r14, r1, .LBB175_117
.LBB175_122:
	beq r14, r13, .LBB175_117
.LBB175_123:
	add r3, r0, r0
	jal r0, .LBB175_117
.LBB175_124:
	add r18, r28, r0
	add r19, r0, r0
	jal r0, .LBB175_162
.LBB175_125:
	add r14, r15, r0
.LBB175_126:
	add r12, r0, r0
	add r1, r0, r0
	add r11, r28, r0
	jal r0, .LBB175_131
.LBB175_127:
	add r1, r0, r0
.LBB175_128:
	add r4, r11, r0
.LBB175_129:
	addi r11, r4, 1
	add r3, r0, r0
.LBB175_130:
	bne r3, r0, .LBB175_153
.LBB175_131:
	ldw r3, r21+%lo(nml_tlen)
	bge r11, r3, .LBB175_153
.LBB175_132:
	ldw r6, r16+%lo(nml_text)
	add r4, r6, r11
	ldb r5, r4+0
	beq r1, r0, .LBB175_136
.LBB175_133:
	bne r1, r5, .LBB175_128
.LBB175_134:
	addi r4, r11, 1
	bge r4, r3, .LBB175_127
.LBB175_135:
	add r3, r6, r4
	ldb r3, r3+0
	bne r1, r3, .LBB175_127
	jal r0, .LBB175_129
.LBB175_136:
	andi r18, r5, 255
	addi r1, r18, -32
	addi r6, r0, 9
	bgtu r1, r6, .LBB175_146
.LBB175_137:
	slli r1, r1, 2
	lui r6, %hi(.LJTI175_1)
	addi r6, r6, %lo(.LJTI175_1)
	add r1, r6, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB175_138:
	addi r11, r11, 1
	add r3, r0, r0
	add r1, r5, r0
	jal r0, .LBB175_130
.LBB175_139:
	addi r1, r0, 2
	blt r11, r1, .LBB175_146
.LBB175_140:
	addi r19, r11, 1
	bge r19, r3, .LBB175_146
.LBB175_141:
	ldbu r3, r4+-1
	jal r31, toupper
	addi r1, r1, -70
	addi r3, r0, -2
	bltu r1, r3, .LBB175_146
.LBB175_142:
	ldw r1, r16+%lo(nml_text)
	addi r20, r11, -2
	add r1, r1, r20
	ldbu r3, r1+0
	jal r31, isdigit
	bne r1, r0, .LBB175_144
.LBB175_143:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r20
	ldbu r1, r1+0
	addi r3, r0, 46
	bne r1, r3, .LBB175_146
.LBB175_144:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r19
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB175_146
.LBB175_145:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r11
	addi r3, r0, 43
	stb r1+0, r3
	jal r0, .LBB175_151
.LBB175_146:
	bgt r12, r0, .LBB175_151
.LBB175_147:
	addi r3, r0, 1
	beq r18, r22, .LBB175_152
.LBB175_148:
	beq r18, r17, .LBB175_152
	jal r0, .LBB175_151
.LBB175_149:
	addi r12, r12, 1
	jal r0, .LBB175_151
.LBB175_150:
	addi r12, r12, -1
.LBB175_151:
	addi r11, r11, 1
	add r3, r0, r0
.LBB175_152:
	add r1, r0, r0
	jal r0, .LBB175_130
.LBB175_153:
	ldw r1, sp+20
	ldw r3, r1+%lo(nml_nval)
	ldw r1, r25+%lo(nml_cval)
	blt r3, r1, .LBB175_156
.LBB175_154:
	ldw r3, sp+32
	seq r3, r1, r3
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 64
	and r3, r4, r3
	xor r1, r1, r3
	stw r25+%lo(nml_cval), r1
	ldw r3, r26+%lo(nml_val)
	mul r4, r1, r27
	jal r31, realloc
	beq r1, r0, .LBB175_216
.LBB175_155:
	stw r26+%lo(nml_val), r1
.LBB175_156:
	ldw r1, r26+%lo(nml_val)
	ldw r5, sp+20
	ldw r3, r5+%lo(nml_nval)
	mul r4, r3, r27
	add r1, r1, r4
	stw r1+0, r28
	sub r4, r11, r28
	stw r1+4, r4
	stw r1+8, r14
	addi r1, r3, 1
	stw r5+%lo(nml_nval), r1
	ldw r1, fp+68
	addi r1, r1, 1
	stw fp+68, r1
	add r12, r0, r0
	add r20, r0, r0
	jal r0, .LBB175_204
.LBB175_157:
	ldw r1, r24+%lo(nml_status)
	bne r1, r0, .LBB175_159
.LBB175_158:
	stw r24+%lo(nml_status), r23
	ldw r3, sp+24
	ldw r4, sp+8
	add r5, r13, r0
	jal r31, strncpy
	ldw r1, sp+28
	stb r1+%lo(nml_err+95), r0
.LBB175_159:
	add r11, r28, r0
	add fp, r0, r0
	add r20, r15, r0
	jal r0, .LBB175_204
.LBB175_160:
	add r18, r28, r19
	jal r0, .LBB175_162
.LBB175_161:
	add r19, r3, r0
.LBB175_162:
	add r1, fp, r19
	stb r1+0, r0
	jal r0, .LBB175_164
.LBB175_163:
	addi r18, r18, 1
.LBB175_164:
	ldw r1, r21+%lo(nml_tlen)
	bge r18, r1, .LBB175_169
.LBB175_165:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r18
	ldbu r14, r1+0
	add r3, r14, r0
	jal r31, isalnum
	bne r1, r0, .LBB175_163
.LBB175_166:
	addi r1, r14, -35
	addi r3, r0, 2
	bltu r1, r3, .LBB175_163
.LBB175_167:
	beq r14, r13, .LBB175_163
.LBB175_168:
	addi r1, r0, 64
	beq r14, r1, .LBB175_163
.LBB175_169:
	ldw r1, r21+%lo(nml_tlen)
	bge r18, r1, .LBB175_174
.LBB175_170:
	ldw r3, r16+%lo(nml_text)
.LBB175_171:
	add r4, r3, r18
	ldbu r4, r4+0
	bne r4, r22, .LBB175_174
.LBB175_172:
	addi r18, r18, 1
	bne r1, r18, .LBB175_171
.LBB175_173:
	add r18, r1, r0
.LBB175_174:
	stw fp+32, r0
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r18
	ldbu r1, r1+0
	addi r3, r0, 40
	bne r1, r3, .LBB175_201
.LBB175_175:
	addi r18, r18, 1
	addi r14, fp, 36
	jal r0, .LBB175_178
.LBB175_176:
	ldw r1, r16+%lo(nml_text)
	add r1, r1, r18
	ldbu r1, r1+0
	seq r1, r1, r17
	ori  r20, r1, 10
	add r18, r18, r1
.LBB175_177:
	addi r1, r0, 11
	bne r20, r1, .LBB175_200
.LBB175_178:
	ldw r1, r16+%lo(nml_text)
.LBB175_179:
	add r3, r1, r18
	ldbu r4, r3+0
	bne r4, r22, .LBB175_181
.LBB175_180:
	addi r18, r18, 1
	jal r0, .LBB175_179
.LBB175_181:
	addi r19, r0, 58
	bne r4, r19, .LBB175_183
.LBB175_182:
	stw sp+36, r3
	lui r1, 524288
	jal r0, .LBB175_184
.LBB175_183:
	addi r4, sp, 36
	addi r5, r0, 10
	jal r31, strtol
	ldw r3, sp+36
	ldw r4, r16+%lo(nml_text)
	add r4, r4, r18
	beq r4, r3, .LBB175_195
.LBB175_184:
	ldw r3, fp+32
	addi r4, r0, 6
	bgt r3, r4, .LBB175_186
.LBB175_185:
	addi r4, r3, 1
	stw fp+32, r4
	slli r3, r3, 2
	add r3, r14, r3
	stw r3+0, r1
.LBB175_186:
	ldw r3, sp+36
	ldw r1, r16+%lo(nml_text)
	sub r18, r3, r1
.LBB175_187:
	add r3, r1, r18
	ldbu r3, r3+0
	bne r3, r22, .LBB175_189
.LBB175_188:
	addi r18, r18, 1
	jal r0, .LBB175_187
.LBB175_189:
	beq r3, r19, .LBB175_191
	jal r0, .LBB175_176
.LBB175_190:
	addi r3, r3, 1
	addi r4, sp, 76
	addi r5, r0, 10
	jal r31, strtol
	addi r20, r0, 1
	bne r1, r20, .LBB175_198
.LBB175_191:
	addi r18, r18, 1
	ldw r1, r21+%lo(nml_tlen)
	bge r18, r1, .LBB175_176
.LBB175_192:
	ldw r1, r16+%lo(nml_text)
	add r3, r1, r18
	ldbu r1, r3+0
	beq r1, r19, .LBB175_190
.LBB175_193:
	addi r3, r0, 41
	beq r1, r3, .LBB175_176
.LBB175_194:
	bne r1, r17, .LBB175_191
	jal r0, .LBB175_176
.LBB175_195:
	ldw r1, r24+%lo(nml_status)
	addi r20, r0, 1
	bne r1, r0, .LBB175_177
.LBB175_196:
	addi r1, r0, 2
	stw r24+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.148)
	addi r4, r4, %lo(.L.str.148)
.LBB175_197:
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+28
	stb r1+%lo(nml_err+95), r0
	jal r0, .LBB175_177
.LBB175_198:
	ldw r1, r24+%lo(nml_status)
	bne r1, r0, .LBB175_177
.LBB175_199:
	addi r1, r0, 2
	stw r24+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	jal r0, .LBB175_197
.LBB175_200:
	addi r1, r0, 10
	bne r20, r1, .LBB175_207
.LBB175_201:
	ldw r1, sp+20
	ldw r1, r1+%lo(nml_nval)
	stw fp+64, r1
	stw fp+68, r0
	stw fp+72, r0
.LBB175_202:
	add r12, r15, r0
.LBB175_203:
	add r20, r23, r0
.LBB175_204:
	ori  r1, r20, 2
	bne r1, r23, .LBB175_66
.LBB175_205:
	ldw r1, r21+%lo(nml_tlen)
	bge r11, r1, .LBB175_66
.LBB175_206:
	ldw r1, r24+%lo(nml_status)
	add r28, r11, r0
	beq r1, r0, .LBB175_70
	jal r0, .LBB175_66
.LBB175_207:
	add r11, r28, r0
	jal r0, .LBB175_204
.LBB175_208:
	ldw r1, r24+%lo(nml_status)
	bne r1, r0, .LBB175_210
.LBB175_209:
	addi r1, r0, 2
	stw r24+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.151)
	addi r4, r4, %lo(.L.str.151)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+28
	stb r1+%lo(nml_err+95), r0
.LBB175_210:
	add r11, r28, r0
	add r20, r15, r0
	jal r0, .LBB175_204
.LBB175_211:
	bge r4, r1, .LBB175_99
.LBB175_212:
	add r3, r0, r0
.LBB175_213:
	add r4, r5, r3
	ldbu r4, r4+1
	bne r4, r22, .LBB175_215
.LBB175_214:
	addi r3, r3, 1
	add r4, r18, r3
	addi r4, r4, 1
	blt r4, r1, .LBB175_213
	jal r0, .LBB175_99
.LBB175_215:
	add r3, r18, r3
	addi r4, r3, 1
	jal r0, .LBB175_99
.LBB175_216:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end175:
	.size	f77_nml_begin, .Lfunc_end175-f77_nml_begin
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI175_0,@object
.LJTI175_0:
	.word	.LBB175_41
	.word	.LBB175_50
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_50
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_42
	.word	.LBB175_47
	.size	.LJTI175_0, 60
	.type	.LJTI175_1,@object
.LJTI175_1:
	.word	.LBB175_139
	.word	.LBB175_146
	.word	.LBB175_138
	.word	.LBB175_146
	.word	.LBB175_146
	.word	.LBB175_146
	.word	.LBB175_146
	.word	.LBB175_138
	.word	.LBB175_149
	.word	.LBB175_150
	.size	.LJTI175_1, 40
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
	bgt r5, r6, .LBB176_2
.LBB176_1:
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
.LBB176_2:
	jalr r0, r31, 0
.Lfunc_end176:
	.size	f77_nml_dim, .Lfunc_end176-f77_nml_dim
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_nml_item
	.type	.LCPI177_0,@object
.LCPI177_0:
	.word	0x00000000                      # float 0
	.size	.LCPI177_0, 4
	.text
	.globl	f77_nml_item
	.p2align	2
	.type	f77_nml_item,@function
f77_nml_item:                           # @f77_nml_item
# %bb.0:
	addi sp, sp, -1344
	stw sp+0, lr
	stw sp+4, fp
	stw sp+1340, r11
	stw sp+1336, r12
	stw sp+1332, r13
	stw sp+1328, r14
	stw sp+1324, r15
	stw sp+1320, r16
	stw sp+1316, r17
	stw sp+1312, r18
	stw sp+1308, r19
	stw sp+1304, r20
	stw sp+1300, r21
	stw sp+1296, r22
	stw sp+1292, r23
	stw sp+1288, r24
	stw sp+1284, r25
	stw sp+1280, r26
	stw sp+1276, r27
	stw sp+1272, r28
	add r20, r8, r0
	add r12, r7, r0
	add r23, r6, r0
	add r14, r5, r0
	add r15, r3, r0
	addi r1, r0, 31
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 31
	and r1, r3, r1
	xori r16, r1, 31
	addi r17, r0, 1
	addi r11, sp, 216
	blt r4, r17, .LBB177_3
.LBB177_1:
	add r13, r16, r0
.LBB177_2:
	ldbu r3, r15+0
	jal r31, toupper
	stb r11+0, r1
	addi r13, r13, -1
	addi r11, r11, 1
	addi r15, r15, 1
	bne r13, r0, .LBB177_2
.LBB177_3:
	addi r1, sp, 216
	add r1, r1, r16
	stb r1+0, r0
	addi r21, r0, 6
	beq r14, r21, .LBB177_6
.LBB177_4:
	addi r1, r0, 2
	beq r14, r1, .LBB177_7
.LBB177_5:
	bne r14, r17, .LBB177_8
.LBB177_6:
	addi r1, r0, 0
	sgt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 4
	and r1, r3, r1
	xori r26, r1, 4
	jal r0, .LBB177_11
.LBB177_7:
	addi r26, r0, 4
	jal r0, .LBB177_11
.LBB177_8:
	addi r3, r14, -3
	bgeu r3, r1, .LBB177_10
.LBB177_9:
	addi r26, r0, 8
	jal r0, .LBB177_11
.LBB177_10:
	addi r1, r0, 5
	seq r1, r14, r1
	sub r1, r0, r1
	xori r3, r12, 16
	and r1, r3, r1
	xor r26, r12, r1
.LBB177_11:
	lui r1, %hi(nml_reading)
	ldw r1, r1+%lo(nml_reading)
	stw sp+72, r20
	beq r1, r0, .LBB177_14
.LBB177_12:
	stw sp+36, r17
	lui r25, %hi(nml_status)
	ldw r1, r25+%lo(nml_status)
	lui r3, %hi(nml_ndim)
	stw sp+40, r3
	beq r1, r0, .LBB177_71
.LBB177_13:
	ldw r1, sp+40
	jal r0, .LBB177_70
.LBB177_14:
	addi r15, sp, 112
	addi r4, sp, 216
	add r3, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	add r1, r15, r16
	addi r3, r0, 61
	stb r1+0, r3
	lui r22, %hi(nml_npend)
	ldw r1, r22+%lo(nml_npend)
	lui r15, %hi(nml_pend)
	addi r15, r15, %lo(nml_pend)
	blt r1, r0, .LBB177_16
.LBB177_15:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	addi r3, r0, 44
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	addi r1, r0, -1
	stw r22+%lo(nml_npend), r1
.LBB177_16:
	addi r4, r16, 1
	addi r3, sp, 112
	jal r31, nml_put
	addi r16, r0, 1
	blt r20, r16, .LBB177_69
.LBB177_17:
	addi r1, sp, 152
	addi r1, r1, 1
	stw sp+44, r1
	addi r25, r0, 5
	seq r3, r14, r25
	addi r1, r0, -2
	and r24, r14, r1
	stw sp+28, r3
	sub r1, r0, r3
	andi r1, r1, 16
	addi r1, r1, 33
	stw sp+20, r1
	addi r19, r0, 3
	addi fp, r0, 23
	addi r1, r0, 44
	stw sp+76, r1
	addi r11, r0, -1
	addi r27, r0, 2
	lui r1, %hi(.LCPI177_0)
	ldw r1, r1+%lo(.LCPI177_0)
	stw sp+60, r1
	addi r1, r0, 32
	stw sp+40, r1
	addi r17, r0, 15
	lui r1, %hi(.L.str.152)
	addi r1, r1, %lo(.L.str.152)
	stw sp+36, r1
	lui r1, %hi(.L.str.154)
	addi r1, r1, %lo(.L.str.154)
	stw sp+12, r1
	lui r1, %hi(.L.str.18)
	addi r1, r1, %lo(.L.str.18)
	stw sp+52, r1
	addi r1, r0, 11
	stw sp+68, r1
	addi r1, r0, 4
	stw sp+48, r1
	add r13, r23, r0
	add r18, r0, r0
	stw sp+32, r25
	stw sp+24, r24
	stw sp+16, fp
	stw sp+64, r11
	stw sp+56, r17
	jal r0, .LBB177_22
.LBB177_18:
	addi r1, r0, 1021
	slt r1, r11, r1
	sub r1, r0, r1
	xori r3, r11, 1021
	and r1, r3, r1
	xori r1, r1, 1021
	addi r17, r1, 1
	lui r3, %hi(nml_pend)
	addi r3, r3, %lo(nml_pend)
	addi r4, sp, 248
.LBB177_19:
	add r5, r17, r0
	jal r31, memcpy
	stw r22+%lo(nml_npend), r17
	ldw r11, sp+64
.LBB177_20:
	ldw r17, sp+56
.LBB177_21:
	addi r18, r18, 1
	add r13, r13, r26
	beq r18, r20, .LBB177_69
.LBB177_22:
	mul r1, r18, r26
	add r1, r23, r1
	beq r14, r19, .LBB177_30
.LBB177_23:
	beq r14, r27, .LBB177_28
.LBB177_24:
	bne r14, r16, .LBB177_33
.LBB177_25:
	beq r12, r27, .LBB177_47
.LBB177_26:
	bne r12, r16, .LBB177_48
.LBB177_27:
	ldbu r28, r1+0
	jal r0, .LBB177_49
.LBB177_28:
	ldw r28, r1+0
	ldw r1, sp+60
	feq.s r1, r28, r1
	addi r3, sp, 152
	xori r1, r1, 1
	bne r1, r0, .LBB177_43
.LBB177_29:
	ldw r4, sp+40
	add r5, r17, r0
	jal r31, memset
	ldw r3, sp+44
	ldw r4, sp+36
	add r5, r19, r0
	jal r31, memcpy
	jal r0, .LBB177_44
.LBB177_30:
	ldw r6, r1+4
	ldw r5, r1+0
	addi r3, sp, 152
	add r4, r16, r0
	jal r31, nml_real
	ldw r1, r22+%lo(nml_npend)
	blt r1, r0, .LBB177_32
.LBB177_31:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	stw r22+%lo(nml_npend), r11
.LBB177_32:
	addi r4, sp, 152
	add r3, r15, r0
	add r5, fp, r0
	jal r31, memcpy
	stw r22+%lo(nml_npend), fp
	jal r0, .LBB177_21
.LBB177_33:
	ldw r3, sp+48
	bne r24, r3, .LBB177_37
.LBB177_34:
	bne r14, r25, .LBB177_52
.LBB177_35:
	ldw r7, r1+4
	ldw r6, r1+0
	add r11, r21, r0
	beq r14, r25, .LBB177_53
.LBB177_36:
	ldw r1, r1+4
	fcvt.d.s r20, r1
	jal r0, .LBB177_54
.LBB177_37:
	bne r14, r21, .LBB177_59
.LBB177_38:
	beq r12, r27, .LBB177_67
.LBB177_39:
	addi r3, r0, 1
	bne r12, r3, .LBB177_68
.LBB177_40:
	ldbu r11, r1+0
	ldw r1, r22+%lo(nml_npend)
	blt r1, r0, .LBB177_42
.LBB177_41:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	ldw r1, sp+64
	stw r22+%lo(nml_npend), r1
.LBB177_42:
	addi r1, r0, 0
	seq r1, r11, r1
	lui r3, %hi(.L.str.19)
	addi r3, r3, %lo(.L.str.19)
	lui r4, %hi(.L.str.20)
	addi r4, r4, %lo(.L.str.20)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	lui r3, %hi(nml_pend)
	addi r3, r3, %lo(nml_pend)
	addi r17, r0, 1
	jal r0, .LBB177_19
.LBB177_43:
	add r4, r17, r0
	add r5, r16, r0
	ldw r6, sp+12
	add r7, r11, r0
	jal r31, f77_wr_begin_int
	add r3, r28, r0
	jal r31, f77_wr_r
	jal r31, f77_wr_end
.LBB177_44:
	stb sp+167, r0
	ldw r1, r22+%lo(nml_npend)
	blt r1, r0, .LBB177_46
.LBB177_45:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	stw r22+%lo(nml_npend), r11
.LBB177_46:
	addi r4, sp, 152
	add r3, r15, r0
	add r5, r17, r0
	jal r31, memcpy
	stw r22+%lo(nml_npend), r17
	jal r0, .LBB177_21
.LBB177_47:
	ldh r28, r1+0
	jal r0, .LBB177_49
.LBB177_48:
	ldw r28, r1+0
.LBB177_49:
	addi r3, sp, 152
	ldw r4, sp+68
	add r5, r16, r0
	ldw r6, sp+52
	add r7, r11, r0
	jal r31, f77_wr_begin_int
	add r3, r28, r0
	jal r31, f77_wr_i
	jal r31, f77_wr_end
	stb sp+163, r0
	ldw r1, r22+%lo(nml_npend)
	blt r1, r0, .LBB177_51
.LBB177_50:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	stw r22+%lo(nml_npend), r11
.LBB177_51:
	addi r4, sp, 152
	add r3, r15, r0
	ldw r28, sp+68
	add r5, r28, r0
	jal r31, memcpy
	stw r22+%lo(nml_npend), r28
	jal r0, .LBB177_21
.LBB177_52:
	ldw r3, r1+0
	fcvt.d.s r6, r3
	add r11, r21, r0
	bne r14, r25, .LBB177_36
.LBB177_53:
	ldw r21, r1+12
	ldw r20, r1+8
.LBB177_54:
	addi r1, r0, 40
	stb sp+248, r1
	addi r28, sp, 80
	add r3, r28, r0
	add r5, r6, r0
	add r6, r7, r0
	ldw r24, sp+28
	add r4, r24, r0
	jal r31, nml_real
	addi fp, sp, 248
	addi r25, r0, 1
	add r3, fp, r0
	add r4, r25, r0
	add r5, r28, r0
	jal r31, nml_trim_cat
	addi r17, r1, 1
	add r1, fp, r1
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r28, r0
	add r5, r20, r0
	add r6, r21, r0
	add r4, r24, r0
	jal r31, nml_real
	add r3, fp, r0
	add r4, r17, r0
	add r5, r28, r0
	jal r31, nml_trim_cat
	addi r28, r1, 1
	add r1, fp, r1
	addi r3, r0, 41
	stb r1+0, r3
	ldw r20, sp+20
	sub fp, r20, r28
	blt fp, r25, .LBB177_56
.LBB177_55:
	addi r17, sp, 248
	add r3, r17, fp
	add r4, r17, r0
	add r5, r28, r0
	jal r31, memmove
	addi r4, r0, 32
	add r3, r17, r0
	add r5, fp, r0
	jal r31, memset
	add r28, r20, r0
.LBB177_56:
	ldw r20, sp+72
	add r21, r11, r0
	ldw r24, sp+24
	ldw fp, sp+16
	ldw r1, r22+%lo(nml_npend)
	ldw r25, sp+32
	ldw r11, sp+64
	blt r1, r0, .LBB177_58
.LBB177_57:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	stw r22+%lo(nml_npend), r11
.LBB177_58:
	addi r1, r0, 1022
	slt r1, r28, r1
	sub r1, r0, r1
	xori r3, r28, 1022
	and r1, r3, r1
	xori r17, r1, 1022
	lui r3, %hi(nml_pend)
	addi r3, r3, %lo(nml_pend)
	addi r4, sp, 248
	add r5, r17, r0
	jal r31, memcpy
	stw r22+%lo(nml_npend), r17
	jal r0, .LBB177_20
.LBB177_59:
	addi r1, r0, 39
	stb sp+248, r1
	add r11, r16, r0
	blt r12, r16, .LBB177_65
.LBB177_60:
	addi r11, r0, 1
	add r3, r0, r0
	jal r0, .LBB177_63
.LBB177_61:
	add r11, r4, r0
	addi r3, r3, 1
	bge r3, r12, .LBB177_65
.LBB177_62:
	addi r4, r0, 1021
	bge r11, r4, .LBB177_65
.LBB177_63:
	add r4, r13, r3
	ldbu r5, r4+0
	addi r4, r11, 1
	addi r6, sp, 248
	add r6, r6, r11
	stb r6+0, r5
	bne r5, r1, .LBB177_61
.LBB177_64:
	addi r11, r11, 2
	addi r5, sp, 248
	add r4, r5, r4
	stb r4+0, r1
	addi r3, r3, 1
	blt r3, r12, .LBB177_62
.LBB177_65:
	addi r3, sp, 248
	add r3, r3, r11
	stb r3+0, r1
	ldw r1, r22+%lo(nml_npend)
	blt r1, r0, .LBB177_18
.LBB177_66:
	addi r4, r1, 1
	stw r22+%lo(nml_npend), r4
	add r1, r1, r15
	ldw r3, sp+76
	stb r1+0, r3
	add r3, r15, r0
	jal r31, nml_put
	ldw r1, sp+64
	stw r22+%lo(nml_npend), r1
	jal r0, .LBB177_18
.LBB177_67:
	ldh r11, r1+0
	ldw r1, r22+%lo(nml_npend)
	bge r1, r0, .LBB177_41
	jal r0, .LBB177_42
.LBB177_68:
	ldw r11, r1+0
	ldw r1, r22+%lo(nml_npend)
	bge r1, r0, .LBB177_41
	jal r0, .LBB177_42
.LBB177_69:
	lui r1, %hi(nml_ndim)
.LBB177_70:
	stw r1+%lo(nml_ndim), r0
	ldw r28, sp+1272
	ldw r27, sp+1276
	ldw r26, sp+1280
	ldw r25, sp+1284
	ldw r24, sp+1288
	ldw r23, sp+1292
	ldw r22, sp+1296
	ldw r21, sp+1300
	ldw r20, sp+1304
	ldw r19, sp+1308
	ldw r18, sp+1312
	ldw r17, sp+1316
	ldw r16, sp+1320
	ldw r15, sp+1324
	ldw r14, sp+1328
	ldw r13, sp+1332
	ldw r12, sp+1336
	ldw r11, sp+1340
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 1344
	jalr r0, r31, 0
.LBB177_71:
	lui r1, %hi(nml_nasg)
	stw sp+56, r1
	ldw r1, r1+%lo(nml_nasg)
	ldw r3, sp+36
	blt r1, r3, .LBB177_13
.LBB177_72:
	ldw r1, r25+%lo(nml_status)
	bne r1, r0, .LBB177_13
.LBB177_73:
	addi r1, r0, 36
	stw sp+64, r1
	lui r1, %hi(nml_asg)
	stw sp+52, r1
	addi r1, r0, 76
	stw sp+48, r1
	addi r1, r0, 13
	stw sp+44, r1
	lui r1, 524288
	stw sp+28, r1
	addi r22, r0, 2
	lui r1, %hi(nml_err)
	addi r1, r1, %lo(nml_err)
	stw sp+24, r1
	lui r1, %hi(.L.str.22)
	addi r1, r1, %lo(.L.str.22)
	stw sp+20, r1
	addi r1, r0, 95
	stw sp+16, r1
	lui r1, %hi(nml_err+95)
	stw sp+76, r1
	lui r1, %hi(nml_ext)
	addi r1, r1, %lo(nml_ext)
	stw sp+32, r1
	add r4, r0, r0
.LBB177_74:
	ldw r1, sp+52
	ldw r13, r1+%lo(nml_asg)
	ldw r1, sp+48
	stw sp+60, r4
	mul r1, r4, r1
	add fp, r13, r1
	addi r4, sp, 216
	add r3, fp, r0
	jal r31, strcmp
	ldw r11, sp+44
	beq r1, r0, .LBB177_78
.LBB177_75:
	addi r1, r0, 11
	ldw r4, sp+60
	beq r11, r1, .LBB177_13
.LBB177_76:
	addi r4, r4, 1
	ldw r1, sp+56
	ldw r1, r1+%lo(nml_nasg)
	bge r4, r1, .LBB177_13
.LBB177_77:
	ldw r1, r25+%lo(nml_status)
	ldw r3, sp+64
	addi r3, r3, 76
	stw sp+64, r3
	beq r1, r0, .LBB177_74
	jal r0, .LBB177_13
.LBB177_78:
	ldw r15, sp+36
	stw fp+72, r15
	ldw r1, fp+32
	blt r1, r15, .LBB177_91
.LBB177_79:
	ldw r3, sp+40
	ldw r3, r3+%lo(nml_ndim)
	bne r1, r3, .LBB177_92
.LBB177_80:
	ldw r1, fp+32
	blt r1, r15, .LBB177_95
.LBB177_81:
	ldw r1, sp+64
	add r11, r13, r1
	add r13, r0, r0
	add r16, r0, r0
	add r17, r15, r0
	add r28, r0, r0
	ldw r19, sp+28
	ldw r18, sp+24
	ldw r24, sp+20
	ldw r27, sp+16
	jal r0, .LBB177_84
.LBB177_82:
	mul r1, r1, r17
	add r28, r1, r28
	mul r17, r3, r17
	add r1, r15, r0
	beq r1, r0, .LBB177_96
.LBB177_83:
	addi r16, r16, 1
	ldw r1, fp+32
	addi r13, r13, 4
	bge r16, r1, .LBB177_96
.LBB177_84:
	add r1, r11, r13
	ldw r1, r1+0
	bne r1, r19, .LBB177_86
.LBB177_85:
	add r1, r0, r0
	bge r1, r0, .LBB177_87
	jal r0, .LBB177_88
.LBB177_86:
	lui r3, %hi(nml_lo)
	addi r3, r3, %lo(nml_lo)
	add r3, r13, r3
	ldw r3, r3+0
	sub r1, r1, r3
	blt r1, r0, .LBB177_88
.LBB177_87:
	ldw r3, sp+32
	add r3, r13, r3
	ldw r3, r3+0
	blt r1, r3, .LBB177_82
.LBB177_88:
	ldw r1, r25+%lo(nml_status)
	beq r1, r0, .LBB177_90
.LBB177_89:
	add r1, r0, r0
	bne r1, r0, .LBB177_83
	jal r0, .LBB177_96
.LBB177_90:
	stw r25+%lo(nml_status), r22
	add r3, r18, r0
	add r4, r24, r0
	add r5, r27, r0
	jal r31, strncpy
	ldw r1, sp+76
	stb r1+%lo(nml_err+95), r0
	add r1, r0, r0
	bne r1, r0, .LBB177_83
	jal r0, .LBB177_96
.LBB177_91:
	add r28, r0, r0
	jal r0, .LBB177_97
.LBB177_92:
	ldw r1, r25+%lo(nml_status)
	addi r11, r0, 11
	bne r1, r0, .LBB177_94
.LBB177_93:
	stw r25+%lo(nml_status), r22
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.21)
	addi r4, r4, %lo(.L.str.21)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+76
	stb r1+%lo(nml_err+95), r0
.LBB177_94:
	add r1, r0, r0
	add r28, r0, r0
	beq r1, r0, .LBB177_75
	jal r0, .LBB177_97
.LBB177_95:
	add r28, r0, r0
.LBB177_96:
	ldw r1, r25+%lo(nml_status)
	addi r3, r0, 0
	seq r1, r1, r3
	addi r3, r1, -1
	andi r11, r3, 11
	beq r1, r0, .LBB177_75
.LBB177_97:
	ldw r1, fp+68
	addi r27, r0, 1
	blt r1, r27, .LBB177_155
.LBB177_98:
	ldw r1, r25+%lo(nml_status)
	add r11, r0, r0
	bne r1, r0, .LBB177_75
.LBB177_99:
	ldw r13, fp+64
	stw sp+68, fp
.LBB177_100:
	lui r16, %hi(nml_val)
	ldw r1, r16+%lo(nml_val)
	addi r3, r0, 12
	mul r24, r13, r3
	add r3, r1, r24
	ldw r1, r3+8
	blt r1, r27, .LBB177_153
.LBB177_101:
	bge r28, r20, .LBB177_149
.LBB177_102:
	xor r1, r28, r20
	sgt r4, r28, r20
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r20, r1
	sub r11, r1, r28
	mul r1, r26, r28
	add fp, r23, r1
	add r17, r0, r0
.LBB177_103:
	ldw r1, r3+4
	blt r1, r27, .LBB177_147
.LBB177_104:
	mul r4, r28, r26
	add r19, r23, r4
	lui r4, %hi(nml_text)
	ldw r4, r4+%lo(nml_text)
	ldw r3, r3+0
	add r4, r4, r3
	addi r20, r0, 7
	beq r14, r20, .LBB177_115
.LBB177_105:
	bne r14, r21, .LBB177_127
.LBB177_106:
	ldbu r3, r4+0
	addi r5, r0, 46
	seq r3, r3, r5
	ble r1, r3, .LBB177_109
.LBB177_107:
	add r20, r4, r3
	ldbu r3, r20+0
	jal r31, toupper
	addi r4, r0, 84
	add r3, r27, r0
	beq r1, r4, .LBB177_112
.LBB177_108:
	ldbu r3, r20+0
	jal r31, toupper
	addi r3, r0, 70
	beq r1, r3, .LBB177_111
.LBB177_109:
	ldw r1, r25+%lo(nml_status)
	add r3, r0, r0
	bne r1, r0, .LBB177_112
.LBB177_110:
	stw r25+%lo(nml_status), r22
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.155)
	addi r4, r4, %lo(.L.str.155)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+76
	stb r1+%lo(nml_err+95), r0
.LBB177_111:
	add r3, r0, r0
.LBB177_112:
	beq r12, r22, .LBB177_132
.LBB177_113:
	bne r12, r27, .LBB177_133
.LBB177_114:
	stb r19+0, r3
	jal r0, .LBB177_147
.LBB177_115:
	ldbu r3, r4+0
	addi r5, r0, 34
	beq r3, r5, .LBB177_117
.LBB177_116:
	addi r5, r0, 39
	bne r3, r5, .LBB177_134
.LBB177_117:
	add r5, r0, r0
	addi r6, r0, 1
	bne r1, r6, .LBB177_122
.LBB177_118:
	ble r12, r5, .LBB177_147
.LBB177_119:
	add r1, fp, r5
	sub r3, r12, r5
.LBB177_120:
	addi r4, r0, 32
	stb r1+0, r4
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB177_120
	jal r0, .LBB177_147
.LBB177_121:
	addi r6, r6, 1
	bge r6, r1, .LBB177_118
.LBB177_122:
	add r7, r4, r6
	ldbu r7, r7+0
	bne r7, r3, .LBB177_125
.LBB177_123:
	addi r6, r6, 1
	bge r6, r1, .LBB177_118
.LBB177_124:
	add r7, r4, r6
	ldbu r7, r7+0
	bne r7, r3, .LBB177_118
.LBB177_125:
	bge r5, r12, .LBB177_121
.LBB177_126:
	add r7, r4, r6
	ldbu r7, r7+0
	addi r8, r5, 1
	add r5, r19, r5
	stb r5+0, r7
	add r5, r8, r0
	jal r0, .LBB177_121
.LBB177_127:
	add r18, r22, r0
	add r15, r23, r0
	add r23, r21, r0
	addi r3, r0, 1023
	slt r3, r1, r3
	sub r3, r0, r3
	xori r1, r1, 1023
	and r1, r1, r3
	xori r21, r1, 1023
	addi r22, sp, 248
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
	bgtu r1, r3, .LBB177_141
.LBB177_128:
	slli r1, r1, 2
	lui r3, %hi(.LJTI177_0)
	addi r3, r3, %lo(.LJTI177_0)
	add r1, r3, r1
	ldw r1, r1+0
	add r22, r18, r0
	jalr r0, r1, 0
.LBB177_129:
	stw sp+152, r0
	addi r3, sp, 152
	jal r31, f77_rd_i
	ldw r1, sp+152
	add r21, r23, r0
	beq r12, r22, .LBB177_142
.LBB177_130:
	add r23, r15, r0
	bne r12, r20, .LBB177_143
.LBB177_131:
	stb r19+0, r1
	jal r31, f77_rd_end
	bne r1, r0, .LBB177_144
	jal r0, .LBB177_147
.LBB177_132:
	sth r19+0, r3
	jal r0, .LBB177_147
.LBB177_133:
	stw r19+0, r3
	jal r0, .LBB177_147
.LBB177_134:
	ldw r1, r25+%lo(nml_status)
	bne r1, r0, .LBB177_147
.LBB177_135:
	stw r25+%lo(nml_status), r22
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.156)
	addi r4, r4, %lo(.L.str.156)
	jal r0, .LBB177_146
.LBB177_136:
	add r3, r19, r0
	jal r31, f77_rd_d
	jal r0, .LBB177_139
.LBB177_137:
	add r3, r19, r0
	jal r31, f77_rd_c
	jal r0, .LBB177_139
.LBB177_138:
	add r3, r19, r0
	jal r31, f77_rd_r
.LBB177_139:
	add r21, r23, r0
.LBB177_140:
	add r23, r15, r0
	jal r31, f77_rd_end
	bne r1, r0, .LBB177_144
	jal r0, .LBB177_147
.LBB177_141:
	add r3, r19, r0
	jal r31, f77_rd_z
	add r21, r23, r0
	add r23, r15, r0
	add r22, r18, r0
	jal r31, f77_rd_end
	bne r1, r0, .LBB177_144
	jal r0, .LBB177_147
.LBB177_142:
	sth r19+0, r1
	jal r0, .LBB177_140
.LBB177_143:
	stw r19+0, r1
	jal r31, f77_rd_end
	beq r1, r0, .LBB177_147
.LBB177_144:
	ldw r1, r25+%lo(nml_status)
	bne r1, r0, .LBB177_147
.LBB177_145:
	stw r25+%lo(nml_status), r22
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.157)
	addi r4, r4, %lo(.L.str.157)
.LBB177_146:
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+76
	stb r1+%lo(nml_err+95), r0
.LBB177_147:
	addi r28, r28, 1
	addi r17, r17, 1
	ldw r1, r16+%lo(nml_val)
	add r3, r1, r24
	ldw r1, r3+8
	bge r17, r1, .LBB177_152
.LBB177_148:
	add fp, fp, r26
	bne r17, r11, .LBB177_103
.LBB177_149:
	ldw r1, r25+%lo(nml_status)
	ldw fp, sp+68
	beq r1, r0, .LBB177_151
.LBB177_150:
	ldw r20, sp+72
	jal r0, .LBB177_153
.LBB177_151:
	stw r25+%lo(nml_status), r22
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	lui r4, %hi(.L.str.23)
	addi r4, r4, %lo(.L.str.23)
	addi r5, r0, 95
	jal r31, strncpy
	ldw r1, sp+76
	stb r1+%lo(nml_err+95), r0
	ldw r20, sp+72
	jal r0, .LBB177_153
.LBB177_152:
	ldw r20, sp+72
	ldw fp, sp+68
.LBB177_153:
	addi r13, r13, 1
	ldw r1, fp+64
	ldw r3, fp+68
	add r1, r3, r1
	bge r13, r1, .LBB177_155
.LBB177_154:
	ldw r1, r25+%lo(nml_status)
	add r11, r0, r0
	beq r1, r0, .LBB177_100
	jal r0, .LBB177_75
.LBB177_155:
	add r11, r0, r0
	jal r0, .LBB177_75
.Lfunc_end177:
	.size	f77_nml_item, .Lfunc_end177-f77_nml_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI177_0,@object
.LJTI177_0:
	.word	.LBB177_129
	.word	.LBB177_138
	.word	.LBB177_136
	.word	.LBB177_137
	.size	.LJTI177_0, 16
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function nml_put
	.type	nml_put,@function
nml_put:                                # @nml_put
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r3, r0
	lui r13, %hi(nml_len)
	ldw r12, r13+%lo(nml_len)
	addi r1, r0, 2
	lui r14, %hi(nml_line)
	addi r14, r14, %lo(nml_line)
	blt r12, r1, .LBB178_5
.LBB178_1:
	add r1, r12, r4
	lui r3, %hi(nml_width)
	ldbu r3, r3+%lo(nml_width)
	sub r3, r0, r3
	andi r3, r3, 133
	ble r1, r3, .LBB178_5
.LBB178_2:
	lui r15, %hi(nml_status)
	ldw r1, r15+%lo(nml_status)
	bne r1, r0, .LBB178_4
.LBB178_3:
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r1, %hi(.L.str.145)
	addi r1, r1, %lo(.L.str.145)
	addi r5, r0, 3
	add r16, r4, r0
	add r4, r1, r0
	jal r31, f77_wr_begin
	lui r3, %hi(nml_line)
	addi r3, r3, %lo(nml_line)
	add r4, r12, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	add r4, r16, r0
	stw r15+%lo(nml_status), r1
.LBB178_4:
	addi r1, r0, 32
	stb r14+0, r1
	addi r1, r0, 1
	stw r13+%lo(nml_len), r1
.LBB178_5:
	ldw r1, r13+%lo(nml_len)
	add r3, r1, r4
	addi r5, r0, 1024
	sgt r3, r3, r5
	sub r5, r5, r1
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r12, r4, r3
	add r3, r1, r14
	add r4, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	ldw r1, r13+%lo(nml_len)
	add r1, r12, r1
	stw r13+%lo(nml_len), r1
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end178:
	.size	nml_put, .Lfunc_end178-nml_put
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function nml_real
	.type	.LCPI179_0,@object
.LCPI179_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI179_0, 8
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
	lui r1, %hi(.LCPI179_0)
	addi r1, r1, %lo(.LCPI179_0)
	ldw r7, r1+4
	ldw r6, r1+0
	feq.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB179_4
.LBB179_1:
	addi r4, r0, 32
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memset
	addi r3, r11, 1
	lui r4, %hi(.L.str.152)
	addi r4, r4, %lo(.L.str.152)
	addi r5, r0, 3
	jal r31, memcpy
.LBB179_2:
	add r1, r11, r12
	stb r1+0, r0
.LBB179_3:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB179_4:
	beq r4, r0, .LBB179_9
.LBB179_5:
	lui r6, %hi(.L.str.153)
	addi r6, r6, %lo(.L.str.153)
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
	jal r0, .LBB179_7
.LBB179_6:
	addi r12, r12, -1
	addi r11, r11, 1
	beq r12, r0, .LBB179_3
.LBB179_7:
	ldbu r4, r11+0
	bne r4, r1, .LBB179_6
.LBB179_8:
	stb r11+0, r3
	jal r0, .LBB179_6
.LBB179_9:
	fcvt.s.d r13, r14
	lui r6, %hi(.L.str.154)
	addi r6, r6, %lo(.L.str.154)
	addi r5, r0, 1
	addi r7, r0, -1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, f77_wr_begin_int
	add r3, r13, r0
	jal r31, f77_wr_r
	jal r31, f77_wr_end
	jal r0, .LBB179_2
.Lfunc_end179:
	.size	nml_real, .Lfunc_end179-nml_real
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
	blt r13, r1, .LBB180_4
.LBB180_1:
	add r1, r14, r16
	ldbu r1, r1+0
	bne r1, r17, .LBB180_4
.LBB180_2:
	addi r16, r16, 1
	bne r13, r16, .LBB180_1
.LBB180_3:
	add r16, r13, r0
.LBB180_4:
	sub r1, r13, r16
	addi r3, r0, 3
	add r15, r14, r16
	blt r1, r3, .LBB180_6
.LBB180_5:
	lui r4, %hi(.L.str.152)
	addi r4, r4, %lo(.L.str.152)
	addi r5, r0, 3
	add r3, r15, r0
	jal r31, memcmp
	beq r1, r0, .LBB180_11
.LBB180_6:
	ble r13, r16, .LBB180_12
.LBB180_7:
	addi r1, r13, -1
	xor r3, r16, r1
	slt r4, r16, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r1, r1, r3
	addi r3, r14, -1
.LBB180_8:
	add r4, r3, r13
	ldbu r4, r4+0
	bne r4, r17, .LBB180_12
.LBB180_9:
	addi r13, r13, -1
	bgt r13, r16, .LBB180_8
.LBB180_10:
	add r13, r1, r0
	jal r0, .LBB180_12
.LBB180_11:
	addi r1, r16, 3
	bne r1, r13, .LBB180_13
.LBB180_12:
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
.LBB180_13:
	add r1, r14, r1
	ldbu r1, r1+0
	bne r1, r17, .LBB180_6
	jal r0, .LBB180_12
.Lfunc_end180:
	.size	nml_trim_cat, .Lfunc_end180-nml_trim_cat
                                        # -- End function
	.globl	f77_nml_end                     # -- Begin function f77_nml_end
	.p2align	2
	.type	f77_nml_end,@function
f77_nml_end:                            # @f77_nml_end
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	lui r1, %hi(nml_reading)
	ldw r1, r1+%lo(nml_reading)
	lui r12, %hi(nml_status)
	beq r1, r0, .LBB181_5
.LBB181_1:
	ldw r1, r12+%lo(nml_status)
	beq r1, r0, .LBB181_13
.LBB181_2:
	ldw r1, r12+%lo(nml_status)
	addi r3, r0, 2
	bne r1, r3, .LBB181_12
.LBB181_3:
	lui r1, %hi(nml_flags)
	ldbu r1, r1+%lo(nml_flags)
	andi r1, r1, 6
	bne r1, r0, .LBB181_12
.LBB181_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r1, %hi(nml_unit)
	ldw r6, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(nml_grp)
	addi r5, r5, %lo(nml_grp)
	lui r7, %hi(nml_err)
	addi r7, r7, %lo(nml_err)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.LBB181_5:
	lui r11, %hi(nml_npend)
	ldw r4, r11+%lo(nml_npend)
	blt r4, r0, .LBB181_7
.LBB181_6:
	lui r3, %hi(nml_pend)
	addi r3, r3, %lo(nml_pend)
	jal r31, nml_put
	addi r1, r0, -1
	stw r11+%lo(nml_npend), r1
.LBB181_7:
	lui r13, %hi(nml_len)
	ldw r11, r13+%lo(nml_len)
	addi r1, r0, 2
	blt r11, r1, .LBB181_10
.LBB181_8:
	ldw r1, r12+%lo(nml_status)
	bne r1, r0, .LBB181_10
.LBB181_9:
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	lui r3, %hi(nml_line)
	addi r3, r3, %lo(nml_line)
	add r4, r11, r0
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r12+%lo(nml_status), r1
.LBB181_10:
	lui r1, %hi(nml_line)
	addi r3, r0, 32
	stb r1+%lo(nml_line), r3
	addi r1, r0, 1
	stw r13+%lo(nml_len), r1
	ldw r1, r12+%lo(nml_status)
	bne r1, r0, .LBB181_12
.LBB181_11:
	lui r1, %hi(nml_flags)
	ldw r1, r1+%lo(nml_flags)
	lui r3, %hi(fio_flags_next)
	stw r3+%lo(fio_flags_next), r1
	lui r1, %hi(nml_unit)
	ldw r3, r1+%lo(nml_unit)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	addi r5, r0, 3
	jal r31, f77_wr_begin
	lui r3, %hi(.L.str.24)
	addi r3, r3, %lo(.L.str.24)
	addi r4, r0, 5
	jal r31, f77_wr_a
	jal r31, f77_wr_end
	stw r12+%lo(nml_status), r1
.LBB181_12:
	ldw r1, r12+%lo(nml_status)
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.LBB181_13:
	lui r1, %hi(nml_nasg)
	ldw r1, r1+%lo(nml_nasg)
	addi r3, r0, 1
	blt r1, r3, .LBB181_2
.LBB181_14:
	lui r3, %hi(nml_asg)
	ldw r5, r3+%lo(nml_asg)
.LBB181_15:
	ldw r3, r5+72
	beq r3, r0, .LBB181_17
.LBB181_16:
	addi r5, r5, 76
	addi r1, r1, -1
	bne r1, r0, .LBB181_15
	jal r0, .LBB181_2
.LBB181_17:
	lui r4, %hi(.L.str.25)
	addi r4, r4, %lo(.L.str.25)
	addi r3, sp, 4
	jal r31, sprintf
	ldw r1, r12+%lo(nml_status)
	bne r1, r0, .LBB181_2
.LBB181_18:
	addi r1, r0, 2
	stw r12+%lo(nml_status), r1
	lui r3, %hi(nml_err)
	addi r3, r3, %lo(nml_err)
	addi r4, sp, 4
	addi r5, r0, 95
	jal r31, strncpy
	lui r1, %hi(nml_err+95)
	stb r1+%lo(nml_err+95), r0
	jal r0, .LBB181_2
.Lfunc_end181:
	.size	f77_nml_end, .Lfunc_end181-f77_nml_end
                                        # -- End function
	.globl	f77_ipow                        # -- Begin function f77_ipow
	.p2align	2
	.type	f77_ipow,@function
f77_ipow:                               # @f77_ipow
# %bb.0:
	addi r1, r0, 1
	blt r4, r0, .LBB182_4
.LBB182_1:
	beq r4, r0, .LBB182_9
.LBB182_2:
	addi r5, r0, 0
.LBB182_3:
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
	bne r4, r0, .LBB182_3
	jal r0, .LBB182_9
.LBB182_4:
	beq r3, r1, .LBB182_7
.LBB182_5:
	addi r1, r0, -1
	bne r3, r1, .LBB182_8
.LBB182_6:
	andi r1, r4, 1
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB182_9
.LBB182_7:
	add r1, r3, r0
	jal r0, .LBB182_9
.LBB182_8:
	add r1, r0, r0
.LBB182_9:
	jalr r0, r31, 0
.Lfunc_end182:
	.size	f77_ipow, .Lfunc_end182-f77_ipow
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function f77_dpow_i
	.type	.LCPI183_0,@object
.LCPI183_0:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI183_0, 8
	.type	.LCPI183_1,@object
.LCPI183_1:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI183_1, 8
	.type	.LCPI183_2,@object
.LCPI183_2:
	.quad	0x43abc16d674ec800              # double 1.0E+18
	.size	.LCPI183_2, 8
	.type	.LCPI183_3,@object
.LCPI183_3:
	.quad	0x7fefdcf158adbb99              # double 1.79E+308
	.size	.LCPI183_3, 8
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
	blt r5, r0, .LBB183_3
.LBB183_1:
	andi r3, r5, 1
	addi r1, r0, 0
	seq r3, r3, r1
	lui r4, %hi(.LCPI183_0)
	addi r4, r4, %lo(.LCPI183_0)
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
	beq r3, r0, .LBB183_16
.LBB183_2:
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
	bne r3, r0, .LBB183_2
	jal r0, .LBB183_16
.LBB183_3:
	sub r1, r0, r5
	lui r3, %hi(.LCPI183_0)
	addi r3, r3, %lo(.LCPI183_0)
	ldw r5, r3+4
	ldw r4, r3+0
	lui r3, %hi(.LCPI183_1)
	addi r3, r3, %lo(.LCPI183_1)
	ldw r9, r3+4
	ldw r8, r3+0
	lui r3, %hi(.LCPI183_3)
	addi r3, r3, %lo(.LCPI183_3)
	ldw r11, r3+4
	ldw r10, r3+0
	lui r3, %hi(.LCPI183_2)
	addi r3, r3, %lo(.LCPI183_2)
	ldw r15, r3+4
	ldw r14, r3+0
	add r16, r6, r0
	add r17, r7, r0
	add r3, r1, r0
	add r12, r4, r0
	add r13, r5, r0
	jal r0, .LBB183_5
.LBB183_4:
	fmul.d r16, r16, r16
.LBB183_5:
	andi lr, r3, 1
	fneg.d r18, r16
	beq lr, r0, .LBB183_10
.LBB183_6:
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
	bne lr, r0, .LBB183_9
.LBB183_7:
	fle.d lr, r20, r4
	bne lr, r0, .LBB183_9
.LBB183_8:
	fle.d lr, r20, r14
	xori lr, lr, 1
	fle.d r20, r22, r14
	xori r20, r20, 1
	or  lr, r20, lr
	bne lr, r0, .LBB183_13
.LBB183_9:
	fmul.d r12, r16, r12
.LBB183_10:
	srli r3, r3, 1
	beq r3, r0, .LBB183_15
.LBB183_11:
	flt.d lr, r16, r8
	xor r20, r19, r17
	sub lr, r0, lr
	and r20, r20, lr
	xor r21, r17, r20
	xor r18, r18, r16
	and lr, r18, lr
	xor r20, r16, lr
	fle.d lr, r20, r14
	bne lr, r0, .LBB183_4
.LBB183_12:
	fdiv.d r18, r10, r20
	fle.d lr, r20, r18
	xori lr, lr, 1
	beq lr, r0, .LBB183_4
.LBB183_13:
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
	beq r1, r0, .LBB183_16
.LBB183_14:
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
	bne r1, r0, .LBB183_14
	jal r0, .LBB183_16
.LBB183_15:
	fdiv.d r8, r4, r12
.LBB183_16:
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
.Lfunc_end183:
	.size	f77_dpow_i, .Lfunc_end183-f77_dpow_i
                                        # -- End function
	.section	.rodata.cst4,"aM",@progbits,4
	.p2align	2, 0x0                          # -- Begin function f77_rpow_i
	.type	.LCPI184_0,@object
.LCPI184_0:
	.word	0x3f800000                      # float 1
	.size	.LCPI184_0, 4
	.type	.LCPI184_1,@object
.LCPI184_1:
	.word	0x00000000                      # float 0
	.size	.LCPI184_1, 4
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0
	.type	.LCPI184_2,@object
.LCPI184_2:
	.quad	0x43abc16d674ec800              # double 1.0E+18
	.size	.LCPI184_2, 8
	.type	.LCPI184_3,@object
.LCPI184_3:
	.quad	0x47eff933c78cdfad              # double 3.4E+38
	.size	.LCPI184_3, 8
	.type	.LCPI184_4,@object
.LCPI184_4:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI184_4, 8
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
	blt r4, r0, .LBB184_3
.LBB184_1:
	andi r1, r4, 1
	addi r5, r0, 0
	seq r1, r1, r5
	lui r6, 260096
	xor r6, r3, r6
	sub r1, r0, r1
	and r1, r6, r1
	xor r1, r3, r1
	srli r4, r4, 1
	beq r4, r0, .LBB184_17
.LBB184_2:
	fmul.s r3, r3, r3
	andi r6, r4, 1
	seq r6, r6, r5
	fmul.s r7, r3, r1
	xor r1, r1, r7
	sub r6, r0, r6
	and r1, r1, r6
	xor r1, r7, r1
	srli r4, r4, 1
	bne r4, r0, .LBB184_2
	jal r0, .LBB184_17
.LBB184_3:
	sub r4, r0, r4
	lui r1, %hi(.LCPI184_0)
	ldw r5, r1+%lo(.LCPI184_0)
	lui r6, %hi(.LCPI184_1)
	ldw r6, r6+%lo(.LCPI184_1)
	lui r7, %hi(.LCPI184_3)
	addi r7, r7, %lo(.LCPI184_3)
	ldw r9, r7+4
	ldw r8, r7+0
	lui r7, %hi(.LCPI184_2)
	addi r7, r7, %lo(.LCPI184_2)
	ldw r11, r7+4
	ldw r10, r7+0
	add r7, r3, r0
	add lr, r4, r0
	jal r0, .LBB184_5
.LBB184_4:
	fmul.s r7, r7, r7
.LBB184_5:
	andi r15, lr, 1
	fcvt.d.s r12, r7
	flt.s r14, r7, r6
	beq r15, r0, .LBB184_10
.LBB184_6:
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
	bne r15, r0, .LBB184_9
.LBB184_7:
	lui r15, %hi(.LCPI184_4)
	addi r15, r15, %lo(.LCPI184_4)
	ldw r21, r15+4
	ldw r20, r15+0
	fle.d r15, r16, r20
	bne r15, r0, .LBB184_9
.LBB184_8:
	fle.d r15, r16, r10
	xori r15, r15, 1
	fle.d r16, r18, r10
	xori r16, r16, 1
	or  r15, r16, r15
	bne r15, r0, .LBB184_13
.LBB184_9:
	fmul.s r5, r7, r5
.LBB184_10:
	srli lr, lr, 1
	beq lr, r0, .LBB184_16
.LBB184_11:
	fneg.d r16, r12
	xor r15, r17, r13
	sub r18, r0, r14
	and r14, r15, r18
	xor r15, r13, r14
	xor r16, r16, r12
	and r16, r16, r18
	xor r14, r12, r16
	fle.d r12, r14, r10
	bne r12, r0, .LBB184_4
.LBB184_12:
	fdiv.d r12, r8, r14
	fle.d r12, r14, r12
	xori r12, r12, 1
	beq r12, r0, .LBB184_4
.LBB184_13:
	ldw r1, r1+%lo(.LCPI184_0)
	fdiv.s r3, r1, r3
	andi r1, r4, 1
	addi r5, r0, 0
	seq r1, r1, r5
	lui r6, 260096
	xor r6, r3, r6
	sub r1, r0, r1
	and r1, r6, r1
	xor r1, r3, r1
.LBB184_14:
	srli r4, r4, 1
	beq r4, r0, .LBB184_17
.LBB184_15:
	fmul.s r3, r3, r3
	andi r6, r4, 1
	seq r6, r6, r5
	fmul.s r7, r3, r1
	xor r1, r1, r7
	sub r6, r0, r6
	and r1, r1, r6
	xor r1, r7, r1
	jal r0, .LBB184_14
.LBB184_16:
	ldw r1, r1+%lo(.LCPI184_0)
	fdiv.s r1, r1, r5
.LBB184_17:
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
.Lfunc_end184:
	.size	f77_rpow_i, .Lfunc_end184-f77_rpow_i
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
.Lfunc_end185:
	.size	f77_open_f90, .Lfunc_end185-f77_open_f90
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
	bne lr, r0, .LBB186_4
.LBB186_1:
	addi r13, r0, -400
	lui lr, %hi(fio_uend+400)
	addi lr, lr, %lo(fio_uend+400)
	addi r11, r0, -1
	add r12, r0, r0
.LBB186_2:
	add r14, r13, lr
	stw r14+0, r11
	addi r14, r13, 4
	add r13, r14, r0
	bne r14, r12, .LBB186_2
.LBB186_3:
	addi lr, r0, 1
	stb r1+%lo(fio_uend_init), lr
.LBB186_4:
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
	beq lr, r0, .LBB186_8
.LBB186_5:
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
	bne r1, r0, .LBB186_7
.LBB186_6:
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
.LBB186_7:
	stb r19+%lo(fio_in_guard), r0
	jal r0, .LBB186_9
.LBB186_8:
	addi sp, sp, -16
	add r1, sp, r0
	stw r1+0, r28
	stw r1+4, r27
	stw r1+8, r26
	stw r1+12, r25
	jal r31, fio_xopen
	addi sp, sp, 16
.LBB186_9:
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
.Lfunc_end186:
	.size	f77_open, .Lfunc_end186-f77_open
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xopen
	.type	fio_xopen,@function
fio_xopen:                              # @fio_xopen
# %bb.0:
	addi sp, sp, -336
	stw sp+0, lr
	stw sp+4, fp
	stw sp+332, r11
	stw sp+328, r12
	stw sp+324, r13
	stw sp+320, r14
	stw sp+316, r15
	stw sp+312, r16
	stw sp+308, r17
	stw sp+304, r18
	stw sp+300, r19
	stw sp+296, r20
	stw sp+292, r21
	stw sp+288, r22
	stw sp+284, r23
	stw sp+280, r24
	stw sp+276, r25
	stw sp+272, r26
	stw sp+268, r27
	stw sp+264, r28
	add r15, r5, r0
	add r14, r4, r0
	add r13, r3, r0
	lui r1, %hi(fio_o_pos)
	ldw r25, r1+%lo(fio_o_pos)
	lui r3, %hi(fio_o_act)
	ldw r26, r3+%lo(fio_o_act)
	lui r4, %hi(fio_o_pad)
	ldw r23, r4+%lo(fio_o_pad)
	lui r5, %hi(fio_o_delim)
	ldw r21, r5+%lo(fio_o_delim)
	stw r5+%lo(fio_o_delim), r0
	stw r4+%lo(fio_o_pad), r0
	stw r3+%lo(fio_o_act), r0
	stw r1+%lo(fio_o_pos), r0
	addi r1, r13, -100
	addi r3, r0, -99
	bgeu r1, r3, .LBB187_1
	jal r0, .LBB187_305
.LBB187_1:
	addi r1, r13, -5
	addi r4, r0, 1
	bgtu r1, r4, .LBB187_2
	jal r0, .LBB187_305
.LBB187_2:
	add r11, r7, r0
	add r12, r6, r0
	ldw r1, sp+336
	beq r8, r0, .LBB187_10
.LBB187_3:
	addi r5, r0, 1
	add r3, r4, r0
	add r17, r0, r0
	blt r9, r5, .LBB187_17
.LBB187_4:
	addi r3, r0, 6
	lui r6, %hi(.L.str.32)
	addi r6, r6, %lo(.L.str.32)
	addi r7, r0, 26
	add lr, r0, r0
.LBB187_5:
	beq lr, r3, .LBB187_11
.LBB187_6:
	add r16, lr, r6
	ldb r16, r16+0
	add r17, r8, lr
	ldb r17, r17+0
	addi r18, r17, -97
	andi r18, r18, 255
	sltu r18, r18, r7
	addi r19, r17, -32
	xor r19, r19, r17
	sub r18, r0, r18
	and r18, r19, r18
	xor r17, r17, r18
	bne r17, r16, .LBB187_9
.LBB187_7:
	addi lr, lr, 1
	bne r9, lr, .LBB187_5
.LBB187_8:
	add r6, r9, r0
	beq r6, r3, .LBB187_12
.LBB187_9:
	add r3, r0, r0
	add r17, r0, r0
	jal r0, .LBB187_17
.LBB187_10:
	add r3, r4, r0
	add r17, r0, r0
	jal r0, .LBB187_17
.LBB187_11:
	add r6, r3, r0
	bne r6, r3, .LBB187_9
.LBB187_12:
	addi r6, r0, 7
	add r3, r5, r0
	add r17, r5, r0
	blt r9, r6, .LBB187_17
.LBB187_13:
	addi lr, r9, -7
	addi r5, r8, 6
	addi r6, r0, 32
	addi r7, r0, 1
.LBB187_14:
	ldbu r16, r5+0
	seq r3, r16, r6
	addi r17, lr, -1
	sltu lr, r17, lr
	bne lr, r7, .LBB187_16
.LBB187_15:
	addi r5, r5, 1
	add lr, r17, r0
	add r17, r3, r0
	beq r16, r6, .LBB187_14
	jal r0, .LBB187_17
.LBB187_16:
	add r17, r3, r0
.LBB187_17:
	addi r18, r0, 0
	seq r5, r10, r18
	slt r4, r1, r4
	or  r4, r5, r4
	add r19, r17, r0
	beq r4, r0, .LBB187_19
.LBB187_18:
	bne r3, r0, .LBB187_42
	jal r0, .LBB187_30
.LBB187_19:
	addi r5, r0, 11
	lui r6, %hi(.L.str.37)
	addi r6, r6, %lo(.L.str.37)
	addi r7, r0, 26
	add lr, r0, r0
.LBB187_20:
	beq lr, r5, .LBB187_24
.LBB187_21:
	add r16, lr, r6
	ldb r16, r16+0
	add r19, r10, lr
	ldb r19, r19+0
	addi r20, r19, -97
	andi r20, r20, 255
	sltu r20, r20, r7
	addi r22, r19, -32
	xor r22, r22, r19
	sub r20, r0, r20
	and r20, r22, r20
	xor r19, r19, r20
	bne r19, r16, .LBB187_29
.LBB187_22:
	addi lr, lr, 1
	bne r1, lr, .LBB187_20
.LBB187_23:
	add r6, r1, r0
	beq r6, r5, .LBB187_25
	jal r0, .LBB187_29
.LBB187_24:
	add r6, r5, r0
	bne r6, r5, .LBB187_29
.LBB187_25:
	addi r19, r0, 1
	addi r5, r0, 12
	blt r1, r5, .LBB187_18
.LBB187_26:
	addi r5, r10, 11
	addi r6, r1, -11
	addi r7, r0, 32
.LBB187_27:
	ldbu lr, r5+0
	bne lr, r7, .LBB187_29
.LBB187_28:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB187_27
	jal r0, .LBB187_18
.LBB187_29:
	add r19, r0, r0
	bne r3, r0, .LBB187_42
.LBB187_30:
	addi r5, r0, 1
	blt r9, r5, .LBB187_284
.LBB187_31:
	addi r5, r0, 10
	lui r6, %hi(.L.str.33)
	addi r6, r6, %lo(.L.str.33)
	addi r7, r0, 26
	add lr, r0, r0
.LBB187_32:
	beq lr, r5, .LBB187_36
.LBB187_33:
	add r16, lr, r6
	ldb r16, r16+0
	add r20, r8, lr
	ldb r20, r20+0
	addi r22, r20, -97
	andi r22, r22, 255
	sltu r22, r22, r7
	addi r24, r20, -32
	xor r24, r24, r20
	sub r22, r0, r22
	and r22, r24, r22
	xor r20, r20, r22
	bne r20, r16, .LBB187_284
.LBB187_34:
	addi lr, lr, 1
	bne r9, lr, .LBB187_32
.LBB187_35:
	add r6, r9, r0
	jal r0, .LBB187_37
.LBB187_36:
	add r6, r5, r0
.LBB187_37:
	bne r6, r5, .LBB187_284
.LBB187_38:
	addi r5, r0, 11
	blt r9, r5, .LBB187_42
.LBB187_39:
	addi r5, r8, 10
	addi r6, r9, -10
	addi r7, r0, 32
.LBB187_40:
	ldbu lr, r5+0
	bne lr, r7, .LBB187_284
.LBB187_41:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB187_40
.LBB187_42:
	or  r4, r4, r19
	bne r4, r0, .LBB187_54
.LBB187_43:
	addi r4, r0, 9
	lui r5, %hi(.L.str.38)
	addi r5, r5, %lo(.L.str.38)
	addi r6, r0, 26
	add r7, r0, r0
.LBB187_44:
	beq r7, r4, .LBB187_48
.LBB187_45:
	add lr, r7, r5
	ldb lr, lr+0
	add r16, r10, r7
	ldb r16, r16+0
	addi r20, r16, -97
	andi r20, r20, 255
	sltu r20, r20, r6
	addi r22, r16, -32
	xor r22, r22, r16
	sub r20, r0, r20
	and r20, r22, r20
	xor r16, r16, r20
	bne r16, lr, .LBB187_284
.LBB187_46:
	addi r7, r7, 1
	bne r1, r7, .LBB187_44
.LBB187_47:
	add r5, r1, r0
	jal r0, .LBB187_49
.LBB187_48:
	add r5, r4, r0
.LBB187_49:
	bne r5, r4, .LBB187_284
.LBB187_50:
	addi r4, r0, 10
	blt r1, r4, .LBB187_54
.LBB187_51:
	addi r4, r10, 9
	addi r5, r1, -9
	addi r6, r0, 32
.LBB187_52:
	ldbu r7, r4+0
	bne r7, r6, .LBB187_284
.LBB187_53:
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r0, .LBB187_52
.LBB187_54:
	ldw r20, sp+348
	sne r1, r12, r18
	sgt r3, r11, r18
	and r24, r1, r3
	addi r27, r0, 1
	bne r24, r27, .LBB187_60
.LBB187_55:
	addi r1, r0, 7
	lui r3, %hi(.L.str.162)
	addi r3, r3, %lo(.L.str.162)
	addi r4, r0, 26
	add r5, r0, r0
.LBB187_56:
	beq r5, r1, .LBB187_81
.LBB187_57:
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
	bne r7, r6, .LBB187_60
.LBB187_58:
	addi r5, r5, 1
	bne r11, r5, .LBB187_56
.LBB187_59:
	add r3, r11, r0
	beq r3, r1, .LBB187_82
.LBB187_60:
	add r22, r0, r0
.LBB187_61:
	sgt r1, r20, r18
	xori r3, r17, 1
	or  r1, r1, r3
	beq r1, r0, .LBB187_306
.LBB187_62:
	beq r14, r0, .LBB187_69
.LBB187_63:
	addi r28, r0, 1
	blt r15, r28, .LBB187_69
.LBB187_64:
	addi r1, r0, 256
	bge r15, r1, .LBB187_308
.LBB187_65:
	addi r16, sp, 8
	add r3, r16, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	add r1, r16, r15
	stb r1+0, r0
	addi r1, r16, -1
	addi r3, r0, 32
.LBB187_66:
	add r5, r1, r15
	ldbu r6, r5+0
	bne r6, r3, .LBB187_70
.LBB187_67:
	add r4, r15, r0
	addi r15, r15, -1
	stb r5+0, r0
	bgt r4, r28, .LBB187_66
.LBB187_68:
	add r1, r0, r0
	jal r0, .LBB187_71
.LBB187_69:
	sgt r15, r15, r18
	lui r5, %hi(.L.str.56)
	addi r5, r5, %lo(.L.str.56)
	addi r3, sp, 8
	addi r4, r0, 256
	add r6, r13, r0
	jal r31, snprintf
	and r1, r15, r22
	jal r0, .LBB187_71
.LBB187_70:
	add r1, r22, r0
.LBB187_71:
	ldw r3, sp+344
	ldw r4, sp+340
	beq r4, r0, .LBB187_79
.LBB187_72:
	addi r5, r0, 1
	add r15, r0, r0
	blt r3, r5, .LBB187_80
.LBB187_73:
	addi r6, r0, 4
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	addi r8, r0, 26
	add r9, r0, r0
.LBB187_74:
	beq r9, r6, .LBB187_86
.LBB187_75:
	add r10, r9, r7
	ldb r10, r10+0
	add lr, r4, r9
	ldb lr, lr+0
	addi r15, lr, -97
	andi r15, r15, 255
	sltu r15, r15, r8
	addi r16, lr, -32
	xor r16, r16, lr
	sub r15, r0, r15
	and r15, r16, r15
	xor lr, lr, r15
	bne lr, r10, .LBB187_78
.LBB187_76:
	addi r9, r9, 1
	bne r3, r9, .LBB187_74
.LBB187_77:
	add r7, r3, r0
	beq r7, r6, .LBB187_87
.LBB187_78:
	add r27, r0, r0
	jal r0, .LBB187_91
.LBB187_79:
	add r15, r0, r0
.LBB187_80:
	beq r27, r0, .LBB187_92
	jal r0, .LBB187_104
.LBB187_81:
	add r3, r1, r0
	bne r3, r1, .LBB187_60
.LBB187_82:
	addi r1, r0, 8
	blt r11, r1, .LBB187_236
.LBB187_83:
	addi r5, r11, -8
	addi r1, r12, 7
	addi r3, r0, 32
	addi r4, r0, 1
.LBB187_84:
	ldbu r6, r1+0
	seq r22, r6, r3
	addi r7, r5, -1
	sltu r5, r7, r5
	bne r5, r4, .LBB187_61
.LBB187_85:
	addi r1, r1, 1
	add r5, r7, r0
	beq r6, r3, .LBB187_84
	jal r0, .LBB187_61
.LBB187_86:
	add r7, r6, r0
	bne r7, r6, .LBB187_78
.LBB187_87:
	addi r6, r0, 5
	add r27, r5, r0
	blt r3, r6, .LBB187_91
.LBB187_88:
	addi r8, r3, -5
	addi r5, r4, 4
	addi r6, r0, 32
	addi r7, r0, 1
.LBB187_89:
	ldbu r9, r5+0
	seq r27, r9, r6
	addi r10, r8, -1
	sltu r8, r10, r8
	bne r8, r7, .LBB187_91
.LBB187_90:
	addi r5, r5, 1
	add r8, r10, r0
	beq r9, r6, .LBB187_89
.LBB187_91:
	add r15, r27, r0
	bne r27, r0, .LBB187_104
.LBB187_92:
	addi r5, r0, 1
	blt r3, r5, .LBB187_286
.LBB187_93:
	addi r5, r0, 4
	lui r6, %hi(.L.str.40)
	addi r6, r6, %lo(.L.str.40)
	addi r7, r0, 26
	add r8, r0, r0
.LBB187_94:
	beq r8, r5, .LBB187_98
.LBB187_95:
	add r9, r8, r6
	ldb r9, r9+0
	add r10, r4, r8
	ldb r10, r10+0
	addi lr, r10, -97
	andi lr, lr, 255
	sltu lr, lr, r7
	addi r16, r10, -32
	xor r16, r16, r10
	sub lr, r0, lr
	and lr, r16, lr
	xor r10, r10, lr
	bne r10, r9, .LBB187_286
.LBB187_96:
	addi r8, r8, 1
	bne r3, r8, .LBB187_94
.LBB187_97:
	add r6, r3, r0
	jal r0, .LBB187_99
.LBB187_98:
	add r6, r5, r0
.LBB187_99:
	bne r6, r5, .LBB187_286
.LBB187_100:
	addi r5, r0, 5
	blt r3, r5, .LBB187_104
.LBB187_101:
	addi r4, r4, 4
	addi r3, r3, -4
	addi r5, r0, 32
.LBB187_102:
	ldbu r6, r4+0
	bne r6, r5, .LBB187_286
.LBB187_103:
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_102
.LBB187_104:
	beq r26, r0, .LBB187_138
.LBB187_105:
	lui r3, %hi(fio_o_actlen)
	ldw r3, r3+%lo(fio_o_actlen)
	addi r5, r0, 1
	add r16, r0, r0
	blt r3, r5, .LBB187_139
.LBB187_106:
	addi r6, r0, 4
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
	addi r4, r0, 26
	add r8, r0, r0
.LBB187_107:
	beq r8, r6, .LBB187_111
.LBB187_108:
	add r9, r8, r7
	ldb r9, r9+0
	add r10, r26, r8
	ldb r10, r10+0
	addi lr, r10, -97
	andi lr, lr, 255
	sltu lr, lr, r4
	addi r16, r10, -32
	xor r16, r16, r10
	sub lr, r0, lr
	and lr, r16, lr
	xor r10, r10, lr
	bne r10, r9, .LBB187_117
.LBB187_109:
	addi r8, r8, 1
	bne r3, r8, .LBB187_107
.LBB187_110:
	add r7, r3, r0
	beq r7, r6, .LBB187_112
	jal r0, .LBB187_117
.LBB187_111:
	add r7, r6, r0
	bne r7, r6, .LBB187_117
.LBB187_112:
	addi r6, r0, 5
	blt r3, r6, .LBB187_116
.LBB187_113:
	addi r6, r26, 4
	addi r7, r3, -4
	addi r8, r0, 32
.LBB187_114:
	ldbu r9, r6+0
	bne r9, r8, .LBB187_117
.LBB187_115:
	addi r6, r6, 1
	addi r7, r7, -1
	bne r7, r0, .LBB187_114
.LBB187_116:
	add r16, r5, r0
	bne r25, r0, .LBB187_140
	jal r0, .LBB187_173
.LBB187_117:
	addi r5, r0, 5
	lui r6, %hi(.L.str.42)
	addi r6, r6, %lo(.L.str.42)
	add r7, r0, r0
.LBB187_118:
	beq r7, r5, .LBB187_122
.LBB187_119:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r26, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_127
.LBB187_120:
	addi r7, r7, 1
	bne r3, r7, .LBB187_118
.LBB187_121:
	add r6, r3, r0
	beq r6, r5, .LBB187_123
	jal r0, .LBB187_127
.LBB187_122:
	add r6, r5, r0
	bne r6, r5, .LBB187_127
.LBB187_123:
	addi r16, r0, 2
	addi r5, r0, 6
	blt r3, r5, .LBB187_139
.LBB187_124:
	addi r5, r26, 5
	addi r6, r3, -5
	addi r7, r0, 32
.LBB187_125:
	ldbu r8, r5+0
	bne r8, r7, .LBB187_127
.LBB187_126:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB187_125
	jal r0, .LBB187_139
.LBB187_127:
	addi r5, r0, 9
	lui r6, %hi(.L.str.43)
	addi r6, r6, %lo(.L.str.43)
	add r7, r0, r0
.LBB187_128:
	beq r7, r5, .LBB187_132
.LBB187_129:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r26, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_294
.LBB187_130:
	addi r7, r7, 1
	bne r3, r7, .LBB187_128
.LBB187_131:
	add r4, r3, r0
	jal r0, .LBB187_133
.LBB187_132:
	add r4, r5, r0
.LBB187_133:
	bne r4, r5, .LBB187_294
.LBB187_134:
	addi r4, r0, 10
	blt r3, r4, .LBB187_138
.LBB187_135:
	addi r4, r26, 9
	addi r3, r3, -9
	addi r5, r0, 32
.LBB187_136:
	ldbu r6, r4+0
	bne r6, r5, .LBB187_294
.LBB187_137:
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_136
.LBB187_138:
	add r16, r0, r0
.LBB187_139:
	beq r25, r0, .LBB187_173
.LBB187_140:
	lui r3, %hi(fio_o_poslen)
	ldw r3, r3+%lo(fio_o_poslen)
	addi r5, r0, 1
	add r26, r0, r0
	add r27, r0, r0
	blt r3, r5, .LBB187_174
.LBB187_141:
	addi r6, r0, 6
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
	addi r4, r0, 26
	add r8, r0, r0
.LBB187_142:
	beq r8, r6, .LBB187_146
.LBB187_143:
	add r9, r8, r7
	ldb r9, r9+0
	add r10, r25, r8
	ldb r10, r10+0
	addi lr, r10, -97
	andi lr, lr, 255
	sltu lr, lr, r4
	addi r26, r10, -32
	xor r26, r26, r10
	sub lr, r0, lr
	and lr, r26, lr
	xor r10, r10, lr
	bne r10, r9, .LBB187_151
.LBB187_144:
	addi r8, r8, 1
	bne r3, r8, .LBB187_142
.LBB187_145:
	add r7, r3, r0
	beq r7, r6, .LBB187_147
	jal r0, .LBB187_151
.LBB187_146:
	add r7, r6, r0
	bne r7, r6, .LBB187_151
.LBB187_147:
	addi r27, r0, 2
	addi r26, r0, 1
	addi r6, r0, 7
	blt r3, r6, .LBB187_174
.LBB187_148:
	addi r6, r25, 6
	addi r7, r3, -6
	addi r8, r0, 32
.LBB187_149:
	ldbu r9, r6+0
	bne r9, r8, .LBB187_151
.LBB187_150:
	addi r6, r6, 1
	addi r7, r7, -1
	bne r7, r0, .LBB187_149
	jal r0, .LBB187_174
.LBB187_151:
	addi r6, r0, 6
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
	add r8, r0, r0
.LBB187_152:
	beq r8, r6, .LBB187_156
.LBB187_153:
	add r9, r8, r7
	ldb r9, r9+0
	add r10, r25, r8
	ldb r10, r10+0
	addi lr, r10, -97
	andi lr, lr, 255
	sltu lr, lr, r4
	addi r26, r10, -32
	xor r26, r26, r10
	sub lr, r0, lr
	and lr, r26, lr
	xor r10, r10, lr
	bne r10, r9, .LBB187_162
.LBB187_154:
	addi r8, r8, 1
	bne r3, r8, .LBB187_152
.LBB187_155:
	add r7, r3, r0
	beq r7, r6, .LBB187_157
	jal r0, .LBB187_162
.LBB187_156:
	add r7, r6, r0
	bne r7, r6, .LBB187_162
.LBB187_157:
	addi r6, r0, 7
	blt r3, r6, .LBB187_161
.LBB187_158:
	addi r6, r25, 6
	addi r7, r3, -6
	addi r8, r0, 32
.LBB187_159:
	ldbu r9, r6+0
	bne r9, r8, .LBB187_162
.LBB187_160:
	addi r6, r6, 1
	addi r7, r7, -1
	bne r7, r0, .LBB187_159
.LBB187_161:
	add r26, r0, r0
	add r27, r5, r0
	jal r0, .LBB187_174
.LBB187_162:
	addi r5, r0, 4
	lui r6, %hi(.L.str.46)
	addi r6, r6, %lo(.L.str.46)
	add r7, r0, r0
.LBB187_163:
	beq r7, r5, .LBB187_167
.LBB187_164:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r25, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_295
.LBB187_165:
	addi r7, r7, 1
	bne r3, r7, .LBB187_163
.LBB187_166:
	add r4, r3, r0
	jal r0, .LBB187_168
.LBB187_167:
	add r4, r5, r0
.LBB187_168:
	bne r4, r5, .LBB187_295
.LBB187_169:
	addi r4, r0, 5
	blt r3, r4, .LBB187_173
.LBB187_170:
	addi r4, r25, 4
	addi r3, r3, -4
	addi r5, r0, 32
.LBB187_171:
	ldbu r6, r4+0
	bne r6, r5, .LBB187_295
.LBB187_172:
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_171
.LBB187_173:
	add r26, r0, r0
	add r27, r0, r0
.LBB187_174:
	beq r23, r0, .LBB187_187
.LBB187_175:
	lui r3, %hi(fio_o_padlen)
	ldw r3, r3+%lo(fio_o_padlen)
	addi r4, r0, 1
	blt r3, r4, .LBB187_187
.LBB187_176:
	addi r4, r0, 3
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	addi r6, r0, 26
	add r7, r0, r0
.LBB187_177:
	beq r7, r4, .LBB187_181
.LBB187_178:
	add r8, r7, r5
	ldb r8, r8+0
	add r9, r23, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r6
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_293
.LBB187_179:
	addi r7, r7, 1
	bne r3, r7, .LBB187_177
.LBB187_180:
	add r5, r3, r0
	jal r0, .LBB187_182
.LBB187_181:
	add r5, r4, r0
.LBB187_182:
	bne r5, r4, .LBB187_293
.LBB187_183:
	addi r4, r0, 4
	blt r3, r4, .LBB187_187
.LBB187_184:
	addi r4, r23, 3
	addi r3, r3, -3
	addi r5, r0, 32
.LBB187_185:
	ldbu r6, r4+0
	bne r6, r5, .LBB187_293
.LBB187_186:
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_185
.LBB187_187:
	beq r21, r0, .LBB187_220
.LBB187_188:
	lui r3, %hi(fio_o_delimlen)
	ldw r3, r3+%lo(fio_o_delimlen)
	addi r4, r0, 1
	add r23, r0, r0
	blt r3, r4, .LBB187_221
.LBB187_189:
	addi r5, r0, 10
	lui r6, %hi(.L.str.47)
	addi r6, r6, %lo(.L.str.47)
	addi r4, r0, 26
	add r7, r0, r0
.LBB187_190:
	beq r7, r5, .LBB187_194
.LBB187_191:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r21, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_199
.LBB187_192:
	addi r7, r7, 1
	bne r3, r7, .LBB187_190
.LBB187_193:
	add r6, r3, r0
	beq r6, r5, .LBB187_195
	jal r0, .LBB187_199
.LBB187_194:
	add r6, r5, r0
	bne r6, r5, .LBB187_199
.LBB187_195:
	addi r23, r0, 39
	addi r5, r0, 11
	blt r3, r5, .LBB187_221
.LBB187_196:
	addi r5, r21, 10
	addi r6, r3, -10
	addi r7, r0, 32
.LBB187_197:
	ldbu r8, r5+0
	bne r8, r7, .LBB187_199
.LBB187_198:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB187_197
	jal r0, .LBB187_221
.LBB187_199:
	addi r5, r0, 5
	lui r6, %hi(.L.str.48)
	addi r6, r6, %lo(.L.str.48)
	add r7, r0, r0
.LBB187_200:
	beq r7, r5, .LBB187_204
.LBB187_201:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r21, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_209
.LBB187_202:
	addi r7, r7, 1
	bne r3, r7, .LBB187_200
.LBB187_203:
	add r6, r3, r0
	beq r6, r5, .LBB187_205
	jal r0, .LBB187_209
.LBB187_204:
	add r6, r5, r0
	bne r6, r5, .LBB187_209
.LBB187_205:
	addi r23, r0, 34
	addi r5, r0, 6
	blt r3, r5, .LBB187_221
.LBB187_206:
	addi r5, r21, 5
	addi r6, r3, -5
	addi r7, r0, 32
.LBB187_207:
	ldbu r8, r5+0
	bne r8, r7, .LBB187_209
.LBB187_208:
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r0, .LBB187_207
	jal r0, .LBB187_221
.LBB187_209:
	addi r5, r0, 4
	lui r6, %hi(.L.str.49)
	addi r6, r6, %lo(.L.str.49)
	add r7, r0, r0
.LBB187_210:
	beq r7, r5, .LBB187_214
.LBB187_211:
	add r8, r7, r6
	ldb r8, r8+0
	add r9, r21, r7
	ldb r9, r9+0
	addi r10, r9, -97
	andi r10, r10, 255
	sltu r10, r10, r4
	addi lr, r9, -32
	xor lr, lr, r9
	sub r10, r0, r10
	and r10, lr, r10
	xor r9, r9, r10
	bne r9, r8, .LBB187_296
.LBB187_212:
	addi r7, r7, 1
	bne r3, r7, .LBB187_210
.LBB187_213:
	add r4, r3, r0
	jal r0, .LBB187_215
.LBB187_214:
	add r4, r5, r0
.LBB187_215:
	bne r4, r5, .LBB187_296
.LBB187_216:
	addi r4, r0, 5
	blt r3, r4, .LBB187_220
.LBB187_217:
	addi r4, r21, 4
	addi r3, r3, -4
	addi r5, r0, 32
.LBB187_218:
	ldbu r6, r4+0
	bne r6, r5, .LBB187_296
.LBB187_219:
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_218
.LBB187_220:
	add r23, r0, r0
.LBB187_221:
	seq r3, r14, r18
	xori r1, r1, 1
	or  r1, r3, r1
	beq r1, r0, .LBB187_307
.LBB187_222:
	slli r14, r13, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add fp, r14, r1
	ldw r1, fp+0
	slli r25, r13, 8
	lui r28, %hi(fio_ufname)
	addi r28, r28, %lo(fio_ufname)
	beq r1, r0, .LBB187_225
.LBB187_223:
	add r3, r25, r28
	addi r4, sp, 8
	jal r31, strcmp
	sne r1, r1, r18
	or  r1, r22, r1
	beq r1, r0, .LBB187_234
.LBB187_224:
	add r3, r13, r0
	add r4, r0, r0
	add r5, r0, r0
	jal r31, fio_xclose
.LBB187_225:
	beq r22, r0, .LBB187_228
.LBB187_226:
	jal r31, tmpfile
	bne r1, r0, .LBB187_277
.LBB187_227:
	lui r4, %hi(.L.str.171)
	addi r4, r4, %lo(.L.str.171)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_228:
	beq r24, r0, .LBB187_261
.LBB187_229:
	addi r3, r0, 3
	lui r4, %hi(.L.str.172)
	addi r4, r4, %lo(.L.str.172)
	addi r1, r0, 26
	add r5, r0, r0
.LBB187_230:
	beq r5, r3, .LBB187_237
.LBB187_231:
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
	bne r7, r6, .LBB187_246
.LBB187_232:
	addi r5, r5, 1
	bne r11, r5, .LBB187_230
.LBB187_233:
	add r4, r11, r0
	beq r4, r3, .LBB187_238
	jal r0, .LBB187_246
.LBB187_234:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	stw r1+0, r17
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r14, r1
	stw r1+0, r19
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r14, r1
	stw r1+0, r20
	seq r1, r19, r18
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
	stw r1+0, r15
	beq r21, r0, .LBB187_283
.LBB187_235:
	lui r1, %hi(fio_udelim)
	addi r1, r1, %lo(fio_udelim)
	add r15, r23, r0
	jal r0, .LBB187_282
.LBB187_236:
	addi r22, r0, 1
	jal r0, .LBB187_61
.LBB187_237:
	add r4, r3, r0
	bne r4, r3, .LBB187_246
.LBB187_238:
	addi r3, r0, 4
	blt r11, r3, .LBB187_242
.LBB187_239:
	addi r3, r12, 3
	addi r4, r11, -3
	addi r5, r0, 32
.LBB187_240:
	ldbu r6, r3+0
	bne r6, r5, .LBB187_246
.LBB187_241:
	addi r3, r3, 1
	addi r4, r4, -1
	bne r4, r0, .LBB187_240
.LBB187_242:
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	addi r3, sp, 8
	jal r31, fopen
	bne r1, r0, .LBB187_244
.LBB187_243:
	lui r4, %hi(.L.str.27)
	addi r4, r4, %lo(.L.str.27)
	addi r3, sp, 8
	jal r31, fopen
.LBB187_244:
	bne r1, r0, .LBB187_277
.LBB187_245:
	lui r4, %hi(.L.str.173)
	addi r4, r4, %lo(.L.str.173)
	jal r0, .LBB187_310
.LBB187_246:
	addi r3, r0, 3
	lui r4, %hi(.L.str.174)
	addi r4, r4, %lo(.L.str.174)
	add r5, r0, r0
.LBB187_247:
	beq r5, r3, .LBB187_251
.LBB187_248:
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
	bne r7, r6, .LBB187_258
.LBB187_249:
	addi r5, r5, 1
	bne r11, r5, .LBB187_247
.LBB187_250:
	add r1, r11, r0
	beq r1, r3, .LBB187_252
	jal r0, .LBB187_258
.LBB187_251:
	add r1, r3, r0
	bne r1, r3, .LBB187_258
.LBB187_252:
	addi r1, r0, 4
	blt r11, r1, .LBB187_256
.LBB187_253:
	addi r1, r12, 3
	addi r3, r11, -3
	addi r4, r0, 32
.LBB187_254:
	ldbu r5, r1+0
	bne r5, r4, .LBB187_258
.LBB187_255:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_254
.LBB187_256:
	lui r4, %hi(.L.str.27)
	addi r4, r4, %lo(.L.str.27)
	addi r3, sp, 8
	jal r31, fopen
	beq r1, r0, .LBB187_259
.LBB187_257:
	add r3, r1, r0
	jal r31, fclose
	lui r4, %hi(.L.str.175)
	addi r4, r4, %lo(.L.str.175)
	jal r0, .LBB187_310
.LBB187_258:
	lui r5, %hi(.L.str.177)
	addi r5, r5, %lo(.L.str.177)
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fio_str_is
	beq r1, r0, .LBB187_261
.LBB187_259:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 8
	jal r31, fopen
	bne r1, r0, .LBB187_277
.LBB187_260:
	lui r4, %hi(.L.str.176)
	addi r4, r4, %lo(.L.str.176)
	jal r0, .LBB187_310
.LBB187_261:
	beq r12, r0, .LBB187_274
.LBB187_262:
	addi r1, r0, 1
	blt r11, r1, .LBB187_274
.LBB187_263:
	addi r1, r0, 7
	lui r3, %hi(.L.str.34)
	addi r3, r3, %lo(.L.str.34)
	addi r4, r0, 26
	add r5, r0, r0
.LBB187_264:
	beq r5, r1, .LBB187_268
.LBB187_265:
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
	bne r7, r6, .LBB187_297
.LBB187_266:
	addi r5, r5, 1
	bne r11, r5, .LBB187_264
.LBB187_267:
	add r3, r11, r0
	jal r0, .LBB187_269
.LBB187_268:
	add r3, r1, r0
.LBB187_269:
	bne r3, r1, .LBB187_297
.LBB187_270:
	addi r1, r0, 8
	blt r11, r1, .LBB187_274
.LBB187_271:
	addi r1, r12, 7
	addi r3, r11, -7
	addi r4, r0, 32
.LBB187_272:
	ldbu r5, r1+0
	bne r5, r4, .LBB187_297
.LBB187_273:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB187_272
.LBB187_274:
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	addi r3, sp, 8
	jal r31, fopen
	bne r1, r0, .LBB187_276
.LBB187_275:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 8
	jal r31, fopen
.LBB187_276:
	beq r1, r0, .LBB187_309
.LBB187_277:
	stw fp+0, r1
	lui r3, %hi(fio_udelim)
	addi r3, r3, %lo(fio_udelim)
	add r3, r14, r3
	stw r3+0, r23
	lui r3, %hi(fio_uaction)
	addi r3, r3, %lo(fio_uaction)
	add r3, r14, r3
	stw r3+0, r16
	lui r3, %hi(fio_uposn)
	addi r3, r3, %lo(fio_uposn)
	add r3, r14, r3
	stw r3+0, r27
	beq r26, r0, .LBB187_279
.LBB187_278:
	addi r5, r0, 2
	add r3, r1, r0
	add r4, r0, r0
	jal r31, fseek
.LBB187_279:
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
	seq r1, r19, r18
	sub r1, r0, r1
	andi r1, r1, 3
	xori r1, r1, 2
	lui r3, %hi(fio_uform)
	addi r3, r3, %lo(fio_uform)
	add r3, r14, r3
	stw r3+0, r1
	lui r1, %hi(fio_exit_set.done)
	ldbu r3, r1+%lo(fio_exit_set.done)
	bne r3, r0, .LBB187_281
.LBB187_280:
	addi r3, r0, 1
	stb r1+%lo(fio_exit_set.done), r3
	lui r3, %hi(fio_at_exit)
	addi r3, r3, %lo(fio_at_exit)
	jal r31, atexit
.LBB187_281:
	add r3, r25, r28
	lui r1, %hi(.L.str.68)
	addi r1, r1, %lo(.L.str.68)
	addi r4, sp, 8
	xor r1, r1, r4
	sub r5, r0, r22
	and r1, r1, r5
	xor r4, r4, r1
	jal r31, strcpy
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r14, r1
	addi r3, r0, -1
	stw r1+0, r3
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	stw r1+0, r17
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r14, r1
	stw r1+0, r19
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r14, r1
	stw r1+0, r20
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
.LBB187_282:
	add r1, r1, r14
	stw r1+0, r15
.LBB187_283:
	ldw r28, sp+264
	ldw r27, sp+268
	ldw r26, sp+272
	ldw r25, sp+276
	ldw r24, sp+280
	ldw r23, sp+284
	ldw r22, sp+288
	ldw r21, sp+292
	ldw r20, sp+296
	ldw r19, sp+300
	ldw r18, sp+304
	ldw r17, sp+308
	ldw r16, sp+312
	ldw r15, sp+316
	ldw r14, sp+320
	ldw r13, sp+324
	ldw r12, sp+328
	ldw r11, sp+332
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 336
	jalr r0, r31, 0
.LBB187_284:
	beq r3, r0, .LBB187_287
.LBB187_285:
	add r3, r0, r0
	jal r0, .LBB187_304
.LBB187_286:
	lui r4, %hi(.L.str.165)
	addi r4, r4, %lo(.L.str.165)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_287:
	addi r3, r0, 1
	blt r9, r3, .LBB187_304
.LBB187_288:
	addi r4, r0, 10
	lui r5, %hi(.L.str.33)
	addi r5, r5, %lo(.L.str.33)
	addi r6, r0, 26
	add r7, r0, r0
.LBB187_289:
	beq r7, r4, .LBB187_298
.LBB187_290:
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
	bne r11, lr, .LBB187_304
.LBB187_291:
	addi r7, r7, 1
	bne r9, r7, .LBB187_289
.LBB187_292:
	add r5, r9, r0
	jal r0, .LBB187_299
.LBB187_293:
	lui r4, %hi(.L.str.168)
	addi r4, r4, %lo(.L.str.168)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_294:
	lui r4, %hi(.L.str.166)
	addi r4, r4, %lo(.L.str.166)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_295:
	lui r4, %hi(.L.str.167)
	addi r4, r4, %lo(.L.str.167)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_296:
	lui r4, %hi(.L.str.169)
	addi r4, r4, %lo(.L.str.169)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_297:
	lui r4, %hi(.L.str.179)
	addi r4, r4, %lo(.L.str.179)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_298:
	add r5, r4, r0
.LBB187_299:
	bne r5, r4, .LBB187_304
.LBB187_300:
	addi r3, r0, 11
	blt r9, r3, .LBB187_285
.LBB187_301:
	addi r7, r9, -11
	addi r4, r8, 10
	addi r5, r0, 32
.LBB187_302:
	add r6, r7, r0
	ldbu r7, r4+0
	sne r3, r7, r5
	bne r7, r5, .LBB187_304
.LBB187_303:
	addi r7, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB187_302
.LBB187_304:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	lui r5, %hi(.L.str.160)
	addi r5, r5, %lo(.L.str.160)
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
	lui r4, %hi(.L.str.159)
	addi r4, r4, %lo(.L.str.159)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_305:
	lui r4, %hi(.L.str.158)
	addi r4, r4, %lo(.L.str.158)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB187_306:
	lui r4, %hi(.L.str.163)
	addi r4, r4, %lo(.L.str.163)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_307:
	lui r4, %hi(.L.str.170)
	addi r4, r4, %lo(.L.str.170)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_308:
	lui r4, %hi(.L.str.164)
	addi r4, r4, %lo(.L.str.164)
	addi r3, r0, 2
	jal r31, fio_die
.LBB187_309:
	lui r4, %hi(.L.str.178)
	addi r4, r4, %lo(.L.str.178)
.LBB187_310:
	addi r3, r0, 2
	addi r5, sp, 8
	jal r31, fio_die
.Lfunc_end187:
	.size	fio_xopen, .Lfunc_end187-fio_xopen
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
	bne r6, r0, .LBB188_4
.LBB188_1:
	addi r9, r0, -400
	lui r6, %hi(fio_uend+400)
	addi r6, r6, %lo(fio_uend+400)
	addi r7, r0, -1
	add r8, r0, r0
.LBB188_2:
	add r10, r9, r6
	stw r10+0, r7
	addi r10, r9, 4
	add r9, r10, r0
	bne r10, r8, .LBB188_2
.LBB188_3:
	addi r6, r0, 1
	stb r1+%lo(fio_uend_init), r6
.LBB188_4:
	ldw r17, r15+%lo(fio_flags)
	ldw r18, r16+%lo(fio_stat)
	ldbu r19, r14+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r6, r1+%lo(fio_flags_next)
	stw r15+%lo(fio_flags), r6
	stw r1+%lo(fio_flags_next), r0
	stw r16+%lo(fio_stat), r0
	stb r14+%lo(fio_in_guard), r0
	beq r6, r0, .LBB188_8
.LBB188_5:
	add r13, r3, r0
	add r12, r4, r0
	add r11, r5, r0
	addi r1, r0, 1
	stb r14+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB188_7
.LBB188_6:
	add r3, r13, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fio_xclose
.LBB188_7:
	stb r14+%lo(fio_in_guard), r0
	jal r0, .LBB188_9
.LBB188_8:
	jal r31, fio_xclose
.LBB188_9:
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
.Lfunc_end188:
	.size	f77_close, .Lfunc_end188-f77_close
                                        # -- End function
	.p2align	2                               # -- Begin function fio_xclose
	.type	fio_xclose,@function
fio_xclose:                             # @fio_xclose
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
	add r6, r4, r0
	addi r4, r3, -1
	addi r1, r0, 99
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
	beq r6, r0, .LBB189_13
.LBB189_1:
	addi r7, r0, 1
	blt r5, r7, .LBB189_13
.LBB189_2:
	addi r4, r0, 6
	lui r8, %hi(.L.str.180)
	addi r8, r8, %lo(.L.str.180)
	addi r9, r0, 26
	add r10, r0, r0
.LBB189_3:
	beq r10, r4, .LBB189_8
.LBB189_4:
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
	bne r11, lr, .LBB189_7
.LBB189_5:
	addi r10, r10, 1
	bne r5, r10, .LBB189_3
.LBB189_6:
	add r8, r5, r0
	beq r8, r4, .LBB189_9
.LBB189_7:
	add r4, r0, r0
	add r13, r0, r0
	beq r4, r0, .LBB189_14
	jal r0, .LBB189_26
.LBB189_8:
	add r8, r4, r0
	bne r8, r4, .LBB189_7
.LBB189_9:
	addi r8, r0, 7
	add r4, r7, r0
	add r13, r7, r0
	blt r5, r8, .LBB189_13
.LBB189_10:
	addi r10, r5, -7
	addi r7, r6, 6
	addi r8, r0, 32
	addi r9, r0, 1
.LBB189_11:
	ldbu lr, r7+0
	seq r4, lr, r8
	addi r11, r10, -1
	sltu r10, r11, r10
	bne r10, r9, .LBB189_38
.LBB189_12:
	addi r7, r7, 1
	add r10, r11, r0
	add r13, r4, r0
	beq lr, r8, .LBB189_11
.LBB189_13:
	bne r4, r0, .LBB189_26
.LBB189_14:
	addi r7, r0, 1
	blt r5, r7, .LBB189_39
.LBB189_15:
	addi r7, r0, 4
	lui r8, %hi(.L.str.181)
	addi r8, r8, %lo(.L.str.181)
	addi r9, r0, 26
	add r10, r0, r0
.LBB189_16:
	beq r10, r7, .LBB189_20
.LBB189_17:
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
	bne r11, lr, .LBB189_39
.LBB189_18:
	addi r10, r10, 1
	bne r5, r10, .LBB189_16
.LBB189_19:
	add r8, r5, r0
	jal r0, .LBB189_21
.LBB189_20:
	add r8, r7, r0
.LBB189_21:
	bne r8, r7, .LBB189_39
.LBB189_22:
	addi r7, r0, 5
	blt r5, r7, .LBB189_26
.LBB189_23:
	addi r7, r6, 4
	addi r8, r5, -4
	addi r9, r0, 32
.LBB189_24:
	ldbu r10, r7+0
	bne r10, r9, .LBB189_39
.LBB189_25:
	addi r7, r7, 1
	addi r8, r8, -1
	bne r8, r0, .LBB189_24
.LBB189_26:
	bgtu r3, r1, .LBB189_37
.LBB189_27:
	slli r16, r3, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r17, r16, r1
	ldw r1, r17+0
	beq r1, r0, .LBB189_37
.LBB189_28:
	slli r14, r3, 8
	lui r15, %hi(fio_ufname)
	addi r15, r15, %lo(fio_ufname)
	bne r4, r0, .LBB189_30
.LBB189_29:
	add r1, r14, r15
	ldbu r1, r1+0
	beq r1, r0, .LBB189_40
.LBB189_30:
	beq r3, r0, .LBB189_33
.LBB189_31:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r16, r1
	ldw r3, r1+0
	beq r3, r0, .LBB189_33
.LBB189_32:
	ldw r11, r17+0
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
.LBB189_33:
	ldw r3, r17+0
	jal r31, fclose
	stw r17+0, r0
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r16, r1
	addi r3, r0, -1
	stw r1+0, r3
	beq r13, r0, .LBB189_36
.LBB189_34:
	add r3, r14, r15
	ldbu r1, r3+0
	beq r1, r0, .LBB189_36
.LBB189_35:
	jal r31, remove
.LBB189_36:
	add r1, r14, r15
	stb r1+0, r0
.LBB189_37:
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
.LBB189_38:
	add r13, r4, r0
	beq r4, r0, .LBB189_14
	jal r0, .LBB189_26
.LBB189_39:
	lui r4, %hi(.L.str.182)
	addi r4, r4, %lo(.L.str.182)
	addi r3, r0, 2
	jal r31, fio_die
.LBB189_40:
	lui r4, %hi(.L.str.183)
	addi r4, r4, %lo(.L.str.183)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end189:
	.size	fio_xclose, .Lfunc_end189-fio_xclose
                                        # -- End function
	.globl	f77_inquire                     # -- Begin function f77_inquire
	.p2align	2
	.type	f77_inquire,@function
f77_inquire:                            # @f77_inquire
# %bb.0:
	addi sp, sp, -324
	stw sp+0, lr
	stw sp+320, r11
	stw sp+316, r12
	stw sp+312, r13
	stw sp+308, r14
	stw sp+304, r15
	stw sp+300, r16
	stw sp+296, r17
	stw sp+292, r18
	stw sp+288, r19
	stw sp+284, r20
	stw sp+280, r21
	stw sp+276, r22
	stw sp+272, r23
	stw sp+268, r24
	stw sp+264, r25
	stw sp+260, r26
	add r11, r3, r0
	lui r1, %hi(fio_uend_init)
	ldbu r3, r1+%lo(fio_uend_init)
	bne r3, r0, .LBB190_4
.LBB190_1:
	addi r3, r0, -400
	lui r6, %hi(fio_uend+400)
	addi r6, r6, %lo(fio_uend+400)
	addi r7, r0, -1
.LBB190_2:
	add r8, r3, r6
	stw r8+0, r7
	addi r3, r3, 4
	bne r3, r0, .LBB190_2
.LBB190_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB190_4:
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
	lui r21, %hi(inq_direct)
	stw r21+%lo(inq_direct), r0
	lui r20, %hi(inq_unf)
	stw r20+%lo(inq_unf), r0
	lui r15, %hi(inq_recl)
	stw r15+%lo(inq_recl), r0
	lui r14, %hi(inq_nextrec)
	stw r14+%lo(inq_nextrec), r0
	lui r19, %hi(inq_bz)
	stw r19+%lo(inq_bz), r0
	lui r18, %hi(inq_action)
	stw r18+%lo(inq_action), r0
	lui r17, %hi(inq_posn)
	stw r17+%lo(inq_posn), r0
	lui r16, %hi(inq_delim)
	stw r16+%lo(inq_delim), r0
	beq r4, r0, .LBB190_21
.LBB190_5:
	addi r25, r0, 1
	blt r5, r25, .LBB190_21
.LBB190_6:
	addi r1, r0, 255
	slt r1, r5, r1
	sub r1, r0, r1
	xori r3, r5, 255
	and r1, r3, r1
	xori r12, r1, 255
	addi r13, sp, 4
	add r3, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r13, r12
	stb r1+0, r0
	addi r3, r12, -1
	addi r1, r0, 32
.LBB190_7:
	addi r4, sp, 4
	add r4, r4, r3
	ldbu r5, r4+0
	bne r5, r1, .LBB190_9
.LBB190_8:
	stb r4+0, r0
	addi r4, r3, -1
	addi r5, r3, 1
	add r3, r4, r0
	bgt r5, r25, .LBB190_7
.LBB190_9:
	lui r3, %hi(inq_name)
	addi r3, r3, %lo(inq_name)
	addi r12, sp, 4
	add r4, r12, r0
	jal r31, strcpy
	stw r24+%lo(inq_named), r25
	lui r4, %hi(.L.str.27)
	addi r4, r4, %lo(.L.str.27)
	add r3, r12, r0
	jal r31, fopen
	beq r1, r0, .LBB190_11
.LBB190_10:
	stb r26+%lo(inq_exist), r25
	add r3, r1, r0
	jal r31, fclose
.LBB190_11:
	lui r12, %hi(fio_ufname+256)
	addi r12, r12, %lo(fio_ufname+256)
	lui r13, %hi(fio_ufile+4)
	addi r13, r13, %lo(fio_ufile+4)
	addi r24, r0, 100
	jal r0, .LBB190_13
.LBB190_12:
	addi r25, r25, 1
	addi r12, r12, 256
	addi r13, r13, 4
	beq r25, r24, .LBB190_16
.LBB190_13:
	ldw r1, r13+0
	beq r1, r0, .LBB190_12
.LBB190_14:
	addi r4, sp, 4
	add r3, r12, r0
	jal r31, strcmp
	bne r1, r0, .LBB190_12
.LBB190_15:
	addi r1, r0, 1
	stb r22+%lo(inq_opened), r1
	stw r23+%lo(inq_unit), r25
.LBB190_16:
	ldbu r1, r22+%lo(inq_opened)
	beq r1, r0, .LBB190_26
.LBB190_17:
	ldw r3, r23+%lo(inq_unit)
	xor r3, r3, r11
	sub r1, r0, r1
	and r1, r3, r1
	xor r11, r11, r1
.LBB190_18:
	slli r1, r11, 2
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r4, r3+0
	stw r21+%lo(inq_direct), r4
	lui r3, %hi(fio_uunf)
	addi r3, r3, %lo(fio_uunf)
	add r3, r1, r3
	ldw r3, r3+0
	stw r20+%lo(inq_unf), r3
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r3, r1, r3
	ldw r3, r3+0
	stw r15+%lo(inq_recl), r3
	lui r5, %hi(fio_ubz)
	addi r5, r5, %lo(fio_ubz)
	add r5, r1, r5
	ldw r5, r5+0
	stw r19+%lo(inq_bz), r5
	lui r5, %hi(fio_uaction)
	addi r5, r5, %lo(fio_uaction)
	add r5, r1, r5
	ldw r5, r5+0
	stw r18+%lo(inq_action), r5
	lui r5, %hi(fio_uposn)
	addi r5, r5, %lo(fio_uposn)
	add r5, r1, r5
	ldw r5, r5+0
	stw r17+%lo(inq_posn), r5
	lui r5, %hi(fio_udelim)
	addi r5, r5, %lo(fio_udelim)
	add r5, r1, r5
	ldw r5, r5+0
	stw r16+%lo(inq_delim), r5
	beq r4, r0, .LBB190_26
.LBB190_19:
	addi r4, r0, 1
	blt r3, r4, .LBB190_26
.LBB190_20:
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r11, r1, r3
	ldw r3, r11+0
	jal r31, fflush
	ldw r3, r11+0
	jal r31, ftell
	ldw r3, r15+%lo(inq_recl)
	div r1, r1, r3
	addi r1, r1, 1
	stw r14+%lo(inq_nextrec), r1
	jal r0, .LBB190_26
.LBB190_21:
	addi r1, r0, 100
	bltu r11, r1, .LBB190_23
.LBB190_22:
	stb r26+%lo(inq_exist), r0
	jal r0, .LBB190_26
.LBB190_23:
	addi r1, r0, 1
	stb r26+%lo(inq_exist), r1
	stw r23+%lo(inq_unit), r11
	addi r3, r0, 6
	bgtu r11, r3, .LBB190_27
.LBB190_24:
	sll r4, r1, r11
	andi r4, r4, 97
	beq r4, r0, .LBB190_27
.LBB190_25:
	seq r3, r11, r3
	addi r4, r0, 5
	seq r4, r11, r4
	stb r22+%lo(inq_opened), r1
	lui r1, %hi(.L.str.30)
	addi r1, r1, %lo(.L.str.30)
	lui r5, %hi(.L.str.29)
	addi r5, r5, %lo(.L.str.29)
	xor r5, r5, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r1, r1, r3
	lui r3, %hi(.L.str.28)
	addi r3, r3, %lo(.L.str.28)
	xor r3, r3, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r4, r1, r3
	lui r3, %hi(inq_name)
	addi r3, r3, %lo(inq_name)
	jal r31, strcpy
	stw r24+%lo(inq_named), r0
.LBB190_26:
	add r1, r0, r0
	ldw r26, sp+260
	ldw r25, sp+264
	ldw r24, sp+268
	ldw r23, sp+272
	ldw r22, sp+276
	ldw r21, sp+280
	ldw r20, sp+284
	ldw r19, sp+288
	ldw r18, sp+292
	ldw r17, sp+296
	ldw r16, sp+300
	ldw r15, sp+304
	ldw r14, sp+308
	ldw r13, sp+312
	ldw r12, sp+316
	ldw r11, sp+320
	ldw lr, sp+0
	addi sp, sp, 324
	jalr r0, r31, 0
.LBB190_27:
	slli r3, r11, 2
	lui r4, %hi(fio_ufile)
	addi r4, r4, %lo(fio_ufile)
	add r3, r3, r4
	ldw r3, r3+0
	beq r3, r0, .LBB190_29
.LBB190_28:
	stb r22+%lo(inq_opened), r1
	slli r1, r11, 8
	lui r3, %hi(fio_ufname)
	addi r3, r3, %lo(fio_ufname)
	add r4, r1, r3
	add r3, r12, r0
	jal r31, strcpy
	ldbu r1, r12+0
	addi r3, r0, 0
	sne r1, r1, r3
	stw r24+%lo(inq_named), r1
	jal r0, .LBB190_18
.LBB190_29:
	stb r22+%lo(inq_opened), r0
	jal r0, .LBB190_26
.Lfunc_end190:
	.size	f77_inquire, .Lfunc_end190-f77_inquire
                                        # -- End function
	.globl	f77_inq                         # -- Begin function f77_inq
	.p2align	2
	.type	f77_inq,@function
f77_inq:                                # @f77_inq
# %bb.0:
	addi r1, r3, -1
	addi r3, r0, 20
	bgtu r1, r3, .LBB191_43
.LBB191_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r12, r5, r0
	add r11, r4, r0
	slli r1, r1, 2
	lui r3, %hi(.LJTI191_0)
	addi r3, r3, %lo(.LJTI191_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB191_2:
	lui r1, %hi(inq_exist)
	ldbu r1, r1+%lo(inq_exist)
	jal r0, .LBB191_41
.LBB191_3:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r4, r0, 2
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.35)
	addi r5, r5, %lo(.L.str.35)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_4:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_6
.LBB191_5:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_6:
	add r5, r3, r0
	bge r4, r1, .LBB191_5
.LBB191_7:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_5
.LBB191_8:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r14, r0, 1
	bne r1, r14, .LBB191_88
.LBB191_9:
	lui r1, %hi(inq_action)
	ldw r1, r1+%lo(inq_action)
	bne r1, r14, .LBB191_89
.LBB191_10:
	lui r13, %hi(.L.str.41)
	addi r13, r13, %lo(.L.str.41)
	jal r0, .LBB191_90
.LBB191_11:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r3, r0, 1
	bne r1, r3, .LBB191_42
.LBB191_12:
	lui r1, %hi(inq_direct)
	ldw r1, r1+%lo(inq_direct)
	beq r1, r0, .LBB191_42
.LBB191_13:
	lui r1, %hi(inq_recl)
	ldw r1, r1+%lo(inq_recl)
	jal r0, .LBB191_41
.LBB191_14:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r14, r0, 1
	bne r1, r14, .LBB191_42
.LBB191_15:
	lui r1, %hi(inq_named)
	ldw r1, r1+%lo(inq_named)
	beq r1, r0, .LBB191_42
.LBB191_16:
	lui r13, %hi(inq_name)
	addi r13, r13, %lo(inq_name)
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB191_42
.LBB191_17:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_19
.LBB191_18:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_19:
	add r5, r3, r0
	bge r4, r1, .LBB191_18
.LBB191_20:
	add r5, r4, r13
	ldbu r5, r5+0
	jal r0, .LBB191_18
.LBB191_21:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	addi r3, r0, 1
	bne r1, r3, .LBB191_42
.LBB191_22:
	lui r1, %hi(inq_direct)
	ldw r1, r1+%lo(inq_direct)
	beq r1, r0, .LBB191_42
.LBB191_23:
	lui r1, %hi(inq_nextrec)
	ldw r1, r1+%lo(inq_nextrec)
	jal r0, .LBB191_41
.LBB191_24:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_25:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_27
.LBB191_26:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_27:
	add r5, r3, r0
	bge r4, r1, .LBB191_26
.LBB191_28:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_26
.LBB191_29:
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
	jal r0, .LBB191_41
.LBB191_30:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r13, %hi(.L.str.31)
	addi r13, r13, %lo(.L.str.31)
	addi r14, r0, 1
	bne r1, r14, .LBB191_96
.LBB191_31:
	lui r1, %hi(inq_direct)
	ldw r1, r1+%lo(inq_direct)
	bne r1, r0, .LBB191_96
.LBB191_32:
	lui r1, %hi(inq_posn)
	ldw r1, r1+%lo(inq_posn)
	addi r3, r0, 2
	bne r1, r3, .LBB191_95
.LBB191_33:
	lui r13, %hi(.L.str.44)
	addi r13, r13, %lo(.L.str.44)
	jal r0, .LBB191_96
.LBB191_34:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_named)
	ldw r3, r3+%lo(inq_named)
	sub r1, r0, r1
	and r1, r3, r1
	jal r0, .LBB191_41
.LBB191_35:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.35)
	addi r5, r5, %lo(.L.str.35)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_36:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_38
.LBB191_37:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_38:
	add r5, r3, r0
	bge r4, r1, .LBB191_37
.LBB191_39:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_37
.LBB191_40:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
.LBB191_41:
	stw r11+0, r1
.LBB191_42:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB191_43:
	jalr r0, r31, 0
.LBB191_44:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r14, r0, 1
	seq r3, r3, r14
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.35)
	addi r5, r5, %lo(.L.str.35)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB191_42
.LBB191_45:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_47
.LBB191_46:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_47:
	add r5, r3, r0
	bge r4, r1, .LBB191_46
.LBB191_48:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_46
.LBB191_49:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.31)
	addi r4, r4, %lo(.L.str.31)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_50:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_52
.LBB191_51:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_52:
	add r5, r3, r0
	bge r4, r1, .LBB191_51
.LBB191_53:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_51
.LBB191_54:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	lui r5, %hi(.L.str.33)
	addi r5, r5, %lo(.L.str.33)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.31)
	addi r4, r4, %lo(.L.str.31)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_55:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_57
.LBB191_56:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_57:
	add r5, r3, r0
	bge r4, r1, .LBB191_56
.LBB191_58:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_56
.LBB191_59:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r5, %hi(inq_bz)
	ldw r5, r5+%lo(inq_bz)
	seq r4, r5, r4
	lui r5, %hi(.L.str.39)
	addi r5, r5, %lo(.L.str.39)
	lui r6, %hi(.L.str.40)
	addi r6, r6, %lo(.L.str.40)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.31)
	addi r5, r5, %lo(.L.str.31)
	xor r4, r4, r5
	sub r3, r0, r3
	and r3, r4, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r5, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_60:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_62
.LBB191_61:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_62:
	add r5, r3, r0
	bge r4, r1, .LBB191_61
.LBB191_63:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_61
.LBB191_64:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_direct)
	ldw r3, r3+%lo(inq_direct)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_65:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_67
.LBB191_66:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_67:
	add r5, r3, r0
	bge r4, r1, .LBB191_66
.LBB191_68:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_66
.LBB191_69:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_action)
	ldw r3, r3+%lo(inq_action)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	lui r5, %hi(.L.str.36)
	addi r5, r5, %lo(.L.str.36)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_70:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_72
.LBB191_71:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_72:
	add r5, r3, r0
	bge r4, r1, .LBB191_71
.LBB191_73:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_71
.LBB191_74:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	lui r5, %hi(.L.str.35)
	addi r5, r5, %lo(.L.str.35)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_75:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_77
.LBB191_76:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_77:
	add r5, r3, r0
	bge r4, r1, .LBB191_76
.LBB191_78:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_76
.LBB191_79:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r3, %hi(inq_unf)
	ldw r3, r3+%lo(inq_unf)
	addi r4, r0, 0
	seq r3, r3, r4
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.38)
	addi r5, r5, %lo(.L.str.38)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.31)
	addi r4, r4, %lo(.L.str.31)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r4, r1
	add r3, r13, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r12, r3, .LBB191_42
.LBB191_80:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_82
.LBB191_81:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_82:
	add r5, r3, r0
	bge r4, r1, .LBB191_81
.LBB191_83:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_81
.LBB191_84:
	lui r1, %hi(inq_opened)
	ldbu r1, r1+%lo(inq_opened)
	lui r13, %hi(.L.str.31)
	addi r13, r13, %lo(.L.str.31)
	addi r14, r0, 1
	bne r1, r14, .LBB191_102
.LBB191_85:
	lui r1, %hi(inq_unf)
	ldw r1, r1+%lo(inq_unf)
	bne r1, r0, .LBB191_102
.LBB191_86:
	lui r1, %hi(inq_delim)
	ldw r1, r1+%lo(inq_delim)
	addi r3, r0, 39
	bne r1, r3, .LBB191_101
.LBB191_87:
	lui r13, %hi(.L.str.47)
	addi r13, r13, %lo(.L.str.47)
	jal r0, .LBB191_102
.LBB191_88:
	lui r13, %hi(.L.str.31)
	addi r13, r13, %lo(.L.str.31)
	jal r0, .LBB191_90
.LBB191_89:
	addi r3, r0, 2
	seq r1, r1, r3
	lui r3, %hi(.L.str.43)
	addi r3, r3, %lo(.L.str.43)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB191_90:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB191_42
.LBB191_91:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_93
.LBB191_92:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_93:
	add r5, r3, r0
	bge r4, r1, .LBB191_92
.LBB191_94:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_92
.LBB191_95:
	seq r1, r1, r14
	lui r3, %hi(.L.str.46)
	addi r3, r3, %lo(.L.str.46)
	lui r4, %hi(.L.str.45)
	addi r4, r4, %lo(.L.str.45)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB191_96:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB191_42
.LBB191_97:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_99
.LBB191_98:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_99:
	add r5, r3, r0
	bge r4, r1, .LBB191_98
.LBB191_100:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_98
.LBB191_101:
	addi r3, r0, 34
	seq r1, r1, r3
	lui r3, %hi(.L.str.49)
	addi r3, r3, %lo(.L.str.49)
	lui r4, %hi(.L.str.48)
	addi r4, r4, %lo(.L.str.48)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
.LBB191_102:
	add r3, r13, r0
	jal r31, strlen
	blt r12, r14, .LBB191_42
.LBB191_103:
	addi r3, r0, 32
	add r4, r0, r0
	jal r0, .LBB191_105
.LBB191_104:
	add r6, r11, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r12, r4, .LBB191_42
.LBB191_105:
	add r5, r3, r0
	bge r4, r1, .LBB191_104
.LBB191_106:
	add r5, r13, r4
	ldbu r5, r5+0
	jal r0, .LBB191_104
.Lfunc_end191:
	.size	f77_inq, .Lfunc_end191-f77_inq
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI191_0,@object
.LJTI191_0:
	.word	.LBB191_2
	.word	.LBB191_40
	.word	.LBB191_29
	.word	.LBB191_34
	.word	.LBB191_14
	.word	.LBB191_54
	.word	.LBB191_64
	.word	.LBB191_35
	.word	.LBB191_79
	.word	.LBB191_24
	.word	.LBB191_74
	.word	.LBB191_11
	.word	.LBB191_21
	.word	.LBB191_59
	.word	.LBB191_8
	.word	.LBB191_30
	.word	.LBB191_3
	.word	.LBB191_44
	.word	.LBB191_69
	.word	.LBB191_84
	.word	.LBB191_49
	.size	.LJTI191_0, 84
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
	bne r4, r0, .LBB192_4
.LBB192_1:
	addi r7, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
	add r6, r0, r0
.LBB192_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB192_2
.LBB192_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB192_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB192_8
.LBB192_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB192_7
.LBB192_6:
	add r3, r11, r0
	jal r31, fio_xrewind
.LBB192_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB192_9
.LBB192_8:
	jal r31, fio_xrewind
.LBB192_9:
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
.Lfunc_end192:
	.size	f77_rewind, .Lfunc_end192-f77_rewind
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
	addi r3, r0, 99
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
	bne r3, r0, .LBB193_4
.LBB193_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB193_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB193_2
.LBB193_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB193_4:
	addi r1, r11, -100
	addi r3, r0, -99
	bltu r1, r3, .LBB193_9
.LBB193_5:
	addi r1, r11, -5
	addi r3, r0, 1
	bleu r1, r3, .LBB193_9
.LBB193_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, fio_resolve
	add r12, r1, r0
	slli r13, r11, 2
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r13, r1
	ldw r3, r1+0
	beq r3, r0, .LBB193_8
.LBB193_7:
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
.LBB193_8:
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
.LBB193_9:
	lui r4, %hi(.L.str.184)
	addi r4, r4, %lo(.L.str.184)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.Lfunc_end193:
	.size	fio_xrewind, .Lfunc_end193-fio_xrewind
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
	bne r4, r0, .LBB194_4
.LBB194_1:
	addi r7, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
	add r6, r0, r0
.LBB194_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB194_2
.LBB194_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB194_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB194_8
.LBB194_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB194_7
.LBB194_6:
	add r3, r11, r0
	jal r31, fio_xbackspace
.LBB194_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB194_9
.LBB194_8:
	jal r31, fio_xbackspace
.LBB194_9:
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
.Lfunc_end194:
	.size	f77_backspace, .Lfunc_end194-f77_backspace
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
	addi r4, r0, 99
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
	bne r4, r0, .LBB195_4
.LBB195_1:
	addi r4, r0, -400
	lui r5, %hi(fio_uend+400)
	addi r5, r5, %lo(fio_uend+400)
	addi r6, r0, -1
.LBB195_2:
	add r7, r4, r5
	stw r7+0, r6
	addi r4, r4, 4
	bne r4, r0, .LBB195_2
.LBB195_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB195_4:
	addi r1, r3, -100
	addi r4, r0, -99
	bltu r1, r4, .LBB195_10
.LBB195_5:
	addi r1, r3, -5
	addi r4, r0, 2
	bltu r1, r4, .LBB195_10
.LBB195_6:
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
	beq r3, r0, .LBB195_8
.LBB195_7:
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
.LBB195_8:
	add r3, r11, r0
	jal r31, fflush
	add r3, r11, r0
	jal r31, ftell
	lui r3, %hi(fio_uaeof)
	addi r3, r3, %lo(fio_uaeof)
	add r3, r14, r3
	ldw r4, r3+0
	beq r4, r0, .LBB195_11
.LBB195_9:
	stw r3+0, r0
.LBB195_10:
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB195_11:
	blt r1, r12, .LBB195_10
.LBB195_12:
	lui r3, %hi(fio_uunf)
	addi r3, r3, %lo(fio_uunf)
	add r3, r14, r3
	ldw r3, r3+0
	beq r3, r0, .LBB195_16
.LBB195_13:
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
	bne r1, r12, .LBB195_15
.LBB195_14:
	ldw r1, sp+4
	sub r1, r13, r1
	addi r4, r1, -8
.LBB195_15:
	add r3, r11, r0
	add r5, r0, r0
	jal r31, fseek
	jal r0, .LBB195_10
.LBB195_16:
	addi r13, r1, -1
	addi r15, r0, 10
.LBB195_17:
	blt r13, r12, .LBB195_19
.LBB195_18:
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
	bne r1, r15, .LBB195_17
	jal r0, .LBB195_20
.LBB195_19:
	add r13, r0, r0
.LBB195_20:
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
.Lfunc_end195:
	.size	fio_xbackspace, .Lfunc_end195-fio_xbackspace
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
	bne r4, r0, .LBB196_4
.LBB196_1:
	addi r7, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
	add r6, r0, r0
.LBB196_2:
	add r8, r7, r4
	stw r8+0, r5
	addi r8, r7, 4
	add r7, r8, r0
	bne r8, r6, .LBB196_2
.LBB196_3:
	addi r4, r0, 1
	stb r1+%lo(fio_uend_init), r4
.LBB196_4:
	ldw r15, r13+%lo(fio_flags)
	ldw r16, r14+%lo(fio_stat)
	ldbu r17, r12+%lo(fio_in_guard)
	lui r1, %hi(fio_flags_next)
	ldw r4, r1+%lo(fio_flags_next)
	stw r13+%lo(fio_flags), r4
	stw r1+%lo(fio_flags_next), r0
	stw r14+%lo(fio_stat), r0
	stb r12+%lo(fio_in_guard), r0
	beq r4, r0, .LBB196_8
.LBB196_5:
	add r11, r3, r0
	addi r1, r0, 1
	stb r12+%lo(fio_in_guard), r1
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	jal r31, setjmp
	bne r1, r0, .LBB196_7
.LBB196_6:
	add r3, r11, r0
	jal r31, fio_xendfile
.LBB196_7:
	stb r12+%lo(fio_in_guard), r0
	jal r0, .LBB196_9
.LBB196_8:
	jal r31, fio_xendfile
.LBB196_9:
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
.Lfunc_end196:
	.size	f77_endfile, .Lfunc_end196-f77_endfile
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
	bne r3, r0, .LBB197_4
.LBB197_1:
	addi r3, r0, -400
	lui r4, %hi(fio_uend+400)
	addi r4, r4, %lo(fio_uend+400)
	addi r5, r0, -1
.LBB197_2:
	add r6, r3, r4
	stw r6+0, r5
	addi r3, r3, 4
	bne r3, r0, .LBB197_2
.LBB197_3:
	addi r3, r0, 1
	stb r1+%lo(fio_uend_init), r3
.LBB197_4:
	addi r12, r0, 1
	add r3, r13, r0
	add r4, r12, r0
	jal r31, fio_resolve
	add r11, r1, r0
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r11, r1, .LBB197_14
.LBB197_5:
	lui r1, %hi(stderr)
	ldw r1, r1+%lo(stderr)
	beq r11, r1, .LBB197_14
.LBB197_6:
	addi r1, r13, -1
	addi r3, r0, 98
	bgtu r1, r3, .LBB197_15
.LBB197_7:
	slli r14, r13, 2
	lui r1, %hi(fio_ufile)
	addi r1, r1, %lo(fio_ufile)
	add r1, r14, r1
	ldw r1, r1+0
	beq r1, r0, .LBB197_10
.LBB197_8:
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r14, r1
	ldw r1, r1+0
	bne r1, r0, .LBB197_10
.LBB197_9:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	stw r1+0, r12
.LBB197_10:
	addi r1, r13, -100
	addi r3, r0, -99
	bltu r1, r3, .LBB197_13
.LBB197_11:
	lui r1, %hi(fio_uwrote)
	addi r1, r1, %lo(fio_uwrote)
	add r1, r14, r1
	ldw r3, r1+0
	beq r3, r0, .LBB197_13
.LBB197_12:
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
.LBB197_13:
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
.LBB197_14:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB197_15:
	addi r1, r13, -100
	addi r3, r0, -99
	bltu r1, r3, .LBB197_18
.LBB197_16:
	slli r1, r13, 2
	lui r3, %hi(fio_uwrote)
	addi r3, r3, %lo(fio_uwrote)
	add r1, r1, r3
	ldw r3, r1+0
	beq r3, r0, .LBB197_18
.LBB197_17:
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
.LBB197_18:
	add r3, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fflush
.Lfunc_end197:
	.size	fio_xendfile, .Lfunc_end197-fio_xendfile
                                        # -- End function
	.p2align	2                               # -- Begin function fio_die
	.type	fio_die,@function
fio_die:                                # @fio_die
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	add r11, r4, r0
	stw sp+36, r10
	stw sp+32, r9
	stw sp+28, r8
	stw sp+24, r7
	stw sp+20, r6
	stw sp+16, r5
	lui r1, %hi(fio_flags)
	ldw r1, r1+%lo(fio_flags)
	addi r4, r0, 1
	seq r4, r3, r4
	sub r4, r0, r4
	andi r4, r4, 3
	xori r4, r4, 6
	and r1, r1, r4
	beq r1, r0, .LBB198_2
.LBB198_1:
	lui r1, %hi(fio_stat)
	stw r1+%lo(fio_stat), r3
	lui r3, %hi(fio_jb)
	addi r3, r3, %lo(fio_jb)
	addi r4, r0, 1
	jal r31, longjmp
.LBB198_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	addi r1, sp, 16
	stw sp+4, r1
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	lui r4, %hi(.L.str.55)
	addi r4, r4, %lo(.L.str.55)
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	ldw r5, sp+4
	add r4, r11, r0
	jal r31, vfprintf
	ldw r4, r12+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end198:
	.size	fio_die, .Lfunc_end198-fio_die
                                        # -- End function
	.p2align	2                               # -- Begin function fio_resolve
	.type	fio_resolve,@function
fio_resolve:                            # @fio_resolve
# %bb.0:
	addi sp, sp, -272
	stw sp+0, lr
	stw sp+268, r11
	stw sp+264, r12
	stw sp+260, r13
	add r11, r3, r0
	addi r1, r0, 99
	bgtu r3, r1, .LBB199_2
.LBB199_1:
	slli r1, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r1, r1, r3
	ldw r1, r1+0
	bne r1, r0, .LBB199_18
.LBB199_2:
	beq r4, r0, .LBB199_7
.LBB199_3:
	beq r11, r0, .LBB199_17
.LBB199_4:
	addi r1, r0, 5
	beq r11, r1, .LBB199_6
.LBB199_5:
	addi r1, r0, 6
	bne r11, r1, .LBB199_10
.LBB199_6:
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	jal r0, .LBB199_18
.LBB199_7:
	addi r1, r0, 5
	beq r11, r1, .LBB199_9
.LBB199_8:
	bne r11, r0, .LBB199_10
.LBB199_9:
	lui r1, %hi(stdin)
	ldw r1, r1+%lo(stdin)
	jal r0, .LBB199_18
.LBB199_10:
	add r13, r4, r0
	addi r1, r11, -1
	addi r3, r0, 98
	bgtu r1, r3, .LBB199_19
.LBB199_11:
	lui r5, %hi(.L.str.56)
	addi r5, r5, %lo(.L.str.56)
	addi r12, sp, 4
	addi r4, r0, 256
	add r3, r12, r0
	add r6, r11, r0
	jal r31, snprintf
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	add r3, r12, r0
	jal r31, fopen
	bne r1, r0, .LBB199_13
.LBB199_12:
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	addi r3, sp, 4
	jal r31, fopen
.LBB199_13:
	beq r1, r0, .LBB199_19
.LBB199_14:
	slli r12, r11, 2
	lui r3, %hi(fio_ufile)
	addi r3, r3, %lo(fio_ufile)
	add r3, r12, r3
	add r13, r1, r0
	stw r3+0, r1
	slli r1, r11, 8
	lui r3, %hi(fio_ufname)
	addi r3, r3, %lo(fio_ufname)
	add r3, r1, r3
	addi r4, sp, 4
	jal r31, strcpy
	lui r1, %hi(fio_exit_set.done)
	ldbu r3, r1+%lo(fio_exit_set.done)
	bne r3, r0, .LBB199_16
.LBB199_15:
	addi r3, r0, 1
	stb r1+%lo(fio_exit_set.done), r3
	lui r3, %hi(fio_at_exit)
	addi r3, r3, %lo(fio_at_exit)
	jal r31, atexit
.LBB199_16:
	lui r1, %hi(fio_uend)
	addi r1, r1, %lo(fio_uend)
	add r1, r12, r1
	addi r3, r0, -1
	stw r1+0, r3
	lui r1, %hi(fio_uform)
	addi r1, r1, %lo(fio_uform)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_uaction)
	addi r1, r1, %lo(fio_uaction)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_uposn)
	addi r1, r1, %lo(fio_uposn)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_udelim)
	addi r1, r1, %lo(fio_udelim)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_udirect)
	addi r1, r1, %lo(fio_udirect)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_uunf)
	addi r1, r1, %lo(fio_uunf)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_urecl)
	addi r1, r1, %lo(fio_urecl)
	add r1, r12, r1
	stw r1+0, r0
	lui r1, %hi(fio_ubz)
	addi r1, r1, %lo(fio_ubz)
	add r1, r12, r1
	stw r1+0, r0
	add r1, r13, r0
	jal r0, .LBB199_18
.LBB199_17:
	lui r1, %hi(stderr)
	ldw r1, r1+%lo(stderr)
.LBB199_18:
	ldw r13, sp+260
	ldw r12, sp+264
	ldw r11, sp+268
	ldw lr, sp+0
	addi sp, sp, 272
	jalr r0, r31, 0
.LBB199_19:
	addi r1, r0, 0
	seq r1, r13, r1
	lui r3, %hi(.L.str.42)
	addi r3, r3, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r6, r3, r1
	lui r4, %hi(.L.str.59)
	addi r4, r4, %lo(.L.str.59)
	addi r3, r0, 2
	add r5, r11, r0
	jal r31, fio_die
.Lfunc_end199:
	.size	fio_resolve, .Lfunc_end199-fio_resolve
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
	addi r15, r0, 400
	lui r16, %hi(fio_uwrote)
	addi r16, r16, %lo(fio_uwrote)
	jal r0, .LBB200_2
.LBB200_1:
	addi r13, r13, 4
	beq r13, r15, .LBB200_5
.LBB200_2:
	add r1, r13, r14
	ldw r11, r1+0
	beq r11, r0, .LBB200_1
.LBB200_3:
	add r1, r13, r16
	ldw r3, r1+0
	beq r3, r0, .LBB200_1
.LBB200_4:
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
	jal r0, .LBB200_1
.LBB200_5:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end200:
	.size	fio_at_exit, .Lfunc_end200-fio_at_exit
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
	beq r3, r15, .LBB201_200
.LBB201_1:
	add r12, r4, r0
	add r11, r3, r0
	lui r10, %hi(fio_ftext)
	addi r5, r0, -1
	stw r10+%lo(fio_ftext), r5
	addi r19, r0, 32
	add r3, r0, r0
	jal r0, .LBB201_3
.LBB201_2:
	ldbu r4, r1+0
	addi r3, r20, 1
	bne r4, r19, .LBB201_5
.LBB201_3:
	add r20, r3, r0
	add r1, r11, r3
	blt r12, r0, .LBB201_2
.LBB201_4:
	bltu r20, r12, .LBB201_2
.LBB201_5:
	lui r13, %hi(.L.str.69)
	addi r13, r13, %lo(.L.str.69)
	lui r14, %hi(fio_fmt_why)
	blt r12, r0, .LBB201_7
.LBB201_6:
	bgeu r20, r12, .LBB201_203
.LBB201_7:
	ldbu r1, r1+0
	addi r9, r0, 40
	bne r1, r9, .LBB201_203
.LBB201_8:
	stw sp+24, r5
	lui r21, 4
	addi fp, r21, -2
	lui r23, %hi(.L.str.70)
	addi r23, r23, %lo(.L.str.70)
	addi r1, r0, 1
	stw sp+28, r1
	slli r1, r1, 2
	lui r18, %hi(.LJTI201_1)
	addi r18, r18, %lo(.LJTI201_1)
	add r24, r18, r1
	addi r27, r0, 39
	addi lr, r0, 246
	addi r13, r0, 64
	lui r1, %hi(.L.str.76)
	addi r1, r1, %lo(.L.str.76)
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
.LBB201_9:
	blt r12, r0, .LBB201_13
.LBB201_10:
	add r16, r0, r0
	bltu r20, r12, .LBB201_13
.LBB201_11:
	blt r22, fp, .LBB201_14
.LBB201_12:
	stw r14+%lo(fio_fmt_why), r23
	ldw r1, r24+0
	jalr r0, r1, 0
.LBB201_13:
	add r1, r11, r20
	ldbu r16, r1+0
	bge r22, fp, .LBB201_12
.LBB201_14:
	andi r28, r16, 255
	bgtu r28, r27, .LBB201_38
.LBB201_15:
	slli r1, r28, 2
	lui r3, %hi(.LJTI201_0)
	addi r3, r3, %lo(.LJTI201_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_16:
	add r1, r22, r0
	add r5, r27, r0
	jal r0, .LBB201_18
.LBB201_17:
	ldbu r5, r4+0
	add r1, r22, r0
.LBB201_18:
	add r3, r20, r0
.LBB201_19:
	add r4, r1, r15
	stb r4+0, r5
	addi r20, r3, 1
	blt r12, r0, .LBB201_21
.LBB201_20:
	add r4, r0, r0
	bgeu r20, r12, .LBB201_22
.LBB201_21:
	add r4, r11, r20
	ldbu r4, r4+0
.LBB201_22:
	addi r22, r1, 1
	andi r4, r4, 255
	beq r4, r0, .LBB201_35
.LBB201_23:
	addi r5, r21, -4
	bge r1, r5, .LBB201_35
.LBB201_24:
	bne r4, r28, .LBB201_29
.LBB201_25:
	addi r20, r3, 2
	blt r12, r0, .LBB201_27
.LBB201_26:
	add r3, r0, r0
	bgeu r20, r12, .LBB201_28
.LBB201_27:
	add r3, r11, r20
	ldbu r3, r3+0
.LBB201_28:
	andi r3, r3, 255
	bne r3, r28, .LBB201_46
.LBB201_29:
	add r4, r11, r20
	blt r12, r0, .LBB201_31
.LBB201_30:
	bgeu r20, r12, .LBB201_33
.LBB201_31:
	ldbu r5, r4+0
	addi r3, r0, 39
	bne r5, r3, .LBB201_33
.LBB201_32:
	addi r22, r1, 2
	add r1, r1, r17
	stb r1+0, r3
.LBB201_33:
	blt r12, r0, .LBB201_17
.LBB201_34:
	add r1, r22, r0
	add r5, r0, r0
	add r3, r20, r0
	bgeu r20, r12, .LBB201_19
	jal r0, .LBB201_17
.LBB201_35:
	lui r1, %hi(.L.str.72)
	addi r1, r1, %lo(.L.str.72)
	stw r14+%lo(fio_fmt_why), r1
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_36:
	addi r20, r20, 1
	addi r1, r0, 5
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_37:
	lui r1, %hi(.L.str.71)
	addi r1, r1, %lo(.L.str.71)
	stw r14+%lo(fio_fmt_why), r1
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_38:
	addi r1, r16, -58
	andi r1, r1, 255
	bltu r1, lr, .LBB201_49
.LBB201_39:
	beq r22, r0, .LBB201_47
.LBB201_40:
	ldw r3, r10+%lo(fio_ftext)
	add r1, r0, r0
	beq r22, r3, .LBB201_48
.LBB201_41:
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
	blt r22, r3, .LBB201_43
.LBB201_42:
	lui r1, %hi(fio_fbuf-2)
	addi r1, r1, %lo(fio_fbuf-2)
	add r1, r22, r1
	ldbu r3, r1+0
	add r13, r8, r0
	jal r31, toupper
	add r8, r13, r0
	addi r3, r0, 66
	sne r1, r1, r3
.LBB201_43:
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
	bgtu r3, r4, .LBB201_88
.LBB201_44:
	addi r5, r0, 1
	sll r6, r5, r3
	lui r7, 165
	addi r7, r7, -1669
	and r6, r6, r7
	beq r6, r0, .LBB201_87
.LBB201_45:
	add r1, r5, r0
	jal r0, .LBB201_48
.LBB201_46:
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
.LBB201_47:
	add r1, r0, r0
.LBB201_48:
	beq r1, r0, .LBB201_57
.LBB201_49:
	addi r1, r22, 1
	add r3, r22, r15
	stb r3+0, r16
	addi r20, r20, 1
	bne r28, r9, .LBB201_53
.LBB201_50:
	addi r3, r26, 1
	blt r26, r13, .LBB201_52
.LBB201_51:
	ldw r4, sp+8
	stw r14+%lo(fio_fmt_why), r4
	ldw r4, r24+0
	add r22, r1, r0
	add r26, r3, r0
	jalr r0, r4, 0
.LBB201_52:
	add r26, r3, r0
.LBB201_53:
	bne r28, r25, .LBB201_55
.LBB201_54:
	addi r26, r26, -1
	ldw r3, sp+32
	seq r3, r26, r3
	sub r3, r0, r3
	andi r5, r3, 4
	add r22, r1, r0
	jal r0, .LBB201_56
.LBB201_55:
	add r22, r1, r0
	add r5, r0, r0
.LBB201_56:
	slli r1, r5, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_57:
	add r1, r20, r0
	add r4, r0, r0
	jal r0, .LBB201_61
.LBB201_58:
	ldbu r6, r3+0
.LBB201_59:
	addi r3, r0, 10
	mul r3, r4, r3
	add r3, r3, r5
	addi r4, r3, -48
	addi r3, r22, 1
	add r5, r22, r15
	stb r5+0, r6
	add r22, r3, r0
.LBB201_60:
	addi r1, r1, 1
.LBB201_61:
	add r3, r11, r1
	blt r12, r0, .LBB201_63
.LBB201_62:
	bgeu r1, r12, .LBB201_64
.LBB201_63:
	ldbu r5, r3+0
	addi r5, r5, -58
	andi r5, r5, 255
	addi r6, r0, 245
	bgtu r5, r6, .LBB201_67
.LBB201_64:
	blt r12, r0, .LBB201_66
.LBB201_65:
	bgeu r1, r12, .LBB201_76
.LBB201_66:
	ldbu r5, r3+0
	bne r5, r19, .LBB201_76
.LBB201_67:
	blt r12, r0, .LBB201_69
.LBB201_68:
	bgeu r1, r12, .LBB201_70
.LBB201_69:
	ldbu r5, r3+0
	beq r5, r19, .LBB201_60
.LBB201_70:
	bge r22, fp, .LBB201_86
.LBB201_71:
	blt r12, r0, .LBB201_73
.LBB201_72:
	add r5, r0, r0
	bgeu r1, r12, .LBB201_74
.LBB201_73:
	ldbu r5, r3+0
.LBB201_74:
	blt r12, r0, .LBB201_58
.LBB201_75:
	add r6, r0, r0
	bgeu r1, r12, .LBB201_59
	jal r0, .LBB201_58
.LBB201_76:
	blt r12, r0, .LBB201_78
.LBB201_77:
	bgeu r1, r12, .LBB201_79
.LBB201_78:
	ldbu r5, r3+0
	addi r6, r0, 72
	beq r5, r6, .LBB201_82
.LBB201_79:
	addi r5, r0, 5
	blt r12, r0, .LBB201_81
.LBB201_80:
	bgeu r1, r12, .LBB201_85
.LBB201_81:
	ldbu r6, r3+0
	addi r7, r0, 104
	bne r6, r7, .LBB201_85
.LBB201_82:
	beq r4, r0, .LBB201_89
.LBB201_83:
	add r5, r4, r22
	addi r6, r21, -2
	blt r5, r6, .LBB201_90
.LBB201_84:
	lui r3, %hi(.L.str.73)
	addi r3, r3, %lo(.L.str.73)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	jalr r0, r3, 0
.LBB201_85:
	add r20, r1, r0
	jal r0, .LBB201_56
.LBB201_86:
	lui r3, %hi(.L.str.73)
	addi r3, r3, %lo(.L.str.73)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	add r22, fp, r0
	jalr r0, r3, 0
.LBB201_87:
	beq r3, r4, .LBB201_48
.LBB201_88:
	addi r1, r0, 46
	seq r1, r8, r1
	jal r0, .LBB201_48
.LBB201_89:
	lui r3, %hi(.L.str.74)
	addi r3, r3, %lo(.L.str.74)
	stw r14+%lo(fio_fmt_why), r3
	addi r3, r0, 1
	slli r3, r3, 2
	add r3, r18, r3
	ldw r3, r3+0
	add r20, r1, r0
	jalr r0, r3, 0
.LBB201_90:
	blt r12, r0, .LBB201_92
.LBB201_91:
	add r5, r0, r0
	bgeu r1, r12, .LBB201_93
.LBB201_92:
	ldbu r5, r3+0
.LBB201_93:
	add r6, r22, r15
	stb r6+0, r5
	addi r22, r22, 1
	addi r5, r0, 1
	blt r4, r5, .LBB201_103
.LBB201_94:
	addi r6, r4, 1
	add r4, r0, r0
	jal r0, .LBB201_97
.LBB201_95:
	ldbu r8, r7+1
.LBB201_96:
	add r7, r22, r4
	add r7, r7, r15
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	ble r6, r5, .LBB201_104
.LBB201_97:
	add r7, r1, r4
	addi r20, r7, 1
	blt r12, r0, .LBB201_99
.LBB201_98:
	bgeu r20, r12, .LBB201_102
.LBB201_99:
	add r7, r3, r4
	ldbu r8, r7+1
	beq r8, r0, .LBB201_102
.LBB201_100:
	blt r12, r0, .LBB201_95
.LBB201_101:
	add r8, r0, r0
	bgeu r20, r12, .LBB201_96
	jal r0, .LBB201_95
.LBB201_102:
	lui r1, %hi(.L.str.75)
	addi r1, r1, %lo(.L.str.75)
	stw r14+%lo(fio_fmt_why), r1
	add r22, r22, r4
	addi r1, r0, 1
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_103:
	addi r20, r1, 1
	jal r0, .LBB201_105
.LBB201_104:
	add r1, r1, r4
	addi r20, r1, 1
	add r22, r22, r4
.LBB201_105:
	stw r10+%lo(fio_ftext), r22
	addi r1, r0, 5
	slli r1, r1, 2
	add r1, r18, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB201_106:
	add r1, r22, r15
	stb r1+0, r0
	addi r13, r0, 1
	addi r18, r0, 58
	addi r19, r0, -10
	addi r20, r0, 9
	addi r21, r0, 10
	addi r23, r0, 72
	lui r1, %hi(.L.str.78)
	addi r1, r1, %lo(.L.str.78)
	stw sp+16, r1
	lui r1, %hi(.L.str.79)
	addi r1, r1, %lo(.L.str.79)
	stw sp+12, r1
	addi r25, r0, 80
	addi r26, r0, 50
	lui r27, %hi(.LJTI201_4)
	addi r27, r27, %lo(.LJTI201_4)
	addi r1, r0, -4
	stw sp+20, r1
	addi fp, r0, 68
	addi r1, r0, 69
	stw sp+36, r1
	addi r1, r0, 83
	stw sp+32, r1
	addi r1, r0, 78
	stw sp+28, r1
	jal r0, .LBB201_108
.LBB201_107:
	addi r13, r28, 2
.LBB201_108:
	ldw r24, sp+24
	jal r0, .LBB201_110
.LBB201_109:
	addi r13, r13, 1
.LBB201_110:
	add r1, r13, r15
	ldbu r1, r1+0
	bgtu r1, r18, .LBB201_122
.LBB201_111:
	slli r3, r1, 2
	lui r4, %hi(.LJTI201_2)
	addi r4, r4, %lo(.LJTI201_2)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB201_112:
	addi r28, r13, 1
	add r1, r13, r17
	ldb r1, r1+0
	addi r3, r1, -58
	bgeu r3, r19, .LBB201_118
.LBB201_113:
	addi r16, r0, -1
	jal r0, .LBB201_120
.LBB201_114:
	addi r13, r13, 1
.LBB201_115:
	add r1, r13, r0
	add r3, r13, r15
	ldbu r4, r3+0
	addi r13, r13, 1
	addi r3, r0, 39
	bne r4, r3, .LBB201_115
.LBB201_116:
	add r4, r13, r15
	ldbu r4, r4+0
	bne r4, r3, .LBB201_110
.LBB201_117:
	addi r13, r1, 2
	jal r0, .LBB201_115
.LBB201_118:
	add r16, r0, r0
	addi r1, r1, -48
	bgtu r1, r20, .LBB201_120
.LBB201_119:
	add r3, r28, r0
	mul r4, r16, r21
	add r16, r4, r1
	addi r28, r28, 1
	add r1, r3, r17
	ldb r1, r1+0
	addi r1, r1, -48
	bltu r1, r21, .LBB201_119
.LBB201_120:
	lui r13, %hi(.L.str.77)
	addi r13, r13, %lo(.L.str.77)
	blt r16, r0, .LBB201_203
.LBB201_121:
	add r1, r28, r15
	ldbu r3, r1+0
	jal r31, toupper
	beq r1, r25, .LBB201_128
	jal r0, .LBB201_203
.LBB201_122:
	slli r1, r1, 24
	srai r1, r1, 24
	addi r3, r1, -58
	bgeu r3, r19, .LBB201_124
.LBB201_123:
	add r28, r13, r0
	add r16, r24, r0
	jal r0, .LBB201_128
.LBB201_124:
	addi r1, r1, -48
	bleu r1, r20, .LBB201_126
.LBB201_125:
	add r28, r13, r0
	add r16, r0, r0
	jal r0, .LBB201_128
.LBB201_126:
	add r16, r0, r0
	add r28, r13, r0
.LBB201_127:
	add r3, r28, r0
	mul r4, r16, r21
	add r16, r4, r1
	addi r28, r28, 1
	add r1, r3, r17
	ldb r1, r1+0
	addi r1, r1, -48
	bltu r1, r21, .LBB201_127
.LBB201_128:
	add r13, r28, r15
	ldbu r3, r13+0
	jal r31, toupper
	bne r1, r23, .LBB201_131
.LBB201_129:
	blt r16, r0, .LBB201_202
.LBB201_130:
	add r1, r28, r16
	addi r13, r1, 1
	jal r0, .LBB201_110
.LBB201_131:
	bne r16, r0, .LBB201_133
.LBB201_132:
	bne r1, r25, .LBB201_201
.LBB201_133:
	blt r16, r0, .LBB201_137
.LBB201_134:
	addi r3, r1, -40
	bgtu r3, r26, .LBB201_157
.LBB201_135:
	slli r3, r3, 2
	add r3, r27, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB201_136:
	addi r13, r28, 1
	jal r0, .LBB201_110
.LBB201_137:
	addi r3, r1, -65
	addi r4, r0, 25
	bgtu r3, r4, .LBB201_157
.LBB201_138:
	slli r3, r3, 2
	lui r4, %hi(.LJTI201_3)
	addi r4, r4, %lo(.LJTI201_3)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB201_139:
	addi r13, r28, 1
	add r3, r28, r17
	ldb r3, r3+0
	addi r3, r3, -58
	bltu r3, r19, .LBB201_141
.LBB201_140:
	add r3, r13, r0
	addi r13, r13, 1
	add r3, r3, r17
	ldb r3, r3+0
	addi r3, r3, -58
	addi r4, r0, -11
	bgtu r3, r4, .LBB201_140
.LBB201_141:
	addi r3, r0, 65
	beq r1, r3, .LBB201_110
.LBB201_142:
	add r1, r13, r15
	ldbu r1, r1+0
	addi r3, r0, 46
	bne r1, r3, .LBB201_110
.LBB201_143:
	addi r1, r13, 1
	add r3, r13, r17
	ldb r3, r3+0
	addi r3, r3, -58
	add r13, r1, r0
	bltu r3, r19, .LBB201_110
.LBB201_144:
	add r13, r1, r0
.LBB201_145:
	add r1, r13, r0
	addi r13, r13, 1
	add r1, r1, r17
	ldb r1, r1+0
	addi r1, r1, -58
	bgeu r1, r19, .LBB201_145
	jal r0, .LBB201_110
.LBB201_146:
	addi r13, r28, 1
	jal r0, .LBB201_110
.LBB201_147:
	add r1, r28, r17
	ldbu r3, r1+0
	jal r31, toupper
	ldw r3, sp+32
	beq r1, r3, .LBB201_149
.LBB201_148:
	addi r13, r28, 1
	bne r1, r25, .LBB201_110
.LBB201_149:
	addi r13, r28, 2
	jal r0, .LBB201_110
.LBB201_150:
	add r1, r28, r17
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r0, 82
	beq r1, r3, .LBB201_152
.LBB201_151:
	addi r3, r0, 76
	bne r1, r3, .LBB201_168
.LBB201_152:
	addi r13, r28, 2
	jal r0, .LBB201_169
.LBB201_153:
	add r24, r1, r0
	add r22, r28, r17
	ldbu r3, r22+0
	jal r31, toupper
	ldw r3, sp+28
	beq r1, r3, .LBB201_107
.LBB201_154:
	ldbu r3, r22+0
	jal r31, toupper
	addi r3, r0, 90
	beq r1, r3, .LBB201_107
.LBB201_155:
	add r1, r24, r0
	addi r3, r24, -65
	addi r4, r0, 25
	ldw r24, sp+24
	bgtu r3, r4, .LBB201_157
.LBB201_156:
	addi r4, r0, 1
	sll r3, r4, r3
	lui r4, 8196
	addi r4, r4, 3
	and r3, r3, r4
	bne r3, r0, .LBB201_139
.LBB201_157:
	ldw r3, sp+20
	and r3, r1, r3
	beq r3, fp, .LBB201_160
.LBB201_158:
	addi r3, r0, 76
	beq r1, r3, .LBB201_160
.LBB201_159:
	addi r3, r0, 73
	bne r1, r3, .LBB201_220
.LBB201_160:
	addi r16, r28, 1
	ldw r3, sp+36
	bne r1, r3, .LBB201_164
.LBB201_161:
	add r22, r16, r15
	ldbu r3, r22+0
	add r13, r1, r0
	jal r31, toupper
	add r3, r1, r0
	add r1, r13, r0
	ldw r4, sp+32
	beq r3, r4, .LBB201_163
.LBB201_162:
	ldbu r3, r22+0
	jal r31, toupper
	add r3, r1, r0
	add r1, r13, r0
	ldw r4, sp+28
	bne r3, r4, .LBB201_164
.LBB201_163:
	addi r16, r28, 2
.LBB201_164:
	add r3, r16, r15
	ldb r3, r3+0
	addi r5, r3, -58
	addi r4, r0, -1
	bgeu r5, r19, .LBB201_166
.LBB201_165:
	add r3, r4, r0
	jal r0, .LBB201_176
.LBB201_166:
	addi r5, r3, -48
	bleu r5, r20, .LBB201_174
.LBB201_167:
	add r3, r0, r0
	jal r0, .LBB201_176
.LBB201_168:
	addi r13, r28, 1
.LBB201_169:
	add r1, r13, r15
	ldb r1, r1+0
	addi r3, r1, -58
	bgeu r3, r19, .LBB201_171
.LBB201_170:
	addi r1, r0, 1
	beq r1, r0, .LBB201_110
	jal r0, .LBB201_217
.LBB201_171:
	addi r3, r1, -48
	add r1, r0, r0
.LBB201_172:
	add r4, r13, r0
	mul r1, r1, r21
	add r1, r1, r3
	addi r13, r13, 1
	add r3, r4, r17
	ldb r3, r3+0
	addi r3, r3, -48
	bltu r3, r21, .LBB201_172
.LBB201_173:
	addi r3, r0, 1
	slt r1, r1, r3
	beq r1, r0, .LBB201_110
	jal r0, .LBB201_217
.LBB201_174:
	add r3, r0, r0
.LBB201_175:
	add r6, r16, r0
	mul r3, r3, r21
	add r3, r3, r5
	addi r16, r16, 1
	add r5, r6, r17
	ldb r5, r5+0
	addi r5, r5, -48
	bltu r5, r21, .LBB201_175
.LBB201_176:
	ble r3, r4, .LBB201_215
.LBB201_177:
	add r4, r16, r15
	ldbu r4, r4+0
	addi r5, r0, 46
	bne r4, r5, .LBB201_180
.LBB201_178:
	addi r13, r16, 1
	add r4, r16, r17
	ldb r4, r4+0
	addi r5, r4, -58
	bgeu r5, r19, .LBB201_181
.LBB201_179:
	addi r4, r0, -1
	jal r0, .LBB201_185
.LBB201_180:
	add r13, r16, r0
	jal r0, .LBB201_189
.LBB201_181:
	addi r5, r4, -48
	bleu r5, r20, .LBB201_183
.LBB201_182:
	add r4, r0, r0
	jal r0, .LBB201_185
.LBB201_183:
	add r4, r0, r0
.LBB201_184:
	add r6, r13, r0
	mul r4, r4, r21
	add r4, r4, r5
	addi r13, r13, 1
	add r5, r6, r17
	ldb r5, r5+0
	addi r5, r5, -48
	bltu r5, r21, .LBB201_184
.LBB201_185:
	blt r4, r0, .LBB201_219
.LBB201_186:
	addi r5, r0, 73
	bne r1, r5, .LBB201_189
.LBB201_187:
	beq r3, r0, .LBB201_189
.LBB201_188:
	bgt r4, r3, .LBB201_218
.LBB201_189:
	addi r3, r0, 71
	beq r1, r3, .LBB201_191
.LBB201_190:
	andi r1, r1, 78
	bne r1, fp, .LBB201_110
.LBB201_191:
	add r1, r13, r15
	ldbu r3, r1+0
	jal r31, toupper
	ldw r3, sp+36
	bne r1, r3, .LBB201_110
.LBB201_192:
	addi r1, r13, 1
	add r3, r13, r17
	ldb r3, r3+0
	addi r4, r3, -58
	bgeu r4, r19, .LBB201_194
.LBB201_193:
	addi r3, r0, 1
	add r13, r1, r0
	beq r3, r0, .LBB201_110
	jal r0, .LBB201_199
.LBB201_194:
	addi r3, r3, -48
	bleu r3, r20, .LBB201_196
.LBB201_195:
	add r13, r1, r0
	add r3, r0, r0
	beq r3, r0, .LBB201_110
	jal r0, .LBB201_199
.LBB201_196:
	add r4, r0, r0
.LBB201_197:
	add r5, r1, r0
	mul r1, r4, r21
	add r4, r1, r3
	addi r1, r5, 1
	add r3, r5, r17
	ldb r3, r3+0
	addi r3, r3, -48
	bltu r3, r21, .LBB201_197
.LBB201_198:
	srli r3, r4, 31
	add r13, r1, r0
	beq r3, r0, .LBB201_110
.LBB201_199:
	lui r13, %hi(.L.str.84)
	addi r13, r13, %lo(.L.str.84)
	jal r0, .LBB201_203
.LBB201_200:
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
.LBB201_201:
	ldw r13, sp+12
	jal r0, .LBB201_203
.LBB201_202:
	ldw r13, sp+16
.LBB201_203:
	stw r14+%lo(fio_fmt_why), r13
.LBB201_204:
	addi r1, r0, 79
	addi r3, r0, 40
	addi r4, r0, 41
	add r6, r0, r0
	add r5, r0, r0
	jal r0, .LBB201_206
.LBB201_205:
	addi r6, r6, 1
.LBB201_206:
	blt r12, r0, .LBB201_208
.LBB201_207:
	add r7, r0, r0
	bgeu r6, r12, .LBB201_209
.LBB201_208:
	add r7, r11, r6
	ldbu r7, r7+0
.LBB201_209:
	andi r7, r7, 255
	beq r7, r0, .LBB201_214
.LBB201_210:
	bgtu r6, r1, .LBB201_214
.LBB201_211:
	seq r8, r7, r3
	add r5, r5, r8
	bne r7, r4, .LBB201_205
.LBB201_212:
	addi r5, r5, -1
	bne r5, r0, .LBB201_205
.LBB201_213:
	addi r6, r6, 1
.LBB201_214:
	ldw r5, r14+%lo(fio_fmt_why)
	lui r4, %hi(.L.str.88)
	addi r4, r4, %lo(.L.str.88)
	addi r3, r0, 2
	add r7, r11, r0
	jal r31, fio_die
.LBB201_215:
	lui r13, %hi(fio_fmt_check.why)
	addi r13, r13, %lo(fio_fmt_check.why)
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
	add r3, r13, r0
	add r5, r1, r0
.LBB201_216:
	jal r31, sprintf
	jal r0, .LBB201_203
.LBB201_217:
	lui r13, %hi(.L.str.80)
	addi r13, r13, %lo(.L.str.80)
	jal r0, .LBB201_203
.LBB201_218:
	lui r13, %hi(.L.str.83)
	addi r13, r13, %lo(.L.str.83)
	jal r0, .LBB201_203
.LBB201_219:
	lui r13, %hi(.L.str.82)
	addi r13, r13, %lo(.L.str.82)
	jal r0, .LBB201_203
.LBB201_220:
	blt r16, r0, .LBB201_223
.LBB201_221:
	addi r1, r1, -41
	addi r3, r0, 17
	bgtu r1, r3, .LBB201_224
.LBB201_222:
	slli r1, r1, 2
	lui r3, %hi(.Lswitch.table.fio_fmt_use)
	addi r3, r3, %lo(.Lswitch.table.fio_fmt_use)
	add r1, r1, r3
	ldw r13, r1+0
	jal r0, .LBB201_203
.LBB201_223:
	ldb r5, r13+0
	lui r13, %hi(fio_fmt_check.why)
	addi r13, r13, %lo(fio_fmt_check.why)
	lui r4, %hi(.L.str.87)
	addi r4, r4, %lo(.L.str.87)
	add r3, r13, r0
	jal r0, .LBB201_216
.LBB201_224:
	lui r13, %hi(.L.str.86)
	addi r13, r13, %lo(.L.str.86)
	jal r0, .LBB201_203
.LBB201_225:
.Lfunc_end201:
	.size	fio_fmt_use, .Lfunc_end201-fio_fmt_use
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI201_0,@object
.LJTI201_0:
	.word	.LBB201_37
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_36
	.word	.LBB201_38
	.word	.LBB201_16
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_38
	.word	.LBB201_16
	.size	.LJTI201_0, 160
	.type	.LJTI201_1,@object
.LJTI201_1:
	.word	.LBB201_9
	.word	.LBB201_204
	.word	.LBB201_225
	.word	.LBB201_225
	.word	.LBB201_106
	.word	.LBB201_9
	.size	.LJTI201_1, 24
	.type	.LJTI201_2,@object
.LJTI201_2:
	.word	.LBB201_200
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_114
	.word	.LBB201_109
	.word	.LBB201_109
	.word	.LBB201_122
	.word	.LBB201_112
	.word	.LBB201_109
	.word	.LBB201_112
	.word	.LBB201_122
	.word	.LBB201_109
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_122
	.word	.LBB201_109
	.size	.LJTI201_2, 236
	.type	.LJTI201_3,@object
.LJTI201_3:
	.word	.LBB201_139
	.word	.LBB201_153
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_139
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_147
	.word	.LBB201_150
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_146
	.word	.LBB201_157
	.word	.LBB201_139
	.size	.LJTI201_3, 104
	.type	.LJTI201_4,@object
.LJTI201_4:
	.word	.LBB201_136
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_136
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_139
	.word	.LBB201_153
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_139
	.word	.LBB201_146
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_147
	.word	.LBB201_150
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_157
	.word	.LBB201_146
	.word	.LBB201_157
	.word	.LBB201_139
	.size	.LJTI201_4, 204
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
	bgt r1, r0, .LBB202_2
.LBB202_1:
	lui r1, %hi(fio_bz)
	stw r1+%lo(fio_bz), r0
.LBB202_2:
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
	lui r1, %hi(.L.str.68)
	addi r1, r1, %lo(.L.str.68)
	lui r14, %hi(fio_fmt)
	stw r14+%lo(fio_fmt), r1
	lui r12, %hi(fio_pos)
	stw r12+%lo(fio_pos), r0
	lui r13, %hi(fio_revert)
	addi r1, r0, -1
	stw r13+%lo(fio_revert), r1
	lui r1, %hi(fio_since_data)
	stb r1+%lo(fio_since_data), r0
	beq r3, r0, .LBB202_4
.LBB202_3:
	jal r31, fio_fmt_use
	blt r1, r0, .LBB202_22
.LBB202_4:
	ldw r1, r15+%lo(fio_listed)
	bne r1, r0, .LBB202_10
.LBB202_5:
	ldw r3, r14+%lo(fio_fmt)
	ldw r1, r12+%lo(fio_pos)
	addi r4, r0, 32
.LBB202_6:
	add r5, r3, r1
	ldbu r5, r5+0
	bne r5, r4, .LBB202_8
.LBB202_7:
	addi r1, r1, 1
	stw r12+%lo(fio_pos), r1
	jal r0, .LBB202_6
.LBB202_8:
	addi r3, r0, 40
	bne r5, r3, .LBB202_10
.LBB202_9:
	addi r1, r1, 1
	stw r12+%lo(fio_pos), r1
	stw r13+%lo(fio_revert), r1
.LBB202_10:
	lui r1, %hi(fio_ibuf)
	ldw r1, r1+%lo(fio_ibuf)
	beq r1, r0, .LBB202_13
.LBB202_11:
	jal r31, fio_getrec
	beq r1, r0, .LBB202_22
.LBB202_12:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, r0, 1
	jal r31, fio_die
.LBB202_13:
	ldw r1, r11+%lo(fio_unit)
	addi r3, r1, -1
	addi r4, r0, 99
	sltu r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	slli r15, r1, 2
	lui r1, %hi(fio_pend)
	addi r1, r1, %lo(fio_pend)
	add r14, r15, r1
	ldw r1, r14+0
	beq r1, r0, .LBB202_11
.LBB202_14:
	lui r1, %hi(fio_plen)
	addi r1, r1, %lo(fio_plen)
	add r16, r15, r1
	ldw r1, r16+0
	lui r17, %hi(fio_reccap)
	ldw r11, r17+%lo(fio_reccap)
	lui r18, %hi(fio_rec)
	blt r1, r11, .LBB202_21
.LBB202_15:
	addi r12, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB202_16:
	sgt r4, r11, r3
	slli r5, r11, 1
	xor r6, r12, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r11, r5, r4
	ble r11, r1, .LBB202_16
.LBB202_17:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB202_23
.LBB202_18:
	add r13, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r17+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB202_20
.LBB202_19:
	jal r31, free
.LBB202_20:
	stw r18+%lo(fio_rec), r13
	stw r17+%lo(fio_reccap), r11
.LBB202_21:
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
.LBB202_22:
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
.LBB202_23:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end202:
	.size	fio_rd_setup, .Lfunc_end202-fio_rd_setup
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
	beq r1, r0, .LBB203_10
.LBB203_1:
	lui r14, %hi(fio_irec)
	ldw r1, r14+%lo(fio_irec)
	lui r3, %hi(fio_inrec)
	ldw r3, r3+%lo(fio_inrec)
	bge r1, r3, .LBB203_49
.LBB203_2:
	lui r16, %hi(fio_ilen)
	ldw r1, r16+%lo(fio_ilen)
	lui r17, %hi(fio_reccap)
	ldw r11, r17+%lo(fio_reccap)
	lui r18, %hi(fio_rec)
	blt r1, r11, .LBB203_9
.LBB203_3:
	addi r12, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB203_4:
	sgt r4, r11, r3
	slli r5, r11, 1
	xor r6, r12, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r11, r5, r4
	ble r11, r1, .LBB203_4
.LBB203_5:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB203_53
.LBB203_6:
	add r13, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r17+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB203_8
.LBB203_7:
	jal r31, free
.LBB203_8:
	stw r18+%lo(fio_rec), r13
	stw r17+%lo(fio_reccap), r11
.LBB203_9:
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
	jal r0, .LBB203_48
.LBB203_10:
	lui r15, %hi(fio_unit)
	ldw r1, r15+%lo(fio_unit)
	addi r3, r1, -1
	addi r16, r0, 98
	lui r17, %hi(fio_in)
	bgtu r3, r16, .LBB203_14
.LBB203_11:
	slli r1, r1, 2
	lui r11, %hi(fio_uend)
	addi r11, r11, %lo(fio_uend)
	add r1, r1, r11
	ldw r1, r1+0
	blt r1, r0, .LBB203_14
.LBB203_12:
	ldw r3, r17+%lo(fio_in)
	beq r3, r0, .LBB203_14
.LBB203_13:
	jal r31, ftell
	ldw r3, r15+%lo(fio_unit)
	slli r3, r3, 2
	add r4, r3, r11
	ldw r4, r4+0
	bge r1, r4, .LBB203_51
.LBB203_14:
	ldw r1, r15+%lo(fio_unit)
	addi r3, r1, -1
	bgtu r3, r16, .LBB203_25
.LBB203_15:
	slli r1, r1, 2
	lui r3, %hi(fio_udirect)
	addi r3, r3, %lo(fio_udirect)
	add r3, r1, r3
	ldw r3, r3+0
	beq r3, r0, .LBB203_25
.LBB203_16:
	lui r3, %hi(fio_urecl)
	addi r3, r3, %lo(fio_urecl)
	add r1, r1, r3
	ldw r11, r1+0
	lui r15, %hi(fio_reccap)
	ldw r12, r15+%lo(fio_reccap)
	blt r11, r12, .LBB203_23
.LBB203_17:
	addi r13, r11, 1
	lui r1, 262144
	addi r1, r1, -1
.LBB203_18:
	sgt r3, r12, r1
	slli r4, r12, 1
	xor r5, r13, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r12, r4, r3
	ble r12, r11, .LBB203_18
.LBB203_19:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB203_52
.LBB203_20:
	add r14, r1, r0
	lui r13, %hi(fio_rec)
	ldw r4, r13+%lo(fio_rec)
	ldw r5, r15+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r13+%lo(fio_rec)
	lui r1, %hi(fio_rec0)
	addi r1, r1, %lo(fio_rec0)
	beq r3, r1, .LBB203_22
.LBB203_21:
	jal r31, free
.LBB203_22:
	stw r13+%lo(fio_rec), r14
	stw r15+%lo(fio_reccap), r12
.LBB203_23:
	lui r1, %hi(fio_rec)
	ldw r3, r1+%lo(fio_rec)
	ldw r6, r17+%lo(fio_in)
	addi r12, r0, 1
	add r4, r12, r0
	add r5, r11, r0
	jal r31, fread
	add r3, r1, r0
	add r1, r12, r0
	beq r3, r0, .LBB203_50
.LBB203_24:
	lui r1, %hi(fio_rlen)
	stw r1+%lo(fio_rlen), r3
	jal r0, .LBB203_47
.LBB203_25:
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
	jal r0, .LBB203_28
.LBB203_26:
	stw r18+%lo(fio_rec), r14
	stw r20+%lo(fio_reccap), r12
	add r1, r24, r0
.LBB203_27:
	ldw r4, r18+%lo(fio_rec)
	addi r3, r23, 1
	add r4, r4, r23
	stb r4+0, r1
	beq r1, r17, .LBB203_37
.LBB203_28:
	add r23, r3, r0
	add r3, r11, r0
	jal r31, getc
	beq r1, r19, .LBB203_36
.LBB203_29:
	ldw r12, r20+%lo(fio_reccap)
	addi r3, r12, -1
	blt r23, r3, .LBB203_27
.LBB203_30:
	addi r13, r23, 2
	ble r13, r12, .LBB203_27
.LBB203_31:
	add r24, r1, r0
.LBB203_32:
	sgt r1, r12, r21
	slli r3, r12, 1
	xor r4, r13, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r12, r3, r1
	blt r12, r13, .LBB203_32
.LBB203_33:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB203_52
.LBB203_34:
	add r14, r1, r0
	ldw r4, r18+%lo(fio_rec)
	ldw r5, r20+%lo(fio_reccap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_rec)
	beq r3, r22, .LBB203_26
.LBB203_35:
	jal r31, free
	jal r0, .LBB203_26
.LBB203_36:
	add r3, r23, r0
.LBB203_37:
	beq r3, r0, .LBB203_39
.LBB203_38:
	ldw r1, r18+%lo(fio_rec)
	add r1, r1, r3
	stb r1+0, r0
	lui r1, %hi(fio_rlen)
	stw r1+%lo(fio_rlen), r3
	jal r0, .LBB203_41
.LBB203_39:
	ldw r1, r15+%lo(fio_unit)
	addi r4, r1, -1
	bgtu r4, r16, .LBB203_41
.LBB203_40:
	slli r1, r1, 2
	lui r4, %hi(fio_uaeof)
	addi r4, r4, %lo(fio_uaeof)
	add r1, r1, r4
	addi r4, r0, 1
	stw r1+0, r4
.LBB203_41:
	beq r3, r0, .LBB203_49
.LBB203_42:
	lui r1, %hi(fio_rlen)
	ldw r5, r1+%lo(fio_rlen)
	addi r3, r0, 1
	blt r5, r3, .LBB203_47
.LBB203_43:
	ldw r4, r18+%lo(fio_rec)
	addi r6, r5, -1
	addi r5, r0, 13
	jal r0, .LBB203_45
.LBB203_44:
	stw r1+%lo(fio_rlen), r6
	addi r7, r6, -1
	addi r8, r6, 1
	add r6, r7, r0
	ble r8, r3, .LBB203_47
.LBB203_45:
	add r7, r4, r6
	ldbu r7, r7+0
	beq r7, r5, .LBB203_44
.LBB203_46:
	beq r7, r17, .LBB203_44
.LBB203_47:
	lui r1, %hi(fio_rpos)
	stw r1+%lo(fio_rpos), r0
.LBB203_48:
	add r1, r0, r0
	jal r0, .LBB203_50
.LBB203_49:
	addi r1, r0, 1
.LBB203_50:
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
.LBB203_51:
	lui r1, %hi(fio_uaeof)
	addi r1, r1, %lo(fio_uaeof)
	add r3, r3, r1
	addi r1, r0, 1
	stw r3+0, r1
	jal r0, .LBB203_50
.LBB203_52:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB203_53:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end203:
	.size	fio_getrec, .Lfunc_end203-fio_getrec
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
	blt r4, r3, .LBB204_2
.LBB204_1:
	addi r3, r0, 339
	seq r3, r4, r3
	slli r3, r3, 2
	lui r4, %hi(fio_no_match.esn)
	addi r4, r4, %lo(fio_no_match.esn)
	add r3, r3, r4
	ldw r6, r3+0
.LBB204_2:
	lui r3, %hi(.L.str.42)
	addi r3, r3, %lo(.L.str.42)
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	xor r4, r4, r3
	andi r1, r1, 1
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r3, r1
	lui r4, %hi(.L.str.108)
	addi r4, r4, %lo(.L.str.108)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end204:
	.size	fio_no_match, .Lfunc_end204-fio_no_match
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
	blt r1, r4, .LBB205_8
.LBB205_1:
	addi r12, r1, 2
	ble r12, r11, .LBB205_8
.LBB205_2:
	add r17, r3, r0
	lui r1, 262144
	addi r1, r1, -1
.LBB205_3:
	sgt r3, r11, r1
	slli r4, r11, 1
	xor r5, r12, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r11, r4, r3
	blt r11, r12, .LBB205_3
.LBB205_4:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB205_15
.LBB205_5:
	add r13, r1, r0
	ldw r4, r15+%lo(fio_line)
	ldw r5, r16+%lo(fio_linecap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r15+%lo(fio_line)
	lui r1, %hi(fio_line0)
	addi r1, r1, %lo(fio_line0)
	beq r3, r1, .LBB205_7
.LBB205_6:
	jal r31, free
.LBB205_7:
	stw r15+%lo(fio_line), r13
	stw r16+%lo(fio_linecap), r11
	add r3, r17, r0
.LBB205_8:
	ldw r4, r14+%lo(fio_col)
	lui r1, %hi(fio_len)
	ldw r5, r1+%lo(fio_len)
	bge r5, r4, .LBB205_12
.LBB205_9:
	ldw r6, r15+%lo(fio_line)
	addi r7, r0, 32
.LBB205_10:
	addi r8, r5, 1
	add r5, r6, r5
	stb r5+0, r7
	add r5, r8, r0
	bne r4, r8, .LBB205_10
.LBB205_11:
	stw r1+%lo(fio_len), r4
	add r5, r4, r0
.LBB205_12:
	ldw r6, r15+%lo(fio_line)
	add r6, r6, r4
	stb r6+0, r3
	addi r3, r4, 1
	stw r14+%lo(fio_col), r3
	blt r4, r5, .LBB205_14
.LBB205_13:
	stw r1+%lo(fio_len), r3
.LBB205_14:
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
.LBB205_15:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.Lfunc_end205:
	.size	fio_putc, .Lfunc_end205-fio_putc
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
	ble r12, r0, .LBB206_4
.LBB206_1:
	bge r12, r1, .LBB206_7
.LBB206_2:
	addi r12, r12, 1
	addi r11, r0, 42
	addi r13, r0, 1
.LBB206_3:
	add r3, r11, r0
	jal r31, fio_putc
	addi r12, r12, -1
	bgt r12, r13, .LBB206_3
	jal r0, .LBB206_13
.LBB206_4:
	ldbu r1, r11+0
	beq r1, r0, .LBB206_13
.LBB206_5:
	addi r11, r11, 1
.LBB206_6:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB206_6
	jal r0, .LBB206_13
.LBB206_7:
	sub r1, r12, r1
	addi r13, r0, 1
	blt r1, r13, .LBB206_10
.LBB206_8:
	addi r14, r1, 1
	addi r12, r0, 32
.LBB206_9:
	add r3, r12, r0
	jal r31, fio_putc
	addi r14, r14, -1
	bgt r14, r13, .LBB206_9
.LBB206_10:
	ldbu r1, r11+0
	beq r1, r0, .LBB206_13
.LBB206_11:
	addi r11, r11, 1
.LBB206_12:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r11+0
	addi r11, r11, 1
	bne r1, r0, .LBB206_12
.LBB206_13:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end206:
	.size	fio_field, .Lfunc_end206-fio_field
                                        # -- End function
	.p2align	2                               # -- Begin function fio_plus
	.type	fio_plus,@function
fio_plus:                               # @fio_plus
# %bb.0:
	lui r1, %hi(fio_sp)
	ldbu r1, r1+%lo(fio_sp)
	addi r4, r0, 1
	bne r1, r4, .LBB207_6
.LBB207_1:
	ldbu r1, r3+0
	beq r1, r0, .LBB207_6
.LBB207_2:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	addi r13, r0, 43
	beq r1, r13, .LBB207_5
.LBB207_3:
	addi r4, r0, 45
	beq r1, r4, .LBB207_5
.LBB207_4:
	addi r11, r3, 1
	add r12, r3, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r11, r0
	add r4, r12, r0
	jal r31, memmove
	stb r12+0, r13
.LBB207_5:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
.LBB207_6:
	jalr r0, r31, 0
.Lfunc_end207:
	.size	fio_plus, .Lfunc_end207-fio_plus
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
	lui r1, %hi(.LJTI208_4)
	addi r1, r1, %lo(.LJTI208_4)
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
	jal r0, .LBB208_5
.LBB208_1:
	addi r1, r1, 1
.LBB208_2:
	stw r15+%lo(fio_pos), r1
.LBB208_3:
	bgtu r17, r19, .LBB208_100
.LBB208_4:
	addi r17, r17, 1
.LBB208_5:
	ldw lr, r16+%lo(fio_fmt)
	ldw r1, r15+%lo(fio_pos)
	add r6, lr, r1
	ldb r5, r6+0
	andi r4, r5, 255
	beq r4, r18, .LBB208_1
.LBB208_6:
	beq r4, r20, .LBB208_1
.LBB208_7:
	bne r4, r0, .LBB208_16
.LBB208_8:
	ldw r1, r21+%lo(fio_gdepth)
	blt r1, r11, .LBB208_10
.LBB208_9:
	stw r21+%lo(fio_gdepth), r0
.LBB208_10:
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB208_100
.LBB208_11:
	ldw r4, r23+%lo(fio_revert)
	add r1, r0, r0
	blt r4, r0, .LBB208_101
.LBB208_12:
	ldbu r1, r13+%lo(fio_since_data)
	beq r1, r0, .LBB208_125
.LBB208_13:
	stb r13+%lo(fio_since_data), r0
	stw r15+%lo(fio_pos), r4
	add r1, lr, r4
	ldbu r1, r1+0
	beq r1, r0, .LBB208_100
.LBB208_14:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r11, .LBB208_80
.LBB208_15:
	jal r31, fio_getrec
	beq r1, r0, .LBB208_3
	jal r0, .LBB208_126
.LBB208_16:
	and r7, r5, r24
	bne r7, r12, .LBB208_20
.LBB208_17:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r3, lr, r4
	ldbu r3, r3+0
	addi r3, r3, -80
	bgtu r3, r25, .LBB208_41
.LBB208_18:
	slli r3, r3, 2
	ldw r4, sp+32
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB208_19:
	stb r26+%lo(fio_sp), r11
	jal r0, .LBB208_28
.LBB208_20:
	bne r5, r28, .LBB208_23
.LBB208_21:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB208_100
.LBB208_22:
	add r1, r0, r0
	bleu r17, r19, .LBB208_4
	jal r0, .LBB208_101
.LBB208_23:
	andi r7, r5, 223
	ldw r8, sp+28
	bne r7, r8, .LBB208_29
.LBB208_24:
	ldbu r7, r6+1
	addi r8, r7, -78
	andi r9, r8, 252
	slli r8, r8, 6
	srli r9, r9, 2
	or  r8, r8, r9
	andi r8, r8, 255
	ldw r9, sp+20
	bgtu r8, r9, .LBB208_29
.LBB208_25:
	sll r8, r11, r8
	andi r8, r8, 2313
	beq r8, r0, .LBB208_29
.LBB208_26:
	andi r3, r7, 223
	ldw r4, sp+16
	seq r3, r3, r4
	ldw r4, sp+12
	stw r4+%lo(fio_bz), r3
	jal r0, .LBB208_28
.LBB208_27:
	stb r26+%lo(fio_sp), r0
.LBB208_28:
	addi r1, r1, 2
	jal r0, .LBB208_2
.LBB208_29:
	addi r4, r4, -39
	ldw r7, sp+24
	bgtu r4, r7, .LBB208_44
.LBB208_30:
	slli r4, r4, 2
	lui r7, %hi(.LJTI208_0)
	addi r7, r7, %lo(.LJTI208_0)
	add r4, r7, r4
	ldw r7, r4+0
	add r4, r11, r0
	jalr r0, r7, 0
.LBB208_31:
	ldbu r1, r14+%lo(fio_reading)
	addi fp, r0, 1
	beq r1, fp, .LBB208_127
.LBB208_32:
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	jal r0, .LBB208_35
.LBB208_33:
	jal r31, fio_putc
.LBB208_34:
	ldw r1, r15+%lo(fio_pos)
	add r1, r1, r27
.LBB208_35:
	stw r15+%lo(fio_pos), r1
	ldw r5, r16+%lo(fio_fmt)
	add r3, r5, r1
	ldbu r4, r3+0
	beq r4, r0, .LBB208_3
.LBB208_36:
	andi r6, r4, 255
	addi r3, r0, 39
	bne r6, r3, .LBB208_39
.LBB208_37:
	addi r1, r1, 1
	add r4, r5, r1
	ldbu r4, r4+0
	bne r4, r3, .LBB208_2
.LBB208_38:
	ldbu r1, r14+%lo(fio_reading)
	addi r27, r0, 2
	beq r1, r0, .LBB208_33
	jal r0, .LBB208_34
.LBB208_39:
	ldbu r1, r14+%lo(fio_reading)
	add r27, fp, r0
	bne r1, r0, .LBB208_34
.LBB208_40:
	slli r1, r4, 24
	srai r3, r1, 24
	add r27, fp, r0
	jal r0, .LBB208_33
.LBB208_41:
	stb r26+%lo(fio_sp), r0
	jal r0, .LBB208_3
.LBB208_42:
	ldb r4, r6+1
	addi r4, r4, -58
	addi r5, r0, -10
	bgeu r4, r5, .LBB208_49
.LBB208_43:
	addi r5, r0, 45
.LBB208_44:
	add r4, r11, r0
	jal r0, .LBB208_50
.LBB208_45:
	ldw r4, r21+%lo(fio_gdepth)
	beq r4, r0, .LBB208_75
.LBB208_46:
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
	blt r5, r3, .LBB208_3
.LBB208_47:
	lui r3, %hi(fio_gstart)
	addi r3, r3, %lo(fio_gstart)
	add r1, r1, r3
	ldw r1, r1+0
	stw r15+%lo(fio_pos), r1
	stw r21+%lo(fio_gdepth), r4
	jal r0, .LBB208_3
.LBB208_48:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB208_79
.LBB208_49:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r4, lr, r4
	ldb r5, r4+0
	add r4, r0, r0
.LBB208_50:
	addi r5, r5, -58
	addi r27, r0, -10
	add fp, r11, r0
	bltu r5, r27, .LBB208_56
.LBB208_51:
	ldw r5, r15+%lo(fio_pos)
	add r6, lr, r5
	ldb r6, r6+0
	addi r6, r6, -48
	addi r7, r0, 9
	bleu r6, r7, .LBB208_53
.LBB208_52:
	add fp, r0, r0
	jal r0, .LBB208_56
.LBB208_53:
	addi r7, lr, 1
	add fp, r0, r0
.LBB208_54:
	addi r9, r0, 10
	mul r10, fp, r9
	addi r8, r5, 1
	add fp, r10, r6
	add r5, r7, r5
	ldb r5, r5+0
	addi r6, r5, -48
	add r5, r8, r0
	bltu r6, r9, .LBB208_54
.LBB208_55:
	stw r15+%lo(fio_pos), r8
.LBB208_56:
	ldw r5, r15+%lo(fio_pos)
	add r6, lr, r5
	ldbu r3, r6+0
	addi r6, r0, 47
	beq r3, r6, .LBB208_61
.LBB208_57:
	addi r6, r0, 40
	bne r3, r6, .LBB208_67
.LBB208_58:
	addi r4, r5, 1
	stw r15+%lo(fio_pos), r4
	ldw r3, r21+%lo(fio_gdepth)
	addi r5, r0, 63
	bgt r3, r5, .LBB208_3
.LBB208_59:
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
	bne r3, r0, .LBB208_3
.LBB208_60:
	stw r23+%lo(fio_revert), r1
	jal r0, .LBB208_3
.LBB208_61:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r27, r0, 1
	blt fp, r27, .LBB208_3
.LBB208_62:
	addi fp, fp, 1
	jal r0, .LBB208_65
.LBB208_63:
	jal r31, fio_flush_line
.LBB208_64:
	addi fp, fp, -1
	ble fp, r27, .LBB208_3
.LBB208_65:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r27, .LBB208_63
.LBB208_66:
	jal r31, fio_getrec
	beq r1, r0, .LBB208_64
	jal r0, .LBB208_126
.LBB208_67:
	andi r7, r3, 223
	addi r1, r7, -72
	addi r6, r0, 16
	bgtu r1, r6, .LBB208_92
.LBB208_68:
	slli r1, r1, 2
	lui r6, %hi(.LJTI208_1)
	addi r6, r6, %lo(.LJTI208_1)
	add r1, r6, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB208_69:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r27, r0, 1
	blt fp, r27, .LBB208_3
.LBB208_70:
	addi fp, fp, 1
	jal r0, .LBB208_72
.LBB208_71:
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	addi fp, fp, -1
	ble fp, r27, .LBB208_3
.LBB208_72:
	ldw r3, r16+%lo(fio_fmt)
	add r1, r3, r1
	ldb r3, r1+0
	beq r3, r0, .LBB208_3
.LBB208_73:
	ldbu r1, r14+%lo(fio_reading)
	bne r1, r0, .LBB208_71
.LBB208_74:
	jal r31, fio_putc
	jal r0, .LBB208_71
.LBB208_75:
	ldbu r1, r22+%lo(fio_draining)
	bne r1, r0, .LBB208_100
.LBB208_76:
	ldw r4, r23+%lo(fio_revert)
	add r1, r0, r0
	blt r4, r0, .LBB208_101
.LBB208_77:
	ldbu r1, r13+%lo(fio_since_data)
	beq r1, r0, .LBB208_125
.LBB208_78:
	stb r13+%lo(fio_since_data), r0
	stw r15+%lo(fio_pos), r4
	add r1, lr, r4
	ldbu r1, r1+0
	beq r1, r0, .LBB208_100
.LBB208_79:
	ldbu r1, r14+%lo(fio_reading)
	addi r3, r0, 1
	beq r1, r3, .LBB208_15
.LBB208_80:
	jal r31, fio_flush_line
	jal r0, .LBB208_3
.LBB208_81:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	add r1, lr, r1
	ldbu r1, r1+0
	add r7, r0, r0
	addi fp, r0, 1
	addi r4, r1, -76
	addi r1, r0, 38
	bgtu r4, r1, .LBB208_99
.LBB208_82:
	addi r1, r0, -1
	slli r4, r4, 2
	lui r6, %hi(.LJTI208_2)
	addi r6, r6, %lo(.LJTI208_2)
	add r4, r6, r4
	ldw r4, r4+0
	add r6, fp, r0
	jalr r0, r4, 0
.LBB208_83:
	addi r1, r0, 1
.LBB208_84:
	addi r4, r5, 2
	stw r15+%lo(fio_pos), r4
	add r6, r0, r0
	add r7, r1, r0
.LBB208_85:
	ldw r1, r15+%lo(fio_pos)
	add r1, lr, r1
	ldb r1, r1+0
	addi r3, r1, -58
	add r1, fp, r0
	bltu r3, r27, .LBB208_87
.LBB208_86:
	stw sp+8, r6
	add r27, r7, r0
	jal r31, fio_number
	add r7, r27, r0
	ldw r6, sp+8
.LBB208_87:
	ldbu r4, r14+%lo(fio_reading)
	mul r3, r1, r7
	addi r1, r1, -1
	bne r4, fp, .LBB208_96
.LBB208_88:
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
	jal r0, .LBB208_3
.LBB208_89:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	sub r1, r0, fp
	xor r3, fp, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r1, r1, r3
	lui r3, %hi(fio_scale)
	stw r3+%lo(fio_scale), r1
	jal r0, .LBB208_3
.LBB208_90:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	ldbu r3, r14+%lo(fio_reading)
	addi r1, r0, 1
	bne r3, r1, .LBB208_97
.LBB208_91:
	lui r1, %hi(fio_rpos)
	ldw r3, r1+%lo(fio_rpos)
	add r3, r3, fp
	stw r1+%lo(fio_rpos), r3
	jal r0, .LBB208_3
.LBB208_92:
	andi r1, r3, 222
	addi r4, r0, 68
	beq r1, r4, .LBB208_102
.LBB208_93:
	addi r1, r3, -65
	addi r4, r0, 57
	bgtu r1, r4, .LBB208_95
.LBB208_94:
	slli r1, r1, 2
	lui r4, %hi(.LJTI208_3)
	addi r4, r4, %lo(.LJTI208_3)
	add r1, r4, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB208_95:
	addi r1, r5, 1
	jal r0, .LBB208_2
.LBB208_96:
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
	jal r0, .LBB208_3
.LBB208_97:
	blt fp, r1, .LBB208_3
.LBB208_98:
	lui r1, %hi(fio_col)
	ldw r3, r1+%lo(fio_col)
	add r3, r3, fp
	stw r1+%lo(fio_col), r3
	jal r0, .LBB208_3
.LBB208_99:
	add r6, fp, r0
	jal r0, .LBB208_85
.LBB208_100:
	add r1, r0, r0
.LBB208_101:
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
.LBB208_102:
	addi r1, r5, 1
	stw r15+%lo(fio_pos), r1
	addi r4, r0, 69
	add r19, r3, r0
	add r20, r7, r0
	bne r7, r4, .LBB208_106
.LBB208_103:
	add r1, lr, r1
	ldbu r3, r1+0
	jal r31, toupper
	beq r1, r12, .LBB208_105
.LBB208_104:
	ldw r1, r16+%lo(fio_fmt)
	ldw r3, r15+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+0
	jal r31, toupper
	addi r3, r0, 78
	bne r1, r3, .LBB208_107
.LBB208_105:
	ldw r1, r16+%lo(fio_fmt)
	ldw r3, r15+%lo(fio_pos)
	add r1, r1, r3
	ldbu r3, r1+0
	jal r31, toupper
	add r12, r1, r0
	ldw r1, r15+%lo(fio_pos)
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB208_108
.LBB208_106:
	add r12, r0, r0
	jal r0, .LBB208_109
.LBB208_107:
	add r12, r0, r0
.LBB208_108:
	add r3, r19, r0
	add r7, r20, r0
.LBB208_109:
	ldw r1, r16+%lo(fio_fmt)
	ldw r4, r15+%lo(fio_pos)
	add r1, r1, r4
	ldb r1, r1+0
	addi r1, r1, -58
	bgeu r1, r27, .LBB208_111
.LBB208_110:
	add r1, r0, r0
	jal r0, .LBB208_112
.LBB208_111:
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
.LBB208_112:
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
	bne r5, r4, .LBB208_114
.LBB208_113:
	addi r1, r1, 1
	stw r15+%lo(fio_pos), r1
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
	stw r17+%lo(fio_d), r1
	addi r1, r0, 1
	stb r18+%lo(fio_dgiven), r1
.LBB208_114:
	lui r17, %hi(fio_e)
	stw r17+%lo(fio_e), r0
	ldw r6, r16+%lo(fio_fmt)
	ldw r1, r15+%lo(fio_pos)
	add r4, r6, r1
	ldbu r4, r4+0
	ori  r4, r4, 32
	addi r5, r0, 101
	bne r4, r5, .LBB208_118
.LBB208_115:
	addi r4, r1, 1
	stw r15+%lo(fio_pos), r4
	add r4, r6, r4
	ldb r4, r4+0
	addi r4, r4, -58
	bgeu r4, r27, .LBB208_117
.LBB208_116:
	stw r15+%lo(fio_pos), r1
	jal r0, .LBB208_118
.LBB208_117:
	jal r31, fio_number
	add r7, r20, r0
	add r3, r19, r0
	stw r17+%lo(fio_e), r1
.LBB208_118:
	addi r1, r0, 65
	beq r7, r1, .LBB208_121
.LBB208_119:
	ldbu r1, r14+%lo(fio_reading)
	andi r1, r1, 1
	beq r1, r0, .LBB208_121
.LBB208_120:
	ldw r1, r11+%lo(fio_w)
	beq r1, r0, .LBB208_128
.LBB208_121:
	lui r1, %hi(fio_rep)
	stw r1+%lo(fio_rep), fp
	beq r12, r0, .LBB208_123
.LBB208_122:
	addi r1, r12, 256
	jal r0, .LBB208_124
.LBB208_123:
	jal r31, toupper
.LBB208_124:
	lui r3, %hi(fio_desc)
	stw r3+%lo(fio_desc), r1
	addi r3, r0, 1
	stb r13+%lo(fio_since_data), r3
	jal r0, .LBB208_101
.LBB208_125:
	jal r31, fio_flush_line
	lui r4, %hi(.L.str.102)
	addi r4, r4, %lo(.L.str.102)
	addi r3, r0, 2
	jal r31, fio_die
.LBB208_126:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, r0, 1
	jal r31, fio_die
.LBB208_127:
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
	addi r3, r0, 2
	jal r31, fio_die
.LBB208_128:
	lui r4, %hi(.L.str.101)
	addi r4, r4, %lo(.L.str.101)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end208:
	.size	fio_next_desc, .Lfunc_end208-fio_next_desc
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI208_0,@object
.LJTI208_0:
	.word	.LBB208_31
	.word	.LBB208_50
	.word	.LBB208_45
	.word	.LBB208_50
	.word	.LBB208_50
	.word	.LBB208_50
	.word	.LBB208_42
	.word	.LBB208_50
	.word	.LBB208_48
	.size	.LJTI208_0, 36
	.type	.LJTI208_1,@object
.LJTI208_1:
	.word	.LBB208_69
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_89
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_81
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_92
	.word	.LBB208_90
	.size	.LJTI208_1, 68
	.type	.LJTI208_2,@object
.LJTI208_2:
	.word	.LBB208_84
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_83
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_84
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_85
	.word	.LBB208_83
	.size	.LJTI208_2, 156
	.type	.LJTI208_3,@object
.LJTI208_3:
	.word	.LBB208_102
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_95
	.word	.LBB208_102
	.size	.LJTI208_3, 232
	.type	.LJTI208_4,@object
.LJTI208_4:
	.word	.LBB208_19
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_27
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_19
	.word	.LBB208_41
	.word	.LBB208_41
	.word	.LBB208_27
	.size	.LJTI208_4, 144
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
	beq r6, r0, .LBB209_9
.LBB209_1:
	lui r11, %hi(fio_irec)
	ldw r3, r11+%lo(fio_irec)
	lui r4, %hi(fio_inrec)
	ldw r4, r4+%lo(fio_inrec)
	bge r3, r4, .LBB209_21
.LBB209_2:
	ldw r5, r13+%lo(fio_len)
	lui r14, %hi(fio_ilen)
	ldw r6, r14+%lo(fio_ilen)
	bgt r5, r6, .LBB209_22
.LBB209_3:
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
	ble r1, r3, .LBB209_6
.LBB209_4:
	ldw r4, r12+%lo(fio_ibuf)
	ldw r5, r11+%lo(fio_irec)
	mul r5, r5, r1
	sub r1, r1, r3
	add r3, r3, r5
	add r3, r4, r3
	addi r4, r0, 32
.LBB209_5:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB209_5
.LBB209_6:
	ldw r1, r11+%lo(fio_irec)
	addi r1, r1, 1
	stw r11+%lo(fio_irec), r1
.LBB209_7:
	stw r13+%lo(fio_len), r0
.LBB209_8:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB209_9:
	addi r6, r0, 0
	seq r6, r3, r6
	xor r4, r4, r3
	sub r6, r0, r6
	and r4, r4, r6
	xor r11, r3, r4
	lui r12, %hi(fio_unit)
	ldw r3, r12+%lo(fio_unit)
	addi r4, r3, -1
	addi r14, r0, 98
	bgtu r4, r14, .LBB209_15
.LBB209_10:
	slli r3, r3, 2
	lui r4, %hi(fio_udirect)
	addi r4, r4, %lo(fio_udirect)
	add r4, r3, r4
	ldw r4, r4+0
	beq r4, r0, .LBB209_15
.LBB209_11:
	lui r4, %hi(fio_urecl)
	addi r4, r4, %lo(fio_urecl)
	add r3, r3, r4
	ldw r12, r3+0
	bgt r5, r12, .LBB209_23
.LBB209_12:
	ldw r3, r1+%lo(fio_line)
	ldw r5, r13+%lo(fio_len)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	ldw r1, r13+%lo(fio_len)
	ble r12, r1, .LBB209_7
.LBB209_13:
	sub r14, r12, r1
	addi r12, r0, 32
.LBB209_14:
	add r3, r12, r0
	add r4, r11, r0
	jal r31, fputc
	addi r14, r14, -1
	bne r14, r0, .LBB209_14
	jal r0, .LBB209_7
.LBB209_15:
	ldw r3, r1+%lo(fio_line)
	addi r4, r0, 1
	add r6, r11, r0
	jal r31, fwrite
	lui r1, %hi(fio_open_rec)
	ldw r3, r1+%lo(fio_open_rec)
	beq r3, r0, .LBB209_17
.LBB209_16:
	stw r1+%lo(fio_open_rec), r0
	jal r0, .LBB209_18
.LBB209_17:
	addi r3, r0, 10
	add r4, r11, r0
	jal r31, fputc
.LBB209_18:
	stw r13+%lo(fio_len), r0
	ldw r1, r12+%lo(fio_unit)
	addi r3, r1, -1
	bgtu r3, r14, .LBB209_8
.LBB209_19:
	addi r1, r1, -7
	addi r3, r0, -3
	bgtu r1, r3, .LBB209_8
.LBB209_20:
	add r3, r11, r0
	jal r31, ftell
	ldw r3, r12+%lo(fio_unit)
	slli r3, r3, 2
	lui r4, %hi(fio_uend)
	addi r4, r4, %lo(fio_uend)
	add r3, r3, r4
	stw r3+0, r1
	jal r0, .LBB209_8
.LBB209_21:
	lui r4, %hi(.L.str.103)
	addi r4, r4, %lo(.L.str.103)
	addi r3, r0, 2
	jal r31, fio_die
.LBB209_22:
	lui r4, %hi(.L.str.104)
	addi r4, r4, %lo(.L.str.104)
	addi r3, r0, 2
	jal r31, fio_die
.LBB209_23:
	lui r4, %hi(.L.str.105)
	addi r4, r4, %lo(.L.str.105)
	addi r3, r0, 2
	add r6, r12, r0
	jal r31, fio_die
.Lfunc_end209:
	.size	fio_flush_line, .Lfunc_end209-fio_flush_line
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
	bleu r5, r6, .LBB210_2
.LBB210_1:
	add r1, r0, r0
	jal r0, .LBB210_5
.LBB210_2:
	addi r6, r1, 1
	addi r7, r0, 10
	add r1, r0, r0
.LBB210_3:
	mul r1, r1, r7
	addi r8, r4, 1
	add r1, r5, r1
	add r4, r6, r4
	ldb r4, r4+0
	addi r5, r4, -48
	add r4, r8, r0
	bltu r5, r7, .LBB210_3
.LBB210_4:
	stw r3+%lo(fio_pos), r8
.LBB210_5:
	jalr r0, r31, 0
.Lfunc_end210:
	.size	fio_number, .Lfunc_end210-fio_number
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_fscaled
	.type	.LCPI211_0,@object
.LCPI211_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI211_0, 8
	.type	.LCPI211_1,@object
.LCPI211_1:
	.quad	0x4014000000000000              # double 5
	.size	.LCPI211_1, 8
	.type	.LCPI211_2,@object
.LCPI211_2:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI211_2, 8
	.type	.LCPI211_3,@object
.LCPI211_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI211_3, 8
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
	lui r20, %hi(.LCPI211_0)
	addi r20, r20, %lo(.LCPI211_0)
	blt r14, r0, .LBB211_5
.LBB211_1:
	lui r5, %hi(.L.str.120)
	addi r5, r5, %lo(.L.str.120)
	addi r3, sp, 8
	addi r4, r0, 1024
	add r6, r14, r0
	add r7, r1, r0
	add r8, r2, r0
	jal r31, snprintf
	addi r3, r0, -11
	add r1, r0, r0
.LBB211_2:
	addi r4, sp, 8
	add r4, r4, r1
	ldb r4, r4+0
	addi r5, r4, -58
	addi r1, r1, 1
	bgtu r5, r3, .LBB211_2
.LBB211_3:
	addi r16, r1, -1
	addi r3, sp, 8
	addi r5, r0, 46
	bne r4, r5, .LBB211_10
.LBB211_4:
	add r14, r16, r3
	add r15, r3, r1
	add r3, r15, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, memmove
	jal r0, .LBB211_10
.LBB211_5:
	lui r5, %hi(.L.str.121)
	addi r5, r5, %lo(.L.str.121)
	addi r3, sp, 8
	addi r4, r0, 1024
	add r6, r1, r0
	add r7, r2, r0
	jal r31, snprintf
	ldw r5, r20+4
	ldw r4, r20+0
	feq.d r1, r18, r4
	bne r1, r0, .LBB211_7
.LBB211_6:
	addi r3, sp, 8
	addi r4, r0, 101
	jal r31, strchr
	addi r3, r1, 1
	jal r31, atoi
	add r16, r1, r14
	addi r3, r0, -2
	bgt r16, r3, .LBB211_39
.LBB211_7:
	lui r4, %hi(.L.str.122)
	addi r4, r4, %lo(.L.str.122)
.LBB211_8:
	addi r3, sp, 8
	jal r31, strcpy
.LBB211_9:
	addi r3, sp, 8
	jal r31, strlen
	sub r16, r1, r14
.LBB211_10:
	addi r3, sp, 8
	jal r31, strlen
	add r3, r16, r13
	ldw r5, r20+4
	ldw r4, r20+0
	flt.d r6, r18, r4
	bne r6, r0, .LBB211_13
.LBB211_11:
	feq.d r6, r18, r4
	xori r6, r6, 1
	bne r6, r0, .LBB211_38
.LBB211_12:
	lui r6, %hi(.LCPI211_3)
	addi r6, r6, %lo(.LCPI211_3)
	ldw r9, r6+4
	ldw r8, r6+0
	fdiv.d r6, r8, r18
	flt.d r4, r6, r4
	xori r5, r4, 1
	add r4, r0, r0
	bne r5, r0, .LBB211_14
.LBB211_13:
	addi r4, r0, 45
	stb r11+0, r4
	addi r4, r0, 1
.LBB211_14:
	addi r5, r3, -1
	xor r6, r5, r1
	slt r5, r5, r1
	sub r5, r0, r5
	and r5, r6, r5
	xor r7, r1, r5
	addi r5, r0, 1
	blt r7, r5, .LBB211_21
.LBB211_15:
	addi r8, r0, 48
	add r6, r0, r0
.LBB211_16:
	addi r9, sp, 8
	add r9, r9, r6
	ldbu r9, r9+0
	bne r9, r8, .LBB211_19
.LBB211_17:
	addi r6, r6, 1
	bne r7, r6, .LBB211_16
.LBB211_18:
	add r6, r7, r0
.LBB211_19:
	ble r3, r0, .LBB211_22
.LBB211_20:
	add r7, r11, r4
	blt r6, r3, .LBB211_23
	jal r0, .LBB211_29
.LBB211_21:
	add r6, r0, r0
	bgt r3, r0, .LBB211_20
.LBB211_22:
	add r7, r11, r4
	addi r4, r4, 1
	addi r8, r0, 48
	stb r7+0, r8
	add r7, r11, r4
	bge r6, r3, .LBB211_29
.LBB211_23:
	addi r8, r0, 1021
	addi r9, r0, 48
	jal r0, .LBB211_26
.LBB211_24:
	addi r4, r4, 1
	stb r7+0, r10
.LBB211_25:
	addi r6, r6, 1
	add r7, r11, r4
	beq r3, r6, .LBB211_29
.LBB211_26:
	bgtu r4, r8, .LBB211_25
.LBB211_27:
	add r10, r9, r0
	bge r6, r1, .LBB211_24
.LBB211_28:
	addi r10, sp, 8
	add r10, r10, r6
	ldbu r10, r10+0
	jal r0, .LBB211_24
.LBB211_29:
	addi r4, r4, 1
	addi r6, r0, 46
	stb r7+0, r6
	add r6, r11, r4
	blt r12, r5, .LBB211_37
.LBB211_30:
	addi r5, r0, 48
	add r7, r3, r12
	addi r8, r0, 1022
	jal r0, .LBB211_33
.LBB211_31:
	addi r4, r4, 1
	stb r6+0, r9
.LBB211_32:
	addi r3, r3, 1
	add r6, r11, r4
	bge r3, r7, .LBB211_37
.LBB211_33:
	bgt r4, r8, .LBB211_32
.LBB211_34:
	add r9, r5, r0
	blt r3, r0, .LBB211_31
.LBB211_35:
	add r9, r5, r0
	bge r3, r1, .LBB211_31
.LBB211_36:
	addi r9, sp, 8
	add r9, r9, r3
	ldbu r9, r9+0
	jal r0, .LBB211_31
.LBB211_37:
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
.LBB211_38:
	add r4, r0, r0
	jal r0, .LBB211_14
.LBB211_39:
	addi r3, r0, -1
	beq r16, r3, .LBB211_44
.LBB211_40:
	add r21, r1, r0
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	lui r5, %hi(.L.str.124)
	addi r5, r5, %lo(.L.str.124)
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
	bne r1, r3, .LBB211_42
.LBB211_41:
	addi r15, r15, 1
	addi r1, sp, 8
	addi r17, r1, 2
	add r3, r17, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r15, r0
	add r4, r17, r0
	jal r31, memmove
.LBB211_42:
	ble r16, r21, .LBB211_9
.LBB211_43:
	lui r4, %hi(.L.str.122)
	addi r4, r4, %lo(.L.str.122)
	addi r3, sp, 8
	jal r31, strcat
	jal r0, .LBB211_9
.LBB211_44:
	lui r3, %hi(.LCPI211_1)
	addi r3, r3, %lo(.LCPI211_1)
	ldw r17, r3+4
	ldw r16, r3+0
	addi r3, r0, 1
	blt r1, r3, .LBB211_47
.LBB211_45:
	lui r3, %hi(.LCPI211_2)
	addi r3, r3, %lo(.LCPI211_2)
	ldw r5, r3+4
	ldw r4, r3+0
.LBB211_46:
	fmul.d r16, r16, r4
	addi r1, r1, -1
	bne r1, r0, .LBB211_46
.LBB211_47:
	add r3, r18, r0
	add r4, r19, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	flt.d r1, r16, r4
	lui r3, %hi(.L.str.122)
	addi r3, r3, %lo(.L.str.122)
	lui r4, %hi(.L.str.123)
	addi r4, r4, %lo(.L.str.123)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	jal r0, .LBB211_8
.Lfunc_end211:
	.size	fio_fscaled, .Lfunc_end211-fio_fscaled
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
	blt r12, r0, .LBB212_4
.LBB212_1:
	beq r12, r0, .LBB212_3
.LBB212_2:
	addi r3, r12, 1
	bne r1, r3, .LBB212_4
.LBB212_3:
	addi r5, r1, -1
	add r3, r11, r5
	ldb r3, r3+0
	addi r3, r3, -58
	addi r4, r0, -10
	bgeu r3, r4, .LBB212_5
.LBB212_4:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB212_5:
	ldbu r3, r11+0
	addi r4, r0, 43
	beq r3, r4, .LBB212_10
.LBB212_6:
	addi r4, r0, 45
	beq r3, r4, .LBB212_10
.LBB212_7:
	addi r4, r0, 48
	bne r3, r4, .LBB212_4
.LBB212_8:
	ldbu r3, r11+1
	addi r4, r0, 46
	bne r3, r4, .LBB212_4
.LBB212_9:
	addi r4, r11, 1
	add r3, r11, r0
	add r5, r1, r0
	jal r0, .LBB212_13
.LBB212_10:
	ldbu r1, r11+1
	addi r3, r0, 48
	bne r1, r3, .LBB212_4
.LBB212_11:
	ldbu r1, r11+2
	addi r3, r0, 46
	bne r1, r3, .LBB212_4
.LBB212_12:
	addi r3, r11, 1
	addi r4, r11, 2
.LBB212_13:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, memmove
.Lfunc_end212:
	.size	fio_drop_zero, .Lfunc_end212-fio_drop_zero
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_list_real_text
	.type	.LCPI213_0,@object
.LCPI213_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI213_0, 8
	.type	.LCPI213_2,@object
.LCPI213_2:
	.quad	0x3fb999999999999a              # double 0.10000000000000001
	.size	.LCPI213_2, 8
	.type	.LCPI213_3,@object
.LCPI213_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI213_3, 8
	.type	.LCPI213_4,@object
.LCPI213_4:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI213_4, 8
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0
	.type	.LCPI213_1,@object
.LCPI213_1:
	.quad	0x41cdcd6500000000              # double 1.0E+9
	.quad	0x4376345785d8a000              # double 1.0E+17
	.size	.LCPI213_1, 16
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
	lui r1, %hi(.LCPI213_0)
	addi r1, r1, %lo(.LCPI213_0)
	ldw r17, r1+4
	ldw r16, r1+0
	flt.d r1, r14, r16
	sub r1, r0, r1
	feq.d r3, r14, r14
	and r3, r3, r3
	xori r3, r3, 1
	bne r3, r0, .LBB213_14
.LBB213_1:
	add r12, r4, r0
	fsub.d r4, r14, r14
	feq.d r4, r4, r16
	beq r4, r0, .LBB213_14
.LBB213_2:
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
	bne r3, r0, .LBB213_5
.LBB213_3:
	lui r3, %hi(.LCPI213_2)
	addi r3, r3, %lo(.LCPI213_2)
	ldw r9, r3+4
	ldw r8, r3+0
	fle.d r3, r8, r4
	xori r3, r3, 1
	bne r3, r0, .LBB213_17
.LBB213_4:
	andi r1, r1, 8
	lui r3, %hi(.LCPI213_1)
	addi r3, r3, %lo(.LCPI213_1)
	add r1, r3, r1
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r4, r8
	xori r1, r1, 1
	bne r1, r0, .LBB213_17
.LBB213_5:
	addi r19, r0, 1
	lui r1, %hi(.LCPI213_3)
	addi r1, r1, %lo(.LCPI213_3)
	ldw r7, r1+4
	ldw r6, r1+0
	fle.d r1, r6, r4
	xori r3, r1, 1
	add r1, r19, r0
	bne r3, r0, .LBB213_8
.LBB213_6:
	lui r1, %hi(.LCPI213_4)
	addi r1, r1, %lo(.LCPI213_4)
	ldw r9, r1+4
	ldw r8, r1+0
	add r20, r4, r0
	add r21, r5, r0
	add r1, r0, r0
.LBB213_7:
	fdiv.d r20, r20, r8
	addi r1, r1, 1
	fle.d r3, r6, r20
	bne r3, r0, .LBB213_7
.LBB213_8:
	flt.d r3, r4, r6
	feq.d r4, r14, r16
	xori r4, r4, 1
	and r20, r4, r3
	sub r3, r0, r20
	and r3, r1, r3
	xor r1, r1, r3
	sub r6, r18, r1
	lui r5, %hi(.L.str.114)
	addi r5, r5, %lo(.L.str.114)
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
	bne r20, r19, .LBB213_11
.LBB213_9:
	flt.d r13, r14, r16
	add r3, r11, r0
	jal r31, strlen
	add r3, r13, r18
	addi r3, r3, 2
	bleu r1, r3, .LBB213_11
.LBB213_10:
	add r1, r11, r3
	stb r1+0, r0
.LBB213_11:
	addi r4, r0, 46
	add r3, r11, r0
	jal r31, strchr
	add r3, r1, r0
	addi r1, r0, 1
	bne r3, r0, .LBB213_16
.LBB213_12:
	add r13, r1, r0
	add r3, r11, r0
	jal r31, strlen
	addi r1, r1, 1
	bgeu r1, r12, .LBB213_21
.LBB213_13:
	lui r4, %hi(.L.str.115)
	addi r4, r4, %lo(.L.str.115)
	add r3, r11, r0
	jal r31, strcat
	add r1, r13, r0
	jal r0, .LBB213_16
.LBB213_14:
	lui r4, %hi(.L.str.112)
	addi r4, r4, %lo(.L.str.112)
	lui r5, %hi(.L.str.125)
	addi r5, r5, %lo(.L.str.125)
	xor r5, r5, r4
	and r1, r5, r1
	xor r1, r4, r1
	lui r4, %hi(.L.str.111)
	addi r4, r4, %lo(.L.str.111)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r4, r1, r3
	add r3, r11, r0
	jal r31, strcpy
.LBB213_15:
	add r1, r0, r0
.LBB213_16:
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
.LBB213_17:
	addi r6, r18, -1
	lui r5, %hi(.L.str.126)
	addi r5, r5, %lo(.L.str.126)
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
	beq r16, r0, .LBB213_15
.LBB213_18:
	add r3, r1, r0
	add r1, r0, r0
	beq r3, r0, .LBB213_16
.LBB213_19:
	addi r11, r3, 2
	add r3, r11, r0
	jal r31, strlen
	addi r3, r0, 2
	bgt r1, r3, .LBB213_15
.LBB213_20:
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
	jal r0, .LBB213_15
.LBB213_21:
	add r1, r13, r0
	jal r0, .LBB213_16
.Lfunc_end213:
	.size	fio_list_real_text, .Lfunc_end213-fio_list_real_text
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_efmt
	.type	.LCPI214_0,@object
.LCPI214_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI214_0, 8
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
	bgt r4, r0, .LBB214_2
.LBB214_1:
	ble r1, r0, .LBB214_53
.LBB214_2:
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
	lui r5, %hi(.L.str.126)
	addi r5, r5, %lo(.L.str.126)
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
	jal r0, .LBB214_4
.LBB214_3:
	addi r3, r3, 1
.LBB214_4:
	ldbu r6, r3+-1
	beq r6, r0, .LBB214_22
.LBB214_5:
	beq r6, r1, .LBB214_10
.LBB214_6:
	beq r6, r4, .LBB214_10
.LBB214_7:
	beq r6, r16, .LBB214_3
.LBB214_8:
	bgt r15, r5, .LBB214_3
.LBB214_9:
	addi r7, sp, 24
	add r7, r7, r15
	stb r7+0, r6
	addi r15, r15, 1
	jal r0, .LBB214_3
.LBB214_10:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	addi r1, r1, 1
	add r4, r14, r0
	bne r21, r20, .LBB214_12
.LBB214_11:
	addi r4, r14, 1
	stb r14+0, r20
.LBB214_12:
	blt r19, r17, .LBB214_17
.LBB214_13:
	blt r15, r17, .LBB214_23
.LBB214_14:
	xor r3, r19, r15
	slt r5, r19, r15
	sub r5, r0, r5
	and r3, r3, r5
	xor r3, r15, r3
	add r5, r0, r0
.LBB214_15:
	add r6, r4, r5
	addi r7, sp, 24
	add r7, r7, r5
	ldbu r7, r7+0
	stb r6+0, r7
	addi r5, r5, 1
	bne r3, r5, .LBB214_15
.LBB214_16:
	add r4, r4, r5
	jal r0, .LBB214_24
.LBB214_17:
	addi r6, r0, 48
	stb r4+0, r6
	addi r7, r4, 2
	stb r4+1, r16
	addi r5, r0, 1015
	beq r19, r0, .LBB214_29
.LBB214_18:
	sub r3, r7, r14
	bgt r3, r5, .LBB214_29
.LBB214_19:
	sub r3, r4, r14
	addi r10, r3, 3
	addi r4, r0, -2
	addi r8, r0, 1016
	add r9, r19, r0
.LBB214_20:
	addi r3, r7, 1
	stb r7+0, r6
	bgt r9, r4, .LBB214_30
.LBB214_21:
	add lr, r10, r0
	addi r9, r9, 1
	addi r10, r10, 1
	add r7, r3, r0
	blt lr, r8, .LBB214_20
	jal r0, .LBB214_30
.LBB214_22:
	add r1, r17, r0
	add r4, r14, r0
	beq r21, r20, .LBB214_11
	jal r0, .LBB214_12
.LBB214_23:
	add r5, r0, r0
.LBB214_24:
	stb r4+0, r16
	addi r3, r4, 1
	bge r5, r15, .LBB214_36
.LBB214_25:
	sub r6, r3, r14
	addi r7, r0, 1015
	bgt r6, r7, .LBB214_36
.LBB214_26:
	sub r4, r4, r14
	addi r6, r4, 2
	addi r4, r0, 1016
.LBB214_27:
	add r7, r6, r0
	addi r6, sp, 24
	add r6, r6, r5
	ldbu r6, r6+0
	stb r3+0, r6
	addi r5, r5, 1
	addi r3, r3, 1
	bge r5, r15, .LBB214_36
.LBB214_28:
	addi r6, r7, 1
	blt r7, r4, .LBB214_27
	jal r0, .LBB214_36
.LBB214_29:
	add r3, r7, r0
.LBB214_30:
	blt r15, r17, .LBB214_36
.LBB214_31:
	sub r4, r3, r14
	bgt r4, r5, .LBB214_36
.LBB214_32:
	addi r4, r4, 1
	addi r5, r0, 1016
	add r6, r0, r0
.LBB214_33:
	add r7, r3, r6
	addi r8, sp, 24
	add r8, r8, r6
	ldbu r8, r8+0
	stb r7+0, r8
	addi r7, r6, 1
	bge r7, r15, .LBB214_35
.LBB214_34:
	add r8, r4, r6
	add r6, r7, r0
	blt r8, r5, .LBB214_33
.LBB214_35:
	add r3, r3, r7
.LBB214_36:
	lui r4, %hi(.LCPI214_0)
	addi r4, r4, %lo(.LCPI214_0)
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
	bne r1, r0, .LBB214_39
.LBB214_37:
	addi r4, r5, -100
	addi r8, r0, 900
	bgeu r4, r8, .LBB214_39
.LBB214_38:
	add r4, r3, r0
	jal r0, .LBB214_40
.LBB214_39:
	addi r4, r3, 1
	stb r3+0, r11
.LBB214_40:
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
.LBB214_41:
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
	bltu r5, r8, .LBB214_43
.LBB214_42:
	add r5, lr, r0
	bltu r10, r9, .LBB214_41
.LBB214_43:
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
	bge r3, r5, .LBB214_47
.LBB214_44:
	add r6, r6, r3
	addi r7, r0, 48
	add r8, r5, r0
.LBB214_45:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r3, r8, .LBB214_45
.LBB214_46:
	add r3, r5, r0
.LBB214_47:
	blt r1, r17, .LBB214_50
.LBB214_48:
	ble r3, r1, .LBB214_50
.LBB214_49:
	lui r1, %hi(fio_eover)
	stb r1+%lo(fio_eover), r17
.LBB214_50:
	addi r1, r4, 1
	addi r5, sp, 2047
	addi r4, r5, 25
	addi r4, r4, -1
.LBB214_51:
	add r5, r3, r0
	addi r3, r3, -1
	add r6, r4, r5
	ldbu r6, r6+0
	stb r1+0, r6
	addi r1, r1, 1
	bgt r5, r17, .LBB214_51
.LBB214_52:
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
.LBB214_53:
	jal r31, fio_flush_line
	lui r4, %hi(.L.str.127)
	addi r4, r4, %lo(.L.str.127)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end214:
	.size	fio_efmt, .Lfunc_end214-fio_efmt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_esn
	.type	.LCPI215_0,@object
.LCPI215_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI215_0, 8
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
	lui r5, %hi(.L.str.128)
	addi r5, r5, %lo(.L.str.128)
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
	lui r3, %hi(.LCPI215_0)
	addi r3, r3, %lo(.LCPI215_0)
	ldw r27, r3+4
	ldw r26, r3+0
	feq.d r3, r14, r26
	bne r3, r0, .LBB215_3
.LBB215_1:
	beq r1, r0, .LBB215_3
.LBB215_2:
	addi r3, r1, 1
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	add r16, r1, r0
.LBB215_3:
	xori r24, r17, 500
	lui r20, 699051
	beq r13, r0, .LBB215_6
.LBB215_4:
	addi r1, r0, -2
	blt r16, r0, .LBB215_7
.LBB215_5:
	addi r3, r20, -1365
	mulhu r3, r16, r3
	and r1, r3, r1
	srli r3, r3, 1
	add r1, r1, r3
	sub r1, r16, r1
	sub r1, r1, r16
	jal r0, .LBB215_8
.LBB215_6:
	addi r21, r0, 1
	jal r0, .LBB215_9
.LBB215_7:
	addi r3, r0, 2
	sub r3, r3, r16
	addi r4, r20, -1365
	mulhu r3, r3, r4
	and r1, r3, r1
	srli r3, r3, 1
	add r1, r1, r3
.LBB215_8:
	add r1, r16, r1
	addi r21, r1, 1
.LBB215_9:
	add r1, r24, r21
	addi r6, r1, -1
	lui r5, %hi(.L.str.126)
	addi r5, r5, %lo(.L.str.126)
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
	jal r0, .LBB215_11
.LBB215_10:
	addi r3, r3, 1
.LBB215_11:
	ldbu r4, r3+-1
	beq r4, r0, .LBB215_17
.LBB215_12:
	beq r4, r11, .LBB215_16
.LBB215_13:
	beq r4, r18, .LBB215_10
.LBB215_14:
	bgt r17, r1, .LBB215_10
.LBB215_15:
	addi r5, r17, 1
	addi r6, sp, 8
	add r6, r6, r17
	stb r6+0, r4
	add r17, r5, r0
	jal r0, .LBB215_10
.LBB215_16:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	jal r0, .LBB215_18
.LBB215_17:
	add r1, r0, r0
.LBB215_18:
	feq.d r3, r14, r26
	sub r3, r0, r3
	and r3, r1, r3
	xor r1, r1, r3
	beq r13, r0, .LBB215_29
.LBB215_19:
	beq r1, r16, .LBB215_27
.LBB215_20:
	blt r1, r0, .LBB215_22
.LBB215_21:
	addi r3, r20, -1365
	mulhu r3, r1, r3
	addi r4, r0, -2
	and r4, r3, r4
	srli r3, r3, 1
	add r3, r4, r3
	sub r3, r1, r3
	sub r3, r3, r1
	jal r0, .LBB215_23
.LBB215_22:
	addi r3, r0, 2
	sub r3, r3, r1
	addi r4, r20, -1365
	mulhu r3, r3, r4
	addi r4, r0, -2
	and r4, r3, r4
	srli r3, r3, 1
	add r3, r4, r3
.LBB215_23:
	add r3, r1, r3
	addi r21, r3, 1
	add r3, r21, r24
	xori r4, r3, 1023
	addi r5, r0, 1023
	slt r5, r3, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r4, r4, 1023
	bge r17, r4, .LBB215_26
.LBB215_24:
	addi r5, r0, 48
.LBB215_25:
	add r6, r17, r0
	addi r17, r17, 1
	addi r7, sp, 8
	add r6, r7, r6
	stb r6+0, r5
	bne r4, r17, .LBB215_25
.LBB215_26:
	xor r4, r17, r3
	slt r5, r17, r3
	sub r5, r0, r5
	and r4, r4, r5
	xor r17, r3, r4
.LBB215_27:
	blt r1, r0, .LBB215_57
.LBB215_28:
	addi r3, r20, -1365
	mulhu r1, r1, r3
	addi r3, r0, -2
	and r3, r1, r3
	srli r1, r1, 1
	add r1, r3, r1
.LBB215_29:
	add r5, r12, r0
	bne r23, r22, .LBB215_31
.LBB215_30:
	addi r5, r12, 1
	stb r12+0, r22
.LBB215_31:
	xor r3, r21, r17
	slt r4, r21, r17
	sub r4, r0, r4
	and r3, r3, r4
	xor r6, r17, r3
	add r4, r0, r0
	addi r3, r0, 1
	blt r6, r3, .LBB215_34
.LBB215_32:
	add r7, r5, r4
	addi r8, sp, 8
	add r8, r8, r4
	ldbu r8, r8+0
	stb r7+0, r8
	addi r4, r4, 1
	bne r6, r4, .LBB215_32
.LBB215_33:
	add r5, r5, r4
.LBB215_34:
	stb r5+0, r18
	addi r6, r5, 1
	bge r4, r17, .LBB215_40
.LBB215_35:
	sub r7, r6, r12
	addi r8, r0, 1015
	bgt r7, r8, .LBB215_40
.LBB215_36:
	sub r5, r5, r12
	addi r7, r5, 2
	addi r5, r0, 1016
.LBB215_37:
	add r8, r7, r0
	addi r7, sp, 8
	add r7, r7, r4
	ldbu r7, r7+0
	stb r6+0, r7
	addi r4, r4, 1
	addi r6, r6, 1
	bge r4, r17, .LBB215_39
.LBB215_38:
	addi r7, r8, 1
	blt r8, r5, .LBB215_37
.LBB215_39:
	addi r5, r6, -1
.LBB215_40:
	srai r4, r1, 31
	xor r7, r1, r4
	sub r7, r7, r4
	lui r4, %hi(fio_e)
	ldw r4, r4+%lo(fio_e)
	addi r8, r0, 100
	sltu r8, r7, r8
	bne r4, r0, .LBB215_43
.LBB215_41:
	addi r9, r7, -100
	addi r10, r0, 900
	bgeu r9, r10, .LBB215_43
.LBB215_42:
	add r5, r6, r0
	jal r0, .LBB215_44
.LBB215_43:
	addi r5, r5, 2
	stb r6+0, r11
.LBB215_44:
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
.LBB215_45:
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
	bltu r7, r9, .LBB215_47
.LBB215_46:
	add r7, r11, r0
	bltu lr, r10, .LBB215_45
.LBB215_47:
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
	bge r1, r6, .LBB215_51
.LBB215_48:
	add r7, r7, r1
	addi r8, r0, 48
	add r9, r6, r0
.LBB215_49:
	stb r7+0, r8
	addi r7, r7, 1
	addi r9, r9, -1
	bne r1, r9, .LBB215_49
.LBB215_50:
	add r1, r6, r0
.LBB215_51:
	blt r4, r3, .LBB215_54
.LBB215_52:
	ble r1, r4, .LBB215_54
.LBB215_53:
	lui r4, %hi(fio_eover)
	stb r4+%lo(fio_eover), r3
.LBB215_54:
	addi r4, r5, 1
	addi r6, sp, 2047
	addi r5, r6, 25
	addi r5, r5, -1
.LBB215_55:
	add r6, r1, r0
	addi r1, r1, -1
	add r7, r5, r6
	ldbu r7, r7+0
	stb r4+0, r7
	addi r4, r4, 1
	bgt r6, r3, .LBB215_55
.LBB215_56:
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
.LBB215_57:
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
	beq r23, r22, .LBB215_30
	jal r0, .LBB215_31
.Lfunc_end215:
	.size	fio_esn, .Lfunc_end215-fio_esn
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
	beq r1, r0, .LBB216_3
.LBB216_1:
	addi r3, sp, 4
	addi r14, r3, 1
.LBB216_2:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r14+0
	addi r14, r14, 1
	bne r1, r0, .LBB216_2
.LBB216_3:
	addi r3, r0, 44
	jal r31, fio_putc
	addi r3, sp, 4
	addi r4, r0, 64
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, fio_list_real_text
	ldbu r1, sp+4
	beq r1, r0, .LBB216_6
.LBB216_4:
	addi r3, sp, 4
	addi r12, r3, 1
.LBB216_5:
	slli r1, r1, 24
	srai r3, r1, 24
	jal r31, fio_putc
	ldbu r1, r12+0
	addi r12, r12, 1
	bne r1, r0, .LBB216_5
.LBB216_6:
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
	blt r11, r3, .LBB216_15
.LBB216_7:
	add r1, r11, r1
	lui r19, %hi(fio_linecap)
	ldw r13, r19+%lo(fio_linecap)
	lui r18, %hi(fio_line)
	blt r1, r13, .LBB216_14
.LBB216_8:
	addi r14, r1, 1
	lui r3, 262144
	addi r3, r3, -1
.LBB216_9:
	sgt r4, r13, r3
	slli r5, r13, 1
	xor r6, r14, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r13, r5, r4
	ble r13, r1, .LBB216_9
.LBB216_10:
	add r3, r13, r0
	jal r31, malloc
	beq r1, r0, .LBB216_16
.LBB216_11:
	add r15, r1, r0
	ldw r4, r18+%lo(fio_line)
	ldw r5, r19+%lo(fio_linecap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r18+%lo(fio_line)
	lui r1, %hi(fio_line0)
	addi r1, r1, %lo(fio_line0)
	beq r3, r1, .LBB216_13
.LBB216_12:
	jal r31, free
.LBB216_13:
	stw r18+%lo(fio_line), r15
	stw r19+%lo(fio_linecap), r13
.LBB216_14:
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
.LBB216_15:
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
.LBB216_16:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r14, r0
	jal r31, fio_die
.Lfunc_end216:
	.size	fio_list_cplx, .Lfunc_end216-fio_list_cplx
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
	beq r1, r0, .LBB217_7
.LBB217_1:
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
	jal r0, .LBB217_3
.LBB217_2:
	ldbu r1, r15+0
	addi r15, r15, 1
	beq r1, r0, .LBB217_8
.LBB217_3:
	andi r3, r1, 255
	jal r31, toupper
	beq r1, r16, .LBB217_2
.LBB217_4:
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
	bge r20, r11, .LBB217_10
.LBB217_5:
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
	beq r1, r0, .LBB217_9
.LBB217_6:
	mulhu r1, r12, r11
	mul r3, r19, r11
	mul r4, r12, r11
	add r12, r4, r20
	sltu r4, r12, r4
	add r1, r1, r3
	add r19, r1, r4
	jal r0, .LBB217_2
.LBB217_7:
	add r12, r0, r0
	add r19, r0, r0
.LBB217_8:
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
.LBB217_9:
	lui r4, %hi(.L.str.137)
	addi r4, r4, %lo(.L.str.137)
	addi r3, r0, 2
	addi r5, sp, 8
	jal r31, fio_die
.LBB217_10:
	ldb r5, r15+-1
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end217:
	.size	fio_in_base, .Lfunc_end217-fio_in_base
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
	blt r1, r12, .LBB218_2
.LBB218_1:
	addi r1, r1, -1
	stw r19+%lo(fio_l_nulls), r1
	addi r11, r0, 2
	jal r0, .LBB218_5
.LBB218_2:
	lui r20, %hi(fio_l_pending)
	ldw r1, r20+%lo(fio_l_pending)
	blt r1, r12, .LBB218_6
.LBB218_3:
	addi r1, r1, -1
	stw r20+%lo(fio_l_pending), r1
	lui r1, %hi(fio_l_rep)
	addi r3, r0, 1
	stb r1+%lo(fio_l_rep), r3
.LBB218_4:
	add r11, r0, r0
.LBB218_5:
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
.LBB218_6:
	lui r1, %hi(fio_l_rep)
	stb r1+%lo(fio_l_rep), r0
	lui r16, %hi(fio_rpos)
	lui r17, %hi(fio_rlen)
	lui r18, %hi(fio_rec)
	addi r21, r0, 38
	lui r13, %hi(.LJTI218_0)
	addi r13, r13, %lo(.LJTI218_0)
	lui r15, %hi(fio_l_after)
	addi r11, r0, 2
	jal r0, .LBB218_8
.LBB218_7:
	jal r31, fio_getrec
	bne r1, r0, .LBB218_70
.LBB218_8:
	ldw r6, r16+%lo(fio_rpos)
	ldw r5, r17+%lo(fio_rlen)
	bge r6, r5, .LBB218_7
.LBB218_9:
	ldw r4, r18+%lo(fio_rec)
	add r1, r4, r6
	ldbu r3, r1+0
	addi r1, r3, -9
	bgtu r1, r21, .LBB218_14
.LBB218_10:
	slli r1, r1, 2
	add r1, r13, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB218_11:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	jal r0, .LBB218_8
.LBB218_12:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	ldbu r1, r15+%lo(fio_l_after)
	bne r1, r12, .LBB218_5
.LBB218_13:
	stb r15+%lo(fio_l_after), r0
	jal r0, .LBB218_8
.LBB218_14:
	lui r1, %hi(fio_l_quoted)
	stb r1+%lo(fio_l_quoted), r0
	add r8, r6, r0
	add r7, r0, r0
	bge r6, r5, .LBB218_19
.LBB218_15:
	addi r9, r0, 9
	lui r7, 24414
	addi r10, r7, 256
	addi lr, r0, 10
	add r7, r0, r0
	add r8, r6, r0
.LBB218_16:
	add r12, r4, r8
	ldb r12, r12+0
	addi r12, r12, -48
	bgtu r12, r9, .LBB218_19
.LBB218_17:
	slt r13, r7, r10
	mul r14, r7, lr
	add r12, r12, r14
	xor r12, r12, r7
	sub r13, r0, r13
	and r12, r12, r13
	xor r7, r7, r12
	addi r8, r8, 1
	bne r5, r8, .LBB218_16
.LBB218_18:
	add r8, r5, r0
.LBB218_19:
	ble r8, r6, .LBB218_26
.LBB218_20:
	addi r6, r8, 1
	bge r6, r5, .LBB218_26
.LBB218_21:
	add r5, r4, r8
	ldbu r5, r5+0
	addi r8, r0, 42
	bne r5, r8, .LBB218_26
.LBB218_22:
	add r4, r4, r6
	ldbu r4, r4+0
	addi r5, r0, 39
	beq r4, r5, .LBB218_24
.LBB218_23:
	addi r5, r0, 34
	bne r4, r5, .LBB218_26
.LBB218_24:
	beq r7, r0, .LBB218_73
.LBB218_25:
	addi r3, r7, -1
	stw r20+%lo(fio_l_pending), r3
	stw r16+%lo(fio_rpos), r6
	ldw r3, r18+%lo(fio_rec)
	add r3, r3, r6
	ldbu r3, r3+0
.LBB218_26:
	andi r14, r3, 255
	addi r3, r0, 34
	beq r14, r3, .LBB218_28
.LBB218_27:
	addi r3, r0, 39
	bne r14, r3, .LBB218_46
.LBB218_28:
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
	jal r0, .LBB218_31
.LBB218_29:
	stw r20+%lo(fio_ltok), r13
	stw r21+%lo(fio_ltokcap), r11
.LBB218_30:
	ldw r3, r20+%lo(fio_ltok)
	addi r1, r24, 1
	add r3, r3, r24
	stb r3+0, r25
.LBB218_31:
	add r24, r1, r0
.LBB218_32:
	ldw r1, r16+%lo(fio_rpos)
	ldw r3, r17+%lo(fio_rlen)
	blt r1, r3, .LBB218_34
.LBB218_33:
	jal r31, fio_getrec
	beq r1, r0, .LBB218_32
	jal r0, .LBB218_70
.LBB218_34:
	ldw r4, r18+%lo(fio_rec)
	addi r5, r1, 1
	stw r16+%lo(fio_rpos), r5
	add r6, r4, r1
	ldbu r25, r6+0
	bne r25, r14, .LBB218_38
.LBB218_35:
	bge r5, r3, .LBB218_45
.LBB218_36:
	add r3, r4, r5
	ldbu r3, r3+0
	bne r3, r14, .LBB218_45
.LBB218_37:
	addi r1, r1, 2
	stw r16+%lo(fio_rpos), r1
.LBB218_38:
	ldw r11, r21+%lo(fio_ltokcap)
	addi r1, r11, -1
	blt r24, r1, .LBB218_30
.LBB218_39:
	addi r12, r24, 2
	ble r12, r11, .LBB218_30
.LBB218_40:
	sgt r1, r11, r22
	slli r3, r11, 1
	xor r4, r12, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r11, r3, r1
	blt r11, r12, .LBB218_40
.LBB218_41:
	add r3, r11, r0
	jal r31, malloc
	beq r1, r0, .LBB218_71
.LBB218_42:
	add r13, r1, r0
	ldw r4, r20+%lo(fio_ltok)
	ldw r5, r21+%lo(fio_ltokcap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r20+%lo(fio_ltok)
	beq r3, r23, .LBB218_29
.LBB218_43:
	jal r31, free
	jal r0, .LBB218_29
.LBB218_44:
	addi r1, r6, 1
	stw r16+%lo(fio_rpos), r1
	add r11, r12, r0
	jal r0, .LBB218_5
.LBB218_45:
	ldw r1, r20+%lo(fio_ltok)
	add r1, r1, r24
	stb r1+0, r0
	stb r15+%lo(fio_l_after), r19
	jal r0, .LBB218_4
.LBB218_46:
	ldw r1, r16+%lo(fio_rpos)
	ldw r3, r17+%lo(fio_rlen)
	lui r22, %hi(fio_ltok)
	bge r1, r3, .LBB218_58
.LBB218_47:
	lui r23, %hi(fio_ltokcap)
	lui r3, 262144
	addi r24, r3, -1
	lui r25, %hi(fio_ltok0)
	addi r25, r25, %lo(fio_ltok0)
	lui r26, %hi(.LJTI218_1)
	addi r26, r26, %lo(.LJTI218_1)
	add r4, r0, r0
	jal r0, .LBB218_50
.LBB218_48:
	stw r22+%lo(fio_ltok), r14
	stw r23+%lo(fio_ltokcap), r12
.LBB218_49:
	ldw r1, r22+%lo(fio_ltok)
	addi r4, r27, 1
	add r1, r1, r27
	stb r1+0, r28
	ldw r1, r16+%lo(fio_rpos)
	addi r1, r1, 1
	stw r16+%lo(fio_rpos), r1
	ldw r3, r17+%lo(fio_rlen)
	bge r1, r3, .LBB218_59
.LBB218_50:
	add r27, r4, r0
	ldw r3, r18+%lo(fio_rec)
	add r1, r3, r1
	ldbu r28, r1+0
	addi r1, r28, -9
	bgtu r1, r21, .LBB218_52
.LBB218_51:
	slli r1, r1, 2
	add r1, r26, r1
	ldw r1, r1+0
	add r4, r27, r0
	jalr r0, r1, 0
.LBB218_52:
	ldw r12, r23+%lo(fio_ltokcap)
	addi r1, r12, -1
	blt r27, r1, .LBB218_49
.LBB218_53:
	addi r13, r27, 2
	ble r13, r12, .LBB218_49
.LBB218_54:
	sgt r1, r12, r24
	slli r3, r12, 1
	xor r4, r13, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r12, r3, r1
	blt r12, r13, .LBB218_54
.LBB218_55:
	add r3, r12, r0
	jal r31, malloc
	beq r1, r0, .LBB218_72
.LBB218_56:
	add r14, r1, r0
	ldw r4, r22+%lo(fio_ltok)
	ldw r5, r23+%lo(fio_ltokcap)
	add r3, r1, r0
	jal r31, memcpy
	ldw r3, r22+%lo(fio_ltok)
	beq r3, r25, .LBB218_48
.LBB218_57:
	jal r31, free
	jal r0, .LBB218_48
.LBB218_58:
	add r4, r0, r0
.LBB218_59:
	ldw r3, r22+%lo(fio_ltok)
	add r1, r3, r4
	stb r1+0, r0
	addi r1, r0, 1
	stb r15+%lo(fio_l_after), r1
	addi r4, r0, -11
	add r13, r0, r0
.LBB218_60:
	add r5, r3, r13
	ldb r5, r5+0
	addi r6, r5, -58
	addi r13, r13, 1
	bgtu r6, r4, .LBB218_60
.LBB218_61:
	beq r13, r1, .LBB218_4
.LBB218_62:
	addi r1, r0, 42
	bne r5, r1, .LBB218_4
.LBB218_63:
	addi r5, r0, 10
	add r4, r0, r0
	jal r31, strtol
	beq r1, r0, .LBB218_73
.LBB218_64:
	ldw r12, r22+%lo(fio_ltok)
	add r13, r12, r13
	ldbu r14, r13+0
	beq r14, r0, .LBB218_68
.LBB218_65:
	addi r3, r0, 2
	blt r1, r3, .LBB218_67
.LBB218_66:
	addi r1, r1, -1
	stw r20+%lo(fio_l_pending), r1
.LBB218_67:
	add r3, r13, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r13, r0
	jal r31, memmove
	jal r0, .LBB218_69
.LBB218_68:
	addi r1, r1, -1
	stw r19+%lo(fio_l_nulls), r1
.LBB218_69:
	bne r14, r0, .LBB218_4
	jal r0, .LBB218_5
.LBB218_70:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, r0, 1
	jal r31, fio_die
.LBB218_71:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r12, r0
	jal r31, fio_die
.LBB218_72:
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	addi r3, r0, 2
	add r5, r13, r0
	jal r31, fio_die
.LBB218_73:
	lui r4, %hi(.L.str.133)
	addi r4, r4, %lo(.L.str.133)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end218:
	.size	fio_list_tok, .Lfunc_end218-fio_list_tok
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI218_0,@object
.LJTI218_0:
	.word	.LBB218_11
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_11
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_12
	.word	.LBB218_14
	.word	.LBB218_14
	.word	.LBB218_44
	.size	.LJTI218_0, 156
	.type	.LJTI218_1,@object
.LJTI218_1:
	.word	.LBB218_59
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_59
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_59
	.word	.LBB218_52
	.word	.LBB218_52
	.word	.LBB218_59
	.size	.LJTI218_1, 156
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
	blt r4, r5, .LBB219_14
.LBB219_1:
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
	jal r0, .LBB219_5
.LBB219_2:
	addi r18, r9, 1
	add r9, r3, r9
	stb r9+0, r19
	add r9, r18, r0
.LBB219_3:
	add r18, r5, r0
.LBB219_4:
	addi r17, r17, 1
	beq r4, r17, .LBB219_16
.LBB219_5:
	add r20, r7, r17
	add r19, r11, r0
	bge r20, r8, .LBB219_7
.LBB219_6:
	add r19, lr, r17
	ldb r19, r19+0
.LBB219_7:
	beq r19, r12, .LBB219_11
.LBB219_8:
	beq r19, r11, .LBB219_11
.LBB219_9:
	beq r19, r15, .LBB219_15
.LBB219_10:
	ble r9, r16, .LBB219_2
	jal r0, .LBB219_3
.LBB219_11:
	beq r10, r0, .LBB219_4
.LBB219_12:
	beq r18, r0, .LBB219_4
.LBB219_13:
	add r19, r13, r0
	blt r9, r14, .LBB219_2
	jal r0, .LBB219_4
.LBB219_14:
	add r9, r0, r0
	jal r0, .LBB219_16
.LBB219_15:
	addi r4, r17, 1
.LBB219_16:
	add r3, r3, r9
	stb r3+0, r0
	lui r3, %hi(fio_noadv)
	ldw r3, r3+%lo(fio_noadv)
	beq r3, r0, .LBB219_20
.LBB219_17:
	lui r3, %hi(fio_reading)
	ldbu r3, r3+%lo(fio_reading)
	andi r3, r3, 1
	beq r3, r0, .LBB219_20
.LBB219_18:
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
	ble r4, r3, .LBB219_20
.LBB219_19:
	lui r3, %hi(fio_eor)
	stb r3+%lo(fio_eor), r5
.LBB219_20:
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
.Lfunc_end219:
	.size	fio_field_in, .Lfunc_end219-fio_field_in
                                        # -- End function
	.p2align	2                               # -- Begin function fio_list_real
	.type	fio_list_real,@function
fio_list_real:                          # @fio_list_real
# %bb.0:
	addi sp, sp, -288
	stw sp+0, lr
	stw sp+284, r11
	stw sp+280, r12
	stw sp+276, r13
	stw sp+272, r14
	stw sp+268, r15
	lui r1, %hi(fio_l_quoted)
	ldbu r1, r1+%lo(fio_l_quoted)
	lui r13, %hi(fio_ltok)
	bne r1, r0, .LBB220_21
.LBB220_1:
	ldw r3, r13+%lo(fio_ltok)
	jal r31, strlen
	addi r3, r0, 255
	bgtu r1, r3, .LBB220_21
.LBB220_2:
	ldw r1, r13+%lo(fio_ltok)
	addi r3, r0, 9
	addi r4, r0, 32
	addi r5, r0, 68
	addi r6, r0, 81
	add r7, r0, r0
	jal r0, .LBB220_4
.LBB220_3:
	addi r1, r1, 1
.LBB220_4:
	ldbu r8, r1+0
	beq r8, r3, .LBB220_3
.LBB220_5:
	beq r8, r4, .LBB220_3
.LBB220_6:
	beq r8, r0, .LBB220_8
.LBB220_7:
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
	addi r10, sp, 11
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
	jal r0, .LBB220_3
.LBB220_8:
	addi r1, sp, 11
	add r1, r1, r7
	stb r1+0, r0
	lui r14, %hi(fio_rd_single)
	ldbu r1, r14+%lo(fio_rd_single)
	addi r3, sp, 11
	addi r4, sp, 4
	addi r15, r0, 1
	bne r1, r15, .LBB220_10
.LBB220_9:
	jal r31, strtof
	fcvt.d.s r4, r1
	jal r0, .LBB220_11
.LBB220_10:
	jal r31, strtod
	add r4, r1, r0
	add r5, r2, r0
.LBB220_11:
	ldw r11, sp+4
	addi r1, sp, 11
	beq r11, r1, .LBB220_18
.LBB220_12:
	ldbu r1, r11+0
	addi r3, r0, 45
	beq r1, r3, .LBB220_14
.LBB220_13:
	addi r3, r0, 43
	bne r1, r3, .LBB220_18
.LBB220_14:
	ldb r1, r11+1
	addi r1, r1, -58
	addi r3, r0, -10
	bltu r1, r3, .LBB220_18
.LBB220_15:
	addi r12, r11, 1
	add r3, r11, r0
	jal r31, strlen
	addi r5, r1, 1
	add r3, r12, r0
	add r4, r11, r0
	jal r31, memmove
	ldw r1, sp+4
	addi r3, r0, 69
	stb r1+0, r3
	ldbu r1, r14+%lo(fio_rd_single)
	bne r1, r15, .LBB220_17
.LBB220_16:
	addi r3, sp, 11
	addi r4, sp, 4
	jal r31, strtof
	fcvt.d.s r4, r1
	jal r0, .LBB220_18
.LBB220_17:
	addi r3, sp, 11
	addi r4, sp, 4
	jal r31, strtod
	add r4, r1, r0
	add r5, r2, r0
.LBB220_18:
	ldw r1, sp+4
	addi r3, sp, 11
	beq r1, r3, .LBB220_21
.LBB220_19:
	ldbu r1, r1+0
	bne r1, r0, .LBB220_21
.LBB220_20:
	add r1, r4, r0
	add r2, r5, r0
	ldw r15, sp+268
	ldw r14, sp+272
	ldw r13, sp+276
	ldw r12, sp+280
	ldw r11, sp+284
	ldw lr, sp+0
	addi sp, sp, 288
	jalr r0, r31, 0
.LBB220_21:
	ldw r5, r13+%lo(fio_ltok)
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	addi r3, r0, 2
	jal r31, fio_die
.Lfunc_end220:
	.size	fio_list_real, .Lfunc_end220-fio_list_real
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_in_real
	.type	.LCPI221_0,@object
.LCPI221_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI221_0, 8
	.type	.LCPI221_1,@object
.LCPI221_1:
	.quad	0x7ff0000000000000              # double +Inf
	.size	.LCPI221_1, 8
	.type	.LCPI221_2,@object
.LCPI221_2:
	.quad	0xfff0000000000000              # double -Inf
	.size	.LCPI221_2, 8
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
	lui r1, %hi(.LCPI221_0)
	addi r1, r1, %lo(.LCPI221_0)
	ldw r15, r1+4
	ldw r14, r1+0
	beq r3, r0, .LBB221_8
.LBB221_1:
	addi r4, sp, 2047
	addi r1, r4, 25
	addi r13, r0, 45
	beq r3, r13, .LBB221_9
.LBB221_2:
	lui r4, %hi(.LCPI221_1)
	addi r4, r4, %lo(.LCPI221_1)
	ldw r17, r4+4
	ldw r16, r4+0
	addi r4, r0, 43
	bne r3, r4, .LBB221_4
.LBB221_3:
	addi r3, sp, 2047
	addi r1, r3, 25
	addi r1, r1, 1
.LBB221_4:
	ldbu r3, r1+0
	beq r3, r0, .LBB221_10
.LBB221_5:
	addi r18, r1, 1
	addi r19, r0, 14
	add r1, r0, r0
.LBB221_6:
	add r20, r1, r0
	andi r3, r3, 255
	jal r31, toupper
	addi r3, sp, 1048
	add r3, r3, r20
	stb r3+0, r1
	addi r1, r20, 1
	add r3, r18, r20
	ldbu r3, r3+0
	beq r3, r0, .LBB221_11
.LBB221_7:
	bltu r20, r19, .LBB221_6
	jal r0, .LBB221_11
.LBB221_8:
	add r16, r14, r0
	add r17, r15, r0
	jal r0, .LBB221_74
.LBB221_9:
	addi r3, sp, 2047
	addi r1, r3, 25
	addi r1, r1, 1
	lui r3, %hi(.LCPI221_2)
	addi r3, r3, %lo(.LCPI221_2)
	ldw r17, r3+4
	ldw r16, r3+0
	ldbu r3, r1+0
	bne r3, r0, .LBB221_5
.LBB221_10:
	add r1, r0, r0
.LBB221_11:
	addi r3, sp, 1048
	add r1, r3, r1
	stb r1+0, r0
	lui r4, %hi(.L.str.140)
	addi r4, r4, %lo(.L.str.140)
	jal r31, strcmp
	beq r1, r0, .LBB221_18
.LBB221_12:
	lui r4, %hi(.L.str.141)
	addi r4, r4, %lo(.L.str.141)
	addi r3, sp, 1048
	jal r31, strcmp
	beq r1, r0, .LBB221_18
.LBB221_13:
	lui r4, %hi(.L.str.142)
	addi r4, r4, %lo(.L.str.142)
	addi r3, sp, 1048
	addi r5, r0, 3
	jal r31, strncmp
	addi r3, r0, 1
	beq r1, r0, .LBB221_15
.LBB221_14:
                                        # implicit-def: $r16_r17
	jal r0, .LBB221_19
.LBB221_15:
	ldbu r1, sp+1051
	addi r4, r0, 40
	beq r1, r4, .LBB221_17
.LBB221_16:
                                        # implicit-def: $r16_r17
	bne r1, r0, .LBB221_19
.LBB221_17:
	lui r3, %hi(.L.str.68)
	addi r3, r3, %lo(.L.str.68)
	jal r31, nan
	add r16, r1, r0
	add r17, r2, r0
.LBB221_18:
	add r3, r0, r0
.LBB221_19:
	beq r3, r0, .LBB221_74
.LBB221_20:
	addi r3, sp, 2047
	ldbu r1, r3+25
	addi r4, r0, 1
	addi r6, r0, 43
	beq r1, r6, .LBB221_23
.LBB221_21:
	bne r1, r13, .LBB221_24
.LBB221_22:
	addi r5, r0, 1
	add r3, r0, r0
	jal r0, .LBB221_26
.LBB221_23:
	add r5, r4, r0
	jal r0, .LBB221_25
.LBB221_24:
	add r5, r0, r0
.LBB221_25:
	add r3, r4, r0
.LBB221_26:
	addi r7, sp, 2047
	addi r1, r7, 25
	or  r1, r1, r5
	ldbu r21, r1+0
	beq r21, r0, .LBB221_45
.LBB221_27:
	addi r7, r0, 1
	addi r9, r0, 46
	addi r10, r0, -10
	addi lr, r0, 70
	lui r16, %hi(.LJTI221_0)
	addi r16, r16, %lo(.LJTI221_0)
	addi r17, r0, -1
	add r4, r7, r0
	add r8, r0, r0
	add r19, r0, r0
	add r1, r0, r0
.LBB221_28:
	andi r18, r21, 255
	bne r18, r9, .LBB221_30
.LBB221_29:
	add r20, r7, r0
	add r18, r7, r0
	beq r19, r0, .LBB221_42
	jal r0, .LBB221_75
.LBB221_30:
	slli r20, r21, 24
	srai r20, r20, 24
	addi r20, r20, -58
	bgeu r20, r10, .LBB221_37
.LBB221_31:
	addi r18, r18, -43
	bgtu r18, lr, .LBB221_75
.LBB221_32:
	slli r18, r18, 2
	add r18, r16, r18
	ldw r21, r18+0
	add r20, r19, r0
	add r18, r0, r0
	jalr r0, r21, 0
.LBB221_33:
	addi r18, r5, 1
	addi r21, sp, 2047
	addi r20, r21, 25
	add r20, r20, r18
	ldbu r20, r20+0
	beq r20, r6, .LBB221_40
.LBB221_34:
	bne r20, r13, .LBB221_41
.LBB221_35:
	add r5, r18, r0
.LBB221_36:
	add r20, r19, r0
	add r18, r0, r0
	add r4, r17, r0
	jal r0, .LBB221_42
.LBB221_37:
	addi r18, r0, 1022
	bgt r1, r18, .LBB221_39
.LBB221_38:
	addi r18, r1, 1
	addi r20, sp, 1048
	add r1, r20, r1
	stb r1+0, r21
	add r1, r18, r0
.LBB221_39:
	addi r18, r0, 0
	sne r18, r19, r18
	add r8, r8, r18
	add r20, r19, r0
	add r18, r7, r0
	jal r0, .LBB221_42
.LBB221_40:
	add r5, r18, r0
.LBB221_41:
	add r20, r19, r0
	add r18, r0, r0
.LBB221_42:
	addi r5, r5, 1
	addi r21, sp, 2047
	addi r19, r21, 25
	add r19, r19, r5
	ldbu r21, r19+0
	beq r21, r0, .LBB221_44
.LBB221_43:
	add r19, r20, r0
	bne r18, r0, .LBB221_28
.LBB221_44:
	addi r7, r0, 0
	seq r6, r21, r7
	seq r7, r20, r7
	xor r9, r11, r8
	sub r7, r0, r7
	and r7, r9, r7
	xor r11, r8, r7
	beq r18, r0, .LBB221_46
	jal r0, .LBB221_52
.LBB221_45:
	add r1, r0, r0
	add r6, r4, r0
	add r18, r4, r0
	bne r18, r0, .LBB221_52
.LBB221_46:
	addi r7, r0, 0
	sgt r7, r1, r7
	and r6, r7, r6
	bne r6, r0, .LBB221_75
.LBB221_47:
	addi r7, sp, 2047
	addi r6, r7, 25
	add r6, r6, r5
	ldbu r6, r6+0
	beq r6, r0, .LBB221_52
.LBB221_48:
	addi r8, sp, 2047
	addi r7, r8, 25
	add r5, r5, r7
	addi r5, r5, 1
	addi r7, r0, 10
	add r8, r0, r0
.LBB221_49:
	slli r6, r6, 24
	srai r6, r6, 24
	addi r6, r6, -48
	bgeu r6, r7, .LBB221_75
.LBB221_50:
	mul r8, r8, r7
	add r8, r6, r8
	ldbu r6, r5+0
	addi r5, r5, 1
	bne r6, r0, .LBB221_49
.LBB221_51:
	mul r6, r8, r4
	jal r0, .LBB221_53
.LBB221_52:
	add r6, r0, r0
.LBB221_53:
	addi r4, sp, 1048
	add r4, r4, r1
	stb r4+0, r0
	add r16, r14, r0
	add r17, r15, r0
	beq r1, r0, .LBB221_74
.LBB221_54:
	sub r5, r1, r11
	lui r4, %hi(fio_scale)
	ldw r4, r4+%lo(fio_scale)
	sub r7, r0, r18
	and r8, r4, r7
	addi r7, sp, 8
	add r4, r0, r0
	bne r3, r0, .LBB221_56
.LBB221_55:
	addi r7, r12, 1
	stb sp+8, r13
	addi r4, r0, 1
.LBB221_56:
	sub r6, r6, r8
	addi r12, r0, 1
	blt r5, r12, .LBB221_61
.LBB221_57:
	blt r1, r12, .LBB221_67
.LBB221_58:
	xor r3, r5, r1
	slt r5, r5, r1
	sub r5, r0, r5
	and r3, r3, r5
	xor r5, r1, r3
	addi r3, sp, 8
	or  r7, r3, r4
	add r3, r0, r0
.LBB221_59:
	addi r8, sp, 1048
	add r8, r8, r3
	ldbu r8, r8+0
	add r9, r7, r3
	stb r9+0, r8
	addi r3, r3, 1
	bne r5, r3, .LBB221_59
.LBB221_60:
	add r4, r4, r3
	jal r0, .LBB221_68
.LBB221_61:
	addi r3, sp, 8
	or  r8, r3, r4
	addi r3, r0, 48
	stb r8+0, r3
	addi r4, r4, 2
	addi r8, r0, 46
	stb r7+1, r8
	addi r7, r0, -1
	bgt r5, r7, .LBB221_64
.LBB221_62:
	sub r5, r11, r1
.LBB221_63:
	add r7, r4, r0
	addi r4, r4, 1
	addi r8, sp, 8
	add r7, r8, r7
	stb r7+0, r3
	addi r5, r5, -1
	bne r5, r0, .LBB221_63
.LBB221_64:
	blt r1, r12, .LBB221_71
.LBB221_65:
	addi r3, sp, 1048
.LBB221_66:
	add r5, r4, r0
	ldbu r7, r3+0
	addi r4, r4, 1
	addi r8, sp, 8
	add r5, r8, r5
	stb r5+0, r7
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB221_66
	jal r0, .LBB221_71
.LBB221_67:
	add r3, r0, r0
.LBB221_68:
	addi r5, sp, 8
	add r5, r5, r4
	addi r7, r0, 46
	stb r5+0, r7
	addi r4, r4, 1
	ble r1, r3, .LBB221_71
.LBB221_69:
	sub r1, r1, r3
	addi r5, sp, 1048
	add r3, r5, r3
.LBB221_70:
	ldbu r5, r3+0
	addi r7, sp, 8
	add r7, r7, r4
	stb r7+0, r5
	addi r4, r4, 1
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB221_70
.LBB221_71:
	addi r1, sp, 8
	add r3, r1, r4
	addi r1, r0, 1040
	sub r4, r1, r4
	lui r5, %hi(.L.str.139)
	addi r5, r5, %lo(.L.str.139)
	jal r31, snprintf
	lui r1, %hi(fio_rd_single)
	ldbu r1, r1+%lo(fio_rd_single)
	bne r1, r12, .LBB221_73
.LBB221_72:
	addi r3, sp, 8
	add r4, r0, r0
	jal r31, strtof
	fcvt.d.s r16, r1
	jal r0, .LBB221_74
.LBB221_73:
	addi r3, sp, 8
	add r4, r0, r0
	jal r31, strtod
	add r16, r1, r0
	add r17, r2, r0
.LBB221_74:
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
.LBB221_75:
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	addi r3, r0, 2
	addi r1, sp, 2047
	addi r5, r1, 25
	jal r31, fio_die
.Lfunc_end221:
	.size	fio_in_real, .Lfunc_end221-fio_in_real
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI221_0,@object
.LJTI221_0:
	.word	.LBB221_42
	.word	.LBB221_75
	.word	.LBB221_36
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_33
	.word	.LBB221_33
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_33
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_33
	.word	.LBB221_33
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_75
	.word	.LBB221_33
	.size	.LJTI221_0, 284
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function fio_list_cplx_in
	.type	.LCPI222_0,@object
.LCPI222_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI222_0, 8
	.text
	.p2align	2
	.type	fio_list_cplx_in,@function
fio_list_cplx_in:                       # @fio_list_cplx_in
# %bb.0:
	addi sp, sp, -316
	stw sp+0, lr
	stw sp+312, r11
	stw sp+308, r12
	stw sp+304, r13
	stw sp+300, r14
	stw sp+296, r15
	stw sp+292, r16
	stw sp+288, r17
	stw sp+284, r18
	stw sp+280, r19
	stw sp+276, r20
	stw sp+272, r21
	stw sp+268, r22
	stw sp+264, r23
	stw sp+260, r24
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(fio_l_rep)
	ldbu r1, r1+%lo(fio_l_rep)
	lui r15, %hi(fio_l_re+4)
	lui r16, %hi(fio_l_re)
	lui r13, %hi(fio_l_im+4)
	lui r14, %hi(fio_l_im)
	bne r1, r0, .LBB222_21
.LBB222_1:
	lui r17, %hi(fio_ltok)
	ldw r1, r17+%lo(fio_ltok)
	ldbu r3, r1+0
	addi r4, r0, 40
	bne r3, r4, .LBB222_7
.LBB222_2:
	ldbu r4, r1+1
	beq r4, r0, .LBB222_8
.LBB222_3:
	addi r1, r1, 2
	addi r3, r0, 254
	add r18, r0, r0
	jal r0, .LBB222_5
.LBB222_4:
	ldbu r4, r1+0
	addi r1, r1, 1
	beq r4, r0, .LBB222_9
.LBB222_5:
	bgt r18, r3, .LBB222_4
.LBB222_6:
	addi r5, r18, 1
	addi r6, sp, 4
	add r6, r6, r18
	stb r6+0, r4
	add r18, r5, r0
	jal r0, .LBB222_4
.LBB222_7:
	jal r31, fio_list_real
	stw r16+%lo(fio_l_re), r1
	stw r15+%lo(fio_l_re+4), r2
	stw r13+%lo(fio_l_im+4), r0
	stw r14+%lo(fio_l_im), r0
	jal r0, .LBB222_21
.LBB222_8:
	add r18, r0, r0
.LBB222_9:
	lui r19, %hi(fio_rpos)
	lui r20, %hi(fio_rlen)
	lui r21, %hi(fio_rec)
	addi r22, r0, 254
	addi r23, r0, 41
.LBB222_10:
	addi r1, sp, 4
	add r24, r1, r18
	jal r0, .LBB222_12
.LBB222_11:
	jal r31, fio_getrec
	bne r1, r0, .LBB222_22
.LBB222_12:
	beq r18, r0, .LBB222_14
.LBB222_13:
	ldbu r1, r24+-1
	beq r1, r23, .LBB222_17
.LBB222_14:
	ldw r1, r19+%lo(fio_rpos)
	ldw r3, r20+%lo(fio_rlen)
	bge r1, r3, .LBB222_11
.LBB222_15:
	ldw r3, r21+%lo(fio_rec)
	addi r4, r1, 1
	stw r19+%lo(fio_rpos), r4
	bgt r18, r22, .LBB222_12
.LBB222_16:
	add r1, r3, r1
	ldbu r1, r1+0
	addi r3, r18, 1
	addi r4, sp, 4
	add r4, r4, r18
	stb r4+0, r1
	add r18, r3, r0
	jal r0, .LBB222_10
.LBB222_17:
	stb r24+-1, r0
	addi r3, sp, 4
	addi r4, r0, 44
	jal r31, strchr
	beq r1, r0, .LBB222_19
.LBB222_18:
	stb r1+0, r0
	ldw r3, r17+%lo(fio_ltok)
	addi r4, sp, 4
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
	jal r0, .LBB222_20
.LBB222_19:
	ldw r3, r17+%lo(fio_ltok)
	addi r4, sp, 4
	jal r31, strcpy
	jal r31, fio_list_real
	stw r16+%lo(fio_l_re), r1
	stw r15+%lo(fio_l_re+4), r2
	lui r1, %hi(.LCPI222_0)
	addi r1, r1, %lo(.LCPI222_0)
	ldw r5, r1+4
	ldw r4, r1+0
.LBB222_20:
	stw r14+%lo(fio_l_im), r4
	stw r13+%lo(fio_l_im+4), r5
	lui r1, %hi(fio_l_after)
	addi r3, r0, 1
	stb r1+%lo(fio_l_after), r3
.LBB222_21:
	ldw r1, r15+%lo(fio_l_re+4)
	ldw r3, r16+%lo(fio_l_re)
	stw r12+4, r1
	stw r12+0, r3
	ldw r1, r13+%lo(fio_l_im+4)
	ldw r3, r14+%lo(fio_l_im)
	stw r11+4, r1
	stw r11+0, r3
	ldw r24, sp+260
	ldw r23, sp+264
	ldw r22, sp+268
	ldw r21, sp+272
	ldw r20, sp+276
	ldw r19, sp+280
	ldw r18, sp+284
	ldw r17, sp+288
	ldw r16, sp+292
	ldw r15, sp+296
	ldw r14, sp+300
	ldw r13, sp+304
	ldw r12, sp+308
	ldw r11, sp+312
	ldw lr, sp+0
	addi sp, sp, 316
	jalr r0, r31, 0
.LBB222_22:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, r0, 1
	jal r31, fio_die
.Lfunc_end222:
	.size	fio_list_cplx_in, .Lfunc_end222-fio_list_cplx_in
                                        # -- End function
	.p2align	2                               # -- Begin function nml_text_add
	.type	nml_text_add,@function
nml_text_add:                           # @nml_text_add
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
	lui r14, %hi(nml_tlen)
	ldw r1, r14+%lo(nml_tlen)
	add r1, r4, r1
	addi r1, r1, 2
	lui r16, %hi(nml_tcap)
	ldw r3, r16+%lo(nml_tcap)
	lui r15, %hi(nml_text)
	ble r1, r3, .LBB223_5
.LBB223_1:
	addi r4, r0, 0
	seq r4, r3, r4
	slli r3, r3, 1
	lui r5, 1
	xor r5, r3, r5
	sub r4, r0, r4
	and r4, r5, r4
	xor r3, r3, r4
.LBB223_2:
	add r13, r3, r0
	slli r3, r3, 1
	blt r13, r1, .LBB223_2
.LBB223_3:
	ldw r3, r15+%lo(nml_text)
	add r4, r13, r0
	jal r31, realloc
	beq r1, r0, .LBB223_6
.LBB223_4:
	stw r15+%lo(nml_text), r1
	stw r16+%lo(nml_tcap), r13
.LBB223_5:
	ldw r1, r15+%lo(nml_text)
	ldw r3, r14+%lo(nml_tlen)
	add r3, r1, r3
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	ldw r1, r14+%lo(nml_tlen)
	add r1, r1, r11
	stw r14+%lo(nml_tlen), r1
	ldw r3, r15+%lo(nml_text)
	add r1, r3, r1
	stb r1+0, r0
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB223_6:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.146)
	addi r4, r4, %lo(.L.str.146)
	jal r31, fprintf
	addi r3, r0, 2
	jal r31, exit
.Lfunc_end223:
	.size	nml_text_add, .Lfunc_end223-nml_text_add
                                        # -- End function
	.p2align	2                               # -- Begin function fio_str_is
	.type	fio_str_is,@function
fio_str_is:                             # @fio_str_is
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB224_6
.LBB224_1:
	addi r7, r0, 26
	add r6, r0, r0
.LBB224_2:
	add r8, r5, r6
	ldb r8, r8+0
	beq r8, r0, .LBB224_7
.LBB224_3:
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
	bne r9, r8, .LBB224_8
.LBB224_4:
	addi r6, r6, 1
	bne r4, r6, .LBB224_2
.LBB224_5:
	add r6, r4, r0
	jal r0, .LBB224_7
.LBB224_6:
	add r6, r0, r0
.LBB224_7:
	add r5, r5, r6
	ldbu r5, r5+0
	beq r5, r0, .LBB224_10
.LBB224_8:
	add r1, r0, r0
.LBB224_9:
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.LBB224_10:
	ble r4, r6, .LBB224_9
.LBB224_11:
	add r3, r3, r6
	sub r4, r4, r6
	addi r5, r0, 32
.LBB224_12:
	ldbu r6, r3+0
	bne r6, r5, .LBB224_8
.LBB224_13:
	addi r3, r3, 1
	addi r4, r4, -1
	bne r4, r0, .LBB224_12
	jal r0, .LBB224_9
.Lfunc_end224:
	.size	fio_str_is, .Lfunc_end224-fio_str_is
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
	.asciz	"f77: ALLOCATE of an array already allocated\n"
	.size	.L.str, 45

	.type	.L.str.1,@object                # @.str.1
.L.str.1:
	.asciz	"f77: ALLOCATE: out of memory (%d bytes)\n"
	.size	.L.str.1, 41

	.type	.L.str.2,@object                # @.str.2
.L.str.2:
	.asciz	"f77: DEALLOCATE of an array not allocated\n"
	.size	.L.str.2, 43

	.type	.L.str.3,@object                # @.str.3
.L.str.3:
	.asciz	"f77: DEALLOCATE of a POINTER whose target ALLOCATE did not make\n"
	.size	.L.str.3, 65

	.type	.L.str.4,@object                # @.str.4
.L.str.4:
	.asciz	"f77: %.*s is not allocated: Fortran 95 does not allocate an array by assigning to it (Fortran 2003 does)\n"
	.size	.L.str.4, 106

	.type	.L.str.5,@object                # @.str.5
.L.str.5:
	.asciz	"f77: out of memory copying an ALLOCATABLE component\n"
	.size	.L.str.5, 53

	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"f77: out of memory for an array argument (%d bytes)\n"
	.size	.L.str.6, 53

	.type	.L.str.7,@object                # @.str.7
.L.str.7:
	.asciz	"f77: NEAREST with S = 0\n"
	.size	.L.str.7, 25

	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"f77: MODULO with P = 0\n"
	.size	.L.str.8, 24

	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"%04d%02d%02d"
	.size	.L.str.9, 13

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"%02d%02d%02d.%03d"
	.size	.L.str.10, 18

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"+0000"
	.size	.L.str.11, 6

	.type	f77_rng,@object                 # @f77_rng
	.data
	.p2align	2, 0x0
f77_rng:
	.word	2654435769                      # 0x9e3779b9
	.word	608135816                       # 0x243f6a88
	.word	3084996962                      # 0xb7e15162
	.word	2242054355                      # 0x85a308d3
	.size	f77_rng, 16

	.type	.L.str.12,@object               # @.str.12
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.12:
	.asciz	"f77: RANDOM_SEED's PUT and GET have 4 elements at least\n"
	.size	.L.str.12, 57

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"f77: DATE_AND_TIME's VALUES has 8 elements at least\n"
	.size	.L.str.13, 53

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"f77: concatenation result of %d bytes is too long\n"
	.size	.L.str.14, 51

	.type	fio_catpos,@object              # @fio_catpos
	.local	fio_catpos
	.comm	fio_catpos,4,4
	.type	fio_catring,@object             # @fio_catring
	.local	fio_catring
	.comm	fio_catring,65536,1
	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"f77: REPEAT with NCOPIES %d, less than 0\n"
	.size	.L.str.15, 42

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
	.comm	nml_line,1024,4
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

	.type	nml_asg,@object                 # @nml_asg
	.local	nml_asg
	.comm	nml_asg,4,4
	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"the subscripts do not match the array"
	.size	.L.str.21, 38

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"a subscript is out of range"
	.size	.L.str.22, 28

	.type	nml_val,@object                 # @nml_val
	.local	nml_val
	.comm	nml_val,4,4
	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"more values than the item has elements"
	.size	.L.str.23, 39

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	" &END"
	.size	.L.str.24, 6

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"%s is no item of the NAMELIST"
	.size	.L.str.25, 30

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"f77: NAMELIST &%s on unit %d: %s\n"
	.size	.L.str.26, 34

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
	.comm	inq_name,256,4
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
	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"r"
	.size	.L.str.27, 2

	.type	fio_ufile,@object               # @fio_ufile
	.local	fio_ufile
	.comm	fio_ufile,400,4
	.type	fio_ufname,@object              # @fio_ufname
	.local	fio_ufname
	.comm	fio_ufname,25600,1
	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"stdin"
	.size	.L.str.28, 6

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"stdout"
	.size	.L.str.29, 7

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"stderr"
	.size	.L.str.30, 7

	.type	fio_udirect,@object             # @fio_udirect
	.local	fio_udirect
	.comm	fio_udirect,400,4
	.type	fio_uunf,@object                # @fio_uunf
	.local	fio_uunf
	.comm	fio_uunf,400,4
	.type	fio_urecl,@object               # @fio_urecl
	.local	fio_urecl
	.comm	fio_urecl,400,4
	.type	fio_ubz,@object                 # @fio_ubz
	.local	fio_ubz
	.comm	fio_ubz,400,4
	.type	fio_uaction,@object             # @fio_uaction
	.local	fio_uaction
	.comm	fio_uaction,400,4
	.type	fio_uposn,@object               # @fio_uposn
	.local	fio_uposn
	.comm	fio_uposn,400,4
	.type	fio_udelim,@object              # @fio_udelim
	.local	fio_udelim
	.comm	fio_udelim,400,4
	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"UNDEFINED"
	.size	.L.str.31, 10

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"DIRECT"
	.size	.L.str.32, 7

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"SEQUENTIAL"
	.size	.L.str.33, 11

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"UNKNOWN"
	.size	.L.str.34, 8

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"NO"
	.size	.L.str.35, 3

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"YES"
	.size	.L.str.36, 4

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"UNFORMATTED"
	.size	.L.str.37, 12

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"FORMATTED"
	.size	.L.str.38, 10

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"ZERO"
	.size	.L.str.39, 5

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"NULL"
	.size	.L.str.40, 5

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"READ"
	.size	.L.str.41, 5

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"WRITE"
	.size	.L.str.42, 6

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"READWRITE"
	.size	.L.str.43, 10

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"APPEND"
	.size	.L.str.44, 7

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"REWIND"
	.size	.L.str.45, 7

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"ASIS"
	.size	.L.str.46, 5

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"APOSTROPHE"
	.size	.L.str.47, 11

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"QUOTE"
	.size	.L.str.48, 6

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"NONE"
	.size	.L.str.49, 5

	.type	al_used,@object                 # @al_used
	.local	al_used
	.comm	al_used,4,4
	.type	al_cap,@object                  # @al_cap
	.local	al_cap
	.comm	al_cap,4,4
	.type	al_set,@object                  # @al_set
	.local	al_set
	.comm	al_set,4,4
	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"f77: ALLOCATE: out of memory\n"
	.size	.L.str.50, 30

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"f77: out of memory for an array constructor\n"
	.size	.L.str.51, 45

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"f77: a CHARACTER result of %d bytes is too long\n"
	.size	.L.str.52, 49

	.type	fio_busy,@object                # @fio_busy
	.local	fio_busy
	.comm	fio_busy,1,4
	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"f77: an I/O statement in a function referenced in another's I/O list\n"
	.size	.L.str.53, 70

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"ADVANCE= is 'YES' or 'NO'"
	.size	.L.str.54, 26

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"f77: "
	.size	.L.str.55, 6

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
	.comm	fio_uaeof,400,4
	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"fort.%d"
	.size	.L.str.56, 8

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"r+"
	.size	.L.str.57, 3

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"w+"
	.size	.L.str.58, 3

	.type	fio_uend,@object                # @fio_uend
	.local	fio_uend
	.comm	fio_uend,400,4
	.type	fio_uform,@object               # @fio_uform
	.local	fio_uform
	.comm	fio_uform,400,4
	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"unit %d is not open for %s"
	.size	.L.str.59, 27

	.type	fio_exit_set.done,@object       # @fio_exit_set.done
	.local	fio_exit_set.done
	.comm	fio_exit_set.done,1,4
	.type	fio_uwrote,@object              # @fio_uwrote
	.local	fio_uwrote
	.comm	fio_uwrote,400,4
	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"%s I/O on unit %d, opened %s"
	.size	.L.str.60, 29

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"unformatted"
	.size	.L.str.61, 12

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"formatted"
	.size	.L.str.62, 10

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"%s unit %d, opened with ACTION='%s'"
	.size	.L.str.63, 36

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"WRITE to"
	.size	.L.str.64, 9

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"READ from"
	.size	.L.str.65, 10

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"REC= on unit %d, which is not open for direct access"
	.size	.L.str.66, 53

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"a direct-access unit needs REC="
	.size	.L.str.67, 32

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
	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.zero	1
	.size	.L.str.68, 1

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
	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"a format begins with ("
	.size	.L.str.69, 23

	.type	fio_fmt_why,@object             # @fio_fmt_why
	.local	fio_fmt_why
	.comm	fio_fmt_why,4,4
	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"the format is too long, or ends without its )"
	.size	.L.str.70, 46

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"the format ends without its )"
	.size	.L.str.71, 30

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"a quoted string runs past the end of the format"
	.size	.L.str.72, 48

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"the format is too long"
	.size	.L.str.73, 23

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"0H is no Hollerith string"
	.size	.L.str.74, 26

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"nH wants more characters than the format has"
	.size	.L.str.75, 45

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"groups nested more than 63 deep"
	.size	.L.str.76, 32

	.type	fio_fmt_check.why,@object       # @fio_fmt_check.why
	.local	fio_fmt_check.why
	.comm	fio_fmt_check.why,64,1
	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"a sign belongs to a scale factor, nP"
	.size	.L.str.77, 37

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"H needs its count, nH"
	.size	.L.str.78, 22

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"a repeat count of zero"
	.size	.L.str.79, 23

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"T, TL and TR take a column"
	.size	.L.str.80, 27

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"%c needs a width"
	.size	.L.str.81, 17

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"a . needs digits after it"
	.size	.L.str.82, 26

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"Iw.m needs m no more than w"
	.size	.L.str.83, 28

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"Ee needs its digits"
	.size	.L.str.84, 20

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"a count with no descriptor after it"
	.size	.L.str.85, 36

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"a count before something that is no edit descriptor"
	.size	.L.str.86, 52

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"%c is no edit descriptor"
	.size	.L.str.87, 25

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"FORMAT: %s\n  in: %.*s"
	.size	.L.str.88, 22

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
	.type	fio_pend,@object                # @fio_pend
	.local	fio_pend
	.comm	fio_pend,400,4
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
	.comm	fio_plen,400,4
	.type	fio_psave,@object               # @fio_psave
	.local	fio_psave
	.comm	fio_psave,400,4
	.type	fio_rlen,@object                # @fio_rlen
	.local	fio_rlen
	.comm	fio_rlen,4,4
	.type	fio_ppos,@object                # @fio_ppos
	.local	fio_ppos
	.comm	fio_ppos,400,4
	.type	fio_rpos,@object                # @fio_rpos
	.local	fio_rpos
	.comm	fio_rpos,4,4
	.type	.L.str.89,@object               # @.str.89
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.89:
	.asciz	"end of file on READ"
	.size	.L.str.89, 20

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"out of memory for a record of %d characters"
	.size	.L.str.90, 44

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
	.type	.L.str.91,@object               # @.str.91
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.91:
	.asciz	"READ past the end of a direct-access file"
	.size	.L.str.91, 42

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"bad unformatted record"
	.size	.L.str.92, 23

	.type	fio_d,@object                   # @fio_d
	.local	fio_d
	.comm	fio_d,4,4
	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"an INTEGER"
	.size	.L.str.93, 11

	.type	fio_w,@object                   # @fio_w
	.local	fio_w
	.comm	fio_w,4,4
	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"%u"
	.size	.L.str.94, 3

	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"%s%0*d%s"
	.size	.L.str.95, 9

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"-"
	.size	.L.str.96, 2

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"%s%s"
	.size	.L.str.97, 5

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"%d"
	.size	.L.str.98, 3

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"%*d"
	.size	.L.str.99, 4

	.type	fio_draining,@object            # @fio_draining
	.local	fio_draining
	.comm	fio_draining,1,4
	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"READ: a quoted string in a format is for output"
	.size	.L.str.100, 48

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
	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"FORMAT: a width of 0 is for output"
	.size	.L.str.101, 35

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"FORMAT: no data edit descriptor for the items left"
	.size	.L.str.102, 51

	.type	fio_line,@object                # @fio_line
	.data
	.p2align	2, 0x0
fio_line:
	.word	fio_line0
	.size	fio_line, 4

	.type	.L.str.103,@object              # @.str.103
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.103:
	.asciz	"WRITE past the end of an internal file"
	.size	.L.str.103, 39

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"record longer than the internal file (%d > %d)"
	.size	.L.str.104, 47

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"record longer than RECL (%d > %d)"
	.size	.L.str.105, 34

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
	.word	.L.str.106
	.word	.L.str.107
	.size	fio_no_match.esn, 8

	.type	.L.str.106,@object              # @.str.106
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.106:
	.asciz	"EN"
	.size	.L.str.106, 3

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"ES"
	.size	.L.str.107, 3

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"%s: %s editing is not for %s item"
	.size	.L.str.108, 34

	.type	fio_linecap,@object             # @fio_linecap
	.data
	.p2align	2, 0x0
fio_linecap:
	.word	1024                            # 0x400
	.size	fio_linecap, 4

	.type	.L.str.109,@object              # @.str.109
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.109:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.109, 17

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"a REAL"
	.size	.L.str.110, 7

	.type	fio_single,@object              # @fio_single
	.local	fio_single
	.comm	fio_single,1,4
	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"NaN"
	.size	.L.str.111, 4

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"Infinity"
	.size	.L.str.112, 9

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"Inf"
	.size	.L.str.113, 4

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"%%.%df"
	.size	.L.str.114, 7

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"."
	.size	.L.str.115, 2

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"%.*E"
	.size	.L.str.116, 5

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"%g"
	.size	.L.str.117, 3

	.type	fio_eover,@object               # @fio_eover
	.local	fio_eover
	.comm	fio_eover,1,4
	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"**"
	.size	.L.str.118, 3

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"*"
	.size	.L.str.119, 2

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"%.*f"
	.size	.L.str.120, 5

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"%.17e"
	.size	.L.str.121, 6

	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"0"
	.size	.L.str.122, 2

	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"1"
	.size	.L.str.123, 2

	.type	.L.str.124,@object              # @.str.124
.L.str.124:
	.asciz	"%.*e"
	.size	.L.str.124, 5

	.type	.L.str.125,@object              # @.str.125
.L.str.125:
	.asciz	"-Infinity"
	.size	.L.str.125, 10

	.type	.L.str.126,@object              # @.str.126
.L.str.126:
	.asciz	"%%.%dE"
	.size	.L.str.126, 7

	.type	.L.str.127,@object              # @.str.127
.L.str.127:
	.asciz	"FORMAT: E, D and G with no digits (d = 0) need a positive scale factor"
	.size	.L.str.127, 71

	.type	.L.str.128,@object              # @.str.128
.L.str.128:
	.asciz	"%.17E"
	.size	.L.str.128, 6

	.type	.L.str.129,@object              # @.str.129
.L.str.129:
	.asciz	"a CHARACTER"
	.size	.L.str.129, 12

	.type	.L.str.130,@object              # @.str.130
.L.str.130:
	.asciz	"a LOGICAL"
	.size	.L.str.130, 10

	.type	.L.str.131,@object              # @.str.131
.L.str.131:
	.asciz	"unformatted READ past the end of the record"
	.size	.L.str.131, 44

	.type	fio_ltok,@object                # @fio_ltok
	.data
	.p2align	2, 0x0
fio_ltok:
	.word	fio_ltok0
	.size	fio_ltok, 4

	.type	.L.str.132,@object              # @.str.132
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.132:
	.asciz	"READ: %s is too large for an INTEGER"
	.size	.L.str.132, 37

	.type	fio_l_rep,@object               # @fio_l_rep
	.local	fio_l_rep
	.comm	fio_l_rep,1,4
	.type	.L.str.133,@object              # @.str.133
.L.str.133:
	.asciz	"zero repeat count in list-directed input"
	.size	.L.str.133, 41

	.type	fio_ltokcap,@object             # @fio_ltokcap
	.data
	.p2align	2, 0x0
fio_ltokcap:
	.word	128                             # 0x80
	.size	fio_ltokcap, 4

	.type	fio_ltok0,@object               # @fio_ltok0
	.local	fio_ltok0
	.comm	fio_ltok0,128,1
	.type	.L.str.134,@object              # @.str.134
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.134:
	.asciz	"READ: '%s' is no number"
	.size	.L.str.134, 24

	.type	.L.str.135,@object              # @.str.135
.L.str.135:
	.asciz	"bad LOGICAL input field '%s'"
	.size	.L.str.135, 29

	.type	.L.str.136,@object              # @.str.136
.L.str.136:
	.asciz	"bad digit '%c' in a B, O or Z input field"
	.size	.L.str.136, 42

	.type	.L.str.137,@object              # @.str.137
.L.str.137:
	.asciz	"READ: %s is too many bits for its item"
	.size	.L.str.137, 39

	.type	.L.str.138,@object              # @.str.138
.L.str.138:
	.asciz	"READ: '%s' is neither T nor F"
	.size	.L.str.138, 30

	.type	fio_rd_single,@object           # @fio_rd_single
	.local	fio_rd_single
	.comm	fio_rd_single,1,4
	.type	.L.str.139,@object              # @.str.139
.L.str.139:
	.asciz	"E%d"
	.size	.L.str.139, 4

	.type	.L.str.140,@object              # @.str.140
.L.str.140:
	.asciz	"INF"
	.size	.L.str.140, 4

	.type	.L.str.141,@object              # @.str.141
.L.str.141:
	.asciz	"INFINITY"
	.size	.L.str.141, 9

	.type	.L.str.142,@object              # @.str.142
.L.str.142:
	.asciz	"NAN"
	.size	.L.str.142, 4

	.type	fio_l_re,@object                # @fio_l_re
	.local	fio_l_re
	.comm	fio_l_re,8,4
	.type	fio_l_im,@object                # @fio_l_im
	.local	fio_l_im
	.comm	fio_l_im,8,4
	.type	.L.str.143,@object              # @.str.143
.L.str.143:
	.asciz	"unformatted record longer than RECL"
	.size	.L.str.143, 36

	.type	.L.str.144,@object              # @.str.144
.L.str.144:
	.asciz	"end of record on a READ with ADVANCE='NO'"
	.size	.L.str.144, 42

	.type	.L.str.145,@object              # @.str.145
.L.str.145:
	.asciz	"(A)"
	.size	.L.str.145, 4

	.type	nml_tlen,@object                # @nml_tlen
	.local	nml_tlen
	.comm	nml_tlen,4,4
	.type	.L.str.146,@object              # @.str.146
.L.str.146:
	.asciz	"f77: out of storage for a NAMELIST\n"
	.size	.L.str.146, 36

	.type	.L.str.147,@object              # @.str.147
.L.str.147:
	.asciz	" "
	.size	.L.str.147, 2

	.type	nml_tcap,@object                # @nml_tcap
	.local	nml_tcap
	.comm	nml_tcap,4,4
	.type	nml_text,@object                # @nml_text
	.local	nml_text
	.comm	nml_text,4,4
	.type	.L.str.148,@object              # @.str.148
.L.str.148:
	.asciz	"a subscript is no integer"
	.size	.L.str.148, 26

	.type	.L.str.149,@object              # @.str.149
.L.str.149:
	.asciz	"a section with a stride other than 1 is not supported"
	.size	.L.str.149, 54

	.type	.L.str.150,@object              # @.str.150
.L.str.150:
	.asciz	"a value before the first NAME="
	.size	.L.str.150, 31

	.type	.L.str.151,@object              # @.str.151
.L.str.151:
	.asciz	"a repeat count is not positive"
	.size	.L.str.151, 31

	.type	nml_cval,@object                # @nml_cval
	.local	nml_cval
	.comm	nml_cval,4,4
	.type	nml_casg,@object                # @nml_casg
	.local	nml_casg
	.comm	nml_casg,4,4
	.type	nml_pend,@object                # @nml_pend
	.local	nml_pend
	.comm	nml_pend,1024,1
	.type	.L.str.152,@object              # @.str.152
.L.str.152:
	.asciz	"0.0"
	.size	.L.str.152, 4

	.type	.L.str.153,@object              # @.str.153
.L.str.153:
	.asciz	"(G23.16)"
	.size	.L.str.153, 9

	.type	.L.str.154,@object              # @.str.154
.L.str.154:
	.asciz	"(G15.8)"
	.size	.L.str.154, 8

	.type	.L.str.155,@object              # @.str.155
.L.str.155:
	.asciz	"a LOGICAL value is not T or F"
	.size	.L.str.155, 30

	.type	.L.str.156,@object              # @.str.156
.L.str.156:
	.asciz	"a CHARACTER value is not in quotes"
	.size	.L.str.156, 35

	.type	.L.str.157,@object              # @.str.157
.L.str.157:
	.asciz	"a value is no number"
	.size	.L.str.157, 21

	.type	fio_uend_init,@object           # @fio_uend_init
	.local	fio_uend_init
	.comm	fio_uend_init,1,4
	.type	.L.str.158,@object              # @.str.158
.L.str.158:
	.asciz	"cannot OPEN unit %d"
	.size	.L.str.158, 20

	.type	.L.str.159,@object              # @.str.159
.L.str.159:
	.asciz	"OPEN %s='%.*s' is not supported"
	.size	.L.str.159, 32

	.type	.L.str.160,@object              # @.str.160
.L.str.160:
	.asciz	"ACCESS"
	.size	.L.str.160, 7

	.type	.L.str.161,@object              # @.str.161
.L.str.161:
	.asciz	"FORM"
	.size	.L.str.161, 5

	.type	.L.str.162,@object              # @.str.162
.L.str.162:
	.asciz	"SCRATCH"
	.size	.L.str.162, 8

	.type	.L.str.163,@object              # @.str.163
.L.str.163:
	.asciz	"OPEN ACCESS='DIRECT' needs RECL="
	.size	.L.str.163, 33

	.type	.L.str.164,@object              # @.str.164
.L.str.164:
	.asciz	"bad FILE= name in OPEN"
	.size	.L.str.164, 23

	.type	.L.str.165,@object              # @.str.165
.L.str.165:
	.asciz	"OPEN BLANK= is NULL or ZERO"
	.size	.L.str.165, 28

	.type	.L.str.166,@object              # @.str.166
.L.str.166:
	.asciz	"OPEN ACTION= is READ, WRITE or READWRITE"
	.size	.L.str.166, 41

	.type	.L.str.167,@object              # @.str.167
.L.str.167:
	.asciz	"OPEN POSITION= is ASIS, REWIND or APPEND"
	.size	.L.str.167, 41

	.type	.L.str.168,@object              # @.str.168
.L.str.168:
	.asciz	"OPEN PAD='NO' is not supported"
	.size	.L.str.168, 31

	.type	.L.str.169,@object              # @.str.169
.L.str.169:
	.asciz	"OPEN DELIM= is APOSTROPHE, QUOTE or NONE"
	.size	.L.str.169, 41

	.type	.L.str.170,@object              # @.str.170
.L.str.170:
	.asciz	"OPEN STATUS='SCRATCH' has no FILE="
	.size	.L.str.170, 35

	.type	.L.str.171,@object              # @.str.171
.L.str.171:
	.asciz	"OPEN cannot create a scratch file"
	.size	.L.str.171, 34

	.type	.L.str.172,@object              # @.str.172
.L.str.172:
	.asciz	"OLD"
	.size	.L.str.172, 4

	.type	.L.str.173,@object              # @.str.173
.L.str.173:
	.asciz	"OPEN STATUS='OLD': no such file '%s'"
	.size	.L.str.173, 37

	.type	.L.str.174,@object              # @.str.174
.L.str.174:
	.asciz	"NEW"
	.size	.L.str.174, 4

	.type	.L.str.175,@object              # @.str.175
.L.str.175:
	.asciz	"OPEN STATUS='NEW': '%s' already exists"
	.size	.L.str.175, 39

	.type	.L.str.176,@object              # @.str.176
.L.str.176:
	.asciz	"OPEN cannot create '%s'"
	.size	.L.str.176, 24

	.type	.L.str.177,@object              # @.str.177
.L.str.177:
	.asciz	"REPLACE"
	.size	.L.str.177, 8

	.type	.L.str.178,@object              # @.str.178
.L.str.178:
	.asciz	"OPEN cannot open '%s'"
	.size	.L.str.178, 22

	.type	.L.str.179,@object              # @.str.179
.L.str.179:
	.asciz	"OPEN STATUS value is not supported"
	.size	.L.str.179, 35

	.type	.L.str.180,@object              # @.str.180
.L.str.180:
	.asciz	"DELETE"
	.size	.L.str.180, 7

	.type	.L.str.181,@object              # @.str.181
.L.str.181:
	.asciz	"KEEP"
	.size	.L.str.181, 5

	.type	.L.str.182,@object              # @.str.182
.L.str.182:
	.asciz	"CLOSE STATUS='%.*s' is not supported"
	.size	.L.str.182, 37

	.type	.L.str.183,@object              # @.str.183
.L.str.183:
	.asciz	"CLOSE STATUS='KEEP' of a scratch file"
	.size	.L.str.183, 38

	.type	.L.str.184,@object              # @.str.184
.L.str.184:
	.asciz	"REWIND: unit %d cannot be rewound"
	.size	.L.str.184, 34

	.type	.Lswitch.table.fio_fmt_use,@object # @switch.table.fio_fmt_use
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.Lswitch.table.fio_fmt_use:
	.word	.L.str.85
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.85
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.85
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.86
	.word	.L.str.85
	.size	.Lswitch.table.fio_fmt_use, 72

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git ff21dcaf16033c08d9d404c51fe5a1e1b353237f)"
	.section	".note.GNU-stack","",@progbits
