	.file	"libpli.c"
	.text
	.globl	pli_file_ref                    # -- Begin function pli_file_ref
	.p2align	2
	.type	pli_file_ref,@function
pli_file_ref:                           # @pli_file_ref
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	ldw r1, r3+0
	bne r1, r0, .LBB0_8
.LBB0_1:
	add r11, r4, r0
	add r13, r5, r0
	add r12, r3, r0
	addi r3, r0, 1
	addi r4, r0, 184
	jal r31, calloc
	beq r1, r0, .LBB0_9
.LBB0_2:
	addi r3, r1, 80
	addi r5, r0, 31
	add r4, r11, r0
	add r11, r1, r0
	jal r31, strncpy
	add r1, r11, r0
	stw r11+68, r13
	lui r3, %hi(pli_files)
	ldw r4, r3+%lo(pli_files)
	beq r4, r0, .LBB0_6
.LBB0_3:
	add r5, r4, r0
	beq r4, r1, .LBB0_7
.LBB0_4:
	ldw r5, r5+180
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+180, r4
	stw r3+%lo(pli_files), r1
.LBB0_7:
	stw r12+0, r1
.LBB0_8:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB0_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str)
	addi r4, r4, %lo(.L.str)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end0:
	.size	pli_file_ref, .Lfunc_end0-pli_file_ref
                                        # -- End function
	.globl	pli_open                        # -- Begin function pli_open
	.p2align	2
	.type	pli_open,@function
pli_open:                               # @pli_open
# %bb.0:
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r9
	ldw r1, r3+64
	bne r1, r0, .LBB1_6
.LBB1_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	add r12, r9, r0
	jal r31, file_open
	bne r1, r0, .LBB1_5
.LBB1_2:
	add r5, r12, r0
	addi r3, r11, 174
	addi r6, r11, 80
	lui r7, %hi(.L.str.1)
	addi r7, r7, %lo(.L.str.1)
	addi r4, r0, 84
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB1_5
.LBB1_3:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB1_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB1_4
.LBB1_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB1_6:
	jalr r0, r31, 0
.Lfunc_end1:
	.size	pli_open, .Lfunc_end1-pli_open
                                        # -- End function
	.p2align	2                               # -- Begin function file_open
	.type	file_open,@function
file_open:                              # @file_open
# %bb.0:
	addi sp, sp, -320
	stw sp+0, lr
	stw sp+316, r11
	stw sp+312, r12
	stw sp+308, r13
	stw sp+304, r14
	stw sp+300, r15
	stw sp+296, r16
	stw sp+292, r17
	stw sp+288, r18
	stw sp+284, r19
	stw sp+280, r20
	stw sp+276, r21
	ldw r1, r3+64
	beq r1, r0, .LBB2_2
.LBB2_1:
	addi r1, r0, 1
	jal r0, .LBB2_5
.LBB2_2:
	ldw r1, r3+68
	or  r1, r1, r4
	andi r4, r1, 128
	addi r14, r0, 0
	seq r4, r4, r14
	ori  r9, r1, 258
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 336
	seq r4, r4, r14
	ori  r9, r1, 2
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 544
	seq r4, r4, r14
	ori  r9, r1, 9
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 3
	seq r4, r4, r14
	or  r4, r1, r4
	andi r1, r1, 28
	seq r1, r1, r14
	ori  r9, r4, 4
	xor r9, r9, r4
	sub r1, r0, r1
	and r1, r9, r1
	xor r1, r4, r1
	andi r4, r1, 194
	addi r9, r0, 2
	seq r4, r4, r9
	ori  r9, r1, 64
	xor r9, r9, r1
	sub r4, r0, r4
	and r4, r9, r4
	xor r1, r1, r4
	lui r20, %hi(pli_sysprint)
	addi r20, r20, %lo(pli_sysprint)
	sne r9, r3, r20
	andi r10, r1, 521
	addi r4, r0, 9
	sne r10, r10, r4
	ori  lr, r1, 32
	xor r11, r1, lr
	sub r10, r0, r10
	and r10, r11, r10
	xor r10, lr, r10
	xor r1, r1, r10
	sub r9, r0, r9
	and r1, r1, r9
	xor r11, r10, r1
	andi r1, r11, 544
	addi r9, r0, 544
	beq r1, r9, .LBB2_4
.LBB2_3:
	andi r1, r11, 3
	addi r9, r0, 3
	bne r1, r9, .LBB2_6
.LBB2_4:
	add r1, r0, r0
.LBB2_5:
	ldw r21, sp+276
	ldw r20, sp+280
	ldw r19, sp+284
	ldw r18, sp+288
	ldw r17, sp+292
	ldw r16, sp+296
	ldw r15, sp+300
	ldw r14, sp+304
	ldw r13, sp+308
	ldw r12, sp+312
	ldw r11, sp+316
	ldw lr, sp+0
	addi sp, sp, 320
	jalr r0, r31, 0
.LBB2_6:
	andi r1, r11, 192
	addi r9, r0, 192
	beq r1, r9, .LBB2_4
.LBB2_7:
	srli r1, r11, 2
	andi r1, r1, 1
	srli r9, r11, 3
	andi r9, r9, 1
	add r1, r1, r9
	srli r9, r11, 4
	andi r9, r9, 1
	add r9, r1, r9
	addi r15, r0, 1
	add r1, r0, r0
	bgtu r9, r15, .LBB2_5
.LBB2_8:
	andi r1, r11, 464
	beq r1, r0, .LBB2_10
.LBB2_9:
	andi r1, r11, 1
	bne r1, r0, .LBB2_4
.LBB2_10:
	blt r7, r15, .LBB2_12
.LBB2_11:
	andi r1, r11, 9
	bne r1, r4, .LBB2_4
.LBB2_12:
	andi r16, r11, 32
	blt r8, r15, .LBB2_14
.LBB2_13:
	beq r16, r0, .LBB2_4
.LBB2_14:
	add r17, r7, r0
	add r18, r8, r0
	add r19, r3, r0
	beq r5, r0, .LBB2_16
.LBB2_15:
	addi r1, r0, 255
	slt r1, r6, r1
	sub r1, r0, r1
	xori r3, r6, 255
	and r1, r3, r1
	xori r12, r1, 255
	addi r13, sp, 20
	add r3, r13, r0
	add r21, r5, r0
	add r4, r5, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r13, r12
	stb r1+0, r0
	jal r0, .LBB2_17
.LBB2_16:
	add r21, r5, r0
	addi r4, r3, 80
	addi r3, sp, 20
	jal r31, strcpy
.LBB2_17:
	addi r3, sp, 20
	jal r31, strlen
	blt r1, r15, .LBB2_22
.LBB2_18:
	addi r3, sp, 20
	addi r5, r3, -1
	addi r6, r0, 32
	addi r7, r0, 1
	add r3, r19, r0
	add r4, r21, r0
.LBB2_19:
	add r8, r1, r0
	add r9, r5, r1
	ldbu r1, r9+0
	bne r1, r6, .LBB2_23
.LBB2_20:
	addi r1, r8, -1
	stb r9+0, r0
	bgt r8, r7, .LBB2_19
.LBB2_21:
	add r1, r0, r0
	jal r0, .LBB2_24
.LBB2_22:
	add r3, r19, r0
	add r4, r21, r0
	jal r0, .LBB2_24
.LBB2_23:
	add r1, r8, r0
.LBB2_24:
	bne r3, r20, .LBB2_27
.LBB2_25:
	bne r4, r0, .LBB2_27
.LBB2_26:
	lui r1, %hi(stdout)
	addi r1, r1, %lo(stdout)
	jal r0, .LBB2_30
.LBB2_27:
	lui r5, %hi(pli_sysin)
	addi r5, r5, %lo(pli_sysin)
	bne r3, r5, .LBB2_34
.LBB2_28:
	bne r4, r0, .LBB2_34
.LBB2_29:
	lui r1, %hi(stdin)
	addi r1, r1, %lo(stdin)
.LBB2_30:
	ldw r1, r1+0
	stw r3+76, r1
.LBB2_31:
	ldw r3, r3+112
	jal r31, free
	addi r3, sp, 20
	jal r31, strlen
	addi r3, r1, 1
	jal r31, malloc
	add r3, r19, r0
	stw r19+112, r1
	beq r1, r0, .LBB2_33
.LBB2_32:
	addi r4, sp, 20
	add r3, r1, r0
	jal r31, strcpy
	add r3, r19, r0
.LBB2_33:
	slt r1, r18, r15
	sgt r4, r17, r14
	stw r3+72, r11
	stw r3+64, r15
	srli r5, r16, 5
	stw r3+20, r5
	sub r4, r0, r4
	xori r5, r17, 120
	and r4, r5, r4
	xori r4, r4, 120
	stw r3+12, r4
	sub r1, r0, r1
	xori r4, r18, 60
	and r1, r4, r1
	xor r1, r18, r1
	stw r3+16, r1
	stw r3+0, r0
	stw r3+4, r15
	stw r3+8, r15
	stw r3+60, r15
	stw r3+116, r0
	stw r3+136, r0
	stw r3+140, r0
	stw r3+132, r0
	andi r1, r11, 5
	addi r4, r0, 5
	seq r1, r1, r4
	stw r3+144, r1
	add r1, r15, r0
	jal r0, .LBB2_5
.LBB2_34:
	beq r1, r0, .LBB2_4
.LBB2_35:
	addi r3, sp, 20
	add r4, r11, r0
	jal r31, open_dataset
	add r3, r19, r0
	stw r19+76, r1
	bne r1, r0, .LBB2_31
	jal r0, .LBB2_4
.Lfunc_end2:
	.size	file_open, .Lfunc_end2-file_open
                                        # -- End function
	.globl	pli_close                       # -- Begin function pli_close
	.p2align	2
	.type	pli_close,@function
pli_close:                              # @pli_close
# %bb.0:
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r4
	ldw r1, r3+64
	beq r1, r0, .LBB3_11
.LBB3_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	ldw r1, r3+72
	andi r1, r1, 9
	addi r3, r0, 9
	bne r1, r3, .LBB3_4
.LBB3_2:
	ldw r1, r11+0
	addi r3, r0, 1
	blt r1, r3, .LBB3_4
.LBB3_3:
	add r3, r11, r0
	jal r31, put_linemark
.LBB3_4:
	ldw r3, r11+76
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r3, r0, .LBB3_8
.LBB3_5:
	beq r3, r1, .LBB3_8
.LBB3_6:
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	beq r3, r4, .LBB3_8
.LBB3_7:
	jal r31, fclose
	jal r0, .LBB3_10
.LBB3_8:
	bne r3, r1, .LBB3_10
.LBB3_9:
	add r3, r1, r0
	jal r31, fflush
.LBB3_10:
	stw r11+76, r0
	stw r11+64, r0
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB3_11:
	jalr r0, r31, 0
.Lfunc_end3:
	.size	pli_close, .Lfunc_end3-pli_close
                                        # -- End function
	.globl	pli_put_begin                   # -- Begin function pli_put_begin
	.p2align	2
	.type	pli_put_begin,@function
pli_put_begin:                          # @pli_put_begin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r5, r4, r0
	add r11, r3, r0
	addi r4, r0, 9
	jal r31, io_begin
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end4:
	.size	pli_put_begin, .Lfunc_end4-pli_put_begin
                                        # -- End function
	.p2align	2                               # -- Begin function io_begin
	.type	io_begin,@function
io_begin:                               # @io_begin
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
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+64
	bne r1, r0, .LBB5_9
.LBB5_1:
	addi r7, r0, -1
	add r3, r13, r0
	add r4, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB5_9
.LBB5_2:
	addi r3, r13, 174
	addi r6, r13, 80
	lui r7, %hi(.L.str.1)
	addi r7, r7, %lo(.L.str.1)
	addi r4, r0, 84
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB5_5
.LBB5_3:
	lui r16, %hi(on_st)
	addi r17, r0, 40
.LBB5_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB5_4
.LBB5_5:
	ldw r1, r13+64
	bne r1, r0, .LBB5_9
.LBB5_6:
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB5_9
.LBB5_7:
	lui r16, %hi(on_st)
	addi r17, r0, 40
.LBB5_8:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB5_8
.LBB5_9:
	ldw r1, r13+72
	and r1, r1, r12
	beq r1, r12, .LBB5_13
.LBB5_10:
	andi r1, r12, 4
	addi r3, r0, 0
	seq r1, r1, r3
	sub r1, r0, r1
	andi r3, r1, 1
	xori r4, r3, 1001
	lui r3, %hi(.L.str.42)
	addi r3, r3, %lo(.L.str.42)
	lui r5, %hi(.L.str.43)
	addi r5, r5, %lo(.L.str.43)
	xor r5, r5, r3
	and r1, r5, r1
	xor r7, r3, r1
	addi r3, r0, 8
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB5_13
.LBB5_11:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB5_12:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB5_12
.LBB5_13:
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
	.size	io_begin, .Lfunc_end5-io_begin
                                        # -- End function
	.globl	pli_get_begin                   # -- Begin function pli_get_begin
	.p2align	2
	.type	pli_get_begin,@function
pli_get_begin:                          # @pli_get_begin
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r5, r4, r0
	add r11, r3, r0
	addi r4, r0, 5
	jal r31, io_begin
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end6:
	.size	pli_get_begin, .Lfunc_end6-pli_get_begin
                                        # -- End function
	.globl	pli_pageno                      # -- Begin function pli_pageno
	.p2align	2
	.type	pli_pageno,@function
pli_pageno:                             # @pli_pageno
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r5, r4, r0
	add r11, r3, r0
	ldw r1, r3+64
	beq r1, r0, .LBB7_2
.LBB7_1:
	ldw r1, r11+20
	bne r1, r0, .LBB7_5
.LBB7_2:
	lui r7, %hi(.L.str.2)
	addi r7, r7, %lo(.L.str.2)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB7_5
.LBB7_3:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB7_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB7_4
.LBB7_5:
	ldw r1, r11+8
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end7:
	.size	pli_pageno, .Lfunc_end7-pli_pageno
                                        # -- End function
	.globl	pli_lineno                      # -- Begin function pli_lineno
	.p2align	2
	.type	pli_lineno,@function
pli_lineno:                             # @pli_lineno
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r5, r4, r0
	add r11, r3, r0
	ldw r1, r3+64
	beq r1, r0, .LBB8_2
.LBB8_1:
	ldw r1, r11+20
	bne r1, r0, .LBB8_5
.LBB8_2:
	lui r7, %hi(.L.str.3)
	addi r7, r7, %lo(.L.str.3)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB8_5
.LBB8_3:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB8_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB8_4
.LBB8_5:
	ldw r1, r11+4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end8:
	.size	pli_lineno, .Lfunc_end8-pli_lineno
                                        # -- End function
	.globl	pli_fileopen                    # -- Begin function pli_fileopen
	.p2align	2
	.type	pli_fileopen,@function
pli_fileopen:                           # @pli_fileopen
# %bb.0:
	ldw r1, r3+64
	addi r3, r0, 0
	sne r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end9:
	.size	pli_fileopen, .Lfunc_end9-pli_fileopen
                                        # -- End function
	.globl	pli_set_pageno                  # -- Begin function pli_set_pageno
	.p2align	2
	.type	pli_set_pageno,@function
pli_set_pageno:                         # @pli_set_pageno
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r11, r4, r0
	add r12, r3, r0
	ldw r1, r3+64
	beq r1, r0, .LBB10_2
.LBB10_1:
	ldw r1, r12+20
	bne r1, r0, .LBB10_5
.LBB10_2:
	lui r7, %hi(.L.str.2)
	addi r7, r7, %lo(.L.str.2)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB10_5
.LBB10_3:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB10_4:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB10_4
.LBB10_5:
	stw r12+8, r11
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_set_pageno, .Lfunc_end10-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end11:
	.size	pli_io_end, .Lfunc_end11-pli_io_end
                                        # -- End function
	.globl	pli_get_skip                    # -- Begin function pli_get_skip
	.p2align	2
	.type	pli_get_skip,@function
pli_get_skip:                           # @pli_get_skip
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r3, r0
	addi r12, r0, 1
	sgt r1, r4, r12
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xori r13, r1, 1
	addi r14, r0, -1
	addi r15, r0, -2
	jal r0, .LBB12_2
.LBB12_1:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	ble r13, r0, .LBB12_5
.LBB12_2:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB12_6
.LBB12_3:
	stw r11+140, r12
	bne r1, r15, .LBB12_1
.LBB12_4:
	stw r11+136, r0
	addi r13, r13, -1
	bgt r13, r0, .LBB12_2
.LBB12_5:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB12_6:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, end_of_data
.Lfunc_end12:
	.size	pli_get_skip, .Lfunc_end12-pli_get_skip
                                        # -- End function
	.p2align	2                               # -- Begin function in_next
	.type	in_next,@function
in_next:                                # @in_next
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB13_4
.LBB13_1:
	addi r3, r0, 1
	stw r11+140, r3
	addi r3, r0, -2
	bne r1, r3, .LBB13_3
.LBB13_2:
	stw r11+136, r0
	jal r0, .LBB13_4
.LBB13_3:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
.LBB13_4:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end13:
	.size	in_next, .Lfunc_end13-in_next
                                        # -- End function
	.p2align	2                               # -- Begin function end_of_data
	.type	end_of_data,@function
end_of_data:                            # @end_of_data
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+148
	lui r4, %hi(io_line)
	ldw r5, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB14_4
.LBB14_1:
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB14_7
.LBB14_2:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB14_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB14_3
	jal r0, .LBB14_7
.LBB14_4:
	addi r1, r3, 172
	addi r6, r3, 80
	addi r4, r0, 70
	add r3, r1, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB14_7
.LBB14_5:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB14_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB14_6
.LBB14_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end14:
	.size	end_of_data, .Lfunc_end14-end_of_data
                                        # -- End function
	.globl	pli_get_item                    # -- Begin function pli_get_item
	.p2align	2
	.type	pli_get_item,@function
pli_get_item:                           # @pli_get_item
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	stw sp+4, fp
	stw sp+92, r11
	stw sp+88, r12
	stw sp+84, r13
	stw sp+80, r14
	stw sp+76, r15
	stw sp+72, r16
	stw sp+68, r17
	stw sp+64, r18
	stw sp+60, r19
	stw sp+56, r20
	stw sp+52, r21
	stw sp+48, r22
	stw sp+44, r23
	stw sp+40, r24
	stw sp+36, r25
	stw sp+32, r26
	stw sp+28, r27
	stw sp+24, r28
	add r12, r5, r0
	add r11, r4, r0
	add r13, r3, r0
	addi r15, r0, 46
	lui r16, %hi(.LJTI15_0)
	addi r16, r16, %lo(.LJTI15_0)
	addi r18, r0, -1
	addi r14, r0, 1
	addi r17, r0, -2
	jal r0, .LBB15_2
.LBB15_1:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_2:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB15_13
.LBB15_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB15_4:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_2
.LBB15_5:
	stw r13+140, r14
	bne r1, r17, .LBB15_1
.LBB15_6:
	stw r13+136, r0
	jal r0, .LBB15_2
.LBB15_7:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_10
.LBB15_8:
	stw r13+140, r14
	bne r1, r17, .LBB15_11
.LBB15_9:
	stw r13+136, r0
.LBB15_10:
	ldw r1, r13+144
	beq r1, r0, .LBB15_12
	jal r0, .LBB15_29
.LBB15_11:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
	ldw r1, r13+144
	bne r1, r0, .LBB15_29
.LBB15_12:
	stw r13+144, r14
	jal r0, .LBB15_2
.LBB15_13:
	addi r20, r0, 31
	addi r18, r0, -1
	lui r21, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r16, r0, 1
	addi r22, r0, 0
	addi r23, r0, 32
	addi r19, r0, 44
	add r14, r0, r0
	jal r0, .LBB15_16
.LBB15_14:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_15:
	add r3, r13, r0
	jal r31, in_peek
	addi r14, r14, 1
.LBB15_16:
	bgt r1, r20, .LBB15_19
.LBB15_17:
	beq r1, r17, .LBB15_33
.LBB15_18:
	bne r1, r18, .LBB15_21
	jal r0, .LBB15_64
.LBB15_19:
	beq r1, r23, .LBB15_33
.LBB15_20:
	beq r1, r19, .LBB15_33
.LBB15_21:
	addi r5, r14, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB15_23
.LBB15_22:
	seq r5, r4, r22
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r21+%lo(tokcap), r4
	add r24, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r24, r0
	stw r15+%lo(tokb), r3
	beq r3, r0, .LBB15_128
.LBB15_23:
	add r3, r3, r14
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_15
.LBB15_24:
	stw r13+140, r16
	bne r1, r17, .LBB15_14
.LBB15_25:
	stw r13+136, r0
	jal r0, .LBB15_15
.LBB15_26:
	ldw r1, r13+144
	beq r1, r0, .LBB15_37
.LBB15_27:
	ldw r1, r13+140
	beq r1, r0, .LBB15_37
.LBB15_28:
	stw r13+144, r0
.LBB15_29:
	stw r12+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r11+0, r1
	add r14, r0, r0
	jal r0, .LBB15_69
.LBB15_30:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_42
.LBB15_31:
	stw r13+140, r14
	bne r1, r17, .LBB15_41
.LBB15_32:
	stw r13+136, r0
	jal r0, .LBB15_42
.LBB15_33:
	stw r13+144, r0
	add r3, r13, r0
	add r20, r1, r0
	jal r31, in_peek
	bne r20, r19, .LBB15_38
.LBB15_34:
	beq r1, r18, .LBB15_66
.LBB15_35:
	stw r13+140, r16
	bne r1, r17, .LBB15_65
.LBB15_36:
	stw r13+136, r0
	stw r13+144, r16
	jal r0, .LBB15_68
.LBB15_37:
	add r3, r13, r0
	jal r31, end_of_data
	add r14, r18, r0
	jal r0, .LBB15_69
.LBB15_38:
	beq r1, r18, .LBB15_68
.LBB15_39:
	stw r13+140, r16
	bne r1, r17, .LBB15_67
.LBB15_40:
	stw r13+136, r0
	jal r0, .LBB15_68
.LBB15_41:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_42:
	addi r16, r0, 39
	lui r20, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r21, r0, 0
	add r22, r0, r0
	jal r0, .LBB15_44
.LBB15_43:
	ldw r3, r13+132
	addi r3, r3, 1
	stw r13+132, r3
	bne r1, r17, .LBB15_47
.LBB15_44:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_60
.LBB15_45:
	stw r13+140, r14
	bne r1, r17, .LBB15_43
.LBB15_46:
	stw r13+136, r0
	beq r1, r17, .LBB15_44
.LBB15_47:
	beq r1, r16, .LBB15_51
.LBB15_48:
	beq r1, r18, .LBB15_60
.LBB15_49:
	addi r5, r22, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB15_59
.LBB15_50:
	seq r5, r4, r21
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r20+%lo(tokcap), r4
	add r15, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r15, r0
	stw r19+%lo(tokb), r3
	bne r3, r0, .LBB15_59
	jal r0, .LBB15_128
.LBB15_51:
	add r3, r13, r0
	jal r31, in_peek
	add r15, r1, r0
	add r3, r13, r0
	jal r31, in_peek
	bne r15, r16, .LBB15_70
.LBB15_52:
	beq r1, r18, .LBB15_56
.LBB15_53:
	stw r13+140, r14
	bne r1, r17, .LBB15_55
.LBB15_54:
	stw r13+136, r0
	jal r0, .LBB15_56
.LBB15_55:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_56:
	addi r4, r22, 2
	ldw r1, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	bge r4, r1, .LBB15_58
.LBB15_57:
	add r1, r16, r0
	jal r0, .LBB15_59
.LBB15_58:
	seq r4, r1, r21
	slli r1, r1, 1
	sub r4, r0, r4
	xori r5, r1, 256
	and r4, r5, r4
	xor r4, r1, r4
	stw r20+%lo(tokcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r19+%lo(tokb), r1
	add r1, r16, r0
	beq r3, r0, .LBB15_128
.LBB15_59:
	add r3, r3, r22
	stb r3+0, r1
	addi r22, r22, 1
	jal r0, .LBB15_44
.LBB15_60:
	ldw r1, r19+%lo(tokb)
	add r1, r1, r22
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.5)
	addi r7, r7, %lo(.L.str.5)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB15_63
.LBB15_61:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB15_62:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB15_62
.LBB15_63:
	add r14, r18, r0
	jal r0, .LBB15_69
.LBB15_64:
	stw r13+144, r0
	jal r0, .LBB15_68
.LBB15_65:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_66:
	stw r13+144, r16
	jal r0, .LBB15_68
.LBB15_67:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_68:
	ldw r1, r15+%lo(tokb)
	add r3, r1, r14
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r14
	addi r14, r0, 3
.LBB15_69:
	add r1, r14, r0
	ldw r28, sp+24
	ldw r27, sp+28
	ldw r26, sp+32
	ldw r25, sp+36
	ldw r24, sp+40
	ldw r23, sp+44
	ldw r22, sp+48
	ldw r21, sp+52
	ldw r20, sp+56
	ldw r19, sp+60
	ldw r18, sp+64
	ldw r17, sp+68
	ldw r16, sp+72
	ldw r15, sp+76
	ldw r14, sp+80
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 96
	jalr r0, r31, 0
.LBB15_70:
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB15_74
.LBB15_71:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_76
.LBB15_72:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r17, .LBB15_75
.LBB15_73:
	stw r13+136, r0
	jal r0, .LBB15_76
.LBB15_74:
	add r16, r22, r0
	jal r0, .LBB15_103
.LBB15_75:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_76:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB15_80
.LBB15_77:
	addi r3, r0, 49
	beq r1, r3, .LBB15_81
.LBB15_78:
	addi r3, r0, 50
	bne r1, r3, .LBB15_82
.LBB15_79:
	addi r23, r0, 2
	jal r0, .LBB15_83
.LBB15_80:
	addi r23, r0, 1
	jal r0, .LBB15_87
.LBB15_81:
	addi r23, r0, 1
	jal r0, .LBB15_83
.LBB15_82:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r23, r1, 4
.LBB15_83:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB15_87
.LBB15_84:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r17, .LBB15_86
.LBB15_85:
	stw r13+136, r0
	jal r0, .LBB15_87
.LBB15_86:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_87:
	slli r1, r22, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB15_128
.LBB15_88:
	add r14, r1, r0
	beq r22, r0, .LBB15_101
.LBB15_89:
	addi r24, r0, 1
	sll r25, r24, r23
	addi r26, r23, -1
	lui r15, %hi(.L.str.45)
	addi r15, r15, %lo(.L.str.45)
	add r27, r14, r0
	add r16, r0, r0
	add r28, r0, r0
.LBB15_90:
	add fp, r16, r0
	ldw r1, r19+%lo(tokb)
	add r1, r1, r28
	ldbu r3, r1+0
	jal r31, toupper
	add r16, r1, r0
	add r3, r15, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r21
	sne r4, r16, r21
	sub r1, r1, r15
	xor r1, r1, r18
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r1, r1, r18
	blt r1, r0, .LBB15_123
.LBB15_91:
	bge r1, r25, .LBB15_123
.LBB15_92:
	add r16, fp, r23
	add r3, r26, r0
	add r4, r27, r0
.LBB15_93:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r21
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r18, .LBB15_93
.LBB15_94:
	addi r28, r28, 1
	add r27, r27, r23
	bne r28, r22, .LBB15_90
.LBB15_95:
	blt r16, r24, .LBB15_101
.LBB15_96:
	ldw r3, r20+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	add r15, r23, fp
	add r22, r0, r0
	jal r0, .LBB15_98
.LBB15_97:
	addi r4, r22, 1
	add r5, r1, r22
	stb r5+0, r23
	add r22, r4, r0
	beq r15, r4, .LBB15_102
.LBB15_98:
	add r4, r14, r22
	ldbu r23, r4+0
	addi r4, r22, 2
	blt r4, r3, .LBB15_97
.LBB15_99:
	seq r4, r3, r21
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r20+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r19+%lo(tokb), r1
	beq r1, r0, .LBB15_128
.LBB15_100:
	ldw r3, r20+%lo(tokcap)
	jal r0, .LBB15_97
.LBB15_101:
	add r16, r0, r0
.LBB15_102:
	add r3, r14, r0
	jal r31, free
	addi r14, r0, 2
.LBB15_103:
	add r3, r13, r0
	jal r31, in_peek
	stw r13+144, r0
	addi r3, r0, 31
	bgt r1, r3, .LBB15_106
.LBB15_104:
	beq r1, r17, .LBB15_119
.LBB15_105:
	beq r1, r18, .LBB15_127
	jal r0, .LBB15_111
.LBB15_106:
	addi r3, r0, 32
	beq r1, r3, .LBB15_119
.LBB15_107:
	addi r3, r0, 44
	bne r1, r3, .LBB15_111
.LBB15_108:
	add r3, r13, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r13+144, r1
	jal r0, .LBB15_127
.LBB15_109:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_110:
	add r3, r13, r0
	jal r31, in_peek
	addi r16, r16, 1
.LBB15_111:
	addi r3, r1, 2
	addi r4, r0, 2
	bltu r3, r4, .LBB15_122
.LBB15_112:
	addi r3, r0, 32
	beq r1, r3, .LBB15_122
.LBB15_113:
	addi r3, r0, 44
	beq r1, r3, .LBB15_122
.LBB15_114:
	addi r5, r16, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB15_116
.LBB15_115:
	seq r5, r4, r21
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r20+%lo(tokcap), r4
	add r14, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r14, r0
	stw r19+%lo(tokb), r3
	beq r3, r0, .LBB15_128
.LBB15_116:
	add r3, r3, r16
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_110
.LBB15_117:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r17, .LBB15_109
.LBB15_118:
	stw r13+136, r0
	jal r0, .LBB15_110
.LBB15_119:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r18, .LBB15_127
.LBB15_120:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r17, .LBB15_126
.LBB15_121:
	stw r13+136, r0
	jal r0, .LBB15_127
.LBB15_122:
	addi r14, r0, 3
	jal r0, .LBB15_127
.LBB15_123:
	add r3, r14, r0
	jal r31, free
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.7)
	addi r7, r7, %lo(.L.str.7)
	addi r3, r0, 1
	addi r4, r0, 615
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB15_63
.LBB15_124:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB15_125:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB15_125
	jal r0, .LBB15_63
.LBB15_126:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB15_127:
	ldw r1, r19+%lo(tokb)
	add r3, r1, r16
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r16
	jal r0, .LBB15_69
.LBB15_128:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end15:
	.size	pli_get_item, .Lfunc_end15-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI15_0,@object
.LJTI15_0:
	.word	.LBB15_4
	.word	.LBB15_26
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_4
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_30
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_13
	.word	.LBB15_7
	.size	.LJTI15_0, 188
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function in_peek
	.type	in_peek,@function
in_peek:                                # @in_peek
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
	add r11, r3, r0
	ldw r1, r3+136
	beq r1, r0, .LBB16_3
.LBB16_1:
	ldw r1, r11+132
	ldw r3, r11+124
	bge r1, r3, .LBB16_15
.LBB16_2:
	ldw r3, r11+120
	add r1, r3, r1
	ldbu r1, r1+0
	jal r0, .LBB16_16
.LBB16_3:
	ldw r1, r11+148
	addi r13, r0, 1
	bne r1, r13, .LBB16_5
.LBB16_4:
	addi r1, r0, -1
	jal r0, .LBB16_16
.LBB16_5:
	stw r11+124, r0
	ldw r3, r11+76
	jal r31, getc
	add r12, r1, r0
	addi r1, r0, -1
	beq r12, r1, .LBB16_16
.LBB16_6:
	addi r14, r0, -1
	addi r15, r0, 10
	addi r16, r0, 13
	addi r17, r0, 0
	jal r0, .LBB16_8
.LBB16_7:
	ldw r3, r11+76
	jal r31, getc
	add r12, r1, r0
.LBB16_8:
	beq r12, r14, .LBB16_14
.LBB16_9:
	beq r12, r15, .LBB16_14
.LBB16_10:
	ldw r1, r11+124
	addi r3, r1, 1
	ldw r1, r11+128
	blt r3, r1, .LBB16_12
.LBB16_11:
	seq r3, r1, r17
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 256
	and r3, r4, r3
	xor r4, r1, r3
	stw r11+128, r4
	ldw r3, r11+120
	jal r31, realloc
	stw r11+120, r1
	beq r1, r0, .LBB16_17
.LBB16_12:
	beq r12, r16, .LBB16_7
.LBB16_13:
	ldw r1, r11+120
	ldw r3, r11+124
	addi r4, r3, 1
	stw r11+124, r4
	add r1, r1, r3
	stb r1+0, r12
	jal r0, .LBB16_7
.LBB16_14:
	stw r11+136, r13
	stw r11+132, r0
	add r1, r0, r0
	ldw r3, r11+124
	blt r1, r3, .LBB16_2
.LBB16_15:
	ldw r1, r11+148
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB16_16:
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
.LBB16_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end16:
	.size	in_peek, .Lfunc_end16-in_peek
                                        # -- End function
	.globl	pli_raise                       # -- Begin function pli_raise
	.p2align	2
	.type	pli_raise,@function
pli_raise:                              # @pli_raise
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB17_3
.LBB17_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB17_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB17_2
.LBB17_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end17:
	.size	pli_raise, .Lfunc_end17-pli_raise
                                        # -- End function
	.globl	pli_sfile_in                    # -- Begin function pli_sfile_in
	.p2align	2
	.type	pli_sfile_in,@function
pli_sfile_in:                           # @pli_sfile_in
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r12, r4, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	lui r14, %hi(sfile_in+120)
	ldw r3, r14+%lo(sfile_in+120)
	lui r13, %hi(sfile_in)
	addi r13, r13, %lo(sfile_in)
	jal r31, free
	addi r5, r0, 184
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r13, r0, 1
	lui r1, %hi(sfile_in+148)
	stw r1+%lo(sfile_in+148), r13
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw r14+%lo(sfile_in+120), r1
	beq r1, r0, .LBB18_2
.LBB18_1:
	addi r3, r0, 0
	sgt r3, r12, r3
	sub r3, r0, r3
	and r12, r12, r3
	add r3, r1, r0
	add r4, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	lui r1, %hi(sfile_in+124)
	stw r1+%lo(sfile_in+124), r12
	lui r1, %hi(sfile_in)
	addi r1, r1, %lo(sfile_in)
	lui r3, %hi(sfile_in+128)
	stw r3+%lo(sfile_in+128), r12
	lui r3, %hi(sfile_in+136)
	stw r3+%lo(sfile_in+136), r13
	lui r3, %hi(sfile_in+140)
	stw r3+%lo(sfile_in+140), r13
	lui r3, %hi(sfile_in+144)
	stw r3+%lo(sfile_in+144), r13
	lui r3, %hi(sfile_in+64)
	stw r3+%lo(sfile_in+64), r13
	addi r3, r0, 5
	lui r4, %hi(sfile_in+72)
	stw r4+%lo(sfile_in+72), r3
	lui r3, 524288
	addi r3, r3, -1
	lui r4, %hi(sfile_in+12)
	stw r4+%lo(sfile_in+12), r3
	lui r3, %hi(sfile_in+24)
	stw r3+%lo(sfile_in+24), r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB18_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.8)
	addi r4, r4, %lo(.L.str.8)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end18:
	.size	pli_sfile_in, .Lfunc_end18-pli_sfile_in
                                        # -- End function
	.globl	pli_sfile_out                   # -- Begin function pli_sfile_out
	.p2align	2
	.type	pli_sfile_out,@function
pli_sfile_out:                          # @pli_sfile_out
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	lui r13, %hi(sfile_out)
	addi r13, r13, %lo(sfile_out)
	addi r5, r0, 184
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r1, r0, 2
	lui r3, %hi(sfile_out+148)
	stw r3+%lo(sfile_out+148), r1
	lui r1, %hi(sfile_out+152)
	stw r1+%lo(sfile_out+152), r12
	lui r1, %hi(sfile_out+160)
	stw r1+%lo(sfile_out+160), r11
	addi r1, r0, 1
	lui r3, %hi(sfile_out+64)
	stw r3+%lo(sfile_out+64), r1
	addi r1, r0, 9
	lui r3, %hi(sfile_out+72)
	stw r3+%lo(sfile_out+72), r1
	lui r1, 524288
	addi r1, r1, -1
	lui r3, %hi(sfile_out+12)
	stw r3+%lo(sfile_out+12), r1
	lui r3, %hi(sfile_out+16)
	stw r3+%lo(sfile_out+16), r1
	lui r1, %hi(sfile_out+24)
	stw r1+%lo(sfile_out+24), r0
	lui r1, %hi(sfile_out+60)
	stw r1+%lo(sfile_out+60), r0
	add r1, r13, r0
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end19:
	.size	pli_sfile_out, .Lfunc_end19-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+156
	jalr r0, r31, 0
.Lfunc_end20:
	.size	pli_sfile_len, .Lfunc_end20-pli_sfile_len
                                        # -- End function
	.globl	pli_put_skip                    # -- Begin function pli_put_skip
	.p2align	2
	.type	pli_put_skip,@function
pli_put_skip:                           # @pli_put_skip
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	beq r4, r0, .LBB21_11
.LBB21_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r12, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB21_9
.LBB21_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB21_10
.LBB21_3:
	add r4, r1, r12
	bge r3, r4, .LBB21_10
.LBB21_4:
	addi r12, r1, -1
.LBB21_5:
	add r3, r11, r0
	jal r31, put_linemark
	ldw r1, r11+16
	addi r12, r12, 1
	blt r12, r1, .LBB21_5
.LBB21_6:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 173
	addi r6, r11, 80
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB21_12
.LBB21_7:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB21_8:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB21_8
	jal r0, .LBB21_12
.LBB21_9:
	add r3, r11, r0
	jal r31, put_linemark
	addi r12, r12, -1
	bne r12, r0, .LBB21_9
	jal r0, .LBB21_12
.LBB21_10:
	add r3, r11, r0
	jal r31, put_linemark
	addi r12, r12, -1
	bne r12, r0, .LBB21_10
	jal r0, .LBB21_12
.LBB21_11:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
.LBB21_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end21:
	.size	pli_put_skip, .Lfunc_end21-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+148
	addi r5, r0, 2
	bne r1, r5, .LBB22_3
.LBB22_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+156
	ldw r5, r3+160
	bge r1, r5, .LBB22_4
.LBB22_2:
	ldw r5, r3+152
	addi r6, r1, 1
	stw r3+156, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB22_7
.LBB22_3:
	ldw r1, r3+76
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB22_4:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB22_7
.LBB22_5:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB22_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB22_6
.LBB22_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end22:
	.size	put_char, .Lfunc_end22-put_char
                                        # -- End function
	.p2align	2                               # -- Begin function put_linemark
	.type	put_linemark,@function
put_linemark:                           # @put_linemark
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r3, r0
	ldw r1, r3+148
	addi r3, r0, 2
	bne r1, r3, .LBB23_3
.LBB23_1:
	ldw r1, r11+156
	ldw r3, r11+160
	bge r1, r3, .LBB23_5
.LBB23_2:
	ldw r3, r11+152
	addi r4, r1, 1
	stw r11+156, r4
	add r1, r3, r1
	addi r3, r0, 10
	stb r1+0, r3
	jal r0, .LBB23_4
.LBB23_3:
	ldw r4, r11+76
	addi r3, r0, 10
	jal r31, putc
.LBB23_4:
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB23_5:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB23_4
.LBB23_6:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB23_7:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB23_7
	jal r0, .LBB23_4
.Lfunc_end23:
	.size	put_linemark, .Lfunc_end23-put_linemark
                                        # -- End function
	.globl	pli_put_page                    # -- Begin function pli_put_page
	.p2align	2
	.type	pli_put_page,@function
pli_put_page:                           # @pli_put_page
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r3, r0
	ldw r1, r3+148
	addi r3, r0, 2
	bne r1, r3, .LBB24_3
.LBB24_1:
	ldw r1, r11+156
	ldw r3, r11+160
	bge r1, r3, .LBB24_5
.LBB24_2:
	ldw r3, r11+152
	addi r4, r1, 1
	stw r11+156, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB24_4
.LBB24_3:
	ldw r4, r11+76
	addi r3, r0, 12
	jal r31, putc
.LBB24_4:
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
	stw r11+116, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB24_5:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB24_4
.LBB24_6:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB24_7:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB24_7
	jal r0, .LBB24_4
.Lfunc_end24:
	.size	pli_put_page, .Lfunc_end24-pli_put_page
                                        # -- End function
	.globl	pli_put_line                    # -- Begin function pli_put_line
	.p2align	2
	.type	pli_put_line,@function
pli_put_line:                           # @pli_put_line
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	ldw r3, r3+0
	ldw r1, r11+4
	bne r3, r0, .LBB25_3
.LBB25_1:
	bne r4, r1, .LBB25_3
.LBB25_2:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB25_3:
	ldw r3, r11+16
	ble r4, r1, .LBB25_6
.LBB25_4:
	bgt r4, r3, .LBB25_7
.LBB25_5:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_skip
.LBB25_6:
	bgt r3, r1, .LBB25_9
.LBB25_7:
	ble r4, r3, .LBB25_14
.LBB25_8:
	blt r3, r1, .LBB25_14
.LBB25_9:
	addi r12, r1, -1
.LBB25_10:
	add r3, r11, r0
	jal r31, put_linemark
	ldw r1, r11+16
	addi r12, r12, 1
	blt r12, r1, .LBB25_10
.LBB25_11:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 173
	addi r6, r11, 80
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB25_2
.LBB25_12:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB25_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB25_13
	jal r0, .LBB25_2
.LBB25_14:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_page
.Lfunc_end25:
	.size	pli_put_line, .Lfunc_end25-pli_put_line
                                        # -- End function
	.globl	pli_put_list_end                # -- Begin function pli_put_list_end
	.p2align	2
	.type	pli_put_list_end,@function
pli_put_list_end:                       # @pli_put_list_end
# %bb.0:
	addi r4, r0, 32
	jal r0, out_symbol
.Lfunc_end26:
	.size	pli_put_list_end, .Lfunc_end26-pli_put_list_end
                                        # -- End function
	.p2align	2                               # -- Begin function out_symbol
	.type	out_symbol,@function
out_symbol:                             # @out_symbol
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	stw sp+68, r13
	stw sp+64, r14
	stw sp+60, r15
	stw sp+56, r16
	stw sp+52, r17
	stw sp+48, r18
	stw sp+44, r19
	stw sp+40, r20
	stw sp+36, r21
	stw sp+32, r22
	stw sp+28, r23
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+148
	addi r3, r0, 2
	beq r1, r3, .LBB27_16
.LBB27_1:
	ldw r1, r11+20
	beq r1, r0, .LBB27_14
.LBB27_2:
	addi r13, r11, 173
	addi r14, r11, 80
	addi r15, r11, 178
	addi r19, r0, 1
	lui r20, %hi(io_line)
	addi r16, r0, 91
	lui r21, %hi(on_n)
	lui r22, %hi(on_st)
	addi r23, r0, 40
	addi r17, r0, 90
	jal r0, .LBB27_4
.LBB27_3:
	ldw r1, r11+20
	beq r1, r0, .LBB27_14
.LBB27_4:
	ldw r1, r11+0
	bne r1, r0, .LBB27_7
.LBB27_5:
	ldw r3, r11+4
	bne r3, r19, .LBB27_7
.LBB27_6:
	ldw r3, r11+116
	beq r3, r0, .LBB27_12
.LBB27_7:
	ldw r3, r11+12
	blt r1, r3, .LBB27_16
.LBB27_8:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB27_15
.LBB27_9:
	add r3, r11, r0
	jal r31, put_linemark
	ldw r5, r20+%lo(io_line)
	add r3, r13, r0
	add r4, r17, r0
	add r6, r14, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r18, r1, r0
.LBB27_10:
	ldw r1, r21+%lo(on_n)
	ble r1, r18, .LBB27_3
.LBB27_11:
	addi r3, r1, -1
	stw r21+%lo(on_n), r3
	ldw r3, r22+%lo(on_st)
	mul r1, r1, r23
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB27_10
.LBB27_12:
	stw r11+116, r19
	ldw r5, r20+%lo(io_line)
	add r3, r15, r0
	add r4, r16, r0
	add r6, r14, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r18, r1, r0
	ldw r1, r21+%lo(on_n)
	ble r1, r18, .LBB27_3
.LBB27_13:
	addi r3, r1, -1
	stw r21+%lo(on_n), r3
	ldw r3, r22+%lo(on_st)
	mul r1, r1, r23
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r21+%lo(on_n)
	bgt r1, r18, .LBB27_13
	jal r0, .LBB27_3
.LBB27_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB27_16
.LBB27_15:
	add r3, r11, r0
	jal r31, put_linemark
.LBB27_16:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	ldw r1, r11+0
	addi r1, r1, 1
	stw r11+0, r1
	stw r11+116, r0
	ldw r23, sp+28
	ldw r22, sp+32
	ldw r21, sp+36
	ldw r20, sp+40
	ldw r19, sp+44
	ldw r18, sp+48
	ldw r17, sp+52
	ldw r16, sp+56
	ldw r15, sp+60
	ldw r14, sp+64
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end27:
	.size	out_symbol, .Lfunc_end27-out_symbol
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB28_5
.LBB28_1:
	ldw r1, r3+24
	blt r1, r4, .LBB28_8
.LBB28_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB28_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB28_6
.LBB28_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB28_3
	jal r0, .LBB28_8
.LBB28_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB28_7
.LBB28_6:
	add r1, r0, r0
.LBB28_7:
	stw r3+60, r1
.LBB28_8:
	jalr r0, r31, 0
.Lfunc_end28:
	.size	pli_put_list, .Lfunc_end28-pli_put_list
                                        # -- End function
	.globl	pli_put_char                    # -- Begin function pli_put_char
	.p2align	2
	.type	pli_put_char,@function
pli_put_char:                           # @pli_put_char
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r11, r5, r0
	addi r1, r0, 0
	sgt r1, r5, r1
	sub r1, r0, r1
	and r5, r5, r1
	ldw r1, r3+20
	beq r1, r0, .LBB29_2
.LBB29_1:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, put_item
.LBB29_2:
	slli r1, r5, 1
	addi r1, r1, 3
	add r12, r3, r0
	add r3, r1, r0
	add r13, r4, r0
	jal r31, malloc
	add r3, r12, r0
	add r12, r1, r0
	addi r1, r0, 39
	stb r12+0, r1
	addi r6, r0, 1
	blt r11, r6, .LBB29_8
.LBB29_3:
	add r4, r13, r0
	addi r6, r0, 1
	jal r0, .LBB29_6
.LBB29_4:
	addi r6, r6, 2
	add r5, r12, r5
	stb r5+0, r1
.LBB29_5:
	addi r11, r11, -1
	addi r4, r4, 1
	beq r11, r0, .LBB29_8
.LBB29_6:
	ldbu r7, r4+0
	addi r5, r6, 1
	add r8, r12, r6
	stb r8+0, r7
	beq r7, r1, .LBB29_4
.LBB29_7:
	add r6, r5, r0
	jal r0, .LBB29_5
.LBB29_8:
	addi r5, r6, 1
	add r4, r12, r6
	stb r4+0, r1
	add r4, r12, r0
	jal r31, put_item
	add r3, r12, r0
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, free
.Lfunc_end29:
	.size	pli_put_char, .Lfunc_end29-pli_put_char
                                        # -- End function
	.p2align	2                               # -- Begin function put_item
	.type	put_item,@function
put_item:                               # @put_item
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
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	ldw r1, r3+20
	ldw r16, r3+60
	beq r1, r0, .LBB30_7
.LBB30_1:
	beq r16, r0, .LBB30_29
.LBB30_2:
	ldw r1, r13+24
	addi r14, r0, 1
	blt r1, r14, .LBB30_9
.LBB30_3:
	ldw r3, r13+0
	addi r4, r13, 28
	add r5, r0, r0
	jal r0, .LBB30_5
.LBB30_4:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB30_10
.LBB30_5:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB30_4
.LBB30_6:
	ldw r7, r13+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB30_4
.LBB30_7:
	beq r16, r0, .LBB30_29
.LBB30_8:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
	jal r0, .LBB30_29
.LBB30_9:
	add r5, r0, r0
.LBB30_10:
	bge r5, r16, .LBB30_16
.LBB30_11:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pli_put_skip
	ldw r1, r13+24
	blt r1, r14, .LBB30_29
.LBB30_12:
	ldw r3, r13+28
	beq r3, r14, .LBB30_29
.LBB30_13:
	addi r3, r13, 28
	ldw r4, r13+0
	addi r4, r4, 1
.LBB30_14:
	ldw r5, r3+0
	bgt r5, r4, .LBB30_26
.LBB30_15:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB30_14
	jal r0, .LBB30_29
.LBB30_16:
	blt r16, r14, .LBB30_29
.LBB30_17:
	addi r17, r13, 28
	addi r15, r0, 32
	add r18, r0, r0
	jal r0, .LBB30_19
.LBB30_18:
	addi r18, r18, 1
	beq r18, r16, .LBB30_29
.LBB30_19:
	ldw r1, r13+24
	blt r1, r14, .LBB30_18
.LBB30_20:
	ldw r3, r13+0
	addi r3, r3, 1
	add r4, r17, r0
.LBB30_21:
	ldw r5, r4+0
	bgt r5, r3, .LBB30_23
.LBB30_22:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB30_21
	jal r0, .LBB30_18
.LBB30_23:
	blt r5, r0, .LBB30_18
.LBB30_24:
	addi r19, r5, -1
.LBB30_25:
	add r3, r13, r0
	add r4, r15, r0
	jal r31, out_symbol
	ldw r1, r13+0
	blt r1, r19, .LBB30_25
	jal r0, .LBB30_18
.LBB30_26:
	blt r5, r0, .LBB30_29
.LBB30_27:
	addi r15, r5, -1
	addi r14, r0, 32
.LBB30_28:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r13+0
	blt r1, r15, .LBB30_28
.LBB30_29:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB30_32
.LBB30_30:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB30_32
.LBB30_31:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB30_32:
	blt r11, r14, .LBB30_34
.LBB30_33:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB30_33
.LBB30_34:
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
.Lfunc_end30:
	.size	put_item, .Lfunc_end30-put_item
                                        # -- End function
	.globl	pli_put_bit1                    # -- Begin function pli_put_bit1
	.p2align	2
	.type	pli_put_bit1,@function
pli_put_bit1:                           # @pli_put_bit1
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	addi r1, r0, 39
	stb sp+28, r1
	addi r1, r0, 0
	seq r1, r4, r1
	xori r1, r1, 49
	addi r4, sp, 28
	addi r5, r4, 1
	stb r5+0, r1
	addi r1, r4, 2
	lui r5, 4
	addi r5, r5, 551
	sth r1+0, r5
	addi r5, r0, 4
	jal r31, put_item
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end31:
	.size	pli_put_bit1, .Lfunc_end31-pli_put_bit1
                                        # -- End function
	.globl	pli_fix2char                    # -- Begin function pli_fix2char
	.p2align	2
	.type	pli_fix2char,@function
pli_fix2char:                           # @pli_fix2char
# %bb.0:
	add r7, r6, r0
	add r6, r5, r0
	srai r5, r4, 31
	jal r0, fix_chars
.Lfunc_end32:
	.size	pli_fix2char, .Lfunc_end32-pli_fix2char
                                        # -- End function
	.p2align	2                               # -- Begin function fix_chars
	.type	fix_chars,@function
fix_chars:                              # @fix_chars
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	stw sp+92, r11
	stw sp+88, r12
	stw sp+84, r13
	stw sp+80, r14
	stw sp+76, r15
	stw sp+72, r16
	stw sp+68, r17
	stw sp+64, r18
	stw sp+60, r19
	srai r1, r5, 31
	xor r4, r4, r1
	sltu r8, r4, r1
	xor r9, r5, r1
	sub r9, r9, r1
	sub r8, r9, r8
	sub r11, r4, r1
	lui r4, 838861
	addi r1, r4, -819
	addi r10, r0, -4
	addi lr, r4, -820
	addi r4, sp, 20
	addi r12, r0, 9
	addi r13, r0, 0
	add r9, r0, r0
.LBB33_1:
	add r14, r9, r0
	srli r9, r11, 1
	slli r15, r8, 31
	or  r9, r9, r15
	srli r15, r8, 1
	add r16, r9, r15
	sltu r17, r16, r9
	add r16, r16, r17
	mulhu r17, r16, r1
	and r18, r17, r10
	srli r17, r17, 2
	add r17, r18, r17
	sub r16, r16, r17
	sub r17, r9, r16
	mul r18, r17, lr
	mulhu r19, r17, r1
	add r18, r19, r18
	sltu r9, r9, r16
	sub r9, r15, r9
	mul r9, r9, r1
	add r15, r18, r9
	mul r16, r17, r1
	slli r9, r17, 1
	sub r9, r11, r9
	ori  r17, r9, 48
	addi r9, r14, 1
	add r14, r4, r14
	stb r14+0, r17
	sgtu r11, r11, r12
	sne r14, r8, r13
	xor r11, r11, r14
	seq r8, r8, r13
	and r8, r11, r8
	xor r14, r14, r8
	add r11, r16, r0
	add r8, r15, r0
	bne r14, r0, .LBB33_1
.LBB33_2:
	addi r8, r9, -1
	bge r8, r7, .LBB33_6
.LBB33_3:
	add r10, r4, r9
	addi r1, r7, 1
	sub r9, r7, r9
	addi r9, r9, 1
	addi lr, r0, 48
.LBB33_4:
	stb r10+0, lr
	addi r9, r9, -1
	addi r10, r10, 1
	bne r9, r0, .LBB33_4
.LBB33_5:
	add r9, r1, r0
.LBB33_6:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB33_9
.LBB33_7:
	addi lr, r0, 32
	add r11, r3, r0
	add r12, r1, r0
.LBB33_8:
	stb r11+0, lr
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB33_8
.LBB33_9:
	blt r7, r10, .LBB33_13
.LBB33_10:
	addi r10, r3, 2
	add lr, r4, r0
	add r11, r7, r0
.LBB33_11:
	ldbu r12, lr+0
	add r13, r10, r6
	stb r13+0, r12
	addi r6, r6, -1
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB33_11
.LBB33_12:
	addi r10, r6, 1
	add r6, r3, r6
	addi lr, r0, 46
	stb r6+2, lr
	blt r7, r9, .LBB33_14
	jal r0, .LBB33_16
.LBB33_13:
	addi r10, r6, 2
	bge r7, r9, .LBB33_16
.LBB33_14:
	xor r6, r7, r8
	sgt r9, r7, r8
	sub r9, r0, r9
	and r6, r6, r9
	xor r6, r8, r6
	sub r6, r6, r7
	addi r6, r6, 1
	add r4, r4, r7
.LBB33_15:
	add r7, r10, r0
	ldbu r8, r4+0
	addi r10, r10, -1
	add r7, r3, r7
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB33_15
.LBB33_16:
	addi r4, r0, -1
	bgt r5, r4, .LBB33_19
.LBB33_17:
	blt r10, r0, .LBB33_19
.LBB33_18:
	add r3, r3, r10
	addi r4, r0, 45
	stb r3+0, r4
.LBB33_19:
	ldw r19, sp+60
	ldw r18, sp+64
	ldw r17, sp+68
	ldw r16, sp+72
	ldw r15, sp+76
	ldw r14, sp+80
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end33:
	.size	fix_chars, .Lfunc_end33-fix_chars
                                        # -- End function
	.globl	pli_put_fixed                   # -- Begin function pli_put_fixed
	.p2align	2
	.type	pli_put_fixed,@function
pli_put_fixed:                          # @pli_put_fixed
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	add r7, r6, r0
	add r6, r5, r0
	add r11, r3, r0
	srai r5, r4, 31
	addi r12, sp, 24
	add r3, r12, r0
	jal r31, fix_chars
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end34:
	.size	pli_put_fixed, .Lfunc_end34-pli_put_fixed
                                        # -- End function
	.globl	pli_dec                         # -- Begin function pli_dec
	.p2align	2
	.type	pli_dec,@function
pli_dec:                                # @pli_dec
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -432
	stw sp+0, lr
	addi r1, sp, 2047
	stw r1+429, r11
	stw r1+425, r12
	stw r1+421, r13
	stw r1+417, r14
	stw r1+413, r15
	stw r1+409, r16
	stw r1+405, r17
	stw r1+401, r18
	stw r1+397, r19
	stw r1+393, r20
	add r11, r5, r0
	add r12, r4, r0
	andi r4, r7, 255
	srli lr, r4, 1
	srli r1, r7, 8
	andi r13, r1, 255
	stw sp+1052, r13
	add r1, r6, lr
	ldbu r14, r1+0
	andi r1, r14, 15
	addi r5, r0, 13
	seq r15, r1, r5
	addi r7, r0, 11
	seq r1, r1, r7
	or  r17, r15, r1
	stw sp+1044, r17
	addi r1, sp, 1044
	srli r14, r14, 4
	stb sp+1056, r14
	beq lr, r0, .LBB35_4
.LBB35_1:
	addi r6, r6, -1
	addi r15, r0, 1
	add r14, r0, r0
.LBB35_2:
	add r16, lr, r0
	addi lr, lr, -1
	add r18, r6, r16
	ldbu r18, r18+0
	andi r19, r18, 15
	addi r20, sp, 1044
	add r20, r20, r14
	stb r20+13, r19
	srli r18, r18, 4
	stb r20+14, r18
	addi r14, r14, 2
	bgtu r16, r15, .LBB35_2
.LBB35_3:
	addi r6, r14, 1
	jal r0, .LBB35_5
.LBB35_4:
	addi r6, r0, 1
.LBB35_5:
	addi r1, r1, 12
	xor lr, r6, r4
	slt r6, r6, r4
	sub r6, r0, r6
	and r6, lr, r6
	xor r14, r4, r6
	stw sp+1048, r14
	beq r4, r0, .LBB35_11
.LBB35_6:
	addi r4, r0, 9
	add r6, r1, r0
	add lr, r14, r0
.LBB35_7:
	ldbu r15, r6+0
	sgtu r16, r15, r4
	sub r16, r0, r16
	and r16, r15, r16
	xor r15, r15, r16
	stb r6+0, r15
	addi lr, lr, -1
	addi r6, r6, 1
	bne lr, r0, .LBB35_7
.LBB35_8:
	addi r4, sp, 1044
	addi r4, r4, 11
	addi r6, r0, 1
.LBB35_9:
	add lr, r14, r0
	add r14, r4, r14
	ldbu r14, r14+0
	bne r14, r0, .LBB35_12
.LBB35_10:
	addi r14, lr, -1
	stw sp+1048, r14
	bgtu lr, r6, .LBB35_9
.LBB35_11:
	stw sp+1044, r0
	add r17, r0, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB35_25
	jal r0, .LBB35_13
.LBB35_12:
	add r14, lr, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB35_25
.LBB35_13:
	andi r6, r9, 255
	srli lr, r6, 1
	srli r4, r9, 8
	andi r4, r4, 255
	stw sp+960, r4
	add r4, r8, lr
	ldbu r15, r4+0
	andi r4, r15, 15
	seq r5, r4, r5
	seq r4, r4, r7
	or  r4, r5, r4
	stw sp+952, r4
	addi r5, sp, 952
	srli r7, r15, 4
	stb sp+964, r7
	beq lr, r0, .LBB35_17
.LBB35_14:
	addi r7, r8, -1
	addi r15, r0, 1
	add r8, r0, r0
.LBB35_15:
	add r16, lr, r0
	addi lr, lr, -1
	add r18, r7, r16
	ldbu r18, r18+0
	andi r19, r18, 15
	addi r20, sp, 952
	add r20, r20, r8
	stb r20+13, r19
	srli r18, r18, 4
	stb r20+14, r18
	addi r8, r8, 2
	bgtu r16, r15, .LBB35_15
.LBB35_16:
	addi r7, r8, 1
	jal r0, .LBB35_18
.LBB35_17:
	addi r7, r0, 1
.LBB35_18:
	xor r8, r7, r6
	slt r7, r7, r6
	sub r7, r0, r7
	and r7, r8, r7
	xor r7, r6, r7
	stw sp+956, r7
	beq r6, r0, .LBB35_24
.LBB35_19:
	addi r5, r5, 12
	addi r6, r0, 9
	add r8, r7, r0
.LBB35_20:
	ldbu lr, r5+0
	sgtu r15, lr, r6
	sub r15, r0, r15
	and r15, lr, r15
	xor lr, lr, r15
	stb r5+0, lr
	addi r8, r8, -1
	addi r5, r5, 1
	bne r8, r0, .LBB35_20
.LBB35_21:
	addi r5, sp, 952
	addi r5, r5, 11
	addi r6, r0, 1
.LBB35_22:
	add r8, r7, r0
	add r7, r5, r7
	ldbu r7, r7+0
	bne r7, r0, .LBB35_25
.LBB35_23:
	addi r7, r8, -1
	stw sp+956, r7
	bgtu r8, r6, .LBB35_22
.LBB35_24:
	stw sp+952, r0
	add r4, r0, r0
.LBB35_25:
	addi r5, r0, 12
	bgtu r3, r5, .LBB35_107
.LBB35_26:
	slli r5, r3, 2
	lui r6, %hi(.LJTI35_0)
	addi r6, r6, %lo(.LJTI35_0)
	add r5, r6, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB35_27:
	add r18, r3, r0
	addi r1, sp, 2047
	addi r14, r1, 297
	addi r15, sp, 1044
	addi r16, r0, 92
	add r3, r14, r0
	add r4, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_rescale
	addi r3, sp, 1968
	add r4, r14, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+305, r0
	add r3, r14, r0
	add r4, r13, r0
	jal r31, dec_rescale
	addi r13, sp, 1136
	add r3, r13, r0
	add r4, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+305
	ldw r3, sp+1144
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r15, r3, r1
	add r3, r14, r0
	add r4, r15, r0
	jal r31, dec_rescale
	add r3, r13, r0
	add r4, r15, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+297
	ldw r3, sp+1136
	bne r1, r3, .LBB35_99
.LBB35_28:
	addi r4, sp, 2047
	addi r3, r4, 297
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB35_83
.LBB35_29:
	addi r4, r0, 1
	blt r3, r4, .LBB35_33
.LBB35_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB35_31:
	addi r6, sp, 2047
	addi r5, r6, 297
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB35_96
.LBB35_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB35_31
.LBB35_33:
	add r3, r0, r0
	jal r0, .LBB35_98
.LBB35_34:
	add r13, r10, r0
	addi r14, sp, 1872
	addi r4, sp, 952
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r3, sp, 1776
	addi r4, sp, 1044
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB35_38
.LBB35_35:
	addi r3, r0, 6
	addi r4, r0, 320
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB35_38
.LBB35_36:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB35_37:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB35_37
.LBB35_38:
	ldw r1, sp+1784
	ldw r3, sp+1880
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
	addi r14, sp, 1776
	add r3, r14, r0
	add r4, r13, r0
	jal r31, dec_rescale
	addi r15, sp, 1872
	add r3, r15, r0
	add r4, r13, r0
	jal r31, dec_rescale
	addi r1, sp, 2047
	addi r13, r1, 105
	addi r16, r0, 92
	add r3, r13, r0
	add r4, r14, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r14, r1, 13
	add r3, r14, r0
	add r4, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+113, r0
	stw r1+21, r0
	addi r3, sp, 1136
	addi r4, r1, 201
	add r5, r13, r0
	add r6, r14, r0
	jal r31, mag_divmod
	ldw r1, sp+1784
	addi r3, sp, 2047
	stw r3+209, r1
	ldw r1, sp+1776
	addi r3, r0, 0
	sne r1, r1, r3
	addi r5, sp, 2047
	ldw r4, r5+205
	sgt r3, r4, r3
	and r1, r1, r3
	addi r3, sp, 2047
	stw r3+201, r1
	addi r3, r0, 1
	blt r4, r3, .LBB35_41
.LBB35_39:
	ldw r3, sp+1872
	beq r3, r1, .LBB35_41
.LBB35_40:
	addi r13, sp, 400
	addi r4, sp, 1872
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r15, sp, 492
	addi r1, sp, 2047
	addi r16, r1, 201
	add r3, r15, r0
	add r4, r16, r0
	add r5, r14, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r15
	stw sp+92, r13
	addi r1, sp, 2047
	addi r13, r1, 113
	add r3, r13, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 192
	add r3, r16, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB35_41:
	addi r3, sp, 1968
	addi r1, sp, 2047
	addi r4, r1, 201
	jal r0, .LBB35_108
.LBB35_42:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	add r15, r9, r0
	jal r31, memcpy
	ldw r1, sp+1976
	ble r1, r15, .LBB35_109
.LBB35_43:
	addi r1, r15, 1
	addi r3, r0, 1
	stw sp+1140, r3
	addi r3, r0, 5
	stb sp+1148, r3
	stw sp+1144, r1
	stw sp+1136, r17
	addi r13, sp, 768
	addi r4, sp, 1136
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r16, sp, 860
	addi r4, sp, 1044
	add r3, r16, r0
	add r5, r14, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r16
	stw sp+92, r13
	addi r1, sp, 2047
	addi r13, r1, 113
	add r3, r13, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 192
	add r3, r13, r0
	add r4, r15, r0
	jal r31, dec_rescale
	jal r0, .LBB35_109
.LBB35_44:
	ldw r7, sp+956
	add r6, r7, r14
	xori r3, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r3, r3, r5
	xori r5, r3, 80
	addi r3, r0, 1
	blt r6, r3, .LBB35_47
.LBB35_45:
	addi r8, sp, 1136
	add r9, r5, r0
.LBB35_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB35_46
.LBB35_47:
	blt r14, r3, .LBB35_54
.LBB35_48:
	addi r8, sp, 952
	blt r7, r3, .LBB35_54
.LBB35_49:
	addi r8, r8, 12
	addi r9, sp, 1136
	add r10, r0, r0
	jal r0, .LBB35_51
.LBB35_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r14, .LBB35_54
.LBB35_51:
	add lr, r1, r10
	add r15, r9, r0
	add r16, r0, r0
.LBB35_52:
	add r18, r10, r16
	bge r18, r5, .LBB35_50
.LBB35_53:
	ldbu r18, lr+0
	add r19, r8, r16
	ldbu r19, r19+0
	mul r18, r19, r18
	ldw r19, r15+0
	add r18, r18, r19
	stw r15+0, r18
	addi r16, r16, 1
	addi r15, r15, 4
	bne r7, r16, .LBB35_52
	jal r0, .LBB35_50
.LBB35_54:
	blt r6, r3, .LBB35_90
.LBB35_55:
	addi r1, sp, 1136
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB35_57
.LBB35_56:
	srli r14, lr, 31
	srli lr, lr, 2
	add lr, lr, r14
	mul lr, lr, r7
	sub r10, r10, lr
	addi lr, sp, 1968
	add r8, lr, r8
	stb r8+12, r10
	addi r1, r1, 4
	add r8, r9, r0
	beq r5, r9, .LBB35_84
.LBB35_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB35_56
.LBB35_58:
	srli r14, lr, 31
	srai r15, lr, 2
	add r14, r15, r14
	ldw r15, r1+0
	add r14, r15, r14
	stw r1+0, r14
	jal r0, .LBB35_56
.LBB35_59:
	add r13, r10, r0
	srli r1, r11, 8
	andi r16, r1, 255
	addi r1, sp, 2047
	addi r14, r1, 201
	addi r4, sp, 952
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r3, r1, 105
	addi r4, sp, 1044
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB35_63
.LBB35_60:
	addi r3, r0, 6
	addi r4, r0, 320
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB35_63
.LBB35_61:
	lui r15, %hi(on_st)
	addi r17, r0, 40
.LBB35_62:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB35_62
.LBB35_63:
	addi r3, sp, 2047
	ldw r1, r3+209
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+113
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+113, r0
	stw r1+209, r0
	blt r4, r0, .LBB35_92
.LBB35_64:
	addi r3, r1, 105
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+113, r0
	jal r0, .LBB35_93
.LBB35_65:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r17, r1
	sgt r1, r14, r1
	and r1, r3, r1
	stw sp+1968, r1
	jal r0, .LBB35_109
.LBB35_66:
	addi r13, sp, 32
	addi r4, sp, 952
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r15, sp, 124
	addi r4, sp, 1044
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r15
	stw sp+92, r13
	addi r1, sp, 2047
	addi r3, r1, 113
	jal r0, .LBB35_102
.LBB35_67:
	addi r13, sp, 216
	addi r4, sp, 952
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r15, sp, 308
	addi r4, sp, 1044
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r15
	stw sp+92, r13
	addi r1, sp, 2047
	addi r3, r1, 113
	addi r4, r0, 1
	jal r0, .LBB35_103
.LBB35_68:
	addi r13, sp, 1136
	addi r4, sp, 952
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r15, r1, 201
	addi r4, sp, 1044
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+209
	ldw r3, sp+1144
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r14, r3, r1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, dec_rescale
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+201
	ldw r3, sp+1136
	bne r1, r3, .LBB35_87
.LBB35_69:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB35_94
.LBB35_70:
	addi r4, r0, 1
	blt r3, r4, .LBB35_74
.LBB35_71:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB35_72:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB35_104
.LBB35_73:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB35_72
.LBB35_74:
	add r3, r0, r0
	jal r0, .LBB35_106
.LBB35_75:
	addi r13, sp, 1136
	addi r4, sp, 952
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r15, r1, 201
	addi r4, sp, 1044
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+209
	ldw r3, sp+1144
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r14, r3, r1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, dec_rescale
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+201
	ldw r3, sp+1136
	bne r1, r3, .LBB35_89
.LBB35_76:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB35_95
.LBB35_77:
	addi r4, r0, 1
	blt r3, r4, .LBB35_81
.LBB35_78:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB35_79:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB35_110
.LBB35_80:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB35_79
.LBB35_81:
	add r3, r0, r0
	jal r0, .LBB35_112
.LBB35_82:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1968, r0
	jal r0, .LBB35_109
.LBB35_83:
	slt r3, r3, r4
	jal r0, .LBB35_97
.LBB35_84:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	addi r1, sp, 1968
	addi r1, r1, 11
.LBB35_85:
	add r4, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB35_109
.LBB35_86:
	addi r5, r4, -1
	stw sp+1972, r5
	bgtu r4, r3, .LBB35_85
	jal r0, .LBB35_91
.LBB35_87:
	beq r1, r0, .LBB35_107
.LBB35_88:
	addi r3, sp, 1968
	addi r4, sp, 952
	jal r0, .LBB35_108
.LBB35_89:
	bne r1, r0, .LBB35_107
	jal r0, .LBB35_88
.LBB35_90:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	bne r6, r0, .LBB35_109
.LBB35_91:
	stw sp+1968, r0
	jal r0, .LBB35_109
.LBB35_92:
	sub r4, r0, r4
	addi r3, r1, 201
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+209, r0
.LBB35_93:
	addi r3, sp, 1968
	addi r4, sp, 1136
	addi r5, r1, 105
	addi r6, r1, 201
	jal r31, mag_divmod
	addi r3, sp, 2047
	ldw r1, r3+105
	addi r4, sp, 2047
	ldw r3, r4+201
	sne r1, r1, r3
	ldw r3, sp+1972
	addi r4, r0, 0
	sgt r3, r3, r4
	and r1, r1, r3
	stw sp+1968, r1
	stw sp+1976, r16
	jal r0, .LBB35_109
.LBB35_94:
	slt r3, r3, r4
	jal r0, .LBB35_105
.LBB35_95:
	slt r3, r3, r4
	jal r0, .LBB35_111
.LBB35_96:
	sltu r3, r5, r6
.LBB35_97:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB35_98:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB35_109
.LBB35_99:
	addi r1, r0, 9
	sne r1, r18, r1
	addi r3, r0, 0
	sne r3, r17, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB35_101
.LBB35_100:
	addi r4, r0, 10
	seq r4, r18, r4
	and r3, r4, r3
	beq r3, r0, .LBB35_109
.LBB35_101:
	sub r3, r0, r17
	ori  r4, r3, 1
	stw sp+1136, r17
	srai r3, r3, 31
	xor r4, r4, r3
	sub r3, r4, r3
	stw sp+1140, r1
	stb sp+1148, r3
	stw sp+1144, r0
	addi r13, sp, 584
	addi r4, sp, 1136
	addi r14, r0, 92
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	addi r15, sp, 676
	addi r16, sp, 1968
	add r3, r15, r0
	add r4, r16, r0
	add r5, r14, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r15
	stw sp+92, r13
	add r3, r16, r0
.LBB35_102:
	add r4, r0, r0
.LBB35_103:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB35_109
.LBB35_104:
	sltu r3, r5, r6
.LBB35_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB35_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB35_88
.LBB35_107:
	addi r3, sp, 1968
	addi r4, sp, 1044
.LBB35_108:
	addi r5, r0, 92
	jal r31, memcpy
.LBB35_109:
	addi r5, sp, 1968
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	addi r1, sp, 2047
	ldw r20, r1+393
	ldw r19, r1+397
	ldw r18, r1+401
	ldw r17, r1+405
	ldw r16, r1+409
	ldw r15, r1+413
	ldw r14, r1+417
	ldw r13, r1+421
	ldw r12, r1+425
	ldw r11, r1+429
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 433
	jalr r0, r31, 0
.LBB35_110:
	sltu r3, r5, r6
.LBB35_111:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB35_112:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB35_88
	jal r0, .LBB35_107
.Lfunc_end35:
	.size	pli_dec, .Lfunc_end35-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI35_0,@object
.LJTI35_0:
	.word	.LBB35_66
	.word	.LBB35_67
	.word	.LBB35_44
	.word	.LBB35_59
	.word	.LBB35_34
	.word	.LBB35_68
	.word	.LBB35_75
	.word	.LBB35_65
	.word	.LBB35_82
	.word	.LBB35_27
	.word	.LBB35_27
	.word	.LBB35_27
	.word	.LBB35_42
	.size	.LJTI35_0, 52
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function dec_addsub
	.type	dec_addsub,@function
dec_addsub:                             # @dec_addsub
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r11, r3, r0
	ldw r12, sp+140
	ldw r13, sp+48
	beq r4, r0, .LBB36_2
.LBB36_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB36_2:
	ldw r1, r13+8
	ldw r3, r12+8
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r14, r3, r1
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
	add r3, r12, r0
	add r4, r14, r0
	jal r31, dec_rescale
	ldw r1, r13+8
	stw r11+8, r1
	ldw r3, r13+0
	ldw r5, r12+0
	ldw r4, r13+4
	ldw r1, r12+4
	bne r3, r5, .LBB36_13
.LBB36_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB36_25
.LBB36_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB36_5:
	add r13, r14, r0
	bge r14, r4, .LBB36_8
.LBB36_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB36_9
.LBB36_7:
	add r15, r0, r0
	jal r0, .LBB36_10
.LBB36_8:
	add r14, r0, r0
	bge r13, r1, .LBB36_7
.LBB36_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB36_10:
	add r12, r14, r12
	add r15, r12, r15
	mulhu r12, r15, r9
	srli r12, r12, 3
	mul r14, r12, r10
	sub r14, r15, r14
	add r16, r8, r13
	stb r16+0, r14
	addi r14, r13, 1
	sge r16, r14, r5
	sltu r15, r15, r10
	and r15, r16, r15
	bne r15, r0, .LBB36_12
.LBB36_11:
	bleu r13, lr, .LBB36_5
.LBB36_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB36_44
.LBB36_13:
	bne r4, r1, .LBB36_18
.LBB36_14:
	addi r6, r0, 1
	blt r4, r6, .LBB36_31
.LBB36_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB36_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB36_30
.LBB36_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB36_16
	jal r0, .LBB36_31
.LBB36_18:
	bge r4, r1, .LBB36_31
.LBB36_19:
	addi r3, r0, 1
	blt r1, r3, .LBB36_42
.LBB36_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB36_23
.LBB36_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB36_22:
	add r13, r6, r10
	ldbu r13, r13+0
	add lr, lr, r12
	sub r12, r13, lr
	slt r13, r12, r9
	srli lr, r12, 31
	addi r14, r12, 10
	xor r14, r14, r12
	sub r13, r0, r13
	and r13, r14, r13
	xor r12, r12, r13
	add r13, r8, r10
	stb r13+0, r12
	addi r10, r10, 1
	beq r1, r10, .LBB36_26
.LBB36_23:
	blt r10, r4, .LBB36_21
.LBB36_24:
	add r12, r0, r0
	jal r0, .LBB36_22
.LBB36_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB36_44
.LBB36_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB36_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB36_43
.LBB36_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB36_27
.LBB36_29:
	add r3, r5, r0
	jal r0, .LBB36_44
.LBB36_30:
	bltu r8, r9, .LBB36_19
.LBB36_31:
	addi r5, r0, 1
	blt r4, r5, .LBB36_41
.LBB36_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB36_35
.LBB36_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB36_34:
	add r13, r6, r10
	ldbu r13, r13+0
	add lr, lr, r12
	sub r12, r13, lr
	slt r13, r12, r9
	srli lr, r12, 31
	addi r14, r12, 10
	xor r14, r14, r12
	sub r13, r0, r13
	and r13, r14, r13
	xor r12, r12, r13
	add r13, r8, r10
	stb r13+0, r12
	addi r10, r10, 1
	beq r4, r10, .LBB36_37
.LBB36_35:
	blt r10, r1, .LBB36_33
.LBB36_36:
	add r12, r0, r0
	jal r0, .LBB36_34
.LBB36_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB36_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB36_44
.LBB36_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB36_38
.LBB36_40:
	add r1, r4, r0
	jal r0, .LBB36_44
.LBB36_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB36_44
.LBB36_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB36_44
.LBB36_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB36_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB36_48
.LBB36_45:
	addi r4, r11, 11
.LBB36_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB36_50
.LBB36_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB36_46
	jal r0, .LBB36_49
.LBB36_48:
	bne r1, r0, .LBB36_50
.LBB36_49:
	stw r11+0, r0
.LBB36_50:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end36:
	.size	dec_addsub, .Lfunc_end36-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB37_5
.LBB37_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB37_4
.LBB37_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB37_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB37_3
.LBB37_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB37_14
.LBB37_5:
	bge r1, r4, .LBB37_15
.LBB37_6:
	sub r1, r4, r1
	ldw r5, r3+4
	add r7, r5, r1
	addi r8, r0, 80
	sgt r6, r7, r8
	sub r9, r8, r5
	xor r9, r9, r1
	sub r6, r0, r6
	and r6, r9, r6
	xor r1, r1, r6
	addi r6, r0, 1
	blt r5, r6, .LBB37_9
.LBB37_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB37_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB37_8
.LBB37_9:
	blt r1, r6, .LBB37_12
.LBB37_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB37_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB37_11
.LBB37_12:
	ldw r5, r3+4
	ble r5, r0, .LBB37_20
.LBB37_13:
	add r5, r5, r1
.LBB37_14:
	stw r3+4, r5
	jal r0, .LBB37_16
.LBB37_15:
	ldw r5, r3+4
.LBB37_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB37_21
.LBB37_17:
	addi r4, r3, 11
.LBB37_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB37_23
.LBB37_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB37_18
	jal r0, .LBB37_22
.LBB37_20:
	stw r3+8, r4
.LBB37_21:
	bne r5, r0, .LBB37_23
.LBB37_22:
	stw r3+0, r0
.LBB37_23:
	jalr r0, r31, 0
.Lfunc_end37:
	.size	dec_rescale, .Lfunc_end37-dec_rescale
                                        # -- End function
	.p2align	2                               # -- Begin function dec_pack
	.type	dec_pack,@function
dec_pack:                               # @dec_pack
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	add r11, r5, r0
	add r13, r4, r0
	add r12, r3, r0
	andi r14, r4, 255
	srli r1, r4, 8
	andi r4, r1, 255
	add r3, r5, r0
	jal r31, dec_rescale
	andi r4, r13, 254
	ldw r1, r11+4
	xor r3, r1, r14
	slt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xor r3, r14, r1
	addi r1, r11, 12
	addi r4, r4, 2
	add r5, r0, r0
	jal r0, .LBB38_3
.LBB38_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB38_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB38_5
.LBB38_3:
	blt r5, r3, .LBB38_1
.LBB38_4:
	add r6, r0, r0
	jal r0, .LBB38_2
.LBB38_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB38_7
.LBB38_6:
	addi r8, sp, 16
	add r8, r8, r7
	ldbu r9, r8+0
	ldbu r8, r8+1
	slli r8, r8, 4
	or  r8, r8, r9
	add r9, r12, r6
	stb r9+0, r8
	addi r7, r7, 2
	addi r8, r6, -1
	ble r6, r0, .LBB38_15
.LBB38_7:
	add r6, r8, r0
	bne r8, r3, .LBB38_6
.LBB38_8:
	beq r14, r0, .LBB38_13
.LBB38_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB38_10:
	beq r8, r0, .LBB38_12
.LBB38_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB38_10
.LBB38_12:
	sne r8, r9, r5
	jal r0, .LBB38_14
.LBB38_13:
	add r8, r0, r0
.LBB38_14:
	addi r9, r7, 1
	addi r10, sp, 16
	add r7, r10, r7
	ldbu r7, r7+0
	slli r7, r7, 4
	ldw r10, r11+0
	sne r10, r10, r5
	and r8, r8, r10
	or  r7, r8, r7
	ori  r7, r7, 12
	stb r4+0, r7
	add r7, r9, r0
	addi r8, r6, -1
	bgt r6, r0, .LBB38_7
.LBB38_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end38:
	.size	dec_pack, .Lfunc_end38-dec_pack
                                        # -- End function
	.globl	pli_dec_cmp                     # -- Begin function pli_dec_cmp
	.p2align	2
	.type	pli_dec_cmp,@function
pli_dec_cmp:                            # @pli_dec_cmp
# %bb.0:
	addi sp, sp, -224
	stw sp+0, lr
	stw sp+220, r11
	stw sp+216, r12
	stw sp+212, r13
	stw sp+208, r14
	andi r7, r4, 255
	srli r9, r7, 1
	srli r1, r4, 8
	andi r1, r1, 255
	stw sp+24, r1
	add r1, r3, r9
	ldbu r10, r1+0
	andi r8, r10, 15
	addi r1, r0, 13
	seq lr, r8, r1
	addi r4, r0, 11
	seq r8, r8, r4
	or  r8, lr, r8
	stw sp+16, r8
	addi r8, sp, 16
	srli r10, r10, 4
	stb sp+28, r10
	beq r9, r0, .LBB39_4
.LBB39_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB39_2:
	add r11, r9, r0
	addi r9, r9, -1
	add r12, r3, r11
	ldbu r12, r12+0
	andi r13, r12, 15
	addi r14, sp, 16
	add r14, r14, r10
	stb r14+13, r13
	srli r12, r12, 4
	stb r14+14, r12
	addi r10, r10, 2
	bgtu r11, lr, .LBB39_2
.LBB39_3:
	addi r3, r10, 1
	jal r0, .LBB39_5
.LBB39_4:
	addi r3, r0, 1
.LBB39_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB39_11
.LBB39_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB39_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB39_7
.LBB39_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB39_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB39_12
.LBB39_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB39_9
.LBB39_11:
	stw sp+16, r0
.LBB39_12:
	andi r3, r6, 255
	srli r7, r3, 1
	srli r6, r6, 8
	andi r6, r6, 255
	stw sp+120, r6
	add r6, r5, r7
	ldbu r6, r6+0
	andi r8, r6, 15
	seq r1, r8, r1
	seq r4, r8, r4
	or  r1, r1, r4
	stw sp+112, r1
	addi r1, sp, 112
	srli r4, r6, 4
	stb sp+124, r4
	beq r7, r0, .LBB39_16
.LBB39_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB39_14:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r4, r8
	ldbu r9, r9+0
	andi r10, r9, 15
	addi lr, sp, 112
	add lr, lr, r5
	stb lr+13, r10
	srli r9, r9, 4
	stb lr+14, r9
	addi r5, r5, 2
	bgtu r8, r6, .LBB39_14
.LBB39_15:
	addi r4, r5, 1
	jal r0, .LBB39_17
.LBB39_16:
	addi r4, r0, 1
.LBB39_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB39_23
.LBB39_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB39_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB39_19
.LBB39_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB39_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB39_24
.LBB39_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB39_21
.LBB39_23:
	stw sp+112, r0
.LBB39_24:
	ldw r1, sp+24
	ldw r3, sp+120
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r11, r3, r1
	addi r3, sp, 16
	add r4, r11, r0
	jal r31, dec_rescale
	addi r3, sp, 112
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r1, sp+16
	ldw r3, sp+112
	bne r1, r3, .LBB39_31
.LBB39_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB39_32
.LBB39_26:
	addi r4, r0, 1
	blt r3, r4, .LBB39_30
.LBB39_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB39_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB39_33
.LBB39_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB39_28
.LBB39_30:
	add r3, r0, r0
	jal r0, .LBB39_35
.LBB39_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB39_36
.LBB39_32:
	slt r3, r3, r4
	jal r0, .LBB39_34
.LBB39_33:
	sltu r3, r5, r6
.LBB39_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB39_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB39_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end39:
	.size	pli_dec_cmp, .Lfunc_end39-pli_dec_cmp
                                        # -- End function
	.globl	pli_dec2int                     # -- Begin function pli_dec2int
	.p2align	2
	.type	pli_dec2int,@function
pli_dec2int:                            # @pli_dec2int
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	andi r1, r4, 255
	srli r5, r1, 1
	srli r4, r4, 8
	andi r4, r4, 255
	stw sp+28, r4
	add r4, r3, r5
	ldbu r6, r4+0
	andi r4, r6, 15
	addi r7, r0, 13
	seq r7, r4, r7
	addi r8, r0, 11
	seq r4, r4, r8
	or  r4, r7, r4
	stw sp+20, r4
	addi r4, sp, 20
	srli r6, r6, 4
	stb sp+32, r6
	beq r5, r0, .LBB40_4
.LBB40_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB40_2:
	add r8, r5, r0
	addi r5, r5, -1
	add r9, r3, r8
	ldbu r9, r9+0
	andi r10, r9, 15
	addi lr, sp, 20
	add lr, lr, r6
	stb lr+13, r10
	srli r9, r9, 4
	stb lr+14, r9
	addi r6, r6, 2
	bgtu r8, r7, .LBB40_2
.LBB40_3:
	addi r3, r6, 1
	jal r0, .LBB40_5
.LBB40_4:
	addi r3, r0, 1
.LBB40_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB40_11
.LBB40_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB40_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB40_7
.LBB40_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB40_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB40_12
.LBB40_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB40_9
.LBB40_11:
	stw sp+20, r0
.LBB40_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB40_15
.LBB40_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB40_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB40_14
	jal r0, .LBB40_16
.LBB40_15:
	add r4, r0, r0
.LBB40_16:
	ldw r1, sp+20
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end40:
	.size	pli_dec2int, .Lfunc_end40-pli_dec2int
                                        # -- End function
	.globl	pli_int2dec                     # -- Begin function pli_int2dec
	.p2align	2
	.type	pli_int2dec,@function
pli_int2dec:                            # @pli_int2dec
# %bb.0:
	addi sp, sp, -144
	stw sp+0, lr
	stw sp+140, r11
	stw sp+136, r12
	stw sp+132, r13
	stw sp+128, r14
	stw sp+124, r15
	stw sp+120, r16
	srli r1, r5, 31
	stw sp+28, r1
	stw sp+32, r0
	beq r5, r0, .LBB41_3
.LBB41_1:
	srai r1, r5, 31
	xor r5, r5, r1
	sub r6, r5, r1
	addi r1, sp, 28
	addi r1, r1, 12
	lui r8, 838861
	addi r5, r8, -819
	addi r7, r0, -4
	addi r8, r8, -820
	addi r9, r0, 9
	addi r10, r0, 0
	add lr, r0, r0
.LBB41_2:
	srli r11, r6, 1
	slli r12, lr, 31
	or  r11, r11, r12
	srli r12, lr, 1
	add r13, r11, r12
	sltu r14, r13, r11
	add r13, r13, r14
	mulhu r14, r13, r5
	and r15, r14, r7
	srli r14, r14, 2
	add r14, r15, r14
	sub r13, r13, r14
	sub r14, r11, r13
	mul r15, r14, r8
	mulhu r16, r14, r5
	add r15, r16, r15
	sltu r11, r11, r13
	sub r11, r12, r11
	mul r11, r11, r5
	add r11, r15, r11
	mul r12, r14, r5
	slli r13, r14, 1
	sub r13, r6, r13
	ldw r14, sp+32
	addi r15, r14, 1
	stw sp+32, r15
	add r14, r1, r14
	stb r14+0, r13
	sgtu r6, r6, r9
	sne r13, lr, r10
	xor r6, r6, r13
	seq lr, lr, r10
	and r6, r6, lr
	xor r13, r13, r6
	add r6, r12, r0
	add lr, r11, r0
	bne r13, r0, .LBB41_2
.LBB41_3:
	stw sp+36, r0
	addi r5, sp, 28
	jal r31, dec_pack
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.Lfunc_end41:
	.size	pli_int2dec, .Lfunc_end41-pli_int2dec
                                        # -- End function
	.globl	pli_dec2char                    # -- Begin function pli_dec2char
	.p2align	2
	.type	pli_dec2char,@function
pli_dec2char:                           # @pli_dec2char
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	add r12, r3, r0
	srli r1, r5, 8
	andi r11, r1, 255
	andi r13, r5, 255
	srli r3, r13, 1
	stw sp+32, r11
	add r1, r4, r3
	ldbu r5, r1+0
	andi r1, r5, 15
	addi r6, r0, 13
	seq r6, r1, r6
	addi r7, r0, 11
	seq r1, r1, r7
	or  r1, r6, r1
	stw sp+24, r1
	addi r1, sp, 24
	srli r5, r5, 4
	stb sp+36, r5
	beq r3, r0, .LBB42_4
.LBB42_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB42_2:
	add r7, r3, r0
	addi r3, r3, -1
	add r8, r4, r7
	ldbu r8, r8+0
	andi r9, r8, 15
	addi r10, sp, 24
	add r10, r10, r5
	stb r10+13, r9
	srli r8, r8, 4
	stb r10+14, r8
	addi r5, r5, 2
	bgtu r7, r6, .LBB42_2
.LBB42_3:
	addi r3, r5, 1
	jal r0, .LBB42_5
.LBB42_4:
	addi r3, r0, 1
.LBB42_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB42_11
.LBB42_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB42_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB42_7
.LBB42_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB42_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB42_12
.LBB42_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB42_9
.LBB42_11:
	stw sp+24, r0
.LBB42_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB42_15
.LBB42_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB42_14:
	add r8, r5, r0
	addi r5, r5, -1
	mul r9, r3, r7
	mulhu r3, r3, r7
	mul r1, r1, r7
	add r10, r6, r8
	ldbu r10, r10+0
	add r1, r3, r1
	add r3, r9, r10
	sltu r9, r3, r9
	add r1, r1, r9
	bgtu r8, r4, .LBB42_14
	jal r0, .LBB42_16
.LBB42_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB42_16:
	ldw r4, sp+24
	addi r5, r0, 0
	seq r4, r4, r5
	sne r5, r3, r5
	add r5, r1, r5
	sub r5, r0, r5
	sub r6, r0, r3
	xor r3, r3, r6
	sub r7, r0, r4
	and r3, r3, r7
	xor r4, r6, r3
	xor r1, r1, r5
	and r1, r1, r7
	xor r5, r5, r1
	add r3, r12, r0
	add r6, r13, r0
	add r7, r11, r0
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, fix_chars
.Lfunc_end42:
	.size	pli_dec2char, .Lfunc_end42-pli_dec2char
                                        # -- End function
	.globl	pli_put_dec                     # -- Begin function pli_put_dec
	.p2align	2
	.type	pli_put_dec,@function
pli_put_dec:                            # @pli_put_dec
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	add r11, r3, r0
	addi r12, sp, 24
	add r3, r12, r0
	jal r31, pli_dec2char
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end43:
	.size	pli_put_dec, .Lfunc_end43-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI44_0,@object
.LCPI44_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI44_0, 8
	.type	.LCPI44_1,@object
.LCPI44_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI44_1, 8
	.text
	.globl	pli_dec2dbl
	.p2align	2
	.type	pli_dec2dbl,@function
pli_dec2dbl:                            # @pli_dec2dbl
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	andi r7, r4, 255
	srli r5, r7, 1
	srli r1, r4, 8
	andi r1, r1, 255
	stw sp+32, r1
	add r4, r3, r5
	ldbu r8, r4+0
	andi r4, r8, 15
	addi r6, r0, 13
	seq r6, r4, r6
	addi r9, r0, 11
	seq r4, r4, r9
	or  r6, r6, r4
	stw sp+24, r6
	addi r4, sp, 24
	srli r8, r8, 4
	stb sp+36, r8
	beq r5, r0, .LBB44_4
.LBB44_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB44_2:
	add r10, r5, r0
	addi r5, r5, -1
	add lr, r3, r10
	ldbu lr, lr+0
	andi r11, lr, 15
	add r12, r4, r8
	stb r12+13, r11
	srli lr, lr, 4
	stb r12+14, lr
	addi r8, r8, 2
	bgtu r10, r9, .LBB44_2
.LBB44_3:
	addi r3, r8, 1
	jal r0, .LBB44_5
.LBB44_4:
	addi r3, r0, 1
.LBB44_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB44_11
.LBB44_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB44_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB44_7
.LBB44_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB44_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB44_12
.LBB44_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB44_9
.LBB44_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB44_13
.LBB44_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB44_13:
	lui r8, %hi(.LCPI44_0)
	addi r8, r8, %lo(.LCPI44_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB44_16
.LBB44_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI44_1)
	addi r9, r9, %lo(.LCPI44_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB44_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB44_15
.LBB44_16:
	beq r1, r0, .LBB44_19
.LBB44_17:
	lui r8, %hi(.LCPI44_1)
	addi r8, r8, %lo(.LCPI44_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB44_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB44_18
.LBB44_19:
	fneg.d r4, r6
	xor r1, r7, r5
	sub r3, r0, r3
	and r1, r1, r3
	xor r2, r5, r1
	xor r1, r6, r4
	and r1, r1, r3
	xor r1, r4, r1
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end44:
	.size	pli_dec2dbl, .Lfunc_end44-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI45_0,@object
.LCPI45_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI45_0, 8
	.text
	.globl	pli_dbl2dec
	.p2align	2
	.type	pli_dbl2dec,@function
pli_dbl2dec:                            # @pli_dbl2dec
# %bb.0:
	addi sp, sp, -208
	stw sp+0, lr
	stw sp+204, r11
	stw sp+200, r12
	stw sp+196, r13
	stw sp+192, r14
	stw sp+188, r15
	stw sp+184, r16
	stw sp+180, r17
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	srli r1, r4, 8
	andi r16, r1, 255
	addi r6, r16, 1
	lui r1, %hi(.LCPI45_0)
	addi r1, r1, %lo(.LCPI45_0)
	ldw r5, r1+4
	ldw r4, r1+0
	flt.d r17, r14, r4
	fneg.d r4, r14
	xor r1, r5, r15
	sub r3, r0, r17
	and r1, r1, r3
	xor r8, r15, r1
	xor r1, r4, r14
	and r1, r1, r3
	xor r7, r14, r1
	lui r5, %hi(.L.str.9)
	addi r5, r5, %lo(.L.str.9)
	addi r13, sp, 116
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	add r3, r13, r0
	jal r31, strlen
	stw sp+28, r0
	stw sp+24, r17
	stw sp+32, r16
	addi r4, r0, 2
	addi r3, sp, 24
	blt r1, r4, .LBB45_11
.LBB45_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB45_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB45_4
.LBB45_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB45_4:
	blt r4, r1, .LBB45_6
.LBB45_5:
	addi r4, r4, -1
	blt r3, r7, .LBB45_2
.LBB45_6:
	blt r3, r1, .LBB45_10
.LBB45_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB45_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB45_12
.LBB45_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB45_8
	jal r0, .LBB45_11
.LBB45_10:
	bne r3, r0, .LBB45_12
.LBB45_11:
	stw sp+24, r0
.LBB45_12:
	addi r5, sp, 24
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r17, sp+180
	ldw r16, sp+184
	ldw r15, sp+188
	ldw r14, sp+192
	ldw r13, sp+196
	ldw r12, sp+200
	ldw r11, sp+204
	ldw lr, sp+0
	addi sp, sp, 208
	jalr r0, r31, 0
.Lfunc_end45:
	.size	pli_dbl2dec, .Lfunc_end45-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI46_0,@object
.LCPI46_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI46_0, 8
	.text
	.globl	pli_flt2char
	.p2align	2
	.type	pli_flt2char,@function
pli_flt2char:                           # @pli_flt2char
# %bb.0:
	addi sp, sp, -160
	stw sp+0, lr
	stw sp+156, r11
	stw sp+152, r12
	stw sp+148, r13
	stw sp+144, r14
	stw sp+140, r15
	stw sp+136, r16
	stw sp+132, r17
	stw sp+128, r18
	stw sp+124, r19
	add r15, r6, r0
	add r14, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	addi r18, r0, 1
	sgt r1, r4, r18
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xori r3, r1, 1
	xori r1, r1, 16
	addi r4, r0, 17
	slt r3, r3, r4
	sub r3, r0, r3
	and r19, r1, r3
	lui r1, %hi(.LCPI46_0)
	addi r1, r1, %lo(.LCPI46_0)
	ldw r17, r1+4
	ldw r16, r1+0
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.10)
	addi r5, r5, %lo(.L.str.10)
	addi r13, sp, 60
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r13, r0
	jal r31, strchr
	add r13, r1, r0
	beq r1, r0, .LBB46_2
.LBB46_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB46_3
.LBB46_2:
	add r1, r0, r0
.LBB46_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB46_9
.LBB46_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB46_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB46_7
.LBB46_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB46_7:
	bgeu r4, r13, .LBB46_9
.LBB46_8:
	addi r4, r4, 1
	blt r7, r6, .LBB46_5
.LBB46_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB46_18
.LBB46_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB46_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB46_17
.LBB46_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB46_11
.LBB46_13:
	addi r4, r0, 2
	blt r12, r4, .LBB46_16
.LBB46_14:
	add r4, r3, r0
.LBB46_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB46_15
.LBB46_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB46_18
.LBB46_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB46_18:
	flt.d r5, r14, r16
	feq.d r4, r14, r16
	sub r4, r0, r4
	and r4, r1, r4
	xor r4, r1, r4
	sub r1, r0, r5
	andi r1, r1, 13
	addi r1, r1, 32
	stb r11+0, r1
	ldbu r1, sp+28
	stb r11+1, r1
	addi r1, r0, 2
	blt r12, r1, .LBB46_21
.LBB46_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB46_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB46_20
.LBB46_21:
	add r3, r11, r1
	addi r5, r0, 69
	stb r3+0, r5
	addi r5, r0, 0
	slt r5, r4, r5
	sub r5, r0, r5
	andi r5, r5, 6
	xori r6, r5, 43
	addi r5, r1, 2
	stb r3+1, r6
	srai r3, r4, 31
	xor r4, r4, r3
	sub r3, r4, r3
	addi r4, r0, 100
	bltu r3, r4, .LBB46_23
.LBB46_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB46_24
.LBB46_23:
	add r1, r5, r0
.LBB46_24:
	lui r4, 838861
	addi r4, r4, -819
	mulhu r4, r3, r4
	srli r4, r4, 3
	lui r5, 104858
	addi r5, r5, -1638
	mulhu r5, r4, r5
	addi r6, r0, 10
	mul r5, r5, r6
	sub r5, r4, r5
	ori  r5, r5, 48
	add r7, r11, r1
	stb r7+0, r5
	mul r4, r4, r6
	sub r3, r3, r4
	ori  r3, r3, 48
	addi r1, r1, 2
	stb r7+1, r3
	ldw r19, sp+124
	ldw r18, sp+128
	ldw r17, sp+132
	ldw r16, sp+136
	ldw r15, sp+140
	ldw r14, sp+144
	ldw r13, sp+148
	ldw r12, sp+152
	ldw r11, sp+156
	ldw lr, sp+0
	addi sp, sp, 160
	jalr r0, r31, 0
.Lfunc_end46:
	.size	pli_flt2char, .Lfunc_end46-pli_flt2char
                                        # -- End function
	.globl	pli_put_flt                     # -- Begin function pli_put_flt
	.p2align	2
	.type	pli_put_flt,@function
pli_put_flt:                            # @pli_put_flt
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	add r11, r3, r0
	addi r12, sp, 24
	add r3, r12, r0
	jal r31, pli_flt2char
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end47:
	.size	pli_put_flt, .Lfunc_end47-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI48_0,@object
.LCPI48_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI48_0, 8
	.type	.LCPI48_1,@object
.LCPI48_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI48_1, 8
	.type	.LCPI48_2,@object
.LCPI48_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI48_2, 8
	.type	.LCPI48_3,@object
.LCPI48_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI48_3, 8
	.type	.LCPI48_4,@object
.LCPI48_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI48_4, 8
	.type	.LCPI48_5,@object
.LCPI48_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI48_5, 8
	.text
	.globl	pli_math
	.p2align	2
	.type	pli_math,@function
pli_math:                               # @pli_math
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	stw sp+92, r15
	stw sp+88, r16
	stw sp+84, r17
	lui r1, %hi(.LCPI48_0)
	addi r1, r1, %lo(.LCPI48_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 30
	bgtu r3, r1, .LBB48_65
.LBB48_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI48_0)
	addi r3, r3, %lo(.LJTI48_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB48_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_4
.LBB48_3:
	lui r7, %hi(.L.str.11)
	addi r7, r7, %lo(.L.str.11)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_4:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sqrt
.LBB48_5:
	fcvt.w.d r1, r14
	addi r3, r0, 1
	sgt r3, r1, r3
	sub r3, r0, r3
	xori r1, r1, 1
	and r1, r1, r3
	xori r3, r1, 1
	xori r1, r1, 16
	addi r4, r0, 17
	slt r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	xori r1, r1, 17
	addi r6, r1, -1
	lui r5, %hi(.L.str.22)
	addi r5, r5, %lo(.L.str.22)
	addi r11, sp, 20
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	add r16, r1, r0
	add r17, r2, r0
	jal r0, .LBB48_65
.LBB48_6:
	lui r1, %hi(.LCPI48_2)
	addi r1, r1, %lo(.LCPI48_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI48_1)
	addi r1, r1, %lo(.LCPI48_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB48_42
.LBB48_7:
	fabs.d r6, r12
	lui r1, %hi(.LCPI48_3)
	addi r1, r1, %lo(.LCPI48_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB48_9
.LBB48_8:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_9:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI48_4)
	addi r1, r1, %lo(.LCPI48_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB48_65
.LBB48_10:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sinh
.LBB48_11:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_13
.LBB48_12:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_13:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, log10
.LBB48_14:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, cosh
.LBB48_15:
	fabs.d r6, r12
	lui r1, %hi(.LCPI48_3)
	addi r1, r1, %lo(.LCPI48_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB48_17
.LBB48_16:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_17:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, acos
.LBB48_18:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_20
.LBB48_19:
	lui r7, %hi(.L.str.12)
	addi r7, r7, %lo(.L.str.12)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_20:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, log
.LBB48_21:
	lui r1, %hi(.LCPI48_2)
	addi r1, r1, %lo(.LCPI48_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI48_1)
	addi r1, r1, %lo(.LCPI48_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB48_34
.LBB48_22:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_24
.LBB48_23:
	lui r7, %hi(.L.str.13)
	addi r7, r7, %lo(.L.str.13)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_24:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI48_5)
	addi r1, r1, %lo(.LCPI48_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB48_65
.LBB48_25:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB48_28
.LBB48_26:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, exp
.LBB48_27:
	lui r1, %hi(.LCPI48_2)
	addi r1, r1, %lo(.LCPI48_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI48_1)
	addi r1, r1, %lo(.LCPI48_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB48_28:
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, tan
.LBB48_29:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_32
.LBB48_30:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_32
.LBB48_31:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_32:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
	jal r0, .LBB48_44
.LBB48_33:
	add r3, r12, r0
	add r4, r13, r0
.LBB48_34:
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sin
.LBB48_35:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_37
.LBB48_36:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_37:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_54
.LBB48_38:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_54
.LBB48_39:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	jal r0, .LBB48_53
.LBB48_40:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, tanh
.LBB48_41:
	add r3, r12, r0
	add r4, r13, r0
.LBB48_42:
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, cos
.LBB48_43:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
.LBB48_44:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI48_1)
	addi r1, r1, %lo(.LCPI48_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI48_2)
	addi r1, r1, %lo(.LCPI48_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB48_65
.LBB48_45:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, atan
.LBB48_46:
	fabs.d r6, r12
	lui r1, %hi(.LCPI48_3)
	addi r1, r1, %lo(.LCPI48_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB48_48
.LBB48_47:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_48:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, asin
.LBB48_49:
	flt.d r1, r12, r14
	jal r0, .LBB48_64
.LBB48_50:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_54
.LBB48_51:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_54
.LBB48_52:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
.LBB48_53:
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_54:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, pow
.LBB48_55:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_58
.LBB48_56:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_58
.LBB48_57:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB48_58:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, atan2
.LBB48_59:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB48_65
.LBB48_60:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_62
.LBB48_61:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB48_62:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB48_65
.LBB48_63:
	flt.d r1, r14, r12
.LBB48_64:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
.LBB48_65:
	add r1, r16, r0
	add r2, r17, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.LBB48_66:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB48_68
.LBB48_67:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, ceil
.LBB48_68:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, floor
.Lfunc_end48:
	.size	pli_math, .Lfunc_end48-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI48_0,@object
.LJTI48_0:
	.word	.LBB48_2
	.word	.LBB48_26
	.word	.LBB48_18
	.word	.LBB48_22
	.word	.LBB48_11
	.word	.LBB48_33
	.word	.LBB48_41
	.word	.LBB48_25
	.word	.LBB48_46
	.word	.LBB48_15
	.word	.LBB48_45
	.word	.LBB48_10
	.word	.LBB48_14
	.word	.LBB48_40
	.word	.LBB48_7
	.word	.LBB48_21
	.word	.LBB48_6
	.word	.LBB48_27
	.word	.LBB48_43
	.word	.LBB48_55
	.word	.LBB48_29
	.word	.LBB48_35
	.word	.LBB48_50
	.word	.LBB48_59
	.word	.LBB48_67
	.word	.LBB48_68
	.word	.LBB48_66
	.word	.LBB48_5
	.word	.LBB48_60
	.word	.LBB48_63
	.word	.LBB48_49
	.size	.LJTI48_0, 124
                                        # -- End function
	.text
	.globl	pli_char2dec                    # -- Begin function pli_char2dec
	.p2align	2
	.type	pli_char2dec,@function
pli_char2dec:                           # @pli_char2dec
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	add r8, r7, r0
	add r9, r6, r0
	add r1, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r4, r9, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB49_2
.LBB49_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB49_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end49:
	.size	pli_char2dec, .Lfunc_end49-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI50_0,@object
.LCPI50_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI50_0, 8
	.type	.LCPI50_1,@object
.LCPI50_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI50_1, 8
	.text
	.p2align	2
	.type	char_num,@function
char_num:                               # @char_num
# %bb.0:
	addi sp, sp, -176
	stw sp+0, lr
	stw sp+172, r11
	stw sp+168, r12
	stw sp+164, r13
	stw sp+160, r14
	stw sp+156, r15
	stw sp+152, r16
	stw sp+148, r17
	stw sp+144, r18
	stw sp+140, r19
	stw sp+136, r20
	stw sp+132, r21
	stw sp+128, r22
	stw sp+124, r23
	stw sp+120, r24
	stw sp+116, r25
	stw sp+112, r26
	stw sp+108, r27
	add r12, r8, r0
	add r13, r7, r0
	add r11, r6, r0
	add r14, r5, r0
	stw sp+24, r3
	stw sp+20, r4
	addi r1, sp, 28
	addi r15, r1, -1
	addi r16, r5, 11
	addi r17, r0, 1
	addi r18, r0, 32
	addi r19, r0, 45
	addi r20, r0, 9
	jal r0, .LBB50_3
.LBB50_1:
	beq r21, r4, .LBB50_57
.LBB50_2:
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB50_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB50_6
.LBB50_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB50_6
.LBB50_5:
	addi r21, r21, 1
	bne r4, r21, .LBB50_4
	jal r0, .LBB50_56
.LBB50_6:
	beq r21, r4, .LBB50_56
.LBB50_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB50_9
.LBB50_8:
	addi r5, r0, 43
	bne r1, r5, .LBB50_10
.LBB50_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB50_2
	jal r0, .LBB50_11
.LBB50_10:
	add r1, r0, r0
	bge r21, r4, .LBB50_2
.LBB50_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB50_16
.LBB50_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB50_20
.LBB50_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB50_14:
	add r5, r10, r0
.LBB50_15:
	addi r21, r21, 1
	beq r4, r21, .LBB50_26
.LBB50_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB50_21
.LBB50_17:
	beq r5, r0, .LBB50_23
.LBB50_18:
	addi r7, r0, 79
	ble r5, r7, .LBB50_12
.LBB50_19:
	add r10, r5, r0
	bne r8, r0, .LBB50_13
.LBB50_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB50_14
.LBB50_21:
	bne r8, r0, .LBB50_27
.LBB50_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB50_15
	jal r0, .LBB50_27
.LBB50_23:
	bne r8, r0, .LBB50_12
.LBB50_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB50_12
.LBB50_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB50_15
.LBB50_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB50_28
	jal r0, .LBB50_2
.LBB50_27:
	add r8, r17, r0
	beq r7, r0, .LBB50_2
.LBB50_28:
	addi r6, r0, 1
	blt r5, r6, .LBB50_34
.LBB50_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB50_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB50_30
.LBB50_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB50_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB50_35
.LBB50_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB50_32
	jal r0, .LBB50_36
.LBB50_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB50_36
.LBB50_35:
	beq r8, r0, .LBB50_53
	jal r0, .LBB50_37
.LBB50_36:
	stw r14+0, r0
	beq r8, r0, .LBB50_53
.LBB50_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB50_53
.LBB50_38:
	addi r7, r21, 1
	bge r7, r4, .LBB50_42
.LBB50_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB50_41
.LBB50_40:
	addi r8, r0, 43
	bne r5, r8, .LBB50_42
.LBB50_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB50_42:
	bge r7, r4, .LBB50_2
.LBB50_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bgtu r5, r20, .LBB50_2
.LBB50_44:
	addi r21, r7, 1
	bne r21, r4, .LBB50_46
.LBB50_45:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB50_50
.LBB50_46:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB50_49
.LBB50_47:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB50_46
.LBB50_48:
	add r21, r4, r0
.LBB50_49:
	mul r5, r5, r6
.LBB50_50:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI50_0)
	addi r6, r6, %lo(.LCPI50_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI50_1)
	addi r6, r6, %lo(.LCPI50_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB50_52
.LBB50_51:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB50_51
.LBB50_52:
	addi r3, r0, 0
	seq r1, r1, r3
	fneg.d r26, r8
	xor r3, r9, r27
	sub r1, r0, r1
	and r3, r3, r1
	xor r25, r27, r3
	xor r3, r8, r26
	and r1, r3, r1
	xor r24, r26, r1
	ldw r1, r14+8
	sub r1, r5, r1
	fcvt.d.w r8, r1
	ldw r4, r6+4
	ldw r3, r6+0
	add r5, r8, r0
	add r6, r9, r0
	jal r31, pow
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r24, r4
	stw r11+4, r5
	stw r11+0, r4
	add r4, r23, r0
	add r3, r22, r0
.LBB50_53:
	bge r21, r4, .LBB50_1
.LBB50_54:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB50_1
.LBB50_55:
	addi r21, r21, 1
	bne r4, r21, .LBB50_54
	jal r0, .LBB50_57
.LBB50_56:
	stw r11+4, r0
	stw r11+0, r0
.LBB50_57:
	ldw r27, sp+108
	ldw r26, sp+112
	ldw r25, sp+116
	ldw r24, sp+120
	ldw r23, sp+124
	ldw r22, sp+128
	ldw r21, sp+132
	ldw r20, sp+136
	ldw r19, sp+140
	ldw r18, sp+144
	ldw r17, sp+148
	ldw r16, sp+152
	ldw r15, sp+156
	ldw r14, sp+160
	ldw r13, sp+164
	ldw r12, sp+168
	ldw r11, sp+172
	ldw lr, sp+0
	addi sp, sp, 176
	jalr r0, r31, 0
.Lfunc_end50:
	.size	char_num, .Lfunc_end50-char_num
                                        # -- End function
	.globl	pli_char2int                    # -- Begin function pli_char2int
	.p2align	2
	.type	pli_char2int,@function
pli_char2int:                           # @pli_char2int
# %bb.0:
	addi sp, sp, -224
	stw sp+0, lr
	stw sp+220, r11
	add r8, r5, r0
	addi r5, sp, 36
	addi r6, sp, 28
	addi r7, sp, 24
	jal r31, char_num
	ldw r1, sp+24
	beq r1, r0, .LBB51_2
.LBB51_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB51_7
.LBB51_2:
	addi r11, sp, 128
	addi r4, sp, 36
	addi r5, r0, 92
	add r3, r11, r0
	jal r31, memcpy
	add r3, r11, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+132
	addi r1, r0, 1
	blt r3, r1, .LBB51_5
.LBB51_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB51_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB51_4
	jal r0, .LBB51_6
.LBB51_5:
	add r4, r0, r0
.LBB51_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB51_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end51:
	.size	pli_char2int, .Lfunc_end51-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI52_0,@object
.LCPI52_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI52_0, 8
	.type	.LCPI52_1,@object
.LCPI52_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI52_1, 8
	.text
	.globl	pli_char2dbl
	.p2align	2
	.type	pli_char2dbl,@function
pli_char2dbl:                           # @pli_char2dbl
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	add r8, r5, r0
	addi r5, sp, 32
	addi r6, sp, 24
	addi r7, sp, 20
	jal r31, char_num
	ldw r1, sp+20
	beq r1, r0, .LBB52_2
.LBB52_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB52_9
.LBB52_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI52_0)
	addi r1, r1, %lo(.LCPI52_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB52_5
.LBB52_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI52_1)
	addi r7, r7, %lo(.LCPI52_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB52_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB52_4
.LBB52_5:
	ldw r3, sp+40
	blt r3, r1, .LBB52_8
.LBB52_6:
	lui r1, %hi(.LCPI52_1)
	addi r1, r1, %lo(.LCPI52_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB52_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB52_7
.LBB52_8:
	ldw r1, sp+32
	addi r3, r0, 0
	seq r1, r1, r3
	fneg.d r8, r4
	xor r3, r5, r9
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r6, r8, r1
.LBB52_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end52:
	.size	pli_char2dbl, .Lfunc_end52-pli_char2dbl
                                        # -- End function
	.globl	pli_bitop                       # -- Begin function pli_bitop
	.p2align	2
	.type	pli_bitop,@function
pli_bitop:                              # @pli_bitop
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
	xor r1, r6, r8
	sgt r9, r6, r8
	sub r9, r0, r9
	and r1, r1, r9
	xor r1, r8, r1
	addi r9, r0, 1
	blt r1, r9, .LBB53_12
.LBB53_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB53_4
.LBB53_2:
	or  r15, r16, r15
.LBB53_3:
	seq r15, r15, lr
	add r14, r4, r14
	ldbu r16, r14+0
	andi r17, r13, 7
	sra r18, r11, r17
	and r18, r16, r18
	srl r17, r12, r17
	or  r16, r16, r17
	xor r17, r18, r16
	sub r15, r0, r15
	and r15, r17, r15
	xor r15, r16, r15
	stb r14+0, r15
	addi r13, r13, 1
	beq r1, r13, .LBB53_12
.LBB53_4:
	srli r14, r13, 3
	bge r13, r6, .LBB53_7
.LBB53_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB53_8
.LBB53_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB53_9
	jal r0, .LBB53_2
.LBB53_7:
	add r15, r0, r0
	blt r13, r8, .LBB53_6
.LBB53_8:
	add r16, r0, r0
	beq r3, r9, .LBB53_2
.LBB53_9:
	bne r3, r0, .LBB53_11
.LBB53_10:
	and r15, r16, r15
	jal r0, .LBB53_3
.LBB53_11:
	xor r15, r16, r15
	jal r0, .LBB53_3
.LBB53_12:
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
.Lfunc_end53:
	.size	pli_bitop, .Lfunc_end53-pli_bitop
                                        # -- End function
	.globl	pli_bitnot                      # -- Begin function pli_bitnot
	.p2align	2
	.type	pli_bitnot,@function
pli_bitnot:                             # @pli_bitnot
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	addi r1, r0, 1
	blt r5, r1, .LBB54_3
.LBB54_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB54_2:
	srli r9, r8, 3
	add r10, r4, r9
	ldbu r10, r10+0
	andi lr, r8, 7
	srl r11, r1, lr
	and r10, r11, r10
	seq r10, r10, r6
	add r9, r3, r9
	ldbu r12, r9+0
	sra lr, r7, lr
	and lr, r12, lr
	or  r11, r12, r11
	xor r11, r11, lr
	sub r10, r0, r10
	and r10, r11, r10
	xor r10, lr, r10
	stb r9+0, r10
	addi r8, r8, 1
	bne r5, r8, .LBB54_2
.LBB54_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end54:
	.size	pli_bitnot, .Lfunc_end54-pli_bitnot
                                        # -- End function
	.globl	pli_bitcat                      # -- Begin function pli_bitcat
	.p2align	2
	.type	pli_bitcat,@function
pli_bitcat:                             # @pli_bitcat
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
	add r13, r7, r0
	add r14, r6, r0
	add r16, r5, r0
	add r17, r4, r0
	add r12, r3, r0
	add r11, r7, r5
	srai r1, r11, 31
	srli r1, r1, 29
	add r1, r11, r1
	srai r1, r1, 3
	addi r3, r1, 2
	jal r31, malloc
	add r15, r1, r0
	addi r4, r0, 1
	addi r1, r0, 128
	addi r3, r0, 0
	blt r16, r4, .LBB55_3
.LBB55_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB55_2:
	srli r7, r6, 3
	add r8, r17, r7
	ldbu r8, r8+0
	andi r9, r6, 7
	srl r10, r1, r9
	and r8, r10, r8
	seq r8, r8, r3
	add r7, r15, r7
	ldbu lr, r7+0
	sra r9, r5, r9
	and r9, lr, r9
	or  r10, lr, r10
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	stb r7+0, r8
	addi r6, r6, 1
	bne r16, r6, .LBB55_2
.LBB55_3:
	blt r13, r4, .LBB55_6
.LBB55_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB55_5:
	add r6, r16, r5
	srli r7, r5, 3
	add r7, r14, r7
	ldbu r7, r7+0
	andi r8, r5, 7
	sll r7, r7, r8
	andi r7, r7, 128
	seq r7, r7, r3
	srai r8, r6, 3
	add r8, r15, r8
	ldbu r9, r8+0
	andi r6, r6, 7
	sra r10, r4, r6
	and r10, r9, r10
	srl r6, r1, r6
	or  r6, r9, r6
	xor r9, r10, r6
	sub r7, r0, r7
	and r7, r9, r7
	xor r6, r6, r7
	stb r8+0, r6
	addi r5, r5, 1
	bne r13, r5, .LBB55_5
.LBB55_6:
	addi r1, r11, 7
	srai r3, r1, 31
	srli r3, r3, 29
	add r1, r1, r3
	srai r5, r1, 3
	add r3, r12, r0
	add r4, r15, r0
	jal r31, memcpy
	add r3, r15, r0
	jal r31, free
	add r1, r11, r0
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
.Lfunc_end55:
	.size	pli_bitcat, .Lfunc_end55-pli_bitcat
                                        # -- End function
	.globl	pli_bitcmp                      # -- Begin function pli_bitcmp
	.p2align	2
	.type	pli_bitcmp,@function
pli_bitcmp:                             # @pli_bitcmp
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	xor r1, r4, r6
	sgt r7, r4, r6
	sub r7, r0, r7
	and r1, r1, r7
	xor r1, r6, r1
	addi r7, r0, 1
	blt r1, r7, .LBB56_9
.LBB56_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB56_4
.LBB56_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB56_8
.LBB56_3:
	addi r8, r8, 1
	beq r1, r8, .LBB56_9
.LBB56_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB56_6
.LBB56_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB56_2
	jal r0, .LBB56_7
.LBB56_6:
	add r9, r0, r0
	blt r8, r6, .LBB56_2
.LBB56_7:
	add r10, r0, r0
	beq r9, r10, .LBB56_3
.LBB56_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB56_10
.LBB56_9:
	add r1, r0, r0
.LBB56_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end56:
	.size	pli_bitcmp, .Lfunc_end56-pli_bitcmp
                                        # -- End function
	.globl	pli_bitmove                     # -- Begin function pli_bitmove
	.p2align	2
	.type	pli_bitmove,@function
pli_bitmove:                            # @pli_bitmove
# %bb.0:
	addi sp, sp, -560
	stw sp+0, lr
	stw sp+556, r11
	stw sp+552, r12
	stw sp+548, r13
	stw sp+544, r14
	stw sp+540, r15
	add r11, r6, r0
	add r14, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, 1
	addi r3, sp, 28
	addi r15, r0, 1
	bge r6, r1, .LBB57_2
.LBB57_1:
	bge r11, r15, .LBB57_3
	jal r0, .LBB57_5
.LBB57_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB57_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB57_4:
	srli r7, r6, 3
	add r8, r14, r7
	ldbu r8, r8+0
	andi r9, r6, 7
	srl r10, r1, r9
	and r8, r10, r8
	seq r8, r8, r4
	add r7, r3, r7
	ldbu lr, r7+0
	sra r9, r5, r9
	and r9, lr, r9
	or  r10, lr, r10
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	stb r7+0, r8
	addi r6, r6, 1
	bne r11, r6, .LBB57_4
.LBB57_5:
	blt r12, r15, .LBB57_11
.LBB57_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB57_9
.LBB57_7:
	add r8, r3, r7
	ldbu r8, r8+0
	andi r9, r6, 7
	srl r10, r1, r9
	and r8, r10, r8
	seq r8, r8, r4
	add r7, r13, r7
	ldbu lr, r7+0
	sra r9, r5, r9
	and r9, lr, r9
	or  r10, lr, r10
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
.LBB57_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB57_11
.LBB57_9:
	srli r7, r6, 3
	blt r6, r11, .LBB57_7
.LBB57_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB57_8
.LBB57_11:
	addi r1, sp, 28
	beq r3, r1, .LBB57_13
.LBB57_12:
	jal r31, free
.LBB57_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end57:
	.size	pli_bitmove, .Lfunc_end57-pli_bitmove
                                        # -- End function
	.globl	pli_bitsub                      # -- Begin function pli_bitsub
	.p2align	2
	.type	pli_bitsub,@function
pli_bitsub:                             # @pli_bitsub
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	addi r1, r0, 1
	blt r6, r1, .LBB58_3
.LBB58_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB58_2:
	add r10, r5, r9
	srai lr, r10, 3
	add lr, r4, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	sll r10, lr, r10
	andi r10, r10, 128
	seq r10, r10, r1
	srli lr, r9, 3
	add lr, r3, lr
	ldbu r11, lr+0
	andi r12, r9, 7
	sra r13, r7, r12
	and r13, r11, r13
	srl r12, r8, r12
	or  r11, r11, r12
	xor r12, r13, r11
	sub r10, r0, r10
	and r10, r12, r10
	xor r10, r11, r10
	stb lr+0, r10
	addi r9, r9, 1
	bne r6, r9, .LBB58_2
.LBB58_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end58:
	.size	pli_bitsub, .Lfunc_end58-pli_bitsub
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB59_3
.LBB59_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB59_2:
	slli r1, r1, 1
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	or  r1, r7, r1
	addi r6, r6, 1
	bne r4, r6, .LBB59_2
	jal r0, .LBB59_4
.LBB59_3:
	add r1, r0, r0
.LBB59_4:
	jalr r0, r31, 0
.Lfunc_end59:
	.size	pli_bit2int, .Lfunc_end59-pli_bit2int
                                        # -- End function
	.globl	pli_int2bit                     # -- Begin function pli_int2bit
	.p2align	2
	.type	pli_int2bit,@function
pli_int2bit:                            # @pli_int2bit
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	addi r1, r0, 1
	blt r5, r1, .LBB60_3
.LBB60_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB60_2:
	addi r9, r5, -2
	andi r10, r4, 1
	seq r10, r10, r6
	srli lr, r9, 3
	add lr, r3, lr
	ldbu r11, lr+0
	andi r9, r9, 7
	sra r12, r7, r9
	and r12, r11, r12
	srl r9, r8, r9
	or  r9, r11, r9
	xor r11, r12, r9
	sub r10, r0, r10
	and r10, r11, r10
	xor r9, r9, r10
	stb lr+0, r9
	srli r4, r4, 1
	addi r5, r5, -1
	bgtu r5, r1, .LBB60_2
.LBB60_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end60:
	.size	pli_int2bit, .Lfunc_end60-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB61_3
.LBB61_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB61_2:
	srli r7, r6, 3
	add r7, r4, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	sll r7, r7, r8
	andi r7, r7, 128
	seq r7, r7, r1
	xori r7, r7, 49
	add r8, r3, r6
	stb r8+0, r7
	addi r6, r6, 1
	bne r5, r6, .LBB61_2
.LBB61_3:
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_bit2char, .Lfunc_end61-pli_bit2char
                                        # -- End function
	.globl	pli_char2bit                    # -- Begin function pli_char2bit
	.p2align	2
	.type	pli_char2bit,@function
pli_char2bit:                           # @pli_char2bit
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r13, r6, r0
	add r11, r5, r0
	add r12, r3, r0
	stw sp+20, r4
	stw sp+16, r5
	addi r15, r0, 1
	addi r16, r0, 48
	addi r14, r0, 615
	add r1, r5, r0
	blt r1, r15, .LBB62_4
.LBB62_1:
	ldw r4, sp+20
	add r3, r0, r0
.LBB62_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB62_5
.LBB62_3:
	addi r3, r3, 1
	bne r1, r3, .LBB62_2
	jal r0, .LBB62_7
.LBB62_4:
	add r3, r0, r0
.LBB62_5:
	beq r3, r1, .LBB62_7
.LBB62_6:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+16
	bge r1, r15, .LBB62_1
	jal r0, .LBB62_4
.LBB62_7:
	blt r11, r15, .LBB62_12
.LBB62_8:
	ldw r3, sp+20
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB62_10
.LBB62_9:
	srli r9, r7, 3
	add r9, r12, r9
	ldbu r10, r9+0
	andi lr, r7, 7
	sra r13, r5, lr
	and r13, r10, r13
	srl lr, r6, lr
	or  r10, r10, lr
	xor lr, r13, r10
	sub r8, r0, r8
	and r8, lr, r8
	xor r8, r10, r8
	stb r9+0, r8
	addi r7, r7, 1
	beq r11, r7, .LBB62_12
.LBB62_10:
	add r8, r15, r0
	bge r7, r1, .LBB62_9
.LBB62_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB62_9
.LBB62_12:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end62:
	.size	pli_char2bit, .Lfunc_end62-pli_char2bit
                                        # -- End function
	.p2align	2                               # -- Begin function conv_retry
	.type	conv_retry,@function
conv_retry:                             # @conv_retry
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
	add r13, r6, r0
	add r15, r4, r0
	add r12, r3, r0
	ldw r8, r3+0
	ldw r9, r4+0
	lui r7, %hi(.L.str.74)
	addi r7, r7, %lo(.L.str.74)
	addi r14, r0, 1
	add r3, r14, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r16, %hi(on_st)
	ldw r1, r16+%lo(on_st)
	addi r17, r0, 40
	mul r18, r11, r17
	add r1, r1, r18
	ldw r1, r1+32
	xori r3, r1, 1
	sgt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB63_12
.LBB63_1:
	add r14, r1, r0
	ldw r1, r16+%lo(on_st)
	add r1, r1, r18
	ldw r4, r1+28
	ldw r5, r1+32
	add r3, r14, r0
	jal r31, memcpy
	ldw r1, r16+%lo(on_st)
	add r1, r1, r18
	ldw r5, r1+32
	ldw r1, r15+0
	bne r5, r1, .LBB63_4
.LBB63_2:
	ldw r4, r12+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB63_8
.LBB63_3:
	ldw r1, r16+%lo(on_st)
	add r1, r1, r18
	ldw r5, r1+32
.LBB63_4:
	stw r15+0, r5
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB63_6
.LBB63_5:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB63_5
.LBB63_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r12+0, r14
.LBB63_7:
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
.LBB63_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
	lui r1, 1
	addi r4, r1, -297
	addi r3, r0, 8
	add r5, r13, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB63_10
.LBB63_9:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB63_9
.LBB63_10:
	ble r1, r11, .LBB63_7
.LBB63_11:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB63_11
	jal r0, .LBB63_7
.LBB63_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.48)
	addi r4, r4, %lo(.L.str.48)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end63:
	.size	conv_retry, .Lfunc_end63-conv_retry
                                        # -- End function
	.globl	pli_put_bits                    # -- Begin function pli_put_bits
	.p2align	2
	.type	pli_put_bits,@function
pli_put_bits:                           # @pli_put_bits
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r12, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r3, r5, 4
	jal r31, malloc
	add r13, r1, r0
	addi r1, r0, 39
	stb r13+0, r1
	addi r3, r0, 1
	blt r12, r3, .LBB64_3
.LBB64_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB64_2:
	srli r6, r5, 3
	add r6, r14, r6
	ldbu r6, r6+0
	andi r7, r5, 7
	sll r6, r6, r7
	andi r6, r6, 128
	seq r6, r6, r4
	xori r6, r6, 49
	addi r7, r5, 1
	add r5, r3, r5
	stb r5+0, r6
	add r5, r7, r0
	bne r12, r7, .LBB64_2
.LBB64_3:
	add r3, r13, r12
	stb r3+1, r1
	addi r1, r0, 66
	stb r3+2, r1
	addi r5, r12, 3
	add r3, r11, r0
	add r4, r13, r0
	jal r31, put_item
	add r3, r13, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, free
.Lfunc_end64:
	.size	pli_put_bits, .Lfunc_end64-pli_put_bits
                                        # -- End function
	.globl	pli_bitindex                    # -- Begin function pli_bitindex
	.p2align	2
	.type	pli_bitindex,@function
pli_bitindex:                           # @pli_bitindex
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	add r1, r0, r0
	addi r7, r0, 1
	blt r6, r7, .LBB65_9
.LBB65_1:
	bgt r6, r4, .LBB65_9
.LBB65_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB65_3:
	add r1, r0, r0
.LBB65_4:
	xor r9, r1, r8
	add r10, r7, r1
	xor lr, r10, r8
	srli r10, r10, 3
	add r10, r3, r10
	ldbu r10, r10+0
	andi lr, lr, 7
	srl r10, r10, lr
	srli lr, r1, 3
	add lr, r5, lr
	ldbu lr, lr+0
	andi r9, r9, 7
	srl r9, lr, r9
	xor r9, r9, r10
	andi r9, r9, 1
	bne r9, r0, .LBB65_6
.LBB65_5:
	addi r1, r1, 1
	bne r6, r1, .LBB65_4
	jal r0, .LBB65_8
.LBB65_6:
	beq r6, r1, .LBB65_8
.LBB65_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB65_3
	jal r0, .LBB65_9
.LBB65_8:
	addi r1, r7, 1
.LBB65_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_bitindex, .Lfunc_end65-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB66_4
.LBB66_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB66_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB66_5
.LBB66_3:
	addi r6, r6, 1
	bne r4, r6, .LBB66_2
.LBB66_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB66_5:
	jalr r0, r31, 0
.Lfunc_end66:
	.size	pli_every, .Lfunc_end66-pli_every
                                        # -- End function
	.globl	pli_bool                        # -- Begin function pli_bool
	.p2align	2
	.type	pli_bool,@function
pli_bool:                               # @pli_bool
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
	xor r1, r5, r7
	sgt r9, r5, r7
	sub r9, r0, r9
	and r1, r1, r9
	xor r1, r7, r1
	addi r9, r0, 1
	blt r1, r9, .LBB67_8
.LBB67_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB67_4
.LBB67_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB67_3:
	sll r14, r8, r14
	andi r14, r14, 8
	seq r14, r14, r10
	add r13, r3, r13
	ldbu r16, r13+0
	sra r17, lr, r15
	and r17, r16, r17
	srl r15, r11, r15
	or  r15, r16, r15
	xor r16, r17, r15
	sub r14, r0, r14
	and r14, r16, r14
	xor r14, r15, r14
	stb r13+0, r14
	addi r12, r12, 1
	beq r1, r12, .LBB67_8
.LBB67_4:
	srli r13, r12, 3
	bge r12, r5, .LBB67_6
.LBB67_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB67_2
	jal r0, .LBB67_7
.LBB67_6:
	add r14, r0, r0
	blt r12, r7, .LBB67_2
.LBB67_7:
	andi r15, r12, 7
	jal r0, .LBB67_3
.LBB67_8:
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
.Lfunc_end67:
	.size	pli_bool, .Lfunc_end67-pli_bool
                                        # -- End function
	.globl	pli_cmove                       # -- Begin function pli_cmove
	.p2align	2
	.type	pli_cmove,@function
pli_cmove:                              # @pli_cmove
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r13, r6, r0
	add r11, r4, r0
	add r12, r3, r0
	xor r1, r6, r4
	slt r3, r6, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r14, r4, r1
	addi r1, r0, 1
	blt r14, r1, .LBB68_2
.LBB68_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB68_2:
	bge r13, r11, .LBB68_4
.LBB68_3:
	add r3, r12, r14
	sub r5, r11, r14
	addi r4, r0, 32
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, memset
.LBB68_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end68:
	.size	pli_cmove, .Lfunc_end68-pli_cmove
                                        # -- End function
	.globl	pli_vmove                       # -- Begin function pli_vmove
	.p2align	2
	.type	pli_vmove,@function
pli_vmove:                              # @pli_vmove
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	xor r1, r6, r4
	slt r6, r6, r4
	sub r6, r0, r6
	and r1, r1, r6
	xor r1, r4, r1
	addi r4, r0, 0
	sgt r4, r1, r4
	sub r4, r0, r4
	and r11, r1, r4
	addi r4, r0, 1
	blt r1, r4, .LBB69_2
.LBB69_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB69_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_vmove, .Lfunc_end69-pli_vmove
                                        # -- End function
	.globl	pli_cat                         # -- Begin function pli_cat
	.p2align	2
	.type	pli_cat,@function
pli_cat:                                # @pli_cat
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	add r14, r3, r0
	addi r15, r0, 1
	blt r5, r15, .LBB70_2
.LBB70_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB70_2:
	blt r11, r15, .LBB70_4
.LBB70_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB70_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_cat, .Lfunc_end70-pli_cat
                                        # -- End function
	.globl	pli_ccmp                        # -- Begin function pli_ccmp
	.p2align	2
	.type	pli_ccmp,@function
pli_ccmp:                               # @pli_ccmp
# %bb.0:
	xor r1, r4, r6
	sgt r7, r4, r6
	sub r7, r0, r7
	and r1, r1, r7
	xor r1, r6, r1
	addi r7, r0, 1
	blt r1, r7, .LBB71_8
.LBB71_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB71_2:
	add r9, r7, r0
	bge r8, r4, .LBB71_5
.LBB71_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB71_6
.LBB71_4:
	beq r9, r10, .LBB71_7
	jal r0, .LBB71_9
.LBB71_5:
	add r10, r7, r0
	bge r8, r6, .LBB71_4
.LBB71_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB71_9
.LBB71_7:
	addi r8, r8, 1
	bne r1, r8, .LBB71_2
.LBB71_8:
	add r1, r0, r0
	jal r0, .LBB71_10
.LBB71_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB71_10:
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_ccmp, .Lfunc_end71-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB72_9
.LBB72_1:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r13, r4, r0
	add r14, r3, r0
	addi r3, r0, 1
	blt r4, r3, .LBB72_8
.LBB72_2:
	add r11, r6, r0
	blt r6, r3, .LBB72_8
.LBB72_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB72_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB72_7
.LBB72_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB72_4
.LBB72_6:
	add r1, r0, r0
	jal r0, .LBB72_8
.LBB72_7:
	addi r1, r15, 1
.LBB72_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB72_9:
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_index, .Lfunc_end72-pli_index
                                        # -- End function
	.globl	pli_index_from                  # -- Begin function pli_index_from
	.p2align	2
	.type	pli_index_from,@function
pli_index_from:                         # @pli_index_from
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r11, r6, r0
	add r12, r5, r0
	addi r1, r0, 1
	sgt r5, r7, r1
	sub r5, r0, r5
	xori r6, r7, 1
	and r5, r6, r5
	xori r13, r5, 1
	bge r4, r13, .LBB73_3
.LBB73_1:
	add r1, r0, r0
.LBB73_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB73_3:
	blt r11, r1, .LBB73_1
.LBB73_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB73_2
.LBB73_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB73_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB73_8
.LBB73_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB73_6
	jal r0, .LBB73_1
.LBB73_8:
	add r1, r13, r16
	jal r0, .LBB73_2
.Lfunc_end73:
	.size	pli_index_from, .Lfunc_end73-pli_index_from
                                        # -- End function
	.globl	pli_verify                      # -- Begin function pli_verify
	.p2align	2
	.type	pli_verify,@function
pli_verify:                             # @pli_verify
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
	add r13, r5, r0
	addi r1, r0, 1
	sgt r1, r7, r1
	sub r1, r0, r1
	xori r5, r7, 1
	and r1, r5, r1
	xori r12, r1, 1
	bgt r12, r4, .LBB74_4
.LBB74_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB74_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB74_5
.LBB74_3:
	addi r12, r12, 1
	bne r16, r12, .LBB74_2
.LBB74_4:
	add r12, r0, r0
.LBB74_5:
	add r1, r12, r0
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
.Lfunc_end74:
	.size	pli_verify, .Lfunc_end74-pli_verify
                                        # -- End function
	.globl	pli_tally                       # -- Begin function pli_tally
	.p2align	2
	.type	pli_tally,@function
pli_tally:                              # @pli_tally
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
	add r12, r0, r0
	addi r1, r0, 1
	blt r4, r1, .LBB75_5
.LBB75_1:
	add r11, r6, r0
	blt r6, r1, .LBB75_5
.LBB75_2:
	add r14, r4, r0
	bgt r11, r4, .LBB75_5
.LBB75_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB75_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB75_4
.LBB75_5:
	add r1, r12, r0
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
.Lfunc_end75:
	.size	pli_tally, .Lfunc_end75-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB76_10
.LBB76_1:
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
	add r11, r9, r0
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r16, r4, r0
	add r17, r3, r0
	addi r19, r0, 32
	jal r0, .LBB76_3
.LBB76_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB76_9
.LBB76_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB76_7
.LBB76_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB76_2
.LBB76_5:
	sub r1, r1, r12
	blt r1, r0, .LBB76_2
.LBB76_6:
	add r18, r19, r0
	bge r1, r13, .LBB76_2
	jal r0, .LBB76_8
.LBB76_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB76_2
.LBB76_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB76_2
.LBB76_9:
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
.LBB76_10:
	jalr r0, r31, 0
.Lfunc_end76:
	.size	pli_translate, .Lfunc_end76-pli_translate
                                        # -- End function
	.globl	pli_copy                        # -- Begin function pli_copy
	.p2align	2
	.type	pli_copy,@function
pli_copy:                               # @pli_copy
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r11, r6, r0
	add r12, r5, r0
	addi r1, r0, -1
	ble r6, r1, .LBB77_4
.LBB77_1:
	beq r11, r0, .LBB77_7
.LBB77_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB77_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB77_3
	jal r0, .LBB77_7
.LBB77_4:
	lui r1, %hi(.L.str.23)
	addi r1, r1, %lo(.L.str.23)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r7, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB77_7
.LBB77_5:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB77_6:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB77_6
.LBB77_7:
	mul r1, r11, r12
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end77:
	.size	pli_copy, .Lfunc_end77-pli_copy
                                        # -- End function
	.globl	pli_reverse                     # -- Begin function pli_reverse
	.p2align	2
	.type	pli_reverse,@function
pli_reverse:                            # @pli_reverse
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	addi r3, r5, 1
	jal r31, malloc
	add r5, r12, r0
	add r12, r1, r0
	addi r1, r0, 1
	blt r5, r1, .LBB78_3
.LBB78_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB78_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB78_2
.LBB78_3:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, memcpy
	add r3, r12, r0
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, free
.Lfunc_end78:
	.size	pli_reverse, .Lfunc_end78-pli_reverse
                                        # -- End function
	.globl	pli_trim                        # -- Begin function pli_trim
	.p2align	2
	.type	pli_trim,@function
pli_trim:                               # @pli_trim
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
	add r14, r9, r0
	add r15, r8, r0
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	addi r1, r0, 1
	blt r5, r1, .LBB79_6
.LBB79_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB79_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB79_5
.LBB79_3:
	addi r18, r18, 1
	bne r12, r18, .LBB79_2
.LBB79_4:
	add r18, r12, r0
.LBB79_5:
	bgt r12, r18, .LBB79_7
	jal r0, .LBB79_10
.LBB79_6:
	add r18, r0, r0
	ble r12, r18, .LBB79_10
.LBB79_7:
	addi r16, r13, -1
.LBB79_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB79_10
.LBB79_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB79_8
.LBB79_10:
	add r4, r13, r18
	sub r12, r12, r18
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memmove
	add r1, r12, r0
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
.Lfunc_end79:
	.size	pli_trim, .Lfunc_end79-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB80_2
.LBB80_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB80_2:
	jalr r0, r31, 0
.Lfunc_end80:
	.size	pli_fill, .Lfunc_end80-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB81_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB81_1
.LBB81_2:
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_collate, .Lfunc_end81-pli_collate
                                        # -- End function
	.globl	pli_datetime                    # -- Begin function pli_datetime
	.p2align	2
	.type	pli_datetime,@function
pli_datetime:                           # @pli_datetime
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	add r12, r4, r0
	add r11, r3, r0
	addi r3, sp, 60
	add r4, r0, r0
	jal r31, gettimeofday
	ldw r1, sp+60
	ldw r3, sp+64
	stw sp+56, r3
	stw sp+52, r1
	addi r3, sp, 52
	jal r31, localtime
	ldw r3, r1+20
	addi r6, r3, 1900
	ldw r3, r1+16
	addi r7, r3, 1
	ldw r8, r1+12
	ldw r9, r1+8
	ldw r10, r1+4
	ldw r1, r1+0
	ldw r3, sp+68
	lui r4, 67109
	addi r4, r4, -557
	mulh r3, r3, r4
	srli r4, r3, 31
	srai r3, r3, 6
	add r3, r3, r4
	addi sp, sp, -16
	stw sp+0, r1
	stw sp+4, r3
	lui r5, %hi(.L.str.24)
	addi r5, r5, %lo(.L.str.24)
	addi r3, sp, 36
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 16
	addi r1, r0, 1
	beq r12, r1, .LBB82_3
.LBB82_1:
	bne r12, r0, .LBB82_4
.LBB82_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB82_5
.LBB82_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB82_5
.LBB82_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB82_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_datetime, .Lfunc_end82-pli_datetime
                                        # -- End function
	.globl	pli_blk_enter                   # -- Begin function pli_blk_enter
	.p2align	2
	.type	pli_blk_enter,@function
pli_blk_enter:                          # @pli_blk_enter
# %bb.0:
	lui r3, %hi(on_serial)
	ldw r1, r3+%lo(on_serial)
	addi r1, r1, 1
	stw r3+%lo(on_serial), r1
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_blk_enter, .Lfunc_end83-pli_blk_enter
                                        # -- End function
	.globl	pli_blk_exit                    # -- Begin function pli_blk_exit
	.p2align	2
	.type	pli_blk_exit,@function
pli_blk_exit:                           # @pli_blk_exit
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r3, r0, 1
	blt r1, r3, .LBB84_4
.LBB84_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB84_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-40
	blt r5, r11, .LBB84_4
.LBB84_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB84_2
.LBB84_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end84:
	.size	pli_blk_exit, .Lfunc_end84-pli_blk_exit
                                        # -- End function
	.globl	pli_blk_resume                  # -- Begin function pli_blk_resume
	.p2align	2
	.type	pli_blk_resume,@function
pli_blk_resume:                         # @pli_blk_resume
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r3, r0, 1
	blt r1, r3, .LBB85_4
.LBB85_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB85_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-40
	ble r5, r11, .LBB85_4
.LBB85_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB85_2
.LBB85_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end85:
	.size	pli_blk_resume, .Lfunc_end85-pli_blk_resume
                                        # -- End function
	.globl	pli_on                          # -- Begin function pli_on
	.p2align	2
	.type	pli_on,@function
pli_on:                                 # @pli_on
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	stw sp+92, r11
	stw sp+88, r12
	stw sp+84, r13
	stw sp+80, r14
	stw sp+76, r15
	stw sp+72, r16
	stw sp+68, r17
	stw sp+64, r18
	stw sp+60, r19
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r16, r3, r0
	lui r17, %hi(on_n)
	ldw r1, r17+%lo(on_n)
	addi r19, r0, 1
	lui r18, %hi(on_st)
	blt r1, r19, .LBB86_7
.LBB86_1:
	addi r4, r0, 40
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -20
	jal r0, .LBB86_3
.LBB86_2:
	addi r3, r3, -1
	addi r1, r1, -40
	bleu r3, r19, .LBB86_7
.LBB86_3:
	ldw r4, r1+-20
	bne r4, r15, .LBB86_7
.LBB86_4:
	ldw r4, r1+-16
	bne r4, r19, .LBB86_2
.LBB86_5:
	ldw r4, r1+-12
	bne r4, r16, .LBB86_2
.LBB86_6:
	stw r1+0, r14
	stw r1+4, r13
	stw r1+-8, r11
	jal r0, .LBB86_11
.LBB86_7:
	addi r3, sp, 20
	addi r12, r0, 40
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	stw sp+20, r15
	stw sp+24, r19
	stw sp+28, r16
	stw sp+40, r14
	stw sp+44, r13
	stw sp+32, r11
	ldw r11, r17+%lo(on_n)
	lui r3, %hi(on_cap)
	ldw r4, r3+%lo(on_cap)
	ldw r1, r18+%lo(on_st)
	bne r11, r4, .LBB86_10
.LBB86_8:
	addi r4, r0, 0
	seq r4, r11, r4
	slli r5, r11, 1
	sub r4, r0, r4
	xori r6, r5, 32
	and r4, r6, r4
	xor r4, r5, r4
	stw r3+%lo(on_cap), r4
	mul r4, r4, r12
	add r3, r1, r0
	jal r31, realloc
	stw r18+%lo(on_st), r1
	beq r1, r0, .LBB86_12
.LBB86_9:
	ldw r11, r17+%lo(on_n)
.LBB86_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 20
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB86_11:
	ldw r19, sp+60
	ldw r18, sp+64
	ldw r17, sp+68
	ldw r16, sp+72
	ldw r15, sp+76
	ldw r14, sp+80
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.LBB86_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.47)
	addi r4, r4, %lo(.L.str.47)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end86:
	.size	pli_on, .Lfunc_end86-pli_on
                                        # -- End function
	.globl	pli_revert                      # -- Begin function pli_revert
	.p2align	2
	.type	pli_revert,@function
pli_revert:                             # @pli_revert
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	lui r11, %hi(on_n)
	ldw r1, r11+%lo(on_n)
	addi r5, r0, 1
	blt r1, r5, .LBB87_7
.LBB87_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 40
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB87_3
.LBB87_2:
	addi r6, r6, -1
	addi r8, r8, -40
	bleu r6, r5, .LBB87_7
.LBB87_3:
	add r1, r7, r8
	ldw r9, r1+-40
	bne r9, r4, .LBB87_7
.LBB87_4:
	ldw r9, r1+-36
	bne r9, r5, .LBB87_2
.LBB87_5:
	ldw r9, r1+-32
	bne r9, r3, .LBB87_2
.LBB87_6:
	sub r5, r0, r8
	addi r3, r1, -40
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB87_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end87:
	.size	pli_revert, .Lfunc_end87-pli_revert
                                        # -- End function
	.p2align	2                               # -- Begin function interrupt
	.type	interrupt,@function
interrupt:                              # @interrupt
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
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
	add r14, r9, r0
	add r18, r8, r0
	add r15, r7, r0
	add r16, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	add r17, r3, r0
	addi r3, sp, 16
	addi r11, r0, 40
	add r4, r0, r0
	add r5, r11, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+16, r3
	addi r22, r0, 2
	stw sp+20, r22
	stw sp+24, r17
	stw sp+32, r13
	addi r23, r0, 11
	blt r17, r23, .LBB88_5
.LBB88_1:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB88_3
	jal r0, .LBB88_8
.LBB88_2:
	ldw r1, r1+180
	beq r1, r0, .LBB88_5
.LBB88_3:
	addi r3, r1, 172
	bgtu r3, r17, .LBB88_2
.LBB88_4:
	addi r3, r1, 179
	bleu r3, r17, .LBB88_2
	jal r0, .LBB88_7
.LBB88_5:
	addi r1, r0, 1
	bne r17, r1, .LBB88_8
.LBB88_6:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB88_8
.LBB88_7:
	addi r1, r1, 80
	stw sp+52, r1
.LBB88_8:
	beq r18, r0, .LBB88_11
.LBB88_9:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+44, r1
	beq r1, r0, .LBB88_56
.LBB88_10:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+48, r14
.LBB88_11:
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB88_14
.LBB88_12:
	addi r3, r0, 0
	seq r3, r14, r3
	slli r4, r14, 1
	sub r3, r0, r3
	xori r5, r4, 32
	and r3, r5, r3
	xor r3, r4, r3
	stw r1+%lo(on_cap), r3
	mul r4, r3, r11
	add r3, r18, r0
	jal r31, realloc
	stw r20+%lo(on_st), r1
	beq r1, r0, .LBB88_62
.LBB88_13:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB88_14:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 16
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	blt r14, r21, .LBB88_27
.LBB88_15:
	addi r24, r24, -16
	jal r0, .LBB88_17
.LBB88_16:
	addi r1, r1, -1
	addi r24, r24, -40
	bleu r1, r21, .LBB88_27
.LBB88_17:
	add r3, r18, r24
	ldw r4, r3+-20
	bne r4, r21, .LBB88_16
.LBB88_18:
	ldw r4, r3+-16
	bne r4, r17, .LBB88_16
.LBB88_19:
	ldw r1, r3+-12
	andi r3, r1, 1
	beq r3, r0, .LBB88_21
.LBB88_20:
	lui r8, %hi(.L.str.49)
	addi r8, r8, %lo(.L.str.49)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-12
.LBB88_21:
	andi r1, r1, 2
	bne r1, r0, .LBB88_27
.LBB88_22:
	addi r1, r0, 8
	beq r17, r1, .LBB88_67
.LBB88_23:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-4
	ldw r3, r1+0
	jalr lr, r4, 0
	addi r1, r0, 6
	bgtu r17, r1, .LBB88_52
.LBB88_24:
	sll r1, r21, r17
	andi r1, r1, 92
	beq r1, r0, .LBB88_52
.LBB88_25:
	lui r8, %hi(.L.str.50)
	addi r8, r8, %lo(.L.str.50)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB88_61
.LBB88_26:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
	jal r0, .LBB88_61
.LBB88_27:
	blt r17, r23, .LBB88_29
.LBB88_28:
	lui r1, %hi(pli_files)
	ldw r18, r1+%lo(pli_files)
	bne r18, r0, .LBB88_37
.LBB88_29:
	addi r1, r17, -5
	addi r3, r0, 5
	bgtu r1, r3, .LBB88_44
.LBB88_30:
	slli r1, r1, 2
	lui r3, %hi(.LJTI88_0)
	addi r3, r3, %lo(.LJTI88_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB88_31:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB88_33
.LBB88_32:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB88_33:
	lui r11, %hi(stderr)
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.55)
	addi r4, r4, %lo(.L.str.55)
	lui r5, %hi(.L.str.67)
	addi r5, r5, %lo(.L.str.67)
	lui r6, %hi(.L.str.73)
	addi r6, r6, %lo(.L.str.73)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB88_35
.LBB88_34:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.52)
	addi r4, r4, %lo(.L.str.52)
	add r5, r15, r0
	jal r31, fprintf
.LBB88_35:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	jal r0, .LBB88_52
.LBB88_36:
	ldw r18, r18+180
	beq r18, r0, .LBB88_29
.LBB88_37:
	addi r1, r18, 172
	bgtu r1, r17, .LBB88_36
.LBB88_38:
	addi r3, r18, 179
	bleu r3, r17, .LBB88_36
.LBB88_39:
	sub r1, r17, r1
	addi r3, r0, 6
	beq r1, r3, .LBB88_52
.LBB88_40:
	bne r1, r21, .LBB88_47
.LBB88_41:
	ldw r1, r18+148
	bne r1, r22, .LBB88_50
.LBB88_42:
	ldw r1, r18+156
	ldw r3, r18+160
	bge r1, r3, .LBB88_53
.LBB88_43:
	ldw r3, r18+152
	addi r4, r1, 1
	stw r18+156, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB88_51
.LBB88_44:
	addi r18, r17, -11
	lui r8, %hi(.L.str.73)
	addi r8, r8, %lo(.L.str.73)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, -10
	bltu r18, r1, .LBB88_52
.LBB88_45:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r21
	addi r3, r0, 8
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB88_52
.LBB88_46:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB88_46
	jal r0, .LBB88_52
.LBB88_47:
	lui r8, %hi(.L.str.73)
	addi r8, r8, %lo(.L.str.73)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r21
	addi r3, r0, 8
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
.LBB88_48:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB88_52
.LBB88_49:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB88_48
.LBB88_50:
	ldw r4, r18+76
	addi r3, r0, 12
	jal r31, putc
.LBB88_51:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+116, r0
.LBB88_52:
	add r1, r14, r0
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
	addi sp, sp, 112
	jalr r0, r31, 0
.LBB88_53:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
.LBB88_54:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB88_51
.LBB88_55:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB88_54
.LBB88_56:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.48)
	addi r4, r4, %lo(.L.str.48)
	jal r0, .LBB88_63
.LBB88_57:
	lui r14, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB88_59
.LBB88_58:
	ldbu r1, r14+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB88_60
.LBB88_59:
	lui r8, %hi(.L.str.73)
	addi r8, r8, %lo(.L.str.73)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB88_60:
	stb r14+%lo(err_quiet), r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	beq r3, r0, .LBB88_64
.LBB88_61:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.LBB88_62:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.47)
	addi r4, r4, %lo(.L.str.47)
.LBB88_63:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB88_64:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
.LBB88_65:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB88_61
.LBB88_66:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB88_65
.LBB88_67:
	add r1, r18, r24
	ldw r4, r1+-4
	ldw r3, r1+0
	jalr lr, r4, 0
	jal r0, .LBB88_25
.Lfunc_end88:
	.size	interrupt, .Lfunc_end88-interrupt
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI88_0,@object
.LJTI88_0:
	.word	.LBB88_31
	.word	.LBB88_44
	.word	.LBB88_44
	.word	.LBB88_57
	.word	.LBB88_52
	.word	.LBB88_57
	.size	.LJTI88_0, 24
                                        # -- End function
	.text
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 172
	jalr r0, r31, 0
.Lfunc_end89:
	.size	pli_iocond, .Lfunc_end89-pli_iocond
                                        # -- End function
	.globl	pli_onfile                      # -- Begin function pli_onfile
	.p2align	2
	.type	pli_onfile,@function
pli_onfile:                             # @pli_onfile
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	lui r1, %hi(on_n)
	ldw r4, r1+%lo(on_n)
	addi r1, r0, 1
	blt r4, r1, .LBB90_6
.LBB90_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 40
	mul r5, r4, r5
	addi r12, r5, -4
	addi r4, r4, 1
	addi r5, r0, 2
.LBB90_2:
	add r6, r1, r12
	ldw r7, r6+-32
	beq r7, r5, .LBB90_4
.LBB90_3:
	addi r12, r12, -40
	addi r4, r4, -1
	bge r4, r5, .LBB90_2
	jal r0, .LBB90_6
.LBB90_4:
	ldw r1, r6+0
	beq r1, r0, .LBB90_6
.LBB90_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB90_7
.LBB90_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
.LBB90_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end90:
	.size	pli_onfile, .Lfunc_end90-pli_onfile
                                        # -- End function
	.globl	pli_signal                      # -- Begin function pli_signal
	.p2align	2
	.type	pli_signal,@function
pli_signal:                             # @pli_signal
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r6, r5, r0
	add r5, r4, r0
	addi r1, r0, 11
	blt r3, r1, .LBB91_8
.LBB91_1:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB91_3
	jal r0, .LBB91_14
.LBB91_2:
	ldw r1, r1+180
	beq r1, r0, .LBB91_8
.LBB91_3:
	addi r4, r1, 172
	bgtu r4, r3, .LBB91_2
.LBB91_4:
	addi r7, r1, 179
	bleu r7, r3, .LBB91_2
.LBB91_5:
	sub r1, r3, r4
	slli r1, r1, 2
	lui r4, %hi(pli_signal.iocodes)
	addi r4, r4, %lo(pli_signal.iocodes)
	add r1, r1, r4
	ldw r4, r1+0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB91_18
.LBB91_6:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB91_7:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB91_7
	jal r0, .LBB91_18
.LBB91_8:
	addi r1, r0, 1
	bne r3, r1, .LBB91_12
.LBB91_9:
	lui r8, %hi(.L.str.4)
	addi r8, r8, %lo(.L.str.4)
	addi r3, r0, 1
	addi r4, r0, 600
	add r7, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB91_18
.LBB91_10:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB91_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB91_11
	jal r0, .LBB91_18
.LBB91_12:
	addi r1, r3, -1
	addi r4, r0, 9
	bgtu r1, r4, .LBB91_14
.LBB91_13:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
	jal r0, .LBB91_15
.LBB91_14:
	addi r4, r0, 500
.LBB91_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB91_18
.LBB91_16:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB91_17:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB91_17
.LBB91_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end91:
	.size	pli_signal, .Lfunc_end91-pli_signal
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI92_0,@object
.LCPI92_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI92_0, 16
	.text
	.globl	pli_fltchk
	.p2align	2
	.type	pli_fltchk,@function
pli_fltchk:                             # @pli_fltchk
# %bb.0:
	addi sp, sp, -64
	stw sp+0, lr
	stw sp+60, r11
	stw sp+56, r12
	stw sp+52, r13
	stw sp+48, r14
	stw sp+44, r15
	stw sp+40, r16
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	beq r4, r0, .LBB92_2
.LBB92_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB92_3
.LBB92_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB92_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB92_11
.LBB92_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI92_0)
	addi r3, r3, %lo(.LCPI92_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB92_11
.LBB92_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB92_11
.LBB92_6:
	addi r3, r0, 5
	addi r4, r0, 330
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB92_9
.LBB92_7:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB92_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB92_8
.LBB92_9:
	beq r12, r0, .LBB92_14
.LBB92_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB92_15
.LBB92_11:
	addi r3, r0, 3
	addi r4, r0, 300
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB92_16
.LBB92_12:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB92_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB92_13
	jal r0, .LBB92_16
.LBB92_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB92_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB92_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_fltchk, .Lfunc_end92-pli_fltchk
                                        # -- End function
	.globl	pli_size_dec                    # -- Begin function pli_size_dec
	.p2align	2
	.type	pli_size_dec,@function
pli_size_dec:                           # @pli_size_dec
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	stw sp+112, r14
	andi r7, r4, 255
	srli r8, r7, 1
	srli r1, r4, 8
	andi r1, r1, 255
	stw sp+28, r1
	add r4, r3, r8
	ldbu r9, r4+0
	andi r4, r9, 15
	addi r10, r0, 13
	seq r10, r4, r10
	addi lr, r0, 11
	seq r4, r4, lr
	or  r4, r10, r4
	stw sp+20, r4
	addi r4, sp, 20
	srli r9, r9, 4
	stb sp+32, r9
	beq r8, r0, .LBB93_4
.LBB93_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB93_2:
	add lr, r8, r0
	addi r8, r8, -1
	add r11, r3, lr
	ldbu r11, r11+0
	andi r12, r11, 15
	addi r13, sp, 20
	add r13, r13, r9
	stb r13+13, r12
	srli r11, r11, 4
	stb r13+14, r11
	addi r9, r9, 2
	bgtu lr, r10, .LBB93_2
.LBB93_3:
	addi r3, r9, 1
	jal r0, .LBB93_5
.LBB93_4:
	addi r3, r0, 1
.LBB93_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB93_12
.LBB93_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB93_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB93_7
.LBB93_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB93_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB93_11
.LBB93_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB93_9
	jal r0, .LBB93_12
.LBB93_11:
	add r3, r8, r0
.LBB93_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB93_16
.LBB93_13:
	addi r3, r0, 4
	addi r4, r0, 340
	add r5, r6, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB93_16
.LBB93_14:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB93_15:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB93_15
.LBB93_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end93:
	.size	pli_size_dec, .Lfunc_end93-pli_size_dec
                                        # -- End function
	.globl	pli_size_int                    # -- Begin function pli_size_int
	.p2align	2
	.type	pli_size_int,@function
pli_size_int:                           # @pli_size_int
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	stw sp+112, r14
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r3, sp, 20
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	beq r13, r0, .LBB94_3
.LBB94_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB94_2:
	add r7, r3, r0
	mulhu r3, r3, r4
	srli r3, r3, 3
	mul r8, r3, r5
	sub r8, r7, r8
	ldw r9, sp+24
	addi r10, r9, 1
	stw sp+24, r10
	add r9, r1, r9
	stb r9+0, r8
	bgtu r7, r6, .LBB94_2
.LBB94_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB94_7
.LBB94_4:
	addi r3, r0, 4
	addi r4, r0, 340
	add r5, r11, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB94_7
.LBB94_5:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB94_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB94_6
.LBB94_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end94:
	.size	pli_size_int, .Lfunc_end94-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB95_4
.LBB95_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 40
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -36
	addi r3, r3, 1
	addi r4, r0, 2
.LBB95_2:
	ldw r5, r1+0
	beq r5, r4, .LBB95_5
.LBB95_3:
	addi r1, r1, -40
	addi r3, r3, -1
	bge r3, r4, .LBB95_2
.LBB95_4:
	add r1, r0, r0
	jal r0, .LBB95_6
.LBB95_5:
	ldw r1, r1+12
.LBB95_6:
	jalr r0, r31, 0
.Lfunc_end95:
	.size	pli_oncode, .Lfunc_end95-pli_oncode
                                        # -- End function
	.globl	pli_onsource                    # -- Begin function pli_onsource
	.p2align	2
	.type	pli_onsource,@function
pli_onsource:                           # @pli_onsource
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	addi r4, r0, 1
	blt r5, r4, .LBB96_6
.LBB96_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 40
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -12
	addi r5, r5, 1
	addi r6, r0, 2
.LBB96_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB96_4
.LBB96_3:
	addi r4, r4, -40
	addi r5, r5, -1
	bge r5, r6, .LBB96_2
	jal r0, .LBB96_6
.LBB96_4:
	ldw r5, r4+0
	beq r5, r0, .LBB96_6
.LBB96_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB96_7
.LBB96_6:
	add r4, r0, r0
.LBB96_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end96:
	.size	pli_onsource, .Lfunc_end96-pli_onsource
                                        # -- End function
	.globl	pli_onsource_set                # -- Begin function pli_onsource_set
	.p2align	2
	.type	pli_onsource_set,@function
pli_onsource_set:                       # @pli_onsource_set
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r12, %hi(on_n)
	ldw r7, r12+%lo(on_n)
	lui r13, %hi(on_st)
	addi r6, r0, 1
	addi r14, r0, 40
	blt r7, r6, .LBB97_10
.LBB97_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -12
	addi r7, r7, 1
	addi r8, r0, 2
.LBB97_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB97_4
.LBB97_3:
	addi r1, r1, -40
	addi r7, r7, -1
	bge r7, r8, .LBB97_2
	jal r0, .LBB97_10
.LBB97_4:
	ldw r7, r1+0
	beq r7, r0, .LBB97_10
.LBB97_5:
	ldw r5, r1+4
	blt r5, r6, .LBB97_12
.LBB97_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB97_8
.LBB97_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB97_12
.LBB97_8:
	add r7, r5, r0
	bge r6, r4, .LBB97_7
.LBB97_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB97_7
.LBB97_10:
	lui r7, %hi(.L.str.25)
	addi r7, r7, %lo(.L.str.25)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB97_12
.LBB97_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB97_11
.LBB97_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_onsource_set, .Lfunc_end97-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r3, %hi(pli_sysprint+80)
	addi r3, r3, %lo(pli_sysprint+80)
	jal r31, strcpy
	lui r4, %hi(.L.str.27)
	addi r4, r4, %lo(.L.str.27)
	lui r3, %hi(pli_sysin+80)
	addi r3, r3, %lo(pli_sysin+80)
	jal r31, strcpy
	lui r1, %hi(pli_files)
	ldw r3, r1+%lo(pli_files)
	beq r3, r0, .LBB98_4
.LBB98_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB98_5
.LBB98_2:
	ldw r5, r5+180
	beq r5, r0, .LBB98_4
.LBB98_3:
	bne r5, r4, .LBB98_2
	jal r0, .LBB98_5
.LBB98_4:
	lui r4, %hi(pli_sysin+180)
	stw r4+%lo(pli_sysin+180), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB98_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB98_9
.LBB98_6:
	ldw r5, r5+180
	beq r5, r0, .LBB98_8
.LBB98_7:
	bne r5, r4, .LBB98_6
	jal r0, .LBB98_9
.LBB98_8:
	lui r5, %hi(pli_sysprint+180)
	stw r5+%lo(pli_sysprint+180), r3
	stw r1+%lo(pli_files), r4
.LBB98_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end98:
	.size	pli_start, .Lfunc_end98-pli_start
                                        # -- End function
	.globl	pli_finish                      # -- Begin function pli_finish
	.p2align	2
	.type	pli_finish,@function
pli_finish:                             # @pli_finish
# %bb.0:
	jal r0, end_line
.Lfunc_end99:
	.size	pli_finish, .Lfunc_end99-pli_finish
                                        # -- End function
	.p2align	2                               # -- Begin function end_line
	.type	end_line,@function
end_line:                               # @end_line
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	stw sp+68, r13
	stw sp+64, r14
	stw sp+60, r15
	stw sp+56, r16
	stw sp+52, r17
	stw sp+48, r18
	stw sp+44, r19
	stw sp+40, r20
	stw sp+36, r21
	stw sp+32, r22
	stw sp+28, r23
	stw sp+24, r24
	stw sp+20, r25
	lui r1, %hi(pli_files)
	ldw r16, r1+%lo(pli_files)
	lui r17, %hi(stdout)
	beq r16, r0, .LBB100_20
.LBB100_1:
	addi r18, r0, 9
	addi r19, r0, 1
	addi r20, r0, 2
	addi r11, r0, 10
	lui r21, %hi(io_line)
	lui r12, %hi(.L.str.46)
	addi r12, r12, %lo(.L.str.46)
	addi r13, r0, 8
	addi r14, r0, 1002
	lui r22, %hi(on_n)
	lui r23, %hi(on_st)
	addi r24, r0, 40
	lui r25, %hi(stdin)
	jal r0, .LBB100_5
.LBB100_2:
	add r3, r1, r0
	jal r31, fclose
.LBB100_3:
	stw r16+76, r0
	stw r16+64, r0
.LBB100_4:
	ldw r16, r16+180
	beq r16, r0, .LBB100_20
.LBB100_5:
	ldw r1, r16+64
	beq r1, r0, .LBB100_4
.LBB100_6:
	ldw r1, r16+72
	andi r1, r1, 9
	bne r1, r18, .LBB100_13
.LBB100_7:
	ldw r1, r16+0
	blt r1, r19, .LBB100_13
.LBB100_8:
	ldw r1, r16+148
	bne r1, r20, .LBB100_11
.LBB100_9:
	ldw r1, r16+156
	ldw r3, r16+160
	bge r1, r3, .LBB100_18
.LBB100_10:
	ldw r3, r16+152
	addi r4, r1, 1
	stw r16+156, r4
	add r1, r3, r1
	stb r1+0, r11
	jal r0, .LBB100_12
.LBB100_11:
	ldw r4, r16+76
	add r3, r11, r0
	jal r31, putc
.LBB100_12:
	stw r16+0, r0
	ldw r1, r16+4
	addi r1, r1, 1
	stw r16+4, r1
.LBB100_13:
	ldw r1, r16+76
	ldw r3, r17+%lo(stdout)
	beq r1, r0, .LBB100_16
.LBB100_14:
	beq r1, r3, .LBB100_16
.LBB100_15:
	ldw r4, r25+%lo(stdin)
	bne r1, r4, .LBB100_2
.LBB100_16:
	bne r1, r3, .LBB100_3
.LBB100_17:
	jal r31, fflush
	jal r0, .LBB100_3
.LBB100_18:
	ldw r5, r21+%lo(io_line)
	add r3, r13, r0
	add r4, r14, r0
	add r6, r0, r0
	add r7, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r15, r1, r0
	ldw r1, r22+%lo(on_n)
	ble r1, r15, .LBB100_12
.LBB100_19:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r22+%lo(on_n)
	bgt r1, r15, .LBB100_19
	jal r0, .LBB100_12
.LBB100_20:
	ldw r3, r17+%lo(stdout)
	ldw r25, sp+20
	ldw r24, sp+24
	ldw r23, sp+28
	ldw r22, sp+32
	ldw r21, sp+36
	ldw r20, sp+40
	ldw r19, sp+44
	ldw r18, sp+48
	ldw r17, sp+52
	ldw r16, sp+56
	ldw r15, sp+60
	ldw r14, sp+64
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jal r0, fflush
.Lfunc_end100:
	.size	end_line, .Lfunc_end100-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB101_5
.LBB101_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	addi r3, r0, 1
	stb r1+%lo(finishing), r3
	addi r3, r0, 9
	addi r4, r0, 4
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB101_4
.LBB101_2:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB101_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB101_3
.LBB101_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB101_5:
	jalr r0, r31, 0
.Lfunc_end101:
	.size	pli_end_main, .Lfunc_end101-pli_end_main
                                        # -- End function
	.globl	pli_stop                        # -- Begin function pli_stop
	.p2align	2
	.type	pli_stop,@function
pli_stop:                               # @pli_stop
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB102_4
.LBB102_1:
	addi r3, r0, 1
	stb r1+%lo(finishing), r3
	addi r3, r0, 9
	addi r4, r0, 4
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB102_4
.LBB102_2:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB102_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB102_3
.LBB102_4:
	jal r31, end_line
	add r3, r0, r0
	jal r31, exit
.Lfunc_end102:
	.size	pli_stop, .Lfunc_end102-pli_stop
                                        # -- End function
	.globl	pli_alloc                       # -- Begin function pli_alloc
	.p2align	2
	.type	pli_alloc,@function
pli_alloc:                              # @pli_alloc
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r12, r4, r0
	addi r1, r0, 1
	sgt r1, r3, r1
	sub r1, r0, r1
	xori r3, r3, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	add r11, r1, r0
	bne r1, r0, .LBB103_4
.LBB103_1:
	lui r7, %hi(.L.str.28)
	addi r7, r7, %lo(.L.str.28)
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB103_4
.LBB103_2:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB103_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB103_3
.LBB103_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end103:
	.size	pli_alloc, .Lfunc_end103-pli_alloc
                                        # -- End function
	.globl	pli_free                        # -- Begin function pli_free
	.p2align	2
	.type	pli_free,@function
pli_free:                               # @pli_free
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r3, r0
	bne r3, r0, .LBB104_4
.LBB104_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.29)
	addi r7, r7, %lo(.L.str.29)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB104_4
.LBB104_2:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB104_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB104_3
.LBB104_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end104:
	.size	pli_free, .Lfunc_end104-pli_free
                                        # -- End function
	.globl	pli_area_alloc                  # -- Begin function pli_area_alloc
	.p2align	2
	.type	pli_area_alloc,@function
pli_area_alloc:                         # @pli_area_alloc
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
	add r11, r3, r0
	addi r1, r0, 1
	sgt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xori r17, r1, 1
	ldw r1, r11+4
	addi r1, r1, 3
	addi r18, r0, -4
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB105_5
.LBB105_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.30)
	addi r13, r13, %lo(.L.str.30)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 40
	jal r0, .LBB105_3
.LBB105_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB105_5
.LBB105_3:
	add r3, r14, r0
	add r4, r15, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r13, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r16, r1, r0
	ldw r1, r19+%lo(on_n)
	ble r1, r16, .LBB105_2
.LBB105_4:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r16, .LBB105_4
	jal r0, .LBB105_2
.LBB105_5:
	stw r11+4, r3
	add r1, r11, r1
	addi r1, r1, 8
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
.Lfunc_end105:
	.size	pli_area_alloc, .Lfunc_end105-pli_area_alloc
                                        # -- End function
	.globl	pli_area_free                   # -- Begin function pli_area_free
	.p2align	2
	.type	pli_area_free,@function
pli_area_free:                          # @pli_area_free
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
	add r12, r5, r0
	add r11, r3, r0
	sub r1, r4, r3
	addi r14, r1, -8
	blt r14, r0, .LBB106_2
.LBB106_1:
	ldw r1, r11+0
	blt r14, r1, .LBB106_5
.LBB106_2:
	lui r7, %hi(.L.str.31)
	addi r7, r7, %lo(.L.str.31)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r6, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r13, .LBB106_5
.LBB106_3:
	lui r16, %hi(on_st)
	addi r17, r0, 40
.LBB106_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r13, .LBB106_4
.LBB106_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB106_7
.LBB106_6:
	stw r11+4, r14
.LBB106_7:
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
.Lfunc_end106:
	.size	pli_area_free, .Lfunc_end106-pli_area_free
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end107:
	.size	pli_area_init, .Lfunc_end107-pli_area_init
                                        # -- End function
	.globl	pli_area_copy                   # -- Begin function pli_area_copy
	.p2align	2
	.type	pli_area_copy,@function
pli_area_copy:                          # @pli_area_copy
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
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	ldw r5, r4+4
	ldw r1, r3+0
	ble r5, r1, .LBB108_5
.LBB108_1:
	lui r14, %hi(.L.str.32)
	addi r14, r14, %lo(.L.str.32)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 40
	jal r0, .LBB108_3
.LBB108_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB108_5
.LBB108_3:
	add r3, r15, r0
	add r4, r16, r0
	add r5, r13, r0
	add r6, r0, r0
	add r7, r14, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r17, r1, r0
	ldw r1, r18+%lo(on_n)
	ble r1, r17, .LBB108_2
.LBB108_4:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r17, .LBB108_4
	jal r0, .LBB108_2
.LBB108_5:
	addi r3, r11, 8
	addi r4, r12, 8
	jal r31, memmove
	ldw r1, r12+4
	stw r11+4, r1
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
.Lfunc_end108:
	.size	pli_area_copy, .Lfunc_end108-pli_area_copy
                                        # -- End function
	.globl	pli_select_error                # -- Begin function pli_select_error
	.p2align	2
	.type	pli_select_error,@function
pli_select_error:                       # @pli_select_error
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r3, r0
	lui r7, %hi(.L.str.33)
	addi r7, r7, %lo(.L.str.33)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB109_3
.LBB109_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB109_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB109_2
.LBB109_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_select_error, .Lfunc_end109-pli_select_error
                                        # -- End function
	.globl	pli_no_return                   # -- Begin function pli_no_return
	.p2align	2
	.type	pli_no_return,@function
pli_no_return:                          # @pli_no_return
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r3, r0
	lui r7, %hi(.L.str.34)
	addi r7, r7, %lo(.L.str.34)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB110_3
.LBB110_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB110_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB110_2
.LBB110_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_no_return, .Lfunc_end110-pli_no_return
                                        # -- End function
	.p2align	2                               # -- Begin function open_dataset
	.type	open_dataset,@function
open_dataset:                           # @open_dataset
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	stw sp+92, r11
	stw sp+88, r12
	stw sp+84, r13
	add r12, r4, r0
	add r11, r3, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB111_3
.LBB111_1:
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r11, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB111_3
.LBB111_2:
	ldbu r3, r1+0
	addi r4, r0, 0
	seq r3, r3, r4
	xor r4, r11, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r11, r1, r3
.LBB111_3:
	andi r3, r12, 2
	andi r1, r12, 4
	bne r3, r0, .LBB111_5
.LBB111_4:
	addi r3, r0, 0
	seq r1, r1, r3
	lui r3, %hi(.L.str.39)
	addi r3, r3, %lo(.L.str.39)
	lui r4, %hi(.L.str.40)
	addi r4, r4, %lo(.L.str.40)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	jal r0, .LBB111_6
.LBB111_5:
	addi r3, r0, 0
	seq r1, r1, r3
	andi r4, r12, 16
	seq r3, r4, r3
	lui r4, %hi(.L.str.37)
	addi r4, r4, %lo(.L.str.37)
	lui r5, %hi(.L.str.38)
	addi r5, r5, %lo(.L.str.38)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r4, r4, r1
.LBB111_6:
	add r3, r11, r0
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end111:
	.size	open_dataset, .Lfunc_end111-open_dataset
                                        # -- End function
	.p2align	2                               # -- Begin function mag_divmod
	.type	mag_divmod,@function
mag_divmod:                             # @mag_divmod
# %bb.0:
	addi sp, sp, -272
	stw sp+0, lr
	stw sp+268, r11
	stw sp+264, r12
	stw sp+260, r13
	stw sp+256, r14
	stw sp+252, r15
	stw sp+248, r16
	stw sp+244, r17
	stw sp+240, r18
	stw sp+236, r19
	stw sp+232, r20
	stw sp+228, r21
	stw sp+224, r22
	stw sp+220, r23
	stw sp+216, r24
	stw sp+212, r25
	add r11, r4, r0
	add r12, r3, r0
	stw sp+124, r0
	stw sp+120, r0
	stw sp+128, r0
	ldw r14, r5+4
	stw r3+4, r14
	stw r3+0, r0
	stw r3+8, r0
	addi r15, r0, 1
	addi r1, sp, 120
	blt r14, r15, .LBB112_38
.LBB112_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB112_3
.LBB112_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB112_34
.LBB112_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB112_6
.LBB112_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB112_4
.LBB112_5:
	ldw r1, sp+124
	jal r0, .LBB112_7
.LBB112_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB112_15
.LBB112_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB112_12
.LBB112_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB112_11
.LBB112_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB112_8
.LBB112_10:
	addi r1, r3, 1
	jal r0, .LBB112_14
.LBB112_11:
	addi r1, r1, 1
	jal r0, .LBB112_15
.LBB112_12:
	add r1, r3, r0
	bne r3, r0, .LBB112_15
.LBB112_13:
	add r1, r0, r0
.LBB112_14:
	stw sp+120, r0
.LBB112_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB112_18
.LBB112_16:
	stw sp+28, r0
.LBB112_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB112_18:
	bne r1, r23, .LBB112_22
.LBB112_19:
	add r3, r24, r0
	blt r23, r15, .LBB112_24
.LBB112_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB112_23
.LBB112_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB112_20
	jal r0, .LBB112_24
.LBB112_22:
	bge r1, r23, .LBB112_24
	jal r0, .LBB112_2
.LBB112_23:
	bltu r4, r5, .LBB112_2
.LBB112_24:
	blt r1, r15, .LBB112_33
.LBB112_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB112_28
.LBB112_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB112_27:
	add r6, r17, r3
	ldbu r6, r6+0
	add r4, r4, r5
	sub r5, r6, r4
	addi r4, r0, 0
	slt r6, r5, r4
	srli r4, r5, 31
	addi r7, r5, 10
	xor r7, r7, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r5, r5, r6
	add r6, r19, r3
	stb r6+0, r5
	addi r3, r3, 1
	beq r1, r3, .LBB112_30
.LBB112_28:
	blt r3, r23, .LBB112_26
.LBB112_29:
	add r5, r0, r0
	jal r0, .LBB112_27
.LBB112_30:
	stw sp+32, r1
.LBB112_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB112_17
.LBB112_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB112_31
	jal r0, .LBB112_16
.LBB112_33:
	stw sp+32, r1
	bne r1, r0, .LBB112_17
	jal r0, .LBB112_16
.LBB112_34:
	ldw r14, r12+4
	blt r14, r15, .LBB112_38
.LBB112_35:
	addi r1, r12, 11
.LBB112_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB112_40
.LBB112_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB112_36
	jal r0, .LBB112_39
.LBB112_38:
	bne r14, r0, .LBB112_40
.LBB112_39:
	stw r12+0, r0
.LBB112_40:
	addi r4, sp, 120
	addi r5, r0, 92
	add r3, r11, r0
	jal r31, memcpy
	ldw r25, sp+212
	ldw r24, sp+216
	ldw r23, sp+220
	ldw r22, sp+224
	ldw r21, sp+228
	ldw r20, sp+232
	ldw r19, sp+236
	ldw r18, sp+240
	ldw r17, sp+244
	ldw r16, sp+248
	ldw r15, sp+252
	ldw r14, sp+256
	ldw r13, sp+260
	ldw r12, sp+264
	ldw r11, sp+268
	ldw lr, sp+0
	addi sp, sp, 272
	jalr r0, r31, 0
.Lfunc_end112:
	.size	mag_divmod, .Lfunc_end112-mag_divmod
                                        # -- End function
	.p2align	2                               # -- Begin function comment
	.type	comment,@function
comment:                                # @comment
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
	add r14, r8, r0
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r12, r4, r0
	add r16, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r17, %hi(stderr)
	blt r1, r3, .LBB113_2
.LBB113_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB113_2:
	addi r1, r0, 11
	blt r16, r1, .LBB113_8
.LBB113_3:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB113_5
	jal r0, .LBB113_9
.LBB113_4:
	ldw r1, r1+180
	beq r1, r0, .LBB113_8
.LBB113_5:
	addi r3, r1, 172
	bgtu r3, r16, .LBB113_4
.LBB113_6:
	addi r4, r1, 179
	bleu r4, r16, .LBB113_4
.LBB113_7:
	sub r4, r16, r3
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 80
	lui r4, %hi(.L.str.51)
	addi r4, r4, %lo(.L.str.51)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB113_12
	jal r0, .LBB113_13
.LBB113_8:
	addi r1, r16, -11
	addi r3, r0, -11
	bgtu r1, r3, .LBB113_10
.LBB113_9:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	jal r0, .LBB113_11
.LBB113_10:
	ldw r3, r17+%lo(stderr)
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.55)
	addi r4, r4, %lo(.L.str.55)
.LBB113_11:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB113_13
.LBB113_12:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.52)
	addi r4, r4, %lo(.L.str.52)
	add r5, r11, r0
	jal r31, fprintf
.LBB113_13:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, fputc
.Lfunc_end113:
	.size	comment, .Lfunc_end113-comment
                                        # -- End function
	.type	pli_sysprint,@object            # @pli_sysprint
	.data
	.globl	pli_sysprint
	.p2align	2, 0x0
pli_sysprint:
	.word	0                               # 0x0
	.word	1                               # 0x1
	.word	1                               # 0x1
	.word	120                             # 0x78
	.word	60                              # 0x3c
	.word	1                               # 0x1
	.word	6                               # 0x6
	.word	1                               # 0x1
	.word	25                              # 0x19
	.word	49                              # 0x31
	.word	73                              # 0x49
	.word	97                              # 0x61
	.word	121                             # 0x79
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	1                               # 0x1
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.zero	32
	.word	0
	.word	0                               # 0x0
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.zero	8
	.zero	8
	.word	0
	.size	pli_sysprint, 184

	.type	.L.str,@object                  # @.str
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str:
	.asciz	"pli: no storage for a file\n"
	.size	.L.str, 28

	.type	io_line,@object                 # @io_line
	.local	io_line
	.comm	io_line,4,4
	.type	.L.str.1,@object                # @.str.1
.L.str.1:
	.asciz	"the file cannot be opened"
	.size	.L.str.1, 26

	.type	io_cur,@object                  # @io_cur
	.local	io_cur
	.comm	io_cur,4,4
	.type	.L.str.2,@object                # @.str.2
.L.str.2:
	.asciz	"PAGENO of a file not open for PRINT"
	.size	.L.str.2, 36

	.type	.L.str.3,@object                # @.str.3
.L.str.3:
	.asciz	"LINENO of a file not open for PRINT"
	.size	.L.str.3, 36

	.type	.L.str.4,@object                # @.str.4
.L.str.4:
	.zero	1
	.size	.L.str.4, 1

	.type	tokb,@object                    # @tokb
	.local	tokb
	.comm	tokb,4,4
	.type	.L.str.5,@object                # @.str.5
.L.str.5:
	.asciz	"the end of the data inside a quoted string"
	.size	.L.str.5, 43

	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"pli: no storage for input\n"
	.size	.L.str.6, 27

	.type	.L.str.7,@object                # @.str.7
.L.str.7:
	.asciz	"a bit string with a digit its radix lacks"
	.size	.L.str.7, 42

	.type	sfile_in,@object                # @sfile_in
	.local	sfile_in
	.comm	sfile_in,184,4
	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.8, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,184,4
	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"%.*f"
	.size	.L.str.9, 5

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"%.20e"
	.size	.L.str.10, 6

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"SQRT of a negative value"
	.size	.L.str.11, 25

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	"LOG of a value not positive"
	.size	.L.str.12, 28

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.13, 29

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.14, 30

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.15, 21

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.16, 21

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.17, 22

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"ATAN(0,0)"
	.size	.L.str.18, 10

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"ATAND(0,0)"
	.size	.L.str.19, 11

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.20, 56

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"zero to a power not positive (G 9.4.2.15)"
	.size	.L.str.21, 42

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"%.*e"
	.size	.L.str.22, 5

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"COPY with a negative count"
	.size	.L.str.23, 27

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.24, 29

	.type	on_serial,@object               # @on_serial
	.local	on_serial
	.comm	on_serial,4,4
	.type	on_n,@object                    # @on_n
	.local	on_n
	.comm	on_n,4,4
	.type	on_st,@object                   # @on_st
	.local	on_st
	.comm	on_st,4,4
	.type	pli_signal.codes,@object        # @pli_signal.codes
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
pli_signal.codes:
	.word	500                             # 0x1f4
	.word	600                             # 0x258
	.word	310                             # 0x136
	.word	300                             # 0x12c
	.word	340                             # 0x154
	.word	330                             # 0x14a
	.word	320                             # 0x140
	.word	362                             # 0x16a
	.word	9                               # 0x9
	.word	4                               # 0x4
	.word	454                             # 0x1c6
	.size	pli_signal.codes, 44

	.type	pli_signal.iocodes,@object      # @pli_signal.iocodes
	.p2align	2, 0x0
pli_signal.iocodes:
	.word	70                              # 0x46
	.word	90                              # 0x5a
	.word	80                              # 0x50
	.word	40                              # 0x28
	.word	50                              # 0x32
	.word	20                              # 0x14
	.word	91                              # 0x5b
	.size	pli_signal.iocodes, 28

	.type	.L.str.25,@object               # @.str.25
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.25:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.25, 52

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"SYSPRINT"
	.size	.L.str.26, 9

	.type	pli_sysin,@object               # @pli_sysin
	.bss
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	184
	.size	pli_sysin, 184

	.type	.L.str.27,@object               # @.str.27
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.27:
	.asciz	"SYSIN"
	.size	.L.str.27, 6

	.type	finishing,@object               # @finishing
	.local	finishing
	.comm	finishing,1,4
	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.28, 24

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"FREE of the null pointer"
	.size	.L.str.29, 25

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"the area is full"
	.size	.L.str.30, 17

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.31, 41

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"the target area is too small"
	.size	.L.str.32, 29

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.33, 54

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.34, 44

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"DD_"
	.size	.L.str.35, 4

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"rb"
	.size	.L.str.36, 3

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"r+b"
	.size	.L.str.37, 4

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"wb"
	.size	.L.str.38, 3

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"r"
	.size	.L.str.39, 2

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"w"
	.size	.L.str.40, 2

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.41, 41

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.42, 42

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.43, 41

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.44, 33

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.45, 17

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.46, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.47, 30

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.48, 30

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"SNAP"
	.size	.L.str.49, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.50, 43

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.51, 38

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.56
	.word	.L.str.57
	.word	.L.str.58
	.word	.L.str.59
	.word	.L.str.60
	.word	.L.str.61
	.word	.L.str.62
	.size	io_names, 28

	.type	.L.str.52,@object               # @.str.52
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.52:
	.asciz	": %s"
	.size	.L.str.52, 5

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.53, 45

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"?"
	.size	.L.str.54, 2

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.55, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.54
	.word	.L.str.63
	.word	.L.str.64
	.word	.L.str.65
	.word	.L.str.66
	.word	.L.str.67
	.word	.L.str.68
	.word	.L.str.69
	.word	.L.str.70
	.word	.L.str.71
	.word	.L.str.72
	.size	cond_names, 44

	.type	.L.str.56,@object               # @.str.56
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.56:
	.asciz	"ENDFILE"
	.size	.L.str.56, 8

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"ENDPAGE"
	.size	.L.str.57, 8

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.58, 14

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"TRANSMIT"
	.size	.L.str.59, 9

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"KEY"
	.size	.L.str.60, 4

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"RECORD"
	.size	.L.str.61, 7

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"BEGINPAGE"
	.size	.L.str.62, 10

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"CONVERSION"
	.size	.L.str.63, 11

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.64, 14

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"OVERFLOW"
	.size	.L.str.65, 9

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"SIZE"
	.size	.L.str.66, 5

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"UNDERFLOW"
	.size	.L.str.67, 10

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"ZERODIVIDE"
	.size	.L.str.68, 11

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"AREA"
	.size	.L.str.69, 5

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"ERROR"
	.size	.L.str.70, 6

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"FINISH"
	.size	.L.str.71, 7

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"STORAGE"
	.size	.L.str.72, 8

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"condition raised"
	.size	.L.str.73, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"a character string that is not a number"
	.size	.L.str.74, 40

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.75, 60

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
