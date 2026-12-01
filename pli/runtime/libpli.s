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
	lui r7, %hi(.L.str.50)
	addi r7, r7, %lo(.L.str.50)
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
	lui r3, %hi(.L.str.51)
	addi r3, r3, %lo(.L.str.51)
	lui r5, %hi(.L.str.52)
	addi r5, r5, %lo(.L.str.52)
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
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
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
	lui r15, %hi(.L.str.54)
	addi r15, r15, %lo(.L.str.54)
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
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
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
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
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
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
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
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r1, r0, 0
	sgt r1, r5, r1
	sub r1, r0, r1
	and r12, r5, r1
	ldw r1, r3+20
	beq r1, r0, .LBB29_7
.LBB29_1:
	ldw r4, r11+60
	add r3, r11, r0
	jal r31, tab
	addi r15, r0, 1
	stw r11+60, r15
	ldw r1, r11+0
	beq r1, r0, .LBB29_4
.LBB29_2:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r12, r1, .LBB29_4
.LBB29_3:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB29_4:
	blt r13, r15, .LBB29_6
.LBB29_5:
	ldbu r4, r14+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r14, r14, 1
	bne r13, r0, .LBB29_5
.LBB29_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB29_7:
	slli r1, r12, 1
	addi r3, r1, 3
	jal r31, malloc
	add r12, r1, r0
	addi r1, r0, 39
	stb r12+0, r1
	addi r15, r0, 1
	blt r13, r15, .LBB29_13
.LBB29_8:
	addi r15, r0, 1
	jal r0, .LBB29_11
.LBB29_9:
	addi r15, r15, 2
	add r3, r12, r3
	stb r3+0, r1
.LBB29_10:
	addi r13, r13, -1
	addi r14, r14, 1
	beq r13, r0, .LBB29_13
.LBB29_11:
	ldbu r4, r14+0
	addi r3, r15, 1
	add r5, r12, r15
	stb r5+0, r4
	beq r4, r1, .LBB29_9
.LBB29_12:
	add r15, r3, r0
	jal r0, .LBB29_10
.LBB29_13:
	add r3, r12, r15
	stb r3+0, r1
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB29_15
.LBB29_14:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB29_17
.LBB29_15:
	beq r4, r0, .LBB29_17
.LBB29_16:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB29_17:
	addi r1, r0, 1
	stw r11+60, r1
	ldw r1, r11+0
	beq r1, r0, .LBB29_20
.LBB29_18:
	ldw r3, r11+12
	sub r1, r3, r1
	blt r15, r1, .LBB29_20
.LBB29_19:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB29_20:
	blt r15, r0, .LBB29_23
.LBB29_21:
	addi r13, r15, 1
	add r14, r12, r0
.LBB29_22:
	ldbu r4, r14+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r14, r14, 1
	bne r13, r0, .LBB29_22
.LBB29_23:
	add r3, r12, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end29:
	.size	pli_put_char, .Lfunc_end29-pli_put_char
                                        # -- End function
	.globl	pli_put_bit1                    # -- Begin function pli_put_bit1
	.p2align	2
	.type	pli_put_bit1,@function
pli_put_bit1:                           # @pli_put_bit1
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+20
	ldw r4, r3+60
	beq r1, r0, .LBB30_2
.LBB30_1:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB30_4
.LBB30_2:
	beq r4, r0, .LBB30_4
.LBB30_3:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB30_4:
	addi r1, r0, 1
	stw r11+60, r1
	ldw r1, r11+0
	beq r1, r0, .LBB30_7
.LBB30_5:
	ldw r3, r11+12
	sub r1, r3, r1
	addi r3, r0, 3
	bgt r1, r3, .LBB30_7
.LBB30_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB30_7:
	addi r1, r0, 0
	seq r13, r12, r1
	addi r12, r0, 39
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	xori r4, r13, 49
	add r3, r11, r0
	jal r31, out_symbol
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r4, r0, 66
	add r3, r11, r0
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, out_symbol
.Lfunc_end30:
	.size	pli_put_bit1, .Lfunc_end30-pli_put_bit1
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
.Lfunc_end31:
	.size	pli_fix2char, .Lfunc_end31-pli_fix2char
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
.LBB32_1:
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
	bne r14, r0, .LBB32_1
.LBB32_2:
	addi r8, r9, -1
	bge r8, r7, .LBB32_6
.LBB32_3:
	add r10, r4, r9
	addi r1, r7, 1
	sub r9, r7, r9
	addi r9, r9, 1
	addi lr, r0, 48
.LBB32_4:
	stb r10+0, lr
	addi r9, r9, -1
	addi r10, r10, 1
	bne r9, r0, .LBB32_4
.LBB32_5:
	add r9, r1, r0
.LBB32_6:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB32_9
.LBB32_7:
	addi lr, r0, 32
	add r11, r3, r0
	add r12, r1, r0
.LBB32_8:
	stb r11+0, lr
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB32_8
.LBB32_9:
	blt r7, r10, .LBB32_13
.LBB32_10:
	addi r10, r3, 2
	add lr, r4, r0
	add r11, r7, r0
.LBB32_11:
	ldbu r12, lr+0
	add r13, r10, r6
	stb r13+0, r12
	addi r6, r6, -1
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB32_11
.LBB32_12:
	addi r10, r6, 1
	add r6, r3, r6
	addi lr, r0, 46
	stb r6+2, lr
	blt r7, r9, .LBB32_14
	jal r0, .LBB32_16
.LBB32_13:
	addi r10, r6, 2
	bge r7, r9, .LBB32_16
.LBB32_14:
	xor r6, r7, r8
	sgt r9, r7, r8
	sub r9, r0, r9
	and r6, r6, r9
	xor r6, r8, r6
	sub r6, r6, r7
	addi r6, r6, 1
	add r4, r4, r7
.LBB32_15:
	add r7, r10, r0
	ldbu r8, r4+0
	addi r10, r10, -1
	add r7, r3, r7
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB32_15
.LBB32_16:
	addi r4, r0, -1
	bgt r5, r4, .LBB32_19
.LBB32_17:
	blt r10, r0, .LBB32_19
.LBB32_18:
	add r3, r3, r10
	addi r4, r0, 45
	stb r3+0, r4
.LBB32_19:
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
.Lfunc_end32:
	.size	fix_chars, .Lfunc_end32-fix_chars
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
	stw sp+68, r13
	add r7, r6, r0
	add r6, r5, r0
	add r11, r3, r0
	srai r5, r4, 31
	addi r3, sp, 20
	jal r31, fix_chars
	add r12, r1, r0
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB33_2
.LBB33_1:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB33_4
.LBB33_2:
	beq r4, r0, .LBB33_4
.LBB33_3:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB33_4:
	addi r13, r0, 1
	stw r11+60, r13
	ldw r1, r11+0
	beq r1, r0, .LBB33_7
.LBB33_5:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r12, r1, .LBB33_7
.LBB33_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB33_7:
	blt r12, r13, .LBB33_10
.LBB33_8:
	addi r13, sp, 20
.LBB33_9:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB33_9
.LBB33_10:
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end33:
	.size	pli_put_fixed, .Lfunc_end33-pli_put_fixed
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
	beq lr, r0, .LBB34_4
.LBB34_1:
	addi r6, r6, -1
	addi r15, r0, 1
	add r14, r0, r0
.LBB34_2:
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
	bgtu r16, r15, .LBB34_2
.LBB34_3:
	addi r6, r14, 1
	jal r0, .LBB34_5
.LBB34_4:
	addi r6, r0, 1
.LBB34_5:
	addi r1, r1, 12
	xor lr, r6, r4
	slt r6, r6, r4
	sub r6, r0, r6
	and r6, lr, r6
	xor r14, r4, r6
	stw sp+1048, r14
	beq r4, r0, .LBB34_11
.LBB34_6:
	addi r4, r0, 9
	add r6, r1, r0
	add lr, r14, r0
.LBB34_7:
	ldbu r15, r6+0
	sgtu r16, r15, r4
	sub r16, r0, r16
	and r16, r15, r16
	xor r15, r15, r16
	stb r6+0, r15
	addi lr, lr, -1
	addi r6, r6, 1
	bne lr, r0, .LBB34_7
.LBB34_8:
	addi r4, sp, 1044
	addi r4, r4, 11
	addi r6, r0, 1
.LBB34_9:
	add lr, r14, r0
	add r14, r4, r14
	ldbu r14, r14+0
	bne r14, r0, .LBB34_12
.LBB34_10:
	addi r14, lr, -1
	stw sp+1048, r14
	bgtu lr, r6, .LBB34_9
.LBB34_11:
	stw sp+1044, r0
	add r17, r0, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB34_25
	jal r0, .LBB34_13
.LBB34_12:
	add r14, lr, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB34_25
.LBB34_13:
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
	beq lr, r0, .LBB34_17
.LBB34_14:
	addi r7, r8, -1
	addi r15, r0, 1
	add r8, r0, r0
.LBB34_15:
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
	bgtu r16, r15, .LBB34_15
.LBB34_16:
	addi r7, r8, 1
	jal r0, .LBB34_18
.LBB34_17:
	addi r7, r0, 1
.LBB34_18:
	xor r8, r7, r6
	slt r7, r7, r6
	sub r7, r0, r7
	and r7, r8, r7
	xor r7, r6, r7
	stw sp+956, r7
	beq r6, r0, .LBB34_24
.LBB34_19:
	addi r5, r5, 12
	addi r6, r0, 9
	add r8, r7, r0
.LBB34_20:
	ldbu lr, r5+0
	sgtu r15, lr, r6
	sub r15, r0, r15
	and r15, lr, r15
	xor lr, lr, r15
	stb r5+0, lr
	addi r8, r8, -1
	addi r5, r5, 1
	bne r8, r0, .LBB34_20
.LBB34_21:
	addi r5, sp, 952
	addi r5, r5, 11
	addi r6, r0, 1
.LBB34_22:
	add r8, r7, r0
	add r7, r5, r7
	ldbu r7, r7+0
	bne r7, r0, .LBB34_25
.LBB34_23:
	addi r7, r8, -1
	stw sp+956, r7
	bgtu r8, r6, .LBB34_22
.LBB34_24:
	stw sp+952, r0
	add r4, r0, r0
.LBB34_25:
	addi r5, r0, 12
	bgtu r3, r5, .LBB34_107
.LBB34_26:
	slli r5, r3, 2
	lui r6, %hi(.LJTI34_0)
	addi r6, r6, %lo(.LJTI34_0)
	add r5, r6, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB34_27:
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
	bne r1, r3, .LBB34_99
.LBB34_28:
	addi r4, sp, 2047
	addi r3, r4, 297
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_83
.LBB34_29:
	addi r4, r0, 1
	blt r3, r4, .LBB34_33
.LBB34_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_31:
	addi r6, sp, 2047
	addi r5, r6, 297
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_96
.LBB34_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_31
.LBB34_33:
	add r3, r0, r0
	jal r0, .LBB34_98
.LBB34_34:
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
	bne r1, r0, .LBB34_38
.LBB34_35:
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
	ble r1, r13, .LBB34_38
.LBB34_36:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB34_37:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB34_37
.LBB34_38:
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
	blt r4, r3, .LBB34_41
.LBB34_39:
	ldw r3, sp+1872
	beq r3, r1, .LBB34_41
.LBB34_40:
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
.LBB34_41:
	addi r3, sp, 1968
	addi r1, sp, 2047
	addi r4, r1, 201
	jal r0, .LBB34_108
.LBB34_42:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	add r15, r9, r0
	jal r31, memcpy
	ldw r1, sp+1976
	ble r1, r15, .LBB34_109
.LBB34_43:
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
	jal r0, .LBB34_109
.LBB34_44:
	ldw r7, sp+956
	add r6, r7, r14
	xori r3, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r3, r3, r5
	xori r5, r3, 80
	addi r3, r0, 1
	blt r6, r3, .LBB34_47
.LBB34_45:
	addi r8, sp, 1136
	add r9, r5, r0
.LBB34_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB34_46
.LBB34_47:
	blt r14, r3, .LBB34_54
.LBB34_48:
	addi r8, sp, 952
	blt r7, r3, .LBB34_54
.LBB34_49:
	addi r8, r8, 12
	addi r9, sp, 1136
	add r10, r0, r0
	jal r0, .LBB34_51
.LBB34_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r14, .LBB34_54
.LBB34_51:
	add lr, r1, r10
	add r15, r9, r0
	add r16, r0, r0
.LBB34_52:
	add r18, r10, r16
	bge r18, r5, .LBB34_50
.LBB34_53:
	ldbu r18, lr+0
	add r19, r8, r16
	ldbu r19, r19+0
	mul r18, r19, r18
	ldw r19, r15+0
	add r18, r18, r19
	stw r15+0, r18
	addi r16, r16, 1
	addi r15, r15, 4
	bne r7, r16, .LBB34_52
	jal r0, .LBB34_50
.LBB34_54:
	blt r6, r3, .LBB34_90
.LBB34_55:
	addi r1, sp, 1136
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB34_57
.LBB34_56:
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
	beq r5, r9, .LBB34_84
.LBB34_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB34_56
.LBB34_58:
	srli r14, lr, 31
	srai r15, lr, 2
	add r14, r15, r14
	ldw r15, r1+0
	add r14, r15, r14
	stw r1+0, r14
	jal r0, .LBB34_56
.LBB34_59:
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
	bne r1, r0, .LBB34_63
.LBB34_60:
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
	ble r1, r13, .LBB34_63
.LBB34_61:
	lui r15, %hi(on_st)
	addi r17, r0, 40
.LBB34_62:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB34_62
.LBB34_63:
	addi r3, sp, 2047
	ldw r1, r3+209
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+113
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+113, r0
	stw r1+209, r0
	blt r4, r0, .LBB34_92
.LBB34_64:
	addi r3, r1, 105
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+113, r0
	jal r0, .LBB34_93
.LBB34_65:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r17, r1
	sgt r1, r14, r1
	and r1, r3, r1
	stw sp+1968, r1
	jal r0, .LBB34_109
.LBB34_66:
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
	jal r0, .LBB34_102
.LBB34_67:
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
	jal r0, .LBB34_103
.LBB34_68:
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
	bne r1, r3, .LBB34_87
.LBB34_69:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_94
.LBB34_70:
	addi r4, r0, 1
	blt r3, r4, .LBB34_74
.LBB34_71:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_72:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_104
.LBB34_73:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_72
.LBB34_74:
	add r3, r0, r0
	jal r0, .LBB34_106
.LBB34_75:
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
	bne r1, r3, .LBB34_89
.LBB34_76:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_95
.LBB34_77:
	addi r4, r0, 1
	blt r3, r4, .LBB34_81
.LBB34_78:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_79:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_110
.LBB34_80:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_79
.LBB34_81:
	add r3, r0, r0
	jal r0, .LBB34_112
.LBB34_82:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1968, r0
	jal r0, .LBB34_109
.LBB34_83:
	slt r3, r3, r4
	jal r0, .LBB34_97
.LBB34_84:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	addi r1, sp, 1968
	addi r1, r1, 11
.LBB34_85:
	add r4, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB34_109
.LBB34_86:
	addi r5, r4, -1
	stw sp+1972, r5
	bgtu r4, r3, .LBB34_85
	jal r0, .LBB34_91
.LBB34_87:
	beq r1, r0, .LBB34_107
.LBB34_88:
	addi r3, sp, 1968
	addi r4, sp, 952
	jal r0, .LBB34_108
.LBB34_89:
	bne r1, r0, .LBB34_107
	jal r0, .LBB34_88
.LBB34_90:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	bne r6, r0, .LBB34_109
.LBB34_91:
	stw sp+1968, r0
	jal r0, .LBB34_109
.LBB34_92:
	sub r4, r0, r4
	addi r3, r1, 201
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+209, r0
.LBB34_93:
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
	jal r0, .LBB34_109
.LBB34_94:
	slt r3, r3, r4
	jal r0, .LBB34_105
.LBB34_95:
	slt r3, r3, r4
	jal r0, .LBB34_111
.LBB34_96:
	sltu r3, r5, r6
.LBB34_97:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB34_98:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB34_109
.LBB34_99:
	addi r1, r0, 9
	sne r1, r18, r1
	addi r3, r0, 0
	sne r3, r17, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB34_101
.LBB34_100:
	addi r4, r0, 10
	seq r4, r18, r4
	and r3, r4, r3
	beq r3, r0, .LBB34_109
.LBB34_101:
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
.LBB34_102:
	add r4, r0, r0
.LBB34_103:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB34_109
.LBB34_104:
	sltu r3, r5, r6
.LBB34_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB34_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB34_88
.LBB34_107:
	addi r3, sp, 1968
	addi r4, sp, 1044
.LBB34_108:
	addi r5, r0, 92
	jal r31, memcpy
.LBB34_109:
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
.LBB34_110:
	sltu r3, r5, r6
.LBB34_111:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB34_112:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB34_88
	jal r0, .LBB34_107
.Lfunc_end34:
	.size	pli_dec, .Lfunc_end34-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI34_0,@object
.LJTI34_0:
	.word	.LBB34_66
	.word	.LBB34_67
	.word	.LBB34_44
	.word	.LBB34_59
	.word	.LBB34_34
	.word	.LBB34_68
	.word	.LBB34_75
	.word	.LBB34_65
	.word	.LBB34_82
	.word	.LBB34_27
	.word	.LBB34_27
	.word	.LBB34_27
	.word	.LBB34_42
	.size	.LJTI34_0, 52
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
	beq r4, r0, .LBB35_2
.LBB35_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB35_2:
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
	bne r3, r5, .LBB35_13
.LBB35_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB35_25
.LBB35_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB35_5:
	add r13, r14, r0
	bge r14, r4, .LBB35_8
.LBB35_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB35_9
.LBB35_7:
	add r15, r0, r0
	jal r0, .LBB35_10
.LBB35_8:
	add r14, r0, r0
	bge r13, r1, .LBB35_7
.LBB35_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB35_10:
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
	bne r15, r0, .LBB35_12
.LBB35_11:
	bleu r13, lr, .LBB35_5
.LBB35_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB35_44
.LBB35_13:
	bne r4, r1, .LBB35_18
.LBB35_14:
	addi r6, r0, 1
	blt r4, r6, .LBB35_31
.LBB35_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB35_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB35_30
.LBB35_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB35_16
	jal r0, .LBB35_31
.LBB35_18:
	bge r4, r1, .LBB35_31
.LBB35_19:
	addi r3, r0, 1
	blt r1, r3, .LBB35_42
.LBB35_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB35_23
.LBB35_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB35_22:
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
	beq r1, r10, .LBB35_26
.LBB35_23:
	blt r10, r4, .LBB35_21
.LBB35_24:
	add r12, r0, r0
	jal r0, .LBB35_22
.LBB35_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB35_44
.LBB35_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB35_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB35_43
.LBB35_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB35_27
.LBB35_29:
	add r3, r5, r0
	jal r0, .LBB35_44
.LBB35_30:
	bltu r8, r9, .LBB35_19
.LBB35_31:
	addi r5, r0, 1
	blt r4, r5, .LBB35_41
.LBB35_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB35_35
.LBB35_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB35_34:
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
	beq r4, r10, .LBB35_37
.LBB35_35:
	blt r10, r1, .LBB35_33
.LBB35_36:
	add r12, r0, r0
	jal r0, .LBB35_34
.LBB35_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB35_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB35_44
.LBB35_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB35_38
.LBB35_40:
	add r1, r4, r0
	jal r0, .LBB35_44
.LBB35_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB35_44
.LBB35_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB35_44
.LBB35_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB35_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB35_48
.LBB35_45:
	addi r4, r11, 11
.LBB35_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB35_50
.LBB35_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB35_46
	jal r0, .LBB35_49
.LBB35_48:
	bne r1, r0, .LBB35_50
.LBB35_49:
	stw r11+0, r0
.LBB35_50:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end35:
	.size	dec_addsub, .Lfunc_end35-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB36_5
.LBB36_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB36_4
.LBB36_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB36_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB36_3
.LBB36_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB36_14
.LBB36_5:
	bge r1, r4, .LBB36_15
.LBB36_6:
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
	blt r5, r6, .LBB36_9
.LBB36_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB36_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB36_8
.LBB36_9:
	blt r1, r6, .LBB36_12
.LBB36_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB36_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB36_11
.LBB36_12:
	ldw r5, r3+4
	ble r5, r0, .LBB36_20
.LBB36_13:
	add r5, r5, r1
.LBB36_14:
	stw r3+4, r5
	jal r0, .LBB36_16
.LBB36_15:
	ldw r5, r3+4
.LBB36_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB36_21
.LBB36_17:
	addi r4, r3, 11
.LBB36_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB36_23
.LBB36_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB36_18
	jal r0, .LBB36_22
.LBB36_20:
	stw r3+8, r4
.LBB36_21:
	bne r5, r0, .LBB36_23
.LBB36_22:
	stw r3+0, r0
.LBB36_23:
	jalr r0, r31, 0
.Lfunc_end36:
	.size	dec_rescale, .Lfunc_end36-dec_rescale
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
	jal r0, .LBB37_3
.LBB37_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB37_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB37_5
.LBB37_3:
	blt r5, r3, .LBB37_1
.LBB37_4:
	add r6, r0, r0
	jal r0, .LBB37_2
.LBB37_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB37_7
.LBB37_6:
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
	ble r6, r0, .LBB37_15
.LBB37_7:
	add r6, r8, r0
	bne r8, r3, .LBB37_6
.LBB37_8:
	beq r14, r0, .LBB37_13
.LBB37_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB37_10:
	beq r8, r0, .LBB37_12
.LBB37_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB37_10
.LBB37_12:
	sne r8, r9, r5
	jal r0, .LBB37_14
.LBB37_13:
	add r8, r0, r0
.LBB37_14:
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
	bgt r6, r0, .LBB37_7
.LBB37_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end37:
	.size	dec_pack, .Lfunc_end37-dec_pack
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
	beq r9, r0, .LBB38_4
.LBB38_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB38_2:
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
	bgtu r11, lr, .LBB38_2
.LBB38_3:
	addi r3, r10, 1
	jal r0, .LBB38_5
.LBB38_4:
	addi r3, r0, 1
.LBB38_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB38_11
.LBB38_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB38_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB38_7
.LBB38_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB38_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB38_12
.LBB38_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB38_9
.LBB38_11:
	stw sp+16, r0
.LBB38_12:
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
	beq r7, r0, .LBB38_16
.LBB38_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB38_14:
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
	bgtu r8, r6, .LBB38_14
.LBB38_15:
	addi r4, r5, 1
	jal r0, .LBB38_17
.LBB38_16:
	addi r4, r0, 1
.LBB38_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB38_23
.LBB38_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB38_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB38_19
.LBB38_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB38_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB38_24
.LBB38_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB38_21
.LBB38_23:
	stw sp+112, r0
.LBB38_24:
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
	bne r1, r3, .LBB38_31
.LBB38_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB38_32
.LBB38_26:
	addi r4, r0, 1
	blt r3, r4, .LBB38_30
.LBB38_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB38_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB38_33
.LBB38_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB38_28
.LBB38_30:
	add r3, r0, r0
	jal r0, .LBB38_35
.LBB38_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB38_36
.LBB38_32:
	slt r3, r3, r4
	jal r0, .LBB38_34
.LBB38_33:
	sltu r3, r5, r6
.LBB38_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB38_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB38_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end38:
	.size	pli_dec_cmp, .Lfunc_end38-pli_dec_cmp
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
	beq r5, r0, .LBB39_4
.LBB39_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB39_2:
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
	bgtu r8, r7, .LBB39_2
.LBB39_3:
	addi r3, r6, 1
	jal r0, .LBB39_5
.LBB39_4:
	addi r3, r0, 1
.LBB39_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB39_11
.LBB39_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB39_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB39_7
.LBB39_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB39_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB39_12
.LBB39_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB39_9
.LBB39_11:
	stw sp+20, r0
.LBB39_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB39_15
.LBB39_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB39_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB39_14
	jal r0, .LBB39_16
.LBB39_15:
	add r4, r0, r0
.LBB39_16:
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
.Lfunc_end39:
	.size	pli_dec2int, .Lfunc_end39-pli_dec2int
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
	beq r5, r0, .LBB40_3
.LBB40_1:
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
.LBB40_2:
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
	bne r13, r0, .LBB40_2
.LBB40_3:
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
.Lfunc_end40:
	.size	pli_int2dec, .Lfunc_end40-pli_int2dec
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
	beq r3, r0, .LBB41_4
.LBB41_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB41_2:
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
	bgtu r7, r6, .LBB41_2
.LBB41_3:
	addi r3, r5, 1
	jal r0, .LBB41_5
.LBB41_4:
	addi r3, r0, 1
.LBB41_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB41_11
.LBB41_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB41_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB41_7
.LBB41_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB41_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB41_12
.LBB41_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB41_9
.LBB41_11:
	stw sp+24, r0
.LBB41_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB41_15
.LBB41_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB41_14:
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
	bgtu r8, r4, .LBB41_14
	jal r0, .LBB41_16
.LBB41_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB41_16:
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
.Lfunc_end41:
	.size	pli_dec2char, .Lfunc_end41-pli_dec2char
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
	stw sp+68, r13
	add r11, r3, r0
	addi r3, sp, 20
	jal r31, pli_dec2char
	add r12, r1, r0
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB42_2
.LBB42_1:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB42_4
.LBB42_2:
	beq r4, r0, .LBB42_4
.LBB42_3:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB42_4:
	addi r13, r0, 1
	stw r11+60, r13
	ldw r1, r11+0
	beq r1, r0, .LBB42_7
.LBB42_5:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r12, r1, .LBB42_7
.LBB42_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB42_7:
	blt r12, r13, .LBB42_10
.LBB42_8:
	addi r13, sp, 20
.LBB42_9:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB42_9
.LBB42_10:
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end42:
	.size	pli_put_dec, .Lfunc_end42-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI43_0,@object
.LCPI43_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI43_0, 8
	.type	.LCPI43_1,@object
.LCPI43_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI43_1, 8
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
	beq r5, r0, .LBB43_4
.LBB43_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB43_2:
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
	bgtu r10, r9, .LBB43_2
.LBB43_3:
	addi r3, r8, 1
	jal r0, .LBB43_5
.LBB43_4:
	addi r3, r0, 1
.LBB43_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB43_11
.LBB43_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB43_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB43_7
.LBB43_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB43_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB43_12
.LBB43_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB43_9
.LBB43_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB43_13
.LBB43_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB43_13:
	lui r8, %hi(.LCPI43_0)
	addi r8, r8, %lo(.LCPI43_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB43_16
.LBB43_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI43_1)
	addi r9, r9, %lo(.LCPI43_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB43_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB43_15
.LBB43_16:
	beq r1, r0, .LBB43_19
.LBB43_17:
	lui r8, %hi(.LCPI43_1)
	addi r8, r8, %lo(.LCPI43_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB43_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB43_18
.LBB43_19:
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
.Lfunc_end43:
	.size	pli_dec2dbl, .Lfunc_end43-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI44_0,@object
.LCPI44_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI44_0, 8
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
	lui r1, %hi(.LCPI44_0)
	addi r1, r1, %lo(.LCPI44_0)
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
	blt r1, r4, .LBB44_11
.LBB44_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB44_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB44_4
.LBB44_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB44_4:
	blt r4, r1, .LBB44_6
.LBB44_5:
	addi r4, r4, -1
	blt r3, r7, .LBB44_2
.LBB44_6:
	blt r3, r1, .LBB44_10
.LBB44_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB44_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB44_12
.LBB44_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB44_8
	jal r0, .LBB44_11
.LBB44_10:
	bne r3, r0, .LBB44_12
.LBB44_11:
	stw sp+24, r0
.LBB44_12:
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
.Lfunc_end44:
	.size	pli_dbl2dec, .Lfunc_end44-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI45_0,@object
.LCPI45_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI45_0, 8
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
	lui r1, %hi(.LCPI45_0)
	addi r1, r1, %lo(.LCPI45_0)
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
	beq r1, r0, .LBB45_2
.LBB45_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB45_3
.LBB45_2:
	add r1, r0, r0
.LBB45_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB45_9
.LBB45_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB45_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB45_7
.LBB45_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB45_7:
	bgeu r4, r13, .LBB45_9
.LBB45_8:
	addi r4, r4, 1
	blt r7, r6, .LBB45_5
.LBB45_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB45_18
.LBB45_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB45_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB45_17
.LBB45_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB45_11
.LBB45_13:
	addi r4, r0, 2
	blt r12, r4, .LBB45_16
.LBB45_14:
	add r4, r3, r0
.LBB45_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB45_15
.LBB45_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB45_18
.LBB45_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB45_18:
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
	blt r12, r1, .LBB45_21
.LBB45_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB45_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB45_20
.LBB45_21:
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
	bltu r3, r4, .LBB45_23
.LBB45_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB45_24
.LBB45_23:
	add r1, r5, r0
.LBB45_24:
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
.Lfunc_end45:
	.size	pli_flt2char, .Lfunc_end45-pli_flt2char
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
	stw sp+68, r13
	add r11, r3, r0
	addi r3, sp, 20
	jal r31, pli_flt2char
	add r12, r1, r0
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB46_2
.LBB46_1:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB46_4
.LBB46_2:
	beq r4, r0, .LBB46_4
.LBB46_3:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB46_4:
	addi r13, r0, 1
	stw r11+60, r13
	ldw r1, r11+0
	beq r1, r0, .LBB46_7
.LBB46_5:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r12, r1, .LBB46_7
.LBB46_6:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB46_7:
	blt r12, r13, .LBB46_10
.LBB46_8:
	addi r13, sp, 20
.LBB46_9:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB46_9
.LBB46_10:
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end46:
	.size	pli_put_flt, .Lfunc_end46-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI47_0,@object
.LCPI47_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI47_0, 8
	.type	.LCPI47_1,@object
.LCPI47_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI47_1, 8
	.type	.LCPI47_2,@object
.LCPI47_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI47_2, 8
	.type	.LCPI47_3,@object
.LCPI47_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI47_3, 8
	.type	.LCPI47_4,@object
.LCPI47_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI47_4, 8
	.type	.LCPI47_5,@object
.LCPI47_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI47_5, 8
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
	lui r1, %hi(.LCPI47_0)
	addi r1, r1, %lo(.LCPI47_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 30
	bgtu r3, r1, .LBB47_65
.LBB47_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI47_0)
	addi r3, r3, %lo(.LJTI47_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB47_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_4
.LBB47_3:
	lui r7, %hi(.L.str.11)
	addi r7, r7, %lo(.L.str.11)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_4:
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
.LBB47_5:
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
	jal r0, .LBB47_65
.LBB47_6:
	lui r1, %hi(.LCPI47_2)
	addi r1, r1, %lo(.LCPI47_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI47_1)
	addi r1, r1, %lo(.LCPI47_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB47_42
.LBB47_7:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_9
.LBB47_8:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_9:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI47_4)
	addi r1, r1, %lo(.LCPI47_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB47_65
.LBB47_10:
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
.LBB47_11:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_13
.LBB47_12:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_13:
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
.LBB47_14:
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
.LBB47_15:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_17
.LBB47_16:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_17:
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
.LBB47_18:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_20
.LBB47_19:
	lui r7, %hi(.L.str.12)
	addi r7, r7, %lo(.L.str.12)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_20:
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
.LBB47_21:
	lui r1, %hi(.LCPI47_2)
	addi r1, r1, %lo(.LCPI47_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI47_1)
	addi r1, r1, %lo(.LCPI47_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB47_34
.LBB47_22:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_24
.LBB47_23:
	lui r7, %hi(.L.str.13)
	addi r7, r7, %lo(.L.str.13)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_24:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI47_5)
	addi r1, r1, %lo(.LCPI47_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB47_65
.LBB47_25:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB47_28
.LBB47_26:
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
.LBB47_27:
	lui r1, %hi(.LCPI47_2)
	addi r1, r1, %lo(.LCPI47_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI47_1)
	addi r1, r1, %lo(.LCPI47_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB47_28:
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
.LBB47_29:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_32
.LBB47_30:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_32
.LBB47_31:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_32:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
	jal r0, .LBB47_44
.LBB47_33:
	add r3, r12, r0
	add r4, r13, r0
.LBB47_34:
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
.LBB47_35:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_37
.LBB47_36:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_37:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_54
.LBB47_38:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_54
.LBB47_39:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	jal r0, .LBB47_53
.LBB47_40:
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
.LBB47_41:
	add r3, r12, r0
	add r4, r13, r0
.LBB47_42:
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
.LBB47_43:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
.LBB47_44:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI47_1)
	addi r1, r1, %lo(.LCPI47_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI47_2)
	addi r1, r1, %lo(.LCPI47_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB47_65
.LBB47_45:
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
.LBB47_46:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_48
.LBB47_47:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_48:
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
.LBB47_49:
	flt.d r1, r12, r14
	jal r0, .LBB47_64
.LBB47_50:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_54
.LBB47_51:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_54
.LBB47_52:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
.LBB47_53:
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_54:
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
.LBB47_55:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_58
.LBB47_56:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_58
.LBB47_57:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_58:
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
.LBB47_59:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB47_65
.LBB47_60:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_62
.LBB47_61:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB47_62:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB47_65
.LBB47_63:
	flt.d r1, r14, r12
.LBB47_64:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
.LBB47_65:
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
.LBB47_66:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_68
.LBB47_67:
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
.LBB47_68:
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
.Lfunc_end47:
	.size	pli_math, .Lfunc_end47-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI47_0,@object
.LJTI47_0:
	.word	.LBB47_2
	.word	.LBB47_26
	.word	.LBB47_18
	.word	.LBB47_22
	.word	.LBB47_11
	.word	.LBB47_33
	.word	.LBB47_41
	.word	.LBB47_25
	.word	.LBB47_46
	.word	.LBB47_15
	.word	.LBB47_45
	.word	.LBB47_10
	.word	.LBB47_14
	.word	.LBB47_40
	.word	.LBB47_7
	.word	.LBB47_21
	.word	.LBB47_6
	.word	.LBB47_27
	.word	.LBB47_43
	.word	.LBB47_55
	.word	.LBB47_29
	.word	.LBB47_35
	.word	.LBB47_50
	.word	.LBB47_59
	.word	.LBB47_67
	.word	.LBB47_68
	.word	.LBB47_66
	.word	.LBB47_5
	.word	.LBB47_60
	.word	.LBB47_63
	.word	.LBB47_49
	.size	.LJTI47_0, 124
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
	beq r1, r0, .LBB48_2
.LBB48_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB48_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end48:
	.size	pli_char2dec, .Lfunc_end48-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI49_0,@object
.LCPI49_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI49_0, 8
	.type	.LCPI49_1,@object
.LCPI49_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI49_1, 8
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
	jal r0, .LBB49_3
.LBB49_1:
	beq r21, r4, .LBB49_57
.LBB49_2:
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB49_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB49_6
.LBB49_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB49_6
.LBB49_5:
	addi r21, r21, 1
	bne r4, r21, .LBB49_4
	jal r0, .LBB49_56
.LBB49_6:
	beq r21, r4, .LBB49_56
.LBB49_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB49_9
.LBB49_8:
	addi r5, r0, 43
	bne r1, r5, .LBB49_10
.LBB49_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB49_2
	jal r0, .LBB49_11
.LBB49_10:
	add r1, r0, r0
	bge r21, r4, .LBB49_2
.LBB49_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB49_16
.LBB49_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB49_20
.LBB49_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB49_14:
	add r5, r10, r0
.LBB49_15:
	addi r21, r21, 1
	beq r4, r21, .LBB49_26
.LBB49_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB49_21
.LBB49_17:
	beq r5, r0, .LBB49_23
.LBB49_18:
	addi r7, r0, 79
	ble r5, r7, .LBB49_12
.LBB49_19:
	add r10, r5, r0
	bne r8, r0, .LBB49_13
.LBB49_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB49_14
.LBB49_21:
	bne r8, r0, .LBB49_27
.LBB49_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB49_15
	jal r0, .LBB49_27
.LBB49_23:
	bne r8, r0, .LBB49_12
.LBB49_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB49_12
.LBB49_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB49_15
.LBB49_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB49_28
	jal r0, .LBB49_2
.LBB49_27:
	add r8, r17, r0
	beq r7, r0, .LBB49_2
.LBB49_28:
	addi r6, r0, 1
	blt r5, r6, .LBB49_34
.LBB49_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB49_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB49_30
.LBB49_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB49_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB49_35
.LBB49_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB49_32
	jal r0, .LBB49_36
.LBB49_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB49_36
.LBB49_35:
	beq r8, r0, .LBB49_53
	jal r0, .LBB49_37
.LBB49_36:
	stw r14+0, r0
	beq r8, r0, .LBB49_53
.LBB49_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB49_53
.LBB49_38:
	addi r7, r21, 1
	bge r7, r4, .LBB49_42
.LBB49_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB49_41
.LBB49_40:
	addi r8, r0, 43
	bne r5, r8, .LBB49_42
.LBB49_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB49_42:
	bge r7, r4, .LBB49_2
.LBB49_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bgtu r5, r20, .LBB49_2
.LBB49_44:
	addi r21, r7, 1
	bne r21, r4, .LBB49_46
.LBB49_45:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB49_50
.LBB49_46:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB49_49
.LBB49_47:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB49_46
.LBB49_48:
	add r21, r4, r0
.LBB49_49:
	mul r5, r5, r6
.LBB49_50:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI49_0)
	addi r6, r6, %lo(.LCPI49_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI49_1)
	addi r6, r6, %lo(.LCPI49_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB49_52
.LBB49_51:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB49_51
.LBB49_52:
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
.LBB49_53:
	bge r21, r4, .LBB49_1
.LBB49_54:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB49_1
.LBB49_55:
	addi r21, r21, 1
	bne r4, r21, .LBB49_54
	jal r0, .LBB49_57
.LBB49_56:
	stw r11+4, r0
	stw r11+0, r0
.LBB49_57:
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
.Lfunc_end49:
	.size	char_num, .Lfunc_end49-char_num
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
	beq r1, r0, .LBB50_2
.LBB50_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB50_7
.LBB50_2:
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
	blt r3, r1, .LBB50_5
.LBB50_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB50_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB50_4
	jal r0, .LBB50_6
.LBB50_5:
	add r4, r0, r0
.LBB50_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB50_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end50:
	.size	pli_char2int, .Lfunc_end50-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI51_0,@object
.LCPI51_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI51_0, 8
	.type	.LCPI51_1,@object
.LCPI51_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI51_1, 8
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
	beq r1, r0, .LBB51_2
.LBB51_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB51_9
.LBB51_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI51_0)
	addi r1, r1, %lo(.LCPI51_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB51_5
.LBB51_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI51_1)
	addi r7, r7, %lo(.LCPI51_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB51_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB51_4
.LBB51_5:
	ldw r3, sp+40
	blt r3, r1, .LBB51_8
.LBB51_6:
	lui r1, %hi(.LCPI51_1)
	addi r1, r1, %lo(.LCPI51_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB51_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB51_7
.LBB51_8:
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
.LBB51_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end51:
	.size	pli_char2dbl, .Lfunc_end51-pli_char2dbl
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
	blt r1, r9, .LBB52_12
.LBB52_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB52_4
.LBB52_2:
	or  r15, r16, r15
.LBB52_3:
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
	beq r1, r13, .LBB52_12
.LBB52_4:
	srli r14, r13, 3
	bge r13, r6, .LBB52_7
.LBB52_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB52_8
.LBB52_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB52_9
	jal r0, .LBB52_2
.LBB52_7:
	add r15, r0, r0
	blt r13, r8, .LBB52_6
.LBB52_8:
	add r16, r0, r0
	beq r3, r9, .LBB52_2
.LBB52_9:
	bne r3, r0, .LBB52_11
.LBB52_10:
	and r15, r16, r15
	jal r0, .LBB52_3
.LBB52_11:
	xor r15, r16, r15
	jal r0, .LBB52_3
.LBB52_12:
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
.Lfunc_end52:
	.size	pli_bitop, .Lfunc_end52-pli_bitop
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
	blt r5, r1, .LBB53_3
.LBB53_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB53_2:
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
	bne r5, r8, .LBB53_2
.LBB53_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end53:
	.size	pli_bitnot, .Lfunc_end53-pli_bitnot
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
	blt r16, r4, .LBB54_3
.LBB54_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB54_2:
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
	bne r16, r6, .LBB54_2
.LBB54_3:
	blt r13, r4, .LBB54_6
.LBB54_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB54_5:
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
	bne r13, r5, .LBB54_5
.LBB54_6:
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
.Lfunc_end54:
	.size	pli_bitcat, .Lfunc_end54-pli_bitcat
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
	blt r1, r7, .LBB55_9
.LBB55_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB55_4
.LBB55_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB55_8
.LBB55_3:
	addi r8, r8, 1
	beq r1, r8, .LBB55_9
.LBB55_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB55_6
.LBB55_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB55_2
	jal r0, .LBB55_7
.LBB55_6:
	add r9, r0, r0
	blt r8, r6, .LBB55_2
.LBB55_7:
	add r10, r0, r0
	beq r9, r10, .LBB55_3
.LBB55_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB55_10
.LBB55_9:
	add r1, r0, r0
.LBB55_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end55:
	.size	pli_bitcmp, .Lfunc_end55-pli_bitcmp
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
	bge r6, r1, .LBB56_2
.LBB56_1:
	bge r11, r15, .LBB56_3
	jal r0, .LBB56_5
.LBB56_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB56_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB56_4:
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
	bne r11, r6, .LBB56_4
.LBB56_5:
	blt r12, r15, .LBB56_11
.LBB56_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB56_9
.LBB56_7:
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
.LBB56_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB56_11
.LBB56_9:
	srli r7, r6, 3
	blt r6, r11, .LBB56_7
.LBB56_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB56_8
.LBB56_11:
	addi r1, sp, 28
	beq r3, r1, .LBB56_13
.LBB56_12:
	jal r31, free
.LBB56_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end56:
	.size	pli_bitmove, .Lfunc_end56-pli_bitmove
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
	blt r6, r1, .LBB57_3
.LBB57_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB57_2:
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
	bne r6, r9, .LBB57_2
.LBB57_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end57:
	.size	pli_bitsub, .Lfunc_end57-pli_bitsub
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB58_3
.LBB58_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB58_2:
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
	bne r4, r6, .LBB58_2
	jal r0, .LBB58_4
.LBB58_3:
	add r1, r0, r0
.LBB58_4:
	jalr r0, r31, 0
.Lfunc_end58:
	.size	pli_bit2int, .Lfunc_end58-pli_bit2int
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
	blt r5, r1, .LBB59_3
.LBB59_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB59_2:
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
	bgtu r5, r1, .LBB59_2
.LBB59_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end59:
	.size	pli_int2bit, .Lfunc_end59-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB60_3
.LBB60_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB60_2:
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
	bne r5, r6, .LBB60_2
.LBB60_3:
	jalr r0, r31, 0
.Lfunc_end60:
	.size	pli_bit2char, .Lfunc_end60-pli_bit2char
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
	blt r1, r15, .LBB61_4
.LBB61_1:
	ldw r4, sp+20
	add r3, r0, r0
.LBB61_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB61_5
.LBB61_3:
	addi r3, r3, 1
	bne r1, r3, .LBB61_2
	jal r0, .LBB61_7
.LBB61_4:
	add r3, r0, r0
.LBB61_5:
	beq r3, r1, .LBB61_7
.LBB61_6:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+16
	bge r1, r15, .LBB61_1
	jal r0, .LBB61_4
.LBB61_7:
	blt r11, r15, .LBB61_12
.LBB61_8:
	ldw r3, sp+20
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB61_10
.LBB61_9:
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
	beq r11, r7, .LBB61_12
.LBB61_10:
	add r8, r15, r0
	bge r7, r1, .LBB61_9
.LBB61_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB61_9
.LBB61_12:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_char2bit, .Lfunc_end61-pli_char2bit
                                        # -- End function
	.p2align	2                               # -- Begin function conv_retry
	.type	conv_retry,@function
conv_retry:                             # @conv_retry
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
	add r14, r6, r0
	add r16, r4, r0
	add r13, r3, r0
	ldw r8, r3+0
	ldw r9, r4+0
	lui r7, %hi(.L.str.83)
	addi r7, r7, %lo(.L.str.83)
	addi r12, r0, 1
	add r3, r12, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r17, %hi(on_st)
	ldw r1, r17+%lo(on_st)
	addi r18, r0, 40
	mul r19, r11, r18
	add r1, r1, r19
	ldw r1, r1+32
	xori r3, r1, 1
	sgt r1, r1, r12
	sub r1, r0, r1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB62_13
.LBB62_1:
	add r15, r1, r0
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r4, r1+28
	ldw r5, r1+32
	add r3, r15, r0
	jal r31, memcpy
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
	ldw r1, r16+0
	bne r5, r1, .LBB62_4
.LBB62_2:
	ldw r4, r13+0
	add r3, r15, r0
	jal r31, memcmp
	beq r1, r0, .LBB62_8
.LBB62_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB62_4:
	stw r16+0, r5
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r11, .LBB62_6
.LBB62_5:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r11, .LBB62_5
.LBB62_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r15
	stw r13+0, r15
.LBB62_7:
	add r1, r12, r0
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
.LBB62_8:
	add r3, r15, r0
	jal r31, free
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	lui r1, 1
	addi r4, r1, -297
	addi r3, r0, 8
	add r5, r14, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB62_10
.LBB62_9:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB62_9
.LBB62_10:
	ble r1, r11, .LBB62_12
.LBB62_11:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB62_11
.LBB62_12:
	add r12, r0, r0
	jal r0, .LBB62_7
.LBB62_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end62:
	.size	conv_retry, .Lfunc_end62-conv_retry
                                        # -- End function
	.globl	pli_put_bits                    # -- Begin function pli_put_bits
	.p2align	2
	.type	pli_put_bits,@function
pli_put_bits:                           # @pli_put_bits
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r3, r5, 4
	jal r31, malloc
	add r12, r1, r0
	addi r1, r0, 39
	stb r12+0, r1
	addi r15, r0, 1
	blt r13, r15, .LBB63_3
.LBB63_1:
	addi r3, r12, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB63_2:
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
	bne r13, r7, .LBB63_2
.LBB63_3:
	add r3, r12, r13
	stb r3+1, r1
	addi r1, r0, 66
	stb r3+2, r1
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB63_5
.LBB63_4:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB63_7
.LBB63_5:
	beq r4, r0, .LBB63_7
.LBB63_6:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB63_7:
	addi r14, r13, 3
	stw r11+60, r15
	ldw r1, r11+0
	beq r1, r0, .LBB63_10
.LBB63_8:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r14, r1, .LBB63_10
.LBB63_9:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB63_10:
	addi r1, r0, -2
	blt r13, r1, .LBB63_13
.LBB63_11:
	add r13, r12, r0
.LBB63_12:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r13, r13, 1
	bne r14, r0, .LBB63_12
.LBB63_13:
	add r3, r12, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end63:
	.size	pli_put_bits, .Lfunc_end63-pli_put_bits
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
	blt r6, r7, .LBB64_9
.LBB64_1:
	bgt r6, r4, .LBB64_9
.LBB64_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB64_3:
	add r1, r0, r0
.LBB64_4:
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
	bne r9, r0, .LBB64_6
.LBB64_5:
	addi r1, r1, 1
	bne r6, r1, .LBB64_4
	jal r0, .LBB64_8
.LBB64_6:
	beq r6, r1, .LBB64_8
.LBB64_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB64_3
	jal r0, .LBB64_9
.LBB64_8:
	addi r1, r7, 1
.LBB64_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_bitindex, .Lfunc_end64-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB65_4
.LBB65_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB65_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB65_5
.LBB65_3:
	addi r6, r6, 1
	bne r4, r6, .LBB65_2
.LBB65_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB65_5:
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_every, .Lfunc_end65-pli_every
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
	blt r1, r9, .LBB66_8
.LBB66_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB66_4
.LBB66_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB66_3:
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
	beq r1, r12, .LBB66_8
.LBB66_4:
	srli r13, r12, 3
	bge r12, r5, .LBB66_6
.LBB66_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB66_2
	jal r0, .LBB66_7
.LBB66_6:
	add r14, r0, r0
	blt r12, r7, .LBB66_2
.LBB66_7:
	andi r15, r12, 7
	jal r0, .LBB66_3
.LBB66_8:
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
.Lfunc_end66:
	.size	pli_bool, .Lfunc_end66-pli_bool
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
	blt r14, r1, .LBB67_2
.LBB67_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB67_2:
	bge r13, r11, .LBB67_4
.LBB67_3:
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
.LBB67_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end67:
	.size	pli_cmove, .Lfunc_end67-pli_cmove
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
	blt r1, r4, .LBB68_2
.LBB68_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB68_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end68:
	.size	pli_vmove, .Lfunc_end68-pli_vmove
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
	blt r5, r15, .LBB69_2
.LBB69_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB69_2:
	blt r11, r15, .LBB69_4
.LBB69_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB69_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_cat, .Lfunc_end69-pli_cat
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
	blt r1, r7, .LBB70_8
.LBB70_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB70_2:
	add r9, r7, r0
	bge r8, r4, .LBB70_5
.LBB70_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB70_6
.LBB70_4:
	beq r9, r10, .LBB70_7
	jal r0, .LBB70_9
.LBB70_5:
	add r10, r7, r0
	bge r8, r6, .LBB70_4
.LBB70_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB70_9
.LBB70_7:
	addi r8, r8, 1
	bne r1, r8, .LBB70_2
.LBB70_8:
	add r1, r0, r0
	jal r0, .LBB70_10
.LBB70_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB70_10:
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_ccmp, .Lfunc_end70-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB71_9
.LBB71_1:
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
	blt r4, r3, .LBB71_8
.LBB71_2:
	add r11, r6, r0
	blt r6, r3, .LBB71_8
.LBB71_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB71_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB71_7
.LBB71_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB71_4
.LBB71_6:
	add r1, r0, r0
	jal r0, .LBB71_8
.LBB71_7:
	addi r1, r15, 1
.LBB71_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB71_9:
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_index, .Lfunc_end71-pli_index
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
	bge r4, r13, .LBB72_3
.LBB72_1:
	add r1, r0, r0
.LBB72_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB72_3:
	blt r11, r1, .LBB72_1
.LBB72_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB72_2
.LBB72_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB72_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB72_8
.LBB72_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB72_6
	jal r0, .LBB72_1
.LBB72_8:
	add r1, r13, r16
	jal r0, .LBB72_2
.Lfunc_end72:
	.size	pli_index_from, .Lfunc_end72-pli_index_from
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
	bgt r12, r4, .LBB73_4
.LBB73_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB73_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB73_5
.LBB73_3:
	addi r12, r12, 1
	bne r16, r12, .LBB73_2
.LBB73_4:
	add r12, r0, r0
.LBB73_5:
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
.Lfunc_end73:
	.size	pli_verify, .Lfunc_end73-pli_verify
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
	blt r4, r1, .LBB74_5
.LBB74_1:
	add r11, r6, r0
	blt r6, r1, .LBB74_5
.LBB74_2:
	add r14, r4, r0
	bgt r11, r4, .LBB74_5
.LBB74_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB74_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB74_4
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
	.size	pli_tally, .Lfunc_end74-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB75_10
.LBB75_1:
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
	jal r0, .LBB75_3
.LBB75_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB75_9
.LBB75_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB75_7
.LBB75_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB75_2
.LBB75_5:
	sub r1, r1, r12
	blt r1, r0, .LBB75_2
.LBB75_6:
	add r18, r19, r0
	bge r1, r13, .LBB75_2
	jal r0, .LBB75_8
.LBB75_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB75_2
.LBB75_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB75_2
.LBB75_9:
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
.LBB75_10:
	jalr r0, r31, 0
.Lfunc_end75:
	.size	pli_translate, .Lfunc_end75-pli_translate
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
	ble r6, r1, .LBB76_4
.LBB76_1:
	beq r11, r0, .LBB76_7
.LBB76_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB76_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB76_3
	jal r0, .LBB76_7
.LBB76_4:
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
	ble r1, r13, .LBB76_7
.LBB76_5:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB76_6:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB76_6
.LBB76_7:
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
.Lfunc_end76:
	.size	pli_copy, .Lfunc_end76-pli_copy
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
	blt r5, r1, .LBB77_3
.LBB77_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB77_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB77_2
.LBB77_3:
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
.Lfunc_end77:
	.size	pli_reverse, .Lfunc_end77-pli_reverse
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
	blt r5, r1, .LBB78_6
.LBB78_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB78_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB78_5
.LBB78_3:
	addi r18, r18, 1
	bne r12, r18, .LBB78_2
.LBB78_4:
	add r18, r12, r0
.LBB78_5:
	bgt r12, r18, .LBB78_7
	jal r0, .LBB78_10
.LBB78_6:
	add r18, r0, r0
	ble r12, r18, .LBB78_10
.LBB78_7:
	addi r16, r13, -1
.LBB78_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB78_10
.LBB78_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB78_8
.LBB78_10:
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
.Lfunc_end78:
	.size	pli_trim, .Lfunc_end78-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB79_2
.LBB79_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB79_2:
	jalr r0, r31, 0
.Lfunc_end79:
	.size	pli_fill, .Lfunc_end79-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB80_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB80_1
.LBB80_2:
	jalr r0, r31, 0
.Lfunc_end80:
	.size	pli_collate, .Lfunc_end80-pli_collate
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
	beq r12, r1, .LBB81_3
.LBB81_1:
	bne r12, r0, .LBB81_4
.LBB81_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB81_5
.LBB81_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB81_5
.LBB81_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB81_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_datetime, .Lfunc_end81-pli_datetime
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
.Lfunc_end82:
	.size	pli_blk_enter, .Lfunc_end82-pli_blk_enter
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
	blt r1, r3, .LBB83_4
.LBB83_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB83_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-40
	blt r5, r11, .LBB83_4
.LBB83_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB83_2
.LBB83_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_blk_exit, .Lfunc_end83-pli_blk_exit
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
	blt r1, r3, .LBB84_4
.LBB84_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB84_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-40
	ble r5, r11, .LBB84_4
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
	.size	pli_blk_resume, .Lfunc_end84-pli_blk_resume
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
	blt r1, r19, .LBB85_7
.LBB85_1:
	addi r4, r0, 40
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -20
	jal r0, .LBB85_3
.LBB85_2:
	addi r3, r3, -1
	addi r1, r1, -40
	bleu r3, r19, .LBB85_7
.LBB85_3:
	ldw r4, r1+-20
	bne r4, r15, .LBB85_7
.LBB85_4:
	ldw r4, r1+-16
	bne r4, r19, .LBB85_2
.LBB85_5:
	ldw r4, r1+-12
	bne r4, r16, .LBB85_2
.LBB85_6:
	stw r1+0, r14
	stw r1+4, r13
	stw r1+-8, r11
	jal r0, .LBB85_11
.LBB85_7:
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
	bne r11, r4, .LBB85_10
.LBB85_8:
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
	beq r1, r0, .LBB85_12
.LBB85_9:
	ldw r11, r17+%lo(on_n)
.LBB85_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 20
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB85_11:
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
.LBB85_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end85:
	.size	pli_on, .Lfunc_end85-pli_on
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
	blt r1, r5, .LBB86_7
.LBB86_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 40
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB86_3
.LBB86_2:
	addi r6, r6, -1
	addi r8, r8, -40
	bleu r6, r5, .LBB86_7
.LBB86_3:
	add r1, r7, r8
	ldw r9, r1+-40
	bne r9, r4, .LBB86_7
.LBB86_4:
	ldw r9, r1+-36
	bne r9, r5, .LBB86_2
.LBB86_5:
	ldw r9, r1+-32
	bne r9, r3, .LBB86_2
.LBB86_6:
	sub r5, r0, r8
	addi r3, r1, -40
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB86_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end86:
	.size	pli_revert, .Lfunc_end86-pli_revert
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
	blt r17, r23, .LBB87_5
.LBB87_1:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB87_3
	jal r0, .LBB87_8
.LBB87_2:
	ldw r1, r1+180
	beq r1, r0, .LBB87_5
.LBB87_3:
	addi r3, r1, 172
	bgtu r3, r17, .LBB87_2
.LBB87_4:
	addi r3, r1, 179
	bleu r3, r17, .LBB87_2
	jal r0, .LBB87_7
.LBB87_5:
	addi r1, r0, 1
	bne r17, r1, .LBB87_8
.LBB87_6:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB87_8
.LBB87_7:
	addi r1, r1, 80
	stw sp+52, r1
.LBB87_8:
	beq r18, r0, .LBB87_11
.LBB87_9:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+44, r1
	beq r1, r0, .LBB87_56
.LBB87_10:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+48, r14
.LBB87_11:
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB87_14
.LBB87_12:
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
	beq r1, r0, .LBB87_62
.LBB87_13:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB87_14:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 16
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	blt r14, r21, .LBB87_27
.LBB87_15:
	addi r24, r24, -16
	jal r0, .LBB87_17
.LBB87_16:
	addi r1, r1, -1
	addi r24, r24, -40
	bleu r1, r21, .LBB87_27
.LBB87_17:
	add r3, r18, r24
	ldw r4, r3+-20
	bne r4, r21, .LBB87_16
.LBB87_18:
	ldw r4, r3+-16
	bne r4, r17, .LBB87_16
.LBB87_19:
	ldw r1, r3+-12
	andi r3, r1, 1
	beq r3, r0, .LBB87_21
.LBB87_20:
	lui r8, %hi(.L.str.58)
	addi r8, r8, %lo(.L.str.58)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-12
.LBB87_21:
	andi r1, r1, 2
	bne r1, r0, .LBB87_27
.LBB87_22:
	addi r1, r0, 8
	beq r17, r1, .LBB87_67
.LBB87_23:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-4
	ldw r3, r1+0
	jalr lr, r4, 0
	addi r1, r0, 6
	bgtu r17, r1, .LBB87_52
.LBB87_24:
	sll r1, r21, r17
	andi r1, r1, 92
	beq r1, r0, .LBB87_52
.LBB87_25:
	lui r8, %hi(.L.str.59)
	addi r8, r8, %lo(.L.str.59)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB87_61
.LBB87_26:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
	jal r0, .LBB87_61
.LBB87_27:
	blt r17, r23, .LBB87_29
.LBB87_28:
	lui r1, %hi(pli_files)
	ldw r18, r1+%lo(pli_files)
	bne r18, r0, .LBB87_37
.LBB87_29:
	addi r1, r17, -5
	addi r3, r0, 5
	bgtu r1, r3, .LBB87_44
.LBB87_30:
	slli r1, r1, 2
	lui r3, %hi(.LJTI87_0)
	addi r3, r3, %lo(.LJTI87_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB87_31:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB87_33
.LBB87_32:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB87_33:
	lui r11, %hi(stderr)
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	lui r5, %hi(.L.str.76)
	addi r5, r5, %lo(.L.str.76)
	lui r6, %hi(.L.str.82)
	addi r6, r6, %lo(.L.str.82)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB87_35
.LBB87_34:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	add r5, r15, r0
	jal r31, fprintf
.LBB87_35:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	jal r0, .LBB87_52
.LBB87_36:
	ldw r18, r18+180
	beq r18, r0, .LBB87_29
.LBB87_37:
	addi r1, r18, 172
	bgtu r1, r17, .LBB87_36
.LBB87_38:
	addi r3, r18, 179
	bleu r3, r17, .LBB87_36
.LBB87_39:
	sub r1, r17, r1
	addi r3, r0, 6
	beq r1, r3, .LBB87_52
.LBB87_40:
	bne r1, r21, .LBB87_47
.LBB87_41:
	ldw r1, r18+148
	bne r1, r22, .LBB87_50
.LBB87_42:
	ldw r1, r18+156
	ldw r3, r18+160
	bge r1, r3, .LBB87_53
.LBB87_43:
	ldw r3, r18+152
	addi r4, r1, 1
	stw r18+156, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB87_51
.LBB87_44:
	addi r18, r17, -11
	lui r8, %hi(.L.str.82)
	addi r8, r8, %lo(.L.str.82)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, -10
	bltu r18, r1, .LBB87_52
.LBB87_45:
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
	ble r1, r12, .LBB87_52
.LBB87_46:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB87_46
	jal r0, .LBB87_52
.LBB87_47:
	lui r8, %hi(.L.str.82)
	addi r8, r8, %lo(.L.str.82)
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
.LBB87_48:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB87_52
.LBB87_49:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB87_48
.LBB87_50:
	ldw r4, r18+76
	addi r3, r0, 12
	jal r31, putc
.LBB87_51:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+116, r0
.LBB87_52:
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
.LBB87_53:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
.LBB87_54:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB87_51
.LBB87_55:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB87_54
.LBB87_56:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	jal r0, .LBB87_63
.LBB87_57:
	lui r14, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB87_59
.LBB87_58:
	ldbu r1, r14+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB87_60
.LBB87_59:
	lui r8, %hi(.L.str.82)
	addi r8, r8, %lo(.L.str.82)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB87_60:
	stb r14+%lo(err_quiet), r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	beq r3, r0, .LBB87_64
.LBB87_61:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.LBB87_62:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
.LBB87_63:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB87_64:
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
.LBB87_65:
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB87_61
.LBB87_66:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	jal r0, .LBB87_65
.LBB87_67:
	add r1, r18, r24
	ldw r4, r1+-4
	ldw r3, r1+0
	jalr lr, r4, 0
	jal r0, .LBB87_25
.Lfunc_end87:
	.size	interrupt, .Lfunc_end87-interrupt
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI87_0,@object
.LJTI87_0:
	.word	.LBB87_31
	.word	.LBB87_44
	.word	.LBB87_44
	.word	.LBB87_57
	.word	.LBB87_52
	.word	.LBB87_57
	.size	.LJTI87_0, 24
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
.Lfunc_end88:
	.size	pli_iocond, .Lfunc_end88-pli_iocond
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
	blt r4, r1, .LBB89_6
.LBB89_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 40
	mul r5, r4, r5
	addi r12, r5, -4
	addi r4, r4, 1
	addi r5, r0, 2
.LBB89_2:
	add r6, r1, r12
	ldw r7, r6+-32
	beq r7, r5, .LBB89_4
.LBB89_3:
	addi r12, r12, -40
	addi r4, r4, -1
	bge r4, r5, .LBB89_2
	jal r0, .LBB89_6
.LBB89_4:
	ldw r1, r6+0
	beq r1, r0, .LBB89_6
.LBB89_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB89_7
.LBB89_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
.LBB89_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end89:
	.size	pli_onfile, .Lfunc_end89-pli_onfile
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
	blt r3, r1, .LBB90_8
.LBB90_1:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB90_3
	jal r0, .LBB90_14
.LBB90_2:
	ldw r1, r1+180
	beq r1, r0, .LBB90_8
.LBB90_3:
	addi r4, r1, 172
	bgtu r4, r3, .LBB90_2
.LBB90_4:
	addi r7, r1, 179
	bleu r7, r3, .LBB90_2
.LBB90_5:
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
	ble r1, r11, .LBB90_18
.LBB90_6:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB90_7:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB90_7
	jal r0, .LBB90_18
.LBB90_8:
	addi r1, r0, 1
	bne r3, r1, .LBB90_12
.LBB90_9:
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
	ble r1, r11, .LBB90_18
.LBB90_10:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB90_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB90_11
	jal r0, .LBB90_18
.LBB90_12:
	addi r1, r3, -1
	addi r4, r0, 9
	bgtu r1, r4, .LBB90_14
.LBB90_13:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
	jal r0, .LBB90_15
.LBB90_14:
	addi r4, r0, 500
.LBB90_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB90_18
.LBB90_16:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB90_17:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB90_17
.LBB90_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end90:
	.size	pli_signal, .Lfunc_end90-pli_signal
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI91_0,@object
.LCPI91_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI91_0, 16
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
	beq r4, r0, .LBB91_2
.LBB91_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB91_3
.LBB91_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB91_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB91_11
.LBB91_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI91_0)
	addi r3, r3, %lo(.LCPI91_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB91_11
.LBB91_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB91_11
.LBB91_6:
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
	ble r1, r13, .LBB91_9
.LBB91_7:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB91_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB91_8
.LBB91_9:
	beq r12, r0, .LBB91_14
.LBB91_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB91_15
.LBB91_11:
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
	ble r1, r11, .LBB91_16
.LBB91_12:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB91_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB91_13
	jal r0, .LBB91_16
.LBB91_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB91_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB91_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end91:
	.size	pli_fltchk, .Lfunc_end91-pli_fltchk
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
	beq r8, r0, .LBB92_4
.LBB92_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB92_2:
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
	bgtu lr, r10, .LBB92_2
.LBB92_3:
	addi r3, r9, 1
	jal r0, .LBB92_5
.LBB92_4:
	addi r3, r0, 1
.LBB92_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB92_12
.LBB92_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB92_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB92_7
.LBB92_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB92_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB92_11
.LBB92_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB92_9
	jal r0, .LBB92_12
.LBB92_11:
	add r3, r8, r0
.LBB92_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB92_16
.LBB92_13:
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
	ble r1, r11, .LBB92_16
.LBB92_14:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB92_15:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB92_15
.LBB92_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_size_dec, .Lfunc_end92-pli_size_dec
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
	beq r13, r0, .LBB93_3
.LBB93_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB93_2:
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
	bgtu r7, r6, .LBB93_2
.LBB93_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB93_7
.LBB93_4:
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
	ble r1, r11, .LBB93_7
.LBB93_5:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB93_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB93_6
.LBB93_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end93:
	.size	pli_size_int, .Lfunc_end93-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB94_4
.LBB94_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 40
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -36
	addi r3, r3, 1
	addi r4, r0, 2
.LBB94_2:
	ldw r5, r1+0
	beq r5, r4, .LBB94_5
.LBB94_3:
	addi r1, r1, -40
	addi r3, r3, -1
	bge r3, r4, .LBB94_2
.LBB94_4:
	add r1, r0, r0
	jal r0, .LBB94_6
.LBB94_5:
	ldw r1, r1+12
.LBB94_6:
	jalr r0, r31, 0
.Lfunc_end94:
	.size	pli_oncode, .Lfunc_end94-pli_oncode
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
	blt r5, r4, .LBB95_6
.LBB95_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 40
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -12
	addi r5, r5, 1
	addi r6, r0, 2
.LBB95_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB95_4
.LBB95_3:
	addi r4, r4, -40
	addi r5, r5, -1
	bge r5, r6, .LBB95_2
	jal r0, .LBB95_6
.LBB95_4:
	ldw r5, r4+0
	beq r5, r0, .LBB95_6
.LBB95_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB95_7
.LBB95_6:
	add r4, r0, r0
.LBB95_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end95:
	.size	pli_onsource, .Lfunc_end95-pli_onsource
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
	blt r7, r6, .LBB96_10
.LBB96_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -12
	addi r7, r7, 1
	addi r8, r0, 2
.LBB96_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB96_4
.LBB96_3:
	addi r1, r1, -40
	addi r7, r7, -1
	bge r7, r8, .LBB96_2
	jal r0, .LBB96_10
.LBB96_4:
	ldw r7, r1+0
	beq r7, r0, .LBB96_10
.LBB96_5:
	ldw r5, r1+4
	blt r5, r6, .LBB96_12
.LBB96_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB96_8
.LBB96_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB96_12
.LBB96_8:
	add r7, r5, r0
	bge r6, r4, .LBB96_7
.LBB96_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB96_7
.LBB96_10:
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
	ble r1, r11, .LBB96_12
.LBB96_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB96_11
.LBB96_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end96:
	.size	pli_onsource_set, .Lfunc_end96-pli_onsource_set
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
	beq r3, r0, .LBB97_4
.LBB97_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB97_5
.LBB97_2:
	ldw r5, r5+180
	beq r5, r0, .LBB97_4
.LBB97_3:
	bne r5, r4, .LBB97_2
	jal r0, .LBB97_5
.LBB97_4:
	lui r4, %hi(pli_sysin+180)
	stw r4+%lo(pli_sysin+180), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB97_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB97_9
.LBB97_6:
	ldw r5, r5+180
	beq r5, r0, .LBB97_8
.LBB97_7:
	bne r5, r4, .LBB97_6
	jal r0, .LBB97_9
.LBB97_8:
	lui r5, %hi(pli_sysprint+180)
	stw r5+%lo(pli_sysprint+180), r3
	stw r1+%lo(pli_files), r4
.LBB97_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_start, .Lfunc_end97-pli_start
                                        # -- End function
	.globl	pli_finish                      # -- Begin function pli_finish
	.p2align	2
	.type	pli_finish,@function
pli_finish:                             # @pli_finish
# %bb.0:
	jal r0, end_line
.Lfunc_end98:
	.size	pli_finish, .Lfunc_end98-pli_finish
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
	beq r16, r0, .LBB99_20
.LBB99_1:
	addi r18, r0, 9
	addi r19, r0, 1
	addi r20, r0, 2
	addi r11, r0, 10
	lui r21, %hi(io_line)
	lui r12, %hi(.L.str.55)
	addi r12, r12, %lo(.L.str.55)
	addi r13, r0, 8
	addi r14, r0, 1002
	lui r22, %hi(on_n)
	lui r23, %hi(on_st)
	addi r24, r0, 40
	lui r25, %hi(stdin)
	jal r0, .LBB99_5
.LBB99_2:
	add r3, r1, r0
	jal r31, fclose
.LBB99_3:
	stw r16+76, r0
	stw r16+64, r0
.LBB99_4:
	ldw r16, r16+180
	beq r16, r0, .LBB99_20
.LBB99_5:
	ldw r1, r16+64
	beq r1, r0, .LBB99_4
.LBB99_6:
	ldw r1, r16+72
	andi r1, r1, 9
	bne r1, r18, .LBB99_13
.LBB99_7:
	ldw r1, r16+0
	blt r1, r19, .LBB99_13
.LBB99_8:
	ldw r1, r16+148
	bne r1, r20, .LBB99_11
.LBB99_9:
	ldw r1, r16+156
	ldw r3, r16+160
	bge r1, r3, .LBB99_18
.LBB99_10:
	ldw r3, r16+152
	addi r4, r1, 1
	stw r16+156, r4
	add r1, r3, r1
	stb r1+0, r11
	jal r0, .LBB99_12
.LBB99_11:
	ldw r4, r16+76
	add r3, r11, r0
	jal r31, putc
.LBB99_12:
	stw r16+0, r0
	ldw r1, r16+4
	addi r1, r1, 1
	stw r16+4, r1
.LBB99_13:
	ldw r1, r16+76
	ldw r3, r17+%lo(stdout)
	beq r1, r0, .LBB99_16
.LBB99_14:
	beq r1, r3, .LBB99_16
.LBB99_15:
	ldw r4, r25+%lo(stdin)
	bne r1, r4, .LBB99_2
.LBB99_16:
	bne r1, r3, .LBB99_3
.LBB99_17:
	jal r31, fflush
	jal r0, .LBB99_3
.LBB99_18:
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
	ble r1, r15, .LBB99_12
.LBB99_19:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r22+%lo(on_n)
	bgt r1, r15, .LBB99_19
	jal r0, .LBB99_12
.LBB99_20:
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
.Lfunc_end99:
	.size	end_line, .Lfunc_end99-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB100_5
.LBB100_1:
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
	ble r1, r11, .LBB100_4
.LBB100_2:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB100_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB100_3
.LBB100_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB100_5:
	jalr r0, r31, 0
.Lfunc_end100:
	.size	pli_end_main, .Lfunc_end100-pli_end_main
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
	bne r3, r0, .LBB101_4
.LBB101_1:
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
	jal r31, end_line
	add r3, r0, r0
	jal r31, exit
.Lfunc_end101:
	.size	pli_stop, .Lfunc_end101-pli_stop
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
	bne r1, r0, .LBB102_4
.LBB102_1:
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
	ble r1, r12, .LBB102_4
.LBB102_2:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB102_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB102_3
.LBB102_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_alloc, .Lfunc_end102-pli_alloc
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
	bne r3, r0, .LBB103_4
.LBB103_1:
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
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end103:
	.size	pli_free, .Lfunc_end103-pli_free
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
	ble r3, r4, .LBB104_5
.LBB104_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.30)
	addi r13, r13, %lo(.L.str.30)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 40
	jal r0, .LBB104_3
.LBB104_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB104_5
.LBB104_3:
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
	ble r1, r16, .LBB104_2
.LBB104_4:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r16, .LBB104_4
	jal r0, .LBB104_2
.LBB104_5:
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
.Lfunc_end104:
	.size	pli_area_alloc, .Lfunc_end104-pli_area_alloc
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
	blt r14, r0, .LBB105_2
.LBB105_1:
	ldw r1, r11+0
	blt r14, r1, .LBB105_5
.LBB105_2:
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
	ble r1, r13, .LBB105_5
.LBB105_3:
	lui r16, %hi(on_st)
	addi r17, r0, 40
.LBB105_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r13, .LBB105_4
.LBB105_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB105_7
.LBB105_6:
	stw r11+4, r14
.LBB105_7:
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
.Lfunc_end105:
	.size	pli_area_free, .Lfunc_end105-pli_area_free
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_area_init, .Lfunc_end106-pli_area_init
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
	ble r5, r1, .LBB107_5
.LBB107_1:
	lui r14, %hi(.L.str.32)
	addi r14, r14, %lo(.L.str.32)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 40
	jal r0, .LBB107_3
.LBB107_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB107_5
.LBB107_3:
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
	ble r1, r17, .LBB107_2
.LBB107_4:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r17, .LBB107_4
	jal r0, .LBB107_2
.LBB107_5:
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
.Lfunc_end107:
	.size	pli_area_copy, .Lfunc_end107-pli_area_copy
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
	ble r1, r11, .LBB108_3
.LBB108_1:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB108_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB108_2
.LBB108_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end108:
	.size	pli_select_error, .Lfunc_end108-pli_select_error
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
	.size	pli_no_return, .Lfunc_end109-pli_no_return
                                        # -- End function
	.globl	pli_eout_int                    # -- Begin function pli_eout_int
	.p2align	2
	.type	pli_eout_int,@function
pli_eout_int:                           # @pli_eout_int
# %bb.0:
	addi sp, sp, -368
	stw sp+0, lr
	stw sp+364, r11
	stw sp+360, r12
	stw sp+356, r13
	stw sp+352, r14
	stw sp+348, r15
	stw sp+344, r16
	stw sp+340, r17
	stw sp+336, r18
	stw sp+332, r19
	stw sp+328, r20
	stw sp+324, r21
	add r14, r7, r0
	add r13, r6, r0
	add r11, r4, r0
	add r12, r3, r0
	srli r1, r5, 31
	stw sp+140, r1
	stw sp+144, r0
	lui r3, 838861
	beq r5, r0, .LBB110_3
.LBB110_1:
	srai r1, r5, 31
	xor r4, r5, r1
	sub r1, r4, r1
	addi r4, sp, 140
	addi r4, r4, 12
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r10, r0, 0
	add r15, r1, r0
	add lr, r0, r0
.LBB110_2:
	srli r16, r15, 1
	slli r17, lr, 31
	or  r16, r16, r17
	srli r17, lr, 1
	add r18, r16, r17
	sltu r19, r18, r16
	add r18, r18, r19
	mulhu r19, r18, r6
	and r20, r19, r7
	srli r19, r19, 2
	add r19, r20, r19
	sub r18, r18, r19
	sub r19, r16, r18
	mul r20, r19, r8
	mulhu r21, r19, r6
	add r20, r21, r20
	sltu r16, r16, r18
	sub r16, r17, r16
	mul r16, r16, r6
	add r16, r20, r16
	mul r17, r19, r6
	slli r18, r19, 1
	sub r18, r15, r18
	ldw r19, sp+144
	addi r20, r19, 1
	stw sp+144, r20
	add r19, r4, r19
	stb r19+0, r18
	sgtu r15, r15, r9
	sne r18, lr, r10
	xor r15, r15, r18
	seq lr, lr, r10
	and lr, r15, lr
	xor r18, r18, lr
	add r15, r17, r0
	add lr, r16, r0
	bne r18, r0, .LBB110_2
	jal r0, .LBB110_4
.LBB110_3:
	add r1, r0, r0
.LBB110_4:
	add r4, r0, r0
	stw sp+148, r0
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r17, r0, 0
	add r10, r0, r0
.LBB110_5:
	srli r3, r1, 1
	slli lr, r4, 31
	or  r3, r3, lr
	srli lr, r4, 1
	add r15, r3, lr
	sltu r16, r15, r3
	add r15, r15, r16
	mulhu r16, r15, r6
	and r18, r16, r7
	srli r16, r16, 2
	add r16, r18, r16
	sub r15, r15, r16
	sub r16, r3, r15
	mul r18, r16, r8
	mulhu r19, r16, r6
	add r18, r19, r18
	sltu r3, r3, r15
	sub r3, lr, r3
	mul r3, r3, r6
	add lr, r18, r3
	mul r15, r16, r6
	slli r3, r16, 1
	sub r3, r1, r3
	ori  r16, r3, 48
	addi r3, r10, 1
	addi r18, sp, 232
	add r10, r18, r10
	stb r10+0, r16
	sgtu r1, r1, r9
	sne r10, r4, r17
	xor r1, r1, r10
	seq r4, r4, r17
	and r1, r1, r4
	xor r16, r10, r1
	add r10, r3, r0
	add r1, r15, r0
	add r4, lr, r0
	bne r16, r0, .LBB110_5
.LBB110_6:
	addi r15, r13, 3
	addi r18, r0, 1
	addi r1, sp, 92
	blt r15, r18, .LBB110_9
.LBB110_7:
	addi r4, r0, 32
	add r6, r15, r0
.LBB110_8:
	stb r1+0, r4
	addi r6, r6, -1
	addi r1, r1, 1
	bne r6, r0, .LBB110_8
.LBB110_9:
	addi r1, sp, 92
	add r1, r1, r13
	addi r6, sp, 232
	add r7, r0, r0
.LBB110_10:
	ldbu r4, r6+0
	add r8, r1, r7
	stb r8+2, r4
	addi r4, r7, -1
	add r8, r3, r7
	addi r6, r6, 1
	add r7, r4, r0
	bne r8, r18, .LBB110_10
.LBB110_11:
	addi r19, r0, -1
	bgt r5, r19, .LBB110_14
.LBB110_12:
	add r1, r13, r4
	addi r1, r1, 3
	blt r1, r18, .LBB110_14
.LBB110_13:
	addi r1, sp, 92
	add r1, r1, r13
	add r1, r1, r4
	addi r3, r0, 45
	stb r1+2, r3
.LBB110_14:
	addi r16, sp, 232
	addi r4, sp, 140
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r4, sp+236
	blt r4, r18, .LBB110_17
.LBB110_15:
	addi r1, sp, 232
	addi r5, r1, 11
	addi r6, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB110_16:
	add r7, r4, r0
	addi r4, r4, -1
	mul r8, r1, r6
	mulhu r1, r1, r6
	mul r3, r3, r6
	add r9, r5, r7
	ldbu r9, r9+0
	add r3, r1, r3
	add r1, r8, r9
	sltu r8, r1, r8
	add r3, r3, r8
	bgtu r7, r18, .LBB110_16
	jal r0, .LBB110_18
.LBB110_17:
	add r1, r0, r0
	add r3, r0, r0
.LBB110_18:
	addi r4, r0, 64
	slt r4, r14, r4
	sub r4, r0, r4
	xori r5, r14, 64
	and r4, r5, r4
	xori r9, r4, 64
	addi r4, sp, 28
	blt r14, r18, .LBB110_21
.LBB110_19:
	addi r5, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
.LBB110_20:
	srl r8, r1, r5
	xori r10, r5, 31
	sll r10, r6, r10
	or  r8, r8, r10
	addi r10, r5, -32
	srl r10, r3, r10
	xor r10, r10, r8
	sgtu lr, r5, r7
	and r10, r10, lr
	xor r8, r8, r10
	andi r8, r8, 1
	seq r8, r8, r17
	xori r8, r8, 49
	stb r4+0, r8
	addi r5, r5, -1
	addi r4, r4, 1
	bne r5, r19, .LBB110_20
.LBB110_21:
	addi sp, sp, -16
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r13
	addi r5, sp, 156
	addi r6, sp, 108
	addi r8, sp, 44
	add r3, r12, r0
	add r4, r11, r0
	add r7, r15, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r21, sp+324
	ldw r20, sp+328
	ldw r19, sp+332
	ldw r18, sp+336
	ldw r17, sp+340
	ldw r16, sp+344
	ldw r15, sp+348
	ldw r14, sp+352
	ldw r13, sp+356
	ldw r12, sp+360
	ldw r11, sp+364
	ldw lr, sp+0
	addi sp, sp, 368
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_eout_int, .Lfunc_end110-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI111_0,@object
.LCPI111_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI111_0, 8
	.text
	.p2align	2
	.type	eout,@function
eout:                                   # @eout
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1600
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1604, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1600, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1596, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1592, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1588, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1584, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1580, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1576, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1572, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1568, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1564, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1560, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1556, r23
	add r11, r3, r0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1608
	ldw r3, r4+0
	addi r3, r3, -1
	addi r19, r0, 5
	bleu r3, r19, .LBB111_1
	jal r0, .LBB111_188
.LBB111_1:
	add r15, r7, r0
	add r16, r6, r0
	ldw r17, r4+4
	ldw r18, r4+8
	ldw r12, r4+20
	slli r3, r3, 2
	lui r6, %hi(.LJTI111_0)
	addi r6, r6, %lo(.LJTI111_0)
	add r3, r6, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB111_2:
	addi r14, r0, 0
	sgt r15, r18, r14
	sub r1, r0, r15
	and r13, r18, r1
	ldw r1, r5+0
	beq r1, r0, .LBB111_43
.LBB111_3:
	ldw r3, r5+4
	addi r1, r0, 1
	blt r3, r1, .LBB111_51
.LBB111_4:
	addi r1, r5, 12
	addi r4, r3, -1
.LBB111_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r16, r4, r14
	bne r4, r0, .LBB111_7
.LBB111_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB111_5
.LBB111_7:
	ldw r1, r5+8
	ble r1, r13, .LBB111_58
	jal r0, .LBB111_52
.LBB111_8:
	add r13, r9, r0
	ldw r1, r4+16
	addi r3, r0, 1
	sgt r4, r1, r3
	sub r4, r0, r4
	xori r1, r1, 1
	and r1, r1, r4
	xori r12, r1, 1
	add r1, r9, r12
	addi r1, r1, -1
	div r1, r1, r12
	mul r4, r1, r12
	mul r5, r12, r17
	sle r4, r4, r5
	addi r5, r0, 0
	slt r5, r17, r5
	xor r6, r1, r17
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r17, r4
	xor r1, r1, r4
	sub r5, r0, r5
	and r1, r1, r5
	xor r16, r4, r1
	and r1, r6, r5
	xor r15, r17, r1
	blt r16, r3, .LBB111_37
.LBB111_9:
	add r14, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.54)
	addi r18, r18, %lo(.L.str.54)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB111_11
.LBB111_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB111_38
.LBB111_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB111_13
.LBB111_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB111_10
.LBB111_13:
	slli r3, r3, 1
	bge r1, r13, .LBB111_12
.LBB111_14:
	add r5, r14, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB111_12
.LBB111_15:
	ldw r3, r4+12
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 64
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1132
	add r4, r5, r0
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB111_41
.LBB111_16:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1132
	addi r1, r0, 1
	bge r12, r1, .LBB111_17
	jal r0, .LBB111_188
.LBB111_17:
	addi r13, sp, 64
.LBB111_18:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB111_18
	jal r0, .LBB111_188
.LBB111_19:
	addi r1, r0, 0
	slt r1, r17, r1
	xor r3, r15, r17
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r17, r1
	addi r1, r0, 1
	bge r12, r1, .LBB111_20
	jal r0, .LBB111_188
.LBB111_20:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB111_22
.LBB111_21:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB111_22
	jal r0, .LBB111_188
.LBB111_22:
	add r4, r13, r0
	bge r14, r15, .LBB111_21
.LBB111_23:
	add r1, r16, r14
	ldbu r4, r1+0
	jal r0, .LBB111_21
.LBB111_24:
	addi r1, r1, 4
	ldw r21, r1+0
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1608
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1616
	lui r14, %hi(.LCPI111_0)
	addi r14, r14, %lo(.LCPI111_0)
	add r16, r10, r0
	beq r10, r0, .LBB111_44
.LBB111_25:
	add r19, r5, r0
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r1, r20, r4
	fneg.d r4, r20
	xor r3, r5, r21
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r21, r3
	xor r3, r4, r20
	and r1, r3, r1
	xor r6, r20, r1
	lui r5, %hi(.L.str.85)
	addi r5, r5, %lo(.L.str.85)
	addi r13, sp, 64
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r3, r13, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB111_27
.LBB111_26:
	addi r3, r3, 1
.LBB111_27:
	ldbu r6, r3+-1
	beq r6, r1, .LBB111_26
.LBB111_28:
	beq r6, r0, .LBB111_35
.LBB111_29:
	beq r6, r4, .LBB111_35
.LBB111_30:
	addi r7, r5, 1
	addi r8, sp, 24
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB111_26
.LBB111_31:
	ldw r1, r11+148
	beq r1, r0, .LBB111_48
.LBB111_32:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB111_188
.LBB111_33:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB111_34:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB111_34
	jal r0, .LBB111_188
.LBB111_35:
	addi r1, sp, 24
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB111_83
.LBB111_36:
	jal r31, atoi
	add r13, r1, r0
	jal r0, .LBB111_84
.LBB111_37:
	add r16, r0, r0
.LBB111_38:
	ble r15, r16, .LBB111_188
.LBB111_39:
	sub r13, r15, r16
	addi r12, r0, 32
.LBB111_40:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB111_40
	jal r0, .LBB111_188
.LBB111_41:
	addi r4, r0, 63
.LBB111_42:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB111_188
.LBB111_43:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB111_58
	jal r0, .LBB111_52
.LBB111_44:
	addi r3, sp, 64
	addi r1, r0, 92
	add r13, r5, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, memcpy
	ldw r5, sp+68
	addi r6, r0, 1
	blt r5, r6, .LBB111_85
.LBB111_45:
	addi r1, sp, 64
	addi r7, r1, 11
	add r1, r13, r0
	add r3, r16, r0
.LBB111_46:
	add r4, r5, r0
	addi r5, r5, -1
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r0, .LBB111_87
.LBB111_47:
	stw sp+68, r5
	bgtu r4, r6, .LBB111_46
	jal r0, .LBB111_86
.LBB111_48:
	addi r1, r0, 1
	blt r15, r1, .LBB111_50
.LBB111_49:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r15, r15, -1
	addi r16, r16, 1
	bne r15, r0, .LBB111_49
.LBB111_50:
	addi r4, r0, 1
	add r3, r11, r0
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1556
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1560
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1564
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1600
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1604
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1608
	jal r0, pli_put_skip
.LBB111_51:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB111_58
.LBB111_52:
	addi r3, r0, -1
	xor r3, r13, r3
	add r1, r1, r3
	ldw r3, r5+4
	bge r1, r3, .LBB111_58
.LBB111_53:
	addi r20, r5, 12
	add r1, r20, r1
	ldbu r22, r1+0
	add r3, r5, r0
	add r4, r13, r0
	add r21, r5, r0
	jal r31, dec_rescale
	add r4, r21, r0
	bltu r22, r19, .LBB111_59
.LBB111_54:
	ldw r1, r4+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r5, r0, 80
	add r6, r0, r0
.LBB111_55:
	beq r1, r6, .LBB111_140
.LBB111_56:
	add r7, r20, r6
	ldbu r8, r7+0
	bleu r8, r3, .LBB111_141
.LBB111_57:
	stb r7+0, r0
	addi r6, r6, 1
	bne r6, r5, .LBB111_55
	jal r0, .LBB111_59
.LBB111_58:
	add r3, r5, r0
	add r4, r13, r0
	add r14, r5, r0
	jal r31, dec_rescale
	add r4, r14, r0
.LBB111_59:
	ldw r1, r4+4
	addi r14, r0, 1
	blt r1, r14, .LBB111_63
.LBB111_60:
	addi r3, r4, 11
.LBB111_61:
	add r5, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB111_65
.LBB111_62:
	addi r1, r5, -1
	stw r4+4, r1
	bgtu r5, r14, .LBB111_61
	jal r0, .LBB111_64
.LBB111_63:
	bne r1, r0, .LBB111_65
.LBB111_64:
	stw r4+0, r0
.LBB111_65:
	addi r1, r17, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB111_69
.LBB111_66:
	blt r17, r14, .LBB111_188
.LBB111_67:
	addi r12, r0, 42
.LBB111_68:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_68
	jal r0, .LBB111_188
.LBB111_69:
	or  r1, r15, r16
	beq r1, r0, .LBB111_77
.LBB111_70:
	ble r18, r0, .LBB111_120
.LBB111_71:
	beq r16, r0, .LBB111_122
.LBB111_72:
	addi r1, r13, 2
	ble r17, r1, .LBB111_142
.LBB111_73:
	addi r1, r0, 17
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r5, r3, -2
	sub r1, r5, r13
	ble r1, r0, .LBB111_142
.LBB111_74:
	sub r5, r17, r5
	addi r6, r0, 3
	blt r5, r6, .LBB111_189
.LBB111_75:
	sub r3, r17, r3
	addi r6, r0, 66
	add r5, r0, r0
.LBB111_76:
	add r7, r5, r0
	addi r5, r5, 1
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r8, r9, 1132
	add r7, r8, r7
	stb r7+0, r6
	bne r3, r5, .LBB111_76
	jal r0, .LBB111_190
.LBB111_77:
	addi r1, r0, 15
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r17, r3
	addi r5, r3, -1
	beq r1, r0, .LBB111_80
.LBB111_78:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1132
	addi r7, r0, 66
	add r8, r1, r0
.LBB111_79:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r8, r0, .LBB111_79
.LBB111_80:
	beq r5, r0, .LBB111_133
.LBB111_81:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r1, r5, 1132
	add r5, r1, r17
	sub r1, r0, r3
	addi r3, r0, 90
	addi r6, r0, -1
.LBB111_82:
	add r7, r5, r1
	stb r7+0, r3
	addi r1, r1, 1
	bne r1, r6, .LBB111_82
	jal r0, .LBB111_132
.LBB111_83:
	add r13, r0, r0
.LBB111_84:
	add r1, r19, r0
	add r3, r16, r0
	jal r0, .LBB111_91
.LBB111_85:
	add r6, r0, r0
	add r1, r13, r0
	add r3, r16, r0
	bne r5, r0, .LBB111_90
.LBB111_86:
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	addi r3, sp, 24
	jal r31, strcpy
	add r3, r16, r0
	add r1, r13, r0
	add r13, r0, r0
	jal r0, .LBB111_91
.LBB111_87:
	addi r6, r0, 37
	sltu r6, r5, r6
	sub r6, r0, r6
	xori r5, r5, 37
	and r5, r5, r6
	xori r5, r5, 37
	addi r6, r5, 1
	addi r7, sp, 64
	add r7, r7, r4
	addi r7, r7, 11
	addi r8, sp, 24
.LBB111_88:
	ldbu r9, r7+0
	addi r9, r9, 48
	stb r8+0, r9
	addi r6, r6, -1
	addi r8, r8, 1
	addi r7, r7, -1
	bne r6, r0, .LBB111_88
.LBB111_89:
	addi r6, r5, 1
	add r5, r4, r0
.LBB111_90:
	addi r4, sp, 24
	add r4, r4, r6
	stb r4+0, r0
	ldw r4, sp+72
	addi r6, r0, -1
	xor r4, r4, r6
	add r13, r5, r4
.LBB111_91:
	beq r3, r0, .LBB111_93
.LBB111_92:
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r19, r20, r4
	jal r0, .LBB111_99
.LBB111_93:
	ldw r3, r1+0
	beq r3, r0, .LBB111_98
.LBB111_94:
	ldw r3, r1+4
	addi r19, r0, 1
	blt r3, r19, .LBB111_98
.LBB111_95:
	addi r1, r1, 12
.LBB111_96:
	ldbu r4, r1+0
	bne r4, r0, .LBB111_99
.LBB111_97:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB111_96
.LBB111_98:
	add r19, r0, r0
.LBB111_99:
	addi r23, r0, 1
	addi r1, sp, 24
	addi r21, r0, 48
	jal r0, .LBB111_101
.LBB111_100:
	addi r1, r1, 1
.LBB111_101:
	ldbu r3, r1+0
	beq r3, r21, .LBB111_100
.LBB111_102:
	beq r3, r0, .LBB111_104
.LBB111_103:
	add r23, r0, r0
	jal r0, .LBB111_100
.LBB111_104:
	addi r1, r0, -1
	sgt r1, r18, r1
	addi r3, r18, 1
	addi r14, r0, 1
	sgt r4, r15, r14
	sub r4, r0, r4
	xori r5, r15, 1
	and r4, r5, r4
	xori r4, r4, 1
	addi r15, r4, -1
	xor r3, r3, r4
	sub r1, r0, r1
	and r3, r3, r1
	xor r22, r4, r3
	xor r3, r18, r15
	and r16, r3, r1
	xori r1, r22, 33
	addi r3, r0, 33
	slt r3, r22, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r18, r1, 33
	addi r3, sp, 24
	jal r31, strlen
	blt r22, r14, .LBB111_109
.LBB111_105:
	add r3, r0, r0
	jal r0, .LBB111_107
.LBB111_106:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1516
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r18, r3, .LBB111_109
.LBB111_107:
	add r4, r21, r0
	bge r3, r1, .LBB111_106
.LBB111_108:
	addi r4, sp, 24
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB111_106
.LBB111_109:
	xor r16, r15, r16
	add r15, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB111_149
.LBB111_110:
	addi r3, sp, 24
	jal r31, strlen
	ble r1, r18, .LBB111_147
.LBB111_111:
	addi r1, sp, 24
	add r1, r1, r18
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB111_147
.LBB111_112:
	blt r22, r14, .LBB111_119
.LBB111_113:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1516
	addi r3, r1, -1
	addi r4, r0, 56
	add r1, r18, r0
.LBB111_114:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB111_146
.LBB111_115:
	stb r5+0, r21
	addi r1, r1, -1
	bgt r1, r0, .LBB111_114
.LBB111_116:
	beq r22, r14, .LBB111_119
.LBB111_117:
	add r1, r18, r0
.LBB111_118:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1516
	add r3, r3, r1
	ldbu r4, r3+-2
	stb r3+-1, r4
	addi r1, r1, -1
	bgt r1, r14, .LBB111_118
.LBB111_119:
	addi r1, r0, 49
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	stb r3+1516, r1
	addi r15, r13, 1
	jal r0, .LBB111_148
.LBB111_120:
	bne r17, r14, .LBB111_127
.LBB111_121:
	addi r4, r0, 42
	jal r0, .LBB111_42
.LBB111_122:
	addi r1, r13, 1
	ble r17, r1, .LBB111_144
.LBB111_123:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r13
	ble r3, r14, .LBB111_144
.LBB111_124:
	addi r3, r3, -2
	sub r1, r17, r1
	blt r1, r14, .LBB111_195
.LBB111_125:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1132
	addi r6, r0, 66
	add r7, r1, r0
.LBB111_126:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB111_126
	jal r0, .LBB111_196
.LBB111_127:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r17, r1
	beq r3, r0, .LBB111_130
.LBB111_128:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1132
	addi r6, r0, 66
.LBB111_129:
	stb r5+0, r6
	addi r5, r5, 1
	addi r3, r3, -1
	bne r3, r0, .LBB111_129
.LBB111_130:
	sub r1, r0, r1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1132
	add r3, r3, r17
	addi r5, r0, 45
	addi r6, r0, -1
.LBB111_131:
	add r7, r3, r1
	stb r7+0, r5
	addi r1, r1, 1
	bne r1, r6, .LBB111_131
.LBB111_132:
	add r1, r17, r1
.LBB111_133:
	addi r5, r1, 1
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r3, r6, 1132
	add r1, r3, r1
	addi r3, r0, 57
	stb r1+0, r3
.LBB111_134:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1132
	add r1, r3, r5
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 64
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1388
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB111_138
.LBB111_135:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1388
	blt r12, r14, .LBB111_188
.LBB111_136:
	addi r13, sp, 64
.LBB111_137:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB111_137
	jal r0, .LBB111_188
.LBB111_138:
	addi r12, r0, 42
.LBB111_139:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_139
	jal r0, .LBB111_188
.LBB111_140:
	add r3, r20, r1
	addi r5, r0, 1
	stb r3+0, r5
	addi r1, r1, 1
	stw r4+4, r1
	jal r0, .LBB111_59
.LBB111_141:
	addi r1, r8, 1
	stb r7+0, r1
	jal r0, .LBB111_59
.LBB111_142:
	addi r12, r0, 42
.LBB111_143:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_143
	jal r0, .LBB111_188
.LBB111_144:
	addi r12, r0, 42
.LBB111_145:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_145
	jal r0, .LBB111_188
.LBB111_146:
	addi r3, r6, 1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1516
	add r1, r4, r1
	stb r1+-1, r3
.LBB111_147:
	add r15, r13, r0
.LBB111_148:
	add r20, r19, r0
.LBB111_149:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1516
	add r1, r1, r18
	stb r1+0, r0
	sub r1, r18, r16
	xori r3, r1, 1
	sgt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r1, r1, 1
	addi r18, r0, 0
	sne r3, r16, r18
	sub r3, r17, r3
	add r4, r16, r1
	add r4, r4, r20
	sub r3, r3, r4
	addi r4, r15, -100
	addi r5, r0, -200
	bgtu r4, r5, .LBB111_153
.LBB111_150:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB111_154
.LBB111_151:
	addi r4, r0, 4
	ble r3, r4, .LBB111_154
.LBB111_152:
	addi r3, r3, -5
	addi r13, r0, 3
	jal r0, .LBB111_162
.LBB111_153:
	addi r4, r0, 3
	bgt r3, r4, .LBB111_161
.LBB111_154:
	beq r12, r0, .LBB111_158
.LBB111_155:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r0, 4
	addi r4, r0, 342
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB111_158
.LBB111_156:
	lui r15, %hi(on_st)
	addi r16, r0, 40
.LBB111_157:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB111_157
.LBB111_158:
	blt r17, r14, .LBB111_188
.LBB111_159:
	addi r12, r0, 42
.LBB111_160:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_160
	jal r0, .LBB111_188
.LBB111_161:
	addi r3, r3, -4
	addi r13, r0, 2
.LBB111_162:
	beq r3, r0, .LBB111_165
.LBB111_163:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1388
	addi r5, r0, 66
	add r6, r3, r0
.LBB111_164:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB111_164
.LBB111_165:
	beq r20, r0, .LBB111_167
.LBB111_166:
	addi r4, r3, 1
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1388
	add r3, r5, r3
	addi r5, r0, 45
	stb r3+0, r5
	jal r0, .LBB111_168
.LBB111_167:
	add r4, r3, r0
.LBB111_168:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1388
	add r6, r3, r4
	addi r3, r0, 57
	add r5, r0, r0
.LBB111_169:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB111_169
.LBB111_170:
	add r1, r4, r5
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1388
	add r6, r1, r6
	addi r7, r0, 86
	stb r6+0, r7
	beq r16, r0, .LBB111_176
.LBB111_171:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1388
	add r6, r1, r6
	addi r7, r0, 46
	stb r6+1, r7
	blt r16, r14, .LBB111_175
.LBB111_172:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1388
	add r4, r6, r4
	add r4, r4, r5
	add r5, r0, r0
.LBB111_173:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r16, r5, .LBB111_173
.LBB111_174:
	add r1, r1, r5
.LBB111_175:
	addi r1, r1, 2
	jal r0, .LBB111_177
.LBB111_176:
	addi r1, r1, 1
.LBB111_177:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r12, r3, 1388
	add r1, r12, r1
	stb r1+0, r0
	add r3, r12, r0
	jal r31, strlen
	addi r3, sp, 64
	add r4, r12, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB111_185
.LBB111_178:
	seq r1, r20, r18
	addi r1, r1, -1
	ori  r5, r1, 1
	addi r12, sp, 64
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1516
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1132
	add r3, r12, r0
	jal r31, pic_edit
	lui r1, 4
	addi r1, r1, 1036
	add r1, r12, r1
	ldw r12, r1+0
	blt r12, r14, .LBB111_181
.LBB111_179:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1132
.LBB111_180:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB111_180
.LBB111_181:
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, out_symbol
	slt r1, r15, r18
	sub r1, r0, r1
	andi r1, r1, 6
	xori r4, r1, 43
	add r3, r11, r0
	jal r31, out_symbol
	srai r1, r15, 31
	xor r3, r15, r1
	sub r4, r3, r1
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1124
	addi r1, r1, -1
	lui r3, 838861
	addi r3, r3, -819
	addi r5, r0, 10
	add r6, r13, r0
.LBB111_182:
	add r7, r6, r0
	addi r6, r6, -1
	mulhu r8, r4, r3
	srli r8, r8, 3
	mul r9, r8, r5
	sub r4, r4, r9
	ori  r4, r4, 48
	add r9, r1, r7
	stb r9+0, r4
	add r4, r8, r0
	bgtu r7, r14, .LBB111_182
.LBB111_183:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
.LBB111_184:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r12, r12, 1
	bne r13, r0, .LBB111_184
	jal r0, .LBB111_188
.LBB111_185:
	blt r17, r14, .LBB111_188
.LBB111_186:
	addi r12, r0, 42
.LBB111_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB111_187
.LBB111_188:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1556
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1560
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1564
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1600
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1604
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1608
	jalr r0, r31, 0
.LBB111_189:
	add r5, r0, r0
.LBB111_190:
	addi r6, r0, 45
.LBB111_191:
	addi r3, r5, 1
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1132
	add r5, r7, r5
	stb r5+0, r6
	addi r1, r1, -1
	add r5, r3, r0
	bne r1, r0, .LBB111_191
.LBB111_192:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r1, r5, 1132
	add r1, r1, r3
	addi r5, r0, 57
	stb r1+0, r5
	addi r6, r0, 86
	stb r1+1, r6
	addi r6, r0, 46
	stb r1+2, r6
	add r6, r0, r0
.LBB111_193:
	add r7, r1, r6
	stb r7+3, r5
	addi r6, r6, 1
	bne r18, r6, .LBB111_193
.LBB111_194:
	add r1, r3, r6
	addi r5, r1, 3
	jal r0, .LBB111_134
.LBB111_195:
	add r1, r0, r0
.LBB111_196:
	beq r3, r0, .LBB111_199
.LBB111_197:
	addi r5, r0, 90
.LBB111_198:
	add r6, r1, r0
	addi r1, r1, 1
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1132
	add r6, r7, r6
	stb r6+0, r5
	addi r3, r3, -1
	bne r3, r0, .LBB111_198
.LBB111_199:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1132
	add r6, r3, r1
	addi r3, r0, 57
	stb r6+0, r3
	addi r5, r0, 86
	stb r6+1, r5
	addi r5, r1, 3
	addi r1, r0, 46
	stb r6+2, r1
.LBB111_200:
	add r1, r5, r0
	addi r5, r5, 1
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1132
	add r1, r6, r1
	stb r1+0, r3
	addi r18, r18, -1
	bne r18, r0, .LBB111_200
	jal r0, .LBB111_134
.Lfunc_end111:
	.size	eout, .Lfunc_end111-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI111_0,@object
.LJTI111_0:
	.word	.LBB111_2
	.word	.LBB111_24
	.word	.LBB111_15
	.word	.LBB111_19
	.word	.LBB111_8
	.word	.LBB111_31
	.size	.LJTI111_0, 24
                                        # -- End function
	.text
	.globl	pli_eout_dec                    # -- Begin function pli_eout_dec
	.p2align	2
	.type	pli_eout_dec,@function
pli_eout_dec:                           # @pli_eout_dec
# %bb.0:
	addi sp, sp, -336
	stw sp+0, lr
	stw sp+332, r11
	stw sp+328, r12
	stw sp+324, r13
	stw sp+320, r14
	stw sp+316, r15
	stw sp+312, r16
	add r11, r4, r0
	add r12, r3, r0
	andi r15, r6, 255
	srli r3, r15, 1
	srli r1, r6, 8
	andi r1, r1, 255
	stw sp+136, r1
	add r1, r5, r3
	ldbu r4, r1+0
	andi r1, r4, 15
	addi r7, r0, 13
	seq r7, r1, r7
	addi r8, r0, 11
	seq r1, r1, r8
	or  r1, r7, r1
	stw sp+128, r1
	addi r1, sp, 128
	srli r4, r4, 4
	stb sp+140, r4
	beq r3, r0, .LBB112_4
.LBB112_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB112_2:
	add r9, r3, r0
	addi r3, r3, -1
	add r10, r4, r9
	ldbu r10, r10+0
	andi lr, r10, 15
	addi r13, sp, 128
	add r13, r13, r7
	stb r13+13, lr
	srli r10, r10, 4
	stb r13+14, r10
	addi r7, r7, 2
	bgtu r9, r8, .LBB112_2
.LBB112_3:
	addi r3, r7, 1
	jal r0, .LBB112_5
.LBB112_4:
	addi r3, r0, 1
.LBB112_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB112_11
.LBB112_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB112_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB112_7
.LBB112_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB112_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB112_12
.LBB112_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB112_9
.LBB112_11:
	stw sp+128, r0
.LBB112_12:
	addi r3, sp, 80
	add r4, r5, r0
	add r5, r6, r0
	jal r31, pli_dec2char
	add r13, r1, r0
	addi r1, r0, 332
	mul r1, r15, r1
	addi r1, r1, 96
	lui r3, 10486
	addi r3, r3, -983
	mulhu r16, r1, r3
	addi r14, sp, 220
	addi r4, sp, 128
	addi r5, r0, 92
	add r3, r14, r0
	jal r31, memcpy
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+224
	addi r4, r0, 1
	blt r5, r4, .LBB112_15
.LBB112_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB112_14:
	add r8, r5, r0
	addi r5, r5, -1
	mul r9, r1, r7
	mulhu r1, r1, r7
	mul r3, r3, r7
	add r10, r6, r8
	ldbu r10, r10+0
	add r3, r1, r3
	add r1, r9, r10
	sltu r9, r1, r9
	add r3, r3, r9
	bgtu r8, r4, .LBB112_14
	jal r0, .LBB112_16
.LBB112_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB112_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB112_19
.LBB112_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB112_18:
	srl lr, r1, r4
	xori r14, r4, 31
	sll r14, r6, r14
	or  lr, lr, r14
	addi r14, r4, -32
	srl r14, r3, r14
	xor r14, r14, lr
	sgtu r16, r4, r7
	and r14, r14, r16
	xor lr, lr, r14
	andi lr, lr, 1
	seq lr, lr, r8
	xori lr, lr, 49
	stb r5+0, lr
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r10, .LBB112_18
.LBB112_19:
	addi sp, sp, -16
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r15
	addi r5, sp, 144
	addi r6, sp, 96
	addi r8, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	add r7, r13, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r16, sp+312
	ldw r15, sp+316
	ldw r14, sp+320
	ldw r13, sp+324
	ldw r12, sp+328
	ldw r11, sp+332
	ldw lr, sp+0
	addi sp, sp, 336
	jalr r0, r31, 0
.Lfunc_end112:
	.size	pli_eout_dec, .Lfunc_end112-pli_eout_dec
                                        # -- End function
	.globl	pli_eout_flt                    # -- Begin function pli_eout_flt
	.p2align	2
	.type	pli_eout_flt,@function
pli_eout_flt:                           # @pli_eout_flt
# %bb.0:
	addi sp, sp, -368
	stw sp+0, lr
	stw sp+364, r11
	stw sp+360, r12
	stw sp+356, r13
	stw sp+352, r14
	stw sp+348, r15
	stw sp+344, r16
	stw sp+340, r17
	stw sp+336, r18
	stw sp+332, r19
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r17, sp, 148
	add r3, r17, r0
	jal r31, dec_from_dbl
	addi r3, sp, 84
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, pli_flt2char
	add r16, r1, r0
	addi r1, r0, 332
	mul r1, r13, r1
	addi r1, r1, 99
	lui r3, 335544
	addi r3, r3, 1311
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 5
	add r19, r1, r3
	addi r18, sp, 240
	addi r5, r0, 92
	add r3, r18, r0
	add r4, r17, r0
	jal r31, memcpy
	add r3, r18, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+244
	addi r4, r0, 1
	blt r5, r4, .LBB113_3
.LBB113_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB113_2:
	add r8, r5, r0
	addi r5, r5, -1
	mul r9, r1, r7
	mulhu r1, r1, r7
	mul r3, r3, r7
	add r10, r6, r8
	ldbu r10, r10+0
	add r3, r1, r3
	add r1, r9, r10
	sltu r9, r1, r9
	add r3, r3, r9
	bgtu r8, r4, .LBB113_2
	jal r0, .LBB113_4
.LBB113_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB113_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB113_7
.LBB113_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB113_6:
	srl lr, r1, r4
	xori r17, r4, 31
	sll r17, r6, r17
	or  lr, lr, r17
	addi r17, r4, -32
	srl r17, r3, r17
	xor r17, r17, lr
	sgtu r18, r4, r7
	and r17, r17, r18
	xor lr, lr, r17
	andi lr, lr, 1
	seq lr, lr, r8
	xori lr, lr, 49
	stb r5+0, lr
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r10, .LBB113_6
.LBB113_7:
	addi sp, sp, -16
	stw sp+4, r15
	stw sp+0, r14
	stw sp+8, r13
	addi r5, sp, 164
	addi r6, sp, 100
	addi r8, sp, 36
	addi r10, r0, 1
	add r3, r12, r0
	add r4, r11, r0
	add r7, r16, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r19, sp+332
	ldw r18, sp+336
	ldw r17, sp+340
	ldw r16, sp+344
	ldw r15, sp+348
	ldw r14, sp+352
	ldw r13, sp+356
	ldw r12, sp+360
	ldw r11, sp+364
	ldw lr, sp+0
	addi sp, sp, 368
	jalr r0, r31, 0
.Lfunc_end113:
	.size	pli_eout_flt, .Lfunc_end113-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI114_0,@object
.LCPI114_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI114_0, 8
	.text
	.p2align	2
	.type	dec_from_dbl,@function
dec_from_dbl:                           # @dec_from_dbl
# %bb.0:
	addi sp, sp, -144
	stw sp+0, lr
	stw sp+140, r11
	stw sp+136, r12
	stw sp+132, r13
	stw sp+128, r14
	stw sp+124, r15
	stw sp+120, r16
	stw sp+116, r17
	add r15, r6, r0
	add r14, r5, r0
	add r11, r3, r0
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	lui r1, %hi(.LCPI114_0)
	addi r1, r1, %lo(.LCPI114_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB114_2
.LBB114_1:
	ldw r17, sp+116
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB114_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.85)
	addi r5, r5, %lo(.L.str.85)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB114_4
.LBB114_3:
	addi r3, r3, 1
.LBB114_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB114_3
.LBB114_5:
	beq r6, r0, .LBB114_8
.LBB114_6:
	beq r6, r4, .LBB114_8
.LBB114_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB114_3
.LBB114_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB114_10
.LBB114_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB114_11
.LBB114_10:
	add r12, r0, r0
.LBB114_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB114_14
.LBB114_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB114_18
.LBB114_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB114_1
.LBB114_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB114_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB114_17
.LBB114_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB114_15
.LBB114_17:
	stw r11+8, r0
.LBB114_18:
	blt r1, r3, .LBB114_22
.LBB114_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB114_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB114_23
.LBB114_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB114_20
.LBB114_22:
	ldw r4, r11+4
	blt r4, r3, .LBB114_26
.LBB114_23:
	addi r1, r11, 11
.LBB114_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB114_1
.LBB114_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB114_24
	jal r0, .LBB114_27
.LBB114_26:
	bne r4, r0, .LBB114_1
.LBB114_27:
	stw r11+0, r0
	jal r0, .LBB114_1
.Lfunc_end114:
	.size	dec_from_dbl, .Lfunc_end114-dec_from_dbl
                                        # -- End function
	.globl	pli_eout_char                   # -- Begin function pli_eout_char
	.p2align	2
	.type	pli_eout_char,@function
pli_eout_char:                          # @pli_eout_char
# %bb.0:
	addi sp, sp, -144
	stw sp+0, lr
	stw sp+140, r11
	stw sp+136, r12
	stw sp+132, r13
	stw sp+128, r14
	stw sp+124, r15
	stw sp+120, r16
	add r15, r7, r0
	add r11, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r7
	addi r3, sp, 28
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	stw sp+24, r0
	stw sp+20, r0
	stw sp+16, r0
	ldw r1, r13+0
	addi r1, r1, -1
	addi r3, r0, 2
	bgtu r1, r3, .LBB115_3
.LBB115_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB115_3
.LBB115_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
.LBB115_3:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB115_15
.LBB115_4:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB115_10
.LBB115_5:
	blt r11, r16, .LBB115_10
.LBB115_6:
	addi r3, r0, 48
	add r4, r0, r0
.LBB115_7:
	add r5, r12, r4
	ldbu r5, r5+0
	andi r6, r5, 254
	bne r6, r3, .LBB115_12
.LBB115_8:
	addi r6, r4, 1
	add r4, r1, r4
	stb r4+0, r5
	add r4, r6, r0
	bne r11, r6, .LBB115_7
.LBB115_9:
	add r9, r11, r0
.LBB115_10:
	ldw r10, sp+16
	ldw r3, sp+24
	ldw r4, sp+20
	addi sp, sp, -16
	stw sp+4, r3
	stw sp+0, r4
	addi r3, r0, 15
	stw sp+8, r3
	addi r5, sp, 44
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	add r8, r1, r0
	add r11, r1, r0
	jal r31, eout
	addi sp, sp, 16
	add r3, r11, r0
	jal r31, free
.LBB115_11:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB115_12:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.36)
	addi r7, r7, %lo(.L.str.36)
	addi r3, r0, 1
	addi r4, r0, 615
	add r5, r15, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB115_11
.LBB115_13:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB115_14:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB115_14
	jal r0, .LBB115_11
.LBB115_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end115:
	.size	pli_eout_char, .Lfunc_end115-pli_eout_char
                                        # -- End function
	.globl	pli_eout_bits                   # -- Begin function pli_eout_bits
	.p2align	2
	.type	pli_eout_bits,@function
pli_eout_bits:                          # @pli_eout_bits
# %bb.0:
	addi sp, sp, -144
	stw sp+0, lr
	stw sp+140, r11
	stw sp+136, r12
	stw sp+132, r13
	stw sp+128, r14
	stw sp+124, r15
	stw sp+120, r16
	stw sp+116, r17
	stw sp+112, r18
	add r11, r6, r0
	add r15, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r16, r0, 1
	sgt r1, r6, r16
	sub r1, r0, r1
	xori r3, r6, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB116_9
.LBB116_1:
	add r14, r1, r0
	blt r11, r16, .LBB116_7
.LBB116_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB116_3:
	srli r6, r5, 3
	add r6, r15, r6
	ldbu r7, r6+0
	andi r8, r5, 7
	xori r9, r8, 7
	sll r7, r7, r8
	andi r7, r7, 128
	seq r7, r7, r1
	xori r7, r7, 49
	add r8, r14, r5
	stb r8+0, r7
	srli r7, r4, 31
	slli r3, r3, 1
	or  r3, r3, r7
	slli r4, r4, 1
	ldbu r6, r6+0
	srl r6, r6, r9
	andi r6, r6, 1
	or  r4, r4, r6
	addi r5, r5, 1
	bne r11, r5, .LBB116_3
.LBB116_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB116_8
.LBB116_5:
	srai r5, r3, 31
	xor r6, r4, r5
	sltu r4, r6, r5
	xor r3, r3, r5
	sub r3, r3, r5
	sub r4, r3, r4
	sub r8, r6, r5
	addi r3, sp, 20
	addi r3, r3, 12
	lui r7, 838861
	addi r5, r7, -819
	addi r6, r0, -4
	addi r7, r7, -820
	addi r9, r0, 9
.LBB116_6:
	srli r10, r8, 1
	slli lr, r4, 31
	or  r10, r10, lr
	srli lr, r4, 1
	add r15, r10, lr
	sltu r16, r15, r10
	add r15, r15, r16
	mulhu r16, r15, r5
	and r17, r16, r6
	srli r16, r16, 2
	add r16, r17, r16
	sub r15, r15, r16
	sub r16, r10, r15
	mul r17, r16, r7
	mulhu r18, r16, r5
	add r17, r18, r17
	sltu r10, r10, r15
	sub r10, lr, r10
	mul r10, r10, r5
	add r10, r17, r10
	mul lr, r16, r5
	slli r15, r16, 1
	sub r15, r8, r15
	ldw r16, sp+24
	addi r17, r16, 1
	stw sp+24, r17
	add r16, r3, r16
	stb r16+0, r15
	sgtu r8, r8, r9
	sne r15, r4, r1
	xor r8, r8, r15
	seq r4, r4, r1
	and r4, r8, r4
	xor r15, r15, r4
	add r8, lr, r0
	add r4, r10, r0
	bne r15, r0, .LBB116_6
	jal r0, .LBB116_8
.LBB116_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB116_8:
	stw sp+28, r0
	addi r1, r0, 30
	mul r1, r11, r1
	addi r1, r1, 99
	lui r3, 335544
	addi r3, r3, 1311
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 5
	add r1, r1, r3
	addi sp, sp, -16
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r1
	addi r5, sp, 36
	add r3, r13, r0
	add r4, r12, r0
	add r6, r14, r0
	add r7, r11, r0
	add r8, r14, r0
	add r9, r11, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 16
	add r3, r14, r0
	ldw r18, sp+112
	ldw r17, sp+116
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jal r0, free
.LBB116_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.35)
	addi r4, r4, %lo(.L.str.35)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end116:
	.size	pli_eout_bits, .Lfunc_end116-pli_eout_bits
                                        # -- End function
	.globl	pli_fmt_ctl                     # -- Begin function pli_fmt_ctl
	.p2align	2
	.type	pli_fmt_ctl,@function
pli_fmt_ctl:                            # @pli_fmt_ctl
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
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r6
	ldw r5, r3+148
	addi r3, r0, 11
	beq r4, r3, .LBB117_7
.LBB117_1:
	beq r5, r0, .LBB117_7
.LBB117_2:
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r6, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB117_5
.LBB117_3:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB117_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB117_4
.LBB117_5:
	add r1, r0, r0
.LBB117_6:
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
.LBB117_7:
	addi r1, r0, 1
	beq r5, r1, .LBB117_14
.LBB117_8:
	ldbu r5, r11+72
	andi r5, r5, 4
	bne r5, r0, .LBB117_14
.LBB117_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB117_5
.LBB117_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI117_0)
	addi r4, r4, %lo(.LJTI117_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB117_11:
	addi r1, r0, 1
	blt r12, r1, .LBB117_5
.LBB117_12:
	addi r13, r0, 32
.LBB117_13:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	addi r12, r12, -1
	add r1, r0, r0
	bne r12, r0, .LBB117_13
	jal r0, .LBB117_6
.LBB117_14:
	addi r1, r0, 16
	beq r4, r1, .LBB117_28
.LBB117_15:
	addi r1, r0, 12
	beq r4, r1, .LBB117_23
.LBB117_16:
	bne r4, r3, .LBB117_36
.LBB117_17:
	addi r14, r0, 1
	blt r12, r14, .LBB117_5
.LBB117_18:
	add r15, r6, r0
	addi r13, r0, -1
	addi r17, r0, -2
	add r16, r0, r0
	jal r0, .LBB117_20
.LBB117_19:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	addi r16, r16, 1
	add r1, r0, r0
	bge r16, r12, .LBB117_6
.LBB117_20:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB117_40
.LBB117_21:
	stw r11+140, r14
	bne r1, r17, .LBB117_19
.LBB117_22:
	stw r11+136, r0
	add r1, r0, r0
	blt r16, r12, .LBB117_20
	jal r0, .LBB117_6
.LBB117_23:
	addi r13, r0, 1
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r14, r0, -1
	addi r15, r0, -2
	jal r0, .LBB117_25
.LBB117_24:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	ble r12, r0, .LBB117_5
.LBB117_25:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB117_39
.LBB117_26:
	stw r11+140, r13
	bne r1, r15, .LBB117_24
.LBB117_27:
	stw r11+136, r0
	addi r12, r12, -1
	bgt r12, r0, .LBB117_25
	jal r0, .LBB117_5
.LBB117_28:
	add r3, r11, r0
	jal r31, in_peek
	addi r13, r0, -1
	beq r1, r13, .LBB117_42
.LBB117_29:
	addi r14, r0, 1
	sgt r1, r12, r14
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	ldw r1, r11+136
	beq r1, r0, .LBB117_58
.LBB117_30:
	ldw r1, r11+132
	blt r1, r12, .LBB117_59
.LBB117_31:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB117_35
.LBB117_32:
	addi r15, r0, -2
.LBB117_33:
	stw r11+140, r14
	beq r1, r15, .LBB117_57
.LBB117_34:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	add r3, r11, r0
	jal r31, in_peek
	bne r1, r13, .LBB117_33
.LBB117_35:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB117_58
.LBB117_36:
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r6, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB117_5
.LBB117_37:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB117_38:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB117_38
	jal r0, .LBB117_5
.LBB117_39:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB117_5
.LBB117_40:
	beq r16, r0, .LBB117_42
.LBB117_41:
	add r5, r15, r0
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	jal r31, pli_raise
	add r1, r13, r0
	jal r0, .LBB117_6
.LBB117_42:
	add r3, r11, r0
	jal r31, end_of_data
	add r1, r13, r0
	jal r0, .LBB117_6
.LBB117_43:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB117_5
.LBB117_44:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_line
	jal r0, .LBB117_5
.LBB117_45:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB117_5
.LBB117_46:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB117_5
.LBB117_47:
	blt r12, r1, .LBB117_49
.LBB117_48:
	ldw r3, r11+12
	ble r12, r3, .LBB117_50
.LBB117_49:
	add r12, r1, r0
.LBB117_50:
	ldw r1, r11+0
	addi r13, r12, -1
	bge r1, r13, .LBB117_53
.LBB117_51:
	addi r12, r0, 32
.LBB117_52:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB117_52
	jal r0, .LBB117_6
.LBB117_53:
	bltu r1, r12, .LBB117_5
.LBB117_54:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r13, .LBB117_5
.LBB117_55:
	addi r12, r0, 32
.LBB117_56:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB117_56
	jal r0, .LBB117_6
.LBB117_57:
	stw r11+136, r0
.LBB117_58:
	add r1, r0, r0
.LBB117_59:
	addi r3, r12, -1
	bge r1, r3, .LBB117_5
.LBB117_60:
	xor r1, r1, r13
	add r12, r1, r12
	addi r15, r0, -3
	addi r16, r0, -2
	jal r0, .LBB117_63
.LBB117_61:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
.LBB117_62:
	addi r12, r12, -1
	add r1, r0, r0
	beq r12, r0, .LBB117_6
.LBB117_63:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r15, .LBB117_5
.LBB117_64:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB117_62
.LBB117_65:
	stw r11+140, r14
	bne r1, r16, .LBB117_61
.LBB117_66:
	stw r11+136, r0
	jal r0, .LBB117_62
.Lfunc_end117:
	.size	pli_fmt_ctl, .Lfunc_end117-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI117_0,@object
.LJTI117_0:
	.word	.LBB117_11
	.word	.LBB117_46
	.word	.LBB117_44
	.word	.LBB117_45
	.word	.LBB117_43
	.word	.LBB117_47
	.size	.LJTI117_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB118_27
.LBB118_1:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	stw sp+20, r17
	add r13, r4, r0
	add r11, r3, r0
	ldw r1, r3+24
	addi r12, r0, 1
	blt r1, r12, .LBB118_6
.LBB118_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB118_4
.LBB118_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB118_7
.LBB118_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB118_3
.LBB118_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB118_3
.LBB118_6:
	add r5, r0, r0
.LBB118_7:
	bge r5, r13, .LBB118_13
.LBB118_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB118_26
.LBB118_9:
	ldw r3, r11+28
	beq r3, r12, .LBB118_26
.LBB118_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB118_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB118_23
.LBB118_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB118_11
	jal r0, .LBB118_26
.LBB118_13:
	blt r13, r12, .LBB118_26
.LBB118_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB118_16
.LBB118_15:
	addi r16, r16, 1
	beq r16, r13, .LBB118_26
.LBB118_16:
	ldw r1, r11+24
	blt r1, r12, .LBB118_15
.LBB118_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB118_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB118_20
.LBB118_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB118_18
	jal r0, .LBB118_15
.LBB118_20:
	blt r5, r0, .LBB118_15
.LBB118_21:
	addi r17, r5, -1
.LBB118_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB118_22
	jal r0, .LBB118_15
.LBB118_23:
	blt r5, r0, .LBB118_26
.LBB118_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB118_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB118_25
.LBB118_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB118_27:
	jalr r0, r31, 0
.Lfunc_end118:
	.size	tab, .Lfunc_end118-tab
                                        # -- End function
	.globl	pli_ein                         # -- Begin function pli_ein
	.p2align	2
	.type	pli_ein,@function
pli_ein:                                # @pli_ein
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1280
	stw sp+0, lr
	stw sp+4, fp
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1284, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1280, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1276, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1272, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1268, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1264, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1260, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1256, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1252, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1248, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1244, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1240, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1236, r23
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1232, r24
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1228, r25
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1224, r26
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1220, r27
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1216, r28
	add r11, r6, r0
	add r13, r5, r0
	add r14, r3, r0
	ldw r23, r4+0
	addi r1, r0, 6
	bne r23, r1, .LBB119_5
.LBB119_1:
	ldw r1, r14+148
	beq r1, r0, .LBB119_97
.LBB119_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	addi r12, r0, -1
	ble r1, r11, .LBB119_122
.LBB119_3:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB119_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB119_4
	jal r0, .LBB119_122
.LBB119_5:
	ldw r26, r4+8
	ldw r17, r4+16
	addi r12, r0, 3
	bne r23, r12, .LBB119_11
.LBB119_6:
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	addi r3, sp, 76
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB119_106
.LBB119_7:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 76
	add r1, r3, r1
	ldw r16, r1+0
	addi r20, r0, -1
	bgt r16, r20, .LBB119_12
.LBB119_8:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB119_121
.LBB119_9:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB119_10:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB119_10
	jal r0, .LBB119_121
.LBB119_11:
	ldw r16, r4+4
	addi r20, r0, -1
	ble r16, r20, .LBB119_8
.LBB119_12:
	beq r16, r0, .LBB119_105
.LBB119_13:
	addi r25, r0, 1
	addi r18, r0, -2
	lui r19, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r24, r0, 0
	add r27, r0, r0
	add r21, r0, r0
	jal r0, .LBB119_15
.LBB119_14:
	stw r14+136, r0
	bge r21, r16, .LBB119_20
.LBB119_15:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r20, .LBB119_107
.LBB119_16:
	stw r14+140, r25
	beq r1, r18, .LBB119_14
.LBB119_17:
	ldw r3, r14+132
	addi r3, r3, 1
	stw r14+132, r3
	addi r5, r27, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB119_19
.LBB119_18:
	seq r5, r4, r24
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r19+%lo(tokcap), r4
	add r22, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r22, r0
	stw r15+%lo(tokb), r3
	beq r3, r0, .LBB119_104
.LBB119_19:
	addi r4, r27, 1
	add r3, r3, r27
	stb r3+0, r1
	addi r21, r21, 1
	add r27, r4, r0
	blt r21, r16, .LBB119_15
.LBB119_20:
	ldw r1, r15+%lo(tokb)
	add r1, r1, r27
	stb r1+0, r0
	lui r14, %hi(pli_ein.vcap)
	ldw r1, r14+%lo(pli_ein.vcap)
	slli r3, r27, 2
	addi r4, r3, 80
	lui r21, %hi(pli_ein.vb)
	bge r1, r4, .LBB119_22
.LBB119_21:
	stw r14+%lo(pli_ein.vcap), r4
	ldw r3, r21+%lo(pli_ein.vb)
	jal r31, realloc
	stw r21+%lo(pli_ein.vb), r1
	beq r1, r0, .LBB119_104
.LBB119_22:
	stw sp+24, r26
	addi r16, r27, 1
	add r3, r16, r0
	jal r31, malloc
	beq r1, r0, .LBB119_104
.LBB119_23:
	add r18, r1, r0
	stw sp+40, r14
	seq r14, r23, r12
	ldw r4, r15+%lo(tokb)
	add r3, r1, r0
	add r5, r16, r0
	jal r31, memcpy
	lui r1, 4
	stw sp+20, r1
	addi r1, r1, 1036
	addi r3, sp, 76
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+32, r1
	sgt r1, r17, r25
	sub r1, r0, r1
	xori r3, r17, 1
	and r1, r3, r1
	xori r28, r1, 1
	sll r1, r25, r28
	stw sp+64, r1
	sub r1, r0, r14
	andi r1, r1, 55
	xori r1, r1, 604
	stw sp+48, r1
	addi r1, r28, -1
	stw sp+60, r1
	addi r16, r23, -1
	addi fp, r0, 4
	addi r1, r0, 607
	stw sp+52, r1
	addi r1, r0, 2
	stw sp+56, r1
	addi r1, r0, 5
	stw sp+44, r1
	addi r1, r0, 610
	stw sp+36, r1
	lui r1, %hi(io_line)
	stw sp+72, r1
	slli r1, r16, 2
	lui r3, %hi(.LJTI119_0)
	addi r3, r3, %lo(.LJTI119_0)
	add r1, r3, r1
	stw sp+68, r1
	addi r14, r0, 32
	stw sp+28, r18
	add r17, r18, r0
	add r26, r27, r0
	bgtu r16, fp, .LBB119_92
.LBB119_24:
	ldw r1, sp+68
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB119_25:
	ldw r5, sp+40
	ldw r1, r5+%lo(pli_ein.vcap)
	slli r3, r26, 1
	addi r4, r3, 80
	ldw r3, r21+%lo(pli_ein.vb)
	bge r1, r4, .LBB119_27
.LBB119_26:
	stw r5+%lo(pli_ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r21+%lo(pli_ein.vb), r1
.LBB119_27:
	add r5, r0, r0
	blt r26, r25, .LBB119_30
.LBB119_28:
	add r1, r17, r5
	ldbu r1, r1+0
	bne r1, r14, .LBB119_30
.LBB119_29:
	addi r5, r5, 1
	bne r26, r5, .LBB119_28
	jal r0, .LBB119_112
.LBB119_30:
	beq r5, r26, .LBB119_112
.LBB119_31:
	add r1, r17, r5
	ldbu r1, r1+0
	addi r4, r0, 45
	beq r1, r4, .LBB119_33
.LBB119_32:
	addi r6, r0, 43
	bne r1, r6, .LBB119_54
.LBB119_33:
	sne r6, r1, r4
	addi r5, r5, 1
	blt r5, r26, .LBB119_55
	jal r0, .LBB119_92
.LBB119_34:
	ldw r5, sp+32
	bne r26, r5, .LBB119_36
.LBB119_35:
	addi r3, sp, 76
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1152
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1136
	add r4, r17, r0
	jal r31, pic_valid
	bne r1, r0, .LBB119_125
.LBB119_36:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1152, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r26
	ldw r5, sp+48
	jal r0, .LBB119_95
.LBB119_37:
	add r15, r0, r0
	blt r26, r25, .LBB119_41
.LBB119_38:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB119_41
.LBB119_39:
	addi r15, r15, 1
	bne r26, r15, .LBB119_38
.LBB119_40:
	add r22, r0, r0
	jal r0, .LBB119_49
.LBB119_41:
	add r22, r0, r0
	bge r15, r26, .LBB119_50
.LBB119_42:
	add r1, r17, r15
	ldbu r3, r1+0
	beq r3, r14, .LBB119_50
.LBB119_43:
	jal r31, toupper
	add r18, r1, r0
	lui r19, %hi(.L.str.54)
	addi r19, r19, %lo(.L.str.54)
	add r3, r19, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r24
	sne r4, r18, r24
	sub r1, r1, r19
	xor r1, r1, r20
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r1, r1, r20
	blt r1, r0, .LBB119_92
.LBB119_44:
	ldw r3, sp+64
	bge r1, r3, .LBB119_92
.LBB119_45:
	ldw r4, r21+%lo(pli_ein.vb)
	add r3, r22, r28
	add r4, r4, r22
	ldw r5, sp+60
.LBB119_46:
	srl r6, r1, r5
	andi r6, r6, 1
	seq r6, r6, r24
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r20, .LBB119_46
.LBB119_47:
	addi r15, r15, 1
	add r22, r3, r0
	bne r15, r26, .LBB119_42
.LBB119_48:
	add r22, r3, r0
.LBB119_49:
	add r15, r26, r0
	jal r0, .LBB119_53
.LBB119_50:
	bge r15, r26, .LBB119_53
.LBB119_51:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB119_53
.LBB119_52:
	addi r15, r15, 1
	blt r15, r26, .LBB119_51
.LBB119_53:
	bne r15, r26, .LBB119_92
	jal r0, .LBB119_124
.LBB119_54:
	addi r6, r0, 1
	bge r5, r26, .LBB119_92
.LBB119_55:
	add r1, r0, r0
	add r7, r0, r0
	add r10, r0, r0
	jal r0, .LBB119_58
.LBB119_56:
	addi r8, r1, 1
	addi r15, sp, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r9, r15, 1152
	add r1, r9, r1
	stb r1+0, lr
	add r1, r8, r0
.LBB119_57:
	addi r5, r5, 1
	beq r26, r5, .LBB119_65
.LBB119_58:
	add r15, r17, r5
	ldbu lr, r15+0
	andi r8, lr, 254
	addi r9, r0, 56
	beq r8, r9, .LBB119_62
.LBB119_59:
	andi r18, lr, 248
	addi r8, r0, 48
	beq r18, r8, .LBB119_62
.LBB119_60:
	bne r7, r0, .LBB119_66
.LBB119_61:
	addi r18, r0, 46
	beq lr, r18, .LBB119_63
	jal r0, .LBB119_66
.LBB119_62:
	addi r8, r0, 46
	bne lr, r8, .LBB119_64
.LBB119_63:
	addi r7, r0, 1
	addi r8, r0, 59
	bgt r1, r8, .LBB119_57
	jal r0, .LBB119_56
.LBB119_64:
	addi r10, r10, 1
	sne r7, r7, r24
	addi r8, r0, 59
	bgt r1, r8, .LBB119_57
	jal r0, .LBB119_56
.LBB119_65:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r5, r8, 1152
	add r5, r5, r1
	stb r5+0, r0
	beq r10, r0, .LBB119_92
	jal r0, .LBB119_127
.LBB119_66:
	addi r18, sp, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi lr, r18, 1152
	add lr, lr, r1
	stb lr+0, r0
	beq r10, r0, .LBB119_92
.LBB119_67:
	addi r10, r0, 2
	bne r23, r10, .LBB119_72
.LBB119_68:
	ldbu r10, r15+0
	beq r10, r14, .LBB119_72
.LBB119_69:
	addi lr, r0, 69
	beq r10, lr, .LBB119_71
.LBB119_70:
	addi lr, r0, 101
	bne r10, lr, .LBB119_77
.LBB119_71:
	addi r5, r5, 1
	add r10, r0, r0
	jal r0, .LBB119_78
.LBB119_72:
	add r18, r0, r0
.LBB119_73:
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r8, r9, 1136
	add r8, r8, r18
	stb r8+0, r0
	bge r5, r26, .LBB119_76
.LBB119_74:
	add r8, r17, r5
	ldbu r8, r8+0
	bne r8, r14, .LBB119_76
.LBB119_75:
	addi r5, r5, 1
	bne r26, r5, .LBB119_74
	jal r0, .LBB119_128
.LBB119_76:
	bne r5, r26, .LBB119_92
	jal r0, .LBB119_128
.LBB119_77:
	addi r10, r0, 1
.LBB119_78:
	bge r5, r26, .LBB119_82
.LBB119_79:
	add lr, r17, r5
	ldbu lr, lr+0
	beq lr, r4, .LBB119_81
.LBB119_80:
	addi r15, r0, 43
	bne lr, r15, .LBB119_82
.LBB119_81:
	addi r10, sp, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	stb r10+1136, lr
	addi r5, r5, 1
	addi r18, r0, 1
	jal r0, .LBB119_83
.LBB119_82:
	add r18, r0, r0
	bne r10, r0, .LBB119_92
.LBB119_83:
	bge r5, r26, .LBB119_89
.LBB119_84:
	add r10, r18, r26
	sub r10, r10, r5
.LBB119_85:
	add lr, r17, r5
	ldbu lr, lr+0
	andi r15, lr, 248
	sne r15, r15, r8
	andi r19, lr, 254
	sne r19, r19, r9
	and r15, r19, r15
	bne r15, r0, .LBB119_89
.LBB119_86:
	addi r15, r0, 11
	bgtu r18, r15, .LBB119_89
.LBB119_87:
	addi r5, r5, 1
	addi r15, r18, 1
	addi r22, sp, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r22, r22, 2047
	addi r19, r22, 1136
	add r18, r19, r18
	stb r18+0, lr
	add r18, r15, r0
	bne r26, r5, .LBB119_85
.LBB119_88:
	add r18, r10, r0
	add r5, r26, r0
	jal r0, .LBB119_90
.LBB119_89:
	beq r18, r0, .LBB119_92
.LBB119_90:
	addi r15, sp, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r15, r15, 2047
	addi r10, r15, 1136
	add r10, r10, r18
	ldbu r10, r10+-1
	andi lr, r10, 254
	beq lr, r9, .LBB119_73
.LBB119_91:
	andi r9, r10, 248
	beq r9, r8, .LBB119_73
.LBB119_92:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1152, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r26
	ldw r5, sp+52
	ldw r1, sp+56
	beq r23, r1, .LBB119_95
.LBB119_93:
	ldw r5, sp+48
	ldw r1, sp+44
	bne r23, r1, .LBB119_95
.LBB119_94:
	ldw r5, sp+36
.LBB119_95:
	ldw r1, sp+72
	ldw r6, r1+%lo(io_line)
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1152
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1136
	jal r31, conv_retry
	beq r1, r0, .LBB119_120
.LBB119_96:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1152
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r26, r1+1136
	bleu r16, fp, .LBB119_24
	jal r0, .LBB119_92
.LBB119_97:
	add r3, r14, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB119_111
.LBB119_98:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r12, .LBB119_114
.LBB119_99:
	add r15, r1, r0
	addi r16, r0, 1
	addi r17, r0, -2
	lui r18, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r20, r0, 0
	add r22, r0, r0
	jal r0, .LBB119_101
.LBB119_100:
	addi r21, r22, 1
	add r1, r1, r22
	stb r1+0, r15
	add r3, r14, r0
	jal r31, in_peek
	add r15, r1, r0
	add r22, r21, r0
	beq r1, r12, .LBB119_116
.LBB119_101:
	stw r14+140, r16
	beq r15, r17, .LBB119_115
.LBB119_102:
	ldw r1, r14+132
	addi r1, r1, 1
	stw r14+132, r1
	addi r4, r22, 2
	ldw r3, r18+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	blt r4, r3, .LBB119_100
.LBB119_103:
	seq r4, r3, r20
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r18+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r19+%lo(tokb), r1
	bne r1, r0, .LBB119_100
.LBB119_104:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB119_105:
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r13+0, r1
	stw r11+0, r0
	addi r1, r0, 5
	seq r1, r23, r1
	addi r3, r0, 4
	seq r3, r23, r3
	sub r3, r0, r3
	andi r3, r3, 2
	xori r4, r3, 3
	sub r1, r0, r1
	addi r3, r3, 1
	and r1, r3, r1
	xor r12, r4, r1
	jal r0, .LBB119_122
.LBB119_106:
	addi r12, r0, -1
	jal r0, .LBB119_122
.LBB119_107:
	beq r21, r0, .LBB119_119
.LBB119_108:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.87)
	addi r7, r7, %lo(.L.str.87)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB119_121
.LBB119_109:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB119_110:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB119_110
	jal r0, .LBB119_121
.LBB119_111:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB119_122
.LBB119_112:
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, strcpy
	ldw r16, sp+28
.LBB119_113:
	ldw r3, r21+%lo(pli_ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r11+0, r1
	add r3, r16, r0
	jal r31, free
	jal r0, .LBB119_122
.LBB119_114:
	add r21, r0, r0
	jal r0, .LBB119_116
.LBB119_115:
	stw r14+136, r0
	add r21, r22, r0
.LBB119_116:
	addi r5, r21, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r12, %hi(tokb)
	ldw r1, r12+%lo(tokb)
	blt r5, r4, .LBB119_118
.LBB119_117:
	addi r5, r0, 0
	seq r5, r4, r5
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r3+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r12+%lo(tokb), r1
	beq r1, r0, .LBB119_104
.LBB119_118:
	add r3, r1, r21
	stb r3+0, r0
	stw r13+0, r1
	stw r11+0, r21
	addi r12, r0, 1
	jal r0, .LBB119_122
.LBB119_119:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB119_121
.LBB119_120:
	ldw r3, sp+28
	jal r31, free
.LBB119_121:
	add r12, r20, r0
.LBB119_122:
	add r1, r12, r0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r28, r3+1216
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r27, r3+1220
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r26, r3+1224
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r25, r3+1228
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r24, r3+1232
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r23, r3+1236
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r22, r3+1240
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1244
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1248
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1252
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1256
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1260
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1264
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1268
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1272
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1276
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1280
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1284
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1288
	jalr r0, r31, 0
.LBB119_123:
	ldw r3, r21+%lo(pli_ein.vb)
	ldw r12, sp+28
	add r4, r12, r0
	add r5, r27, r0
	jal r31, memcpy
	stw r11+0, r27
	ldw r1, r21+%lo(pli_ein.vb)
	stw r13+0, r1
	add r3, r12, r0
	jal r31, free
	add r12, r25, r0
	jal r0, .LBB119_122
.LBB119_124:
	ldw r1, r21+%lo(pli_ein.vb)
	stw r13+0, r1
	stw r11+0, r22
	ldw r3, sp+28
	jal r31, free
	ldw r12, sp+56
	jal r0, .LBB119_122
.LBB119_125:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r3, r1+1136
	ldw r1, r21+%lo(pli_ein.vb)
	ble r3, r20, .LBB119_144
.LBB119_126:
	add r10, r0, r0
	jal r0, .LBB119_145
.LBB119_127:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	stb r5+1136, r0
	add r18, r0, r0
.LBB119_128:
	add r5, r0, r0
	bne r6, r0, .LBB119_130
.LBB119_129:
	stb r3+0, r4
	addi r5, r0, 1
.LBB119_130:
	addi r4, r0, 1
	ldw r16, sp+28
	ldw r8, sp+24
	blt r8, r4, .LBB119_139
.LBB119_131:
	bne r7, r0, .LBB119_139
.LBB119_132:
	sgt r6, r8, r24
	sub r6, r0, r6
	and r6, r8, r6
	sub r8, r1, r6
	blt r8, r4, .LBB119_142
.LBB119_133:
	blt r1, r4, .LBB119_158
.LBB119_134:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r4, r7, 1152
	addi r7, r0, 46
	jal r0, .LBB119_137
.LBB119_135:
	addi r8, r5, 1
	add r5, r3, r5
	stb r5+0, r7
.LBB119_136:
	ldbu r9, r4+0
	addi r5, r8, 1
	add r8, r3, r8
	stb r8+0, r9
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB119_158
.LBB119_137:
	beq r6, r1, .LBB119_135
.LBB119_138:
	add r8, r5, r0
	jal r0, .LBB119_136
.LBB119_139:
	blt r1, r4, .LBB119_158
.LBB119_140:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB119_141:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB119_141
	jal r0, .LBB119_158
.LBB119_142:
	add r6, r3, r5
	addi r7, r0, 46
	stb r6+0, r7
	addi r7, r5, 1
	ble r8, r20, .LBB119_152
.LBB119_143:
	add r5, r7, r0
	jal r0, .LBB119_155
.LBB119_144:
	addi r3, r0, 45
	stb r1+0, r3
	addi r10, r0, 1
.LBB119_145:
	ldw r3, sp+28
	ldw r6, sp+20
	addi r4, r6, 1028
	addi r5, sp, 76
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, r0, 1
	blt r4, r5, .LBB119_151
.LBB119_146:
	addi r5, r6, 1032
	addi r6, sp, 76
	add r5, r6, r5
	ldw r5, r5+0
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1152
	addi r7, r0, 46
	jal r0, .LBB119_149
.LBB119_147:
	addi r8, r10, 1
	add r9, r1, r10
	stb r9+0, r7
.LBB119_148:
	ldbu r9, r6+0
	addi r10, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	beq r4, r0, .LBB119_151
.LBB119_149:
	beq r5, r4, .LBB119_147
.LBB119_150:
	add r8, r10, r0
	jal r0, .LBB119_148
.LBB119_151:
	add r4, r1, r10
	stb r4+0, r0
	stw r13+0, r1
	stw r11+0, r10
	jal r31, free
	jal r0, .LBB119_122
.LBB119_152:
	sub r6, r0, r8
	sgt r8, r6, r4
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r5, r5, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB119_153:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB119_153
.LBB119_154:
	addi r5, r5, 1
.LBB119_155:
	blt r1, r4, .LBB119_158
.LBB119_156:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB119_157:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB119_157
.LBB119_158:
	beq r18, r0, .LBB119_160
.LBB119_159:
	addi r15, r5, 1
	add r1, r3, r5
	addi r4, r0, 69
	stb r1+0, r4
	add r1, r3, r15
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1136
	add r14, r3, r0
	add r3, r1, r0
	jal r31, strcpy
	add r3, r14, r0
	add r5, r15, r18
.LBB119_160:
	add r1, r3, r5
	stb r1+0, r0
	jal r0, .LBB119_113
.Lfunc_end119:
	.size	pli_ein, .Lfunc_end119-pli_ein
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI119_0,@object
.LJTI119_0:
	.word	.LBB119_25
	.word	.LBB119_25
	.word	.LBB119_34
	.word	.LBB119_123
	.word	.LBB119_37
	.size	.LJTI119_0, 20
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_parse
	.type	pic_parse,@function
pic_parse:                              # @pic_parse
# %bb.0:
	addi sp, sp, -1136
	stw sp+0, lr
	stw sp+4, fp
	stw sp+1132, r11
	stw sp+1128, r12
	stw sp+1124, r13
	stw sp+1120, r14
	stw sp+1116, r15
	stw sp+1112, r16
	stw sp+1108, r17
	stw sp+1104, r18
	stw sp+1100, r19
	stw sp+1096, r20
	stw sp+1092, r21
	stw sp+1088, r22
	stw sp+1084, r23
	stw sp+1080, r24
	stw sp+1076, r25
	stw sp+1072, r26
	stw sp+1068, r27
	stw sp+1064, r28
	lui r1, 4
	addi r6, r1, 1024
	add r6, r3, r6
	addi r7, r1, 1028
	add r7, r3, r7
	addi r8, r1, 1032
	add r8, r3, r8
	addi r9, r1, 1036
	add r9, r3, r9
	addi r10, r1, 1040
	add r10, r3, r10
	addi lr, r1, 1044
	add lr, r3, lr
	addi r1, r1, 1048
	add r11, r3, r1
	stw r6+24, r0
	stw r6+20, r0
	stw r6+16, r0
	stw r6+12, r0
	stw r6+8, r0
	stw r6+4, r0
	stw r6+0, r0
	addi r12, sp, 40
	addi r1, r0, 1024
	add r13, r0, r0
.LBB120_1:
	add r14, r12, r13
	stw r14+0, r0
	addi r13, r13, 4
	bne r13, r1, .LBB120_1
.LBB120_2:
	addi r13, r0, 1
	blt r5, r13, .LBB120_54
.LBB120_3:
	stw sp+32, r10
	addi r14, r0, 127
	addi r15, r0, 136
	addi r16, r0, 67
	addi r17, r0, 90
	addi r18, r0, 62
	addi r19, r0, 54
	lui r1, %hi(.LJTI120_1)
	addi r1, r1, %lo(.LJTI120_1)
	stw sp+36, r1
	addi r21, r0, 66
	addi r22, r0, 24
	add r25, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB120_7
.LBB120_4:
	addi r23, r23, 1
.LBB120_5:
	ldw r1, r26+132
	ldw r10, r9+0
	add r25, r10, r1
	stw r9+0, r25
.LBB120_6:
	bge r23, r5, .LBB120_56
.LBB120_7:
	ldw r1, r6+0
	bgt r1, r14, .LBB120_54
.LBB120_8:
	addi r20, r1, 1
	stw r6+0, r20
	mul r1, r1, r15
	add r26, r3, r1
	stw r26+132, r0
	add r20, r4, r23
	ldbu r20, r20+0
	addi r27, r20, -60
	bgtu r27, r18, .LBB120_30
.LBB120_9:
	add r1, r0, r0
	slli r27, r27, 2
	lui r28, %hi(.LJTI120_0)
	addi r28, r28, %lo(.LJTI120_0)
	add r27, r28, r27
	ldw r10, r27+0
	add fp, r13, r0
	add r27, r16, r0
	add r28, r17, r0
	jalr r0, r10, 0
.LBB120_10:
	addi r23, r23, 1
	addi r1, r0, 60
	stb r26+0, r1
	bge r23, r5, .LBB120_5
.LBB120_11:
	addi r25, r26, 1
.LBB120_12:
	add r10, r4, r23
	ldbu r20, r10+0
	beq r20, r1, .LBB120_14
.LBB120_13:
	bne r20, r18, .LBB120_20
	jal r0, .LBB120_4
.LBB120_14:
	addi r27, r23, 1
	bge r27, r5, .LBB120_20
.LBB120_15:
	add r27, r4, r27
	ldbu r10, r27+0
	bne r10, r1, .LBB120_17
.LBB120_16:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r1
	jal r0, .LBB120_19
.LBB120_17:
	ldbu r10, r27+0
	bne r10, r18, .LBB120_20
.LBB120_18:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r18
.LBB120_19:
	addi r23, r23, 2
	blt r23, r5, .LBB120_12
	jal r0, .LBB120_5
.LBB120_20:
	ldw r27, r26+132
	addi r10, r0, 126
	bgt r27, r10, .LBB120_54
.LBB120_21:
	addi r23, r23, 1
	addi r10, r27, 1
	stw r26+132, r10
	add r10, r25, r27
	stb r10+0, r20
	blt r23, r5, .LBB120_12
	jal r0, .LBB120_5
.LBB120_22:
	addi r27, r0, 68
	add fp, r0, r0
.LBB120_23:
	addi r1, r23, 1
	bge r1, r5, .LBB120_54
.LBB120_24:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r28, r1, -98
	bgtu r28, r22, .LBB120_34
.LBB120_25:
	add r20, r21, r0
	beq r28, r0, .LBB120_35
.LBB120_26:
	addi r10, r0, 16
	bne r28, r10, .LBB120_33
.LBB120_27:
	addi r20, r0, 82
	jal r0, .LBB120_35
.LBB120_28:
	addi r28, r0, 83
	jal r0, .LBB120_39
.LBB120_29:
	addi r28, r0, 66
	jal r0, .LBB120_39
.LBB120_30:
	addi r1, r20, -67
	andi r1, r1, 255
	bgtu r1, r13, .LBB120_37
.LBB120_31:
	seq fp, r20, r16
	add r27, r20, r0
	addi r1, r23, 1
	blt r1, r5, .LBB120_24
	jal r0, .LBB120_54
.LBB120_32:
	addi r28, r0, 86
	jal r0, .LBB120_39
.LBB120_33:
	addi r10, r0, 1
	sll r10, r10, r28
	lui r20, 4384
	addi r20, r20, 14
	and r10, r10, r20
	bne r10, r0, .LBB120_54
.LBB120_34:
	add r20, r1, r0
.LBB120_35:
	sub r1, r0, fp
	andi r1, r1, 16
	addi r1, r1, 66
	bne r20, r1, .LBB120_54
.LBB120_36:
	stb r26+0, r27
	addi r25, r25, 2
	stw r9+0, r25
	addi r1, r0, 1
	stw r11+0, r1
	addi r23, r23, 2
	jal r0, .LBB120_6
.LBB120_37:
	addi r1, r20, -36
	bgtu r1, r19, .LBB120_54
.LBB120_38:
	slli r1, r1, 2
	ldw r10, sp+36
	add r1, r10, r1
	ldw r10, r1+0
	add r28, r20, r0
	add r1, r0, r0
	jalr r0, r10, 0
.LBB120_39:
	stb r26+0, r28
	addi r23, r23, 1
	addi r1, r0, 86
	bne r28, r1, .LBB120_42
.LBB120_40:
	bne r24, r0, .LBB120_54
.LBB120_41:
	addi r24, r0, 1
	jal r0, .LBB120_6
.LBB120_42:
	addi r25, r25, 1
	stw r9+0, r25
	addi r26, r28, -36
	bgtu r26, r19, .LBB120_6
.LBB120_43:
	slli r27, r26, 2
	lui r1, %hi(.LJTI120_2)
	addi r1, r1, %lo(.LJTI120_2)
	add r1, r1, r27
	ldw r10, r1+0
	slli r1, r28, 2
	jalr r0, r10, 0
.LBB120_44:
	addi r10, r0, 1
	stw r11+0, r10
	addi r20, r28, -40
	addi r10, r0, 43
	bgtu r20, r10, .LBB120_6
.LBB120_45:
	slli r10, r20, 2
	lui r20, %hi(.LJTI120_3)
	addi r20, r20, %lo(.LJTI120_3)
	add r10, r20, r10
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB120_46:
	add r10, r12, r1
	ldw r10, r10+0
	bne r10, r0, .LBB120_49
	jal r0, .LBB120_51
.LBB120_47:
	addi r10, r0, 1
	stw lr+0, r10
	jal r0, .LBB120_49
.LBB120_48:
	addi r10, r0, 1
	ldw r20, sp+32
	stw r20+0, r10
.LBB120_49:
	ldw r10, r7+0
	addi r10, r10, 1
	stw r7+0, r10
	beq r24, r0, .LBB120_51
.LBB120_50:
	ldw r10, r8+0
	addi r10, r10, 1
	stw r8+0, r10
.LBB120_51:
	addi r10, r0, 47
	bgtu r26, r10, .LBB120_6
.LBB120_52:
	lui r10, %hi(.LJTI120_4)
	addi r10, r10, %lo(.LJTI120_4)
	add r10, r10, r27
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB120_53:
	add r1, r12, r1
	addi r10, r0, 1
	stw r1+0, r10
	jal r0, .LBB120_6
.LBB120_54:
	add r1, r0, r0
.LBB120_55:
	ldw r28, sp+1064
	ldw r27, sp+1068
	ldw r26, sp+1072
	ldw r25, sp+1076
	ldw r24, sp+1080
	ldw r23, sp+1084
	ldw r22, sp+1088
	ldw r21, sp+1092
	ldw r20, sp+1096
	ldw r19, sp+1100
	ldw r18, sp+1104
	ldw r17, sp+1108
	ldw r16, sp+1112
	ldw r15, sp+1116
	ldw r14, sp+1120
	ldw r13, sp+1124
	ldw r12, sp+1128
	ldw r11, sp+1132
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 1136
	jalr r0, r31, 0
.LBB120_56:
	ldw r1, r7+0
	addi r1, r1, -1
	addi r3, r0, 15
	sltu r1, r1, r3
	jal r0, .LBB120_55
.Lfunc_end120:
	.size	pic_parse, .Lfunc_end120-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI120_0,@object
.LJTI120_0:
	.word	.LBB120_10
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_29
	.word	.LBB120_23
	.word	.LBB120_22
	.word	.LBB120_55
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_55
	.word	.LBB120_28
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_32
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_30
	.word	.LBB120_39
	.size	.LJTI120_0, 252
	.type	.LJTI120_1,@object
.LJTI120_1:
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_55
	.word	.LBB120_39
	.size	.LJTI120_1, 220
	.type	.LJTI120_2,@object
.LJTI120_2:
	.word	.LBB120_46
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_44
	.word	.LBB120_6
	.word	.LBB120_47
	.word	.LBB120_44
	.word	.LBB120_6
	.word	.LBB120_44
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_48
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_49
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_44
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_49
	.size	.LJTI120_2, 220
	.type	.LJTI120_3,@object
.LJTI120_3:
	.word	.LBB120_46
	.word	.LBB120_6
	.word	.LBB120_49
	.word	.LBB120_46
	.word	.LBB120_6
	.word	.LBB120_46
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_49
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_49
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_46
	.size	.LJTI120_3, 176
	.type	.LJTI120_4,@object
.LJTI120_4:
	.word	.LBB120_53
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_53
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_53
	.word	.LBB120_6
	.word	.LBB120_53
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_6
	.word	.LBB120_53
	.size	.LJTI120_4, 192
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_valid
	.type	pic_valid,@function
pic_valid:                              # @pic_valid
# %bb.0:
	addi sp, sp, -336
	stw sp+0, lr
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
	add r14, r4, r0
	lui r1, 4
	addi r4, r1, 1036
	add r4, r3, r4
	ldw r4, r4+0
	add r12, r0, r0
	bne r5, r4, .LBB121_38
.LBB121_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB121_38
.LBB121_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r16, r1+0
	addi r12, r0, 1
	blt r16, r12, .LBB121_17
.LBB121_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI121_0)
	addi r9, r9, %lo(.LJTI121_0)
	addi r10, r0, 48
	addi lr, r0, 56
	add r17, r0, r0
	add r19, r0, r0
	add r18, r0, r0
	jal r0, .LBB121_6
.LBB121_4:
	ldw r20, r21+132
	add r17, r20, r17
.LBB121_5:
	addi r18, r18, 1
	bge r18, r16, .LBB121_17
.LBB121_6:
	mul r20, r18, r4
	add r21, r3, r20
	ldbu r20, r21+0
	beq r20, r5, .LBB121_5
.LBB121_7:
	beq r20, r6, .LBB121_4
.LBB121_8:
	addi r21, r20, -67
	andi r21, r21, 255
	bgtu r21, r7, .LBB121_10
.LBB121_9:
	addi r17, r17, 2
	jal r0, .LBB121_5
.LBB121_10:
	addi r21, r20, -36
	bgtu r21, r8, .LBB121_16
.LBB121_11:
	slli r21, r21, 2
	add r21, r9, r21
	ldw r21, r21+0
	jalr r0, r21, 0
.LBB121_12:
	add r21, r18, r0
	add r22, r3, r0
	beq r18, r0, .LBB121_16
.LBB121_13:
	ldbu r23, r22+0
	beq r23, r20, .LBB121_15
.LBB121_14:
	addi r22, r22, 136
	addi r21, r21, -1
	bne r21, r0, .LBB121_13
	jal r0, .LBB121_16
.LBB121_15:
	add r16, r14, r17
	ldbu r16, r16+0
	andi r20, r16, 248
	sne r20, r20, r10
	andi r21, r16, 254
	sne r21, r21, lr
	xori r22, r16, 48
	sub r20, r0, r20
	and r20, r22, r20
	sub r21, r0, r21
	and r20, r20, r21
	xor r16, r16, r20
	addi r20, r19, 1
	add r19, r15, r19
	stb r19+0, r16
	ldw r16, r1+0
	add r19, r20, r0
.LBB121_16:
	addi r17, r17, 1
	jal r0, .LBB121_5
.LBB121_17:
	addi r6, sp, 28
	add r17, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB121_37
.LBB121_18:
	addi r18, r0, 24
	lui r1, 4400
	addi r19, r1, 15
	lui r20, %hi(.Lswitch.table.pic_expand)
	addi r20, r20, %lo(.Lswitch.table.pic_expand)
	add r1, r0, r0
	add r3, r17, r0
.LBB121_19:
	addi r4, sp, 28
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r18, .LBB121_22
.LBB121_20:
	srl r6, r19, r5
	andi r6, r6, 1
	beq r6, r0, .LBB121_22
.LBB121_21:
	add r4, r5, r20
	ldbu r4, r4+0
.LBB121_22:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r18, .LBB121_25
.LBB121_23:
	srl r7, r19, r6
	andi r7, r7, 1
	beq r7, r0, .LBB121_25
.LBB121_24:
	add r5, r6, r20
	ldbu r5, r5+0
.LBB121_25:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB121_28
.LBB121_26:
	addi r1, r1, 1
	bne r13, r1, .LBB121_19
.LBB121_27:
	add r16, r12, r0
	jal r0, .LBB121_37
.LBB121_28:
	addi r16, r0, -1
	addi r17, sp, 28
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB121_29:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r18, .LBB121_32
.LBB121_30:
	srl r4, r19, r3
	andi r4, r4, 1
	beq r4, r0, .LBB121_32
.LBB121_31:
	add r1, r3, r20
	ldbu r1, r1+0
.LBB121_32:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r18, .LBB121_35
.LBB121_33:
	srl r5, r19, r4
	andi r5, r5, 1
	beq r5, r0, .LBB121_35
.LBB121_34:
	add r3, r4, r20
	ldbu r3, r3+0
.LBB121_35:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB121_39
.LBB121_36:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB121_29
.LBB121_37:
	stw r11+0, r16
.LBB121_38:
	add r1, r12, r0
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
	addi sp, sp, 336
	jalr r0, r31, 0
.LBB121_39:
	add r12, r0, r0
	jal r0, .LBB121_38
.Lfunc_end121:
	.size	pic_valid, .Lfunc_end121-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI121_0,@object
.LJTI121_0:
	.word	.LBB121_12
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_12
	.word	.LBB121_16
	.word	.LBB121_15
	.word	.LBB121_12
	.word	.LBB121_16
	.word	.LBB121_12
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_15
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_15
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_12
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_16
	.word	.LBB121_15
	.size	.LJTI121_0, 220
                                        # -- End function
	.text
	.globl	pli_pic_value                   # -- Begin function pli_pic_value
	.p2align	2
	.type	pli_pic_value,@function
pli_pic_value:                          # @pli_pic_value
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1232
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1236, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1232, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1228, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1224, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1220, r15
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	add r3, r6, r0
	jal r31, strlen
	addi r3, sp, 160
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB122_4
.LBB122_1:
	stw sp+28, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 160
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+24, r1
	addi r14, r0, 618
.LBB122_2:
	ldw r4, sp+28
	ldw r5, sp+24
	addi r3, sp, 160
	addi r6, sp, 128
	addi r7, sp, 124
	jal r31, pic_valid
	bne r1, r0, .LBB122_7
.LBB122_3:
	addi r3, sp, 28
	addi r4, sp, 24
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB122_2
	jal r0, .LBB122_17
.LBB122_4:
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r13, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB122_17
.LBB122_5:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB122_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB122_6
	jal r0, .LBB122_17
.LBB122_7:
	addi r3, sp, 32
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 160
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB122_10
.LBB122_8:
	addi r4, sp, 32
	addi r4, r4, 12
	addi r5, sp, 128
	addi r5, r5, -1
.LBB122_9:
	add r6, r3, r0
	addi r3, r3, -1
	add r7, r5, r6
	ldbu r7, r7+0
	addi r7, r7, -48
	ldw r8, sp+36
	addi r9, r8, 1
	stw sp+36, r9
	add r8, r4, r8
	stb r8+0, r7
	bgtu r6, r1, .LBB122_9
.LBB122_10:
	addi r3, r15, 1032
	addi r4, sp, 160
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+40, r3
	ldw r3, sp+124
	srli r3, r3, 31
	stw sp+32, r3
	ldw r3, sp+36
	blt r3, r1, .LBB122_14
.LBB122_11:
	addi r4, sp, 32
	addi r4, r4, 11
.LBB122_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB122_16
.LBB122_13:
	addi r3, r5, -1
	stw sp+36, r3
	bgtu r5, r1, .LBB122_12
	jal r0, .LBB122_15
.LBB122_14:
	bne r3, r0, .LBB122_16
.LBB122_15:
	stw sp+32, r0
.LBB122_16:
	addi r5, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB122_17:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1220
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1224
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1228
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1232
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1236
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1240
	jalr r0, r31, 0
.Lfunc_end122:
	.size	pli_pic_value, .Lfunc_end122-pli_pic_value
                                        # -- End function
	.globl	pli_pic_store                   # -- Begin function pli_pic_store
	.p2align	2
	.type	pli_pic_store,@function
pli_pic_store:                          # @pli_pic_store
# %bb.0:
	addi sp, sp, -384
	stw sp+0, lr
	stw sp+380, r11
	stw sp+376, r12
	stw sp+372, r13
	stw sp+368, r14
	add r9, r7, r0
	add r1, r4, r0
	add r11, r3, r0
	andi r3, r6, 255
	srli r7, r3, 1
	srli r4, r6, 8
	andi r4, r4, 255
	stw sp+284, r4
	add r4, r5, r7
	ldbu r6, r4+0
	andi r4, r6, 15
	addi r10, r0, 13
	seq r10, r4, r10
	addi lr, r0, 11
	seq r4, r4, lr
	or  r4, r10, r4
	stw sp+276, r4
	addi r4, sp, 276
	srli r6, r6, 4
	stb sp+288, r6
	beq r7, r0, .LBB123_4
.LBB123_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB123_2:
	add lr, r7, r0
	addi r7, r7, -1
	add r12, r5, lr
	ldbu r12, r12+0
	andi r13, r12, 15
	addi r14, sp, 276
	add r14, r14, r6
	stb r14+13, r13
	srli r12, r12, 4
	stb r14+14, r12
	addi r6, r6, 2
	bgtu lr, r10, .LBB123_2
.LBB123_3:
	addi r5, r6, 1
	jal r0, .LBB123_5
.LBB123_4:
	addi r5, r0, 1
.LBB123_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB123_11
.LBB123_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB123_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB123_7
.LBB123_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB123_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB123_12
.LBB123_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB123_9
.LBB123_11:
	stw sp+276, r0
.LBB123_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB123_14
.LBB123_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB123_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_pic_store, .Lfunc_end123-pli_pic_store
                                        # -- End function
	.p2align	2                               # -- Begin function edit_pic
	.type	edit_pic,@function
edit_pic:                               # @edit_pic
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1152
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1156, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1152, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1148, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1144, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1140, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1132, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1128, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1116, r21
	add r12, r8, r0
	add r11, r7, r0
	add r14, r6, r0
	add r13, r5, r0
	add r16, r4, r0
	add r15, r3, r0
	jal r31, strlen
	addi r3, sp, 56
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB124_5
.LBB124_1:
	lui r18, 4
	addi r1, r18, 1032
	addi r3, sp, 56
	add r1, r3, r1
	ldw r4, r1+0
	add r3, r16, r0
	jal r31, dec_rescale
	ldw r3, r16+4
	addi r15, r0, 1
	addi r1, r16, 11
	blt r3, r15, .LBB124_6
.LBB124_2:
	addi r4, r0, 1
.LBB124_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB124_9
.LBB124_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB124_3
	jal r0, .LBB124_8
.LBB124_5:
	add r1, r0, r0
	jal r0, .LBB124_32
.LBB124_6:
	bne r3, r0, .LBB124_10
.LBB124_7:
	add r3, r0, r0
.LBB124_8:
	stw r16+0, r0
	jal r0, .LBB124_10
.LBB124_9:
	add r3, r5, r0
.LBB124_10:
	addi r4, r18, 1028
	addi r5, sp, 56
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 24
	blt r4, r15, .LBB124_15
.LBB124_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB124_13
.LBB124_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB124_15
.LBB124_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB124_12
.LBB124_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB124_12
.LBB124_15:
	addi r1, sp, 24
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB124_20
.LBB124_16:
	ble r3, r4, .LBB124_20
.LBB124_17:
	addi r3, r0, 4
	addi r4, r0, 341
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r17, r1, r0
	lui r19, %hi(on_n)
	ldw r1, r19+%lo(on_n)
	ble r1, r17, .LBB124_20
.LBB124_18:
	lui r20, %hi(on_st)
	addi r21, r0, 40
.LBB124_19:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r17, .LBB124_19
.LBB124_20:
	ldw r1, r16+0
	beq r1, r0, .LBB124_26
.LBB124_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB124_26
.LBB124_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB124_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB124_25
.LBB124_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB124_23
	jal r0, .LBB124_26
.LBB124_25:
	add r15, r3, r0
.LBB124_26:
	addi r3, sp, 56
	addi r4, sp, 24
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB124_31
.LBB124_27:
	bne r1, r0, .LBB124_31
.LBB124_28:
	addi r3, r0, 4
	addi r4, r0, 341
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB124_31
.LBB124_29:
	lui r14, %hi(on_st)
	addi r15, r0, 40
.LBB124_30:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB124_30
.LBB124_31:
	addi r1, r18, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB124_32:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1116
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1120
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1124
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1128
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1132
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1136
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1140
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1144
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1148
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1152
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1156
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1160
	jalr r0, r31, 0
.Lfunc_end124:
	.size	edit_pic, .Lfunc_end124-edit_pic
                                        # -- End function
	.globl	pli_pic_valid                   # -- Begin function pli_pic_valid
	.p2align	2
	.type	pli_pic_valid,@function
pli_pic_valid:                          # @pli_pic_valid
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1120
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r12
	add r12, r4, r0
	add r11, r3, r0
	add r3, r4, r0
	jal r31, strlen
	addi r3, sp, 60
	add r4, r12, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB125_2
.LBB125_1:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 28
	addi r7, sp, 24
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB125_3
.LBB125_2:
	add r1, r0, r0
.LBB125_3:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1120
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1124
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1128
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_pic_valid, .Lfunc_end125-pli_pic_valid
                                        # -- End function
	.globl	pli_pic_len                     # -- Begin function pli_pic_len
	.p2align	2
	.type	pli_pic_len,@function
pli_pic_len:                            # @pli_pic_len
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1088
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1092, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1088, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1084, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1080, r14
	add r11, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB126_3
.LBB126_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 20
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB126_3
.LBB126_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 20
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB126_7
.LBB126_3:
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
	lui r1, 1
	addi r4, r1, -1090
	addi r3, r0, 8
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB126_6
.LBB126_4:
	lui r13, %hi(on_st)
	addi r14, r0, 40
.LBB126_5:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-12
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB126_5
.LBB126_6:
	add r1, r0, r0
.LBB126_7:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1080
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1084
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1088
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1092
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1096
	jalr r0, r31, 0
.Lfunc_end126:
	.size	pli_pic_len, .Lfunc_end126-pli_pic_len
                                        # -- End function
	.p2align	2                               # -- Begin function pic_expand
	.type	pic_expand,@function
pic_expand:                             # @pic_expand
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
	stw sp+16, r26
	addi r6, r0, 1
	lui r5, %hi(eb)
	addi r5, r5, %lo(eb)
	blt r4, r6, .LBB127_51
.LBB127_1:
	addi r8, r4, -1
	addi r1, r0, 3
	sub r9, r1, r4
	addi r10, r0, 40
	addi lr, r0, 56
	addi r11, r0, 48
	addi r12, r0, 41
	addi r7, r0, -1
	addi r13, r0, 60
	addi r14, r0, 10
	addi r15, r0, 2
	add r1, r0, r0
	add r16, r0, r0
	jal r0, .LBB127_3
.LBB127_2:
	bge r16, r4, .LBB127_52
.LBB127_3:
	add r17, r3, r16
	ldbu r19, r17+0
	bne r19, r10, .LBB127_15
.LBB127_4:
	addi r18, r16, 1
	bge r18, r4, .LBB127_19
.LBB127_5:
	add r18, r3, r18
	ldbu r18, r18+0
	andi r19, r18, 254
	beq r19, lr, .LBB127_7
.LBB127_6:
	andi r18, r18, 248
	bne r18, r11, .LBB127_19
.LBB127_7:
	add r19, r16, r0
	add r18, r0, r0
	jal r0, .LBB127_9
.LBB127_8:
	slli r20, r21, 24
	srai r20, r20, 24
	mul r18, r18, r14
	add r18, r18, r20
	addi r18, r18, -48
	addi r19, r19, 1
	beq r8, r19, .LBB127_19
.LBB127_9:
	add r20, r3, r19
	ldbu r21, r20+1
	andi r22, r21, 254
	beq r22, lr, .LBB127_8
.LBB127_10:
	andi r22, r21, 248
	beq r22, r11, .LBB127_8
.LBB127_11:
	bne r21, r12, .LBB127_19
.LBB127_12:
	beq r18, r0, .LBB127_50
.LBB127_13:
	addi r16, r19, 2
	bge r16, r4, .LBB127_50
.LBB127_14:
	ldbu r19, r20+2
	bne r19, r13, .LBB127_16
	jal r0, .LBB127_50
.LBB127_15:
	add r18, r6, r0
.LBB127_16:
	add r17, r3, r16
	addi r20, r19, -67
	bltu r20, r15, .LBB127_18
.LBB127_17:
	addi r20, r19, -99
	bgeu r20, r15, .LBB127_30
.LBB127_18:
	add r19, r15, r0
	add r16, r19, r16
	ble r16, r4, .LBB127_21
	jal r0, .LBB127_50
.LBB127_19:
	add r18, r6, r0
.LBB127_20:
	add r19, r6, r0
	add r16, r19, r16
	bgt r16, r4, .LBB127_50
.LBB127_21:
	addi r20, r0, 1
	blt r18, r20, .LBB127_2
.LBB127_22:
	addi r20, r0, 256
	sub r20, r20, r19
	add r21, r0, r0
	jal r0, .LBB127_24
.LBB127_23:
	addi r21, r21, 1
	beq r21, r18, .LBB127_2
.LBB127_24:
	bge r1, r20, .LBB127_50
.LBB127_25:
	add r22, r17, r0
	add r23, r19, r0
	jal r0, .LBB127_27
.LBB127_26:
	addi r1, r24, 1
	add r24, r24, r5
	stb r24+0, r25
	addi r23, r23, -1
	addi r22, r22, 1
	beq r23, r0, .LBB127_23
.LBB127_27:
	add r24, r1, r0
	ldbu r25, r22+0
	addi r1, r25, -98
	andi r1, r1, 255
	addi r26, r0, 24
	bgtu r1, r26, .LBB127_26
.LBB127_28:
	lui r26, 4400
	addi r26, r26, 15
	srl r26, r26, r1
	andi r26, r26, 1
	beq r26, r0, .LBB127_26
.LBB127_29:
	lui r25, %hi(.Lswitch.table.pic_expand)
	addi r25, r25, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r25
	ldbu r25, r1+0
	jal r0, .LBB127_26
.LBB127_30:
	bne r19, r13, .LBB127_20
.LBB127_31:
	addi r18, r16, 1
	bge r18, r4, .LBB127_50
.LBB127_32:
	add r17, r3, r18
	ldbu r19, r17+0
	addi r17, r0, 62
	beq r19, r17, .LBB127_45
.LBB127_33:
	addi r18, r16, 2
	beq r18, r4, .LBB127_50
.LBB127_34:
	add r20, r3, r18
	ldbu r20, r20+0
	bne r20, r17, .LBB127_36
.LBB127_35:
	bne r19, r13, .LBB127_45
.LBB127_36:
	addi r18, r16, 3
	beq r18, r4, .LBB127_50
.LBB127_37:
	add r18, r9, r16
	add r19, r3, r16
	add r20, r0, r0
	jal r0, .LBB127_39
.LBB127_38:
	addi r20, r20, 1
	add r21, r18, r20
	beq r21, r0, .LBB127_50
.LBB127_39:
	add r21, r19, r20
	ldbu r22, r21+3
	bne r22, r17, .LBB127_38
.LBB127_40:
	add r22, r16, r20
	addi r23, r22, 2
	ble r23, r16, .LBB127_44
.LBB127_41:
	ldbu r23, r21+2
	andi r23, r23, 255
	bne r23, r13, .LBB127_44
.LBB127_42:
	addi r23, r0, -1
	beq r20, r23, .LBB127_38
.LBB127_43:
	ldbu r21, r21+1
	bne r21, r13, .LBB127_38
.LBB127_44:
	addi r18, r22, 3
.LBB127_45:
	sub r17, r1, r16
	add r17, r17, r18
	addi r17, r17, 1
	addi r19, r0, 255
	bgt r17, r19, .LBB127_50
.LBB127_46:
	bgt r16, r18, .LBB127_2
.LBB127_47:
	addi r17, r18, 1
	sub r18, r17, r16
	add r16, r3, r16
.LBB127_48:
	add r19, r1, r0
	ldbu r20, r16+0
	addi r1, r1, 1
	add r19, r19, r5
	stb r19+0, r20
	addi r18, r18, -1
	addi r16, r16, 1
	bne r18, r0, .LBB127_48
.LBB127_49:
	add r16, r17, r0
	jal r0, .LBB127_2
.LBB127_50:
	add r1, r7, r0
	jal r0, .LBB127_53
.LBB127_51:
	add r1, r0, r0
.LBB127_52:
	add r3, r1, r5
	stb r3+0, r0
.LBB127_53:
	ldw r26, sp+16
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
	jalr r0, r31, 0
.Lfunc_end127:
	.size	pic_expand, .Lfunc_end127-pic_expand
                                        # -- End function
	.globl	pli_edit_dec                    # -- Begin function pli_edit_dec
	.p2align	2
	.type	pli_edit_dec,@function
pli_edit_dec:                           # @pli_edit_dec
# %bb.0:
	addi sp, sp, -384
	stw sp+0, lr
	stw sp+380, r11
	stw sp+376, r12
	stw sp+372, r13
	stw sp+368, r14
	add r12, r8, r0
	add r11, r3, r0
	andi r1, r7, 255
	srli r8, r1, 1
	srli r3, r7, 8
	andi r3, r3, 255
	stw sp+24, r3
	add r3, r6, r8
	ldbu r7, r3+0
	andi r3, r7, 15
	addi r9, r0, 13
	seq r9, r3, r9
	addi r10, r0, 11
	seq r3, r3, r10
	or  r3, r9, r3
	stw sp+16, r3
	addi r3, sp, 16
	srli r7, r7, 4
	stb sp+28, r7
	beq r8, r0, .LBB128_4
.LBB128_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB128_2:
	add r10, r8, r0
	addi r8, r8, -1
	add lr, r6, r10
	ldbu lr, lr+0
	andi r13, lr, 15
	addi r14, sp, 16
	add r14, r14, r7
	stb r14+13, r13
	srli lr, lr, 4
	stb r14+14, lr
	addi r7, r7, 2
	bgtu r10, r9, .LBB128_2
.LBB128_3:
	addi r6, r7, 1
	jal r0, .LBB128_5
.LBB128_4:
	addi r6, r0, 1
.LBB128_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB128_11
.LBB128_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB128_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB128_7
.LBB128_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB128_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB128_12
.LBB128_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB128_9
.LBB128_11:
	stw sp+16, r0
.LBB128_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB128_15
.LBB128_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB128_15
.LBB128_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB128_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end128:
	.size	pli_edit_dec, .Lfunc_end128-pli_edit_dec
                                        # -- End function
	.globl	pli_edit_dbl                    # -- Begin function pli_edit_dbl
	.p2align	2
	.type	pli_edit_dbl,@function
pli_edit_dbl:                           # @pli_edit_dbl
# %bb.0:
	addi sp, sp, -384
	stw sp+0, lr
	stw sp+380, r11
	stw sp+376, r12
	stw sp+372, r13
	stw sp+368, r14
	add r12, r6, r0
	add r6, r8, r0
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r3, sp, 16
	add r5, r7, r0
	jal r31, dec_from_dbl
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB129_3
.LBB129_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB129_3
.LBB129_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB129_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_edit_dbl, .Lfunc_end129-pli_edit_dbl
                                        # -- End function
	.globl	pli_edit_char                   # -- Begin function pli_edit_char
	.p2align	2
	.type	pli_edit_char,@function
pli_edit_char:                          # @pli_edit_char
# %bb.0:
	addi sp, sp, -400
	stw sp+0, lr
	stw sp+396, r11
	stw sp+392, r12
	stw sp+388, r13
	stw sp+384, r14
	add r12, r8, r0
	add r8, r7, r0
	add r1, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r5, sp, 32
	addi r6, sp, 24
	addi r7, sp, 20
	add r3, r1, r0
	add r4, r8, r0
	add r8, r12, r0
	jal r31, char_num
	ldw r1, sp+20
	beq r1, r0, .LBB130_2
.LBB130_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB130_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB130_5
.LBB130_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB130_5
.LBB130_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB130_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end130:
	.size	pli_edit_char, .Lfunc_end130-pli_edit_char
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
	bgtu r1, r3, .LBB131_3
.LBB131_1:
	lui r4, %hi(.L.str.44)
	addi r4, r4, %lo(.L.str.44)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r11, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB131_3
.LBB131_2:
	ldbu r3, r1+0
	addi r4, r0, 0
	seq r3, r3, r4
	xor r4, r11, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r11, r1, r3
.LBB131_3:
	andi r3, r12, 2
	andi r1, r12, 4
	bne r3, r0, .LBB131_5
.LBB131_4:
	addi r3, r0, 0
	seq r1, r1, r3
	lui r3, %hi(.L.str.48)
	addi r3, r3, %lo(.L.str.48)
	lui r4, %hi(.L.str.49)
	addi r4, r4, %lo(.L.str.49)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	jal r0, .LBB131_6
.LBB131_5:
	addi r3, r0, 0
	seq r1, r1, r3
	andi r4, r12, 16
	seq r3, r4, r3
	lui r4, %hi(.L.str.46)
	addi r4, r4, %lo(.L.str.46)
	lui r5, %hi(.L.str.47)
	addi r5, r5, %lo(.L.str.47)
	xor r5, r5, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	lui r4, %hi(.L.str.45)
	addi r4, r4, %lo(.L.str.45)
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r4, r4, r1
.LBB131_6:
	add r3, r11, r0
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end131:
	.size	open_dataset, .Lfunc_end131-open_dataset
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
	blt r14, r15, .LBB132_38
.LBB132_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB132_3
.LBB132_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB132_34
.LBB132_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB132_6
.LBB132_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB132_4
.LBB132_5:
	ldw r1, sp+124
	jal r0, .LBB132_7
.LBB132_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB132_15
.LBB132_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB132_12
.LBB132_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB132_11
.LBB132_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB132_8
.LBB132_10:
	addi r1, r3, 1
	jal r0, .LBB132_14
.LBB132_11:
	addi r1, r1, 1
	jal r0, .LBB132_15
.LBB132_12:
	add r1, r3, r0
	bne r3, r0, .LBB132_15
.LBB132_13:
	add r1, r0, r0
.LBB132_14:
	stw sp+120, r0
.LBB132_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB132_18
.LBB132_16:
	stw sp+28, r0
.LBB132_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB132_18:
	bne r1, r23, .LBB132_22
.LBB132_19:
	add r3, r24, r0
	blt r23, r15, .LBB132_24
.LBB132_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB132_23
.LBB132_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB132_20
	jal r0, .LBB132_24
.LBB132_22:
	bge r1, r23, .LBB132_24
	jal r0, .LBB132_2
.LBB132_23:
	bltu r4, r5, .LBB132_2
.LBB132_24:
	blt r1, r15, .LBB132_33
.LBB132_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB132_28
.LBB132_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB132_27:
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
	beq r1, r3, .LBB132_30
.LBB132_28:
	blt r3, r23, .LBB132_26
.LBB132_29:
	add r5, r0, r0
	jal r0, .LBB132_27
.LBB132_30:
	stw sp+32, r1
.LBB132_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB132_17
.LBB132_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB132_31
	jal r0, .LBB132_16
.LBB132_33:
	stw sp+32, r1
	bne r1, r0, .LBB132_17
	jal r0, .LBB132_16
.LBB132_34:
	ldw r14, r12+4
	blt r14, r15, .LBB132_38
.LBB132_35:
	addi r1, r12, 11
.LBB132_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB132_40
.LBB132_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB132_36
	jal r0, .LBB132_39
.LBB132_38:
	bne r14, r0, .LBB132_40
.LBB132_39:
	stw r12+0, r0
.LBB132_40:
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
.Lfunc_end132:
	.size	mag_divmod, .Lfunc_end132-mag_divmod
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
	blt r1, r3, .LBB133_2
.LBB133_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB133_2:
	addi r1, r0, 11
	blt r16, r1, .LBB133_8
.LBB133_3:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB133_5
	jal r0, .LBB133_9
.LBB133_4:
	ldw r1, r1+180
	beq r1, r0, .LBB133_8
.LBB133_5:
	addi r3, r1, 172
	bgtu r3, r16, .LBB133_4
.LBB133_6:
	addi r4, r1, 179
	bleu r4, r16, .LBB133_4
.LBB133_7:
	sub r4, r16, r3
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 80
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB133_12
	jal r0, .LBB133_13
.LBB133_8:
	addi r1, r16, -11
	addi r3, r0, -11
	bgtu r1, r3, .LBB133_10
.LBB133_9:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.62)
	addi r4, r4, %lo(.L.str.62)
	jal r0, .LBB133_11
.LBB133_10:
	ldw r3, r17+%lo(stderr)
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
.LBB133_11:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB133_13
.LBB133_12:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
	add r5, r11, r0
	jal r31, fprintf
.LBB133_13:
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
.Lfunc_end133:
	.size	comment, .Lfunc_end133-comment
                                        # -- End function
	.p2align	2                               # -- Begin function pic_edit
	.type	pic_edit,@function
pic_edit:                               # @pic_edit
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
	addi r7, r0, -1
	lui lr, 4
	ble r5, r7, .LBB134_2
.LBB134_1:
	addi r1, r0, 1
	jal r0, .LBB134_3
.LBB134_2:
	addi r1, lr, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r8, r0, 0
	sne r1, r1, r8
.LBB134_3:
	addi r8, lr, 1040
	add r8, r3, r8
	ldw r8, r8+0
	beq r8, r0, .LBB134_113
.LBB134_4:
	addi r8, lr, 1024
	add r8, r3, r8
	ldw r14, r8+0
	addi r11, r0, 1
	blt r14, r11, .LBB134_120
.LBB134_5:
	addi r10, r0, 0
	slt r9, r5, r10
	addi lr, lr, 1028
	add lr, r3, lr
	stw sp+20, lr
	sub r9, r0, r9
	andi lr, r9, 8
	addi lr, lr, 32
	stw sp+32, lr
	andi lr, r9, 13
	addi lr, lr, 32
	stw sp+36, lr
	andi lr, r9, 11
	xori lr, lr, 43
	stw sp+28, lr
	andi lr, r9, 6
	xori lr, lr, 43
	stw sp+24, lr
	andi r9, r9, 9
	addi r9, r9, 32
	stw sp+16, r9
	addi r16, r3, 136
	addi r17, r3, 1
	addi r18, r0, 136
	addi r19, r0, 54
	add r20, r7, r0
	add r21, r0, r0
	add r9, r0, r0
	add r22, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB134_9
.LBB134_6:
	addi lr, r0, 66
	seq lr, fp, lr
	seq r12, r9, r10
	sub lr, r0, lr
	xori r13, fp, 32
	and lr, r13, lr
	xor lr, fp, lr
	andi r13, r21, 255
	addi r14, r0, 42
	seq r13, r13, r14
	sub r13, r0, r13
	andi r13, r13, 10
	addi r13, r13, 32
	xor lr, lr, r13
	sub r12, r0, r12
	and lr, lr, r12
	xor lr, r13, lr
	add r12, r6, r22
	stb r12+0, lr
.LBB134_7:
	addi r22, r22, 1
.LBB134_8:
	ldw r14, r8+0
	addi r20, r20, -1
	addi r16, r16, 136
	addi r17, r17, 136
	bge r23, r14, .LBB134_120
.LBB134_9:
	add r27, r23, r0
	mul lr, r23, r18
	add r26, r3, lr
	ldbu fp, r26+0
	addi r15, fp, -36
	addi r23, r23, 1
	bgtu r15, r19, .LBB134_48
.LBB134_10:
	slli lr, r15, 2
	lui r13, %hi(.LJTI134_0)
	addi r13, r13, %lo(.LJTI134_0)
	add r13, r13, lr
	ldw r13, r13+0
	jalr r0, r13, 0
.LBB134_11:
	add r25, r3, r0
	add r28, r14, r0
	add r13, r0, r0
.LBB134_12:
	ldbu r12, r25+0
	seq r12, r12, fp
	add r13, r13, r12
	addi r28, r28, -1
	addi r25, r25, 136
	bne r28, r0, .LBB134_12
.LBB134_13:
	addi r25, r0, 1
	bne r13, r25, .LBB134_18
.LBB134_14:
	addi r13, r0, 36
	addi lr, r0, 44
	bgt fp, lr, .LBB134_25
.LBB134_15:
	addi lr, r0, 40
	beq fp, lr, .LBB134_32
.LBB134_16:
	addi r12, r0, 43
	add lr, r13, r0
	bne fp, r12, .LBB134_33
.LBB134_17:
	ldw lr, sp+28
	jal r0, .LBB134_33
.LBB134_18:
	addi r12, r0, 47
	bgtu r15, r12, .LBB134_48
.LBB134_19:
	lui r12, %hi(.LJTI134_1)
	addi r12, r12, %lo(.LJTI134_1)
	add r12, r12, lr
	ldw r12, r12+0
	jalr r0, r12, 0
.LBB134_20:
	add r13, r27, r0
	add r28, r3, r0
	beq r27, r0, .LBB134_23
.LBB134_21:
	ldbu r12, r28+0
	beq r12, fp, .LBB134_34
.LBB134_22:
	addi r28, r28, 136
	addi r13, r13, -1
	bne r13, r0, .LBB134_21
.LBB134_23:
	addi r9, r22, 1
	add lr, r6, r22
	addi r12, r0, 32
	stb lr+0, r12
	add r22, r9, r0
	add r9, r25, r0
	add r21, fp, r0
	jal r0, .LBB134_8
.LBB134_24:
	addi lr, r0, 90
	seq lr, fp, lr
	andi r13, r21, 255
	seq r13, r13, r10
	xor r14, fp, r21
	sub r15, r0, r13
	and r14, r14, r15
	xor r21, r21, r14
	sne r9, r9, r10
	or  r9, r13, r9
	add r13, r4, r24
	ldbu r13, r13+0
	addi r14, r0, 48
	seq r14, r13, r14
	and r9, r9, r14
	sub lr, r0, lr
	andi lr, lr, 10
	xor lr, lr, r13
	sub r14, r0, r9
	xori lr, lr, 42
	and lr, lr, r14
	xor lr, r13, lr
	add r13, r6, r22
	stb r13+0, lr
	jal r0, .LBB134_95
.LBB134_25:
	addi r12, r0, 45
	ldw lr, sp+36
	beq fp, r12, .LBB134_33
.LBB134_26:
	addi r12, r0, 83
	add lr, r13, r0
	bne fp, r12, .LBB134_33
.LBB134_27:
	ldw lr, sp+24
	jal r0, .LBB134_33
.LBB134_28:
	addi r26, r24, 1
	add r24, r4, r24
	beq r9, r0, .LBB134_80
.LBB134_29:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB134_80
.LBB134_30:
	slli r9, r9, 2
	lui lr, %hi(.LJTI134_5)
	addi lr, lr, %lo(.LJTI134_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB134_31:
	ldw r9, sp+32
	jal r0, .LBB134_79
.LBB134_32:
	ldw lr, sp+32
.LBB134_33:
	addi r12, r22, 1
	add r13, r6, r22
	stb r13+0, lr
	add r22, r12, r0
	jal r0, .LBB134_8
.LBB134_34:
	addi r12, r0, 50
	bgtu r15, r12, .LBB134_48
.LBB134_35:
	lui r12, %hi(.LJTI134_2)
	addi r12, r12, %lo(.LJTI134_2)
	add lr, r12, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB134_36:
	add r26, r4, r24
	ldbu lr, r26+0
	beq r9, r0, .LBB134_93
.LBB134_37:
	andi r9, lr, 255
	addi lr, r0, 48
	bne r9, lr, .LBB134_69
.LBB134_38:
	addi r9, r0, 1
	addi lr, r0, 32
	jal r0, .LBB134_94
.LBB134_39:
	bge r23, r14, .LBB134_59
.LBB134_40:
	add lr, r14, r20
	add r25, r16, r0
	add r15, r0, r0
.LBB134_41:
	ldbu r12, r25+0
	addi r13, r0, 62
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xor r15, r15, r12
	addi lr, lr, -1
	addi r25, r25, 136
	bne lr, r0, .LBB134_41
.LBB134_42:
	beq r15, r0, .LBB134_59
.LBB134_43:
	ldw r7, r26+132
	addi r21, r0, 60
	addi r9, r0, 1
	blt r7, r9, .LBB134_47
.LBB134_44:
	add r7, r6, r22
	add lr, r0, r0
.LBB134_45:
	add r12, r7, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r26+132
	blt lr, r12, .LBB134_45
.LBB134_46:
	add r22, r22, lr
.LBB134_47:
	add r7, r27, r0
	jal r0, .LBB134_8
.LBB134_48:
	addi lr, fp, -67
	andi lr, lr, 255
	addi r13, r0, 1
	bgtu lr, r13, .LBB134_65
.LBB134_49:
	add lr, r6, r22
	blt r5, r13, .LBB134_72
.LBB134_50:
	addi r12, r0, 32
	stb lr+0, r12
	jal r0, .LBB134_75
.LBB134_51:
	beq r9, r0, .LBB134_107
.LBB134_52:
	ldw r9, sp+20
	ldw r9, r9+0
	ble r9, r24, .LBB134_68
.LBB134_53:
	sub r9, r9, r24
	add lr, r4, r24
	add r15, r0, r0
.LBB134_54:
	ldbu r12, lr+0
	addi r13, r0, 48
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xori r15, r12, 1
	addi r9, r9, -1
	addi lr, lr, 1
	bne r9, r0, .LBB134_54
.LBB134_55:
	beq r15, r0, .LBB134_68
.LBB134_56:
	andi lr, r21, 255
	add r9, r0, r0
	addi lr, lr, -36
	addi r12, r0, 47
	bgtu lr, r12, .LBB134_108
.LBB134_57:
	slli lr, lr, 2
	lui r12, %hi(.LJTI134_3)
	addi r12, r12, %lo(.LJTI134_3)
	add lr, r12, lr
	ldw r12, lr+0
	add lr, r21, r0
	jalr r0, r12, 0
.LBB134_58:
	ldw lr, sp+32
	jal r0, .LBB134_106
.LBB134_59:
	ldw lr, r26+132
	addi r12, r0, 1
	blt lr, r12, .LBB134_8
.LBB134_60:
	add lr, r6, r22
	add r15, r0, r0
	jal r0, .LBB134_63
.LBB134_61:
	addi r13, r0, 32
.LBB134_62:
	add r12, lr, r15
	stb r12+0, r13
	addi r15, r15, 1
	ldw r12, r26+132
	bge r15, r12, .LBB134_67
.LBB134_63:
	bne r9, r0, .LBB134_61
.LBB134_64:
	add r12, r17, r15
	ldbu r13, r12+0
	jal r0, .LBB134_62
.LBB134_65:
	addi lr, r0, 41
	bne fp, lr, .LBB134_8
.LBB134_66:
	addi lr, r22, 1
	add r12, r6, r22
	ldw r13, sp+16
	stb r12+0, r13
	add r22, lr, r0
	jal r0, .LBB134_8
.LBB134_67:
	add r22, r22, r15
	jal r0, .LBB134_8
.LBB134_68:
	add r9, r11, r0
	jal r0, .LBB134_108
.LBB134_69:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB134_92
.LBB134_70:
	slli r9, r9, 2
	lui lr, %hi(.LJTI134_4)
	addi lr, lr, %lo(.LJTI134_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB134_71:
	ldw r9, sp+32
	jal r0, .LBB134_91
.LBB134_72:
	addi r13, r0, 67
	bne fp, r13, .LBB134_74
.LBB134_73:
	stb lr+0, r13
	addi r12, r0, 82
	jal r0, .LBB134_75
.LBB134_74:
	addi r12, r0, 68
	stb lr+0, r12
	addi r12, r0, 66
.LBB134_75:
	stb lr+1, r12
	addi r22, r22, 2
	jal r0, .LBB134_8
.LBB134_76:
	ldw r9, sp+28
	jal r0, .LBB134_79
.LBB134_77:
	ldw r9, sp+24
	jal r0, .LBB134_79
.LBB134_78:
	ldw r9, sp+36
.LBB134_79:
	add lr, r6, r22
	stb lr+-1, r9
.LBB134_80:
	ldbu r9, r24+0
	addi lr, r22, 1
	add r13, r6, r22
	stb r13+0, r9
	add r24, r26, r0
	add r22, lr, r0
	add r9, r0, r0
	jal r0, .LBB134_8
.LBB134_81:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	blt r9, r11, .LBB134_80
.LBB134_82:
	add r9, r6, r22
	add r13, r0, r0
.LBB134_83:
	add r14, r9, r13
	addi r15, r0, 32
	stb r14+0, r15
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB134_83
.LBB134_84:
	blt r14, r11, .LBB134_80
.LBB134_85:
	addi r13, lr, 1
	add r14, r0, r0
.LBB134_86:
	add r15, r13, r14
	ldbu r15, r15+0
	add r25, r9, r14
	stb r25+0, r15
	addi r14, r14, 1
	ldw r15, lr+132
	blt r14, r15, .LBB134_86
.LBB134_87:
	add r22, r22, r14
	jal r0, .LBB134_80
.LBB134_88:
	ldw r9, sp+28
	jal r0, .LBB134_91
.LBB134_89:
	ldw r9, sp+24
	jal r0, .LBB134_91
.LBB134_90:
	ldw r9, sp+36
.LBB134_91:
	add lr, r6, r22
	stb lr+-1, r9
.LBB134_92:
	ldbu lr, r26+0
.LBB134_93:
	add r9, r0, r0
.LBB134_94:
	add r12, r6, r22
	stb r12+0, lr
.LBB134_95:
	addi r24, r24, 1
	jal r0, .LBB134_7
.LBB134_96:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	addi r15, r0, 1
	blt r9, r15, .LBB134_92
.LBB134_97:
	add r9, r6, r22
	add r13, r0, r0
.LBB134_98:
	add r12, r9, r13
	addi r14, r0, 32
	stb r12+0, r14
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB134_98
.LBB134_99:
	blt r14, r15, .LBB134_92
.LBB134_100:
	addi r13, lr, 1
	add r14, r0, r0
.LBB134_101:
	add r12, r13, r14
	ldbu r12, r12+0
	add r15, r9, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, lr+132
	blt r14, r12, .LBB134_101
.LBB134_102:
	add r22, r22, r14
	jal r0, .LBB134_92
.LBB134_103:
	ldw lr, sp+28
	jal r0, .LBB134_106
.LBB134_104:
	ldw lr, sp+24
	jal r0, .LBB134_106
.LBB134_105:
	ldw lr, sp+36
.LBB134_106:
	add r9, r6, r22
	stb r9+-1, lr
.LBB134_107:
	add r9, r0, r0
.LBB134_108:
	andi lr, r21, 255
	sgtu r12, lr, r11
	sub r12, r0, r12
	xori lr, lr, 1
	and lr, lr, r12
	xori r21, lr, 1
	jal r0, .LBB134_8
.LBB134_109:
	mul r9, r7, r18
	add r9, r3, r9
	ldw lr, r9+132
	sub r22, r22, lr
	addi r12, r0, 1
	blt lr, r12, .LBB134_107
.LBB134_110:
	addi lr, r9, 1
	add r13, r6, r22
	add r14, r0, r0
.LBB134_111:
	add r12, lr, r14
	ldbu r12, r12+0
	add r15, r13, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, r9+132
	blt r14, r12, .LBB134_111
.LBB134_112:
	add r22, r22, r14
	jal r0, .LBB134_107
.LBB134_113:
	addi r8, lr, 1028
	add r8, r3, r8
	ldw r9, r8+0
	addi r8, r0, 1
	blt r9, r8, .LBB134_117
.LBB134_114:
	addi r10, r0, 48
	add r12, r4, r0
	add r11, r8, r0
.LBB134_115:
	ldbu r13, r12+0
	seq r13, r13, r10
	sub r13, r0, r13
	and r11, r11, r13
	addi r9, r9, -1
	addi r12, r12, 1
	bne r9, r0, .LBB134_115
.LBB134_116:
	beq r11, r0, .LBB134_4
.LBB134_117:
	addi r4, lr, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r8, .LBB134_120
.LBB134_118:
	addi r5, lr, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB134_119:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB134_119
.LBB134_120:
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
.Lfunc_end134:
	.size	pic_edit, .Lfunc_end134-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI134_0,@object
.LJTI134_0:
	.word	.LBB134_11
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_11
	.word	.LBB134_48
	.word	.LBB134_24
	.word	.LBB134_11
	.word	.LBB134_6
	.word	.LBB134_11
	.word	.LBB134_6
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_28
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_39
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_11
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_51
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_24
	.size	.LJTI134_0, 220
	.type	.LJTI134_1,@object
.LJTI134_1:
	.word	.LBB134_20
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_20
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_20
	.word	.LBB134_6
	.word	.LBB134_20
	.word	.LBB134_6
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_39
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_20
	.size	.LJTI134_1, 192
	.type	.LJTI134_2,@object
.LJTI134_2:
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_6
	.word	.LBB134_36
	.word	.LBB134_6
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_39
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_6
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_36
	.word	.LBB134_48
	.word	.LBB134_48
	.word	.LBB134_51
	.size	.LJTI134_2, 204
	.type	.LJTI134_3,@object
.LJTI134_3:
	.word	.LBB134_106
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_58
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_103
	.word	.LBB134_108
	.word	.LBB134_105
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_109
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_108
	.word	.LBB134_104
	.size	.LJTI134_3, 192
	.type	.LJTI134_4,@object
.LJTI134_4:
	.word	.LBB134_91
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_71
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_88
	.word	.LBB134_92
	.word	.LBB134_90
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_96
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_92
	.word	.LBB134_89
	.size	.LJTI134_4, 192
	.type	.LJTI134_5,@object
.LJTI134_5:
	.word	.LBB134_79
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_31
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_76
	.word	.LBB134_80
	.word	.LBB134_78
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_81
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_80
	.word	.LBB134_77
	.size	.LJTI134_5, 192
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

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"pli: no storage\n"
	.size	.L.str.35, 17

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.36, 31

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.37, 66

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.38, 37

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.39, 45

	.type	pli_ein.vb,@object              # @pli_ein.vb
	.local	pli_ein.vb
	.comm	pli_ein.vb,4,4
	.type	pli_ein.vcap,@object            # @pli_ein.vcap
	.local	pli_ein.vcap
	.comm	pli_ein.vcap,4,4
	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"the L format is for a file"
	.size	.L.str.40, 27

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"an input format item needs its width"
	.size	.L.str.41, 37

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.42, 35

	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.43, 50

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"DD_"
	.size	.L.str.44, 4

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"rb"
	.size	.L.str.45, 3

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"r+b"
	.size	.L.str.46, 4

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"wb"
	.size	.L.str.47, 3

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"r"
	.size	.L.str.48, 2

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"w"
	.size	.L.str.49, 2

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.50, 41

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.51, 42

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.52, 41

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.53, 33

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.54, 17

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.55, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.56, 30

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.57, 30

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"SNAP"
	.size	.L.str.58, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.59, 43

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.60, 38

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.65
	.word	.L.str.66
	.word	.L.str.67
	.word	.L.str.68
	.word	.L.str.69
	.word	.L.str.70
	.word	.L.str.71
	.size	io_names, 28

	.type	.L.str.61,@object               # @.str.61
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.61:
	.asciz	": %s"
	.size	.L.str.61, 5

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.62, 45

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"?"
	.size	.L.str.63, 2

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.64, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.63
	.word	.L.str.72
	.word	.L.str.73
	.word	.L.str.74
	.word	.L.str.75
	.word	.L.str.76
	.word	.L.str.77
	.word	.L.str.78
	.word	.L.str.79
	.word	.L.str.80
	.word	.L.str.81
	.size	cond_names, 44

	.type	.L.str.65,@object               # @.str.65
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.65:
	.asciz	"ENDFILE"
	.size	.L.str.65, 8

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"ENDPAGE"
	.size	.L.str.66, 8

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.67, 14

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"TRANSMIT"
	.size	.L.str.68, 9

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"KEY"
	.size	.L.str.69, 4

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"RECORD"
	.size	.L.str.70, 7

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"BEGINPAGE"
	.size	.L.str.71, 10

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"CONVERSION"
	.size	.L.str.72, 11

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.73, 14

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"OVERFLOW"
	.size	.L.str.74, 9

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"SIZE"
	.size	.L.str.75, 5

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"UNDERFLOW"
	.size	.L.str.76, 10

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"ZERODIVIDE"
	.size	.L.str.77, 11

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"AREA"
	.size	.L.str.78, 5

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"ERROR"
	.size	.L.str.79, 6

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"FINISH"
	.size	.L.str.80, 7

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"STORAGE"
	.size	.L.str.81, 8

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"condition raised"
	.size	.L.str.82, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"a character string that is not a number"
	.size	.L.str.83, 40

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.84, 60

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"%.17e"
	.size	.L.str.85, 6

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"0"
	.size	.L.str.86, 2

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.87, 39

	.type	.Lswitch.table.pic_expand,@object # @switch.table.pic_expand
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.Lswitch.table.pic_expand:
	.byte	66                              # 0x42
	.byte	67                              # 0x43
	.byte	68                              # 0x44
	.byte	69                              # 0x45
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.byte	82                              # 0x52
	.byte	83                              # 0x53
	.zero	1
	.zero	1
	.byte	86                              # 0x56
	.zero	1
	.zero	1
	.zero	1
	.byte	90                              # 0x5a
	.size	.Lswitch.table.pic_expand, 25

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
