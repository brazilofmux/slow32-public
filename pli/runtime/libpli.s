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
	addi r4, r0, 216
	jal r31, calloc
	beq r1, r0, .LBB0_9
.LBB0_2:
	addi r3, r1, 88
	addi r5, r0, 31
	add r4, r11, r0
	add r11, r1, r0
	jal r31, strncpy
	add r1, r11, r0
	stw r11+76, r13
	lui r3, %hi(pli_files)
	ldw r4, r3+%lo(pli_files)
	beq r4, r0, .LBB0_6
.LBB0_3:
	add r5, r4, r0
	beq r4, r1, .LBB0_7
.LBB0_4:
	ldw r5, r5+212
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+212, r4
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
	.globl	pli_file_std                    # -- Begin function pli_file_std
	.p2align	2
	.type	pli_file_std,@function
pli_file_std:                           # @pli_file_std
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+76
	or  r3, r3, r4
	stw r1+76, r3
	jalr r0, r31, 0
.Lfunc_end1:
	.size	pli_file_std, .Lfunc_end1-pli_file_std
                                        # -- End function
	.globl	pli_open                        # -- Begin function pli_open
	.p2align	2
	.type	pli_open,@function
pli_open:                               # @pli_open
# %bb.0:
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r9
	ldw r1, r3+72
	bne r1, r0, .LBB2_6
.LBB2_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	add r12, r9, r0
	jal r31, file_open
	bne r1, r0, .LBB2_5
.LBB2_2:
	add r5, r12, r0
	addi r3, r11, 206
	addi r6, r11, 88
	lui r7, %hi(.L.str.1)
	addi r7, r7, %lo(.L.str.1)
	addi r4, r0, 84
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB2_5
.LBB2_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB2_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB2_4
.LBB2_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB2_6:
	jalr r0, r31, 0
.Lfunc_end2:
	.size	pli_open, .Lfunc_end2-pli_open
                                        # -- End function
	.p2align	2                               # -- Begin function file_open
	.type	file_open,@function
file_open:                              # @file_open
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
	ldw r1, r3+72
	beq r1, r0, .LBB3_2
.LBB3_1:
	addi r1, r0, 1
	jal r0, .LBB3_5
.LBB3_2:
	ldw r1, r3+76
	or  r1, r1, r4
	andi r4, r1, 128
	addi r15, r0, 0
	seq r4, r4, r15
	ori  r9, r1, 258
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 336
	seq r4, r4, r15
	ori  r9, r1, 2
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 544
	seq r4, r4, r15
	ori  r9, r1, 9
	xor r1, r1, r9
	sub r4, r0, r4
	and r1, r1, r4
	xor r1, r9, r1
	andi r4, r1, 3
	seq r4, r4, r15
	or  r4, r1, r4
	andi r1, r1, 28
	seq r1, r1, r15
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
	lui r22, %hi(pli_sysprint)
	addi r22, r22, %lo(pli_sysprint)
	sne r9, r3, r22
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
	beq r1, r9, .LBB3_4
.LBB3_3:
	andi r1, r11, 3
	addi r9, r0, 3
	bne r1, r9, .LBB3_6
.LBB3_4:
	add r1, r0, r0
.LBB3_5:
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
.LBB3_6:
	andi r1, r11, 192
	addi r9, r0, 192
	beq r1, r9, .LBB3_4
.LBB3_7:
	srli r1, r11, 2
	andi r1, r1, 1
	andi r18, r11, 8
	srli r19, r18, 3
	add r1, r1, r19
	srli r9, r11, 4
	andi r9, r9, 1
	add r9, r1, r9
	addi r16, r0, 1
	add r1, r0, r0
	bgtu r9, r16, .LBB3_5
.LBB3_8:
	andi r1, r11, 464
	beq r1, r0, .LBB3_10
.LBB3_9:
	andi r1, r11, 1
	bne r1, r0, .LBB3_4
.LBB3_10:
	blt r7, r16, .LBB3_12
.LBB3_11:
	andi r1, r11, 9
	bne r1, r4, .LBB3_4
.LBB3_12:
	andi r17, r11, 32
	blt r8, r16, .LBB3_14
.LBB3_13:
	beq r17, r0, .LBB3_4
.LBB3_14:
	add r20, r7, r0
	add r21, r8, r0
	add r12, r3, r0
	beq r5, r0, .LBB3_16
.LBB3_15:
	addi r1, r0, 255
	slt r1, r6, r1
	sub r1, r0, r1
	xori r3, r6, 255
	and r1, r3, r1
	xori r13, r1, 255
	addi r14, sp, 28
	add r3, r14, r0
	add r23, r5, r0
	add r4, r5, r0
	add r5, r13, r0
	jal r31, memcpy
	add r1, r14, r13
	stb r1+0, r0
	jal r0, .LBB3_17
.LBB3_16:
	add r23, r5, r0
	addi r4, r3, 88
	addi r3, sp, 28
	jal r31, strcpy
.LBB3_17:
	addi r3, sp, 28
	jal r31, strlen
	blt r1, r16, .LBB3_22
.LBB3_18:
	addi r3, sp, 28
	addi r5, r3, -1
	addi r6, r0, 32
	addi r7, r0, 1
	add r3, r12, r0
	add r4, r23, r0
.LBB3_19:
	add r8, r1, r0
	add r9, r5, r1
	ldbu r1, r9+0
	bne r1, r6, .LBB3_23
.LBB3_20:
	addi r1, r8, -1
	stb r9+0, r0
	bgt r8, r7, .LBB3_19
.LBB3_21:
	add r1, r0, r0
	jal r0, .LBB3_24
.LBB3_22:
	add r3, r12, r0
	add r4, r23, r0
	jal r0, .LBB3_24
.LBB3_23:
	add r1, r8, r0
.LBB3_24:
	bne r3, r22, .LBB3_27
.LBB3_25:
	bne r4, r0, .LBB3_27
.LBB3_26:
	lui r1, %hi(stdout)
	addi r1, r1, %lo(stdout)
	jal r0, .LBB3_30
.LBB3_27:
	lui r5, %hi(pli_sysin)
	addi r5, r5, %lo(pli_sysin)
	bne r3, r5, .LBB3_38
.LBB3_28:
	bne r4, r0, .LBB3_38
.LBB3_29:
	lui r1, %hi(stdin)
	addi r1, r1, %lo(stdin)
.LBB3_30:
	ldw r1, r1+0
	stw r3+84, r1
.LBB3_31:
	andi r13, r11, 2
	ldw r3, r3+120
	jal r31, free
	addi r3, sp, 28
	jal r31, strlen
	addi r3, r1, 1
	jal r31, malloc
	add r4, r12, r0
	stw r12+120, r1
	beq r1, r0, .LBB3_33
.LBB3_32:
	addi r4, sp, 28
	add r3, r1, r0
	jal r31, strcpy
	add r4, r12, r0
.LBB3_33:
	stw r4+80, r11
	beq r13, r0, .LBB3_42
.LBB3_34:
	addi r3, r0, 1
	addi r4, r0, 12
	jal r31, calloc
	stw r12+180, r1
	beq r1, r0, .LBB3_44
.LBB3_35:
	add r4, r12, r0
	addi r1, r0, -1
	stw r12+184, r1
	stw r12+188, r19
	bne r18, r0, .LBB3_42
.LBB3_36:
	ldw r1, r4+84
	lui r3, %hi(stdin)
	ldw r3, r3+%lo(stdin)
	beq r1, r3, .LBB3_40
.LBB3_37:
	add r3, r12, r0
	jal r31, rec_load
	jal r0, .LBB3_41
.LBB3_38:
	beq r1, r0, .LBB3_4
.LBB3_39:
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, open_dataset
	add r3, r12, r0
	stw r12+84, r1
	bne r1, r0, .LBB3_31
	jal r0, .LBB3_4
.LBB3_40:
	add r3, r12, r0
	jal r31, card_load
.LBB3_41:
	add r4, r12, r0
	beq r1, r0, .LBB3_43
.LBB3_42:
	slt r1, r21, r16
	sgt r3, r20, r15
	stw r4+72, r16
	srli r5, r17, 5
	stw r4+20, r5
	sub r3, r0, r3
	xori r5, r20, 120
	and r3, r5, r3
	xori r3, r3, 120
	stw r4+12, r3
	sub r1, r0, r1
	xori r3, r21, 60
	and r1, r3, r1
	xor r1, r21, r1
	stw r4+16, r1
	stw r4+0, r0
	stw r4+4, r16
	stw r4+8, r16
	stw r4+60, r16
	stw r4+124, r0
	stw r4+144, r0
	stw r4+148, r0
	stw r4+140, r0
	andi r1, r11, 5
	addi r3, r0, 5
	seq r1, r1, r3
	stw r4+152, r1
	add r1, r16, r0
	jal r0, .LBB3_5
.LBB3_43:
	ldw r3, r4+84
	add r11, r4, r0
	jal r31, fclose
	stw r11+84, r0
	jal r0, .LBB3_4
.LBB3_44:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.71)
	addi r4, r4, %lo(.L.str.71)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end3:
	.size	file_open, .Lfunc_end3-file_open
                                        # -- End function
	.globl	pli_close                       # -- Begin function pli_close
	.p2align	2
	.type	pli_close,@function
pli_close:                              # @pli_close
# %bb.0:
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r4
	jal r0, file_close
.Lfunc_end4:
	.size	pli_close, .Lfunc_end4-pli_close
                                        # -- End function
	.p2align	2                               # -- Begin function file_close
	.type	file_close,@function
file_close:                             # @file_close
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB5_32
.LBB5_1:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	stw sp+92, r15
	stw sp+88, r16
	stw sp+84, r17
	add r11, r3, r0
	ldw r1, r3+80
	andi r3, r1, 2
	beq r3, r0, .LBB5_22
.LBB5_2:
	ldw r3, r11+188
	beq r3, r0, .LBB5_17
.LBB5_3:
	ldw r12, r11+84
	beq r12, r0, .LBB5_17
.LBB5_4:
	ldw r14, r11+180
	beq r14, r0, .LBB5_17
.LBB5_5:
	andi r1, r1, 16
	beq r1, r0, .LBB5_11
.LBB5_6:
	add r3, r12, r0
	jal r31, fclose
	ldw r12, r11+120
	add r3, r12, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB5_9
.LBB5_7:
	lui r4, %hi(.L.str.77)
	addi r4, r4, %lo(.L.str.77)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB5_9
.LBB5_8:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB5_10
.LBB5_9:
	add r3, r12, r0
.LBB5_10:
	lui r4, %hi(.L.str.74)
	addi r4, r4, %lo(.L.str.74)
	jal r31, fopen
	add r12, r1, r0
	stw r11+84, r1
	beq r1, r0, .LBB5_16
.LBB5_11:
	ldw r1, r14+4
	addi r3, r0, 1
	blt r1, r3, .LBB5_17
.LBB5_12:
	addi r13, r0, 1
	add r15, r0, r0
	add r16, r0, r0
	jal r0, .LBB5_14
.LBB5_13:
	ldw r1, r14+0
	add r1, r1, r15
	ldw r17, r1+12
	srli r3, r17, 24
	add r4, r12, r0
	jal r31, putc
	srli r1, r17, 16
	andi r3, r1, 255
	add r4, r12, r0
	jal r31, putc
	srli r1, r17, 8
	andi r3, r1, 255
	add r4, r12, r0
	jal r31, putc
	andi r3, r17, 255
	add r4, r12, r0
	jal r31, putc
	ldw r1, r14+0
	add r1, r1, r15
	ldw r3, r1+8
	ldw r5, r1+12
	add r4, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	addi r16, r16, 1
	ldw r1, r14+4
	addi r15, r15, 16
	bge r16, r1, .LBB5_17
.LBB5_14:
	ldbu r1, r11+81
	andi r1, r1, 1
	beq r1, r0, .LBB5_13
.LBB5_15:
	ldw r1, r14+0
	add r1, r1, r15
	ldw r17, r1+4
	srli r1, r17, 8
	andi r3, r1, 255
	add r4, r12, r0
	jal r31, putc
	andi r3, r17, 255
	add r4, r12, r0
	jal r31, putc
	ldw r1, r14+0
	add r1, r1, r15
	ldw r3, r1+0
	ldw r5, r1+4
	add r4, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	jal r0, .LBB5_13
.LBB5_16:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.78)
	addi r7, r7, %lo(.L.str.78)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB5_17:
	ldw r1, r11+180
	beq r1, r0, .LBB5_22
.LBB5_18:
	ldw r3, r1+4
	addi r4, r0, 1
	blt r3, r4, .LBB5_21
.LBB5_19:
	add r12, r0, r0
	add r13, r0, r0
.LBB5_20:
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+0
	jal r31, free
	ldw r1, r11+180
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+8
	jal r31, free
	addi r13, r13, 1
	ldw r1, r11+180
	ldw r3, r1+4
	addi r12, r12, 16
	blt r13, r3, .LBB5_20
.LBB5_21:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+180
	jal r31, free
	stw r11+180, r0
.LBB5_22:
	ldw r1, r11+80
	andi r1, r1, 9
	addi r3, r0, 9
	bne r1, r3, .LBB5_25
.LBB5_23:
	ldw r1, r11+0
	addi r3, r0, 1
	blt r1, r3, .LBB5_25
.LBB5_24:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB5_25:
	ldw r3, r11+84
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r3, r0, .LBB5_29
.LBB5_26:
	beq r3, r1, .LBB5_29
.LBB5_27:
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	beq r3, r4, .LBB5_29
.LBB5_28:
	jal r31, fclose
	jal r0, .LBB5_31
.LBB5_29:
	bne r3, r1, .LBB5_31
.LBB5_30:
	add r3, r1, r0
	jal r31, fflush
.LBB5_31:
	stw r11+84, r0
	stw r11+72, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
.LBB5_32:
	jalr r0, r31, 0
.Lfunc_end5:
	.size	file_close, .Lfunc_end5-file_close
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
.Lfunc_end6:
	.size	pli_put_begin, .Lfunc_end6-pli_put_begin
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
	ldw r1, r3+72
	bne r1, r0, .LBB7_9
.LBB7_1:
	addi r7, r0, -1
	add r3, r13, r0
	add r4, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB7_9
.LBB7_2:
	addi r3, r13, 206
	addi r6, r13, 88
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
	ble r1, r14, .LBB7_5
.LBB7_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB7_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB7_4
.LBB7_5:
	ldw r1, r13+72
	bne r1, r0, .LBB7_9
.LBB7_6:
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB7_9
.LBB7_7:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB7_8:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB7_8
.LBB7_9:
	ldw r1, r13+80
	and r1, r1, r12
	beq r1, r12, .LBB7_13
.LBB7_10:
	andi r1, r12, 4
	addi r3, r0, 0
	seq r1, r1, r3
	sub r1, r0, r1
	andi r3, r1, 1
	xori r4, r3, 1001
	lui r3, %hi(.L.str.79)
	addi r3, r3, %lo(.L.str.79)
	lui r5, %hi(.L.str.80)
	addi r5, r5, %lo(.L.str.80)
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
	ble r1, r11, .LBB7_13
.LBB7_11:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB7_12:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB7_12
.LBB7_13:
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
.Lfunc_end7:
	.size	io_begin, .Lfunc_end7-io_begin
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
.Lfunc_end8:
	.size	pli_get_begin, .Lfunc_end8-pli_get_begin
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
	ldw r1, r3+72
	beq r1, r0, .LBB9_2
.LBB9_1:
	ldw r1, r11+20
	bne r1, r0, .LBB9_5
.LBB9_2:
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
	ble r1, r12, .LBB9_5
.LBB9_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB9_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB9_4
.LBB9_5:
	ldw r1, r11+8
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end9:
	.size	pli_pageno, .Lfunc_end9-pli_pageno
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
	ldw r1, r3+72
	beq r1, r0, .LBB10_2
.LBB10_1:
	ldw r1, r11+20
	bne r1, r0, .LBB10_5
.LBB10_2:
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
	ble r1, r12, .LBB10_5
.LBB10_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB10_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB10_4
.LBB10_5:
	ldw r1, r11+4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_lineno, .Lfunc_end10-pli_lineno
                                        # -- End function
	.globl	pli_fileopen                    # -- Begin function pli_fileopen
	.p2align	2
	.type	pli_fileopen,@function
pli_fileopen:                           # @pli_fileopen
# %bb.0:
	ldw r1, r3+72
	addi r3, r0, 0
	sne r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end11:
	.size	pli_fileopen, .Lfunc_end11-pli_fileopen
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
	ldw r1, r3+72
	beq r1, r0, .LBB12_2
.LBB12_1:
	ldw r1, r12+20
	bne r1, r0, .LBB12_5
.LBB12_2:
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
	ble r1, r13, .LBB12_5
.LBB12_3:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB12_4:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB12_4
.LBB12_5:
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
.Lfunc_end12:
	.size	pli_set_pageno, .Lfunc_end12-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	ldw r3, r1+%lo(io_cur)
	beq r3, r0, .LBB13_2
.LBB13_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB13_2:
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end13:
	.size	pli_io_end, .Lfunc_end13-pli_io_end
                                        # -- End function
	.globl	pli_get_skip                    # -- Begin function pli_get_skip
	.p2align	2
	.type	pli_get_skip,@function
pli_get_skip:                           # @pli_get_skip
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	addi r1, r0, 1
	sgt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB14_3
.LBB14_1:
	addi r12, r12, -1
.LBB14_2:
	ble r12, r0, .LBB14_6
.LBB14_3:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB14_1
.LBB14_4:
	bne r1, r14, .LBB14_2
.LBB14_5:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, end_of_data
.LBB14_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end14:
	.size	pli_get_skip, .Lfunc_end14-pli_get_skip
                                        # -- End function
	.p2align	2                               # -- Begin function in_next
	.type	in_next,@function
in_next:                                # @in_next
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r11, r3, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB15_8
.LBB15_1:
	addi r3, r0, 1
	stw r11+148, r3
	addi r3, r0, -2
	bne r1, r3, .LBB15_3
.LBB15_2:
	stw r11+144, r0
	jal r0, .LBB15_8
.LBB15_3:
	ldw r3, r11+140
	addi r3, r3, 1
	stw r11+140, r3
	ldw r3, r11+160
	beq r3, r0, .LBB15_8
.LBB15_4:
	lui r11, %hi(gd_rlen)
	ldw r4, r11+%lo(gd_rlen)
	addi r7, r4, 2
	lui r5, %hi(gd_rcap)
	ldw r6, r5+%lo(gd_rcap)
	lui r13, %hi(gd_raw)
	ldw r3, r13+%lo(gd_raw)
	blt r7, r6, .LBB15_7
.LBB15_5:
	add r12, r1, r0
	addi r1, r0, 0
	seq r1, r6, r1
	slli r4, r6, 1
	sub r1, r0, r1
	xori r6, r4, 128
	and r1, r6, r1
	xor r4, r4, r1
	stw r5+%lo(gd_rcap), r4
	jal r31, realloc
	stw r13+%lo(gd_raw), r1
	beq r1, r0, .LBB15_9
.LBB15_6:
	add r3, r1, r0
	ldw r4, r11+%lo(gd_rlen)
	add r1, r12, r0
.LBB15_7:
	addi r5, r4, 1
	stw r11+%lo(gd_rlen), r5
	add r4, r3, r4
	stb r4+0, r1
	add r3, r3, r5
	stb r3+0, r0
.LBB15_8:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB15_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end15:
	.size	in_next, .Lfunc_end15-in_next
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
	ldw r1, r3+164
	lui r4, %hi(io_line)
	ldw r5, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB16_4
.LBB16_1:
	lui r7, %hi(.L.str.81)
	addi r7, r7, %lo(.L.str.81)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB16_7
.LBB16_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB16_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB16_3
	jal r0, .LBB16_7
.LBB16_4:
	addi r1, r3, 204
	addi r6, r3, 88
	addi r4, r0, 70
	add r3, r1, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB16_7
.LBB16_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB16_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB16_6
.LBB16_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end16:
	.size	end_of_data, .Lfunc_end16-end_of_data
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
	lui r16, %hi(.LJTI17_0)
	addi r16, r16, %lo(.LJTI17_0)
	addi r14, r0, 1
	jal r0, .LBB17_2
.LBB17_1:
	add r3, r13, r0
	jal r31, in_next
.LBB17_2:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB17_6
.LBB17_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB17_4:
	add r3, r13, r0
	jal r31, in_next
	ldw r1, r13+152
	bne r1, r0, .LBB17_21
.LBB17_5:
	stw r13+152, r14
	jal r0, .LBB17_2
.LBB17_6:
	addi r16, r0, 43
	addi r18, r0, -2
	addi r19, r0, -1
	addi r20, r0, 32
	lui r21, %hi(tokcap)
	lui r14, %hi(tokb)
	addi r22, r0, 0
	addi r23, r0, 59
	addi r17, r0, 44
	add r15, r0, r0
	jal r0, .LBB17_8
.LBB17_7:
	addi r24, r15, 1
	add r3, r3, r15
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_next
	add r3, r13, r0
	jal r31, in_peek
	add r15, r24, r0
.LBB17_8:
	ble r1, r16, .LBB17_11
.LBB17_9:
	bne r1, r23, .LBB17_14
.LBB17_10:
	ldw r3, r13+156
	beq r3, r0, .LBB17_15
	jal r0, .LBB17_40
.LBB17_11:
	beq r1, r18, .LBB17_24
.LBB17_12:
	beq r1, r19, .LBB17_40
.LBB17_13:
	bne r1, r20, .LBB17_15
	jal r0, .LBB17_24
.LBB17_14:
	beq r1, r17, .LBB17_24
.LBB17_15:
	addi r5, r15, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r14+%lo(tokb)
	blt r5, r4, .LBB17_7
.LBB17_16:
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
	stw r14+%lo(tokb), r3
	bne r3, r0, .LBB17_7
.LBB17_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB17_18:
	ldw r1, r13+152
	beq r1, r0, .LBB17_23
.LBB17_19:
	ldw r1, r13+148
	beq r1, r0, .LBB17_23
.LBB17_20:
	stw r13+152, r0
.LBB17_21:
	stw r12+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r11+0, r1
	add r14, r0, r0
	jal r0, .LBB17_43
.LBB17_22:
	add r3, r13, r0
	jal r31, in_next
	addi r21, r0, -2
	addi r16, r0, 39
	lui r19, %hi(tokcap)
	lui r18, %hi(tokb)
	addi r20, r0, 0
	addi r15, r0, -1
	add r22, r0, r0
	jal r0, .LBB17_28
.LBB17_23:
	add r3, r13, r0
	jal r31, end_of_data
	addi r14, r0, -1
	jal r0, .LBB17_43
.LBB17_24:
	stw r13+152, r0
	add r3, r13, r0
	add r16, r1, r0
	jal r31, in_next
	bne r16, r17, .LBB17_42
.LBB17_25:
	addi r1, r0, 1
	jal r0, .LBB17_41
.LBB17_26:
	add r17, r16, r0
.LBB17_27:
	add r1, r1, r22
	stb r1+0, r17
	addi r22, r22, 1
.LBB17_28:
	add r3, r13, r0
	jal r31, in_next
	beq r1, r21, .LBB17_28
.LBB17_29:
	beq r1, r16, .LBB17_33
.LBB17_30:
	beq r1, r15, .LBB17_36
.LBB17_31:
	add r17, r1, r0
	addi r4, r22, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB17_27
.LBB17_32:
	seq r4, r3, r20
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r19+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r18+%lo(tokb), r1
	bne r1, r0, .LBB17_27
	jal r0, .LBB17_17
.LBB17_33:
	add r3, r13, r0
	jal r31, in_peek
	add r3, r13, r0
	bne r1, r16, .LBB17_44
.LBB17_34:
	jal r31, in_next
	addi r4, r22, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB17_26
.LBB17_35:
	seq r4, r3, r20
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r19+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r18+%lo(tokb), r1
	add r17, r16, r0
	bne r1, r0, .LBB17_27
	jal r0, .LBB17_17
.LBB17_36:
	ldw r1, r18+%lo(tokb)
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
	ble r1, r11, .LBB17_39
.LBB17_37:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB17_38:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB17_38
.LBB17_39:
	add r14, r15, r0
	jal r0, .LBB17_43
.LBB17_40:
	add r1, r0, r0
.LBB17_41:
	stw r13+152, r1
.LBB17_42:
	ldw r1, r14+%lo(tokb)
	add r3, r1, r15
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r15
	addi r14, r0, 3
.LBB17_43:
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
.LBB17_44:
	jal r31, in_peek
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB17_49
.LBB17_45:
	add r3, r13, r0
	jal r31, in_next
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB17_50
.LBB17_46:
	addi r3, r0, 49
	beq r1, r3, .LBB17_51
.LBB17_47:
	addi r3, r0, 50
	bne r1, r3, .LBB17_52
.LBB17_48:
	addi r23, r0, 2
	jal r0, .LBB17_53
.LBB17_49:
	add r17, r22, r0
	jal r0, .LBB17_70
.LBB17_50:
	addi r23, r0, 1
	jal r0, .LBB17_54
.LBB17_51:
	addi r23, r0, 1
	jal r0, .LBB17_53
.LBB17_52:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r23, r1, 4
.LBB17_53:
	add r3, r13, r0
	jal r31, in_next
.LBB17_54:
	slli r1, r22, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB17_17
.LBB17_55:
	add r15, r1, r0
	beq r22, r0, .LBB17_68
.LBB17_56:
	addi r24, r0, 1
	sll r25, r24, r23
	addi r26, r23, -1
	lui r16, %hi(.L.str.82)
	addi r16, r16, %lo(.L.str.82)
	addi r14, r0, -1
	add r27, r15, r0
	add r17, r0, r0
	add r28, r0, r0
.LBB17_57:
	add fp, r17, r0
	ldw r1, r18+%lo(tokb)
	add r1, r1, r28
	ldbu r3, r1+0
	jal r31, toupper
	add r17, r1, r0
	add r3, r16, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r20
	sne r4, r17, r20
	sub r1, r1, r16
	xor r1, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r1, r1, r14
	blt r1, r0, .LBB17_78
.LBB17_58:
	bge r1, r25, .LBB17_78
.LBB17_59:
	add r17, fp, r23
	add r3, r26, r0
	add r4, r27, r0
.LBB17_60:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r20
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r14, .LBB17_60
.LBB17_61:
	addi r28, r28, 1
	add r27, r27, r23
	bne r28, r22, .LBB17_57
.LBB17_62:
	blt r17, r24, .LBB17_68
.LBB17_63:
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	add r14, r23, fp
	add r16, r0, r0
	jal r0, .LBB17_65
.LBB17_64:
	addi r4, r16, 1
	add r5, r1, r16
	stb r5+0, r22
	add r16, r4, r0
	beq r14, r4, .LBB17_69
.LBB17_65:
	add r4, r15, r16
	ldbu r22, r4+0
	addi r4, r16, 2
	blt r4, r3, .LBB17_64
.LBB17_66:
	seq r4, r3, r20
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r19+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r18+%lo(tokb), r1
	beq r1, r0, .LBB17_17
.LBB17_67:
	ldw r3, r19+%lo(tokcap)
	jal r0, .LBB17_64
.LBB17_68:
	add r17, r0, r0
.LBB17_69:
	add r3, r15, r0
	jal r31, free
	addi r14, r0, 2
.LBB17_70:
	add r3, r13, r0
	jal r31, in_peek
	stw r13+152, r0
	addi r3, r0, 31
	ble r1, r3, .LBB17_75
.LBB17_71:
	addi r3, r0, 32
	beq r1, r3, .LBB17_77
.LBB17_72:
	addi r3, r0, 59
	beq r1, r3, .LBB17_81
.LBB17_73:
	addi r3, r0, 44
	bne r1, r3, .LBB17_83
.LBB17_74:
	add r3, r13, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r13+152, r1
	jal r0, .LBB17_82
.LBB17_75:
	beq r1, r21, .LBB17_77
.LBB17_76:
	addi r3, r0, -1
	beq r1, r3, .LBB17_82
	jal r0, .LBB17_83
.LBB17_77:
	add r3, r13, r0
	jal r31, in_next
	jal r0, .LBB17_82
.LBB17_78:
	add r3, r15, r0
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
	ble r1, r11, .LBB17_43
.LBB17_79:
	lui r13, %hi(on_st)
	addi r15, r0, 48
.LBB17_80:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB17_80
	jal r0, .LBB17_43
.LBB17_81:
	ldw r3, r13+156
	beq r3, r0, .LBB17_83
.LBB17_82:
	ldw r1, r18+%lo(tokb)
	add r3, r1, r17
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r17
	jal r0, .LBB17_43
.LBB17_83:
	addi r14, r0, 3
	addi r15, r0, 58
	addi r16, r0, 2
	addi r21, r0, 32
	addi r22, r0, 44
	addi r23, r0, 59
	jal r0, .LBB17_85
.LBB17_84:
	addi r24, r17, 1
	add r3, r3, r17
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_next
	add r3, r13, r0
	jal r31, in_peek
	add r17, r24, r0
.LBB17_85:
	ble r1, r15, .LBB17_88
.LBB17_86:
	bne r1, r23, .LBB17_91
.LBB17_87:
	ldw r3, r13+156
	beq r3, r0, .LBB17_91
	jal r0, .LBB17_82
.LBB17_88:
	addi r3, r1, 2
	bltu r3, r16, .LBB17_82
.LBB17_89:
	beq r1, r21, .LBB17_82
.LBB17_90:
	beq r1, r22, .LBB17_82
.LBB17_91:
	addi r5, r17, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r18+%lo(tokb)
	blt r5, r4, .LBB17_84
.LBB17_92:
	seq r5, r4, r20
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r19+%lo(tokcap), r4
	add r24, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r24, r0
	stw r18+%lo(tokb), r3
	bne r3, r0, .LBB17_84
	jal r0, .LBB17_17
.Lfunc_end17:
	.size	pli_get_item, .Lfunc_end17-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI17_0,@object
.LJTI17_0:
	.word	.LBB17_1
	.word	.LBB17_18
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_1
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_22
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_6
	.word	.LBB17_4
	.size	.LJTI17_0, 188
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
	ldw r1, r3+144
	beq r1, r0, .LBB18_3
.LBB18_1:
	ldw r1, r11+140
	ldw r3, r11+132
	bge r1, r3, .LBB18_15
.LBB18_2:
	ldw r3, r11+128
	add r1, r3, r1
	ldbu r1, r1+0
	jal r0, .LBB18_16
.LBB18_3:
	ldw r1, r11+164
	addi r13, r0, 1
	bne r1, r13, .LBB18_5
.LBB18_4:
	addi r1, r0, -1
	jal r0, .LBB18_16
.LBB18_5:
	stw r11+132, r0
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
	addi r1, r0, -1
	beq r12, r1, .LBB18_16
.LBB18_6:
	addi r14, r0, -1
	addi r15, r0, 10
	addi r16, r0, 13
	addi r17, r0, 0
	jal r0, .LBB18_8
.LBB18_7:
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
.LBB18_8:
	beq r12, r14, .LBB18_14
.LBB18_9:
	beq r12, r15, .LBB18_14
.LBB18_10:
	ldw r1, r11+132
	addi r3, r1, 1
	ldw r1, r11+136
	blt r3, r1, .LBB18_12
.LBB18_11:
	seq r3, r1, r17
	slli r1, r1, 1
	sub r3, r0, r3
	xori r4, r1, 256
	and r3, r4, r3
	xor r4, r1, r3
	stw r11+136, r4
	ldw r3, r11+128
	jal r31, realloc
	stw r11+128, r1
	beq r1, r0, .LBB18_17
.LBB18_12:
	beq r12, r16, .LBB18_7
.LBB18_13:
	ldw r1, r11+128
	ldw r3, r11+132
	addi r4, r3, 1
	stw r11+132, r4
	add r1, r1, r3
	stb r1+0, r12
	jal r0, .LBB18_7
.LBB18_14:
	stw r11+144, r13
	stw r11+140, r0
	add r1, r0, r0
	ldw r3, r11+132
	blt r1, r3, .LBB18_2
.LBB18_15:
	ldw r1, r11+164
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB18_16:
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
.LBB18_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end18:
	.size	in_peek, .Lfunc_end18-in_peek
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
	ble r1, r11, .LBB19_3
.LBB19_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB19_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB19_2
.LBB19_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end19:
	.size	pli_raise, .Lfunc_end19-pli_raise
                                        # -- End function
	.globl	pli_gd_noname                   # -- Begin function pli_gd_noname
	.p2align	2
	.type	pli_gd_noname,@function
pli_gd_noname:                          # @pli_gd_noname
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	add r11, r3, r0
	beq r4, r0, .LBB20_2
.LBB20_1:
	addi r1, r0, 1
	stw r11+160, r1
	addi r4, sp, 28
	addi r5, sp, 24
	add r3, r11, r0
	jal r31, pli_get_item
	stw r11+160, r0
.LBB20_2:
	add r3, r11, r0
	jal r31, in_peek
	lui r12, %hi(gd_raw)
	ldw r7, r12+%lo(gd_raw)
	addi r13, r0, 59
	bne r1, r13, .LBB20_7
.LBB20_3:
	lui r14, %hi(gd_rlen)
	ldw r1, r14+%lo(gd_rlen)
	addi r5, r1, 2
	lui r3, %hi(gd_rcap)
	ldw r4, r3+%lo(gd_rcap)
	blt r5, r4, .LBB20_6
.LBB20_4:
	addi r1, r0, 0
	seq r1, r4, r1
	slli r4, r4, 1
	sub r1, r0, r1
	xori r5, r4, 128
	and r1, r5, r1
	xor r4, r4, r1
	stw r3+%lo(gd_rcap), r4
	add r3, r7, r0
	jal r31, realloc
	stw r12+%lo(gd_raw), r1
	beq r1, r0, .LBB20_18
.LBB20_5:
	add r7, r1, r0
	ldw r1, r14+%lo(gd_rlen)
.LBB20_6:
	addi r3, r1, 1
	stw r14+%lo(gd_rlen), r3
	add r1, r7, r1
	stb r1+0, r13
	add r1, r7, r3
	stb r1+0, r0
	jal r0, .LBB20_10
.LBB20_7:
	bne r7, r0, .LBB20_10
.LBB20_8:
	lui r1, %hi(gd_rcap)
	ldw r3, r1+%lo(gd_rcap)
	addi r4, r0, 0
	seq r4, r3, r4
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 128
	and r4, r5, r4
	xor r4, r3, r4
	stw r1+%lo(gd_rcap), r4
	add r3, r0, r0
	jal r31, realloc
	stw r12+%lo(gd_raw), r1
	beq r1, r0, .LBB20_18
.LBB20_9:
	add r7, r1, r0
	lui r1, %hi(gd_rlen)
	ldw r3, r1+%lo(gd_rlen)
	add r3, r7, r3
	stb r3+0, r0
	stb r3+1, r0
	stw r1+%lo(gd_rlen), r0
.LBB20_10:
	ldw r1, r11+164
	lui r3, %hi(io_line)
	ldw r5, r3+%lo(io_line)
	addi r3, r0, 1
	bne r1, r3, .LBB20_14
.LBB20_11:
	lui r7, %hi(.L.str.8)
	addi r7, r7, %lo(.L.str.8)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB20_17
.LBB20_12:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB20_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB20_13
	jal r0, .LBB20_17
.LBB20_14:
	addi r3, r11, 211
	addi r6, r11, 88
	addi r4, r0, 10
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB20_17
.LBB20_15:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB20_16:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB20_16
.LBB20_17:
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB20_18:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end20:
	.size	pli_gd_noname, .Lfunc_end20-pli_gd_noname
                                        # -- End function
	.globl	pli_get_data_name               # -- Begin function pli_get_data_name
	.p2align	2
	.type	pli_get_data_name,@function
pli_get_data_name:                      # @pli_get_data_name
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
	add r11, r3, r0
	addi r16, r0, 1
	stw r3+156, r16
	stw r3+152, r0
	addi r17, r0, 31
	addi r18, r0, -2
	addi r19, r0, 32
	addi r13, r0, 44
	jal r0, .LBB21_3
.LBB21_1:
	bne r1, r18, .LBB21_8
.LBB21_2:
	add r3, r11, r0
	jal r31, in_next
.LBB21_3:
	add r3, r11, r0
	jal r31, in_peek
	ble r1, r17, .LBB21_1
.LBB21_4:
	beq r1, r19, .LBB21_2
.LBB21_5:
	beq r1, r13, .LBB21_2
.LBB21_6:
	addi r3, r0, 59
	bne r1, r3, .LBB21_10
.LBB21_7:
	add r3, r11, r0
	jal r31, in_next
	stw r11+156, r0
	add r12, r0, r0
	jal r0, .LBB21_32
.LBB21_8:
	addi r12, r0, -1
	bne r1, r12, .LBB21_10
.LBB21_9:
	add r3, r11, r0
	jal r31, end_of_data
	stw r11+156, r0
	jal r0, .LBB21_32
.LBB21_10:
	lui r14, %hi(gd_flen)
	stw r14+%lo(gd_flen), r0
	lui r3, %hi(gd_rlen)
	stw r3+%lo(gd_rlen), r0
	stw r11+160, r16
	addi r22, r0, -1
	lui r20, %hi(gd_fcap)
	lui r15, %hi(gd_field)
	addi r21, r0, 0
	addi r23, r0, 59
	addi r12, r0, 61
	jal r0, .LBB21_13
.LBB21_11:
	addi r5, r4, 1
	stw r14+%lo(gd_flen), r5
	add r3, r3, r4
	stb r3+0, r1
.LBB21_12:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
.LBB21_13:
	ble r1, r17, .LBB21_17
.LBB21_14:
	beq r1, r19, .LBB21_12
.LBB21_15:
	beq r1, r23, .LBB21_22
.LBB21_16:
	bne r1, r12, .LBB21_19
	jal r0, .LBB21_22
.LBB21_17:
	beq r1, r18, .LBB21_12
.LBB21_18:
	beq r1, r22, .LBB21_22
.LBB21_19:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB21_11
.LBB21_20:
	add r24, r1, r0
	seq r1, r5, r21
	slli r4, r5, 1
	sub r1, r0, r1
	xori r5, r4, 128
	and r1, r5, r1
	xor r4, r4, r1
	stw r20+%lo(gd_fcap), r4
	jal r31, realloc
	stw r15+%lo(gd_field), r1
	beq r1, r0, .LBB21_68
.LBB21_21:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r24, r0
	jal r0, .LBB21_11
.LBB21_22:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB21_25
.LBB21_23:
	add r17, r1, r0
	seq r1, r5, r21
	slli r4, r5, 1
	sub r1, r0, r1
	xori r5, r4, 128
	and r1, r5, r1
	xor r4, r4, r1
	stw r20+%lo(gd_fcap), r4
	jal r31, realloc
	stw r15+%lo(gd_field), r1
	beq r1, r0, .LBB21_68
.LBB21_24:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r17, r0
.LBB21_25:
	add r3, r3, r4
	stb r3+0, r0
	stw r14+%lo(gd_flen), r4
	bne r1, r12, .LBB21_30
.LBB21_26:
	add r3, r11, r0
	jal r31, in_next
	stw r11+160, r0
	lui r17, %hi(gd_nsub)
	stw r17+%lo(gd_nsub), r0
	ldw r1, r14+%lo(gd_flen)
	blt r1, r16, .LBB21_28
.LBB21_27:
	ldw r1, r15+%lo(gd_field)
	ldbu r3, r1+0
	addi r19, r0, 40
	bne r3, r19, .LBB21_33
.LBB21_28:
	lui r1, %hi(gd_name)
	stb r1+%lo(gd_name), r0
.LBB21_29:
	addi r4, r0, 1
	add r3, r11, r0
	jal r0, .LBB21_31
.LBB21_30:
	stw r11+160, r0
	add r3, r11, r0
	add r4, r0, r0
.LBB21_31:
	jal r31, pli_gd_noname
	addi r12, r0, 2
.LBB21_32:
	add r1, r12, r0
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
.LBB21_33:
	addi r20, r0, 29
	addi r22, r0, 95
	lui r21, %hi(gd_name)
	addi r21, r21, %lo(gd_name)
	lui r1, 131073
	addi r23, r1, -2045
	addi r24, r0, 298
	add r4, r16, r0
	add r25, r0, r0
.LBB21_34:
	add r18, r4, r0
	andi r3, r3, 255
	jal r31, toupper
	add r12, r1, r0
	add r3, r1, r0
	jal r31, isalnum
	beq r1, r0, .LBB21_36
.LBB21_35:
	addi r1, r25, 1
	add r3, r25, r21
	stb r3+0, r12
	add r25, r1, r0
	jal r0, .LBB21_42
.LBB21_36:
	addi r1, r12, -35
	bgtu r1, r20, .LBB21_38
.LBB21_37:
	sll r3, r16, r1
	and r3, r3, r23
	bne r3, r0, .LBB21_39
.LBB21_38:
	bne r12, r22, .LBB21_40
.LBB21_39:
	addi r3, r25, 1
	add r4, r25, r21
	stb r4+0, r12
	add r25, r3, r0
.LBB21_40:
	bgtu r1, r20, .LBB21_45
.LBB21_41:
	sll r1, r16, r1
	and r1, r1, r23
	beq r1, r0, .LBB21_45
.LBB21_42:
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB21_46
.LBB21_43:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r19, .LBB21_46
.LBB21_44:
	addi r4, r18, 1
	ble r25, r24, .LBB21_34
	jal r0, .LBB21_46
.LBB21_45:
	beq r12, r22, .LBB21_42
	jal r0, .LBB21_29
.LBB21_46:
	add r3, r25, r21
	stb r3+0, r0
	beq r25, r0, .LBB21_29
.LBB21_47:
	addi r12, r0, 1
	beq r18, r1, .LBB21_32
.LBB21_48:
	addi r16, r0, 45
	addi r19, r0, 43
	addi r20, r0, 15
	lui r21, %hi(gd_subs)
	addi r21, r21, %lo(gd_subs)
	addi r22, r0, 10
.LBB21_49:
	addi r24, r18, 1
	bge r24, r1, .LBB21_53
.LBB21_50:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r24
	ldbu r3, r3+0
	beq r3, r16, .LBB21_52
.LBB21_51:
	add r23, r12, r0
	bne r3, r19, .LBB21_54
.LBB21_52:
	addi r24, r18, 2
	sne r23, r3, r16
	jal r0, .LBB21_54
.LBB21_53:
	add r23, r12, r0
.LBB21_54:
	bge r24, r1, .LBB21_29
.LBB21_55:
	ldw r1, r15+%lo(gd_field)
	add r26, r0, r0
	add r25, r0, r0
.LBB21_56:
	add r1, r1, r24
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB21_60
.LBB21_57:
	beq r26, r22, .LBB21_29
.LBB21_58:
	addi r3, r26, 1
	mul r4, r25, r22
	ldw r1, r15+%lo(gd_field)
	add r5, r1, r24
	add r5, r5, r26
	ldb r5, r5+0
	add r4, r4, r5
	addi r25, r4, -48
	ldw r4, r14+%lo(gd_flen)
	add r18, r24, r3
	add r26, r3, r0
	blt r18, r4, .LBB21_56
.LBB21_59:
	add r26, r12, r0
	jal r0, .LBB21_61
.LBB21_60:
	add r18, r24, r26
.LBB21_61:
	beq r26, r0, .LBB21_29
.LBB21_62:
	ldw r1, r17+%lo(gd_nsub)
	bgt r1, r20, .LBB21_29
.LBB21_63:
	sub r3, r0, r25
	xor r4, r25, r3
	sub r5, r0, r23
	and r4, r4, r5
	xor r3, r3, r4
	addi r4, r1, 1
	stw r17+%lo(gd_nsub), r4
	slli r1, r1, 2
	add r1, r1, r21
	stw r1+0, r3
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB21_29
.LBB21_64:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r13, .LBB21_49
.LBB21_65:
	addi r4, r0, 41
	bne r3, r4, .LBB21_29
.LBB21_66:
	addi r3, r18, 1
	bne r3, r1, .LBB21_29
.LBB21_67:
	addi r12, r0, 1
	jal r0, .LBB21_32
.LBB21_68:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end21:
	.size	pli_get_data_name, .Lfunc_end21-pli_get_data_name
                                        # -- End function
	.globl	pli_gd_is                       # -- Begin function pli_gd_is
	.p2align	2
	.type	pli_gd_is,@function
pli_gd_is:                              # @pli_gd_is
# %bb.0:
	add r1, r3, r0
	lui r3, %hi(gd_nsub)
	ldw r3, r3+%lo(gd_nsub)
	bne r3, r4, .LBB22_2
.LBB22_1:
	addi sp, sp, -16
	stw sp+0, lr
	lui r3, %hi(gd_name)
	addi r3, r3, %lo(gd_name)
	add r4, r1, r0
	jal r31, strcmp
	addi r3, r0, 0
	seq r1, r1, r3
	ldw lr, sp+0
	addi sp, sp, 16
	jal r0, .LBB22_3
.LBB22_2:
	add r1, r0, r0
.LBB22_3:
	jalr r0, r31, 0
.Lfunc_end22:
	.size	pli_gd_is, .Lfunc_end22-pli_gd_is
                                        # -- End function
	.globl	pli_gd_sub                      # -- Begin function pli_gd_sub
	.p2align	2
	.type	pli_gd_sub,@function
pli_gd_sub:                             # @pli_gd_sub
# %bb.0:
	slli r1, r3, 2
	lui r3, %hi(gd_subs)
	addi r3, r3, %lo(gd_subs)
	add r1, r1, r3
	ldw r1, r1+0
	jalr r0, r31, 0
.Lfunc_end23:
	.size	pli_gd_sub, .Lfunc_end23-pli_gd_sub
                                        # -- End function
	.globl	pli_datafield                   # -- Begin function pli_datafield
	.p2align	2
	.type	pli_datafield,@function
pli_datafield:                          # @pli_datafield
# %bb.0:
	lui r1, %hi(gd_raw)
	ldw r1, r1+%lo(gd_raw)
	addi r4, r0, 0
	seq r4, r1, r4
	lui r5, %hi(gd_rlen)
	ldw r5, r5+%lo(gd_rlen)
	sub r4, r0, r4
	and r6, r5, r4
	xor r5, r5, r6
	stw r3+0, r5
	lui r3, %hi(.L.str.4)
	addi r3, r3, %lo(.L.str.4)
	xor r3, r3, r1
	and r3, r3, r4
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end24:
	.size	pli_datafield, .Lfunc_end24-pli_datafield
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
	lui r14, %hi(sfile_in+128)
	ldw r3, r14+%lo(sfile_in+128)
	lui r13, %hi(sfile_in)
	addi r13, r13, %lo(sfile_in)
	jal r31, free
	addi r5, r0, 216
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r13, r0, 1
	lui r1, %hi(sfile_in+164)
	stw r1+%lo(sfile_in+164), r13
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw r14+%lo(sfile_in+128), r1
	beq r1, r0, .LBB25_2
.LBB25_1:
	addi r3, r0, 0
	sgt r3, r12, r3
	sub r3, r0, r3
	and r12, r12, r3
	add r3, r1, r0
	add r4, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	lui r1, %hi(sfile_in+132)
	stw r1+%lo(sfile_in+132), r12
	lui r1, %hi(sfile_in)
	addi r1, r1, %lo(sfile_in)
	lui r3, %hi(sfile_in+136)
	stw r3+%lo(sfile_in+136), r12
	lui r3, %hi(sfile_in+144)
	stw r3+%lo(sfile_in+144), r13
	lui r3, %hi(sfile_in+148)
	stw r3+%lo(sfile_in+148), r13
	lui r3, %hi(sfile_in+152)
	stw r3+%lo(sfile_in+152), r13
	lui r3, %hi(sfile_in+72)
	stw r3+%lo(sfile_in+72), r13
	addi r3, r0, 5
	lui r4, %hi(sfile_in+80)
	stw r4+%lo(sfile_in+80), r3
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
.LBB25_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.9)
	addi r4, r4, %lo(.L.str.9)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end25:
	.size	pli_sfile_in, .Lfunc_end25-pli_sfile_in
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
	addi r5, r0, 216
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r1, r0, 2
	lui r3, %hi(sfile_out+164)
	stw r3+%lo(sfile_out+164), r1
	lui r1, %hi(sfile_out+168)
	stw r1+%lo(sfile_out+168), r12
	lui r1, %hi(sfile_out+176)
	stw r1+%lo(sfile_out+176), r11
	addi r1, r0, 1
	lui r3, %hi(sfile_out+72)
	stw r3+%lo(sfile_out+72), r1
	addi r1, r0, 9
	lui r3, %hi(sfile_out+80)
	stw r3+%lo(sfile_out+80), r1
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
.Lfunc_end26:
	.size	pli_sfile_out, .Lfunc_end26-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+172
	jalr r0, r31, 0
.Lfunc_end27:
	.size	pli_sfile_len, .Lfunc_end27-pli_sfile_len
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
	beq r4, r0, .LBB28_9
.LBB28_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB28_10
.LBB28_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB28_12
.LBB28_3:
	add r4, r1, r13
	bge r3, r4, .LBB28_12
.LBB28_4:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB28_5:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB28_5
.LBB28_6:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 205
	addi r6, r11, 88
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB28_14
.LBB28_7:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB28_8:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB28_8
	jal r0, .LBB28_14
.LBB28_9:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	jal r0, .LBB28_14
.LBB28_10:
	addi r12, r0, 10
.LBB28_11:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB28_11
	jal r0, .LBB28_14
.LBB28_12:
	addi r12, r0, 10
.LBB28_13:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB28_13
.LBB28_14:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end28:
	.size	pli_put_skip, .Lfunc_end28-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+164
	addi r5, r0, 2
	bne r1, r5, .LBB29_3
.LBB29_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+172
	ldw r5, r3+176
	bge r1, r5, .LBB29_4
.LBB29_2:
	ldw r5, r3+168
	addi r6, r1, 1
	stw r3+172, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB29_7
.LBB29_3:
	ldw r1, r3+84
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB29_4:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB29_7
.LBB29_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB29_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB29_6
.LBB29_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end29:
	.size	put_char, .Lfunc_end29-put_char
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
	ldw r1, r3+164
	addi r3, r0, 2
	bne r1, r3, .LBB30_3
.LBB30_1:
	ldw r1, r11+172
	ldw r3, r11+176
	bge r1, r3, .LBB30_5
.LBB30_2:
	ldw r3, r11+168
	addi r4, r1, 1
	stw r11+172, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB30_4
.LBB30_3:
	ldw r4, r11+84
	addi r3, r0, 12
	jal r31, putc
.LBB30_4:
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
	stw r11+124, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB30_5:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB30_4
.LBB30_6:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB30_7:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB30_7
	jal r0, .LBB30_4
.Lfunc_end30:
	.size	pli_put_page, .Lfunc_end30-pli_put_page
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
	bne r3, r0, .LBB31_3
.LBB31_1:
	bne r4, r1, .LBB31_3
.LBB31_2:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB31_3:
	ldw r3, r11+16
	ble r4, r1, .LBB31_6
.LBB31_4:
	bgt r4, r3, .LBB31_7
.LBB31_5:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_skip
.LBB31_6:
	bgt r3, r1, .LBB31_9
.LBB31_7:
	ble r4, r3, .LBB31_14
.LBB31_8:
	blt r3, r1, .LBB31_14
.LBB31_9:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB31_10:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB31_10
.LBB31_11:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 205
	addi r6, r11, 88
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB31_2
.LBB31_12:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB31_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB31_13
	jal r0, .LBB31_2
.LBB31_14:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_page
.Lfunc_end31:
	.size	pli_put_line, .Lfunc_end31-pli_put_line
                                        # -- End function
	.globl	pli_put_list_end                # -- Begin function pli_put_list_end
	.p2align	2
	.type	pli_put_list_end,@function
pli_put_list_end:                       # @pli_put_list_end
# %bb.0:
	addi r4, r0, 32
	jal r0, out_symbol
.Lfunc_end32:
	.size	pli_put_list_end, .Lfunc_end32-pli_put_list_end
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
	stw sp+24, r24
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+164
	addi r3, r0, 2
	beq r1, r3, .LBB33_16
.LBB33_1:
	ldw r1, r11+20
	beq r1, r0, .LBB33_14
.LBB33_2:
	addi r13, r11, 205
	addi r14, r11, 88
	addi r15, r11, 210
	addi r20, r0, 1
	lui r21, %hi(io_line)
	addi r16, r0, 91
	lui r22, %hi(on_n)
	lui r23, %hi(on_st)
	addi r24, r0, 48
	addi r17, r0, 10
	addi r18, r0, 90
	jal r0, .LBB33_4
.LBB33_3:
	ldw r1, r11+20
	beq r1, r0, .LBB33_14
.LBB33_4:
	ldw r1, r11+0
	bne r1, r0, .LBB33_7
.LBB33_5:
	ldw r3, r11+4
	bne r3, r20, .LBB33_7
.LBB33_6:
	ldw r3, r11+124
	beq r3, r0, .LBB33_12
.LBB33_7:
	ldw r3, r11+12
	blt r1, r3, .LBB33_16
.LBB33_8:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB33_15
.LBB33_9:
	add r3, r11, r0
	add r4, r17, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r5, r21+%lo(io_line)
	add r3, r13, r0
	add r4, r18, r0
	add r6, r14, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r19, r1, r0
.LBB33_10:
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB33_3
.LBB33_11:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r23+%lo(on_st)
	ldw r3, r22+%lo(on_n)
	mul r3, r3, r24
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	jal r0, .LBB33_10
.LBB33_12:
	stw r11+124, r20
	ldw r5, r21+%lo(io_line)
	add r3, r15, r0
	add r4, r16, r0
	add r6, r14, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r19, r1, r0
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB33_3
.LBB33_13:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r23+%lo(on_st)
	ldw r3, r22+%lo(on_n)
	mul r3, r3, r24
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r22+%lo(on_n)
	bgt r1, r19, .LBB33_13
	jal r0, .LBB33_3
.LBB33_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB33_16
.LBB33_15:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB33_16:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	ldw r1, r11+0
	addi r1, r1, 1
	stw r11+0, r1
	stw r11+124, r0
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
.Lfunc_end33:
	.size	out_symbol, .Lfunc_end33-out_symbol
                                        # -- End function
	.globl	pli_put_data                    # -- Begin function pli_put_data
	.p2align	2
	.type	pli_put_data,@function
pli_put_data:                           # @pli_put_data
# %bb.0:
	addi r1, r0, 1
	stw r3+60, r1
	ldw r4, r3+20
	beq r4, r0, .LBB34_5
.LBB34_1:
	ldw r4, r3+24
	blt r4, r1, .LBB34_8
.LBB34_2:
	ldw r5, r3+0
	addi r6, r3, 28
.LBB34_3:
	ldw r7, r6+0
	addi r7, r7, -1
	beq r5, r7, .LBB34_6
.LBB34_4:
	addi r6, r6, 4
	addi r4, r4, -1
	bne r4, r0, .LBB34_3
	jal r0, .LBB34_8
.LBB34_5:
	ldw r4, r3+0
	addi r5, r0, 0
	sgt r4, r4, r5
	jal r0, .LBB34_7
.LBB34_6:
	add r4, r0, r0
.LBB34_7:
	stw r3+60, r4
.LBB34_8:
	stw r3+64, r1
	jalr r0, r31, 0
.Lfunc_end34:
	.size	pli_put_data, .Lfunc_end34-pli_put_data
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB35_5
.LBB35_1:
	ldw r1, r3+24
	blt r1, r4, .LBB35_8
.LBB35_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB35_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB35_6
.LBB35_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB35_3
	jal r0, .LBB35_8
.LBB35_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB35_7
.LBB35_6:
	add r1, r0, r0
.LBB35_7:
	stw r3+60, r1
.LBB35_8:
	jalr r0, r31, 0
.Lfunc_end35:
	.size	pli_put_list, .Lfunc_end35-pli_put_list
                                        # -- End function
	.globl	pli_put_data_name               # -- Begin function pli_put_data_name
	.p2align	2
	.type	pli_put_data_name,@function
pli_put_data_name:                      # @pli_put_data_name
# %bb.0:
	addi sp, sp, -656
	stw sp+0, lr
	stw sp+652, r11
	stw sp+648, r12
	stw sp+644, r13
	stw sp+640, r14
	stw sp+636, r15
	stw sp+632, r16
	stw sp+628, r17
	stw sp+624, r18
	stw sp+620, r19
	stw sp+616, r20
	add r13, r6, r0
	add r12, r5, r0
	add r6, r4, r0
	add r11, r3, r0
	lui r5, %hi(.L.str.10)
	addi r5, r5, %lo(.L.str.10)
	addi r3, sp, 16
	addi r14, r0, 560
	add r4, r14, r0
	jal r31, snprintf
	xori r3, r1, 560
	slt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r14, r1, 560
	addi r15, r0, 1
	blt r12, r15, .LBB36_7
.LBB36_1:
	addi r1, sp, 16
	add r3, r1, r14
	addi r17, r0, 600
	sub r4, r17, r14
	ldw r7, r13+0
	lui r5, %hi(.L.str.11)
	addi r5, r5, %lo(.L.str.11)
	lui r6, %hi(.L.str.13)
	addi r6, r6, %lo(.L.str.13)
	jal r31, snprintf
	add r16, r1, r14
	beq r12, r15, .LBB36_6
.LBB36_2:
	addi r1, r0, 583
	bgt r16, r1, .LBB36_6
.LBB36_3:
	addi r18, r13, 4
	addi r19, r0, 2
	lui r13, %hi(.L.str.11)
	addi r13, r13, %lo(.L.str.11)
	lui r14, %hi(.L.str.12)
	addi r14, r14, %lo(.L.str.12)
	addi r20, r0, 584
.LBB36_4:
	addi r1, sp, 16
	add r3, r1, r16
	sub r4, r17, r16
	ldw r7, r18+0
	add r5, r13, r0
	add r6, r14, r0
	jal r31, snprintf
	add r16, r1, r16
	bge r19, r12, .LBB36_6
.LBB36_5:
	addi r19, r19, 1
	addi r18, r18, 4
	blt r16, r20, .LBB36_4
.LBB36_6:
	addi r14, r16, 1
	addi r1, sp, 16
	add r1, r1, r16
	addi r3, r0, 41
	stb r1+0, r3
.LBB36_7:
	addi r5, r14, 1
	addi r4, sp, 16
	add r1, r4, r14
	addi r3, r0, 61
	stb r1+0, r3
	add r3, r11, r0
	jal r31, put_item
	stw r11+68, r15
	ldw r20, sp+616
	ldw r19, sp+620
	ldw r18, sp+624
	ldw r17, sp+628
	ldw r16, sp+632
	ldw r15, sp+636
	ldw r14, sp+640
	ldw r13, sp+644
	ldw r12, sp+648
	ldw r11, sp+652
	ldw lr, sp+0
	addi sp, sp, 656
	jalr r0, r31, 0
.Lfunc_end36:
	.size	pli_put_data_name, .Lfunc_end36-pli_put_data_name
                                        # -- End function
	.p2align	2                               # -- Begin function put_item
	.type	put_item,@function
put_item:                               # @put_item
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
	ldw r1, r3+68
	beq r1, r0, .LBB37_3
.LBB37_1:
	stw r13+68, r0
	addi r1, r0, 1
	blt r11, r1, .LBB37_12
.LBB37_2:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB37_2
	jal r0, .LBB37_12
.LBB37_3:
	ldw r1, r13+20
	ldw r4, r13+60
	beq r1, r0, .LBB37_5
.LBB37_4:
	add r3, r13, r0
	jal r31, tab
	jal r0, .LBB37_7
.LBB37_5:
	beq r4, r0, .LBB37_7
.LBB37_6:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
.LBB37_7:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB37_10
.LBB37_8:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB37_10
.LBB37_9:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB37_10:
	blt r11, r14, .LBB37_12
.LBB37_11:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB37_11
.LBB37_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end37:
	.size	put_item, .Lfunc_end37-put_item
                                        # -- End function
	.globl	pli_put_data_pic                # -- Begin function pli_put_data_pic
	.p2align	2
	.type	pli_put_data_pic,@function
pli_put_data_pic:                       # @pli_put_data_pic
# %bb.0:
	jal r0, put_item
.Lfunc_end38:
	.size	pli_put_data_pic, .Lfunc_end38-pli_put_data_pic
                                        # -- End function
	.globl	pli_put_data_end                # -- Begin function pli_put_data_end
	.p2align	2
	.type	pli_put_data_end,@function
pli_put_data_end:                       # @pli_put_data_end
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	addi r4, r0, 59
	jal r31, out_symbol
	stw r11+68, r0
	stw r11+64, r0
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end39:
	.size	pli_put_data_end, .Lfunc_end39-pli_put_data_end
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
	stw sp+16, r14
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	addi r1, r0, 0
	sgt r1, r5, r1
	sub r1, r0, r1
	and r5, r5, r1
	ldw r1, r3+20
	beq r1, r0, .LBB40_2
.LBB40_1:
	ldw r1, r11+64
	beq r1, r0, .LBB40_9
.LBB40_2:
	slli r1, r5, 1
	addi r3, r1, 3
	jal r31, malloc
	add r14, r1, r0
	addi r1, r0, 39
	stb r14+0, r1
	addi r3, r0, 1
	blt r13, r3, .LBB40_8
.LBB40_3:
	addi r3, r0, 1
	jal r0, .LBB40_6
.LBB40_4:
	addi r3, r3, 2
	add r4, r14, r4
	stb r4+0, r1
.LBB40_5:
	addi r13, r13, -1
	addi r12, r12, 1
	beq r13, r0, .LBB40_8
.LBB40_6:
	ldbu r5, r12+0
	addi r4, r3, 1
	add r6, r14, r3
	stb r6+0, r5
	beq r5, r1, .LBB40_4
.LBB40_7:
	add r3, r4, r0
	jal r0, .LBB40_5
.LBB40_8:
	addi r5, r3, 1
	add r3, r14, r3
	stb r3+0, r1
	add r3, r11, r0
	add r4, r14, r0
	jal r31, put_item
	add r3, r14, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, free
.LBB40_9:
	add r3, r11, r0
	add r4, r12, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, put_item
.Lfunc_end40:
	.size	pli_put_char, .Lfunc_end40-pli_put_char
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
.Lfunc_end41:
	.size	pli_put_bit1, .Lfunc_end41-pli_put_bit1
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
.Lfunc_end42:
	.size	pli_fix2char, .Lfunc_end42-pli_fix2char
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
.LBB43_1:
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
	bne r14, r0, .LBB43_1
.LBB43_2:
	addi r8, r9, -1
	bge r8, r7, .LBB43_6
.LBB43_3:
	add r10, r4, r9
	addi r1, r7, 1
	sub r9, r7, r9
	addi r9, r9, 1
	addi lr, r0, 48
.LBB43_4:
	stb r10+0, lr
	addi r9, r9, -1
	addi r10, r10, 1
	bne r9, r0, .LBB43_4
.LBB43_5:
	add r9, r1, r0
.LBB43_6:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB43_9
.LBB43_7:
	addi lr, r0, 32
	add r11, r3, r0
	add r12, r1, r0
.LBB43_8:
	stb r11+0, lr
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB43_8
.LBB43_9:
	blt r7, r10, .LBB43_13
.LBB43_10:
	addi r10, r3, 2
	add lr, r4, r0
	add r11, r7, r0
.LBB43_11:
	ldbu r12, lr+0
	add r13, r10, r6
	stb r13+0, r12
	addi r6, r6, -1
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB43_11
.LBB43_12:
	addi r10, r6, 1
	add r6, r3, r6
	addi lr, r0, 46
	stb r6+2, lr
	blt r7, r9, .LBB43_14
	jal r0, .LBB43_16
.LBB43_13:
	addi r10, r6, 2
	bge r7, r9, .LBB43_16
.LBB43_14:
	xor r6, r7, r8
	sgt r9, r7, r8
	sub r9, r0, r9
	and r6, r6, r9
	xor r6, r8, r6
	sub r6, r6, r7
	addi r6, r6, 1
	add r4, r4, r7
.LBB43_15:
	add r7, r10, r0
	ldbu r8, r4+0
	addi r10, r10, -1
	add r7, r3, r7
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB43_15
.LBB43_16:
	addi r4, r0, -1
	bgt r5, r4, .LBB43_19
.LBB43_17:
	blt r10, r0, .LBB43_19
.LBB43_18:
	add r3, r3, r10
	addi r4, r0, 45
	stb r3+0, r4
.LBB43_19:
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
.Lfunc_end43:
	.size	fix_chars, .Lfunc_end43-fix_chars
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
.Lfunc_end44:
	.size	pli_put_fixed, .Lfunc_end44-pli_put_fixed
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
	stw r1+389, r21
	stw r1+385, r22
	add r13, r10, r0
	add r11, r5, r0
	add r12, r4, r0
	add r14, r3, r0
	andi r3, r7, 255
	srli r5, r3, 1
	srli r1, r7, 8
	andi r15, r1, 255
	stw sp+1044, r15
	add r1, r6, r5
	ldbu r7, r1+0
	andi r1, r7, 15
	addi r19, r0, 13
	seq r10, r1, r19
	addi r4, r0, 11
	seq r1, r1, r4
	or  r20, r10, r1
	stw sp+1036, r20
	addi r1, sp, 1036
	srli r7, r7, 4
	stb sp+1048, r7
	beq r5, r0, .LBB45_4
.LBB45_1:
	addi r6, r6, -1
	addi r10, r0, 1
	add r7, r0, r0
.LBB45_2:
	add lr, r5, r0
	addi r5, r5, -1
	add r16, r6, lr
	ldbu r16, r16+0
	andi r17, r16, 15
	addi r18, sp, 1036
	add r18, r18, r7
	stb r18+13, r17
	srli r16, r16, 4
	stb r18+14, r16
	addi r7, r7, 2
	bgtu lr, r10, .LBB45_2
.LBB45_3:
	addi r5, r7, 1
	jal r0, .LBB45_5
.LBB45_4:
	addi r5, r0, 1
.LBB45_5:
	addi r1, r1, 12
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r16, r3, r5
	stw sp+1040, r16
	beq r3, r0, .LBB45_11
.LBB45_6:
	addi r3, r0, 9
	add r5, r1, r0
	add r6, r16, r0
.LBB45_7:
	ldbu r7, r5+0
	sgtu r10, r7, r3
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r5+0, r7
	addi r6, r6, -1
	addi r5, r5, 1
	bne r6, r0, .LBB45_7
.LBB45_8:
	addi r3, sp, 1036
	addi r3, r3, 11
	addi r5, r0, 1
.LBB45_9:
	add r6, r16, r0
	add r7, r3, r16
	ldbu r7, r7+0
	bne r7, r0, .LBB45_12
.LBB45_10:
	addi r16, r6, -1
	stw sp+1040, r16
	bgtu r6, r5, .LBB45_9
.LBB45_11:
	stw sp+1036, r0
	add r20, r0, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB45_25
	jal r0, .LBB45_13
.LBB45_12:
	add r16, r6, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB45_25
.LBB45_13:
	andi r5, r9, 255
	srli r6, r5, 1
	srli r3, r9, 8
	andi r3, r3, 255
	stw sp+952, r3
	add r3, r8, r6
	ldbu r7, r3+0
	andi r3, r7, 15
	seq r10, r3, r19
	seq r3, r3, r4
	or  r3, r10, r3
	stw sp+944, r3
	addi r4, sp, 944
	srli r7, r7, 4
	stb sp+956, r7
	beq r6, r0, .LBB45_17
.LBB45_14:
	addi r7, r8, -1
	addi r10, r0, 1
	add r8, r0, r0
.LBB45_15:
	add lr, r6, r0
	addi r6, r6, -1
	add r17, r7, lr
	ldbu r17, r17+0
	andi r18, r17, 15
	addi r21, sp, 944
	add r21, r21, r8
	stb r21+13, r18
	srli r17, r17, 4
	stb r21+14, r17
	addi r8, r8, 2
	bgtu lr, r10, .LBB45_15
.LBB45_16:
	addi r6, r8, 1
	jal r0, .LBB45_18
.LBB45_17:
	addi r6, r0, 1
.LBB45_18:
	xor r7, r6, r5
	slt r6, r6, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r5, r6
	stw sp+948, r6
	beq r5, r0, .LBB45_24
.LBB45_19:
	addi r4, r4, 12
	addi r5, r0, 9
	add r7, r6, r0
.LBB45_20:
	ldbu r8, r4+0
	sgtu r10, r8, r5
	sub r10, r0, r10
	and r10, r8, r10
	xor r8, r8, r10
	stb r4+0, r8
	addi r7, r7, -1
	addi r4, r4, 1
	bne r7, r0, .LBB45_20
.LBB45_21:
	addi r4, sp, 944
	addi r4, r4, 11
	addi r5, r0, 1
.LBB45_22:
	add r7, r6, r0
	add r6, r4, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB45_25
.LBB45_23:
	addi r6, r7, -1
	stw sp+948, r6
	bgtu r7, r5, .LBB45_22
.LBB45_24:
	stw sp+944, r0
	add r3, r0, r0
.LBB45_25:
	addi r4, r0, 12
	bgtu r14, r4, .LBB45_107
.LBB45_26:
	slli r4, r14, 2
	lui r5, %hi(.LJTI45_0)
	addi r5, r5, %lo(.LJTI45_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB45_27:
	addi r1, sp, 2047
	addi r16, r1, 289
	addi r17, sp, 1036
	addi r18, r0, 92
	add r3, r16, r0
	add r4, r17, r0
	add r5, r18, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	addi r3, sp, 1960
	add r4, r16, r0
	add r5, r18, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+297, r0
	add r3, r16, r0
	add r4, r15, r0
	jal r31, dec_rescale
	addi r15, sp, 1128
	add r3, r15, r0
	add r4, r17, r0
	add r5, r18, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+297
	ldw r3, sp+1136
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r17, r3, r1
	add r3, r16, r0
	add r4, r17, r0
	jal r31, dec_rescale
	add r3, r15, r0
	add r4, r17, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+289
	ldw r3, sp+1128
	bne r1, r3, .LBB45_100
.LBB45_28:
	addi r4, sp, 2047
	addi r3, r4, 289
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB45_84
.LBB45_29:
	addi r4, r0, 1
	blt r3, r4, .LBB45_33
.LBB45_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB45_31:
	addi r6, sp, 2047
	addi r5, r6, 289
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB45_97
.LBB45_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB45_31
.LBB45_33:
	add r3, r0, r0
	jal r0, .LBB45_99
.LBB45_34:
	addi r14, sp, 1864
	addi r4, sp, 944
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r3, sp, 1768
	addi r4, sp, 1036
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB45_38
.LBB45_35:
	addi r3, r0, 6
	addi r4, r0, 320
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB45_38
.LBB45_36:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB45_37:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB45_37
.LBB45_38:
	ldw r1, sp+1776
	ldw r3, sp+1872
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r14, r3, r1
	addi r15, sp, 1768
	add r3, r15, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r16, sp, 1864
	add r3, r16, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r1, sp, 2047
	addi r14, r1, 97
	addi r17, r0, 92
	add r3, r14, r0
	add r4, r15, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r15, r1, 5
	add r3, r15, r0
	add r4, r16, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+105, r0
	stw r1+13, r0
	addi r3, sp, 1128
	addi r4, r1, 193
	add r5, r14, r0
	add r6, r15, r0
	jal r31, mag_divmod
	ldw r1, sp+1776
	addi r3, sp, 2047
	stw r3+201, r1
	ldw r1, sp+1768
	addi r3, r0, 0
	sne r1, r1, r3
	addi r5, sp, 2047
	ldw r4, r5+197
	sgt r3, r4, r3
	and r1, r1, r3
	addi r3, sp, 2047
	stw r3+193, r1
	addi r3, r0, 1
	blt r4, r3, .LBB45_41
.LBB45_39:
	ldw r3, sp+1864
	beq r3, r1, .LBB45_41
.LBB45_40:
	addi r14, sp, 392
	addi r4, sp, 1864
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 484
	addi r1, sp, 2047
	addi r17, r1, 193
	add r3, r16, r0
	add r4, r17, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r14, r1, 105
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 192
	add r3, r17, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, memcpy
.LBB45_41:
	addi r3, sp, 1960
	addi r1, sp, 2047
	addi r4, r1, 193
	addi r5, r0, 92
	jal r31, memcpy
	jal r0, .LBB45_109
.LBB45_42:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	add r16, r9, r0
	jal r31, memcpy
	ldw r1, sp+1968
	ble r1, r16, .LBB45_109
.LBB45_43:
	addi r1, r16, 1
	addi r3, r0, 1
	stw sp+1132, r3
	addi r3, r0, 5
	stb sp+1140, r3
	stw sp+1136, r1
	stw sp+1128, r20
	addi r14, sp, 760
	addi r4, sp, 1128
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r17, sp, 852
	addi r4, sp, 1036
	add r3, r17, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r17
	stw sp+92, r14
	addi r1, sp, 2047
	addi r14, r1, 105
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 192
	add r3, r14, r0
	add r4, r16, r0
	jal r31, dec_rescale
	jal r0, .LBB45_109
.LBB45_44:
	ldw r7, sp+948
	add r6, r7, r16
	xori r4, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r5, r4, 80
	addi r4, r0, 1
	blt r6, r4, .LBB45_47
.LBB45_45:
	addi r8, sp, 1128
	add r9, r5, r0
.LBB45_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB45_46
.LBB45_47:
	blt r16, r4, .LBB45_54
.LBB45_48:
	addi r8, sp, 944
	blt r7, r4, .LBB45_54
.LBB45_49:
	addi r8, r8, 12
	addi r9, sp, 1128
	add r10, r0, r0
	jal r0, .LBB45_51
.LBB45_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r16, .LBB45_54
.LBB45_51:
	add lr, r1, r10
	add r17, r9, r0
	add r18, r0, r0
.LBB45_52:
	add r21, r10, r18
	bge r21, r5, .LBB45_50
.LBB45_53:
	ldbu r21, lr+0
	add r22, r8, r18
	ldbu r22, r22+0
	mul r21, r22, r21
	ldw r22, r17+0
	add r21, r21, r22
	stw r17+0, r21
	addi r18, r18, 1
	addi r17, r17, 4
	bne r7, r18, .LBB45_52
	jal r0, .LBB45_50
.LBB45_54:
	blt r6, r4, .LBB45_91
.LBB45_55:
	addi r1, sp, 1128
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB45_57
.LBB45_56:
	srli r16, lr, 31
	srli lr, lr, 2
	add lr, lr, r16
	mul lr, lr, r7
	sub r10, r10, lr
	addi lr, sp, 1960
	add r8, lr, r8
	stb r8+12, r10
	addi r1, r1, 4
	add r8, r9, r0
	beq r5, r9, .LBB45_85
.LBB45_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB45_56
.LBB45_58:
	srli r16, lr, 31
	srai r17, lr, 2
	add r16, r17, r16
	ldw r17, r1+0
	add r16, r17, r16
	stw r1+0, r16
	jal r0, .LBB45_56
.LBB45_59:
	srli r1, r11, 8
	andi r16, r1, 255
	addi r1, sp, 2047
	addi r14, r1, 193
	addi r4, sp, 944
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r3, r1, 97
	addi r4, sp, 1036
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB45_63
.LBB45_60:
	addi r3, r0, 6
	addi r4, r0, 320
	add r5, r13, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB45_63
.LBB45_61:
	lui r17, %hi(on_st)
	addi r18, r0, 48
.LBB45_62:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB45_62
.LBB45_63:
	addi r3, sp, 2047
	ldw r1, r3+201
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+105
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+105, r0
	stw r1+201, r0
	blt r4, r0, .LBB45_93
.LBB45_64:
	addi r3, r1, 97
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+105, r0
	jal r0, .LBB45_94
.LBB45_65:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r20, r1
	sgt r1, r16, r1
	and r1, r3, r1
	stw sp+1960, r1
	jal r0, .LBB45_109
.LBB45_66:
	addi r14, sp, 24
	addi r4, sp, 944
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 116
	addi r4, sp, 1036
	add r3, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r3, r1, 105
	add r4, r0, r0
	jal r0, .LBB45_68
.LBB45_67:
	addi r14, sp, 208
	addi r4, sp, 944
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 300
	addi r4, sp, 1036
	add r3, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r3, r1, 105
	addi r4, r0, 1
.LBB45_68:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB45_109
.LBB45_69:
	addi r15, sp, 1128
	addi r4, sp, 944
	addi r16, r0, 92
	add r3, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r17, r1, 193
	addi r4, sp, 1036
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+201
	ldw r3, sp+1136
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r16, r3, r1
	add r3, r17, r0
	add r4, r16, r0
	jal r31, dec_rescale
	add r3, r15, r0
	add r4, r16, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+193
	ldw r3, sp+1128
	bne r1, r3, .LBB45_88
.LBB45_70:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB45_95
.LBB45_71:
	addi r4, r0, 1
	blt r3, r4, .LBB45_75
.LBB45_72:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB45_73:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB45_104
.LBB45_74:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB45_73
.LBB45_75:
	add r3, r0, r0
	jal r0, .LBB45_106
.LBB45_76:
	addi r15, sp, 1128
	addi r4, sp, 944
	addi r16, r0, 92
	add r3, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r17, r1, 193
	addi r4, sp, 1036
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+201
	ldw r3, sp+1136
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r16, r3, r1
	add r3, r17, r0
	add r4, r16, r0
	jal r31, dec_rescale
	add r3, r15, r0
	add r4, r16, r0
	jal r31, dec_rescale
	addi r3, sp, 2047
	ldw r1, r3+193
	ldw r3, sp+1128
	bne r1, r3, .LBB45_90
.LBB45_77:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB45_96
.LBB45_78:
	addi r4, r0, 1
	blt r3, r4, .LBB45_82
.LBB45_79:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB45_80:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB45_119
.LBB45_81:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB45_80
.LBB45_82:
	add r3, r0, r0
	jal r0, .LBB45_121
.LBB45_83:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1960, r0
	jal r0, .LBB45_109
.LBB45_84:
	slt r3, r3, r4
	jal r0, .LBB45_98
.LBB45_85:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	addi r1, sp, 1960
	addi r1, r1, 11
.LBB45_86:
	add r3, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB45_103
.LBB45_87:
	addi r5, r3, -1
	stw sp+1964, r5
	bgtu r3, r4, .LBB45_86
	jal r0, .LBB45_92
.LBB45_88:
	beq r1, r0, .LBB45_107
.LBB45_89:
	addi r3, sp, 1960
	addi r4, sp, 944
	jal r0, .LBB45_108
.LBB45_90:
	bne r1, r0, .LBB45_107
	jal r0, .LBB45_89
.LBB45_91:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	bne r6, r0, .LBB45_103
.LBB45_92:
	stw sp+1960, r0
	bne r14, r19, .LBB45_109
	jal r0, .LBB45_118
.LBB45_93:
	sub r4, r0, r4
	addi r3, r1, 193
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+201, r0
.LBB45_94:
	addi r3, sp, 1960
	addi r4, sp, 1128
	addi r5, r1, 97
	addi r6, r1, 193
	jal r31, mag_divmod
	addi r3, sp, 2047
	ldw r1, r3+97
	addi r4, sp, 2047
	ldw r3, r4+193
	sne r1, r1, r3
	ldw r3, sp+1964
	addi r4, r0, 0
	sgt r3, r3, r4
	and r1, r1, r3
	stw sp+1960, r1
	stw sp+1968, r16
	jal r0, .LBB45_109
.LBB45_95:
	slt r3, r3, r4
	jal r0, .LBB45_105
.LBB45_96:
	slt r3, r3, r4
	jal r0, .LBB45_120
.LBB45_97:
	sltu r3, r5, r6
.LBB45_98:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB45_99:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB45_103
.LBB45_100:
	addi r1, r0, 9
	sne r1, r14, r1
	addi r3, r0, 0
	sne r3, r20, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB45_102
.LBB45_101:
	addi r4, r0, 10
	seq r4, r14, r4
	and r3, r4, r3
	beq r3, r0, .LBB45_103
.LBB45_102:
	sub r3, r0, r20
	ori  r4, r3, 1
	stw sp+1128, r20
	srai r3, r3, 31
	xor r4, r4, r3
	sub r3, r4, r3
	stw sp+1132, r1
	stb sp+1140, r3
	stw sp+1136, r0
	addi r15, sp, 576
	addi r4, sp, 1128
	addi r16, r0, 92
	add r3, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r17, sp, 668
	addi r18, sp, 1960
	add r3, r17, r0
	add r4, r18, r0
	add r5, r16, r0
	jal r31, memcpy
	addi sp, sp, -192
	stw sp+0, r17
	stw sp+92, r15
	add r3, r18, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 192
.LBB45_103:
	bne r14, r19, .LBB45_109
	jal r0, .LBB45_118
.LBB45_104:
	sltu r3, r5, r6
.LBB45_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB45_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB45_89
.LBB45_107:
	addi r3, sp, 1960
	addi r4, sp, 1036
.LBB45_108:
	addi r5, r0, 92
	jal r31, memcpy
	beq r14, r19, .LBB45_118
.LBB45_109:
	addi r14, sp, 1128
	addi r4, sp, 1960
	addi r5, r0, 92
	add r3, r14, r0
	jal r31, memcpy
	srli r1, r11, 8
	andi r4, r1, 255
	add r3, r14, r0
	jal r31, dec_rescale
	ldw r1, sp+1132
	addi r3, r0, 1
	blt r1, r3, .LBB45_113
.LBB45_110:
	addi r4, sp, 1128
	addi r4, r4, 11
.LBB45_111:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB45_114
.LBB45_112:
	addi r1, r5, -1
	stw sp+1132, r1
	bgtu r5, r3, .LBB45_111
.LBB45_113:
	andi r3, r11, 255
	bgt r1, r3, .LBB45_115
	jal r0, .LBB45_118
.LBB45_114:
	add r1, r5, r0
	andi r3, r11, 255
	ble r1, r3, .LBB45_118
.LBB45_115:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 2
	addi r4, r0, 310
	add r5, r13, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB45_118
.LBB45_116:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB45_117:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB45_117
.LBB45_118:
	addi r5, sp, 1960
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	addi r1, sp, 2047
	ldw r22, r1+385
	ldw r21, r1+389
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
.LBB45_119:
	sltu r3, r5, r6
.LBB45_120:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB45_121:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB45_89
	jal r0, .LBB45_107
.Lfunc_end45:
	.size	pli_dec, .Lfunc_end45-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI45_0,@object
.LJTI45_0:
	.word	.LBB45_66
	.word	.LBB45_67
	.word	.LBB45_44
	.word	.LBB45_59
	.word	.LBB45_34
	.word	.LBB45_69
	.word	.LBB45_76
	.word	.LBB45_65
	.word	.LBB45_83
	.word	.LBB45_27
	.word	.LBB45_27
	.word	.LBB45_27
	.word	.LBB45_42
	.size	.LJTI45_0, 52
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
	beq r4, r0, .LBB46_2
.LBB46_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB46_2:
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
	bne r3, r5, .LBB46_13
.LBB46_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB46_25
.LBB46_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB46_5:
	add r13, r14, r0
	bge r14, r4, .LBB46_8
.LBB46_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB46_9
.LBB46_7:
	add r15, r0, r0
	jal r0, .LBB46_10
.LBB46_8:
	add r14, r0, r0
	bge r13, r1, .LBB46_7
.LBB46_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB46_10:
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
	bne r15, r0, .LBB46_12
.LBB46_11:
	bleu r13, lr, .LBB46_5
.LBB46_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB46_44
.LBB46_13:
	bne r4, r1, .LBB46_18
.LBB46_14:
	addi r6, r0, 1
	blt r4, r6, .LBB46_31
.LBB46_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB46_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB46_30
.LBB46_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB46_16
	jal r0, .LBB46_31
.LBB46_18:
	bge r4, r1, .LBB46_31
.LBB46_19:
	addi r3, r0, 1
	blt r1, r3, .LBB46_42
.LBB46_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB46_23
.LBB46_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB46_22:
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
	beq r1, r10, .LBB46_26
.LBB46_23:
	blt r10, r4, .LBB46_21
.LBB46_24:
	add r12, r0, r0
	jal r0, .LBB46_22
.LBB46_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB46_44
.LBB46_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB46_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB46_43
.LBB46_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB46_27
.LBB46_29:
	add r3, r5, r0
	jal r0, .LBB46_44
.LBB46_30:
	bltu r8, r9, .LBB46_19
.LBB46_31:
	addi r5, r0, 1
	blt r4, r5, .LBB46_41
.LBB46_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB46_35
.LBB46_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB46_34:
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
	beq r4, r10, .LBB46_37
.LBB46_35:
	blt r10, r1, .LBB46_33
.LBB46_36:
	add r12, r0, r0
	jal r0, .LBB46_34
.LBB46_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB46_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB46_44
.LBB46_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB46_38
.LBB46_40:
	add r1, r4, r0
	jal r0, .LBB46_44
.LBB46_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB46_44
.LBB46_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB46_44
.LBB46_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB46_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB46_48
.LBB46_45:
	addi r4, r11, 11
.LBB46_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB46_50
.LBB46_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB46_46
	jal r0, .LBB46_49
.LBB46_48:
	bne r1, r0, .LBB46_50
.LBB46_49:
	stw r11+0, r0
.LBB46_50:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end46:
	.size	dec_addsub, .Lfunc_end46-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB47_5
.LBB47_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB47_4
.LBB47_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB47_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB47_3
.LBB47_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB47_14
.LBB47_5:
	bge r1, r4, .LBB47_15
.LBB47_6:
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
	blt r5, r6, .LBB47_9
.LBB47_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB47_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB47_8
.LBB47_9:
	blt r1, r6, .LBB47_12
.LBB47_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB47_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB47_11
.LBB47_12:
	ldw r5, r3+4
	ble r5, r0, .LBB47_20
.LBB47_13:
	add r5, r5, r1
.LBB47_14:
	stw r3+4, r5
	jal r0, .LBB47_16
.LBB47_15:
	ldw r5, r3+4
.LBB47_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB47_21
.LBB47_17:
	addi r4, r3, 11
.LBB47_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB47_23
.LBB47_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB47_18
	jal r0, .LBB47_22
.LBB47_20:
	stw r3+8, r4
.LBB47_21:
	bne r5, r0, .LBB47_23
.LBB47_22:
	stw r3+0, r0
.LBB47_23:
	jalr r0, r31, 0
.Lfunc_end47:
	.size	dec_rescale, .Lfunc_end47-dec_rescale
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
	jal r0, .LBB48_3
.LBB48_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB48_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB48_5
.LBB48_3:
	blt r5, r3, .LBB48_1
.LBB48_4:
	add r6, r0, r0
	jal r0, .LBB48_2
.LBB48_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB48_7
.LBB48_6:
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
	ble r6, r0, .LBB48_15
.LBB48_7:
	add r6, r8, r0
	bne r8, r3, .LBB48_6
.LBB48_8:
	beq r14, r0, .LBB48_13
.LBB48_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB48_10:
	beq r8, r0, .LBB48_12
.LBB48_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB48_10
.LBB48_12:
	sne r8, r9, r5
	jal r0, .LBB48_14
.LBB48_13:
	add r8, r0, r0
.LBB48_14:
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
	bgt r6, r0, .LBB48_7
.LBB48_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end48:
	.size	dec_pack, .Lfunc_end48-dec_pack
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
	beq r9, r0, .LBB49_4
.LBB49_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB49_2:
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
	bgtu r11, lr, .LBB49_2
.LBB49_3:
	addi r3, r10, 1
	jal r0, .LBB49_5
.LBB49_4:
	addi r3, r0, 1
.LBB49_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB49_11
.LBB49_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB49_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB49_7
.LBB49_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB49_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB49_12
.LBB49_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB49_9
.LBB49_11:
	stw sp+16, r0
.LBB49_12:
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
	beq r7, r0, .LBB49_16
.LBB49_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB49_14:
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
	bgtu r8, r6, .LBB49_14
.LBB49_15:
	addi r4, r5, 1
	jal r0, .LBB49_17
.LBB49_16:
	addi r4, r0, 1
.LBB49_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB49_23
.LBB49_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB49_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB49_19
.LBB49_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB49_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB49_24
.LBB49_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB49_21
.LBB49_23:
	stw sp+112, r0
.LBB49_24:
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
	bne r1, r3, .LBB49_31
.LBB49_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB49_32
.LBB49_26:
	addi r4, r0, 1
	blt r3, r4, .LBB49_30
.LBB49_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB49_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB49_33
.LBB49_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB49_28
.LBB49_30:
	add r3, r0, r0
	jal r0, .LBB49_35
.LBB49_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB49_36
.LBB49_32:
	slt r3, r3, r4
	jal r0, .LBB49_34
.LBB49_33:
	sltu r3, r5, r6
.LBB49_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB49_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB49_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end49:
	.size	pli_dec_cmp, .Lfunc_end49-pli_dec_cmp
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
	beq r5, r0, .LBB50_4
.LBB50_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB50_2:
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
	bgtu r8, r7, .LBB50_2
.LBB50_3:
	addi r3, r6, 1
	jal r0, .LBB50_5
.LBB50_4:
	addi r3, r0, 1
.LBB50_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB50_11
.LBB50_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB50_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB50_7
.LBB50_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB50_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB50_12
.LBB50_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB50_9
.LBB50_11:
	stw sp+20, r0
.LBB50_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB50_15
.LBB50_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB50_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB50_14
	jal r0, .LBB50_16
.LBB50_15:
	add r4, r0, r0
.LBB50_16:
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
.Lfunc_end50:
	.size	pli_dec2int, .Lfunc_end50-pli_dec2int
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
	beq r5, r0, .LBB51_3
.LBB51_1:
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
.LBB51_2:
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
	bne r13, r0, .LBB51_2
.LBB51_3:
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
.Lfunc_end51:
	.size	pli_int2dec, .Lfunc_end51-pli_int2dec
                                        # -- End function
	.globl	pli_bin2dec                     # -- Begin function pli_bin2dec
	.p2align	2
	.type	pli_bin2dec,@function
pli_bin2dec:                            # @pli_bin2dec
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
	add r14, r6, r0
	add r13, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r3, sp, 48
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, r0, 31
	sgtu r1, r14, r1
	sub r4, r0, r1
	addi r1, r0, 1
	blt r14, r1, .LBB52_5
.LBB52_1:
	addi r8, r0, -1
	sll r7, r8, r14
	xori r5, r14, 31
	lui r6, 524288
	addi r6, r6, -1
	srl r6, r6, r5
	or  r9, r7, r6
	addi r6, r14, -32
	sll r10, r8, r6
	xor r10, r10, r9
	and r10, r10, r4
	xor r9, r9, r10
	and r10, r7, r4
	xor r10, r7, r10
	xor r7, r9, r8
	xor r8, r10, r8
	addi r9, sp, 16
	addi r10, r0, 10
	add lr, r14, r0
	add r15, r3, r0
	add r16, r0, r0
.LBB52_2:
	and r16, r16, r7
	and r15, r15, r8
	mulhu r17, r15, r10
	mul r16, r16, r10
	add r16, r17, r16
	mul r15, r15, r10
	srl r17, r16, r6
	slli r18, r16, 1
	sll r18, r18, r5
	srl r19, r15, r14
	or  r18, r19, r18
	xor r17, r17, r18
	and r17, r17, r4
	xor r17, r18, r17
	stb r9+0, r17
	addi lr, lr, -1
	addi r9, r9, 1
	bne lr, r0, .LBB52_2
.LBB52_3:
	addi r5, sp, 48
	addi r5, r5, 12
	addi r6, sp, 16
	addi r6, r6, -1
	add r7, r14, r0
.LBB52_4:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r6, r8
	ldbu r9, r9+0
	ldw r10, sp+52
	addi lr, r10, 1
	stw sp+52, lr
	add r10, r5, r10
	stb r10+0, r9
	bgtu r8, r1, .LBB52_4
.LBB52_5:
	srl r3, r3, r14
	and r4, r3, r4
	xor r3, r3, r4
	beq r3, r0, .LBB52_8
.LBB52_6:
	addi r4, sp, 48
	addi r4, r4, 12
	lui r5, 838861
	addi r5, r5, -819
	addi r6, r0, 10
	addi r7, r0, 9
.LBB52_7:
	add r8, r3, r0
	mulhu r3, r3, r5
	srli r3, r3, 3
	mul r9, r3, r6
	sub r9, r8, r9
	ldw r10, sp+52
	addi lr, r10, 1
	stw sp+52, lr
	add r10, r4, r10
	stb r10+0, r9
	bgtu r8, r7, .LBB52_7
.LBB52_8:
	stw sp+56, r14
	srli r3, r13, 31
	stw sp+48, r3
	ldw r3, sp+52
	blt r3, r1, .LBB52_12
.LBB52_9:
	addi r4, sp, 48
	addi r4, r4, 11
.LBB52_10:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB52_14
.LBB52_11:
	addi r3, r5, -1
	stw sp+52, r3
	bgtu r5, r1, .LBB52_10
	jal r0, .LBB52_13
.LBB52_12:
	bne r3, r0, .LBB52_14
.LBB52_13:
	stw sp+48, r0
.LBB52_14:
	addi r5, sp, 48
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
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
.Lfunc_end52:
	.size	pli_bin2dec, .Lfunc_end52-pli_bin2dec
                                        # -- End function
	.globl	pli_dec2bin                     # -- Begin function pli_dec2bin
	.p2align	2
	.type	pli_dec2bin,@function
pli_dec2bin:                            # @pli_dec2bin
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	stw sp+112, r14
	stw sp+108, r15
	andi r8, r4, 255
	srli r9, r8, 1
	srli r1, r4, 8
	andi r1, r1, 255
	stw sp+24, r1
	add r4, r3, r9
	ldbu r4, r4+0
	andi r6, r4, 15
	addi r7, r0, 13
	seq r7, r6, r7
	addi r10, r0, 11
	seq r6, r6, r10
	or  r7, r7, r6
	stw sp+16, r7
	addi r6, sp, 16
	srli r4, r4, 4
	stb sp+28, r4
	beq r9, r0, .LBB53_4
.LBB53_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r4, r0, r0
.LBB53_2:
	add lr, r9, r0
	addi r9, r9, -1
	add r11, r3, lr
	ldbu r11, r11+0
	andi r12, r11, 15
	add r13, r6, r4
	stb r13+13, r12
	srli r11, r11, 4
	stb r13+14, r11
	addi r4, r4, 2
	bgtu lr, r10, .LBB53_2
.LBB53_3:
	addi r3, r4, 1
	jal r0, .LBB53_5
.LBB53_4:
	addi r3, r0, 1
.LBB53_5:
	xor r4, r3, r8
	slt r3, r3, r8
	sub r3, r0, r3
	and r3, r4, r3
	xor r4, r8, r3
	stw sp+20, r4
	beq r8, r0, .LBB53_11
.LBB53_6:
	addi r3, r6, 12
	addi r8, r0, 9
	add r9, r4, r0
.LBB53_7:
	ldbu r10, r3+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r3+0, r10
	addi r9, r9, -1
	addi r3, r3, 1
	bne r9, r0, .LBB53_7
.LBB53_8:
	addi r3, r6, 11
	addi r8, r0, 1
.LBB53_9:
	add r9, r4, r0
	add r4, r3, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB53_20
.LBB53_10:
	addi r4, r9, -1
	stw sp+20, r4
	bgtu r9, r8, .LBB53_9
.LBB53_11:
	stw sp+16, r0
	addi r3, r0, 1
	ble r4, r1, .LBB53_21
.LBB53_12:
	addi r8, r6, 11
	addi r9, r0, 10
	add r10, r4, r0
	add r7, r0, r0
.LBB53_13:
	addi lr, r10, -1
	mul r7, r7, r9
	add r10, r8, r10
	ldbu r10, r10+0
	add r7, r7, r10
	add r10, lr, r0
	bgt lr, r1, .LBB53_13
.LBB53_14:
	addi lr, r0, 1
	beq r1, r0, .LBB53_22
.LBB53_15:
	addi r11, r6, 11
	addi r12, r0, 1
	addi r13, r0, 10
	add r6, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	add r10, r0, r0
	jal r0, .LBB53_18
.LBB53_16:
	add r1, r0, r0
.LBB53_17:
	mulhu r15, r9, r13
	mul r10, r10, r13
	add r10, r15, r10
	mul r15, r9, r13
	add r9, r15, r1
	sltu r1, r9, r15
	add r10, r10, r1
	mulhu r1, r6, r13
	mul r8, r8, r13
	add r8, r1, r8
	mul r6, r6, r13
	addi r1, r14, -1
	ble r14, r12, .LBB53_23
.LBB53_18:
	add r14, r1, r0
	bgt r1, r4, .LBB53_16
.LBB53_19:
	add r1, r11, r14
	ldbu r1, r1+0
	jal r0, .LBB53_17
.LBB53_20:
	xori r3, r7, 1
	add r4, r9, r0
	bgt r4, r1, .LBB53_12
.LBB53_21:
	add r7, r0, r0
	addi lr, r0, 1
	bne r1, r0, .LBB53_15
.LBB53_22:
	add r9, r0, r0
	add r10, r0, r0
	add r6, lr, r0
	add r8, r0, r0
.LBB53_23:
	blt r5, lr, .LBB53_25
.LBB53_24:
	srli r1, r9, 31
	slli r4, r10, 1
	or  r1, r4, r1
	slli r4, r9, 1
	slli r7, r7, 1
	sgeu r9, r4, r6
	sgeu r10, r1, r8
	xor r9, r9, r10
	seq lr, r1, r8
	and r9, r9, lr
	xor r9, r10, r9
	or  r7, r7, r9
	sub r9, r0, r9
	and r10, r8, r9
	and r9, r6, r9
	sltu lr, r4, r9
	sub r1, r1, r10
	sub r10, r1, lr
	sub r9, r4, r9
	addi r5, r5, -1
	bne r5, r0, .LBB53_24
.LBB53_25:
	sub r1, r0, r7
	xor r4, r7, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r1, r1, r3
	ldw r15, sp+108
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end53:
	.size	pli_dec2bin, .Lfunc_end53-pli_dec2bin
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
	beq r3, r0, .LBB54_4
.LBB54_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB54_2:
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
	bgtu r7, r6, .LBB54_2
.LBB54_3:
	addi r3, r5, 1
	jal r0, .LBB54_5
.LBB54_4:
	addi r3, r0, 1
.LBB54_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB54_11
.LBB54_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB54_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB54_7
.LBB54_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB54_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB54_12
.LBB54_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB54_9
.LBB54_11:
	stw sp+24, r0
.LBB54_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB54_15
.LBB54_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB54_14:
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
	bgtu r8, r4, .LBB54_14
	jal r0, .LBB54_16
.LBB54_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB54_16:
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
.Lfunc_end54:
	.size	pli_dec2char, .Lfunc_end54-pli_dec2char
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
.Lfunc_end55:
	.size	pli_put_dec, .Lfunc_end55-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI56_0,@object
.LCPI56_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI56_0, 8
	.type	.LCPI56_1,@object
.LCPI56_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI56_1, 8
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
	beq r5, r0, .LBB56_4
.LBB56_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB56_2:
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
	bgtu r10, r9, .LBB56_2
.LBB56_3:
	addi r3, r8, 1
	jal r0, .LBB56_5
.LBB56_4:
	addi r3, r0, 1
.LBB56_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB56_11
.LBB56_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB56_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB56_7
.LBB56_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB56_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB56_12
.LBB56_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB56_9
.LBB56_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB56_13
.LBB56_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB56_13:
	lui r8, %hi(.LCPI56_0)
	addi r8, r8, %lo(.LCPI56_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB56_16
.LBB56_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI56_1)
	addi r9, r9, %lo(.LCPI56_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB56_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB56_15
.LBB56_16:
	beq r1, r0, .LBB56_19
.LBB56_17:
	lui r8, %hi(.LCPI56_1)
	addi r8, r8, %lo(.LCPI56_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB56_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB56_18
.LBB56_19:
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
.Lfunc_end56:
	.size	pli_dec2dbl, .Lfunc_end56-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI57_0,@object
.LCPI57_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI57_0, 8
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
	lui r1, %hi(.LCPI57_0)
	addi r1, r1, %lo(.LCPI57_0)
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
	lui r5, %hi(.L.str.15)
	addi r5, r5, %lo(.L.str.15)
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
	blt r1, r4, .LBB57_11
.LBB57_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB57_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB57_4
.LBB57_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB57_4:
	blt r4, r1, .LBB57_6
.LBB57_5:
	addi r4, r4, -1
	blt r3, r7, .LBB57_2
.LBB57_6:
	blt r3, r1, .LBB57_10
.LBB57_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB57_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB57_12
.LBB57_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB57_8
	jal r0, .LBB57_11
.LBB57_10:
	bne r3, r0, .LBB57_12
.LBB57_11:
	stw sp+24, r0
.LBB57_12:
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
.Lfunc_end57:
	.size	pli_dbl2dec, .Lfunc_end57-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI58_0,@object
.LCPI58_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI58_0, 8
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
	lui r1, %hi(.LCPI58_0)
	addi r1, r1, %lo(.LCPI58_0)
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
	lui r5, %hi(.L.str.16)
	addi r5, r5, %lo(.L.str.16)
	addi r13, sp, 60
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r13, r0
	jal r31, strchr
	add r13, r1, r0
	beq r1, r0, .LBB58_2
.LBB58_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB58_3
.LBB58_2:
	add r1, r0, r0
.LBB58_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB58_9
.LBB58_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB58_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB58_7
.LBB58_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB58_7:
	bgeu r4, r13, .LBB58_9
.LBB58_8:
	addi r4, r4, 1
	blt r7, r6, .LBB58_5
.LBB58_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB58_18
.LBB58_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB58_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB58_17
.LBB58_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB58_11
.LBB58_13:
	addi r4, r0, 2
	blt r12, r4, .LBB58_16
.LBB58_14:
	add r4, r3, r0
.LBB58_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB58_15
.LBB58_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB58_18
.LBB58_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB58_18:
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
	blt r12, r1, .LBB58_21
.LBB58_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB58_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB58_20
.LBB58_21:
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
	bltu r3, r4, .LBB58_23
.LBB58_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB58_24
.LBB58_23:
	add r1, r5, r0
.LBB58_24:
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
.Lfunc_end58:
	.size	pli_flt2char, .Lfunc_end58-pli_flt2char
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
.Lfunc_end59:
	.size	pli_put_flt, .Lfunc_end59-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI60_0,@object
.LCPI60_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI60_0, 8
	.type	.LCPI60_1,@object
.LCPI60_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI60_1, 8
	.type	.LCPI60_2,@object
.LCPI60_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI60_2, 8
	.type	.LCPI60_3,@object
.LCPI60_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI60_3, 8
	.type	.LCPI60_4,@object
.LCPI60_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI60_4, 8
	.type	.LCPI60_5,@object
.LCPI60_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI60_5, 8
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
	lui r1, %hi(.LCPI60_0)
	addi r1, r1, %lo(.LCPI60_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 33
	bgtu r3, r1, .LBB60_74
.LBB60_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI60_0)
	addi r3, r3, %lo(.LJTI60_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB60_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_4
.LBB60_3:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_4:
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
.LBB60_5:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB60_66
.LBB60_6:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_8
.LBB60_7:
	lui r7, %hi(.L.str.26)
	addi r7, r7, %lo(.L.str.26)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_8:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_11
.LBB60_9:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_11
.LBB60_10:
	lui r7, %hi(.L.str.27)
	addi r7, r7, %lo(.L.str.27)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_11:
	feq.d r1, r12, r16
	bne r1, r0, .LBB60_74
	jal r0, .LBB60_22
.LBB60_12:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB60_74
.LBB60_13:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_15
.LBB60_14:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB60_15:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB60_74
.LBB60_16:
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
.LBB60_17:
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
.LBB60_18:
	feq.d r11, r12, r16
	xori r1, r11, 1
	bne r1, r0, .LBB60_21
.LBB60_19:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_21
.LBB60_20:
	lui r7, %hi(.L.str.27)
	addi r7, r7, %lo(.L.str.27)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_21:
	bne r11, r0, .LBB60_74
.LBB60_22:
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
.LBB60_23:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_26
.LBB60_24:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_26
.LBB60_25:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_26:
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
.LBB60_27:
	flt.d r1, r14, r12
	jal r0, .LBB60_53
.LBB60_28:
	feq.d r1, r12, r16
	bne r1, r0, .LBB60_74
.LBB60_29:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+20
	fcvt.d.w r16, r1
	jal r0, .LBB60_74
.LBB60_30:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB60_60
.LBB60_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB60_57
.LBB60_32:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_34
.LBB60_33:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_34:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI60_5)
	addi r1, r1, %lo(.LCPI60_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB60_74
.LBB60_35:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_37
.LBB60_36:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_37:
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
.LBB60_38:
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
.LBB60_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI60_3)
	addi r1, r1, %lo(.LCPI60_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB60_41
.LBB60_40:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_41:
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
.LBB60_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI60_3)
	addi r1, r1, %lo(.LCPI60_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB60_44
.LBB60_43:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_44:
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
.LBB60_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI60_3)
	addi r1, r1, %lo(.LCPI60_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB60_47
.LBB60_46:
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_47:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI60_4)
	addi r1, r1, %lo(.LCPI60_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB60_74
.LBB60_48:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_50
.LBB60_49:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_50:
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
.LBB60_51:
	lui r1, %hi(.LCPI60_2)
	addi r1, r1, %lo(.LCPI60_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI60_1)
	addi r1, r1, %lo(.LCPI60_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB60_55
.LBB60_52:
	flt.d r1, r12, r14
.LBB60_53:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB60_74
.LBB60_54:
	add r3, r12, r0
	add r4, r13, r0
.LBB60_55:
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
.LBB60_56:
	lui r1, %hi(.LCPI60_2)
	addi r1, r1, %lo(.LCPI60_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI60_1)
	addi r1, r1, %lo(.LCPI60_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB60_57:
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
.LBB60_58:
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
.LBB60_59:
	lui r1, %hi(.LCPI60_2)
	addi r1, r1, %lo(.LCPI60_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI60_1)
	addi r1, r1, %lo(.LCPI60_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB60_60:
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
.LBB60_61:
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
.LBB60_62:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_65
.LBB60_63:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_65
.LBB60_64:
	lui r7, %hi(.L.str.25)
	addi r7, r7, %lo(.L.str.25)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB60_65:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
.LBB60_66:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI60_1)
	addi r1, r1, %lo(.LCPI60_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI60_2)
	addi r1, r1, %lo(.LCPI60_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB60_74
.LBB60_67:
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
	lui r5, %hi(.L.str.28)
	addi r5, r5, %lo(.L.str.28)
	addi r11, sp, 20
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	jal r0, .LBB60_73
.LBB60_68:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB60_70
.LBB60_69:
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
.LBB60_70:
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
.LBB60_71:
	feq.d r1, r12, r16
	bne r1, r0, .LBB60_74
.LBB60_72:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r14
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB60_73:
	add r16, r1, r0
	add r17, r2, r0
.LBB60_74:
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
.Lfunc_end60:
	.size	pli_math, .Lfunc_end60-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI60_0,@object
.LJTI60_0:
	.word	.LBB60_2
	.word	.LBB60_38
	.word	.LBB60_48
	.word	.LBB60_32
	.word	.LBB60_35
	.word	.LBB60_54
	.word	.LBB60_30
	.word	.LBB60_31
	.word	.LBB60_42
	.word	.LBB60_39
	.word	.LBB60_58
	.word	.LBB60_17
	.word	.LBB60_16
	.word	.LBB60_61
	.word	.LBB60_45
	.word	.LBB60_51
	.word	.LBB60_59
	.word	.LBB60_56
	.word	.LBB60_5
	.word	.LBB60_23
	.word	.LBB60_62
	.word	.LBB60_6
	.word	.LBB60_18
	.word	.LBB60_12
	.word	.LBB60_69
	.word	.LBB60_70
	.word	.LBB60_68
	.word	.LBB60_67
	.word	.LBB60_13
	.word	.LBB60_27
	.word	.LBB60_52
	.word	.LBB60_74
	.word	.LBB60_28
	.word	.LBB60_71
	.size	.LJTI60_0, 136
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
	beq r1, r0, .LBB61_2
.LBB61_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB61_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_char2dec, .Lfunc_end61-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI62_0,@object
.LCPI62_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI62_0, 8
	.type	.LCPI62_1,@object
.LCPI62_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI62_1, 8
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
	jal r0, .LBB62_3
.LBB62_1:
	beq r21, r4, .LBB62_57
.LBB62_2:
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB62_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB62_6
.LBB62_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB62_6
.LBB62_5:
	addi r21, r21, 1
	bne r4, r21, .LBB62_4
	jal r0, .LBB62_56
.LBB62_6:
	beq r21, r4, .LBB62_56
.LBB62_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB62_9
.LBB62_8:
	addi r5, r0, 43
	bne r1, r5, .LBB62_10
.LBB62_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB62_2
	jal r0, .LBB62_11
.LBB62_10:
	add r1, r0, r0
	bge r21, r4, .LBB62_2
.LBB62_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB62_16
.LBB62_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB62_20
.LBB62_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB62_14:
	add r5, r10, r0
.LBB62_15:
	addi r21, r21, 1
	beq r4, r21, .LBB62_26
.LBB62_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB62_21
.LBB62_17:
	beq r5, r0, .LBB62_23
.LBB62_18:
	addi r7, r0, 79
	ble r5, r7, .LBB62_12
.LBB62_19:
	add r10, r5, r0
	bne r8, r0, .LBB62_13
.LBB62_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB62_14
.LBB62_21:
	bne r8, r0, .LBB62_27
.LBB62_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB62_15
	jal r0, .LBB62_27
.LBB62_23:
	bne r8, r0, .LBB62_12
.LBB62_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB62_12
.LBB62_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB62_15
.LBB62_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB62_28
	jal r0, .LBB62_2
.LBB62_27:
	add r8, r17, r0
	beq r7, r0, .LBB62_2
.LBB62_28:
	addi r6, r0, 1
	blt r5, r6, .LBB62_34
.LBB62_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB62_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB62_30
.LBB62_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB62_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB62_35
.LBB62_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB62_32
	jal r0, .LBB62_36
.LBB62_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB62_36
.LBB62_35:
	beq r8, r0, .LBB62_53
	jal r0, .LBB62_37
.LBB62_36:
	stw r14+0, r0
	beq r8, r0, .LBB62_53
.LBB62_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB62_53
.LBB62_38:
	addi r7, r21, 1
	bge r7, r4, .LBB62_42
.LBB62_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB62_41
.LBB62_40:
	addi r8, r0, 43
	bne r5, r8, .LBB62_42
.LBB62_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB62_42:
	bge r7, r4, .LBB62_2
.LBB62_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bgtu r5, r20, .LBB62_2
.LBB62_44:
	addi r21, r7, 1
	bne r21, r4, .LBB62_46
.LBB62_45:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB62_50
.LBB62_46:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB62_49
.LBB62_47:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB62_46
.LBB62_48:
	add r21, r4, r0
.LBB62_49:
	mul r5, r5, r6
.LBB62_50:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI62_0)
	addi r6, r6, %lo(.LCPI62_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI62_1)
	addi r6, r6, %lo(.LCPI62_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB62_52
.LBB62_51:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB62_51
.LBB62_52:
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
.LBB62_53:
	bge r21, r4, .LBB62_1
.LBB62_54:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB62_1
.LBB62_55:
	addi r21, r21, 1
	bne r4, r21, .LBB62_54
	jal r0, .LBB62_57
.LBB62_56:
	stw r11+4, r0
	stw r11+0, r0
.LBB62_57:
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
.Lfunc_end62:
	.size	char_num, .Lfunc_end62-char_num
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
	beq r1, r0, .LBB63_2
.LBB63_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB63_7
.LBB63_2:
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
	blt r3, r1, .LBB63_5
.LBB63_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB63_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB63_4
	jal r0, .LBB63_6
.LBB63_5:
	add r4, r0, r0
.LBB63_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB63_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end63:
	.size	pli_char2int, .Lfunc_end63-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI64_0,@object
.LCPI64_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI64_0, 8
	.type	.LCPI64_1,@object
.LCPI64_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI64_1, 8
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
	beq r1, r0, .LBB64_2
.LBB64_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB64_9
.LBB64_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI64_0)
	addi r1, r1, %lo(.LCPI64_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB64_5
.LBB64_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI64_1)
	addi r7, r7, %lo(.LCPI64_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB64_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB64_4
.LBB64_5:
	ldw r3, sp+40
	blt r3, r1, .LBB64_8
.LBB64_6:
	lui r1, %hi(.LCPI64_1)
	addi r1, r1, %lo(.LCPI64_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB64_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB64_7
.LBB64_8:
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
.LBB64_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_char2dbl, .Lfunc_end64-pli_char2dbl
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
	blt r1, r9, .LBB65_12
.LBB65_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB65_4
.LBB65_2:
	or  r15, r16, r15
.LBB65_3:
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
	beq r1, r13, .LBB65_12
.LBB65_4:
	srli r14, r13, 3
	bge r13, r6, .LBB65_7
.LBB65_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB65_8
.LBB65_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB65_9
	jal r0, .LBB65_2
.LBB65_7:
	add r15, r0, r0
	blt r13, r8, .LBB65_6
.LBB65_8:
	add r16, r0, r0
	beq r3, r9, .LBB65_2
.LBB65_9:
	bne r3, r0, .LBB65_11
.LBB65_10:
	and r15, r16, r15
	jal r0, .LBB65_3
.LBB65_11:
	xor r15, r16, r15
	jal r0, .LBB65_3
.LBB65_12:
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
.Lfunc_end65:
	.size	pli_bitop, .Lfunc_end65-pli_bitop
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
	blt r5, r1, .LBB66_3
.LBB66_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB66_2:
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
	bne r5, r8, .LBB66_2
.LBB66_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end66:
	.size	pli_bitnot, .Lfunc_end66-pli_bitnot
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
	blt r16, r4, .LBB67_3
.LBB67_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB67_2:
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
	bne r16, r6, .LBB67_2
.LBB67_3:
	blt r13, r4, .LBB67_6
.LBB67_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB67_5:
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
	bne r13, r5, .LBB67_5
.LBB67_6:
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
.Lfunc_end67:
	.size	pli_bitcat, .Lfunc_end67-pli_bitcat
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
	blt r1, r7, .LBB68_9
.LBB68_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB68_4
.LBB68_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB68_8
.LBB68_3:
	addi r8, r8, 1
	beq r1, r8, .LBB68_9
.LBB68_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB68_6
.LBB68_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB68_2
	jal r0, .LBB68_7
.LBB68_6:
	add r9, r0, r0
	blt r8, r6, .LBB68_2
.LBB68_7:
	add r10, r0, r0
	beq r9, r10, .LBB68_3
.LBB68_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB68_10
.LBB68_9:
	add r1, r0, r0
.LBB68_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end68:
	.size	pli_bitcmp, .Lfunc_end68-pli_bitcmp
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
	bge r6, r1, .LBB69_2
.LBB69_1:
	bge r11, r15, .LBB69_3
	jal r0, .LBB69_5
.LBB69_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB69_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB69_4:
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
	bne r11, r6, .LBB69_4
.LBB69_5:
	blt r12, r15, .LBB69_11
.LBB69_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB69_9
.LBB69_7:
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
.LBB69_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB69_11
.LBB69_9:
	srli r7, r6, 3
	blt r6, r11, .LBB69_7
.LBB69_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB69_8
.LBB69_11:
	addi r1, sp, 28
	beq r3, r1, .LBB69_13
.LBB69_12:
	jal r31, free
.LBB69_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_bitmove, .Lfunc_end69-pli_bitmove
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
	blt r6, r1, .LBB70_3
.LBB70_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB70_2:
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
	bne r6, r9, .LBB70_2
.LBB70_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_bitsub, .Lfunc_end70-pli_bitsub
                                        # -- End function
	.globl	pli_bitput                      # -- Begin function pli_bitput
	.p2align	2
	.type	pli_bitput,@function
pli_bitput:                             # @pli_bitput
# %bb.0:
	addi sp, sp, -560
	stw sp+0, lr
	stw sp+556, r11
	stw sp+552, r12
	stw sp+548, r13
	stw sp+544, r14
	stw sp+540, r15
	stw sp+536, r16
	add r11, r7, r0
	add r15, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	lui r1, 1
	addi r3, sp, 24
	addi r16, r0, 1
	bge r7, r1, .LBB71_2
.LBB71_1:
	addi r1, r0, 1
	bge r11, r1, .LBB71_3
	jal r0, .LBB71_5
.LBB71_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB71_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB71_4:
	srli r7, r6, 3
	add r8, r15, r7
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
	bne r11, r6, .LBB71_4
.LBB71_5:
	blt r12, r16, .LBB71_10
.LBB71_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB71_8
.LBB71_7:
	add r8, r13, r6
	srai r9, r8, 3
	add r9, r14, r9
	ldbu r10, r9+0
	andi r8, r8, 7
	sra lr, r5, r8
	and lr, r10, lr
	srl r8, r1, r8
	or  r8, r10, r8
	xor r10, lr, r8
	sub r7, r0, r7
	and r7, r10, r7
	xor r7, r8, r7
	stb r9+0, r7
	addi r6, r6, 1
	beq r12, r6, .LBB71_10
.LBB71_8:
	add r7, r16, r0
	bge r6, r11, .LBB71_7
.LBB71_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB71_7
.LBB71_10:
	addi r1, sp, 24
	beq r3, r1, .LBB71_12
.LBB71_11:
	jal r31, free
.LBB71_12:
	ldw r16, sp+536
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_bitput, .Lfunc_end71-pli_bitput
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB72_3
.LBB72_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB72_2:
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
	bne r4, r6, .LBB72_2
	jal r0, .LBB72_4
.LBB72_3:
	add r1, r0, r0
.LBB72_4:
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_bit2int, .Lfunc_end72-pli_bit2int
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
	blt r5, r1, .LBB73_3
.LBB73_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB73_2:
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
	bgtu r5, r1, .LBB73_2
.LBB73_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end73:
	.size	pli_int2bit, .Lfunc_end73-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB74_3
.LBB74_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB74_2:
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
	bne r5, r6, .LBB74_2
.LBB74_3:
	jalr r0, r31, 0
.Lfunc_end74:
	.size	pli_bit2char, .Lfunc_end74-pli_bit2char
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
	blt r1, r15, .LBB75_4
.LBB75_1:
	ldw r4, sp+20
	add r3, r0, r0
.LBB75_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB75_5
.LBB75_3:
	addi r3, r3, 1
	bne r1, r3, .LBB75_2
	jal r0, .LBB75_7
.LBB75_4:
	add r3, r0, r0
.LBB75_5:
	beq r3, r1, .LBB75_7
.LBB75_6:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+16
	bge r1, r15, .LBB75_1
	jal r0, .LBB75_4
.LBB75_7:
	blt r11, r15, .LBB75_12
.LBB75_8:
	ldw r3, sp+20
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB75_10
.LBB75_9:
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
	beq r11, r7, .LBB75_12
.LBB75_10:
	add r8, r15, r0
	bge r7, r1, .LBB75_9
.LBB75_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB75_9
.LBB75_12:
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
	.size	pli_char2bit, .Lfunc_end75-pli_char2bit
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
	add r15, r6, r0
	add r16, r4, r0
	add r13, r3, r0
	ldw r8, r3+0
	ldw r9, r4+0
	lui r7, %hi(.L.str.117)
	addi r7, r7, %lo(.L.str.117)
	addi r12, r0, 1
	add r3, r12, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r17, %hi(on_st)
	ldw r1, r17+%lo(on_st)
	addi r18, r0, 48
	mul r19, r11, r18
	add r1, r1, r19
	ldw r1, r1+32
	xori r3, r1, 1
	sgt r1, r1, r12
	sub r1, r0, r1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB76_13
.LBB76_1:
	add r14, r1, r0
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r4, r1+28
	ldw r5, r1+32
	add r3, r14, r0
	jal r31, memcpy
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
	ldw r1, r16+0
	bne r5, r1, .LBB76_4
.LBB76_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB76_8
.LBB76_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB76_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB76_6
.LBB76_5:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r11, .LBB76_5
.LBB76_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB76_7:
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
.LBB76_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.118)
	addi r7, r7, %lo(.L.str.118)
	lui r1, 1
	addi r4, r1, -297
	addi r3, r0, 8
	add r5, r15, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB76_10
.LBB76_9:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB76_9
.LBB76_10:
	ble r1, r11, .LBB76_12
.LBB76_11:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB76_11
.LBB76_12:
	add r12, r0, r0
	jal r0, .LBB76_7
.LBB76_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end76:
	.size	conv_retry, .Lfunc_end76-conv_retry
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
	blt r12, r3, .LBB77_3
.LBB77_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB77_2:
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
	bne r12, r7, .LBB77_2
.LBB77_3:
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
.Lfunc_end77:
	.size	pli_put_bits, .Lfunc_end77-pli_put_bits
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
	blt r6, r7, .LBB78_9
.LBB78_1:
	bgt r6, r4, .LBB78_9
.LBB78_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB78_3:
	add r1, r0, r0
.LBB78_4:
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
	bne r9, r0, .LBB78_6
.LBB78_5:
	addi r1, r1, 1
	bne r6, r1, .LBB78_4
	jal r0, .LBB78_8
.LBB78_6:
	beq r6, r1, .LBB78_8
.LBB78_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB78_3
	jal r0, .LBB78_9
.LBB78_8:
	addi r1, r7, 1
.LBB78_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end78:
	.size	pli_bitindex, .Lfunc_end78-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB79_4
.LBB79_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB79_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB79_5
.LBB79_3:
	addi r6, r6, 1
	bne r4, r6, .LBB79_2
.LBB79_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB79_5:
	jalr r0, r31, 0
.Lfunc_end79:
	.size	pli_every, .Lfunc_end79-pli_every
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
	blt r1, r9, .LBB80_8
.LBB80_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB80_4
.LBB80_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB80_3:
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
	beq r1, r12, .LBB80_8
.LBB80_4:
	srli r13, r12, 3
	bge r12, r5, .LBB80_6
.LBB80_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB80_2
	jal r0, .LBB80_7
.LBB80_6:
	add r14, r0, r0
	blt r12, r7, .LBB80_2
.LBB80_7:
	andi r15, r12, 7
	jal r0, .LBB80_3
.LBB80_8:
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
.Lfunc_end80:
	.size	pli_bool, .Lfunc_end80-pli_bool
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
	blt r14, r1, .LBB81_2
.LBB81_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB81_2:
	bge r13, r11, .LBB81_4
.LBB81_3:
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
.LBB81_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_cmove, .Lfunc_end81-pli_cmove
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
	blt r1, r4, .LBB82_2
.LBB82_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB82_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_vmove, .Lfunc_end82-pli_vmove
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
	blt r5, r15, .LBB83_2
.LBB83_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB83_2:
	blt r11, r15, .LBB83_4
.LBB83_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB83_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_cat, .Lfunc_end83-pli_cat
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
	blt r1, r7, .LBB84_8
.LBB84_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB84_2:
	add r9, r7, r0
	bge r8, r4, .LBB84_5
.LBB84_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB84_6
.LBB84_4:
	beq r9, r10, .LBB84_7
	jal r0, .LBB84_9
.LBB84_5:
	add r10, r7, r0
	bge r8, r6, .LBB84_4
.LBB84_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB84_9
.LBB84_7:
	addi r8, r8, 1
	bne r1, r8, .LBB84_2
.LBB84_8:
	add r1, r0, r0
	jal r0, .LBB84_10
.LBB84_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB84_10:
	jalr r0, r31, 0
.Lfunc_end84:
	.size	pli_ccmp, .Lfunc_end84-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB85_9
.LBB85_1:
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
	blt r4, r3, .LBB85_8
.LBB85_2:
	add r11, r6, r0
	blt r6, r3, .LBB85_8
.LBB85_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB85_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB85_7
.LBB85_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB85_4
.LBB85_6:
	add r1, r0, r0
	jal r0, .LBB85_8
.LBB85_7:
	addi r1, r15, 1
.LBB85_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB85_9:
	jalr r0, r31, 0
.Lfunc_end85:
	.size	pli_index, .Lfunc_end85-pli_index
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
	bge r4, r13, .LBB86_3
.LBB86_1:
	add r1, r0, r0
.LBB86_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB86_3:
	blt r11, r1, .LBB86_1
.LBB86_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB86_2
.LBB86_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB86_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB86_8
.LBB86_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB86_6
	jal r0, .LBB86_1
.LBB86_8:
	add r1, r13, r16
	jal r0, .LBB86_2
.Lfunc_end86:
	.size	pli_index_from, .Lfunc_end86-pli_index_from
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
	bgt r12, r4, .LBB87_4
.LBB87_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB87_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB87_5
.LBB87_3:
	addi r12, r12, 1
	bne r16, r12, .LBB87_2
.LBB87_4:
	add r12, r0, r0
.LBB87_5:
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
.Lfunc_end87:
	.size	pli_verify, .Lfunc_end87-pli_verify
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
	blt r4, r1, .LBB88_5
.LBB88_1:
	add r11, r6, r0
	blt r6, r1, .LBB88_5
.LBB88_2:
	add r14, r4, r0
	bgt r11, r4, .LBB88_5
.LBB88_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB88_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB88_4
.LBB88_5:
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
.Lfunc_end88:
	.size	pli_tally, .Lfunc_end88-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB89_10
.LBB89_1:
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
	jal r0, .LBB89_3
.LBB89_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB89_9
.LBB89_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB89_7
.LBB89_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB89_2
.LBB89_5:
	sub r1, r1, r12
	blt r1, r0, .LBB89_2
.LBB89_6:
	add r18, r19, r0
	bge r1, r13, .LBB89_2
	jal r0, .LBB89_8
.LBB89_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB89_2
.LBB89_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB89_2
.LBB89_9:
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
.LBB89_10:
	jalr r0, r31, 0
.Lfunc_end89:
	.size	pli_translate, .Lfunc_end89-pli_translate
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
	ble r6, r1, .LBB90_4
.LBB90_1:
	beq r11, r0, .LBB90_7
.LBB90_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB90_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB90_3
	jal r0, .LBB90_7
.LBB90_4:
	lui r1, %hi(.L.str.29)
	addi r1, r1, %lo(.L.str.29)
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
	ble r1, r13, .LBB90_7
.LBB90_5:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB90_6:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB90_6
.LBB90_7:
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
.Lfunc_end90:
	.size	pli_copy, .Lfunc_end90-pli_copy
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
	blt r5, r1, .LBB91_3
.LBB91_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB91_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB91_2
.LBB91_3:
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
.Lfunc_end91:
	.size	pli_reverse, .Lfunc_end91-pli_reverse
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
	blt r5, r1, .LBB92_6
.LBB92_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB92_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB92_5
.LBB92_3:
	addi r18, r18, 1
	bne r12, r18, .LBB92_2
.LBB92_4:
	add r18, r12, r0
.LBB92_5:
	bgt r12, r18, .LBB92_7
	jal r0, .LBB92_10
.LBB92_6:
	add r18, r0, r0
	ble r12, r18, .LBB92_10
.LBB92_7:
	addi r16, r13, -1
.LBB92_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB92_10
.LBB92_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB92_8
.LBB92_10:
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
.Lfunc_end92:
	.size	pli_trim, .Lfunc_end92-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB93_2
.LBB93_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB93_2:
	jalr r0, r31, 0
.Lfunc_end93:
	.size	pli_fill, .Lfunc_end93-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB94_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB94_1
.LBB94_2:
	jalr r0, r31, 0
.Lfunc_end94:
	.size	pli_collate, .Lfunc_end94-pli_collate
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
	lui r5, %hi(.L.str.30)
	addi r5, r5, %lo(.L.str.30)
	addi r3, sp, 36
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 16
	addi r1, r0, 1
	beq r12, r1, .LBB95_3
.LBB95_1:
	bne r12, r0, .LBB95_4
.LBB95_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB95_5
.LBB95_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB95_5
.LBB95_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB95_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end95:
	.size	pli_datetime, .Lfunc_end95-pli_datetime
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
.Lfunc_end96:
	.size	pli_blk_enter, .Lfunc_end96-pli_blk_enter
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
	blt r1, r3, .LBB97_4
.LBB97_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB97_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	blt r5, r11, .LBB97_4
.LBB97_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB97_2
.LBB97_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_blk_exit, .Lfunc_end97-pli_blk_exit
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
	blt r1, r3, .LBB98_4
.LBB98_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB98_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	ble r5, r11, .LBB98_4
.LBB98_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB98_2
.LBB98_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end98:
	.size	pli_blk_resume, .Lfunc_end98-pli_blk_resume
                                        # -- End function
	.globl	pli_on                          # -- Begin function pli_on
	.p2align	2
	.type	pli_on,@function
pli_on:                                 # @pli_on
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
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r16, r3, r0
	lui r17, %hi(on_n)
	ldw r1, r17+%lo(on_n)
	addi r19, r0, 1
	lui r18, %hi(on_st)
	blt r1, r19, .LBB99_7
.LBB99_1:
	addi r4, r0, 48
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -24
	jal r0, .LBB99_3
.LBB99_2:
	addi r3, r3, -1
	addi r1, r1, -48
	bleu r3, r19, .LBB99_7
.LBB99_3:
	ldw r4, r1+-24
	bne r4, r15, .LBB99_7
.LBB99_4:
	ldw r4, r1+-20
	bne r4, r19, .LBB99_2
.LBB99_5:
	ldw r4, r1+-16
	bne r4, r16, .LBB99_2
.LBB99_6:
	stw r1+-4, r14
	stw r1+0, r13
	stw r1+-12, r11
	jal r0, .LBB99_11
.LBB99_7:
	addi r3, sp, 28
	addi r12, r0, 48
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	stw sp+28, r15
	stw sp+32, r19
	stw sp+36, r16
	stw sp+48, r14
	stw sp+52, r13
	stw sp+40, r11
	ldw r11, r17+%lo(on_n)
	lui r3, %hi(on_cap)
	ldw r4, r3+%lo(on_cap)
	ldw r1, r18+%lo(on_st)
	bne r11, r4, .LBB99_10
.LBB99_8:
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
	beq r1, r0, .LBB99_12
.LBB99_9:
	ldw r11, r17+%lo(on_n)
.LBB99_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 28
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB99_11:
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
.LBB99_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.85)
	addi r4, r4, %lo(.L.str.85)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end99:
	.size	pli_on, .Lfunc_end99-pli_on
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
	blt r1, r5, .LBB100_7
.LBB100_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 48
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB100_3
.LBB100_2:
	addi r6, r6, -1
	addi r8, r8, -48
	bleu r6, r5, .LBB100_7
.LBB100_3:
	add r1, r7, r8
	ldw r9, r1+-48
	bne r9, r4, .LBB100_7
.LBB100_4:
	ldw r9, r1+-44
	bne r9, r5, .LBB100_2
.LBB100_5:
	ldw r9, r1+-40
	bne r9, r3, .LBB100_2
.LBB100_6:
	sub r5, r0, r8
	addi r3, r1, -48
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB100_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end100:
	.size	pli_revert, .Lfunc_end100-pli_revert
                                        # -- End function
	.p2align	2                               # -- Begin function interrupt
	.type	interrupt,@function
interrupt:                              # @interrupt
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	stw sp+120, r12
	stw sp+116, r13
	stw sp+112, r14
	stw sp+108, r15
	stw sp+104, r16
	stw sp+100, r17
	stw sp+96, r18
	stw sp+92, r19
	stw sp+88, r20
	stw sp+84, r21
	stw sp+80, r22
	stw sp+76, r23
	stw sp+72, r24
	add r14, r9, r0
	add r18, r8, r0
	add r15, r7, r0
	add r16, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	add r17, r3, r0
	addi r3, sp, 24
	addi r11, r0, 48
	add r4, r0, r0
	add r5, r11, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+24, r3
	addi r22, r0, 2
	stw sp+28, r22
	stw sp+32, r17
	stw sp+40, r13
	addi r23, r0, 15
	blt r17, r23, .LBB101_8
.LBB101_1:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB101_2:
	ldw r1, r3+0
	beq r1, r0, .LBB101_8
.LBB101_3:
	addi r4, r1, 204
	addi r3, r1, 212
	bgtu r4, r17, .LBB101_2
.LBB101_4:
	bleu r3, r17, .LBB101_2
.LBB101_5:
	addi r1, r1, 88
	stw sp+60, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB101_11
.LBB101_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+64, r1
	beq r1, r0, .LBB101_11
.LBB101_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+68, r1
	jal r0, .LBB101_11
.LBB101_8:
	addi r1, r0, 1
	bne r17, r1, .LBB101_11
.LBB101_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB101_11
.LBB101_10:
	addi r1, r1, 88
	stw sp+60, r1
.LBB101_11:
	beq r18, r0, .LBB101_14
.LBB101_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+52, r1
	beq r1, r0, .LBB101_60
.LBB101_13:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+56, r14
.LBB101_14:
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB101_17
.LBB101_15:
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
	beq r1, r0, .LBB101_61
.LBB101_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB101_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 24
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB101_19
	jal r0, .LBB101_28
.LBB101_18:
	addi r1, r1, -1
	addi r24, r24, -48
	bleu r1, r21, .LBB101_28
.LBB101_19:
	add r3, r18, r24
	ldw r4, r3+-44
	bne r4, r21, .LBB101_18
.LBB101_20:
	ldw r4, r3+-40
	bne r4, r17, .LBB101_18
.LBB101_21:
	ldw r1, r3+-36
	andi r3, r1, 1
	beq r3, r0, .LBB101_23
.LBB101_22:
	lui r8, %hi(.L.str.87)
	addi r8, r8, %lo(.L.str.87)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-36
.LBB101_23:
	andi r1, r1, 2
	bne r1, r0, .LBB101_28
.LBB101_24:
	addi r1, r0, 8
	beq r17, r1, .LBB101_67
.LBB101_25:
	lui r22, %hi(err_quiet)
	stb r22+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
	addi r1, r0, 12
	beq r17, r1, .LBB101_50
.LBB101_26:
	addi r1, r17, -2
	addi r3, r0, 3
	bltu r1, r3, .LBB101_68
.LBB101_27:
	addi r1, r0, 6
	bne r17, r1, .LBB101_59
	jal r0, .LBB101_68
.LBB101_28:
	blt r17, r23, .LBB101_39
.LBB101_29:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB101_30:
	ldw r18, r1+0
	beq r18, r0, .LBB101_39
.LBB101_31:
	addi r3, r18, 204
	addi r1, r18, 212
	bgtu r3, r17, .LBB101_30
.LBB101_32:
	bleu r1, r17, .LBB101_30
.LBB101_33:
	sub r1, r17, r3
	addi r3, r0, 7
	beq r1, r3, .LBB101_41
.LBB101_34:
	addi r3, r0, 6
	beq r1, r3, .LBB101_59
.LBB101_35:
	bne r1, r21, .LBB101_48
.LBB101_36:
	ldw r1, r18+164
	bne r1, r22, .LBB101_56
.LBB101_37:
	ldw r1, r18+172
	ldw r3, r18+176
	bge r1, r3, .LBB101_57
.LBB101_38:
	ldw r3, r18+168
	addi r4, r1, 1
	stw r18+172, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB101_58
.LBB101_39:
	addi r1, r0, 14
	bgtu r17, r1, .LBB101_44
.LBB101_40:
	sll r1, r21, r17
	lui r3, 6
	addi r3, r3, 32
	and r3, r1, r3
	beq r3, r0, .LBB101_42
.LBB101_41:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	jal r0, .LBB101_59
.LBB101_42:
	addi r3, r0, 9
	beq r17, r3, .LBB101_59
.LBB101_43:
	andi r1, r1, 1280
	bne r1, r0, .LBB101_63
.LBB101_44:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, 11
	beq r17, r1, .LBB101_59
.LBB101_45:
	addi r1, r17, -15
	addi r3, r0, -14
	bltu r1, r3, .LBB101_59
.LBB101_46:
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
	ble r1, r12, .LBB101_59
.LBB101_47:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB101_47
	jal r0, .LBB101_59
.LBB101_48:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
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
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB101_59
.LBB101_49:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB101_49
	jal r0, .LBB101_59
.LBB101_50:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB101_52
.LBB101_51:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB101_52:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	lui r5, %hi(.L.str.113)
	addi r5, r5, %lo(.L.str.113)
	lui r6, %hi(.L.str.89)
	addi r6, r6, %lo(.L.str.89)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB101_54
.LBB101_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	add r5, r15, r0
	jal r31, fprintf
.LBB101_54:
	ldw r4, r16+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	stb r22+%lo(err_quiet), r21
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
	ble r1, r12, .LBB101_59
.LBB101_55:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB101_55
	jal r0, .LBB101_59
.LBB101_56:
	ldw r4, r18+84
	addi r3, r0, 12
	jal r31, putc
	jal r0, .LBB101_58
.LBB101_57:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	jal r31, pli_raise
.LBB101_58:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+124, r0
.LBB101_59:
	add r1, r14, r0
	ldw r24, sp+72
	ldw r23, sp+76
	ldw r22, sp+80
	ldw r21, sp+84
	ldw r20, sp+88
	ldw r19, sp+92
	ldw r18, sp+96
	ldw r17, sp+100
	ldw r16, sp+104
	ldw r15, sp+108
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.LBB101_60:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r0, .LBB101_62
.LBB101_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.85)
	addi r4, r4, %lo(.L.str.85)
.LBB101_62:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB101_63:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB101_65
.LBB101_64:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB101_66
.LBB101_65:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB101_66:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB101_67:
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
.LBB101_68:
	lui r8, %hi(.L.str.88)
	addi r8, r8, %lo(.L.str.88)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB101_70
.LBB101_69:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB101_70:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end101:
	.size	interrupt, .Lfunc_end101-interrupt
                                        # -- End function
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 204
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_iocond, .Lfunc_end102-pli_iocond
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
	blt r4, r1, .LBB103_6
.LBB103_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 48
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB103_2:
	add r6, r1, r12
	ldw r7, r6+-32
	beq r7, r5, .LBB103_4
.LBB103_3:
	addi r12, r12, -48
	addi r4, r4, -1
	bge r4, r5, .LBB103_2
	jal r0, .LBB103_6
.LBB103_4:
	ldw r1, r6+0
	beq r1, r0, .LBB103_6
.LBB103_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB103_7
.LBB103_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
.LBB103_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end103:
	.size	pli_onfile, .Lfunc_end103-pli_onfile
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
	addi r1, r0, 15
	blt r3, r1, .LBB104_8
.LBB104_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB104_2:
	ldw r1, r1+0
	beq r1, r0, .LBB104_8
.LBB104_3:
	addi r4, r1, 204
	addi r1, r1, 212
	bgtu r4, r3, .LBB104_2
.LBB104_4:
	bleu r1, r3, .LBB104_2
.LBB104_5:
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
	ble r1, r11, .LBB104_18
.LBB104_6:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB104_7:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB104_7
	jal r0, .LBB104_18
.LBB104_8:
	addi r1, r0, 1
	bne r3, r1, .LBB104_12
.LBB104_9:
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
	ble r1, r11, .LBB104_18
.LBB104_10:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB104_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB104_11
	jal r0, .LBB104_18
.LBB104_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB104_15
.LBB104_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB104_15
.LBB104_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB104_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB104_18
.LBB104_16:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB104_17:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB104_17
.LBB104_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end104:
	.size	pli_signal, .Lfunc_end104-pli_signal
                                        # -- End function
	.globl	pli_strg                        # -- Begin function pli_strg
	.p2align	2
	.type	pli_strg,@function
pli_strg:                               # @pli_strg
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
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r12, r4, r0
	add r14, r3, r0
	addi r17, r0, 1
	blt r3, r17, .LBB105_3
.LBB105_1:
	blt r12, r0, .LBB105_3
.LBB105_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB105_10
.LBB105_3:
	lui r7, %hi(.L.str.31)
	addi r7, r7, %lo(.L.str.31)
	addi r3, r0, 13
	addi r4, r0, 350
	add r5, r8, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r16, r1, r0
	lui r18, %hi(on_n)
	ldw r1, r18+%lo(on_n)
	ble r1, r16, .LBB105_6
.LBB105_4:
	lui r19, %hi(on_st)
	addi r20, r0, 48
.LBB105_5:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r19+%lo(on_st)
	ldw r3, r18+%lo(on_n)
	mul r3, r3, r20
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r16, .LBB105_5
.LBB105_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB105_8
.LBB105_7:
	add r12, r0, r0
	jal r0, .LBB105_13
.LBB105_8:
	beq r15, r0, .LBB105_11
.LBB105_9:
	slt r4, r14, r17
	sub r4, r0, r4
	and r3, r3, r4
	xori r3, r3, 1
	add r3, r3, r12
	addi r3, r3, -1
	sub r4, r13, r1
	addi r4, r4, 1
	xor r5, r3, r4
	slt r3, r3, r4
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r4, r3
	jal r0, .LBB105_12
.LBB105_10:
	add r1, r14, r0
	jal r0, .LBB105_13
.LBB105_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB105_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB105_13:
	stw r11+0, r12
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
	.size	pli_strg, .Lfunc_end105-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI106_0,@object
.LCPI106_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI106_0, 16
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
	beq r4, r0, .LBB106_2
.LBB106_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB106_3
.LBB106_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB106_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB106_11
.LBB106_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI106_0)
	addi r3, r3, %lo(.LCPI106_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB106_11
.LBB106_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB106_11
.LBB106_6:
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
	ble r1, r13, .LBB106_9
.LBB106_7:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB106_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB106_8
.LBB106_9:
	beq r12, r0, .LBB106_14
.LBB106_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB106_15
.LBB106_11:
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
	ble r1, r11, .LBB106_16
.LBB106_12:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB106_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB106_13
	jal r0, .LBB106_16
.LBB106_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB106_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB106_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_fltchk, .Lfunc_end106-pli_fltchk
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
	beq r8, r0, .LBB107_4
.LBB107_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB107_2:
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
	bgtu lr, r10, .LBB107_2
.LBB107_3:
	addi r3, r9, 1
	jal r0, .LBB107_5
.LBB107_4:
	addi r3, r0, 1
.LBB107_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB107_12
.LBB107_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB107_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB107_7
.LBB107_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB107_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB107_11
.LBB107_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB107_9
	jal r0, .LBB107_12
.LBB107_11:
	add r3, r8, r0
.LBB107_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB107_16
.LBB107_13:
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
	ble r1, r11, .LBB107_16
.LBB107_14:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB107_15:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB107_15
.LBB107_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end107:
	.size	pli_size_dec, .Lfunc_end107-pli_size_dec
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
	beq r13, r0, .LBB108_3
.LBB108_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB108_2:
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
	bgtu r7, r6, .LBB108_2
.LBB108_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB108_7
.LBB108_4:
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
	ble r1, r11, .LBB108_7
.LBB108_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB108_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB108_6
.LBB108_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end108:
	.size	pli_size_int, .Lfunc_end108-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB109_4
.LBB109_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 48
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -44
	addi r3, r3, 1
	addi r4, r0, 2
.LBB109_2:
	ldw r5, r1+0
	beq r5, r4, .LBB109_5
.LBB109_3:
	addi r1, r1, -48
	addi r3, r3, -1
	bge r3, r4, .LBB109_2
.LBB109_4:
	add r1, r0, r0
	jal r0, .LBB109_6
.LBB109_5:
	ldw r1, r1+12
.LBB109_6:
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_oncode, .Lfunc_end109-pli_oncode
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
	blt r5, r4, .LBB110_6
.LBB110_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -20
	addi r5, r5, 1
	addi r6, r0, 2
.LBB110_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB110_4
.LBB110_3:
	addi r4, r4, -48
	addi r5, r5, -1
	bge r5, r6, .LBB110_2
	jal r0, .LBB110_6
.LBB110_4:
	ldw r5, r4+0
	beq r5, r0, .LBB110_6
.LBB110_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB110_7
.LBB110_6:
	add r4, r0, r0
.LBB110_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_onsource, .Lfunc_end110-pli_onsource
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
	addi r14, r0, 48
	blt r7, r6, .LBB111_10
.LBB111_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -20
	addi r7, r7, 1
	addi r8, r0, 2
.LBB111_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB111_4
.LBB111_3:
	addi r1, r1, -48
	addi r7, r7, -1
	bge r7, r8, .LBB111_2
	jal r0, .LBB111_10
.LBB111_4:
	ldw r7, r1+0
	beq r7, r0, .LBB111_10
.LBB111_5:
	ldw r5, r1+4
	blt r5, r6, .LBB111_12
.LBB111_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB111_8
.LBB111_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB111_12
.LBB111_8:
	add r7, r5, r0
	bge r6, r4, .LBB111_7
.LBB111_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB111_7
.LBB111_10:
	lui r7, %hi(.L.str.32)
	addi r7, r7, %lo(.L.str.32)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB111_12
.LBB111_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB111_11
.LBB111_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end111:
	.size	pli_onsource_set, .Lfunc_end111-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	lui r4, %hi(.L.str.33)
	addi r4, r4, %lo(.L.str.33)
	lui r3, %hi(pli_sysprint+88)
	addi r3, r3, %lo(pli_sysprint+88)
	jal r31, strcpy
	lui r4, %hi(.L.str.34)
	addi r4, r4, %lo(.L.str.34)
	lui r3, %hi(pli_sysin+88)
	addi r3, r3, %lo(pli_sysin+88)
	jal r31, strcpy
	lui r1, %hi(pli_files)
	ldw r3, r1+%lo(pli_files)
	beq r3, r0, .LBB112_4
.LBB112_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB112_5
.LBB112_2:
	ldw r5, r5+212
	beq r5, r0, .LBB112_4
.LBB112_3:
	bne r5, r4, .LBB112_2
	jal r0, .LBB112_5
.LBB112_4:
	lui r4, %hi(pli_sysin+212)
	stw r4+%lo(pli_sysin+212), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB112_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB112_9
.LBB112_6:
	ldw r5, r5+212
	beq r5, r0, .LBB112_8
.LBB112_7:
	bne r5, r4, .LBB112_6
	jal r0, .LBB112_9
.LBB112_8:
	lui r5, %hi(pli_sysprint+212)
	stw r5+%lo(pli_sysprint+212), r3
	stw r1+%lo(pli_files), r4
.LBB112_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end112:
	.size	pli_start, .Lfunc_end112-pli_start
                                        # -- End function
	.globl	pli_finish                      # -- Begin function pli_finish
	.p2align	2
	.type	pli_finish,@function
pli_finish:                             # @pli_finish
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	lui r1, %hi(pli_files)
	ldw r11, r1+%lo(pli_files)
	beq r11, r0, .LBB113_2
.LBB113_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+212
	bne r11, r0, .LBB113_1
.LBB113_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end113:
	.size	pli_finish, .Lfunc_end113-pli_finish
                                        # -- End function
	.p2align	2                               # -- Begin function end_line
	.type	end_line,@function
end_line:                               # @end_line
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	lui r1, %hi(pli_files)
	ldw r11, r1+%lo(pli_files)
	beq r11, r0, .LBB114_2
.LBB114_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+212
	bne r11, r0, .LBB114_1
.LBB114_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end114:
	.size	end_line, .Lfunc_end114-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB115_5
.LBB115_1:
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
	ble r1, r11, .LBB115_4
.LBB115_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB115_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB115_3
.LBB115_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB115_5:
	jalr r0, r31, 0
.Lfunc_end115:
	.size	pli_end_main, .Lfunc_end115-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end116:
	.size	pli_retc, .Lfunc_end116-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end117:
	.size	pli_retv, .Lfunc_end117-pli_retv
                                        # -- End function
	.globl	pli_stop                        # -- Begin function pli_stop
	.p2align	2
	.type	pli_stop,@function
pli_stop:                               # @pli_stop
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	add r4, r3, r0
	lui r1, %hi(pli_rc)
	ldw r3, r1+%lo(pli_rc)
	addi r5, r0, 4
	jal r31, terminate
.Lfunc_end118:
	.size	pli_stop, .Lfunc_end118-pli_stop
                                        # -- End function
	.p2align	2                               # -- Begin function terminate
	.type	terminate,@function
terminate:                              # @terminate
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r1, r4, r0
	add r11, r3, r0
	lui r3, %hi(finishing)
	ldbu r4, r3+%lo(finishing)
	bne r4, r0, .LBB119_4
.LBB119_1:
	addi r4, r0, 1
	stb r3+%lo(finishing), r4
	addi r3, r0, 9
	add r4, r5, r0
	add r5, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB119_4
.LBB119_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB119_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB119_3
.LBB119_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end119:
	.size	terminate, .Lfunc_end119-terminate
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
	sgt r4, r3, r1
	sub r4, r0, r4
	xori r3, r3, 1
	and r3, r3, r4
	xori r4, r3, 1
	add r3, r1, r0
	jal r31, calloc
	add r11, r1, r0
	bne r1, r0, .LBB120_4
.LBB120_1:
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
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
	ble r1, r12, .LBB120_4
.LBB120_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB120_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB120_3
.LBB120_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end120:
	.size	pli_alloc, .Lfunc_end120-pli_alloc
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
	bne r3, r0, .LBB121_4
.LBB121_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.36)
	addi r7, r7, %lo(.L.str.36)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB121_4
.LBB121_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB121_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB121_3
.LBB121_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end121:
	.size	pli_free, .Lfunc_end121-pli_free
                                        # -- End function
	.globl	pli_ctl_alloc                   # -- Begin function pli_ctl_alloc
	.p2align	2
	.type	pli_ctl_alloc,@function
pli_ctl_alloc:                          # @pli_ctl_alloc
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
	add r12, r6, r0
	add r11, r3, r0
	add r13, r5, r4
	blt r5, r0, .LBB122_2
.LBB122_1:
	addi r1, r0, -1
	bgt r13, r1, .LBB122_5
.LBB122_2:
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB122_5
.LBB122_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB122_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB122_4
.LBB122_5:
	add r3, r13, r0
	add r4, r12, r0
	jal r31, pli_alloc
	ldw r3, r11+0
	stw r1+0, r3
	stw r11+0, r1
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
.Lfunc_end122:
	.size	pli_ctl_alloc, .Lfunc_end122-pli_ctl_alloc
                                        # -- End function
	.globl	pli_ctl_cur                     # -- Begin function pli_ctl_cur
	.p2align	2
	.type	pli_ctl_cur,@function
pli_ctl_cur:                            # @pli_ctl_cur
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r3, r0
	ldw r1, r3+0
	bne r1, r0, .LBB123_4
.LBB123_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB123_4
.LBB123_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB123_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB123_3
.LBB123_4:
	ldw r1, r11+0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_ctl_cur, .Lfunc_end123-pli_ctl_cur
                                        # -- End function
	.globl	pli_ctl_free                    # -- Begin function pli_ctl_free
	.p2align	2
	.type	pli_ctl_free,@function
pli_ctl_free:                           # @pli_ctl_free
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+0
	beq r3, r0, .LBB124_2
.LBB124_1:
	ldw r4, r3+0
	stw r1+0, r4
	jal r0, free
.LBB124_2:
	jalr r0, r31, 0
.Lfunc_end124:
	.size	pli_ctl_free, .Lfunc_end124-pli_ctl_free
                                        # -- End function
	.globl	pli_ctl_count                   # -- Begin function pli_ctl_count
	.p2align	2
	.type	pli_ctl_count,@function
pli_ctl_count:                          # @pli_ctl_count
# %bb.0:
	addi r1, r0, -1
.LBB125_1:
	ldw r3, r3+0
	addi r1, r1, 1
	bne r3, r0, .LBB125_1
.LBB125_2:
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_ctl_count, .Lfunc_end125-pli_ctl_count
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
	ble r3, r4, .LBB126_5
.LBB126_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.39)
	addi r13, r13, %lo(.L.str.39)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 48
	jal r0, .LBB126_3
.LBB126_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB126_5
.LBB126_3:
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
	ble r1, r16, .LBB126_2
.LBB126_4:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r21
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r16, .LBB126_4
	jal r0, .LBB126_2
.LBB126_5:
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
.Lfunc_end126:
	.size	pli_area_alloc, .Lfunc_end126-pli_area_alloc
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
	blt r14, r0, .LBB127_2
.LBB127_1:
	ldw r1, r11+0
	blt r14, r1, .LBB127_5
.LBB127_2:
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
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
	ble r1, r13, .LBB127_5
.LBB127_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB127_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r13, .LBB127_4
.LBB127_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB127_7
.LBB127_6:
	stw r11+4, r14
.LBB127_7:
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
.Lfunc_end127:
	.size	pli_area_free, .Lfunc_end127-pli_area_free
                                        # -- End function
	.globl	pli_replicate                   # -- Begin function pli_replicate
	.p2align	2
	.type	pli_replicate,@function
pli_replicate:                          # @pli_replicate
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	mul r14, r5, r4
	bge r4, r14, .LBB128_3
.LBB128_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB128_2:
	sub r1, r14, r11
	xor r3, r11, r1
	slt r4, r11, r1
	sub r4, r0, r4
	and r3, r3, r4
	xor r13, r1, r3
	add r3, r12, r11
	add r4, r12, r0
	add r5, r13, r0
	jal r31, memcpy
	add r11, r13, r11
	blt r11, r14, .LBB128_2
.LBB128_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end128:
	.size	pli_replicate, .Lfunc_end128-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_area_init, .Lfunc_end129-pli_area_init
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
	ble r5, r1, .LBB130_5
.LBB130_1:
	lui r14, %hi(.L.str.41)
	addi r14, r14, %lo(.L.str.41)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 48
	jal r0, .LBB130_3
.LBB130_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB130_5
.LBB130_3:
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
	ble r1, r17, .LBB130_2
.LBB130_4:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r19+%lo(on_st)
	ldw r3, r18+%lo(on_n)
	mul r3, r3, r20
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r17, .LBB130_4
	jal r0, .LBB130_2
.LBB130_5:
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
.Lfunc_end130:
	.size	pli_area_copy, .Lfunc_end130-pli_area_copy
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
	lui r7, %hi(.L.str.42)
	addi r7, r7, %lo(.L.str.42)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB131_3
.LBB131_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB131_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB131_2
.LBB131_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end131:
	.size	pli_select_error, .Lfunc_end131-pli_select_error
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
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB132_3
.LBB132_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB132_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB132_2
.LBB132_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end132:
	.size	pli_no_return, .Lfunc_end132-pli_no_return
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
	beq r5, r0, .LBB133_3
.LBB133_1:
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
.LBB133_2:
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
	bne r18, r0, .LBB133_2
	jal r0, .LBB133_4
.LBB133_3:
	add r1, r0, r0
.LBB133_4:
	add r4, r0, r0
	stw sp+148, r0
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r17, r0, 0
	add r10, r0, r0
.LBB133_5:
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
	bne r16, r0, .LBB133_5
.LBB133_6:
	addi r15, r13, 3
	addi r18, r0, 1
	addi r1, sp, 92
	blt r15, r18, .LBB133_9
.LBB133_7:
	addi r4, r0, 32
	add r6, r15, r0
.LBB133_8:
	stb r1+0, r4
	addi r6, r6, -1
	addi r1, r1, 1
	bne r6, r0, .LBB133_8
.LBB133_9:
	addi r1, sp, 92
	add r1, r1, r13
	addi r6, sp, 232
	add r7, r0, r0
.LBB133_10:
	ldbu r4, r6+0
	add r8, r1, r7
	stb r8+2, r4
	addi r4, r7, -1
	add r8, r3, r7
	addi r6, r6, 1
	add r7, r4, r0
	bne r8, r18, .LBB133_10
.LBB133_11:
	addi r19, r0, -1
	bgt r5, r19, .LBB133_14
.LBB133_12:
	add r1, r13, r4
	addi r1, r1, 3
	blt r1, r18, .LBB133_14
.LBB133_13:
	addi r1, sp, 92
	add r1, r1, r13
	add r1, r1, r4
	addi r3, r0, 45
	stb r1+2, r3
.LBB133_14:
	addi r16, sp, 232
	addi r4, sp, 140
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r4, sp+236
	blt r4, r18, .LBB133_17
.LBB133_15:
	addi r1, sp, 232
	addi r5, r1, 11
	addi r6, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB133_16:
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
	bgtu r7, r18, .LBB133_16
	jal r0, .LBB133_18
.LBB133_17:
	add r1, r0, r0
	add r3, r0, r0
.LBB133_18:
	addi r4, r0, 64
	slt r4, r14, r4
	sub r4, r0, r4
	xori r5, r14, 64
	and r4, r5, r4
	xori r9, r4, 64
	addi r4, sp, 28
	blt r14, r18, .LBB133_21
.LBB133_19:
	addi r5, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
.LBB133_20:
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
	bne r5, r19, .LBB133_20
.LBB133_21:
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
.Lfunc_end133:
	.size	pli_eout_int, .Lfunc_end133-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI134_0,@object
.LCPI134_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI134_0, 8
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
	bleu r3, r19, .LBB134_1
	jal r0, .LBB134_188
.LBB134_1:
	add r15, r7, r0
	add r16, r6, r0
	ldw r17, r4+4
	ldw r18, r4+8
	ldw r12, r4+20
	slli r3, r3, 2
	lui r6, %hi(.LJTI134_0)
	addi r6, r6, %lo(.LJTI134_0)
	add r3, r6, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB134_2:
	addi r14, r0, 0
	sgt r15, r18, r14
	sub r1, r0, r15
	and r13, r18, r1
	ldw r1, r5+0
	beq r1, r0, .LBB134_43
.LBB134_3:
	ldw r3, r5+4
	addi r1, r0, 1
	blt r3, r1, .LBB134_51
.LBB134_4:
	addi r1, r5, 12
	addi r4, r3, -1
.LBB134_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r16, r4, r14
	bne r4, r0, .LBB134_7
.LBB134_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB134_5
.LBB134_7:
	ldw r1, r5+8
	ble r1, r13, .LBB134_58
	jal r0, .LBB134_52
.LBB134_8:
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
	blt r16, r3, .LBB134_37
.LBB134_9:
	add r14, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.82)
	addi r18, r18, %lo(.L.str.82)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB134_11
.LBB134_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB134_38
.LBB134_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB134_13
.LBB134_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB134_10
.LBB134_13:
	slli r3, r3, 1
	bge r1, r13, .LBB134_12
.LBB134_14:
	add r5, r14, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB134_12
.LBB134_15:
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
	beq r1, r0, .LBB134_41
.LBB134_16:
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
	bge r12, r1, .LBB134_17
	jal r0, .LBB134_188
.LBB134_17:
	addi r13, sp, 64
.LBB134_18:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB134_18
	jal r0, .LBB134_188
.LBB134_19:
	addi r1, r0, 0
	slt r1, r17, r1
	xor r3, r15, r17
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r17, r1
	addi r1, r0, 1
	bge r12, r1, .LBB134_20
	jal r0, .LBB134_188
.LBB134_20:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB134_22
.LBB134_21:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB134_22
	jal r0, .LBB134_188
.LBB134_22:
	add r4, r13, r0
	bge r14, r15, .LBB134_21
.LBB134_23:
	add r1, r16, r14
	ldbu r4, r1+0
	jal r0, .LBB134_21
.LBB134_24:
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
	lui r14, %hi(.LCPI134_0)
	addi r14, r14, %lo(.LCPI134_0)
	add r16, r10, r0
	beq r10, r0, .LBB134_44
.LBB134_25:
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
	lui r5, %hi(.L.str.119)
	addi r5, r5, %lo(.L.str.119)
	addi r13, sp, 64
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r3, r13, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB134_27
.LBB134_26:
	addi r3, r3, 1
.LBB134_27:
	ldbu r6, r3+-1
	beq r6, r1, .LBB134_26
.LBB134_28:
	beq r6, r0, .LBB134_35
.LBB134_29:
	beq r6, r4, .LBB134_35
.LBB134_30:
	addi r7, r5, 1
	addi r8, sp, 24
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB134_26
.LBB134_31:
	ldw r1, r11+164
	beq r1, r0, .LBB134_48
.LBB134_32:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB134_188
.LBB134_33:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB134_34:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB134_34
	jal r0, .LBB134_188
.LBB134_35:
	addi r1, sp, 24
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB134_83
.LBB134_36:
	jal r31, atoi
	add r13, r1, r0
	jal r0, .LBB134_84
.LBB134_37:
	add r16, r0, r0
.LBB134_38:
	ble r15, r16, .LBB134_188
.LBB134_39:
	sub r13, r15, r16
	addi r12, r0, 32
.LBB134_40:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB134_40
	jal r0, .LBB134_188
.LBB134_41:
	addi r4, r0, 63
.LBB134_42:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB134_188
.LBB134_43:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB134_58
	jal r0, .LBB134_52
.LBB134_44:
	addi r3, sp, 64
	addi r1, r0, 92
	add r13, r5, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, memcpy
	ldw r5, sp+68
	addi r6, r0, 1
	blt r5, r6, .LBB134_85
.LBB134_45:
	addi r1, sp, 64
	addi r7, r1, 11
	add r1, r13, r0
	add r3, r16, r0
.LBB134_46:
	add r4, r5, r0
	addi r5, r5, -1
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r0, .LBB134_87
.LBB134_47:
	stw sp+68, r5
	bgtu r4, r6, .LBB134_46
	jal r0, .LBB134_86
.LBB134_48:
	addi r1, r0, 1
	blt r15, r1, .LBB134_50
.LBB134_49:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r15, r15, -1
	addi r16, r16, 1
	bne r15, r0, .LBB134_49
.LBB134_50:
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
.LBB134_51:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB134_58
.LBB134_52:
	addi r3, r0, -1
	xor r3, r13, r3
	add r1, r1, r3
	ldw r3, r5+4
	bge r1, r3, .LBB134_58
.LBB134_53:
	addi r20, r5, 12
	add r1, r20, r1
	ldbu r22, r1+0
	add r3, r5, r0
	add r4, r13, r0
	add r21, r5, r0
	jal r31, dec_rescale
	add r4, r21, r0
	bltu r22, r19, .LBB134_59
.LBB134_54:
	ldw r1, r4+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r5, r0, 80
	add r6, r0, r0
.LBB134_55:
	beq r1, r6, .LBB134_140
.LBB134_56:
	add r7, r20, r6
	ldbu r8, r7+0
	bleu r8, r3, .LBB134_141
.LBB134_57:
	stb r7+0, r0
	addi r6, r6, 1
	bne r6, r5, .LBB134_55
	jal r0, .LBB134_59
.LBB134_58:
	add r3, r5, r0
	add r4, r13, r0
	add r14, r5, r0
	jal r31, dec_rescale
	add r4, r14, r0
.LBB134_59:
	ldw r1, r4+4
	addi r14, r0, 1
	blt r1, r14, .LBB134_63
.LBB134_60:
	addi r3, r4, 11
.LBB134_61:
	add r5, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB134_65
.LBB134_62:
	addi r1, r5, -1
	stw r4+4, r1
	bgtu r5, r14, .LBB134_61
	jal r0, .LBB134_64
.LBB134_63:
	bne r1, r0, .LBB134_65
.LBB134_64:
	stw r4+0, r0
.LBB134_65:
	addi r1, r17, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB134_69
.LBB134_66:
	blt r17, r14, .LBB134_188
.LBB134_67:
	addi r12, r0, 42
.LBB134_68:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_68
	jal r0, .LBB134_188
.LBB134_69:
	or  r1, r15, r16
	beq r1, r0, .LBB134_77
.LBB134_70:
	ble r18, r0, .LBB134_120
.LBB134_71:
	beq r16, r0, .LBB134_122
.LBB134_72:
	addi r1, r13, 2
	ble r17, r1, .LBB134_142
.LBB134_73:
	addi r1, r0, 17
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r5, r3, -2
	sub r1, r5, r13
	ble r1, r0, .LBB134_142
.LBB134_74:
	sub r5, r17, r5
	addi r6, r0, 3
	blt r5, r6, .LBB134_189
.LBB134_75:
	sub r3, r17, r3
	addi r6, r0, 66
	add r5, r0, r0
.LBB134_76:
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
	bne r3, r5, .LBB134_76
	jal r0, .LBB134_190
.LBB134_77:
	addi r1, r0, 15
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r17, r3
	addi r5, r3, -1
	beq r1, r0, .LBB134_80
.LBB134_78:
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
.LBB134_79:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r8, r0, .LBB134_79
.LBB134_80:
	beq r5, r0, .LBB134_133
.LBB134_81:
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
.LBB134_82:
	add r7, r5, r1
	stb r7+0, r3
	addi r1, r1, 1
	bne r1, r6, .LBB134_82
	jal r0, .LBB134_132
.LBB134_83:
	add r13, r0, r0
.LBB134_84:
	add r1, r19, r0
	add r3, r16, r0
	jal r0, .LBB134_91
.LBB134_85:
	add r6, r0, r0
	add r1, r13, r0
	add r3, r16, r0
	bne r5, r0, .LBB134_90
.LBB134_86:
	lui r4, %hi(.L.str.120)
	addi r4, r4, %lo(.L.str.120)
	addi r3, sp, 24
	jal r31, strcpy
	add r3, r16, r0
	add r1, r13, r0
	add r13, r0, r0
	jal r0, .LBB134_91
.LBB134_87:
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
.LBB134_88:
	ldbu r9, r7+0
	addi r9, r9, 48
	stb r8+0, r9
	addi r6, r6, -1
	addi r8, r8, 1
	addi r7, r7, -1
	bne r6, r0, .LBB134_88
.LBB134_89:
	addi r6, r5, 1
	add r5, r4, r0
.LBB134_90:
	addi r4, sp, 24
	add r4, r4, r6
	stb r4+0, r0
	ldw r4, sp+72
	addi r6, r0, -1
	xor r4, r4, r6
	add r13, r5, r4
.LBB134_91:
	beq r3, r0, .LBB134_93
.LBB134_92:
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r19, r20, r4
	jal r0, .LBB134_99
.LBB134_93:
	ldw r3, r1+0
	beq r3, r0, .LBB134_98
.LBB134_94:
	ldw r3, r1+4
	addi r19, r0, 1
	blt r3, r19, .LBB134_98
.LBB134_95:
	addi r1, r1, 12
.LBB134_96:
	ldbu r4, r1+0
	bne r4, r0, .LBB134_99
.LBB134_97:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB134_96
.LBB134_98:
	add r19, r0, r0
.LBB134_99:
	addi r23, r0, 1
	addi r1, sp, 24
	addi r16, r0, 48
	jal r0, .LBB134_101
.LBB134_100:
	addi r1, r1, 1
.LBB134_101:
	ldbu r3, r1+0
	beq r3, r16, .LBB134_100
.LBB134_102:
	beq r3, r0, .LBB134_104
.LBB134_103:
	add r23, r0, r0
	jal r0, .LBB134_100
.LBB134_104:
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
	and r18, r3, r1
	xori r1, r22, 33
	addi r3, r0, 33
	slt r3, r22, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r21, r1, 33
	addi r3, sp, 24
	jal r31, strlen
	blt r22, r14, .LBB134_109
.LBB134_105:
	add r3, r0, r0
	jal r0, .LBB134_107
.LBB134_106:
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
	beq r21, r3, .LBB134_109
.LBB134_107:
	add r4, r16, r0
	bge r3, r1, .LBB134_106
.LBB134_108:
	addi r4, sp, 24
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB134_106
.LBB134_109:
	xor r18, r15, r18
	add r15, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB134_149
.LBB134_110:
	addi r3, sp, 24
	jal r31, strlen
	ble r1, r21, .LBB134_147
.LBB134_111:
	addi r1, sp, 24
	add r1, r1, r21
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB134_147
.LBB134_112:
	blt r22, r14, .LBB134_119
.LBB134_113:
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
	add r1, r21, r0
.LBB134_114:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB134_146
.LBB134_115:
	stb r5+0, r16
	addi r1, r1, -1
	bgt r1, r0, .LBB134_114
.LBB134_116:
	beq r22, r14, .LBB134_119
.LBB134_117:
	add r1, r21, r0
.LBB134_118:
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
	bgt r1, r14, .LBB134_118
.LBB134_119:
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
	jal r0, .LBB134_148
.LBB134_120:
	bne r17, r14, .LBB134_127
.LBB134_121:
	addi r4, r0, 42
	jal r0, .LBB134_42
.LBB134_122:
	addi r1, r13, 1
	ble r17, r1, .LBB134_144
.LBB134_123:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r13
	ble r3, r14, .LBB134_144
.LBB134_124:
	addi r3, r3, -2
	sub r1, r17, r1
	blt r1, r14, .LBB134_195
.LBB134_125:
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
.LBB134_126:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB134_126
	jal r0, .LBB134_196
.LBB134_127:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r17, r1
	beq r3, r0, .LBB134_130
.LBB134_128:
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
.LBB134_129:
	stb r5+0, r6
	addi r5, r5, 1
	addi r3, r3, -1
	bne r3, r0, .LBB134_129
.LBB134_130:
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
.LBB134_131:
	add r7, r3, r1
	stb r7+0, r5
	addi r1, r1, 1
	bne r1, r6, .LBB134_131
.LBB134_132:
	add r1, r17, r1
.LBB134_133:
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
.LBB134_134:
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
	beq r1, r0, .LBB134_138
.LBB134_135:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1388
	blt r12, r14, .LBB134_188
.LBB134_136:
	addi r13, sp, 64
.LBB134_137:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB134_137
	jal r0, .LBB134_188
.LBB134_138:
	addi r12, r0, 42
.LBB134_139:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_139
	jal r0, .LBB134_188
.LBB134_140:
	add r3, r20, r1
	addi r5, r0, 1
	stb r3+0, r5
	addi r1, r1, 1
	stw r4+4, r1
	jal r0, .LBB134_59
.LBB134_141:
	addi r1, r8, 1
	stb r7+0, r1
	jal r0, .LBB134_59
.LBB134_142:
	addi r12, r0, 42
.LBB134_143:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_143
	jal r0, .LBB134_188
.LBB134_144:
	addi r12, r0, 42
.LBB134_145:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_145
	jal r0, .LBB134_188
.LBB134_146:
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
.LBB134_147:
	add r15, r13, r0
.LBB134_148:
	add r20, r19, r0
.LBB134_149:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1516
	add r1, r1, r21
	stb r1+0, r0
	sub r1, r21, r18
	xori r3, r1, 1
	sgt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r1, r1, 1
	addi r19, r0, 0
	sne r3, r18, r19
	sub r3, r17, r3
	add r4, r18, r1
	add r4, r4, r20
	sub r3, r3, r4
	addi r4, r15, -100
	addi r5, r0, -200
	bgtu r4, r5, .LBB134_153
.LBB134_150:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB134_154
.LBB134_151:
	addi r4, r0, 4
	ble r3, r4, .LBB134_154
.LBB134_152:
	addi r3, r3, -5
	addi r13, r0, 3
	jal r0, .LBB134_162
.LBB134_153:
	addi r4, r0, 3
	bgt r3, r4, .LBB134_161
.LBB134_154:
	beq r12, r0, .LBB134_158
.LBB134_155:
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
	ble r1, r12, .LBB134_158
.LBB134_156:
	lui r15, %hi(on_st)
.LBB134_157:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB134_157
.LBB134_158:
	blt r17, r14, .LBB134_188
.LBB134_159:
	addi r12, r0, 42
.LBB134_160:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_160
	jal r0, .LBB134_188
.LBB134_161:
	addi r3, r3, -4
	addi r13, r0, 2
.LBB134_162:
	beq r3, r0, .LBB134_165
.LBB134_163:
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
.LBB134_164:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB134_164
.LBB134_165:
	beq r20, r0, .LBB134_167
.LBB134_166:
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
	jal r0, .LBB134_168
.LBB134_167:
	add r4, r3, r0
.LBB134_168:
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
.LBB134_169:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB134_169
.LBB134_170:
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
	beq r18, r0, .LBB134_176
.LBB134_171:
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
	blt r18, r14, .LBB134_175
.LBB134_172:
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
.LBB134_173:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r18, r5, .LBB134_173
.LBB134_174:
	add r1, r1, r5
.LBB134_175:
	addi r1, r1, 2
	jal r0, .LBB134_177
.LBB134_176:
	addi r1, r1, 1
.LBB134_177:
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
	beq r1, r0, .LBB134_185
.LBB134_178:
	seq r1, r20, r19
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
	blt r12, r14, .LBB134_181
.LBB134_179:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1132
.LBB134_180:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB134_180
.LBB134_181:
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, out_symbol
	slt r1, r15, r19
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
.LBB134_182:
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
	bgtu r7, r14, .LBB134_182
.LBB134_183:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
.LBB134_184:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r12, r12, 1
	bne r13, r0, .LBB134_184
	jal r0, .LBB134_188
.LBB134_185:
	blt r17, r14, .LBB134_188
.LBB134_186:
	addi r12, r0, 42
.LBB134_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB134_187
.LBB134_188:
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
.LBB134_189:
	add r5, r0, r0
.LBB134_190:
	addi r6, r0, 45
.LBB134_191:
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
	bne r1, r0, .LBB134_191
.LBB134_192:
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
.LBB134_193:
	add r7, r1, r6
	stb r7+3, r5
	addi r6, r6, 1
	bne r18, r6, .LBB134_193
.LBB134_194:
	add r1, r3, r6
	addi r5, r1, 3
	jal r0, .LBB134_134
.LBB134_195:
	add r1, r0, r0
.LBB134_196:
	beq r3, r0, .LBB134_199
.LBB134_197:
	addi r5, r0, 90
.LBB134_198:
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
	bne r3, r0, .LBB134_198
.LBB134_199:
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
.LBB134_200:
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
	bne r18, r0, .LBB134_200
	jal r0, .LBB134_134
.Lfunc_end134:
	.size	eout, .Lfunc_end134-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI134_0,@object
.LJTI134_0:
	.word	.LBB134_2
	.word	.LBB134_24
	.word	.LBB134_15
	.word	.LBB134_19
	.word	.LBB134_8
	.word	.LBB134_31
	.size	.LJTI134_0, 24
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
	beq r3, r0, .LBB135_4
.LBB135_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB135_2:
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
	bgtu r9, r8, .LBB135_2
.LBB135_3:
	addi r3, r7, 1
	jal r0, .LBB135_5
.LBB135_4:
	addi r3, r0, 1
.LBB135_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB135_11
.LBB135_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB135_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB135_7
.LBB135_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB135_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB135_12
.LBB135_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB135_9
.LBB135_11:
	stw sp+128, r0
.LBB135_12:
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
	blt r5, r4, .LBB135_15
.LBB135_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB135_14:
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
	bgtu r8, r4, .LBB135_14
	jal r0, .LBB135_16
.LBB135_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB135_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB135_19
.LBB135_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB135_18:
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
	bne r4, r10, .LBB135_18
.LBB135_19:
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
.Lfunc_end135:
	.size	pli_eout_dec, .Lfunc_end135-pli_eout_dec
                                        # -- End function
	.globl	pli_eout_pic                    # -- Begin function pli_eout_pic
	.p2align	2
	.type	pli_eout_pic,@function
pli_eout_pic:                           # @pli_eout_pic
# %bb.0:
	addi sp, sp, -304
	stw sp+0, lr
	stw sp+300, r11
	stw sp+296, r12
	stw sp+292, r13
	stw sp+288, r14
	stw sp+284, r15
	stw sp+280, r16
	stw sp+276, r17
	add r11, r8, r0
	add r12, r7, r0
	add r13, r4, r0
	add r14, r3, r0
	andi r16, r6, 255
	srli r3, r16, 1
	srli r1, r6, 8
	andi r1, r1, 255
	stw sp+100, r1
	add r1, r5, r3
	ldbu r4, r1+0
	andi r1, r4, 15
	addi r6, r0, 13
	seq r6, r1, r6
	addi r7, r0, 11
	seq r1, r1, r7
	or  r1, r6, r1
	stw sp+92, r1
	addi r1, sp, 92
	srli r4, r4, 4
	stb sp+104, r4
	beq r3, r0, .LBB136_4
.LBB136_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB136_2:
	add r7, r3, r0
	addi r3, r3, -1
	add r8, r4, r7
	ldbu r8, r8+0
	andi r9, r8, 15
	addi r10, sp, 92
	add r10, r10, r5
	stb r10+13, r9
	srli r8, r8, 4
	stb r10+14, r8
	addi r5, r5, 2
	bgtu r7, r6, .LBB136_2
.LBB136_3:
	addi r3, r5, 1
	jal r0, .LBB136_5
.LBB136_4:
	addi r3, r0, 1
.LBB136_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+96, r3
	beq r16, r0, .LBB136_11
.LBB136_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB136_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB136_7
.LBB136_8:
	addi r1, sp, 92
	addi r1, r1, 11
	addi r4, r0, 1
.LBB136_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB136_12
.LBB136_10:
	addi r3, r5, -1
	stw sp+96, r3
	bgtu r5, r4, .LBB136_9
.LBB136_11:
	stw sp+92, r0
.LBB136_12:
	addi r1, r0, 332
	mul r1, r16, r1
	addi r1, r1, 96
	lui r3, 10486
	addi r3, r3, -983
	mulhu r17, r1, r3
	addi r15, sp, 184
	addi r4, sp, 92
	addi r5, r0, 92
	add r3, r15, r0
	jal r31, memcpy
	add r3, r15, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+188
	addi r4, r0, 1
	blt r5, r4, .LBB136_15
.LBB136_13:
	addi r1, sp, 184
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB136_14:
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
	bgtu r8, r4, .LBB136_14
	jal r0, .LBB136_16
.LBB136_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB136_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB136_19
.LBB136_17:
	addi r4, r9, -1
	addi r5, sp, 28
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB136_18:
	srl lr, r1, r4
	xori r15, r4, 31
	sll r15, r6, r15
	or  lr, lr, r15
	addi r15, r4, -32
	srl r15, r3, r15
	xor r15, r15, lr
	sgtu r17, r4, r7
	and r15, r15, r17
	xor lr, lr, r15
	andi lr, lr, 1
	seq lr, lr, r8
	xori lr, lr, 49
	stb r5+0, lr
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r10, .LBB136_18
.LBB136_19:
	addi sp, sp, -16
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r16
	addi r5, sp, 108
	addi r8, sp, 44
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r17, sp+276
	ldw r16, sp+280
	ldw r15, sp+284
	ldw r14, sp+288
	ldw r13, sp+292
	ldw r12, sp+296
	ldw r11, sp+300
	ldw lr, sp+0
	addi sp, sp, 304
	jalr r0, r31, 0
.Lfunc_end136:
	.size	pli_eout_pic, .Lfunc_end136-pli_eout_pic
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
	blt r5, r4, .LBB137_3
.LBB137_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB137_2:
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
	bgtu r8, r4, .LBB137_2
	jal r0, .LBB137_4
.LBB137_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB137_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB137_7
.LBB137_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB137_6:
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
	bne r4, r10, .LBB137_6
.LBB137_7:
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
.Lfunc_end137:
	.size	pli_eout_flt, .Lfunc_end137-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI138_0,@object
.LCPI138_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI138_0, 8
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
	lui r1, %hi(.LCPI138_0)
	addi r1, r1, %lo(.LCPI138_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB138_2
.LBB138_1:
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
.LBB138_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.119)
	addi r5, r5, %lo(.L.str.119)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB138_4
.LBB138_3:
	addi r3, r3, 1
.LBB138_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB138_3
.LBB138_5:
	beq r6, r0, .LBB138_8
.LBB138_6:
	beq r6, r4, .LBB138_8
.LBB138_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB138_3
.LBB138_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB138_10
.LBB138_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB138_11
.LBB138_10:
	add r12, r0, r0
.LBB138_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB138_14
.LBB138_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB138_18
.LBB138_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB138_1
.LBB138_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB138_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB138_17
.LBB138_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB138_15
.LBB138_17:
	stw r11+8, r0
.LBB138_18:
	blt r1, r3, .LBB138_22
.LBB138_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB138_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB138_23
.LBB138_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB138_20
.LBB138_22:
	ldw r4, r11+4
	blt r4, r3, .LBB138_26
.LBB138_23:
	addi r1, r11, 11
.LBB138_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB138_1
.LBB138_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB138_24
	jal r0, .LBB138_27
.LBB138_26:
	bne r4, r0, .LBB138_1
.LBB138_27:
	stw r11+0, r0
	jal r0, .LBB138_1
.Lfunc_end138:
	.size	dec_from_dbl, .Lfunc_end138-dec_from_dbl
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
	bgtu r1, r3, .LBB139_3
.LBB139_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB139_3
.LBB139_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
.LBB139_3:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB139_15
.LBB139_4:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB139_10
.LBB139_5:
	blt r11, r16, .LBB139_10
.LBB139_6:
	addi r16, r0, 48
	add r3, r0, r0
.LBB139_7:
	add r4, r12, r3
	ldbu r4, r4+0
	andi r5, r4, 254
	bne r5, r16, .LBB139_12
.LBB139_8:
	addi r5, r3, 1
	add r3, r1, r3
	stb r3+0, r4
	add r3, r5, r0
	bne r11, r5, .LBB139_7
.LBB139_9:
	add r9, r11, r0
.LBB139_10:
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
.LBB139_11:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB139_12:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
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
	ble r1, r11, .LBB139_11
.LBB139_13:
	lui r13, %hi(on_st)
.LBB139_14:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB139_14
	jal r0, .LBB139_11
.LBB139_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.44)
	addi r4, r4, %lo(.L.str.44)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end139:
	.size	pli_eout_char, .Lfunc_end139-pli_eout_char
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
	beq r1, r0, .LBB140_9
.LBB140_1:
	add r14, r1, r0
	blt r11, r16, .LBB140_7
.LBB140_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB140_3:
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
	bne r11, r5, .LBB140_3
.LBB140_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB140_8
.LBB140_5:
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
.LBB140_6:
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
	bne r15, r0, .LBB140_6
	jal r0, .LBB140_8
.LBB140_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB140_8:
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
.LBB140_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.44)
	addi r4, r4, %lo(.L.str.44)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end140:
	.size	pli_eout_bits, .Lfunc_end140-pli_eout_bits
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
	add r14, r6, r0
	add r13, r5, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r6
	ldw r5, r3+164
	addi r3, r0, 11
	beq r4, r3, .LBB141_7
.LBB141_1:
	beq r5, r0, .LBB141_7
.LBB141_2:
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r14, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB141_5
.LBB141_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB141_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB141_4
.LBB141_5:
	add r12, r0, r0
.LBB141_6:
	add r1, r12, r0
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB141_7:
	addi r1, r0, 1
	beq r5, r1, .LBB141_14
.LBB141_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB141_14
.LBB141_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB141_5
.LBB141_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI141_0)
	addi r4, r4, %lo(.LJTI141_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB141_11:
	addi r1, r0, 1
	blt r13, r1, .LBB141_5
.LBB141_12:
	addi r14, r0, 32
.LBB141_13:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB141_13
	jal r0, .LBB141_6
.LBB141_14:
	addi r1, r0, 16
	beq r4, r1, .LBB141_31
.LBB141_15:
	addi r1, r0, 12
	beq r4, r1, .LBB141_25
.LBB141_16:
	bne r4, r3, .LBB141_43
.LBB141_17:
	addi r1, r0, 1
	blt r13, r1, .LBB141_5
.LBB141_18:
	addi r16, r0, -2
	addi r12, r0, -1
	add r15, r0, r0
	jal r0, .LBB141_21
.LBB141_19:
	addi r15, r15, -1
.LBB141_20:
	addi r15, r15, 1
	bge r15, r13, .LBB141_5
.LBB141_21:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB141_19
.LBB141_22:
	bne r1, r12, .LBB141_20
.LBB141_23:
	beq r15, r0, .LBB141_46
.LBB141_24:
	lui r7, %hi(.L.str.47)
	addi r7, r7, %lo(.L.str.47)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r14, r0
	add r6, r0, r0
	jal r31, pli_raise
	jal r0, .LBB141_6
.LBB141_25:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB141_28
.LBB141_26:
	addi r12, r12, -1
.LBB141_27:
	ble r12, r0, .LBB141_5
.LBB141_28:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB141_26
.LBB141_29:
	bne r1, r14, .LBB141_27
.LBB141_30:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB141_5
.LBB141_31:
	add r3, r11, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB141_46
.LBB141_32:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r13, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB141_38
.LBB141_33:
	ldw r1, r11+140
	blt r1, r13, .LBB141_39
.LBB141_34:
	addi r14, r0, -2
.LBB141_35:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r14, .LBB141_38
.LBB141_36:
	bne r1, r12, .LBB141_35
.LBB141_37:
	add r3, r11, r0
	jal r31, end_of_data
.LBB141_38:
	add r1, r0, r0
.LBB141_39:
	addi r3, r13, -1
	bge r1, r3, .LBB141_5
.LBB141_40:
	xor r1, r1, r12
	add r13, r1, r13
	addi r14, r0, -3
.LBB141_41:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r14, .LBB141_5
.LBB141_42:
	add r3, r11, r0
	jal r31, in_next
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB141_41
	jal r0, .LBB141_6
.LBB141_43:
	lui r7, %hi(.L.str.48)
	addi r7, r7, %lo(.L.str.48)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r14, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB141_5
.LBB141_44:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB141_45:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB141_45
	jal r0, .LBB141_5
.LBB141_46:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB141_6
.LBB141_47:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB141_5
.LBB141_48:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, pli_put_line
	jal r0, .LBB141_5
.LBB141_49:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB141_5
.LBB141_50:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB141_5
.LBB141_51:
	blt r13, r1, .LBB141_53
.LBB141_52:
	ldw r3, r11+12
	ble r13, r3, .LBB141_54
.LBB141_53:
	add r13, r1, r0
.LBB141_54:
	ldw r1, r11+0
	addi r14, r13, -1
	bge r1, r14, .LBB141_57
.LBB141_55:
	addi r13, r0, 32
.LBB141_56:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB141_56
	jal r0, .LBB141_6
.LBB141_57:
	bltu r1, r13, .LBB141_5
.LBB141_58:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r14, .LBB141_5
.LBB141_59:
	addi r13, r0, 32
.LBB141_60:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB141_60
	jal r0, .LBB141_6
.Lfunc_end141:
	.size	pli_fmt_ctl, .Lfunc_end141-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI141_0,@object
.LJTI141_0:
	.word	.LBB141_11
	.word	.LBB141_50
	.word	.LBB141_48
	.word	.LBB141_49
	.word	.LBB141_47
	.word	.LBB141_51
	.size	.LJTI141_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB142_27
.LBB142_1:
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
	blt r1, r12, .LBB142_6
.LBB142_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB142_4
.LBB142_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB142_7
.LBB142_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB142_3
.LBB142_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB142_3
.LBB142_6:
	add r5, r0, r0
.LBB142_7:
	bge r5, r13, .LBB142_13
.LBB142_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB142_26
.LBB142_9:
	ldw r3, r11+28
	beq r3, r12, .LBB142_26
.LBB142_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB142_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB142_23
.LBB142_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB142_11
	jal r0, .LBB142_26
.LBB142_13:
	blt r13, r12, .LBB142_26
.LBB142_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB142_16
.LBB142_15:
	addi r16, r16, 1
	beq r16, r13, .LBB142_26
.LBB142_16:
	ldw r1, r11+24
	blt r1, r12, .LBB142_15
.LBB142_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB142_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB142_20
.LBB142_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB142_18
	jal r0, .LBB142_15
.LBB142_20:
	blt r5, r0, .LBB142_15
.LBB142_21:
	addi r17, r5, -1
.LBB142_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB142_22
	jal r0, .LBB142_15
.LBB142_23:
	blt r5, r0, .LBB142_26
.LBB142_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB142_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB142_25
.LBB142_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB142_27:
	jalr r0, r31, 0
.Lfunc_end142:
	.size	tab, .Lfunc_end142-tab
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
	add r12, r5, r0
	add r14, r3, r0
	ldw r23, r4+0
	addi r1, r0, 6
	bne r23, r1, .LBB143_5
.LBB143_1:
	ldw r1, r14+164
	beq r1, r0, .LBB143_20
.LBB143_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r13, r0, -1
	ble r1, r11, .LBB143_120
.LBB143_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB143_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB143_4
	jal r0, .LBB143_120
.LBB143_5:
	ldw r25, r4+8
	ldw r17, r4+16
	addi r13, r0, 3
	bne r23, r13, .LBB143_11
.LBB143_6:
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	addi r3, sp, 76
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB143_104
.LBB143_7:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 76
	add r1, r3, r1
	ldw r16, r1+0
	addi r21, r0, -1
	bgt r16, r21, .LBB143_12
.LBB143_8:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.50)
	addi r7, r7, %lo(.L.str.50)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB143_119
.LBB143_9:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB143_10:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB143_10
	jal r0, .LBB143_119
.LBB143_11:
	ldw r16, r4+4
	addi r21, r0, -1
	ble r16, r21, .LBB143_8
.LBB143_12:
	beq r16, r0, .LBB143_103
.LBB143_13:
	addi r18, r0, -2
	lui r19, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r24, r0, 0
	add r26, r0, r0
	add r20, r0, r0
	jal r0, .LBB143_16
.LBB143_14:
	addi r4, r26, 1
	add r3, r3, r26
	stb r3+0, r1
	addi r20, r20, 1
	add r26, r4, r0
.LBB143_15:
	bge r20, r16, .LBB143_26
.LBB143_16:
	add r3, r14, r0
	jal r31, in_next
	beq r1, r18, .LBB143_15
.LBB143_17:
	beq r1, r21, .LBB143_113
.LBB143_18:
	addi r5, r26, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB143_14
.LBB143_19:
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
	bne r3, r0, .LBB143_14
	jal r0, .LBB143_112
.LBB143_20:
	add r3, r14, r0
	jal r31, in_peek
	addi r13, r0, -1
	beq r1, r13, .LBB143_107
.LBB143_21:
	add r3, r14, r0
	jal r31, in_next
	add r13, r1, r0
	addi r1, r0, -3
	bleu r13, r1, .LBB143_108
.LBB143_22:
	add r15, r0, r0
.LBB143_23:
	addi r5, r15, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r13, %hi(tokb)
	ldw r1, r13+%lo(tokb)
	blt r5, r4, .LBB143_25
.LBB143_24:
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
	stw r13+%lo(tokb), r1
	beq r1, r0, .LBB143_112
.LBB143_25:
	add r3, r1, r15
	stb r3+0, r0
	stw r12+0, r1
	stw r11+0, r15
	addi r13, r0, 1
	jal r0, .LBB143_120
.LBB143_26:
	ldw r1, r15+%lo(tokb)
	add r1, r1, r26
	stb r1+0, r0
	lui r14, %hi(pli_ein.vcap)
	ldw r1, r14+%lo(pli_ein.vcap)
	slli r3, r26, 2
	addi r4, r3, 80
	lui r20, %hi(pli_ein.vb)
	bge r1, r4, .LBB143_28
.LBB143_27:
	stw r14+%lo(pli_ein.vcap), r4
	ldw r3, r20+%lo(pli_ein.vb)
	jal r31, realloc
	stw r20+%lo(pli_ein.vb), r1
	beq r1, r0, .LBB143_112
.LBB143_28:
	stw sp+24, r25
	addi r16, r26, 1
	add r3, r16, r0
	jal r31, malloc
	beq r1, r0, .LBB143_112
.LBB143_29:
	add r18, r1, r0
	stw sp+40, r14
	seq r14, r23, r13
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
	addi r27, r0, 1
	sgt r1, r17, r27
	sub r1, r0, r1
	xori r3, r17, 1
	and r1, r3, r1
	xori r28, r1, 1
	sll r1, r27, r28
	stw sp+64, r1
	sub r1, r0, r14
	andi r1, r1, 55
	xori r1, r1, 604
	stw sp+48, r1
	addi r1, r28, -1
	stw sp+60, r1
	addi r22, r23, -1
	addi r16, r0, 4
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
	slli r1, r22, 2
	lui r3, %hi(.LJTI143_0)
	addi r3, r3, %lo(.LJTI143_0)
	add r1, r3, r1
	stw sp+68, r1
	addi r14, r0, 32
	stw sp+28, r18
	add r17, r18, r0
	add r25, r26, r0
	bgtu r22, r16, .LBB143_98
.LBB143_30:
	ldw r1, sp+68
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB143_31:
	ldw r5, sp+40
	ldw r1, r5+%lo(pli_ein.vcap)
	slli r3, r25, 1
	addi r4, r3, 80
	ldw r3, r20+%lo(pli_ein.vb)
	bge r1, r4, .LBB143_33
.LBB143_32:
	stw r5+%lo(pli_ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r20+%lo(pli_ein.vb), r1
.LBB143_33:
	add r5, r0, r0
	blt r25, r27, .LBB143_36
.LBB143_34:
	add r1, r17, r5
	ldbu r1, r1+0
	bne r1, r14, .LBB143_36
.LBB143_35:
	addi r5, r5, 1
	bne r25, r5, .LBB143_34
	jal r0, .LBB143_105
.LBB143_36:
	beq r5, r25, .LBB143_105
.LBB143_37:
	add r1, r17, r5
	ldbu r1, r1+0
	addi r4, r0, 45
	beq r1, r4, .LBB143_39
.LBB143_38:
	addi r6, r0, 43
	bne r1, r6, .LBB143_60
.LBB143_39:
	sne r6, r1, r4
	addi r5, r5, 1
	blt r5, r25, .LBB143_61
	jal r0, .LBB143_98
.LBB143_40:
	ldw r5, sp+32
	bne r25, r5, .LBB143_42
.LBB143_41:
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
	bne r1, r0, .LBB143_123
.LBB143_42:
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
	stw r1+1136, r25
	ldw r5, sp+48
	jal r0, .LBB143_101
.LBB143_43:
	add r15, r0, r0
	blt r25, r27, .LBB143_47
.LBB143_44:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB143_47
.LBB143_45:
	addi r15, r15, 1
	bne r25, r15, .LBB143_44
.LBB143_46:
	add fp, r0, r0
	jal r0, .LBB143_55
.LBB143_47:
	add fp, r0, r0
	bge r15, r25, .LBB143_56
.LBB143_48:
	add r1, r17, r15
	ldbu r3, r1+0
	beq r3, r14, .LBB143_56
.LBB143_49:
	jal r31, toupper
	add r18, r1, r0
	lui r19, %hi(.L.str.82)
	addi r19, r19, %lo(.L.str.82)
	add r3, r19, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r24
	sne r4, r18, r24
	sub r5, r1, r19
	addi r1, r0, -1
	xor r5, r5, r1
	sub r3, r0, r3
	and r3, r5, r3
	sub r4, r0, r4
	and r3, r3, r4
	xor r3, r3, r1
	blt r3, r0, .LBB143_98
.LBB143_50:
	ldw r4, sp+64
	bge r3, r4, .LBB143_98
.LBB143_51:
	ldw r5, r20+%lo(pli_ein.vb)
	add r4, fp, r28
	add r5, r5, fp
	ldw r6, sp+60
.LBB143_52:
	srl r7, r3, r6
	andi r7, r7, 1
	seq r7, r7, r24
	xori r7, r7, 49
	stb r5+0, r7
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r1, .LBB143_52
.LBB143_53:
	addi r15, r15, 1
	add fp, r4, r0
	bne r15, r25, .LBB143_48
.LBB143_54:
	add fp, r4, r0
.LBB143_55:
	add r15, r25, r0
	jal r0, .LBB143_59
.LBB143_56:
	bge r15, r25, .LBB143_59
.LBB143_57:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB143_59
.LBB143_58:
	addi r15, r15, 1
	blt r15, r25, .LBB143_57
.LBB143_59:
	bne r15, r25, .LBB143_98
	jal r0, .LBB143_122
.LBB143_60:
	addi r6, r0, 1
	bge r5, r25, .LBB143_98
.LBB143_61:
	add r1, r0, r0
	add r7, r0, r0
	add r10, r0, r0
	jal r0, .LBB143_64
.LBB143_62:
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
.LBB143_63:
	addi r5, r5, 1
	beq r25, r5, .LBB143_71
.LBB143_64:
	add r15, r17, r5
	ldbu lr, r15+0
	andi r8, lr, 254
	addi r9, r0, 56
	beq r8, r9, .LBB143_68
.LBB143_65:
	andi r18, lr, 248
	addi r8, r0, 48
	beq r18, r8, .LBB143_68
.LBB143_66:
	bne r7, r0, .LBB143_72
.LBB143_67:
	addi r18, r0, 46
	beq lr, r18, .LBB143_69
	jal r0, .LBB143_72
.LBB143_68:
	addi r8, r0, 46
	bne lr, r8, .LBB143_70
.LBB143_69:
	addi r7, r0, 1
	addi r8, r0, 59
	bgt r1, r8, .LBB143_63
	jal r0, .LBB143_62
.LBB143_70:
	addi r10, r10, 1
	sne r7, r7, r24
	addi r8, r0, 59
	bgt r1, r8, .LBB143_63
	jal r0, .LBB143_62
.LBB143_71:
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
	beq r10, r0, .LBB143_98
	jal r0, .LBB143_125
.LBB143_72:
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
	beq r10, r0, .LBB143_98
.LBB143_73:
	addi r10, r0, 2
	bne r23, r10, .LBB143_78
.LBB143_74:
	ldbu r10, r15+0
	beq r10, r14, .LBB143_78
.LBB143_75:
	addi lr, r0, 69
	beq r10, lr, .LBB143_77
.LBB143_76:
	addi lr, r0, 101
	bne r10, lr, .LBB143_83
.LBB143_77:
	addi r5, r5, 1
	add r10, r0, r0
	jal r0, .LBB143_84
.LBB143_78:
	add r18, r0, r0
.LBB143_79:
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
	bge r5, r25, .LBB143_82
.LBB143_80:
	add r8, r17, r5
	ldbu r8, r8+0
	bne r8, r14, .LBB143_82
.LBB143_81:
	addi r5, r5, 1
	bne r25, r5, .LBB143_80
	jal r0, .LBB143_126
.LBB143_82:
	bne r5, r25, .LBB143_98
	jal r0, .LBB143_126
.LBB143_83:
	addi r10, r0, 1
.LBB143_84:
	bge r5, r25, .LBB143_88
.LBB143_85:
	add lr, r17, r5
	ldbu lr, lr+0
	beq lr, r4, .LBB143_87
.LBB143_86:
	addi r15, r0, 43
	bne lr, r15, .LBB143_88
.LBB143_87:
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
	jal r0, .LBB143_89
.LBB143_88:
	add r18, r0, r0
	bne r10, r0, .LBB143_98
.LBB143_89:
	bge r5, r25, .LBB143_95
.LBB143_90:
	add r10, r18, r25
	sub r10, r10, r5
.LBB143_91:
	add lr, r17, r5
	ldbu lr, lr+0
	andi r15, lr, 248
	sne r15, r15, r8
	andi r19, lr, 254
	sne r19, r19, r9
	and r15, r19, r15
	bne r15, r0, .LBB143_95
.LBB143_92:
	addi r15, r0, 11
	bgtu r18, r15, .LBB143_95
.LBB143_93:
	addi r5, r5, 1
	addi r15, r18, 1
	stw sp+16, r1
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r19, r1, 1136
	ldw r1, sp+16
	add r18, r19, r18
	stb r18+0, lr
	add r18, r15, r0
	bne r25, r5, .LBB143_91
.LBB143_94:
	add r18, r10, r0
	add r5, r25, r0
	jal r0, .LBB143_96
.LBB143_95:
	beq r18, r0, .LBB143_98
.LBB143_96:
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
	beq lr, r9, .LBB143_79
.LBB143_97:
	andi r9, r10, 248
	beq r9, r8, .LBB143_79
.LBB143_98:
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
	stw r1+1136, r25
	ldw r5, sp+52
	ldw r1, sp+56
	beq r23, r1, .LBB143_101
.LBB143_99:
	ldw r5, sp+48
	ldw r1, sp+44
	bne r23, r1, .LBB143_101
.LBB143_100:
	ldw r5, sp+36
.LBB143_101:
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
	beq r1, r0, .LBB143_118
.LBB143_102:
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
	ldw r25, r1+1136
	bleu r22, r16, .LBB143_30
	jal r0, .LBB143_98
.LBB143_103:
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r12+0, r1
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
	xor r13, r4, r1
	jal r0, .LBB143_120
.LBB143_104:
	addi r13, r0, -1
	jal r0, .LBB143_120
.LBB143_105:
	lui r4, %hi(.L.str.120)
	addi r4, r4, %lo(.L.str.120)
	jal r31, strcpy
	ldw r16, sp+28
.LBB143_106:
	ldw r3, r20+%lo(pli_ein.vb)
	stw r12+0, r3
	jal r31, strlen
	stw r11+0, r1
	add r3, r16, r0
	jal r31, free
	jal r0, .LBB143_120
.LBB143_107:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB143_120
.LBB143_108:
	lui r16, %hi(tokcap)
	lui r17, %hi(tokb)
	addi r18, r0, -2
	addi r19, r0, 0
	add r20, r0, r0
	jal r0, .LBB143_110
.LBB143_109:
	addi r15, r20, 1
	add r1, r1, r20
	stb r1+0, r13
	add r3, r14, r0
	jal r31, in_next
	add r13, r1, r0
	add r20, r15, r0
	bgeu r1, r18, .LBB143_23
.LBB143_110:
	addi r4, r20, 2
	ldw r3, r16+%lo(tokcap)
	ldw r1, r17+%lo(tokb)
	blt r4, r3, .LBB143_109
.LBB143_111:
	seq r4, r3, r19
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r16+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r17+%lo(tokb), r1
	bne r1, r0, .LBB143_109
.LBB143_112:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB143_113:
	beq r20, r0, .LBB143_117
.LBB143_114:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.121)
	addi r7, r7, %lo(.L.str.121)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB143_119
.LBB143_115:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB143_116:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB143_116
	jal r0, .LBB143_119
.LBB143_117:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB143_119
.LBB143_118:
	ldw r3, sp+28
	jal r31, free
.LBB143_119:
	add r13, r21, r0
.LBB143_120:
	add r1, r13, r0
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
.LBB143_121:
	ldw r3, r20+%lo(pli_ein.vb)
	ldw r13, sp+28
	add r4, r13, r0
	add r5, r26, r0
	jal r31, memcpy
	stw r11+0, r26
	ldw r1, r20+%lo(pli_ein.vb)
	stw r12+0, r1
	add r3, r13, r0
	jal r31, free
	add r13, r27, r0
	jal r0, .LBB143_120
.LBB143_122:
	ldw r1, r20+%lo(pli_ein.vb)
	stw r12+0, r1
	stw r11+0, fp
	ldw r3, sp+28
	jal r31, free
	ldw r13, sp+56
	jal r0, .LBB143_120
.LBB143_123:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r3, r1+1136
	ldw r1, r20+%lo(pli_ein.vb)
	addi r4, r0, -1
	ble r3, r4, .LBB143_142
.LBB143_124:
	add r10, r0, r0
	jal r0, .LBB143_143
.LBB143_125:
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
.LBB143_126:
	add r5, r0, r0
	bne r6, r0, .LBB143_128
.LBB143_127:
	stb r3+0, r4
	addi r5, r0, 1
.LBB143_128:
	addi r4, r0, 1
	ldw r16, sp+28
	ldw r8, sp+24
	blt r8, r4, .LBB143_137
.LBB143_129:
	bne r7, r0, .LBB143_137
.LBB143_130:
	sgt r6, r8, r24
	sub r6, r0, r6
	and r6, r8, r6
	sub r8, r1, r6
	blt r8, r4, .LBB143_140
.LBB143_131:
	blt r1, r4, .LBB143_156
.LBB143_132:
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
	jal r0, .LBB143_135
.LBB143_133:
	addi r8, r5, 1
	add r5, r3, r5
	stb r5+0, r7
.LBB143_134:
	ldbu r9, r4+0
	addi r5, r8, 1
	add r8, r3, r8
	stb r8+0, r9
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB143_156
.LBB143_135:
	beq r6, r1, .LBB143_133
.LBB143_136:
	add r8, r5, r0
	jal r0, .LBB143_134
.LBB143_137:
	blt r1, r4, .LBB143_156
.LBB143_138:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB143_139:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB143_139
	jal r0, .LBB143_156
.LBB143_140:
	add r6, r3, r5
	addi r7, r0, 46
	stb r6+0, r7
	addi r7, r5, 1
	addi r6, r0, -1
	ble r8, r6, .LBB143_150
.LBB143_141:
	add r5, r7, r0
	jal r0, .LBB143_153
.LBB143_142:
	addi r3, r0, 45
	stb r1+0, r3
	addi r10, r0, 1
.LBB143_143:
	ldw r3, sp+28
	ldw r6, sp+20
	addi r4, r6, 1028
	addi r5, sp, 76
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, r0, 1
	blt r4, r5, .LBB143_149
.LBB143_144:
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
	jal r0, .LBB143_147
.LBB143_145:
	addi r8, r10, 1
	add r9, r1, r10
	stb r9+0, r7
.LBB143_146:
	ldbu r9, r6+0
	addi r10, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	beq r4, r0, .LBB143_149
.LBB143_147:
	beq r5, r4, .LBB143_145
.LBB143_148:
	add r8, r10, r0
	jal r0, .LBB143_146
.LBB143_149:
	add r4, r1, r10
	stb r4+0, r0
	stw r12+0, r1
	stw r11+0, r10
	jal r31, free
	jal r0, .LBB143_120
.LBB143_150:
	sub r6, r0, r8
	sgt r8, r6, r4
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r5, r5, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB143_151:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB143_151
.LBB143_152:
	addi r5, r5, 1
.LBB143_153:
	blt r1, r4, .LBB143_156
.LBB143_154:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB143_155:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB143_155
.LBB143_156:
	beq r18, r0, .LBB143_158
.LBB143_157:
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
.LBB143_158:
	add r1, r3, r5
	stb r1+0, r0
	jal r0, .LBB143_106
.Lfunc_end143:
	.size	pli_ein, .Lfunc_end143-pli_ein
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI143_0,@object
.LJTI143_0:
	.word	.LBB143_31
	.word	.LBB143_31
	.word	.LBB143_40
	.word	.LBB143_121
	.word	.LBB143_43
	.size	.LJTI143_0, 20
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
.LBB144_1:
	add r14, r12, r13
	stw r14+0, r0
	addi r13, r13, 4
	bne r13, r1, .LBB144_1
.LBB144_2:
	addi r13, r0, 1
	blt r5, r13, .LBB144_54
.LBB144_3:
	stw sp+32, r10
	addi r14, r0, 127
	addi r15, r0, 136
	addi r16, r0, 67
	addi r17, r0, 90
	addi r18, r0, 62
	addi r19, r0, 54
	lui r1, %hi(.LJTI144_1)
	addi r1, r1, %lo(.LJTI144_1)
	stw sp+36, r1
	addi r21, r0, 66
	addi r22, r0, 24
	add r25, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB144_7
.LBB144_4:
	addi r23, r23, 1
.LBB144_5:
	ldw r1, r26+132
	ldw r10, r9+0
	add r25, r10, r1
	stw r9+0, r25
.LBB144_6:
	bge r23, r5, .LBB144_56
.LBB144_7:
	ldw r1, r6+0
	bgt r1, r14, .LBB144_54
.LBB144_8:
	addi r20, r1, 1
	stw r6+0, r20
	mul r1, r1, r15
	add r26, r3, r1
	stw r26+132, r0
	add r20, r4, r23
	ldbu r20, r20+0
	addi r27, r20, -60
	bgtu r27, r18, .LBB144_30
.LBB144_9:
	add r1, r0, r0
	slli r27, r27, 2
	lui r28, %hi(.LJTI144_0)
	addi r28, r28, %lo(.LJTI144_0)
	add r27, r28, r27
	ldw r10, r27+0
	add fp, r13, r0
	add r27, r16, r0
	add r28, r17, r0
	jalr r0, r10, 0
.LBB144_10:
	addi r23, r23, 1
	addi r1, r0, 60
	stb r26+0, r1
	bge r23, r5, .LBB144_5
.LBB144_11:
	addi r25, r26, 1
.LBB144_12:
	add r10, r4, r23
	ldbu r20, r10+0
	beq r20, r1, .LBB144_14
.LBB144_13:
	bne r20, r18, .LBB144_20
	jal r0, .LBB144_4
.LBB144_14:
	addi r27, r23, 1
	bge r27, r5, .LBB144_20
.LBB144_15:
	add r27, r4, r27
	ldbu r10, r27+0
	bne r10, r1, .LBB144_17
.LBB144_16:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r1
	jal r0, .LBB144_19
.LBB144_17:
	ldbu r10, r27+0
	bne r10, r18, .LBB144_20
.LBB144_18:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r18
.LBB144_19:
	addi r23, r23, 2
	blt r23, r5, .LBB144_12
	jal r0, .LBB144_5
.LBB144_20:
	ldw r27, r26+132
	addi r10, r0, 126
	bgt r27, r10, .LBB144_54
.LBB144_21:
	addi r23, r23, 1
	addi r10, r27, 1
	stw r26+132, r10
	add r10, r25, r27
	stb r10+0, r20
	blt r23, r5, .LBB144_12
	jal r0, .LBB144_5
.LBB144_22:
	addi r27, r0, 68
	add fp, r0, r0
.LBB144_23:
	addi r1, r23, 1
	bge r1, r5, .LBB144_54
.LBB144_24:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r28, r1, -98
	bgtu r28, r22, .LBB144_34
.LBB144_25:
	add r20, r21, r0
	beq r28, r0, .LBB144_35
.LBB144_26:
	addi r10, r0, 16
	bne r28, r10, .LBB144_33
.LBB144_27:
	addi r20, r0, 82
	jal r0, .LBB144_35
.LBB144_28:
	addi r28, r0, 83
	jal r0, .LBB144_39
.LBB144_29:
	addi r28, r0, 66
	jal r0, .LBB144_39
.LBB144_30:
	addi r1, r20, -67
	andi r1, r1, 255
	bgtu r1, r13, .LBB144_37
.LBB144_31:
	seq fp, r20, r16
	add r27, r20, r0
	addi r1, r23, 1
	blt r1, r5, .LBB144_24
	jal r0, .LBB144_54
.LBB144_32:
	addi r28, r0, 86
	jal r0, .LBB144_39
.LBB144_33:
	addi r10, r0, 1
	sll r10, r10, r28
	lui r20, 4384
	addi r20, r20, 14
	and r10, r10, r20
	bne r10, r0, .LBB144_54
.LBB144_34:
	add r20, r1, r0
.LBB144_35:
	sub r1, r0, fp
	andi r1, r1, 16
	addi r1, r1, 66
	bne r20, r1, .LBB144_54
.LBB144_36:
	stb r26+0, r27
	addi r25, r25, 2
	stw r9+0, r25
	addi r1, r0, 1
	stw r11+0, r1
	addi r23, r23, 2
	jal r0, .LBB144_6
.LBB144_37:
	addi r1, r20, -36
	bgtu r1, r19, .LBB144_54
.LBB144_38:
	slli r1, r1, 2
	ldw r10, sp+36
	add r1, r10, r1
	ldw r10, r1+0
	add r28, r20, r0
	add r1, r0, r0
	jalr r0, r10, 0
.LBB144_39:
	stb r26+0, r28
	addi r23, r23, 1
	addi r1, r0, 86
	bne r28, r1, .LBB144_42
.LBB144_40:
	bne r24, r0, .LBB144_54
.LBB144_41:
	addi r24, r0, 1
	jal r0, .LBB144_6
.LBB144_42:
	addi r25, r25, 1
	stw r9+0, r25
	addi r26, r28, -36
	bgtu r26, r19, .LBB144_6
.LBB144_43:
	slli r27, r26, 2
	lui r1, %hi(.LJTI144_2)
	addi r1, r1, %lo(.LJTI144_2)
	add r1, r1, r27
	ldw r10, r1+0
	slli r1, r28, 2
	jalr r0, r10, 0
.LBB144_44:
	addi r10, r0, 1
	stw r11+0, r10
	addi r20, r28, -40
	addi r10, r0, 43
	bgtu r20, r10, .LBB144_6
.LBB144_45:
	slli r10, r20, 2
	lui r20, %hi(.LJTI144_3)
	addi r20, r20, %lo(.LJTI144_3)
	add r10, r20, r10
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB144_46:
	add r10, r12, r1
	ldw r10, r10+0
	bne r10, r0, .LBB144_49
	jal r0, .LBB144_51
.LBB144_47:
	addi r10, r0, 1
	stw lr+0, r10
	jal r0, .LBB144_49
.LBB144_48:
	addi r10, r0, 1
	ldw r20, sp+32
	stw r20+0, r10
.LBB144_49:
	ldw r10, r7+0
	addi r10, r10, 1
	stw r7+0, r10
	beq r24, r0, .LBB144_51
.LBB144_50:
	ldw r10, r8+0
	addi r10, r10, 1
	stw r8+0, r10
.LBB144_51:
	addi r10, r0, 47
	bgtu r26, r10, .LBB144_6
.LBB144_52:
	lui r10, %hi(.LJTI144_4)
	addi r10, r10, %lo(.LJTI144_4)
	add r10, r10, r27
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB144_53:
	add r1, r12, r1
	addi r10, r0, 1
	stw r1+0, r10
	jal r0, .LBB144_6
.LBB144_54:
	add r1, r0, r0
.LBB144_55:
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
.LBB144_56:
	ldw r1, r7+0
	addi r1, r1, -1
	addi r3, r0, 15
	sltu r1, r1, r3
	jal r0, .LBB144_55
.Lfunc_end144:
	.size	pic_parse, .Lfunc_end144-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI144_0,@object
.LJTI144_0:
	.word	.LBB144_10
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_29
	.word	.LBB144_23
	.word	.LBB144_22
	.word	.LBB144_55
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_55
	.word	.LBB144_28
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_32
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_30
	.word	.LBB144_39
	.size	.LJTI144_0, 252
	.type	.LJTI144_1,@object
.LJTI144_1:
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_55
	.word	.LBB144_39
	.size	.LJTI144_1, 220
	.type	.LJTI144_2,@object
.LJTI144_2:
	.word	.LBB144_46
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_44
	.word	.LBB144_6
	.word	.LBB144_47
	.word	.LBB144_44
	.word	.LBB144_6
	.word	.LBB144_44
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_48
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_49
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_44
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_49
	.size	.LJTI144_2, 220
	.type	.LJTI144_3,@object
.LJTI144_3:
	.word	.LBB144_46
	.word	.LBB144_6
	.word	.LBB144_49
	.word	.LBB144_46
	.word	.LBB144_6
	.word	.LBB144_46
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_49
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_49
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_46
	.size	.LJTI144_3, 176
	.type	.LJTI144_4,@object
.LJTI144_4:
	.word	.LBB144_53
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_53
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_53
	.word	.LBB144_6
	.word	.LBB144_53
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_6
	.word	.LBB144_53
	.size	.LJTI144_4, 192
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
	bne r5, r4, .LBB145_38
.LBB145_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB145_38
.LBB145_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r16, r1+0
	addi r12, r0, 1
	blt r16, r12, .LBB145_17
.LBB145_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI145_0)
	addi r9, r9, %lo(.LJTI145_0)
	addi r10, r0, 48
	addi lr, r0, 56
	add r17, r0, r0
	add r19, r0, r0
	add r18, r0, r0
	jal r0, .LBB145_6
.LBB145_4:
	ldw r20, r21+132
	add r17, r20, r17
.LBB145_5:
	addi r18, r18, 1
	bge r18, r16, .LBB145_17
.LBB145_6:
	mul r20, r18, r4
	add r21, r3, r20
	ldbu r20, r21+0
	beq r20, r5, .LBB145_5
.LBB145_7:
	beq r20, r6, .LBB145_4
.LBB145_8:
	addi r21, r20, -67
	andi r21, r21, 255
	bgtu r21, r7, .LBB145_10
.LBB145_9:
	addi r17, r17, 2
	jal r0, .LBB145_5
.LBB145_10:
	addi r21, r20, -36
	bgtu r21, r8, .LBB145_16
.LBB145_11:
	slli r21, r21, 2
	add r21, r9, r21
	ldw r21, r21+0
	jalr r0, r21, 0
.LBB145_12:
	add r21, r18, r0
	add r22, r3, r0
	beq r18, r0, .LBB145_16
.LBB145_13:
	ldbu r23, r22+0
	beq r23, r20, .LBB145_15
.LBB145_14:
	addi r22, r22, 136
	addi r21, r21, -1
	bne r21, r0, .LBB145_13
	jal r0, .LBB145_16
.LBB145_15:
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
.LBB145_16:
	addi r17, r17, 1
	jal r0, .LBB145_5
.LBB145_17:
	addi r6, sp, 28
	add r17, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB145_37
.LBB145_18:
	addi r18, r0, 24
	lui r1, 4400
	addi r19, r1, 15
	lui r20, %hi(.Lswitch.table.pic_expand)
	addi r20, r20, %lo(.Lswitch.table.pic_expand)
	add r1, r0, r0
	add r3, r17, r0
.LBB145_19:
	addi r4, sp, 28
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r18, .LBB145_22
.LBB145_20:
	srl r6, r19, r5
	andi r6, r6, 1
	beq r6, r0, .LBB145_22
.LBB145_21:
	add r4, r5, r20
	ldbu r4, r4+0
.LBB145_22:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r18, .LBB145_25
.LBB145_23:
	srl r7, r19, r6
	andi r7, r7, 1
	beq r7, r0, .LBB145_25
.LBB145_24:
	add r5, r6, r20
	ldbu r5, r5+0
.LBB145_25:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB145_28
.LBB145_26:
	addi r1, r1, 1
	bne r13, r1, .LBB145_19
.LBB145_27:
	add r16, r12, r0
	jal r0, .LBB145_37
.LBB145_28:
	addi r16, r0, -1
	addi r17, sp, 28
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB145_29:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r18, .LBB145_32
.LBB145_30:
	srl r4, r19, r3
	andi r4, r4, 1
	beq r4, r0, .LBB145_32
.LBB145_31:
	add r1, r3, r20
	ldbu r1, r1+0
.LBB145_32:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r18, .LBB145_35
.LBB145_33:
	srl r5, r19, r4
	andi r5, r5, 1
	beq r5, r0, .LBB145_35
.LBB145_34:
	add r3, r4, r20
	ldbu r3, r3+0
.LBB145_35:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB145_39
.LBB145_36:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB145_29
.LBB145_37:
	stw r11+0, r16
.LBB145_38:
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
.LBB145_39:
	add r12, r0, r0
	jal r0, .LBB145_38
.Lfunc_end145:
	.size	pic_valid, .Lfunc_end145-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI145_0,@object
.LJTI145_0:
	.word	.LBB145_12
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_12
	.word	.LBB145_16
	.word	.LBB145_15
	.word	.LBB145_12
	.word	.LBB145_16
	.word	.LBB145_12
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_15
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_15
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_12
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_16
	.word	.LBB145_15
	.size	.LJTI145_0, 220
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
	beq r1, r0, .LBB146_4
.LBB146_1:
	stw sp+28, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 160
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+24, r1
	addi r14, r0, 618
.LBB146_2:
	ldw r4, sp+28
	ldw r5, sp+24
	addi r3, sp, 160
	addi r6, sp, 128
	addi r7, sp, 124
	jal r31, pic_valid
	bne r1, r0, .LBB146_7
.LBB146_3:
	addi r3, sp, 28
	addi r4, sp, 24
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB146_2
	jal r0, .LBB146_17
.LBB146_4:
	lui r7, %hi(.L.str.51)
	addi r7, r7, %lo(.L.str.51)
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
	ble r1, r11, .LBB146_17
.LBB146_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB146_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB146_6
	jal r0, .LBB146_17
.LBB146_7:
	addi r3, sp, 32
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 160
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB146_10
.LBB146_8:
	addi r4, sp, 32
	addi r4, r4, 12
	addi r5, sp, 128
	addi r5, r5, -1
.LBB146_9:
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
	bgtu r6, r1, .LBB146_9
.LBB146_10:
	addi r3, r15, 1032
	addi r4, sp, 160
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+40, r3
	ldw r3, sp+124
	srli r3, r3, 31
	stw sp+32, r3
	ldw r3, sp+36
	blt r3, r1, .LBB146_14
.LBB146_11:
	addi r4, sp, 32
	addi r4, r4, 11
.LBB146_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB146_16
.LBB146_13:
	addi r3, r5, -1
	stw sp+36, r3
	bgtu r5, r1, .LBB146_12
	jal r0, .LBB146_15
.LBB146_14:
	bne r3, r0, .LBB146_16
.LBB146_15:
	stw sp+32, r0
.LBB146_16:
	addi r5, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB146_17:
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
.Lfunc_end146:
	.size	pli_pic_value, .Lfunc_end146-pli_pic_value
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
	beq r7, r0, .LBB147_4
.LBB147_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB147_2:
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
	bgtu lr, r10, .LBB147_2
.LBB147_3:
	addi r5, r6, 1
	jal r0, .LBB147_5
.LBB147_4:
	addi r5, r0, 1
.LBB147_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB147_11
.LBB147_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB147_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB147_7
.LBB147_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB147_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB147_12
.LBB147_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB147_9
.LBB147_11:
	stw sp+276, r0
.LBB147_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB147_14
.LBB147_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB147_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end147:
	.size	pli_pic_store, .Lfunc_end147-pli_pic_store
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
	beq r1, r0, .LBB148_5
.LBB148_1:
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
	blt r3, r15, .LBB148_6
.LBB148_2:
	addi r4, r0, 1
.LBB148_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB148_9
.LBB148_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB148_3
	jal r0, .LBB148_8
.LBB148_5:
	add r1, r0, r0
	jal r0, .LBB148_32
.LBB148_6:
	bne r3, r0, .LBB148_10
.LBB148_7:
	add r3, r0, r0
.LBB148_8:
	stw r16+0, r0
	jal r0, .LBB148_10
.LBB148_9:
	add r3, r5, r0
.LBB148_10:
	addi r4, r18, 1028
	addi r5, sp, 56
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 24
	blt r4, r15, .LBB148_15
.LBB148_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB148_13
.LBB148_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB148_15
.LBB148_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB148_12
.LBB148_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB148_12
.LBB148_15:
	addi r1, sp, 24
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB148_20
.LBB148_16:
	ble r3, r4, .LBB148_20
.LBB148_17:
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
	ble r1, r17, .LBB148_20
.LBB148_18:
	lui r20, %hi(on_st)
	addi r21, r0, 48
.LBB148_19:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r21
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r17, .LBB148_19
.LBB148_20:
	ldw r1, r16+0
	beq r1, r0, .LBB148_26
.LBB148_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB148_26
.LBB148_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB148_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB148_25
.LBB148_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB148_23
	jal r0, .LBB148_26
.LBB148_25:
	add r15, r3, r0
.LBB148_26:
	addi r3, sp, 56
	addi r4, sp, 24
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB148_31
.LBB148_27:
	bne r1, r0, .LBB148_31
.LBB148_28:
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
	ble r1, r12, .LBB148_31
.LBB148_29:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB148_30:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB148_30
.LBB148_31:
	addi r1, r18, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB148_32:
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
.Lfunc_end148:
	.size	edit_pic, .Lfunc_end148-edit_pic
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
	beq r1, r0, .LBB149_2
.LBB149_1:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 28
	addi r7, sp, 24
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB149_3
.LBB149_2:
	add r1, r0, r0
.LBB149_3:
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
.Lfunc_end149:
	.size	pli_pic_valid, .Lfunc_end149-pli_pic_valid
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
	blt r1, r0, .LBB150_3
.LBB150_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 20
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB150_3
.LBB150_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 20
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB150_7
.LBB150_3:
	lui r7, %hi(.L.str.52)
	addi r7, r7, %lo(.L.str.52)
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
	ble r1, r11, .LBB150_6
.LBB150_4:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB150_5:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB150_5
.LBB150_6:
	add r1, r0, r0
.LBB150_7:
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
.Lfunc_end150:
	.size	pli_pic_len, .Lfunc_end150-pli_pic_len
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
	blt r4, r6, .LBB151_51
.LBB151_1:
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
	jal r0, .LBB151_3
.LBB151_2:
	bge r16, r4, .LBB151_52
.LBB151_3:
	add r17, r3, r16
	ldbu r19, r17+0
	bne r19, r10, .LBB151_15
.LBB151_4:
	addi r18, r16, 1
	bge r18, r4, .LBB151_19
.LBB151_5:
	add r18, r3, r18
	ldbu r18, r18+0
	andi r19, r18, 254
	beq r19, lr, .LBB151_7
.LBB151_6:
	andi r18, r18, 248
	bne r18, r11, .LBB151_19
.LBB151_7:
	add r19, r16, r0
	add r18, r0, r0
	jal r0, .LBB151_9
.LBB151_8:
	slli r20, r21, 24
	srai r20, r20, 24
	mul r18, r18, r14
	add r18, r18, r20
	addi r18, r18, -48
	addi r19, r19, 1
	beq r8, r19, .LBB151_19
.LBB151_9:
	add r20, r3, r19
	ldbu r21, r20+1
	andi r22, r21, 254
	beq r22, lr, .LBB151_8
.LBB151_10:
	andi r22, r21, 248
	beq r22, r11, .LBB151_8
.LBB151_11:
	bne r21, r12, .LBB151_19
.LBB151_12:
	beq r18, r0, .LBB151_50
.LBB151_13:
	addi r16, r19, 2
	bge r16, r4, .LBB151_50
.LBB151_14:
	ldbu r19, r20+2
	bne r19, r13, .LBB151_16
	jal r0, .LBB151_50
.LBB151_15:
	add r18, r6, r0
.LBB151_16:
	add r17, r3, r16
	addi r20, r19, -67
	bltu r20, r15, .LBB151_18
.LBB151_17:
	addi r20, r19, -99
	bgeu r20, r15, .LBB151_30
.LBB151_18:
	add r19, r15, r0
	add r16, r19, r16
	ble r16, r4, .LBB151_21
	jal r0, .LBB151_50
.LBB151_19:
	add r18, r6, r0
.LBB151_20:
	add r19, r6, r0
	add r16, r19, r16
	bgt r16, r4, .LBB151_50
.LBB151_21:
	addi r20, r0, 1
	blt r18, r20, .LBB151_2
.LBB151_22:
	addi r20, r0, 256
	sub r20, r20, r19
	add r21, r0, r0
	jal r0, .LBB151_24
.LBB151_23:
	addi r21, r21, 1
	beq r21, r18, .LBB151_2
.LBB151_24:
	bge r1, r20, .LBB151_50
.LBB151_25:
	add r22, r17, r0
	add r23, r19, r0
	jal r0, .LBB151_27
.LBB151_26:
	addi r1, r24, 1
	add r24, r24, r5
	stb r24+0, r25
	addi r23, r23, -1
	addi r22, r22, 1
	beq r23, r0, .LBB151_23
.LBB151_27:
	add r24, r1, r0
	ldbu r25, r22+0
	addi r1, r25, -98
	andi r1, r1, 255
	addi r26, r0, 24
	bgtu r1, r26, .LBB151_26
.LBB151_28:
	lui r26, 4400
	addi r26, r26, 15
	srl r26, r26, r1
	andi r26, r26, 1
	beq r26, r0, .LBB151_26
.LBB151_29:
	lui r25, %hi(.Lswitch.table.pic_expand)
	addi r25, r25, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r25
	ldbu r25, r1+0
	jal r0, .LBB151_26
.LBB151_30:
	bne r19, r13, .LBB151_20
.LBB151_31:
	addi r18, r16, 1
	bge r18, r4, .LBB151_50
.LBB151_32:
	add r17, r3, r18
	ldbu r19, r17+0
	addi r17, r0, 62
	beq r19, r17, .LBB151_45
.LBB151_33:
	addi r18, r16, 2
	beq r18, r4, .LBB151_50
.LBB151_34:
	add r20, r3, r18
	ldbu r20, r20+0
	bne r20, r17, .LBB151_36
.LBB151_35:
	bne r19, r13, .LBB151_45
.LBB151_36:
	addi r18, r16, 3
	beq r18, r4, .LBB151_50
.LBB151_37:
	add r18, r9, r16
	add r19, r3, r16
	add r20, r0, r0
	jal r0, .LBB151_39
.LBB151_38:
	addi r20, r20, 1
	add r21, r18, r20
	beq r21, r0, .LBB151_50
.LBB151_39:
	add r21, r19, r20
	ldbu r22, r21+3
	bne r22, r17, .LBB151_38
.LBB151_40:
	add r22, r16, r20
	addi r23, r22, 2
	ble r23, r16, .LBB151_44
.LBB151_41:
	ldbu r23, r21+2
	andi r23, r23, 255
	bne r23, r13, .LBB151_44
.LBB151_42:
	addi r23, r0, -1
	beq r20, r23, .LBB151_38
.LBB151_43:
	ldbu r21, r21+1
	bne r21, r13, .LBB151_38
.LBB151_44:
	addi r18, r22, 3
.LBB151_45:
	sub r17, r1, r16
	add r17, r17, r18
	addi r17, r17, 1
	addi r19, r0, 255
	bgt r17, r19, .LBB151_50
.LBB151_46:
	bgt r16, r18, .LBB151_2
.LBB151_47:
	addi r17, r18, 1
	sub r18, r17, r16
	add r16, r3, r16
.LBB151_48:
	add r19, r1, r0
	ldbu r20, r16+0
	addi r1, r1, 1
	add r19, r19, r5
	stb r19+0, r20
	addi r18, r18, -1
	addi r16, r16, 1
	bne r18, r0, .LBB151_48
.LBB151_49:
	add r16, r17, r0
	jal r0, .LBB151_2
.LBB151_50:
	add r1, r7, r0
	jal r0, .LBB151_53
.LBB151_51:
	add r1, r0, r0
.LBB151_52:
	add r3, r1, r5
	stb r3+0, r0
.LBB151_53:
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
.Lfunc_end151:
	.size	pic_expand, .Lfunc_end151-pic_expand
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
	beq r8, r0, .LBB152_4
.LBB152_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB152_2:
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
	bgtu r10, r9, .LBB152_2
.LBB152_3:
	addi r6, r7, 1
	jal r0, .LBB152_5
.LBB152_4:
	addi r6, r0, 1
.LBB152_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB152_11
.LBB152_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB152_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB152_7
.LBB152_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB152_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB152_12
.LBB152_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB152_9
.LBB152_11:
	stw sp+16, r0
.LBB152_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB152_15
.LBB152_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB152_15
.LBB152_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB152_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end152:
	.size	pli_edit_dec, .Lfunc_end152-pli_edit_dec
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
	blt r1, r0, .LBB153_3
.LBB153_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB153_3
.LBB153_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB153_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end153:
	.size	pli_edit_dbl, .Lfunc_end153-pli_edit_dbl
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
	beq r1, r0, .LBB154_2
.LBB154_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB154_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB154_5
.LBB154_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB154_5
.LBB154_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB154_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end154:
	.size	pli_edit_char, .Lfunc_end154-pli_edit_char
                                        # -- End function
	.globl	pli_rec_begin                   # -- Begin function pli_rec_begin
	.p2align	2
	.type	pli_rec_begin,@function
pli_rec_begin:                          # @pli_rec_begin
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r12, r5, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+72
	bne r1, r0, .LBB155_9
.LBB155_1:
	addi r1, r0, 1
	sgt r3, r4, r1
	ldw r5, r11+76
	andi r5, r5, 16
	addi r6, r0, 0
	seq r5, r5, r6
	seq r6, r4, r6
	seq r1, r4, r1
	sub r1, r0, r1
	andi r1, r1, 8
	sub r4, r0, r6
	addi r6, r1, 4
	and r4, r6, r4
	xor r1, r1, r4
	sub r4, r0, r5
	and r1, r1, r4
	ori  r4, r1, 2
	ori  r1, r1, 18
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r4, r1
	addi r7, r0, -1
	add r3, r11, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB155_9
.LBB155_2:
	addi r3, r11, 206
	addi r6, r11, 88
	lui r7, %hi(.L.str.1)
	addi r7, r7, %lo(.L.str.1)
	addi r4, r0, 84
	add r5, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB155_5
.LBB155_3:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB155_4:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB155_4
.LBB155_5:
	ldw r1, r11+72
	bne r1, r0, .LBB155_9
.LBB155_6:
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB155_9
.LBB155_7:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB155_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB155_8
.LBB155_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB155_13
.LBB155_10:
	lui r7, %hi(.L.str.54)
	addi r7, r7, %lo(.L.str.54)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB155_13
.LBB155_11:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB155_12:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB155_12
.LBB155_13:
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end155:
	.size	pli_rec_begin, .Lfunc_end155-pli_rec_begin
                                        # -- End function
	.globl	pli_read                        # -- Begin function pli_read
	.p2align	2
	.type	pli_read,@function
pli_read:                               # @pli_read
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	add r11, r7, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r7
	ldbu r1, r3+80
	andi r1, r1, 20
	beq r1, r0, .LBB156_8
.LBB156_1:
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r12, r3, r0
	ldw r16, r3+180
	ldw r3, r3+192
	beq r3, r0, .LBB156_3
.LBB156_2:
	jal r31, free
	stw r12+192, r0
.LBB156_3:
	ldw r1, r12+80
	beq r15, r0, .LBB156_11
.LBB156_4:
	andi r1, r1, 256
	bne r1, r0, .LBB156_15
.LBB156_5:
	lui r7, %hi(.L.str.56)
	addi r7, r7, %lo(.L.str.56)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	addi r1, r0, -1
	ble r3, r11, .LBB156_38
.LBB156_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB156_7:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB156_7
	jal r0, .LBB156_37
.LBB156_8:
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
	addi r3, r0, 8
	addi r4, r0, 1001
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	addi r1, r0, -1
	ble r3, r11, .LBB156_38
.LBB156_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB156_10:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB156_10
	jal r0, .LBB156_37
.LBB156_11:
	andi r1, r1, 64
	bne r1, r0, .LBB156_31
.LBB156_12:
	lui r7, %hi(.L.str.58)
	addi r7, r7, %lo(.L.str.58)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	addi r1, r0, -1
	ble r3, r11, .LBB156_38
.LBB156_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB156_14:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB156_14
	jal r0, .LBB156_37
.LBB156_15:
	ldw r4, r16+4
	addi r3, r0, 1
	blt r4, r3, .LBB156_26
.LBB156_16:
	ldw r1, r16+0
	addi r6, r0, 32
	add r7, r0, r0
.LBB156_17:
	add r5, r7, r4
	srli r5, r5, 1
	slli r8, r5, 4
	add r10, r1, r8
	ldw r8, r10+4
	xor r9, r8, r13
	sgt lr, r8, r13
	sub lr, r0, lr
	and r9, r9, lr
	xor r9, r13, r9
	blt r9, r3, .LBB156_30
.LBB156_18:
	ldw r10, r10+0
	add lr, r0, r0
.LBB156_19:
	add r15, r6, r0
	bge lr, r8, .LBB156_22
.LBB156_20:
	add r15, r10, lr
	ldbu r15, r15+0
	add r16, r6, r0
	blt lr, r13, .LBB156_23
.LBB156_21:
	beq r15, r16, .LBB156_24
	jal r0, .LBB156_25
.LBB156_22:
	add r16, r6, r0
	bge lr, r13, .LBB156_21
.LBB156_23:
	add r16, r14, lr
	ldbu r16, r16+0
	bne r15, r16, .LBB156_25
.LBB156_24:
	addi lr, lr, 1
	bne r9, lr, .LBB156_19
	jal r0, .LBB156_30
.LBB156_25:
	sltu r8, r15, r16
	addi r9, r5, 1
	xor r9, r9, r7
	sub r8, r0, r8
	and r9, r9, r8
	xor r7, r7, r9
	xor r4, r4, r5
	and r4, r4, r8
	xor r4, r5, r4
	blt r7, r4, .LBB156_17
.LBB156_26:
	lui r15, %hi(onkey_s)
	stw r15+%lo(onkey_s), r14
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r13
	addi r3, r12, 208
	addi r6, r12, 88
	lui r7, %hi(.L.str.57)
	addi r7, r7, %lo(.L.str.57)
	addi r4, r0, 51
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB156_29
.LBB156_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB156_28:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB156_28
.LBB156_29:
	stw r15+%lo(onkey_s), r0
	addi r1, r0, -1
	jal r0, .LBB156_38
.LBB156_30:
	stw r12+184, r5
	jal r0, .LBB156_33
.LBB156_31:
	ldw r1, r12+184
	addi r5, r1, 1
	ldw r1, r16+4
	bge r5, r1, .LBB156_34
.LBB156_32:
	stw r12+184, r5
	ldw r1, r16+0
.LBB156_33:
	slli r3, r5, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB156_38
.LBB156_34:
	stw r12+184, r1
	addi r3, r12, 204
	addi r6, r12, 88
	addi r4, r0, 70
	add r5, r11, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	addi r1, r0, -1
	ble r3, r11, .LBB156_38
.LBB156_35:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB156_36:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB156_36
.LBB156_37:
	add r1, r13, r0
.LBB156_38:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end156:
	.size	pli_read, .Lfunc_end156-pli_read
                                        # -- End function
	.globl	pli_read_into                   # -- Begin function pli_read_into
	.p2align	2
	.type	pli_read_into,@function
pli_read_into:                          # @pli_read_into
# %bb.0:
	ldw r1, r3+180
	ldw r1, r1+0
	ldw r7, r3+184
	slli r7, r7, 4
	add r1, r1, r7
	ldw r7, r1+12
	bne r7, r5, .LBB157_2
.LBB157_1:
	ldw r1, r1+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB157_2:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	sgt r4, r7, r5
	sub r4, r0, r4
	andi r4, r4, 3
	xori r4, r4, 22
	ldw r8, r1+0
	ldw r1, r1+4
	slt r5, r7, r5
	lui r7, %hi(.L.str.60)
	addi r7, r7, %lo(.L.str.60)
	lui r9, %hi(.L.str.59)
	addi r9, r9, %lo(.L.str.59)
	xor r9, r9, r7
	sub r5, r0, r5
	and r5, r9, r5
	xor r7, r7, r5
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r8
	lui r5, %hi(onkey_n)
	stw r5+%lo(onkey_n), r1
	addi r1, r3, 209
	addi r8, r3, 88
	add r3, r1, r0
	add r5, r6, r0
	add r6, r8, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB157_5
.LBB157_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB157_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB157_4
.LBB157_5:
	stw r12+%lo(onkey_s), r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end157:
	.size	pli_read_into, .Lfunc_end157-pli_read_into
                                        # -- End function
	.globl	pli_read_into_var               # -- Begin function pli_read_into_var
	.p2align	2
	.type	pli_read_into_var,@function
pli_read_into_var:                      # @pli_read_into_var
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	ldw r1, r3+180
	ldw r1, r1+0
	ldw r7, r3+184
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB158_5
.LBB158_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	addi r1, r3, 209
	addi r8, r3, 88
	lui r7, %hi(.L.str.61)
	addi r7, r7, %lo(.L.str.61)
	addi r4, r0, 21
	add r3, r1, r0
	add r5, r6, r0
	add r6, r8, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB158_4
.LBB158_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB158_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB158_3
.LBB158_4:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB158_6
.LBB158_5:
	sth sp+24, r1
	addi r1, sp, 24
	addi r5, r0, 2
	add r3, r4, r0
	add r12, r4, r0
	add r4, r1, r0
	jal r31, memcpy
	addi r3, r12, 2
	ldw r4, r11+8
	ldw r5, r11+12
	jal r31, memcpy
.LBB158_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end158:
	.size	pli_read_into_var, .Lfunc_end158-pli_read_into_var
                                        # -- End function
	.globl	pli_read_set                    # -- Begin function pli_read_set
	.p2align	2
	.type	pli_read_set,@function
pli_read_set:                           # @pli_read_set
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	ldw r1, r3+180
	ldw r1, r1+0
	ldw r3, r3+184
	slli r3, r3, 4
	add r12, r1, r3
	ldw r1, r12+12
	addi r3, r1, 1
	jal r31, malloc
	stw r11+192, r1
	beq r1, r0, .LBB159_2
.LBB159_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+192
	jal r0, .LBB159_6
.LBB159_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.62)
	addi r7, r7, %lo(.L.str.62)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB159_5
.LBB159_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB159_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB159_4
.LBB159_5:
	add r1, r0, r0
.LBB159_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end159:
	.size	pli_read_set, .Lfunc_end159-pli_read_set
                                        # -- End function
	.globl	pli_read_keyto                  # -- Begin function pli_read_keyto
	.p2align	2
	.type	pli_read_keyto,@function
pli_read_keyto:                         # @pli_read_keyto
# %bb.0:
	ldw r1, r3+180
	ldw r1, r1+0
	ldw r3, r3+184
	slli r3, r3, 4
	add r1, r1, r3
	ldw r3, r1+4
	stw r4+0, r3
	ldw r1, r1+0
	addi r3, r0, 0
	seq r3, r1, r3
	lui r4, %hi(.L.str.4)
	addi r4, r4, %lo(.L.str.4)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end160:
	.size	pli_read_keyto, .Lfunc_end160-pli_read_keyto
                                        # -- End function
	.globl	pli_write                       # -- Begin function pli_write
	.p2align	2
	.type	pli_write,@function
pli_write:                              # @pli_write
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
	add r12, r9, r0
	add r18, r8, r0
	add r15, r7, r0
	add r17, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r9
	ldw r16, r3+180
	ldw r3, r3+192
	beq r3, r0, .LBB161_2
.LBB161_1:
	jal r31, free
	stw r11+192, r0
.LBB161_2:
	ldw r3, r11+80
	andi r1, r3, 24
	beq r1, r0, .LBB161_16
.LBB161_3:
	addi r4, r0, 0
	sne r1, r18, r4
	andi r3, r3, 256
	seq r3, r3, r4
	xor r3, r1, r3
	beq r3, r0, .LBB161_19
.LBB161_4:
	ldw r4, r16+4
	addi r19, r0, 1
	beq r18, r0, .LBB161_26
.LBB161_5:
	blt r4, r19, .LBB161_27
.LBB161_6:
	ldw r1, r16+0
	addi r3, r0, 32
	add r18, r0, r0
.LBB161_7:
	add r5, r18, r4
	srli r5, r5, 1
	slli r6, r5, 4
	add r8, r1, r6
	ldw r6, r8+4
	xor r7, r6, r15
	sgt r9, r6, r15
	sub r9, r0, r9
	and r7, r7, r9
	xor r7, r15, r7
	blt r7, r19, .LBB161_22
.LBB161_8:
	ldw r8, r8+0
	add r9, r0, r0
.LBB161_9:
	add r10, r3, r0
	blt r9, r6, .LBB161_12
.LBB161_10:
	add lr, r3, r0
	blt r9, r15, .LBB161_13
.LBB161_11:
	beq r10, lr, .LBB161_14
	jal r0, .LBB161_15
.LBB161_12:
	add r10, r8, r9
	ldbu r10, r10+0
	add lr, r3, r0
	bge r9, r15, .LBB161_11
.LBB161_13:
	add lr, r17, r9
	ldbu lr, lr+0
	bne r10, lr, .LBB161_15
.LBB161_14:
	addi r9, r9, 1
	bne r7, r9, .LBB161_9
	jal r0, .LBB161_22
.LBB161_15:
	sltu r6, r10, lr
	addi r7, r5, 1
	xor r7, r7, r18
	sub r6, r0, r6
	and r7, r7, r6
	xor r18, r18, r7
	xor r4, r4, r5
	and r4, r4, r6
	xor r4, r5, r4
	blt r18, r4, .LBB161_7
	jal r0, .LBB161_28
.LBB161_16:
	lui r7, %hi(.L.str.63)
	addi r7, r7, %lo(.L.str.63)
	addi r3, r0, 8
	addi r4, r0, 1000
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB161_30
.LBB161_17:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB161_18:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB161_18
	jal r0, .LBB161_30
.LBB161_19:
	lui r3, %hi(.L.str.65)
	addi r3, r3, %lo(.L.str.65)
	lui r4, %hi(.L.str.64)
	addi r4, r4, %lo(.L.str.64)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r7, r3, r1
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB161_30
.LBB161_20:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB161_21:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB161_21
	jal r0, .LBB161_30
.LBB161_22:
	lui r13, %hi(onkey_s)
	stw r13+%lo(onkey_s), r17
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r15
	addi r3, r11, 208
	addi r6, r11, 88
	lui r7, %hi(.L.str.66)
	addi r7, r7, %lo(.L.str.66)
	addi r4, r0, 52
	add r5, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB161_25
.LBB161_23:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB161_24:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB161_24
.LBB161_25:
	stw r13+%lo(onkey_s), r0
	jal r0, .LBB161_30
.LBB161_26:
	add r3, r16, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
	ldw r1, r16+4
	addi r18, r1, -1
	jal r0, .LBB161_29
.LBB161_27:
	add r18, r0, r0
.LBB161_28:
	add r3, r16, r0
	add r4, r18, r0
	add r5, r17, r0
	add r6, r15, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
.LBB161_29:
	stw r11+184, r18
	stw r11+188, r19
.LBB161_30:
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
.Lfunc_end161:
	.size	pli_write, .Lfunc_end161-pli_write
                                        # -- End function
	.p2align	2                               # -- Begin function rec_add
	.type	rec_add,@function
rec_add:                                # @rec_add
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
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r16, r4, r0
	add r11, r3, r0
	ldw r5, r3+4
	ldw r3, r3+8
	ldw r1, r11+0
	bne r5, r3, .LBB162_3
.LBB162_1:
	addi r3, r0, 0
	seq r3, r5, r3
	slli r4, r5, 1
	sub r3, r0, r3
	xori r5, r4, 16
	and r3, r5, r3
	xor r3, r4, r3
	stw r11+8, r3
	slli r4, r3, 4
	add r3, r1, r0
	jal r31, realloc
	stw r11+0, r1
	beq r1, r0, .LBB162_8
.LBB162_2:
	ldw r5, r11+4
.LBB162_3:
	slli r17, r16, 4
	add r4, r1, r17
	addi r3, r4, 16
	sub r1, r5, r16
	slli r5, r1, 4
	jal r31, memmove
	ldw r1, r11+0
	add r16, r1, r17
	stw r16+4, r14
	stw r16+0, r0
	beq r15, r0, .LBB162_6
.LBB162_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB162_8
.LBB162_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB162_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB162_8
.LBB162_7:
	add r3, r1, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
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
.LBB162_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.71)
	addi r4, r4, %lo(.L.str.71)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end162:
	.size	rec_add, .Lfunc_end162-rec_add
                                        # -- End function
	.globl	pli_rewrite                     # -- Begin function pli_rewrite
	.p2align	2
	.type	pli_rewrite,@function
pli_rewrite:                            # @pli_rewrite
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
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r10
	ldbu r1, r3+80
	andi r1, r1, 16
	bne r1, r0, .LBB163_4
.LBB163_1:
	lui r7, %hi(.L.str.67)
	addi r7, r7, %lo(.L.str.67)
	addi r3, r0, 8
	addi r4, r0, 1007
	add r5, r10, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB163_32
.LBB163_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB163_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB163_3
	jal r0, .LBB163_32
.LBB163_4:
	add r11, r5, r0
	beq r9, r0, .LBB163_20
.LBB163_5:
	ldw r1, r3+180
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB163_16
.LBB163_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB163_7:
	add r5, r13, lr
	srli r5, r5, 1
	slli r14, r5, 4
	add r16, r1, r14
	ldw r14, r16+4
	xor r15, r14, r8
	sgt r17, r14, r8
	sub r17, r0, r17
	and r15, r15, r17
	xor r15, r8, r15
	blt r15, r9, .LBB163_23
.LBB163_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB163_9:
	add r18, r12, r0
	blt r17, r14, .LBB163_12
.LBB163_10:
	add r19, r12, r0
	blt r17, r8, .LBB163_13
.LBB163_11:
	beq r18, r19, .LBB163_14
	jal r0, .LBB163_15
.LBB163_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB163_11
.LBB163_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB163_15
.LBB163_14:
	addi r17, r17, 1
	bne r15, r17, .LBB163_9
	jal r0, .LBB163_23
.LBB163_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB163_7
.LBB163_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	addi r1, r3, 208
	addi r6, r3, 88
	lui r7, %hi(.L.str.57)
	addi r7, r7, %lo(.L.str.57)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r10, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB163_19
.LBB163_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB163_18:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB163_18
.LBB163_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB163_32
.LBB163_20:
	ldw r5, r3+184
	blt r5, r0, .LBB163_26
.LBB163_21:
	ldw r1, r3+180
	ldw r7, r1+4
	bge r5, r7, .LBB163_26
.LBB163_22:
	ldw r1, r1+0
.LBB163_23:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB163_29
.LBB163_24:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB163_33
.LBB163_25:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB163_31
.LBB163_26:
	lui r7, %hi(.L.str.68)
	addi r7, r7, %lo(.L.str.68)
	addi r3, r0, 8
	addi r4, r0, 1007
	add r5, r10, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB163_32
.LBB163_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB163_28:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB163_28
	jal r0, .LBB163_32
.LBB163_29:
	ldw r4, r3+192
	beq r4, r0, .LBB163_31
.LBB163_30:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB163_31:
	addi r1, r0, 1
	stw r3+188, r1
.LBB163_32:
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
.LBB163_33:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.44)
	addi r4, r4, %lo(.L.str.44)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end163:
	.size	pli_rewrite, .Lfunc_end163-pli_rewrite
                                        # -- End function
	.globl	pli_delete                      # -- Begin function pli_delete
	.p2align	2
	.type	pli_delete,@function
pli_delete:                             # @pli_delete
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
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r7
	ldbu r1, r3+80
	andi r1, r1, 16
	bne r1, r0, .LBB164_4
.LBB164_1:
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r7, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB164_30
.LBB164_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB164_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB164_3
	jal r0, .LBB164_30
.LBB164_4:
	ldw r11, r3+180
	beq r6, r0, .LBB164_21
.LBB164_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB164_16
.LBB164_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB164_7:
	add r1, lr, r8
	srli r12, r1, 1
	slli r1, r12, 4
	add r13, r9, r1
	ldw r1, r13+0
	ldw r13, r13+4
	xor r14, r13, r5
	sgt r15, r13, r5
	sub r15, r0, r15
	and r14, r14, r15
	xor r14, r5, r14
	blt r14, r6, .LBB164_20
.LBB164_8:
	add r15, r0, r0
.LBB164_9:
	add r16, r10, r0
	bge r15, r13, .LBB164_12
.LBB164_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB164_13
.LBB164_11:
	beq r16, r17, .LBB164_14
	jal r0, .LBB164_15
.LBB164_12:
	add r17, r10, r0
	bge r15, r5, .LBB164_11
.LBB164_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB164_15
.LBB164_14:
	addi r15, r15, 1
	bne r14, r15, .LBB164_9
	jal r0, .LBB164_20
.LBB164_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB164_7
.LBB164_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	addi r1, r3, 208
	addi r6, r3, 88
	lui r8, %hi(.L.str.57)
	addi r8, r8, %lo(.L.str.57)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r7, r0
	add r7, r8, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB164_19
.LBB164_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB164_18:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB164_18
.LBB164_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB164_30
.LBB164_20:
	add r13, r3, r0
	jal r0, .LBB164_24
.LBB164_21:
	ldw r12, r3+184
	blt r12, r0, .LBB164_27
.LBB164_22:
	ldw r1, r11+4
	bge r12, r1, .LBB164_27
.LBB164_23:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB164_24:
	add r3, r1, r0
	jal r31, free
	ldw r1, r11+0
	slli r14, r12, 4
	add r1, r1, r14
	ldw r3, r1+8
	jal r31, free
	ldw r1, r11+0
	add r3, r1, r14
	addi r4, r3, 16
	ldw r1, r11+4
	addi r5, r0, -1
	xor r5, r12, r5
	add r1, r1, r5
	slli r5, r1, 4
	jal r31, memmove
	ldw r1, r11+4
	addi r1, r1, -1
	stw r11+4, r1
	ldw r1, r13+184
	blt r1, r12, .LBB164_26
.LBB164_25:
	addi r1, r1, -1
	stw r13+184, r1
.LBB164_26:
	addi r1, r0, 1
	stw r13+188, r1
	jal r0, .LBB164_30
.LBB164_27:
	lui r1, %hi(.L.str.70)
	addi r1, r1, %lo(.L.str.70)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r7, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB164_30
.LBB164_28:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB164_29:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB164_29
.LBB164_30:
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
.Lfunc_end164:
	.size	pli_delete, .Lfunc_end164-pli_delete
                                        # -- End function
	.globl	pli_onkey                       # -- Begin function pli_onkey
	.p2align	2
	.type	pli_onkey,@function
pli_onkey:                              # @pli_onkey
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	addi r4, r0, 1
	blt r5, r4, .LBB165_6
.LBB165_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB165_2:
	ldw r7, r4+-36
	beq r7, r6, .LBB165_4
.LBB165_3:
	addi r4, r4, -48
	addi r5, r5, -1
	bge r5, r6, .LBB165_2
	jal r0, .LBB165_6
.LBB165_4:
	ldw r5, r4+0
	beq r5, r0, .LBB165_6
.LBB165_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB165_7
.LBB165_6:
	add r4, r0, r0
.LBB165_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end165:
	.size	pli_onkey, .Lfunc_end165-pli_onkey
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
	add r11, r4, r0
	add r12, r3, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB166_3
.LBB166_1:
	lui r4, %hi(.L.str.77)
	addi r4, r4, %lo(.L.str.77)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB166_3
.LBB166_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB166_4
.LBB166_3:
	add r3, r12, r0
.LBB166_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB166_6
.LBB166_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.75)
	addi r4, r4, %lo(.L.str.75)
	lui r5, %hi(.L.str.76)
	addi r5, r5, %lo(.L.str.76)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB166_7
.LBB166_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.73)
	addi r5, r5, %lo(.L.str.73)
	lui r6, %hi(.L.str.74)
	addi r6, r6, %lo(.L.str.74)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.72)
	addi r5, r5, %lo(.L.str.72)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB166_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end166:
	.size	open_dataset, .Lfunc_end166-open_dataset
                                        # -- End function
	.p2align	2                               # -- Begin function card_load
	.type	card_load,@function
card_load:                              # @card_load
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
	add r12, r3, r0
	ldw r13, r3+84
	addi r14, r0, 128
	add r3, r14, r0
	jal r31, malloc
	beq r1, r0, .LBB167_18
.LBB167_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB167_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB167_17
.LBB167_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB167_6
.LBB167_4:
	add r17, r15, r0
.LBB167_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB167_6:
	beq r16, r18, .LBB167_10
.LBB167_7:
	beq r16, r23, .LBB167_10
.LBB167_8:
	addi r25, r24, 1
	blt r25, r14, .LBB167_4
.LBB167_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB167_5
	jal r0, .LBB167_16
.LBB167_10:
	beq r24, r0, .LBB167_12
.LBB167_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB167_13
	jal r0, .LBB167_15
.LBB167_12:
	add r8, r0, r0
.LBB167_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB167_13
.LBB167_14:
	add r8, r20, r0
.LBB167_15:
	ldw r3, r12+180
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB167_2
	jal r0, .LBB167_17
.LBB167_16:
	add r11, r0, r0
.LBB167_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB167_19
.LBB167_18:
	add r11, r0, r0
.LBB167_19:
	add r1, r11, r0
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
.Lfunc_end167:
	.size	card_load, .Lfunc_end167-card_load
                                        # -- End function
	.p2align	2                               # -- Begin function rec_load
	.type	rec_load,@function
rec_load:                               # @rec_load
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
	add r12, r3, r0
	ldw r13, r3+84
	ldw r1, r3+80
	andi r19, r1, 256
	addi r11, r0, 1
	addi r20, r0, -1
.LBB168_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB168_7
.LBB168_2:
	beq r16, r20, .LBB168_21
.LBB168_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_21
.LBB168_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_21
.LBB168_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_21
.LBB168_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB168_15
.LBB168_7:
	beq r16, r20, .LBB168_21
.LBB168_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_21
.LBB168_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB168_18
.LBB168_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB168_18
.LBB168_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_18
.LBB168_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_18
.LBB168_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_18
.LBB168_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB168_18
.LBB168_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB168_19
.LBB168_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB168_19
.LBB168_17:
	ldw r3, r12+180
	ldw r4, r3+4
	add r5, r14, r0
	add r6, r15, r0
	add r7, r16, r0
	add r8, r17, r0
	jal r31, rec_add
	add r3, r14, r0
	jal r31, free
	add r3, r16, r0
	jal r31, free
	jal r0, .LBB168_1
.LBB168_18:
	add r16, r14, r0
	jal r0, .LBB168_20
.LBB168_19:
	add r3, r14, r0
	jal r31, free
.LBB168_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB168_21:
	add r1, r11, r0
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
.Lfunc_end168:
	.size	rec_load, .Lfunc_end168-rec_load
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
	blt r14, r15, .LBB169_38
.LBB169_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB169_3
.LBB169_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB169_34
.LBB169_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB169_6
.LBB169_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB169_4
.LBB169_5:
	ldw r1, sp+124
	jal r0, .LBB169_7
.LBB169_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB169_15
.LBB169_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB169_12
.LBB169_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB169_11
.LBB169_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB169_8
.LBB169_10:
	addi r1, r3, 1
	jal r0, .LBB169_14
.LBB169_11:
	addi r1, r1, 1
	jal r0, .LBB169_15
.LBB169_12:
	add r1, r3, r0
	bne r3, r0, .LBB169_15
.LBB169_13:
	add r1, r0, r0
.LBB169_14:
	stw sp+120, r0
.LBB169_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB169_18
.LBB169_16:
	stw sp+28, r0
.LBB169_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB169_18:
	bne r1, r23, .LBB169_22
.LBB169_19:
	add r3, r24, r0
	blt r23, r15, .LBB169_24
.LBB169_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB169_23
.LBB169_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB169_20
	jal r0, .LBB169_24
.LBB169_22:
	bge r1, r23, .LBB169_24
	jal r0, .LBB169_2
.LBB169_23:
	bltu r4, r5, .LBB169_2
.LBB169_24:
	blt r1, r15, .LBB169_33
.LBB169_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB169_28
.LBB169_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB169_27:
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
	beq r1, r3, .LBB169_30
.LBB169_28:
	blt r3, r23, .LBB169_26
.LBB169_29:
	add r5, r0, r0
	jal r0, .LBB169_27
.LBB169_30:
	stw sp+32, r1
.LBB169_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB169_17
.LBB169_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB169_31
	jal r0, .LBB169_16
.LBB169_33:
	stw sp+32, r1
	bne r1, r0, .LBB169_17
	jal r0, .LBB169_16
.LBB169_34:
	ldw r14, r12+4
	blt r14, r15, .LBB169_38
.LBB169_35:
	addi r1, r12, 11
.LBB169_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB169_40
.LBB169_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB169_36
	jal r0, .LBB169_39
.LBB169_38:
	bne r14, r0, .LBB169_40
.LBB169_39:
	stw r12+0, r0
.LBB169_40:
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
.Lfunc_end169:
	.size	mag_divmod, .Lfunc_end169-mag_divmod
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
	blt r1, r3, .LBB170_2
.LBB170_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB170_2:
	addi r1, r0, 15
	blt r16, r1, .LBB170_8
.LBB170_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB170_4:
	ldw r1, r3+0
	beq r1, r0, .LBB170_8
.LBB170_5:
	addi r4, r1, 204
	addi r3, r1, 212
	bgtu r4, r16, .LBB170_4
.LBB170_6:
	bleu r3, r16, .LBB170_4
.LBB170_7:
	sub r4, r16, r4
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 88
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB170_13
	jal r0, .LBB170_14
.LBB170_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB170_11
.LBB170_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB170_11
.LBB170_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	jal r0, .LBB170_12
.LBB170_11:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.93)
	addi r4, r4, %lo(.L.str.93)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
.LBB170_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB170_14
.LBB170_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	add r5, r11, r0
	jal r31, fprintf
.LBB170_14:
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
.Lfunc_end170:
	.size	comment, .Lfunc_end170-comment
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
	ble r5, r7, .LBB171_2
.LBB171_1:
	addi r1, r0, 1
	jal r0, .LBB171_3
.LBB171_2:
	addi r1, lr, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r8, r0, 0
	sne r1, r1, r8
.LBB171_3:
	addi r8, lr, 1040
	add r8, r3, r8
	ldw r8, r8+0
	beq r8, r0, .LBB171_113
.LBB171_4:
	addi r8, lr, 1024
	add r8, r3, r8
	ldw r14, r8+0
	addi r11, r0, 1
	blt r14, r11, .LBB171_120
.LBB171_5:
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
	jal r0, .LBB171_9
.LBB171_6:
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
.LBB171_7:
	addi r22, r22, 1
.LBB171_8:
	ldw r14, r8+0
	addi r20, r20, -1
	addi r16, r16, 136
	addi r17, r17, 136
	bge r23, r14, .LBB171_120
.LBB171_9:
	add r27, r23, r0
	mul lr, r23, r18
	add r26, r3, lr
	ldbu fp, r26+0
	addi r15, fp, -36
	addi r23, r23, 1
	bgtu r15, r19, .LBB171_48
.LBB171_10:
	slli lr, r15, 2
	lui r13, %hi(.LJTI171_0)
	addi r13, r13, %lo(.LJTI171_0)
	add r13, r13, lr
	ldw r13, r13+0
	jalr r0, r13, 0
.LBB171_11:
	add r25, r3, r0
	add r28, r14, r0
	add r13, r0, r0
.LBB171_12:
	ldbu r12, r25+0
	seq r12, r12, fp
	add r13, r13, r12
	addi r28, r28, -1
	addi r25, r25, 136
	bne r28, r0, .LBB171_12
.LBB171_13:
	addi r25, r0, 1
	bne r13, r25, .LBB171_18
.LBB171_14:
	addi r13, r0, 36
	addi lr, r0, 44
	bgt fp, lr, .LBB171_25
.LBB171_15:
	addi lr, r0, 40
	beq fp, lr, .LBB171_32
.LBB171_16:
	addi r12, r0, 43
	add lr, r13, r0
	bne fp, r12, .LBB171_33
.LBB171_17:
	ldw lr, sp+28
	jal r0, .LBB171_33
.LBB171_18:
	addi r12, r0, 47
	bgtu r15, r12, .LBB171_48
.LBB171_19:
	lui r12, %hi(.LJTI171_1)
	addi r12, r12, %lo(.LJTI171_1)
	add r12, r12, lr
	ldw r12, r12+0
	jalr r0, r12, 0
.LBB171_20:
	add r13, r27, r0
	add r28, r3, r0
	beq r27, r0, .LBB171_23
.LBB171_21:
	ldbu r12, r28+0
	beq r12, fp, .LBB171_34
.LBB171_22:
	addi r28, r28, 136
	addi r13, r13, -1
	bne r13, r0, .LBB171_21
.LBB171_23:
	addi r9, r22, 1
	add lr, r6, r22
	addi r12, r0, 32
	stb lr+0, r12
	add r22, r9, r0
	add r9, r25, r0
	add r21, fp, r0
	jal r0, .LBB171_8
.LBB171_24:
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
	jal r0, .LBB171_95
.LBB171_25:
	addi r12, r0, 45
	ldw lr, sp+36
	beq fp, r12, .LBB171_33
.LBB171_26:
	addi r12, r0, 83
	add lr, r13, r0
	bne fp, r12, .LBB171_33
.LBB171_27:
	ldw lr, sp+24
	jal r0, .LBB171_33
.LBB171_28:
	addi r26, r24, 1
	add r24, r4, r24
	beq r9, r0, .LBB171_80
.LBB171_29:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB171_80
.LBB171_30:
	slli r9, r9, 2
	lui lr, %hi(.LJTI171_5)
	addi lr, lr, %lo(.LJTI171_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB171_31:
	ldw r9, sp+32
	jal r0, .LBB171_79
.LBB171_32:
	ldw lr, sp+32
.LBB171_33:
	addi r12, r22, 1
	add r13, r6, r22
	stb r13+0, lr
	add r22, r12, r0
	jal r0, .LBB171_8
.LBB171_34:
	addi r12, r0, 50
	bgtu r15, r12, .LBB171_48
.LBB171_35:
	lui r12, %hi(.LJTI171_2)
	addi r12, r12, %lo(.LJTI171_2)
	add lr, r12, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB171_36:
	add r26, r4, r24
	ldbu lr, r26+0
	beq r9, r0, .LBB171_93
.LBB171_37:
	andi r9, lr, 255
	addi lr, r0, 48
	bne r9, lr, .LBB171_69
.LBB171_38:
	addi r9, r0, 1
	addi lr, r0, 32
	jal r0, .LBB171_94
.LBB171_39:
	bge r23, r14, .LBB171_59
.LBB171_40:
	add lr, r14, r20
	add r25, r16, r0
	add r15, r0, r0
.LBB171_41:
	ldbu r12, r25+0
	addi r13, r0, 62
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xor r15, r15, r12
	addi lr, lr, -1
	addi r25, r25, 136
	bne lr, r0, .LBB171_41
.LBB171_42:
	beq r15, r0, .LBB171_59
.LBB171_43:
	ldw r7, r26+132
	addi r21, r0, 60
	addi r9, r0, 1
	blt r7, r9, .LBB171_47
.LBB171_44:
	add r7, r6, r22
	add lr, r0, r0
.LBB171_45:
	add r12, r7, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r26+132
	blt lr, r12, .LBB171_45
.LBB171_46:
	add r22, r22, lr
.LBB171_47:
	add r7, r27, r0
	jal r0, .LBB171_8
.LBB171_48:
	addi lr, fp, -67
	andi lr, lr, 255
	addi r13, r0, 1
	bgtu lr, r13, .LBB171_65
.LBB171_49:
	add lr, r6, r22
	blt r5, r13, .LBB171_72
.LBB171_50:
	addi r12, r0, 32
	stb lr+0, r12
	jal r0, .LBB171_75
.LBB171_51:
	beq r9, r0, .LBB171_107
.LBB171_52:
	ldw r9, sp+20
	ldw r9, r9+0
	ble r9, r24, .LBB171_68
.LBB171_53:
	sub r9, r9, r24
	add lr, r4, r24
	add r15, r0, r0
.LBB171_54:
	ldbu r12, lr+0
	addi r13, r0, 48
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xori r15, r12, 1
	addi r9, r9, -1
	addi lr, lr, 1
	bne r9, r0, .LBB171_54
.LBB171_55:
	beq r15, r0, .LBB171_68
.LBB171_56:
	andi lr, r21, 255
	add r9, r0, r0
	addi lr, lr, -36
	addi r12, r0, 47
	bgtu lr, r12, .LBB171_108
.LBB171_57:
	slli lr, lr, 2
	lui r12, %hi(.LJTI171_3)
	addi r12, r12, %lo(.LJTI171_3)
	add lr, r12, lr
	ldw r12, lr+0
	add lr, r21, r0
	jalr r0, r12, 0
.LBB171_58:
	ldw lr, sp+32
	jal r0, .LBB171_106
.LBB171_59:
	ldw lr, r26+132
	addi r12, r0, 1
	blt lr, r12, .LBB171_8
.LBB171_60:
	add lr, r6, r22
	add r15, r0, r0
	jal r0, .LBB171_63
.LBB171_61:
	addi r13, r0, 32
.LBB171_62:
	add r12, lr, r15
	stb r12+0, r13
	addi r15, r15, 1
	ldw r12, r26+132
	bge r15, r12, .LBB171_67
.LBB171_63:
	bne r9, r0, .LBB171_61
.LBB171_64:
	add r12, r17, r15
	ldbu r13, r12+0
	jal r0, .LBB171_62
.LBB171_65:
	addi lr, r0, 41
	bne fp, lr, .LBB171_8
.LBB171_66:
	addi lr, r22, 1
	add r12, r6, r22
	ldw r13, sp+16
	stb r12+0, r13
	add r22, lr, r0
	jal r0, .LBB171_8
.LBB171_67:
	add r22, r22, r15
	jal r0, .LBB171_8
.LBB171_68:
	add r9, r11, r0
	jal r0, .LBB171_108
.LBB171_69:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB171_92
.LBB171_70:
	slli r9, r9, 2
	lui lr, %hi(.LJTI171_4)
	addi lr, lr, %lo(.LJTI171_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB171_71:
	ldw r9, sp+32
	jal r0, .LBB171_91
.LBB171_72:
	addi r13, r0, 67
	bne fp, r13, .LBB171_74
.LBB171_73:
	stb lr+0, r13
	addi r12, r0, 82
	jal r0, .LBB171_75
.LBB171_74:
	addi r12, r0, 68
	stb lr+0, r12
	addi r12, r0, 66
.LBB171_75:
	stb lr+1, r12
	addi r22, r22, 2
	jal r0, .LBB171_8
.LBB171_76:
	ldw r9, sp+28
	jal r0, .LBB171_79
.LBB171_77:
	ldw r9, sp+24
	jal r0, .LBB171_79
.LBB171_78:
	ldw r9, sp+36
.LBB171_79:
	add lr, r6, r22
	stb lr+-1, r9
.LBB171_80:
	ldbu r9, r24+0
	addi lr, r22, 1
	add r13, r6, r22
	stb r13+0, r9
	add r24, r26, r0
	add r22, lr, r0
	add r9, r0, r0
	jal r0, .LBB171_8
.LBB171_81:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	blt r9, r11, .LBB171_80
.LBB171_82:
	add r9, r6, r22
	add r13, r0, r0
.LBB171_83:
	add r14, r9, r13
	addi r15, r0, 32
	stb r14+0, r15
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB171_83
.LBB171_84:
	blt r14, r11, .LBB171_80
.LBB171_85:
	addi r13, lr, 1
	add r14, r0, r0
.LBB171_86:
	add r15, r13, r14
	ldbu r15, r15+0
	add r25, r9, r14
	stb r25+0, r15
	addi r14, r14, 1
	ldw r15, lr+132
	blt r14, r15, .LBB171_86
.LBB171_87:
	add r22, r22, r14
	jal r0, .LBB171_80
.LBB171_88:
	ldw r9, sp+28
	jal r0, .LBB171_91
.LBB171_89:
	ldw r9, sp+24
	jal r0, .LBB171_91
.LBB171_90:
	ldw r9, sp+36
.LBB171_91:
	add lr, r6, r22
	stb lr+-1, r9
.LBB171_92:
	ldbu lr, r26+0
.LBB171_93:
	add r9, r0, r0
.LBB171_94:
	add r12, r6, r22
	stb r12+0, lr
.LBB171_95:
	addi r24, r24, 1
	jal r0, .LBB171_7
.LBB171_96:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	addi r15, r0, 1
	blt r9, r15, .LBB171_92
.LBB171_97:
	add r9, r6, r22
	add r13, r0, r0
.LBB171_98:
	add r12, r9, r13
	addi r14, r0, 32
	stb r12+0, r14
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB171_98
.LBB171_99:
	blt r14, r15, .LBB171_92
.LBB171_100:
	addi r13, lr, 1
	add r14, r0, r0
.LBB171_101:
	add r12, r13, r14
	ldbu r12, r12+0
	add r15, r9, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, lr+132
	blt r14, r12, .LBB171_101
.LBB171_102:
	add r22, r22, r14
	jal r0, .LBB171_92
.LBB171_103:
	ldw lr, sp+28
	jal r0, .LBB171_106
.LBB171_104:
	ldw lr, sp+24
	jal r0, .LBB171_106
.LBB171_105:
	ldw lr, sp+36
.LBB171_106:
	add r9, r6, r22
	stb r9+-1, lr
.LBB171_107:
	add r9, r0, r0
.LBB171_108:
	andi lr, r21, 255
	sgtu r12, lr, r11
	sub r12, r0, r12
	xori lr, lr, 1
	and lr, lr, r12
	xori r21, lr, 1
	jal r0, .LBB171_8
.LBB171_109:
	mul r9, r7, r18
	add r9, r3, r9
	ldw lr, r9+132
	sub r22, r22, lr
	addi r12, r0, 1
	blt lr, r12, .LBB171_107
.LBB171_110:
	addi lr, r9, 1
	add r13, r6, r22
	add r14, r0, r0
.LBB171_111:
	add r12, lr, r14
	ldbu r12, r12+0
	add r15, r13, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, r9+132
	blt r14, r12, .LBB171_111
.LBB171_112:
	add r22, r22, r14
	jal r0, .LBB171_107
.LBB171_113:
	addi r8, lr, 1028
	add r8, r3, r8
	ldw r9, r8+0
	addi r8, r0, 1
	blt r9, r8, .LBB171_117
.LBB171_114:
	addi r10, r0, 48
	add r12, r4, r0
	add r11, r8, r0
.LBB171_115:
	ldbu r13, r12+0
	seq r13, r13, r10
	sub r13, r0, r13
	and r11, r11, r13
	addi r9, r9, -1
	addi r12, r12, 1
	bne r9, r0, .LBB171_115
.LBB171_116:
	beq r11, r0, .LBB171_4
.LBB171_117:
	addi r4, lr, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r8, .LBB171_120
.LBB171_118:
	addi r5, lr, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB171_119:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB171_119
.LBB171_120:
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
.Lfunc_end171:
	.size	pic_edit, .Lfunc_end171-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI171_0,@object
.LJTI171_0:
	.word	.LBB171_11
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_11
	.word	.LBB171_48
	.word	.LBB171_24
	.word	.LBB171_11
	.word	.LBB171_6
	.word	.LBB171_11
	.word	.LBB171_6
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_28
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_39
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_11
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_51
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_24
	.size	.LJTI171_0, 220
	.type	.LJTI171_1,@object
.LJTI171_1:
	.word	.LBB171_20
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_20
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_20
	.word	.LBB171_6
	.word	.LBB171_20
	.word	.LBB171_6
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_39
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_20
	.size	.LJTI171_1, 192
	.type	.LJTI171_2,@object
.LJTI171_2:
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_6
	.word	.LBB171_36
	.word	.LBB171_6
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_39
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_6
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_36
	.word	.LBB171_48
	.word	.LBB171_48
	.word	.LBB171_51
	.size	.LJTI171_2, 204
	.type	.LJTI171_3,@object
.LJTI171_3:
	.word	.LBB171_106
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_58
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_103
	.word	.LBB171_108
	.word	.LBB171_105
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_109
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_108
	.word	.LBB171_104
	.size	.LJTI171_3, 192
	.type	.LJTI171_4,@object
.LJTI171_4:
	.word	.LBB171_91
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_71
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_88
	.word	.LBB171_92
	.word	.LBB171_90
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_96
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_92
	.word	.LBB171_89
	.size	.LJTI171_4, 192
	.type	.LJTI171_5,@object
.LJTI171_5:
	.word	.LBB171_79
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_31
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_76
	.word	.LBB171_80
	.word	.LBB171_78
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_81
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_80
	.word	.LBB171_77
	.size	.LJTI171_5, 192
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
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.zero	8
	.zero	8
	.word	0
	.size	pli_sysprint, 216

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

	.type	gd_raw,@object                  # @gd_raw
	.local	gd_raw
	.comm	gd_raw,4,4
	.type	gd_rlen,@object                 # @gd_rlen
	.local	gd_rlen
	.comm	gd_rlen,4,4
	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"GET STRING DATA: a name not in the data list"
	.size	.L.str.8, 45

	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
	.type	gd_nsub,@object                 # @gd_nsub
	.local	gd_nsub
	.comm	gd_nsub,4,4
	.type	gd_name,@object                 # @gd_name
	.local	gd_name
	.comm	gd_name,300,4
	.type	gd_subs,@object                 # @gd_subs
	.local	gd_subs
	.comm	gd_subs,64,4
	.type	sfile_in,@object                # @sfile_in
	.local	sfile_in
	.comm	sfile_in,216,4
	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.9, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,216,4
	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"%s"
	.size	.L.str.10, 3

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"%s%d"
	.size	.L.str.11, 5

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	","
	.size	.L.str.12, 2

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"("
	.size	.L.str.13, 2

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"a decimal result past its precision"
	.size	.L.str.14, 36

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"%.*f"
	.size	.L.str.15, 5

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"%.20e"
	.size	.L.str.16, 6

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"SQRT of a negative value"
	.size	.L.str.17, 25

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"LOG of a value not positive"
	.size	.L.str.18, 28

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.19, 29

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.20, 30

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.21, 21

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.22, 21

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.23, 22

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"ATAN(0,0)"
	.size	.L.str.24, 10

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"ATAND(0,0)"
	.size	.L.str.25, 11

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.26, 56

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"zero to a negative power (G 9.4.2.15)"
	.size	.L.str.27, 38

	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"%.*e"
	.size	.L.str.28, 5

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"COPY with a negative count"
	.size	.L.str.29, 27

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.30, 29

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
	.word	500                             # 0x1f4
	.word	520                             # 0x208
	.word	350                             # 0x15e
	.word	150                             # 0x96
	.size	pli_signal.codes, 60

	.type	pli_signal.iocodes,@object      # @pli_signal.iocodes
	.section	.rodata.cst32,"aM",@progbits,32
	.p2align	2, 0x0
pli_signal.iocodes:
	.word	70                              # 0x46
	.word	90                              # 0x5a
	.word	80                              # 0x50
	.word	40                              # 0x28
	.word	50                              # 0x32
	.word	20                              # 0x14
	.word	91                              # 0x5b
	.word	10                              # 0xa
	.size	pli_signal.iocodes, 32

	.type	.L.str.31,@object               # @.str.31
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.31:
	.asciz	"SUBSTR outside its string"
	.size	.L.str.31, 26

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.32, 52

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"SYSPRINT"
	.size	.L.str.33, 9

	.type	pli_sysin,@object               # @pli_sysin
	.bss
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	216
	.size	pli_sysin, 216

	.type	.L.str.34,@object               # @.str.34
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.34:
	.asciz	"SYSIN"
	.size	.L.str.34, 6

	.type	finishing,@object               # @finishing
	.local	finishing
	.comm	finishing,1,4
	.type	pli_rc,@object                  # @pli_rc
	.local	pli_rc
	.comm	pli_rc,4,4
	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.35, 24

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"FREE of the null pointer"
	.size	.L.str.36, 25

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"ALLOCATE: more storage than there can be"
	.size	.L.str.37, 41

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"ALLOCATE: an asterisk takes the current generation's extent, and there is none"
	.size	.L.str.38, 79

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"the area is full"
	.size	.L.str.39, 17

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.40, 41

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"the target area is too small"
	.size	.L.str.41, 29

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.42, 54

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.43, 44

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"pli: no storage\n"
	.size	.L.str.44, 17

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.45, 31

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.46, 66

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.47, 37

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.48, 45

	.type	pli_ein.vb,@object              # @pli_ein.vb
	.local	pli_ein.vb
	.comm	pli_ein.vb,4,4
	.type	pli_ein.vcap,@object            # @pli_ein.vcap
	.local	pli_ein.vcap
	.comm	pli_ein.vcap,4,4
	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"the L format is for a file"
	.size	.L.str.49, 27

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"an input format item needs its width"
	.size	.L.str.50, 37

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.51, 35

	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.52, 50

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.53, 41

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.54, 49

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.55, 46

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.56, 29

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"no record has the key"
	.size	.L.str.57, 22

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.58, 34

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.59, 40

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"the record is larger than the variable"
	.size	.L.str.60, 39

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.61, 55

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"no storage for READ SET"
	.size	.L.str.62, 24

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.63, 46

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.64, 28

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.65, 36

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"a record has the key already"
	.size	.L.str.66, 29

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.67, 38

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"REWRITE without a record read"
	.size	.L.str.68, 30

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.69, 37

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"DELETE without a record read"
	.size	.L.str.70, 29

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.71, 31

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"rb"
	.size	.L.str.72, 3

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"r+b"
	.size	.L.str.73, 4

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"wb"
	.size	.L.str.74, 3

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"r"
	.size	.L.str.75, 2

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"w"
	.size	.L.str.76, 2

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"DD_"
	.size	.L.str.77, 4

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.78, 35

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.79, 42

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.80, 41

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.81, 33

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.82, 17

	.type	gd_rcap,@object                 # @gd_rcap
	.local	gd_rcap
	.comm	gd_rcap,4,4
	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"pli: no storage for GET DATA\n"
	.size	.L.str.83, 30

	.type	gd_fcap,@object                 # @gd_fcap
	.local	gd_fcap
	.comm	gd_fcap,4,4
	.type	gd_field,@object                # @gd_field
	.local	gd_field
	.comm	gd_field,4,4
	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.84, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.85, 30

	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.86, 30

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"SNAP"
	.size	.L.str.87, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.88, 43

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"ON-unit returned normally"
	.size	.L.str.89, 26

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.90, 38

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.95
	.word	.L.str.96
	.word	.L.str.97
	.word	.L.str.98
	.word	.L.str.99
	.word	.L.str.100
	.word	.L.str.101
	.word	.L.str.102
	.size	io_names, 32

	.type	.L.str.91,@object               # @.str.91
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.91:
	.asciz	": %s"
	.size	.L.str.91, 5

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.92, 45

	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"?"
	.size	.L.str.93, 2

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.94, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.93
	.word	.L.str.103
	.word	.L.str.104
	.word	.L.str.105
	.word	.L.str.106
	.word	.L.str.107
	.word	.L.str.108
	.word	.L.str.109
	.word	.L.str.110
	.word	.L.str.111
	.word	.L.str.112
	.word	.L.str.93
	.word	.L.str.113
	.word	.L.str.114
	.word	.L.str.115
	.size	cond_names, 60

	.type	.L.str.95,@object               # @.str.95
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.95:
	.asciz	"ENDFILE"
	.size	.L.str.95, 8

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"ENDPAGE"
	.size	.L.str.96, 8

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.97, 14

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"TRANSMIT"
	.size	.L.str.98, 9

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"KEY"
	.size	.L.str.99, 4

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"RECORD"
	.size	.L.str.100, 7

	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"BEGINPAGE"
	.size	.L.str.101, 10

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"NAME"
	.size	.L.str.102, 5

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"CONVERSION"
	.size	.L.str.103, 11

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.104, 14

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"OVERFLOW"
	.size	.L.str.105, 9

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"SIZE"
	.size	.L.str.106, 5

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"UNDERFLOW"
	.size	.L.str.107, 10

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"ZERODIVIDE"
	.size	.L.str.108, 11

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"AREA"
	.size	.L.str.109, 5

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"ERROR"
	.size	.L.str.110, 6

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"FINISH"
	.size	.L.str.111, 7

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"STORAGE"
	.size	.L.str.112, 8

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"SUBSCRIPTRANGE"
	.size	.L.str.113, 15

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"STRINGRANGE"
	.size	.L.str.114, 12

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"STRINGSIZE"
	.size	.L.str.115, 11

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"condition raised"
	.size	.L.str.116, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"a character string that is not a number"
	.size	.L.str.117, 40

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.118, 60

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"%.17e"
	.size	.L.str.119, 6

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"0"
	.size	.L.str.120, 2

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.121, 39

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
