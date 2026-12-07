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
	addi r4, r0, 220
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
	ldw r5, r5+216
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+216, r4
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
	addi r3, r11, 210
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
	addi r14, r0, 52
.LBB2_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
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
	stw r12+184, r1
	beq r1, r0, .LBB3_44
.LBB3_35:
	add r4, r12, r0
	addi r1, r0, -1
	stw r12+188, r1
	stw r12+192, r19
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
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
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
	ldw r3, r11+192
	beq r3, r0, .LBB5_17
.LBB5_3:
	ldw r12, r11+84
	beq r12, r0, .LBB5_17
.LBB5_4:
	ldw r14, r11+184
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
	lui r4, %hi(.L.str.74)
	addi r4, r4, %lo(.L.str.74)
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
	lui r4, %hi(.L.str.71)
	addi r4, r4, %lo(.L.str.71)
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
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB5_17:
	ldw r1, r11+184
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
	ldw r1, r11+184
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+8
	jal r31, free
	addi r13, r13, 1
	ldw r1, r11+184
	ldw r3, r1+4
	addi r12, r12, 16
	blt r13, r3, .LBB5_20
.LBB5_21:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+184
	jal r31, free
	stw r11+184, r0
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
	stw r11+164, r0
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
	addi r3, r13, 210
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
	addi r17, r0, 52
.LBB7_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB7_4
.LBB7_5:
	ldw r1, r13+72
	bne r1, r0, .LBB7_9
.LBB7_6:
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
	ble r1, r14, .LBB7_9
.LBB7_7:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB7_8:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+44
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
	lui r3, %hi(.L.str.76)
	addi r3, r3, %lo(.L.str.76)
	lui r5, %hi(.L.str.77)
	addi r5, r5, %lo(.L.str.77)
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
	addi r14, r0, 52
.LBB7_12:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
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
	stw r11+164, r0
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end8:
	.size	pli_get_begin, .Lfunc_end8-pli_get_begin
                                        # -- End function
	.globl	pli_count                       # -- Begin function pli_count
	.p2align	2
	.type	pli_count,@function
pli_count:                              # @pli_count
# %bb.0:
	ldw r1, r3+164
	jalr r0, r31, 0
.Lfunc_end9:
	.size	pli_count, .Lfunc_end9-pli_count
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
	beq r1, r0, .LBB10_2
.LBB10_1:
	ldw r1, r11+20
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
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB10_5
.LBB10_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB10_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB10_4
.LBB10_5:
	ldw r1, r11+8
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_pageno, .Lfunc_end10-pli_pageno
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
	beq r1, r0, .LBB11_2
.LBB11_1:
	ldw r1, r11+20
	bne r1, r0, .LBB11_5
.LBB11_2:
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
	ble r1, r12, .LBB11_5
.LBB11_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB11_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB11_4
.LBB11_5:
	ldw r1, r11+4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end11:
	.size	pli_lineno, .Lfunc_end11-pli_lineno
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
.Lfunc_end12:
	.size	pli_fileopen, .Lfunc_end12-pli_fileopen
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
	beq r1, r0, .LBB13_2
.LBB13_1:
	ldw r1, r12+20
	bne r1, r0, .LBB13_5
.LBB13_2:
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
	ble r1, r13, .LBB13_5
.LBB13_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB13_4:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB13_4
.LBB13_5:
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
.Lfunc_end13:
	.size	pli_set_pageno, .Lfunc_end13-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	ldw r3, r1+%lo(io_cur)
	beq r3, r0, .LBB14_2
.LBB14_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB14_2:
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end14:
	.size	pli_io_end, .Lfunc_end14-pli_io_end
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
	jal r0, .LBB15_3
.LBB15_1:
	addi r12, r12, -1
.LBB15_2:
	ble r12, r0, .LBB15_6
.LBB15_3:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB15_1
.LBB15_4:
	bne r1, r14, .LBB15_2
.LBB15_5:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, end_of_data
.LBB15_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end15:
	.size	pli_get_skip, .Lfunc_end15-pli_get_skip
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
	beq r1, r3, .LBB16_8
.LBB16_1:
	addi r3, r0, 1
	stw r11+148, r3
	addi r3, r0, -2
	bne r1, r3, .LBB16_3
.LBB16_2:
	stw r11+144, r0
	jal r0, .LBB16_8
.LBB16_3:
	ldw r3, r11+140
	addi r3, r3, 1
	stw r11+140, r3
	ldw r3, r11+160
	beq r3, r0, .LBB16_8
.LBB16_4:
	lui r11, %hi(gd_rlen)
	ldw r4, r11+%lo(gd_rlen)
	addi r7, r4, 2
	lui r5, %hi(gd_rcap)
	ldw r6, r5+%lo(gd_rcap)
	lui r13, %hi(gd_raw)
	ldw r3, r13+%lo(gd_raw)
	blt r7, r6, .LBB16_7
.LBB16_5:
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
	beq r1, r0, .LBB16_9
.LBB16_6:
	add r3, r1, r0
	ldw r4, r11+%lo(gd_rlen)
	add r1, r12, r0
.LBB16_7:
	addi r5, r4, 1
	stw r11+%lo(gd_rlen), r5
	add r4, r3, r4
	stb r4+0, r1
	add r3, r3, r5
	stb r3+0, r0
.LBB16_8:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB16_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end16:
	.size	in_next, .Lfunc_end16-in_next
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
	ldw r1, r3+168
	lui r4, %hi(io_line)
	ldw r5, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB17_4
.LBB17_1:
	lui r7, %hi(.L.str.78)
	addi r7, r7, %lo(.L.str.78)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB17_7
.LBB17_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB17_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB17_3
	jal r0, .LBB17_7
.LBB17_4:
	addi r1, r3, 208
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
	ble r1, r11, .LBB17_7
.LBB17_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB17_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB17_6
.LBB17_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end17:
	.size	end_of_data, .Lfunc_end17-end_of_data
                                        # -- End function
	.globl	pli_get_item                    # -- Begin function pli_get_item
	.p2align	2
	.type	pli_get_item,@function
pli_get_item:                           # @pli_get_item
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
	stw sp+56, r20
	stw sp+52, r21
	stw sp+48, r22
	stw sp+44, r23
	stw sp+40, r24
	stw sp+36, r25
	stw sp+32, r26
	stw sp+28, r27
	stw sp+24, r28
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	addi r15, r0, 46
	lui r16, %hi(.LJTI18_0)
	addi r16, r16, %lo(.LJTI18_0)
	addi r14, r0, 1
	jal r0, .LBB18_2
.LBB18_1:
	add r3, r11, r0
	jal r31, in_next
.LBB18_2:
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB18_6
.LBB18_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB18_4:
	add r3, r11, r0
	jal r31, in_next
	ldw r1, r11+152
	bne r1, r0, .LBB18_21
.LBB18_5:
	stw r11+152, r14
	jal r0, .LBB18_2
.LBB18_6:
	addi r17, r0, 43
	addi r18, r0, -2
	addi r20, r0, -1
	addi r16, r0, 32
	lui r21, %hi(tokcap)
	lui r14, %hi(tokb)
	addi r22, r0, 0
	addi r23, r0, 59
	addi r19, r0, 44
	add r15, r0, r0
	jal r0, .LBB18_8
.LBB18_7:
	addi r24, r15, 1
	add r3, r3, r15
	stb r3+0, r1
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r24, r0
.LBB18_8:
	ble r1, r17, .LBB18_11
.LBB18_9:
	bne r1, r23, .LBB18_14
.LBB18_10:
	ldw r3, r11+156
	beq r3, r0, .LBB18_15
	jal r0, .LBB18_41
.LBB18_11:
	beq r1, r18, .LBB18_24
.LBB18_12:
	beq r1, r20, .LBB18_41
.LBB18_13:
	bne r1, r16, .LBB18_15
	jal r0, .LBB18_24
.LBB18_14:
	beq r1, r19, .LBB18_24
.LBB18_15:
	addi r5, r15, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r14+%lo(tokb)
	blt r5, r4, .LBB18_7
.LBB18_16:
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
	bne r3, r0, .LBB18_7
.LBB18_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.80)
	addi r4, r4, %lo(.L.str.80)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB18_18:
	ldw r1, r11+152
	beq r1, r0, .LBB18_23
.LBB18_19:
	ldw r1, r11+148
	beq r1, r0, .LBB18_23
.LBB18_20:
	stw r11+152, r0
.LBB18_21:
	stw r13+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r12+0, r1
	add r14, r0, r0
	ldw r1, r11+156
	bne r1, r0, .LBB18_45
	jal r0, .LBB18_44
.LBB18_22:
	add r3, r11, r0
	jal r31, in_next
	addi r16, r0, -2
	addi r17, r0, 39
	lui r19, %hi(tokcap)
	lui r18, %hi(tokb)
	addi r20, r0, 0
	addi r15, r0, -1
	add r21, r0, r0
	jal r0, .LBB18_29
.LBB18_23:
	add r3, r11, r0
	jal r31, end_of_data
	addi r14, r0, -1
	jal r0, .LBB18_45
.LBB18_24:
	stw r11+152, r0
	beq r1, r16, .LBB18_42
.LBB18_25:
	bne r1, r19, .LBB18_43
.LBB18_26:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB18_43
.LBB18_27:
	add r22, r17, r0
.LBB18_28:
	add r1, r1, r21
	stb r1+0, r22
	addi r21, r21, 1
.LBB18_29:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB18_29
.LBB18_30:
	beq r1, r17, .LBB18_34
.LBB18_31:
	beq r1, r15, .LBB18_37
.LBB18_32:
	add r22, r1, r0
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB18_28
.LBB18_33:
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
	bne r1, r0, .LBB18_28
	jal r0, .LBB18_17
.LBB18_34:
	add r3, r11, r0
	jal r31, in_peek
	add r3, r11, r0
	bne r1, r17, .LBB18_46
.LBB18_35:
	jal r31, in_next
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB18_27
.LBB18_36:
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
	add r22, r17, r0
	bne r1, r0, .LBB18_28
	jal r0, .LBB18_17
.LBB18_37:
	ldw r1, r18+%lo(tokb)
	add r1, r1, r21
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.79)
	addi r7, r7, %lo(.L.str.79)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB18_40
.LBB18_38:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB18_39:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB18_39
.LBB18_40:
	add r14, r15, r0
	jal r0, .LBB18_45
.LBB18_41:
	stw r11+152, r0
	jal r0, .LBB18_43
.LBB18_42:
	add r3, r11, r0
	jal r31, in_next
.LBB18_43:
	ldw r1, r14+%lo(tokb)
	add r3, r1, r15
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r15
	addi r14, r0, 3
	ldw r1, r11+156
	bne r1, r0, .LBB18_45
.LBB18_44:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB18_45:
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
	addi sp, sp, 96
	jalr r0, r31, 0
.LBB18_46:
	jal r31, in_peek
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB18_51
.LBB18_47:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB18_52
.LBB18_48:
	addi r3, r0, 49
	beq r1, r3, .LBB18_53
.LBB18_49:
	addi r3, r0, 50
	bne r1, r3, .LBB18_54
.LBB18_50:
	addi r22, r0, 2
	jal r0, .LBB18_55
.LBB18_51:
	add r17, r21, r0
	jal r0, .LBB18_72
.LBB18_52:
	addi r22, r0, 1
	jal r0, .LBB18_56
.LBB18_53:
	addi r22, r0, 1
	jal r0, .LBB18_55
.LBB18_54:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r22, r1, 4
.LBB18_55:
	add r3, r11, r0
	jal r31, in_next
.LBB18_56:
	slli r1, r21, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB18_17
.LBB18_57:
	add r15, r1, r0
	beq r21, r0, .LBB18_70
.LBB18_58:
	addi r23, r0, 1
	sll r24, r23, r22
	addi r25, r22, -1
	lui r16, %hi(.L.str.82)
	addi r16, r16, %lo(.L.str.82)
	addi r14, r0, -1
	add r26, r15, r0
	add r17, r0, r0
	add r27, r0, r0
.LBB18_59:
	add r28, r17, r0
	ldw r1, r18+%lo(tokb)
	add r1, r1, r27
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
	blt r1, r0, .LBB18_91
.LBB18_60:
	bge r1, r24, .LBB18_91
.LBB18_61:
	add r17, r28, r22
	add r3, r25, r0
	add r4, r26, r0
.LBB18_62:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r20
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r14, .LBB18_62
.LBB18_63:
	addi r27, r27, 1
	add r26, r26, r22
	bne r27, r21, .LBB18_59
.LBB18_64:
	blt r17, r23, .LBB18_70
.LBB18_65:
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	add r14, r22, r28
	add r16, r0, r0
	jal r0, .LBB18_67
.LBB18_66:
	addi r4, r16, 1
	add r5, r1, r16
	stb r5+0, r21
	add r16, r4, r0
	beq r14, r4, .LBB18_71
.LBB18_67:
	add r4, r15, r16
	ldbu r21, r4+0
	addi r4, r16, 2
	blt r4, r3, .LBB18_66
.LBB18_68:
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
	beq r1, r0, .LBB18_17
.LBB18_69:
	ldw r3, r19+%lo(tokcap)
	jal r0, .LBB18_66
.LBB18_70:
	add r17, r0, r0
.LBB18_71:
	add r3, r15, r0
	jal r31, free
	addi r14, r0, 2
.LBB18_72:
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	stw r11+152, r0
	addi r1, r0, 43
	bgt r15, r1, .LBB18_76
.LBB18_73:
	addi r1, r0, -1
	beq r15, r1, .LBB18_80
.LBB18_74:
	addi r1, r0, 32
	bne r15, r1, .LBB18_81
.LBB18_75:
	add r3, r11, r0
	jal r31, in_next
	jal r0, .LBB18_80
.LBB18_76:
	addi r1, r0, 59
	beq r15, r1, .LBB18_79
.LBB18_77:
	addi r1, r0, 44
	bne r15, r1, .LBB18_81
.LBB18_78:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB18_80
.LBB18_79:
	ldw r1, r11+156
	beq r1, r0, .LBB18_81
.LBB18_80:
	ldw r1, r18+%lo(tokb)
	add r3, r1, r17
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r17
	ldw r1, r11+156
	bne r1, r0, .LBB18_45
	jal r0, .LBB18_44
.LBB18_81:
	addi r14, r0, 3
	addi r16, r0, 58
	addi r21, r0, 2
	addi r22, r0, 32
	addi r23, r0, 44
	addi r24, r0, 59
	jal r0, .LBB18_83
.LBB18_82:
	addi r25, r17, 1
	add r1, r1, r17
	stb r1+0, r15
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	add r17, r25, r0
.LBB18_83:
	ble r15, r16, .LBB18_86
.LBB18_84:
	bne r15, r24, .LBB18_89
.LBB18_85:
	ldw r1, r11+156
	beq r1, r0, .LBB18_89
	jal r0, .LBB18_80
.LBB18_86:
	addi r1, r15, 2
	bltu r1, r21, .LBB18_80
.LBB18_87:
	beq r15, r22, .LBB18_80
.LBB18_88:
	beq r15, r23, .LBB18_80
.LBB18_89:
	addi r4, r17, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB18_82
.LBB18_90:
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
	bne r1, r0, .LBB18_82
	jal r0, .LBB18_17
.LBB18_91:
	add r3, r15, r0
	jal r31, free
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.81)
	addi r7, r7, %lo(.L.str.81)
	addi r3, r0, 1
	addi r4, r0, 615
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB18_45
.LBB18_92:
	lui r13, %hi(on_st)
	addi r15, r0, 52
.LBB18_93:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB18_93
	jal r0, .LBB18_45
.Lfunc_end18:
	.size	pli_get_item, .Lfunc_end18-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI18_0,@object
.LJTI18_0:
	.word	.LBB18_1
	.word	.LBB18_18
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_1
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_22
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_6
	.word	.LBB18_4
	.size	.LJTI18_0, 188
                                        # -- End function
	.text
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
	beq r4, r0, .LBB19_2
.LBB19_1:
	addi r1, r0, 1
	stw r11+160, r1
	addi r4, sp, 28
	addi r5, sp, 24
	add r3, r11, r0
	jal r31, pli_get_item
	stw r11+160, r0
.LBB19_2:
	add r3, r11, r0
	jal r31, in_peek
	lui r12, %hi(gd_raw)
	ldw r7, r12+%lo(gd_raw)
	addi r13, r0, 59
	bne r1, r13, .LBB19_7
.LBB19_3:
	lui r14, %hi(gd_rlen)
	ldw r1, r14+%lo(gd_rlen)
	addi r5, r1, 2
	lui r3, %hi(gd_rcap)
	ldw r4, r3+%lo(gd_rcap)
	blt r5, r4, .LBB19_6
.LBB19_4:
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
	beq r1, r0, .LBB19_18
.LBB19_5:
	add r7, r1, r0
	ldw r1, r14+%lo(gd_rlen)
.LBB19_6:
	addi r3, r1, 1
	stw r14+%lo(gd_rlen), r3
	add r1, r7, r1
	stb r1+0, r13
	add r1, r7, r3
	stb r1+0, r0
	jal r0, .LBB19_10
.LBB19_7:
	bne r7, r0, .LBB19_10
.LBB19_8:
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
	beq r1, r0, .LBB19_18
.LBB19_9:
	add r7, r1, r0
	lui r1, %hi(gd_rlen)
	ldw r3, r1+%lo(gd_rlen)
	add r3, r7, r3
	stb r3+0, r0
	stb r3+1, r0
	stw r1+%lo(gd_rlen), r0
.LBB19_10:
	ldw r1, r11+168
	lui r3, %hi(io_line)
	ldw r5, r3+%lo(io_line)
	addi r3, r0, 1
	bne r1, r3, .LBB19_14
.LBB19_11:
	lui r7, %hi(.L.str.4)
	addi r7, r7, %lo(.L.str.4)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB19_17
.LBB19_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB19_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB19_13
	jal r0, .LBB19_17
.LBB19_14:
	addi r3, r11, 215
	addi r6, r11, 88
	addi r4, r0, 10
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB19_17
.LBB19_15:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB19_16:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB19_16
.LBB19_17:
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB19_18:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end19:
	.size	pli_gd_noname, .Lfunc_end19-pli_gd_noname
                                        # -- End function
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
	beq r1, r0, .LBB20_3
.LBB20_1:
	ldw r1, r11+140
	ldw r3, r11+132
	bge r1, r3, .LBB20_15
.LBB20_2:
	ldw r3, r11+128
	add r1, r3, r1
	ldbu r1, r1+0
	jal r0, .LBB20_16
.LBB20_3:
	ldw r1, r11+168
	addi r13, r0, 1
	bne r1, r13, .LBB20_5
.LBB20_4:
	addi r1, r0, -1
	jal r0, .LBB20_16
.LBB20_5:
	stw r11+132, r0
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
	addi r1, r0, -1
	beq r12, r1, .LBB20_16
.LBB20_6:
	addi r14, r0, -1
	addi r15, r0, 10
	addi r16, r0, 13
	addi r17, r0, 0
	jal r0, .LBB20_8
.LBB20_7:
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
.LBB20_8:
	beq r12, r14, .LBB20_14
.LBB20_9:
	beq r12, r15, .LBB20_14
.LBB20_10:
	ldw r1, r11+132
	addi r3, r1, 1
	ldw r1, r11+136
	blt r3, r1, .LBB20_12
.LBB20_11:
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
	beq r1, r0, .LBB20_17
.LBB20_12:
	beq r12, r16, .LBB20_7
.LBB20_13:
	ldw r1, r11+128
	ldw r3, r11+132
	addi r4, r3, 1
	stw r11+132, r4
	add r1, r1, r3
	stb r1+0, r12
	jal r0, .LBB20_7
.LBB20_14:
	stw r11+144, r13
	stw r11+140, r0
	add r1, r0, r0
	ldw r3, r11+132
	blt r1, r3, .LBB20_2
.LBB20_15:
	ldw r1, r11+168
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB20_16:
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
.LBB20_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.80)
	addi r4, r4, %lo(.L.str.80)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end20:
	.size	in_peek, .Lfunc_end20-in_peek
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
	ble r1, r11, .LBB21_3
.LBB21_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB21_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB21_2
.LBB21_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end21:
	.size	pli_raise, .Lfunc_end21-pli_raise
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
	jal r0, .LBB22_3
.LBB22_1:
	bne r1, r18, .LBB22_8
.LBB22_2:
	add r3, r11, r0
	jal r31, in_next
.LBB22_3:
	add r3, r11, r0
	jal r31, in_peek
	ble r1, r17, .LBB22_1
.LBB22_4:
	beq r1, r19, .LBB22_2
.LBB22_5:
	beq r1, r13, .LBB22_2
.LBB22_6:
	addi r3, r0, 59
	bne r1, r3, .LBB22_10
.LBB22_7:
	add r3, r11, r0
	jal r31, in_next
	stw r11+156, r0
	add r12, r0, r0
	jal r0, .LBB22_32
.LBB22_8:
	addi r12, r0, -1
	bne r1, r12, .LBB22_10
.LBB22_9:
	add r3, r11, r0
	jal r31, end_of_data
	stw r11+156, r0
	jal r0, .LBB22_32
.LBB22_10:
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
	jal r0, .LBB22_13
.LBB22_11:
	addi r5, r4, 1
	stw r14+%lo(gd_flen), r5
	add r3, r3, r4
	stb r3+0, r1
.LBB22_12:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
.LBB22_13:
	ble r1, r17, .LBB22_17
.LBB22_14:
	beq r1, r19, .LBB22_12
.LBB22_15:
	beq r1, r23, .LBB22_22
.LBB22_16:
	bne r1, r12, .LBB22_19
	jal r0, .LBB22_22
.LBB22_17:
	beq r1, r18, .LBB22_12
.LBB22_18:
	beq r1, r22, .LBB22_22
.LBB22_19:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB22_11
.LBB22_20:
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
	beq r1, r0, .LBB22_68
.LBB22_21:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r24, r0
	jal r0, .LBB22_11
.LBB22_22:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB22_25
.LBB22_23:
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
	beq r1, r0, .LBB22_68
.LBB22_24:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r17, r0
.LBB22_25:
	add r3, r3, r4
	stb r3+0, r0
	stw r14+%lo(gd_flen), r4
	bne r1, r12, .LBB22_30
.LBB22_26:
	add r3, r11, r0
	jal r31, in_next
	stw r11+160, r0
	lui r17, %hi(gd_nsub)
	stw r17+%lo(gd_nsub), r0
	ldw r1, r14+%lo(gd_flen)
	blt r1, r16, .LBB22_28
.LBB22_27:
	ldw r1, r15+%lo(gd_field)
	ldbu r3, r1+0
	addi r19, r0, 40
	bne r3, r19, .LBB22_33
.LBB22_28:
	lui r1, %hi(gd_name)
	stb r1+%lo(gd_name), r0
.LBB22_29:
	addi r4, r0, 1
	add r3, r11, r0
	jal r0, .LBB22_31
.LBB22_30:
	stw r11+160, r0
	add r3, r11, r0
	add r4, r0, r0
.LBB22_31:
	jal r31, pli_gd_noname
	addi r12, r0, 2
.LBB22_32:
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
.LBB22_33:
	addi r20, r0, 29
	addi r22, r0, 95
	lui r21, %hi(gd_name)
	addi r21, r21, %lo(gd_name)
	lui r1, 131073
	addi r23, r1, -2045
	addi r24, r0, 298
	add r4, r16, r0
	add r25, r0, r0
.LBB22_34:
	add r18, r4, r0
	andi r3, r3, 255
	jal r31, toupper
	add r12, r1, r0
	add r3, r1, r0
	jal r31, isalnum
	beq r1, r0, .LBB22_36
.LBB22_35:
	addi r1, r25, 1
	add r3, r25, r21
	stb r3+0, r12
	add r25, r1, r0
	jal r0, .LBB22_42
.LBB22_36:
	addi r1, r12, -35
	bgtu r1, r20, .LBB22_38
.LBB22_37:
	sll r3, r16, r1
	and r3, r3, r23
	bne r3, r0, .LBB22_39
.LBB22_38:
	bne r12, r22, .LBB22_40
.LBB22_39:
	addi r3, r25, 1
	add r4, r25, r21
	stb r4+0, r12
	add r25, r3, r0
.LBB22_40:
	bgtu r1, r20, .LBB22_45
.LBB22_41:
	sll r1, r16, r1
	and r1, r1, r23
	beq r1, r0, .LBB22_45
.LBB22_42:
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB22_46
.LBB22_43:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r19, .LBB22_46
.LBB22_44:
	addi r4, r18, 1
	ble r25, r24, .LBB22_34
	jal r0, .LBB22_46
.LBB22_45:
	beq r12, r22, .LBB22_42
	jal r0, .LBB22_29
.LBB22_46:
	add r3, r25, r21
	stb r3+0, r0
	beq r25, r0, .LBB22_29
.LBB22_47:
	bne r18, r1, .LBB22_49
.LBB22_48:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
	addi r12, r0, 1
	jal r0, .LBB22_32
.LBB22_49:
	addi r12, r0, 1
	addi r16, r0, 45
	addi r19, r0, 43
	addi r20, r0, 15
	lui r21, %hi(gd_subs)
	addi r21, r21, %lo(gd_subs)
	addi r22, r0, 10
.LBB22_50:
	addi r24, r18, 1
	bge r24, r1, .LBB22_54
.LBB22_51:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r24
	ldbu r3, r3+0
	beq r3, r16, .LBB22_53
.LBB22_52:
	add r23, r12, r0
	bne r3, r19, .LBB22_55
.LBB22_53:
	addi r24, r18, 2
	sne r23, r3, r16
	jal r0, .LBB22_55
.LBB22_54:
	add r23, r12, r0
.LBB22_55:
	bge r24, r1, .LBB22_29
.LBB22_56:
	ldw r1, r15+%lo(gd_field)
	add r26, r0, r0
	add r25, r0, r0
.LBB22_57:
	add r1, r1, r24
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB22_61
.LBB22_58:
	beq r26, r22, .LBB22_29
.LBB22_59:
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
	blt r18, r4, .LBB22_57
.LBB22_60:
	add r26, r12, r0
	jal r0, .LBB22_62
.LBB22_61:
	add r18, r24, r26
.LBB22_62:
	beq r26, r0, .LBB22_29
.LBB22_63:
	ldw r1, r17+%lo(gd_nsub)
	bgt r1, r20, .LBB22_29
.LBB22_64:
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
	bge r18, r1, .LBB22_29
.LBB22_65:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r13, .LBB22_50
.LBB22_66:
	addi r4, r0, 41
	bne r3, r4, .LBB22_29
.LBB22_67:
	addi r3, r18, 1
	bne r3, r1, .LBB22_29
	jal r0, .LBB22_48
.LBB22_68:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end22:
	.size	pli_get_data_name, .Lfunc_end22-pli_get_data_name
                                        # -- End function
	.globl	pli_gd_is                       # -- Begin function pli_gd_is
	.p2align	2
	.type	pli_gd_is,@function
pli_gd_is:                              # @pli_gd_is
# %bb.0:
	add r1, r3, r0
	lui r3, %hi(gd_nsub)
	ldw r3, r3+%lo(gd_nsub)
	bne r3, r4, .LBB23_2
.LBB23_1:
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
	jal r0, .LBB23_3
.LBB23_2:
	add r1, r0, r0
.LBB23_3:
	jalr r0, r31, 0
.Lfunc_end23:
	.size	pli_gd_is, .Lfunc_end23-pli_gd_is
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
.Lfunc_end24:
	.size	pli_gd_sub, .Lfunc_end24-pli_gd_sub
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
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	xor r3, r3, r1
	and r3, r3, r4
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end25:
	.size	pli_datafield, .Lfunc_end25-pli_datafield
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
	addi r5, r0, 220
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r13, r0, 1
	lui r1, %hi(sfile_in+168)
	stw r1+%lo(sfile_in+168), r13
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw r14+%lo(sfile_in+128), r1
	beq r1, r0, .LBB26_2
.LBB26_1:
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
.LBB26_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end26:
	.size	pli_sfile_in, .Lfunc_end26-pli_sfile_in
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
	addi r5, r0, 220
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r1, r0, 2
	lui r3, %hi(sfile_out+168)
	stw r3+%lo(sfile_out+168), r1
	lui r1, %hi(sfile_out+172)
	stw r1+%lo(sfile_out+172), r12
	lui r1, %hi(sfile_out+180)
	stw r1+%lo(sfile_out+180), r11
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
.Lfunc_end27:
	.size	pli_sfile_out, .Lfunc_end27-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+176
	jalr r0, r31, 0
.Lfunc_end28:
	.size	pli_sfile_len, .Lfunc_end28-pli_sfile_len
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
	beq r4, r0, .LBB29_9
.LBB29_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB29_10
.LBB29_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB29_12
.LBB29_3:
	add r4, r1, r13
	bge r3, r4, .LBB29_12
.LBB29_4:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB29_5:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB29_5
.LBB29_6:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 209
	addi r6, r11, 88
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB29_14
.LBB29_7:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB29_8:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB29_8
	jal r0, .LBB29_14
.LBB29_9:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	jal r0, .LBB29_14
.LBB29_10:
	addi r12, r0, 10
.LBB29_11:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB29_11
	jal r0, .LBB29_14
.LBB29_12:
	addi r12, r0, 10
.LBB29_13:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB29_13
.LBB29_14:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end29:
	.size	pli_put_skip, .Lfunc_end29-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+168
	addi r5, r0, 2
	bne r1, r5, .LBB30_3
.LBB30_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+176
	ldw r5, r3+180
	bge r1, r5, .LBB30_4
.LBB30_2:
	ldw r5, r3+172
	addi r6, r1, 1
	stw r3+176, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB30_7
.LBB30_3:
	ldw r1, r3+84
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB30_4:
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
	ble r1, r11, .LBB30_7
.LBB30_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB30_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB30_6
.LBB30_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end30:
	.size	put_char, .Lfunc_end30-put_char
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
	ldw r1, r3+168
	addi r3, r0, 2
	bne r1, r3, .LBB31_3
.LBB31_1:
	ldw r1, r11+176
	ldw r3, r11+180
	bge r1, r3, .LBB31_5
.LBB31_2:
	ldw r3, r11+172
	addi r4, r1, 1
	stw r11+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB31_4
.LBB31_3:
	ldw r4, r11+84
	addi r3, r0, 12
	jal r31, putc
.LBB31_4:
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
.LBB31_5:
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
	ble r1, r12, .LBB31_4
.LBB31_6:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB31_7:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB31_7
	jal r0, .LBB31_4
.Lfunc_end31:
	.size	pli_put_page, .Lfunc_end31-pli_put_page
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
	bne r3, r0, .LBB32_3
.LBB32_1:
	bne r4, r1, .LBB32_3
.LBB32_2:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB32_3:
	ldw r3, r11+16
	ble r4, r1, .LBB32_6
.LBB32_4:
	bgt r4, r3, .LBB32_7
.LBB32_5:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_skip
.LBB32_6:
	bgt r3, r1, .LBB32_9
.LBB32_7:
	ble r4, r3, .LBB32_14
.LBB32_8:
	blt r3, r1, .LBB32_14
.LBB32_9:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB32_10:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB32_10
.LBB32_11:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 209
	addi r6, r11, 88
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB32_2
.LBB32_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB32_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB32_13
	jal r0, .LBB32_2
.LBB32_14:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_page
.Lfunc_end32:
	.size	pli_put_line, .Lfunc_end32-pli_put_line
                                        # -- End function
	.globl	pli_put_list_end                # -- Begin function pli_put_list_end
	.p2align	2
	.type	pli_put_list_end,@function
pli_put_list_end:                       # @pli_put_list_end
# %bb.0:
	addi r4, r0, 32
	jal r0, out_symbol
.Lfunc_end33:
	.size	pli_put_list_end, .Lfunc_end33-pli_put_list_end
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
	ldw r1, r3+168
	addi r3, r0, 2
	beq r1, r3, .LBB34_16
.LBB34_1:
	ldw r1, r11+20
	beq r1, r0, .LBB34_14
.LBB34_2:
	addi r13, r11, 209
	addi r14, r11, 88
	addi r15, r11, 214
	addi r20, r0, 1
	lui r21, %hi(io_line)
	addi r16, r0, 91
	lui r22, %hi(on_n)
	lui r23, %hi(on_st)
	addi r24, r0, 52
	addi r17, r0, 10
	addi r18, r0, 90
	jal r0, .LBB34_4
.LBB34_3:
	ldw r1, r11+20
	beq r1, r0, .LBB34_14
.LBB34_4:
	ldw r1, r11+0
	bne r1, r0, .LBB34_7
.LBB34_5:
	ldw r3, r11+4
	bne r3, r20, .LBB34_7
.LBB34_6:
	ldw r3, r11+124
	beq r3, r0, .LBB34_12
.LBB34_7:
	ldw r3, r11+12
	blt r1, r3, .LBB34_16
.LBB34_8:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB34_15
.LBB34_9:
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
.LBB34_10:
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB34_3
.LBB34_11:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r23+%lo(on_st)
	ldw r3, r22+%lo(on_n)
	mul r3, r3, r24
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	jal r0, .LBB34_10
.LBB34_12:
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
	ble r1, r19, .LBB34_3
.LBB34_13:
	addi r3, r1, -1
	stw r22+%lo(on_n), r3
	ldw r3, r23+%lo(on_st)
	mul r1, r1, r24
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r23+%lo(on_st)
	ldw r3, r22+%lo(on_n)
	mul r3, r3, r24
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r22+%lo(on_n)
	bgt r1, r19, .LBB34_13
	jal r0, .LBB34_3
.LBB34_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB34_16
.LBB34_15:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB34_16:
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
.Lfunc_end34:
	.size	out_symbol, .Lfunc_end34-out_symbol
                                        # -- End function
	.globl	pli_put_data                    # -- Begin function pli_put_data
	.p2align	2
	.type	pli_put_data,@function
pli_put_data:                           # @pli_put_data
# %bb.0:
	addi r1, r0, 1
	stw r3+60, r1
	ldw r4, r3+20
	beq r4, r0, .LBB35_5
.LBB35_1:
	ldw r4, r3+24
	blt r4, r1, .LBB35_8
.LBB35_2:
	ldw r5, r3+0
	addi r6, r3, 28
.LBB35_3:
	ldw r7, r6+0
	addi r7, r7, -1
	beq r5, r7, .LBB35_6
.LBB35_4:
	addi r6, r6, 4
	addi r4, r4, -1
	bne r4, r0, .LBB35_3
	jal r0, .LBB35_8
.LBB35_5:
	ldw r4, r3+0
	addi r5, r0, 0
	sgt r4, r4, r5
	jal r0, .LBB35_7
.LBB35_6:
	add r4, r0, r0
.LBB35_7:
	stw r3+60, r4
.LBB35_8:
	stw r3+64, r1
	jalr r0, r31, 0
.Lfunc_end35:
	.size	pli_put_data, .Lfunc_end35-pli_put_data
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB36_5
.LBB36_1:
	ldw r1, r3+24
	blt r1, r4, .LBB36_8
.LBB36_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB36_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB36_6
.LBB36_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB36_3
	jal r0, .LBB36_8
.LBB36_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB36_7
.LBB36_6:
	add r1, r0, r0
.LBB36_7:
	stw r3+60, r1
.LBB36_8:
	jalr r0, r31, 0
.Lfunc_end36:
	.size	pli_put_list, .Lfunc_end36-pli_put_list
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
	lui r5, %hi(.L.str.7)
	addi r5, r5, %lo(.L.str.7)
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
	blt r12, r15, .LBB37_7
.LBB37_1:
	addi r1, sp, 16
	add r3, r1, r14
	addi r17, r0, 600
	sub r4, r17, r14
	ldw r7, r13+0
	lui r5, %hi(.L.str.8)
	addi r5, r5, %lo(.L.str.8)
	lui r6, %hi(.L.str.10)
	addi r6, r6, %lo(.L.str.10)
	jal r31, snprintf
	add r16, r1, r14
	beq r12, r15, .LBB37_6
.LBB37_2:
	addi r1, r0, 583
	bgt r16, r1, .LBB37_6
.LBB37_3:
	addi r18, r13, 4
	addi r19, r0, 2
	lui r13, %hi(.L.str.8)
	addi r13, r13, %lo(.L.str.8)
	lui r14, %hi(.L.str.9)
	addi r14, r14, %lo(.L.str.9)
	addi r20, r0, 584
.LBB37_4:
	addi r1, sp, 16
	add r3, r1, r16
	sub r4, r17, r16
	ldw r7, r18+0
	add r5, r13, r0
	add r6, r14, r0
	jal r31, snprintf
	add r16, r1, r16
	bge r19, r12, .LBB37_6
.LBB37_5:
	addi r19, r19, 1
	addi r18, r18, 4
	blt r16, r20, .LBB37_4
.LBB37_6:
	addi r14, r16, 1
	addi r1, sp, 16
	add r1, r1, r16
	addi r3, r0, 41
	stb r1+0, r3
.LBB37_7:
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
.Lfunc_end37:
	.size	pli_put_data_name, .Lfunc_end37-pli_put_data_name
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
	beq r1, r0, .LBB38_3
.LBB38_1:
	stw r13+68, r0
	addi r1, r0, 1
	blt r11, r1, .LBB38_12
.LBB38_2:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB38_2
	jal r0, .LBB38_12
.LBB38_3:
	ldw r1, r13+164
	addi r1, r1, 1
	stw r13+164, r1
	ldw r1, r13+20
	ldw r4, r13+60
	beq r1, r0, .LBB38_5
.LBB38_4:
	add r3, r13, r0
	jal r31, tab
	jal r0, .LBB38_7
.LBB38_5:
	beq r4, r0, .LBB38_7
.LBB38_6:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
.LBB38_7:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB38_10
.LBB38_8:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB38_10
.LBB38_9:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB38_10:
	blt r11, r14, .LBB38_12
.LBB38_11:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB38_11
.LBB38_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end38:
	.size	put_item, .Lfunc_end38-put_item
                                        # -- End function
	.globl	pli_put_data_pic                # -- Begin function pli_put_data_pic
	.p2align	2
	.type	pli_put_data_pic,@function
pli_put_data_pic:                       # @pli_put_data_pic
# %bb.0:
	jal r0, put_item
.Lfunc_end39:
	.size	pli_put_data_pic, .Lfunc_end39-pli_put_data_pic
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
.Lfunc_end40:
	.size	pli_put_data_end, .Lfunc_end40-pli_put_data_end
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
	beq r1, r0, .LBB41_2
.LBB41_1:
	ldw r1, r11+64
	beq r1, r0, .LBB41_9
.LBB41_2:
	slli r1, r5, 1
	addi r3, r1, 3
	jal r31, malloc
	add r14, r1, r0
	addi r1, r0, 39
	stb r14+0, r1
	addi r3, r0, 1
	blt r13, r3, .LBB41_8
.LBB41_3:
	addi r3, r0, 1
	jal r0, .LBB41_6
.LBB41_4:
	addi r3, r3, 2
	add r4, r14, r4
	stb r4+0, r1
.LBB41_5:
	addi r13, r13, -1
	addi r12, r12, 1
	beq r13, r0, .LBB41_8
.LBB41_6:
	ldbu r5, r12+0
	addi r4, r3, 1
	add r6, r14, r3
	stb r6+0, r5
	beq r5, r1, .LBB41_4
.LBB41_7:
	add r3, r4, r0
	jal r0, .LBB41_5
.LBB41_8:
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
.LBB41_9:
	add r3, r11, r0
	add r4, r12, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, put_item
.Lfunc_end41:
	.size	pli_put_char, .Lfunc_end41-pli_put_char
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
.Lfunc_end42:
	.size	pli_put_bit1, .Lfunc_end42-pli_put_bit1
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
.Lfunc_end43:
	.size	pli_fix2char, .Lfunc_end43-pli_fix2char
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
.LBB44_1:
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
	bne r14, r0, .LBB44_1
.LBB44_2:
	addi r8, r9, -1
	bge r8, r7, .LBB44_6
.LBB44_3:
	add r10, r4, r9
	addi r1, r7, 1
	sub r9, r7, r9
	addi r9, r9, 1
	addi lr, r0, 48
.LBB44_4:
	stb r10+0, lr
	addi r9, r9, -1
	addi r10, r10, 1
	bne r9, r0, .LBB44_4
.LBB44_5:
	add r9, r1, r0
.LBB44_6:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB44_9
.LBB44_7:
	addi lr, r0, 32
	add r11, r3, r0
	add r12, r1, r0
.LBB44_8:
	stb r11+0, lr
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB44_8
.LBB44_9:
	blt r7, r10, .LBB44_13
.LBB44_10:
	addi r10, r3, 2
	add lr, r4, r0
	add r11, r7, r0
.LBB44_11:
	ldbu r12, lr+0
	add r13, r10, r6
	stb r13+0, r12
	addi r6, r6, -1
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB44_11
.LBB44_12:
	addi r10, r6, 1
	add r6, r3, r6
	addi lr, r0, 46
	stb r6+2, lr
	blt r7, r9, .LBB44_14
	jal r0, .LBB44_16
.LBB44_13:
	addi r10, r6, 2
	bge r7, r9, .LBB44_16
.LBB44_14:
	xor r6, r7, r8
	sgt r9, r7, r8
	sub r9, r0, r9
	and r6, r6, r9
	xor r6, r8, r6
	sub r6, r6, r7
	addi r6, r6, 1
	add r4, r4, r7
.LBB44_15:
	add r7, r10, r0
	ldbu r8, r4+0
	addi r10, r10, -1
	add r7, r3, r7
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB44_15
.LBB44_16:
	addi r4, r0, -1
	bgt r5, r4, .LBB44_19
.LBB44_17:
	blt r10, r0, .LBB44_19
.LBB44_18:
	add r3, r3, r10
	addi r4, r0, 45
	stb r3+0, r4
.LBB44_19:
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
.Lfunc_end44:
	.size	fix_chars, .Lfunc_end44-fix_chars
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
.Lfunc_end45:
	.size	pli_put_fixed, .Lfunc_end45-pli_put_fixed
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
	beq r5, r0, .LBB46_4
.LBB46_1:
	addi r6, r6, -1
	addi r10, r0, 1
	add r7, r0, r0
.LBB46_2:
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
	bgtu lr, r10, .LBB46_2
.LBB46_3:
	addi r5, r7, 1
	jal r0, .LBB46_5
.LBB46_4:
	addi r5, r0, 1
.LBB46_5:
	addi r1, r1, 12
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r16, r3, r5
	stw sp+1040, r16
	beq r3, r0, .LBB46_11
.LBB46_6:
	addi r3, r0, 9
	add r5, r1, r0
	add r6, r16, r0
.LBB46_7:
	ldbu r7, r5+0
	sgtu r10, r7, r3
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r5+0, r7
	addi r6, r6, -1
	addi r5, r5, 1
	bne r6, r0, .LBB46_7
.LBB46_8:
	addi r3, sp, 1036
	addi r3, r3, 11
	addi r5, r0, 1
.LBB46_9:
	add r6, r16, r0
	add r7, r3, r16
	ldbu r7, r7+0
	bne r7, r0, .LBB46_12
.LBB46_10:
	addi r16, r6, -1
	stw sp+1040, r16
	bgtu r6, r5, .LBB46_9
.LBB46_11:
	stw sp+1036, r0
	add r20, r0, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB46_25
	jal r0, .LBB46_13
.LBB46_12:
	add r16, r6, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB46_25
.LBB46_13:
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
	beq r6, r0, .LBB46_17
.LBB46_14:
	addi r7, r8, -1
	addi r10, r0, 1
	add r8, r0, r0
.LBB46_15:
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
	bgtu lr, r10, .LBB46_15
.LBB46_16:
	addi r6, r8, 1
	jal r0, .LBB46_18
.LBB46_17:
	addi r6, r0, 1
.LBB46_18:
	xor r7, r6, r5
	slt r6, r6, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r5, r6
	stw sp+948, r6
	beq r5, r0, .LBB46_24
.LBB46_19:
	addi r4, r4, 12
	addi r5, r0, 9
	add r7, r6, r0
.LBB46_20:
	ldbu r8, r4+0
	sgtu r10, r8, r5
	sub r10, r0, r10
	and r10, r8, r10
	xor r8, r8, r10
	stb r4+0, r8
	addi r7, r7, -1
	addi r4, r4, 1
	bne r7, r0, .LBB46_20
.LBB46_21:
	addi r4, sp, 944
	addi r4, r4, 11
	addi r5, r0, 1
.LBB46_22:
	add r7, r6, r0
	add r6, r4, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB46_25
.LBB46_23:
	addi r6, r7, -1
	stw sp+948, r6
	bgtu r7, r5, .LBB46_22
.LBB46_24:
	stw sp+944, r0
	add r3, r0, r0
.LBB46_25:
	addi r4, r0, 12
	bgtu r14, r4, .LBB46_107
.LBB46_26:
	slli r4, r14, 2
	lui r5, %hi(.LJTI46_0)
	addi r5, r5, %lo(.LJTI46_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB46_27:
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
	bne r1, r3, .LBB46_100
.LBB46_28:
	addi r4, sp, 2047
	addi r3, r4, 289
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB46_84
.LBB46_29:
	addi r4, r0, 1
	blt r3, r4, .LBB46_33
.LBB46_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB46_31:
	addi r6, sp, 2047
	addi r5, r6, 289
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB46_97
.LBB46_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB46_31
.LBB46_33:
	add r3, r0, r0
	jal r0, .LBB46_99
.LBB46_34:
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
	bne r1, r0, .LBB46_38
.LBB46_35:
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
	ble r1, r14, .LBB46_38
.LBB46_36:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB46_37:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB46_37
.LBB46_38:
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
	blt r4, r3, .LBB46_41
.LBB46_39:
	ldw r3, sp+1864
	beq r3, r1, .LBB46_41
.LBB46_40:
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
.LBB46_41:
	addi r3, sp, 1960
	addi r1, sp, 2047
	addi r4, r1, 193
	addi r5, r0, 92
	jal r31, memcpy
	jal r0, .LBB46_109
.LBB46_42:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	add r16, r9, r0
	jal r31, memcpy
	ldw r1, sp+1968
	ble r1, r16, .LBB46_109
.LBB46_43:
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
	jal r0, .LBB46_109
.LBB46_44:
	ldw r7, sp+948
	add r6, r7, r16
	xori r4, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r5, r4, 80
	addi r4, r0, 1
	blt r6, r4, .LBB46_47
.LBB46_45:
	addi r8, sp, 1128
	add r9, r5, r0
.LBB46_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB46_46
.LBB46_47:
	blt r16, r4, .LBB46_54
.LBB46_48:
	addi r8, sp, 944
	blt r7, r4, .LBB46_54
.LBB46_49:
	addi r8, r8, 12
	addi r9, sp, 1128
	add r10, r0, r0
	jal r0, .LBB46_51
.LBB46_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r16, .LBB46_54
.LBB46_51:
	add lr, r1, r10
	add r17, r9, r0
	add r18, r0, r0
.LBB46_52:
	add r21, r10, r18
	bge r21, r5, .LBB46_50
.LBB46_53:
	ldbu r21, lr+0
	add r22, r8, r18
	ldbu r22, r22+0
	mul r21, r22, r21
	ldw r22, r17+0
	add r21, r21, r22
	stw r17+0, r21
	addi r18, r18, 1
	addi r17, r17, 4
	bne r7, r18, .LBB46_52
	jal r0, .LBB46_50
.LBB46_54:
	blt r6, r4, .LBB46_91
.LBB46_55:
	addi r1, sp, 1128
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB46_57
.LBB46_56:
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
	beq r5, r9, .LBB46_85
.LBB46_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB46_56
.LBB46_58:
	srli r16, lr, 31
	srai r17, lr, 2
	add r16, r17, r16
	ldw r17, r1+0
	add r16, r17, r16
	stw r1+0, r16
	jal r0, .LBB46_56
.LBB46_59:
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
	bne r1, r0, .LBB46_63
.LBB46_60:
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
	ble r1, r14, .LBB46_63
.LBB46_61:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB46_62:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB46_62
.LBB46_63:
	addi r3, sp, 2047
	ldw r1, r3+201
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+105
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+105, r0
	stw r1+201, r0
	blt r4, r0, .LBB46_93
.LBB46_64:
	addi r3, r1, 97
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+105, r0
	jal r0, .LBB46_94
.LBB46_65:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r20, r1
	sgt r1, r16, r1
	and r1, r3, r1
	stw sp+1960, r1
	jal r0, .LBB46_109
.LBB46_66:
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
	jal r0, .LBB46_68
.LBB46_67:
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
.LBB46_68:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB46_109
.LBB46_69:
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
	bne r1, r3, .LBB46_88
.LBB46_70:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB46_95
.LBB46_71:
	addi r4, r0, 1
	blt r3, r4, .LBB46_75
.LBB46_72:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB46_73:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB46_104
.LBB46_74:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB46_73
.LBB46_75:
	add r3, r0, r0
	jal r0, .LBB46_106
.LBB46_76:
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
	bne r1, r3, .LBB46_90
.LBB46_77:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB46_96
.LBB46_78:
	addi r4, r0, 1
	blt r3, r4, .LBB46_82
.LBB46_79:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB46_80:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB46_119
.LBB46_81:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB46_80
.LBB46_82:
	add r3, r0, r0
	jal r0, .LBB46_121
.LBB46_83:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1960, r0
	jal r0, .LBB46_109
.LBB46_84:
	slt r3, r3, r4
	jal r0, .LBB46_98
.LBB46_85:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	addi r1, sp, 1960
	addi r1, r1, 11
.LBB46_86:
	add r3, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB46_103
.LBB46_87:
	addi r5, r3, -1
	stw sp+1964, r5
	bgtu r3, r4, .LBB46_86
	jal r0, .LBB46_92
.LBB46_88:
	beq r1, r0, .LBB46_107
.LBB46_89:
	addi r3, sp, 1960
	addi r4, sp, 944
	jal r0, .LBB46_108
.LBB46_90:
	bne r1, r0, .LBB46_107
	jal r0, .LBB46_89
.LBB46_91:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	bne r6, r0, .LBB46_103
.LBB46_92:
	stw sp+1960, r0
	bne r14, r19, .LBB46_109
	jal r0, .LBB46_118
.LBB46_93:
	sub r4, r0, r4
	addi r3, r1, 193
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+201, r0
.LBB46_94:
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
	jal r0, .LBB46_109
.LBB46_95:
	slt r3, r3, r4
	jal r0, .LBB46_105
.LBB46_96:
	slt r3, r3, r4
	jal r0, .LBB46_120
.LBB46_97:
	sltu r3, r5, r6
.LBB46_98:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB46_99:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB46_103
.LBB46_100:
	addi r1, r0, 9
	sne r1, r14, r1
	addi r3, r0, 0
	sne r3, r20, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB46_102
.LBB46_101:
	addi r4, r0, 10
	seq r4, r14, r4
	and r3, r4, r3
	beq r3, r0, .LBB46_103
.LBB46_102:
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
.LBB46_103:
	bne r14, r19, .LBB46_109
	jal r0, .LBB46_118
.LBB46_104:
	sltu r3, r5, r6
.LBB46_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB46_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB46_89
.LBB46_107:
	addi r3, sp, 1960
	addi r4, sp, 1036
.LBB46_108:
	addi r5, r0, 92
	jal r31, memcpy
	beq r14, r19, .LBB46_118
.LBB46_109:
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
	blt r1, r3, .LBB46_113
.LBB46_110:
	addi r4, sp, 1128
	addi r4, r4, 11
.LBB46_111:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB46_114
.LBB46_112:
	addi r1, r5, -1
	stw sp+1132, r1
	bgtu r5, r3, .LBB46_111
.LBB46_113:
	andi r3, r11, 255
	bgt r1, r3, .LBB46_115
	jal r0, .LBB46_118
.LBB46_114:
	add r1, r5, r0
	andi r3, r11, 255
	ble r1, r3, .LBB46_118
.LBB46_115:
	lui r7, %hi(.L.str.11)
	addi r7, r7, %lo(.L.str.11)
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
	ble r1, r13, .LBB46_118
.LBB46_116:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB46_117:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB46_117
.LBB46_118:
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
.LBB46_119:
	sltu r3, r5, r6
.LBB46_120:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB46_121:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB46_89
	jal r0, .LBB46_107
.Lfunc_end46:
	.size	pli_dec, .Lfunc_end46-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI46_0,@object
.LJTI46_0:
	.word	.LBB46_66
	.word	.LBB46_67
	.word	.LBB46_44
	.word	.LBB46_59
	.word	.LBB46_34
	.word	.LBB46_69
	.word	.LBB46_76
	.word	.LBB46_65
	.word	.LBB46_83
	.word	.LBB46_27
	.word	.LBB46_27
	.word	.LBB46_27
	.word	.LBB46_42
	.size	.LJTI46_0, 52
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
	beq r4, r0, .LBB47_2
.LBB47_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB47_2:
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
	bne r3, r5, .LBB47_13
.LBB47_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB47_25
.LBB47_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB47_5:
	add r13, r14, r0
	bge r14, r4, .LBB47_8
.LBB47_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB47_9
.LBB47_7:
	add r15, r0, r0
	jal r0, .LBB47_10
.LBB47_8:
	add r14, r0, r0
	bge r13, r1, .LBB47_7
.LBB47_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB47_10:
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
	bne r15, r0, .LBB47_12
.LBB47_11:
	bleu r13, lr, .LBB47_5
.LBB47_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB47_44
.LBB47_13:
	bne r4, r1, .LBB47_18
.LBB47_14:
	addi r6, r0, 1
	blt r4, r6, .LBB47_31
.LBB47_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB47_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB47_30
.LBB47_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB47_16
	jal r0, .LBB47_31
.LBB47_18:
	bge r4, r1, .LBB47_31
.LBB47_19:
	addi r3, r0, 1
	blt r1, r3, .LBB47_42
.LBB47_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB47_23
.LBB47_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB47_22:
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
	beq r1, r10, .LBB47_26
.LBB47_23:
	blt r10, r4, .LBB47_21
.LBB47_24:
	add r12, r0, r0
	jal r0, .LBB47_22
.LBB47_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB47_44
.LBB47_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB47_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB47_43
.LBB47_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB47_27
.LBB47_29:
	add r3, r5, r0
	jal r0, .LBB47_44
.LBB47_30:
	bltu r8, r9, .LBB47_19
.LBB47_31:
	addi r5, r0, 1
	blt r4, r5, .LBB47_41
.LBB47_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB47_35
.LBB47_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB47_34:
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
	beq r4, r10, .LBB47_37
.LBB47_35:
	blt r10, r1, .LBB47_33
.LBB47_36:
	add r12, r0, r0
	jal r0, .LBB47_34
.LBB47_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB47_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB47_44
.LBB47_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB47_38
.LBB47_40:
	add r1, r4, r0
	jal r0, .LBB47_44
.LBB47_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB47_44
.LBB47_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB47_44
.LBB47_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB47_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB47_48
.LBB47_45:
	addi r4, r11, 11
.LBB47_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB47_50
.LBB47_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB47_46
	jal r0, .LBB47_49
.LBB47_48:
	bne r1, r0, .LBB47_50
.LBB47_49:
	stw r11+0, r0
.LBB47_50:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end47:
	.size	dec_addsub, .Lfunc_end47-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB48_5
.LBB48_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB48_4
.LBB48_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB48_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB48_3
.LBB48_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB48_14
.LBB48_5:
	bge r1, r4, .LBB48_15
.LBB48_6:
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
	blt r5, r6, .LBB48_9
.LBB48_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB48_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB48_8
.LBB48_9:
	blt r1, r6, .LBB48_12
.LBB48_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB48_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB48_11
.LBB48_12:
	ldw r5, r3+4
	ble r5, r0, .LBB48_20
.LBB48_13:
	add r5, r5, r1
.LBB48_14:
	stw r3+4, r5
	jal r0, .LBB48_16
.LBB48_15:
	ldw r5, r3+4
.LBB48_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB48_21
.LBB48_17:
	addi r4, r3, 11
.LBB48_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB48_23
.LBB48_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB48_18
	jal r0, .LBB48_22
.LBB48_20:
	stw r3+8, r4
.LBB48_21:
	bne r5, r0, .LBB48_23
.LBB48_22:
	stw r3+0, r0
.LBB48_23:
	jalr r0, r31, 0
.Lfunc_end48:
	.size	dec_rescale, .Lfunc_end48-dec_rescale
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
	jal r0, .LBB49_3
.LBB49_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB49_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB49_5
.LBB49_3:
	blt r5, r3, .LBB49_1
.LBB49_4:
	add r6, r0, r0
	jal r0, .LBB49_2
.LBB49_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB49_7
.LBB49_6:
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
	ble r6, r0, .LBB49_15
.LBB49_7:
	add r6, r8, r0
	bne r8, r3, .LBB49_6
.LBB49_8:
	beq r14, r0, .LBB49_13
.LBB49_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB49_10:
	beq r8, r0, .LBB49_12
.LBB49_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB49_10
.LBB49_12:
	sne r8, r9, r5
	jal r0, .LBB49_14
.LBB49_13:
	add r8, r0, r0
.LBB49_14:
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
	bgt r6, r0, .LBB49_7
.LBB49_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end49:
	.size	dec_pack, .Lfunc_end49-dec_pack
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
	beq r9, r0, .LBB50_4
.LBB50_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB50_2:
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
	bgtu r11, lr, .LBB50_2
.LBB50_3:
	addi r3, r10, 1
	jal r0, .LBB50_5
.LBB50_4:
	addi r3, r0, 1
.LBB50_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB50_11
.LBB50_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB50_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB50_7
.LBB50_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB50_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB50_12
.LBB50_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB50_9
.LBB50_11:
	stw sp+16, r0
.LBB50_12:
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
	beq r7, r0, .LBB50_16
.LBB50_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB50_14:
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
	bgtu r8, r6, .LBB50_14
.LBB50_15:
	addi r4, r5, 1
	jal r0, .LBB50_17
.LBB50_16:
	addi r4, r0, 1
.LBB50_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB50_23
.LBB50_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB50_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB50_19
.LBB50_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB50_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB50_24
.LBB50_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB50_21
.LBB50_23:
	stw sp+112, r0
.LBB50_24:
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
	bne r1, r3, .LBB50_31
.LBB50_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB50_32
.LBB50_26:
	addi r4, r0, 1
	blt r3, r4, .LBB50_30
.LBB50_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB50_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB50_33
.LBB50_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB50_28
.LBB50_30:
	add r3, r0, r0
	jal r0, .LBB50_35
.LBB50_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB50_36
.LBB50_32:
	slt r3, r3, r4
	jal r0, .LBB50_34
.LBB50_33:
	sltu r3, r5, r6
.LBB50_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB50_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB50_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end50:
	.size	pli_dec_cmp, .Lfunc_end50-pli_dec_cmp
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
	beq r5, r0, .LBB51_4
.LBB51_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB51_2:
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
	bgtu r8, r7, .LBB51_2
.LBB51_3:
	addi r3, r6, 1
	jal r0, .LBB51_5
.LBB51_4:
	addi r3, r0, 1
.LBB51_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB51_11
.LBB51_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB51_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB51_7
.LBB51_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB51_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB51_12
.LBB51_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB51_9
.LBB51_11:
	stw sp+20, r0
.LBB51_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB51_15
.LBB51_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB51_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB51_14
	jal r0, .LBB51_16
.LBB51_15:
	add r4, r0, r0
.LBB51_16:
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
.Lfunc_end51:
	.size	pli_dec2int, .Lfunc_end51-pli_dec2int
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
	beq r5, r0, .LBB52_3
.LBB52_1:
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
.LBB52_2:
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
	bne r13, r0, .LBB52_2
.LBB52_3:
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
.Lfunc_end52:
	.size	pli_int2dec, .Lfunc_end52-pli_int2dec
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
	blt r14, r1, .LBB53_5
.LBB53_1:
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
.LBB53_2:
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
	bne lr, r0, .LBB53_2
.LBB53_3:
	addi r5, sp, 48
	addi r5, r5, 12
	addi r6, sp, 16
	addi r6, r6, -1
	add r7, r14, r0
.LBB53_4:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r6, r8
	ldbu r9, r9+0
	ldw r10, sp+52
	addi lr, r10, 1
	stw sp+52, lr
	add r10, r5, r10
	stb r10+0, r9
	bgtu r8, r1, .LBB53_4
.LBB53_5:
	srl r3, r3, r14
	and r4, r3, r4
	xor r3, r3, r4
	beq r3, r0, .LBB53_8
.LBB53_6:
	addi r4, sp, 48
	addi r4, r4, 12
	lui r5, 838861
	addi r5, r5, -819
	addi r6, r0, 10
	addi r7, r0, 9
.LBB53_7:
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
	bgtu r8, r7, .LBB53_7
.LBB53_8:
	stw sp+56, r14
	srli r3, r13, 31
	stw sp+48, r3
	ldw r3, sp+52
	blt r3, r1, .LBB53_12
.LBB53_9:
	addi r4, sp, 48
	addi r4, r4, 11
.LBB53_10:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB53_14
.LBB53_11:
	addi r3, r5, -1
	stw sp+52, r3
	bgtu r5, r1, .LBB53_10
	jal r0, .LBB53_13
.LBB53_12:
	bne r3, r0, .LBB53_14
.LBB53_13:
	stw sp+48, r0
.LBB53_14:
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
.Lfunc_end53:
	.size	pli_bin2dec, .Lfunc_end53-pli_bin2dec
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
	beq r9, r0, .LBB54_4
.LBB54_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r4, r0, r0
.LBB54_2:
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
	bgtu lr, r10, .LBB54_2
.LBB54_3:
	addi r3, r4, 1
	jal r0, .LBB54_5
.LBB54_4:
	addi r3, r0, 1
.LBB54_5:
	xor r4, r3, r8
	slt r3, r3, r8
	sub r3, r0, r3
	and r3, r4, r3
	xor r4, r8, r3
	stw sp+20, r4
	beq r8, r0, .LBB54_11
.LBB54_6:
	addi r3, r6, 12
	addi r8, r0, 9
	add r9, r4, r0
.LBB54_7:
	ldbu r10, r3+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r3+0, r10
	addi r9, r9, -1
	addi r3, r3, 1
	bne r9, r0, .LBB54_7
.LBB54_8:
	addi r3, r6, 11
	addi r8, r0, 1
.LBB54_9:
	add r9, r4, r0
	add r4, r3, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB54_20
.LBB54_10:
	addi r4, r9, -1
	stw sp+20, r4
	bgtu r9, r8, .LBB54_9
.LBB54_11:
	stw sp+16, r0
	addi r3, r0, 1
	ble r4, r1, .LBB54_21
.LBB54_12:
	addi r8, r6, 11
	addi r9, r0, 10
	add r10, r4, r0
	add r7, r0, r0
.LBB54_13:
	addi lr, r10, -1
	mul r7, r7, r9
	add r10, r8, r10
	ldbu r10, r10+0
	add r7, r7, r10
	add r10, lr, r0
	bgt lr, r1, .LBB54_13
.LBB54_14:
	addi lr, r0, 1
	beq r1, r0, .LBB54_22
.LBB54_15:
	addi r11, r6, 11
	addi r12, r0, 1
	addi r13, r0, 10
	add r6, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	add r10, r0, r0
	jal r0, .LBB54_18
.LBB54_16:
	add r1, r0, r0
.LBB54_17:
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
	ble r14, r12, .LBB54_23
.LBB54_18:
	add r14, r1, r0
	bgt r1, r4, .LBB54_16
.LBB54_19:
	add r1, r11, r14
	ldbu r1, r1+0
	jal r0, .LBB54_17
.LBB54_20:
	xori r3, r7, 1
	add r4, r9, r0
	bgt r4, r1, .LBB54_12
.LBB54_21:
	add r7, r0, r0
	addi lr, r0, 1
	bne r1, r0, .LBB54_15
.LBB54_22:
	add r9, r0, r0
	add r10, r0, r0
	add r6, lr, r0
	add r8, r0, r0
.LBB54_23:
	blt r5, lr, .LBB54_25
.LBB54_24:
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
	bne r5, r0, .LBB54_24
.LBB54_25:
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
.Lfunc_end54:
	.size	pli_dec2bin, .Lfunc_end54-pli_dec2bin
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
	beq r3, r0, .LBB55_4
.LBB55_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB55_2:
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
	bgtu r7, r6, .LBB55_2
.LBB55_3:
	addi r3, r5, 1
	jal r0, .LBB55_5
.LBB55_4:
	addi r3, r0, 1
.LBB55_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB55_11
.LBB55_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB55_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB55_7
.LBB55_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB55_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB55_12
.LBB55_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB55_9
.LBB55_11:
	stw sp+24, r0
.LBB55_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB55_15
.LBB55_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB55_14:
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
	bgtu r8, r4, .LBB55_14
	jal r0, .LBB55_16
.LBB55_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB55_16:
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
.Lfunc_end55:
	.size	pli_dec2char, .Lfunc_end55-pli_dec2char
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
.Lfunc_end56:
	.size	pli_put_dec, .Lfunc_end56-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI57_0,@object
.LCPI57_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI57_0, 8
	.type	.LCPI57_1,@object
.LCPI57_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI57_1, 8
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
	beq r5, r0, .LBB57_4
.LBB57_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB57_2:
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
	bgtu r10, r9, .LBB57_2
.LBB57_3:
	addi r3, r8, 1
	jal r0, .LBB57_5
.LBB57_4:
	addi r3, r0, 1
.LBB57_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB57_11
.LBB57_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB57_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB57_7
.LBB57_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB57_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB57_12
.LBB57_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB57_9
.LBB57_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB57_13
.LBB57_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB57_13:
	lui r8, %hi(.LCPI57_0)
	addi r8, r8, %lo(.LCPI57_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB57_16
.LBB57_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI57_1)
	addi r9, r9, %lo(.LCPI57_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB57_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB57_15
.LBB57_16:
	beq r1, r0, .LBB57_19
.LBB57_17:
	lui r8, %hi(.LCPI57_1)
	addi r8, r8, %lo(.LCPI57_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB57_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB57_18
.LBB57_19:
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
.Lfunc_end57:
	.size	pli_dec2dbl, .Lfunc_end57-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI58_0,@object
.LCPI58_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI58_0, 8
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
	lui r1, %hi(.LCPI58_0)
	addi r1, r1, %lo(.LCPI58_0)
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
	lui r5, %hi(.L.str.12)
	addi r5, r5, %lo(.L.str.12)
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
	blt r1, r4, .LBB58_11
.LBB58_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB58_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB58_4
.LBB58_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB58_4:
	blt r4, r1, .LBB58_6
.LBB58_5:
	addi r4, r4, -1
	blt r3, r7, .LBB58_2
.LBB58_6:
	blt r3, r1, .LBB58_10
.LBB58_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB58_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB58_12
.LBB58_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB58_8
	jal r0, .LBB58_11
.LBB58_10:
	bne r3, r0, .LBB58_12
.LBB58_11:
	stw sp+24, r0
.LBB58_12:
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
.Lfunc_end58:
	.size	pli_dbl2dec, .Lfunc_end58-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI59_0,@object
.LCPI59_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI59_0, 8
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
	lui r1, %hi(.LCPI59_0)
	addi r1, r1, %lo(.LCPI59_0)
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
	lui r5, %hi(.L.str.13)
	addi r5, r5, %lo(.L.str.13)
	addi r13, sp, 60
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r13, r0
	jal r31, strchr
	add r13, r1, r0
	beq r1, r0, .LBB59_2
.LBB59_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB59_3
.LBB59_2:
	add r1, r0, r0
.LBB59_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB59_9
.LBB59_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB59_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB59_7
.LBB59_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB59_7:
	bgeu r4, r13, .LBB59_9
.LBB59_8:
	addi r4, r4, 1
	blt r7, r6, .LBB59_5
.LBB59_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB59_18
.LBB59_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB59_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB59_17
.LBB59_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB59_11
.LBB59_13:
	addi r4, r0, 2
	blt r12, r4, .LBB59_16
.LBB59_14:
	add r4, r3, r0
.LBB59_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB59_15
.LBB59_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB59_18
.LBB59_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB59_18:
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
	blt r12, r1, .LBB59_21
.LBB59_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB59_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB59_20
.LBB59_21:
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
	bltu r3, r4, .LBB59_23
.LBB59_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB59_24
.LBB59_23:
	add r1, r5, r0
.LBB59_24:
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
.Lfunc_end59:
	.size	pli_flt2char, .Lfunc_end59-pli_flt2char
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
.Lfunc_end60:
	.size	pli_put_flt, .Lfunc_end60-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI61_0,@object
.LCPI61_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI61_0, 8
	.type	.LCPI61_1,@object
.LCPI61_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI61_1, 8
	.type	.LCPI61_2,@object
.LCPI61_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI61_2, 8
	.type	.LCPI61_3,@object
.LCPI61_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI61_3, 8
	.type	.LCPI61_4,@object
.LCPI61_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI61_4, 8
	.type	.LCPI61_5,@object
.LCPI61_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI61_5, 8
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
	lui r1, %hi(.LCPI61_0)
	addi r1, r1, %lo(.LCPI61_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 35
	bgtu r3, r1, .LBB61_76
.LBB61_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI61_0)
	addi r3, r3, %lo(.LJTI61_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB61_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_4
.LBB61_3:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_4:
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
.LBB61_5:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB61_68
.LBB61_6:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_8
.LBB61_7:
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_8:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_11
.LBB61_9:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_11
.LBB61_10:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_11:
	feq.d r1, r12, r16
	bne r1, r0, .LBB61_76
	jal r0, .LBB61_23
.LBB61_12:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB61_76
.LBB61_13:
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
	jal r0, erf
.LBB61_14:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_16
.LBB61_15:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB61_16:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB61_76
.LBB61_17:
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
.LBB61_18:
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
.LBB61_19:
	feq.d r11, r12, r16
	xori r1, r11, 1
	bne r1, r0, .LBB61_22
.LBB61_20:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_22
.LBB61_21:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_22:
	bne r11, r0, .LBB61_76
.LBB61_23:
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
.LBB61_24:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_27
.LBB61_25:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_27
.LBB61_26:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_27:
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
.LBB61_28:
	flt.d r1, r14, r12
	jal r0, .LBB61_54
.LBB61_29:
	feq.d r1, r12, r16
	bne r1, r0, .LBB61_76
.LBB61_30:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+20
	fcvt.d.w r16, r1
	jal r0, .LBB61_76
.LBB61_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB61_62
.LBB61_32:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB61_58
.LBB61_33:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_35
.LBB61_34:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_35:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI61_5)
	addi r1, r1, %lo(.LCPI61_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB61_76
.LBB61_36:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_38
.LBB61_37:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_38:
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
.LBB61_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI61_3)
	addi r1, r1, %lo(.LCPI61_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB61_41
.LBB61_40:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_41:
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
.LBB61_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI61_3)
	addi r1, r1, %lo(.LCPI61_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB61_44
.LBB61_43:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_44:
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
.LBB61_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI61_3)
	addi r1, r1, %lo(.LCPI61_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB61_47
.LBB61_46:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_47:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI61_4)
	addi r1, r1, %lo(.LCPI61_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB61_76
.LBB61_48:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_50
.LBB61_49:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_50:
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
.LBB61_51:
	lui r1, %hi(.LCPI61_2)
	addi r1, r1, %lo(.LCPI61_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI61_1)
	addi r1, r1, %lo(.LCPI61_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB61_56
.LBB61_52:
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
.LBB61_53:
	flt.d r1, r12, r14
.LBB61_54:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB61_76
.LBB61_55:
	add r3, r12, r0
	add r4, r13, r0
.LBB61_56:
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
.LBB61_57:
	lui r1, %hi(.LCPI61_2)
	addi r1, r1, %lo(.LCPI61_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI61_1)
	addi r1, r1, %lo(.LCPI61_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB61_58:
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
.LBB61_59:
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
	jal r0, erfc
.LBB61_60:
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
.LBB61_61:
	lui r1, %hi(.LCPI61_2)
	addi r1, r1, %lo(.LCPI61_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI61_1)
	addi r1, r1, %lo(.LCPI61_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB61_62:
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
.LBB61_63:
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
.LBB61_64:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_67
.LBB61_65:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_67
.LBB61_66:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB61_67:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
.LBB61_68:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI61_1)
	addi r1, r1, %lo(.LCPI61_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI61_2)
	addi r1, r1, %lo(.LCPI61_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB61_76
.LBB61_69:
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
	lui r5, %hi(.L.str.25)
	addi r5, r5, %lo(.L.str.25)
	addi r11, sp, 20
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	jal r0, .LBB61_75
.LBB61_70:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB61_72
.LBB61_71:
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
.LBB61_72:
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
.LBB61_73:
	feq.d r1, r12, r16
	bne r1, r0, .LBB61_76
.LBB61_74:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r14
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB61_75:
	add r16, r1, r0
	add r17, r2, r0
.LBB61_76:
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
.Lfunc_end61:
	.size	pli_math, .Lfunc_end61-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI61_0,@object
.LJTI61_0:
	.word	.LBB61_2
	.word	.LBB61_52
	.word	.LBB61_48
	.word	.LBB61_33
	.word	.LBB61_36
	.word	.LBB61_55
	.word	.LBB61_31
	.word	.LBB61_32
	.word	.LBB61_42
	.word	.LBB61_39
	.word	.LBB61_60
	.word	.LBB61_18
	.word	.LBB61_17
	.word	.LBB61_63
	.word	.LBB61_45
	.word	.LBB61_51
	.word	.LBB61_61
	.word	.LBB61_57
	.word	.LBB61_5
	.word	.LBB61_24
	.word	.LBB61_64
	.word	.LBB61_6
	.word	.LBB61_19
	.word	.LBB61_12
	.word	.LBB61_71
	.word	.LBB61_72
	.word	.LBB61_70
	.word	.LBB61_69
	.word	.LBB61_14
	.word	.LBB61_28
	.word	.LBB61_53
	.word	.LBB61_76
	.word	.LBB61_29
	.word	.LBB61_73
	.word	.LBB61_13
	.word	.LBB61_59
	.size	.LJTI61_0, 144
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
	beq r1, r0, .LBB62_2
.LBB62_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB62_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end62:
	.size	pli_char2dec, .Lfunc_end62-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI63_0,@object
.LCPI63_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI63_0, 8
	.type	.LCPI63_1,@object
.LCPI63_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI63_1, 8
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
	jal r0, .LBB63_3
.LBB63_1:
	beq r21, r4, .LBB63_58
.LBB63_2:
	lui r1, %hi(conv_pos)
	stw r1+%lo(conv_pos), r21
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB63_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB63_6
.LBB63_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB63_6
.LBB63_5:
	addi r21, r21, 1
	bne r4, r21, .LBB63_4
	jal r0, .LBB63_57
.LBB63_6:
	beq r21, r4, .LBB63_57
.LBB63_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB63_9
.LBB63_8:
	addi r5, r0, 43
	bne r1, r5, .LBB63_10
.LBB63_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB63_2
	jal r0, .LBB63_11
.LBB63_10:
	add r1, r0, r0
	bge r21, r4, .LBB63_2
.LBB63_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB63_16
.LBB63_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB63_20
.LBB63_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB63_14:
	add r5, r10, r0
.LBB63_15:
	addi r21, r21, 1
	beq r4, r21, .LBB63_26
.LBB63_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB63_21
.LBB63_17:
	beq r5, r0, .LBB63_23
.LBB63_18:
	addi r7, r0, 79
	ble r5, r7, .LBB63_12
.LBB63_19:
	add r10, r5, r0
	bne r8, r0, .LBB63_13
.LBB63_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB63_14
.LBB63_21:
	bne r8, r0, .LBB63_27
.LBB63_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB63_15
	jal r0, .LBB63_27
.LBB63_23:
	bne r8, r0, .LBB63_12
.LBB63_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB63_12
.LBB63_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB63_15
.LBB63_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB63_28
	jal r0, .LBB63_2
.LBB63_27:
	add r8, r17, r0
	beq r7, r0, .LBB63_2
.LBB63_28:
	addi r6, r0, 1
	blt r5, r6, .LBB63_34
.LBB63_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB63_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB63_30
.LBB63_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB63_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB63_35
.LBB63_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB63_32
	jal r0, .LBB63_36
.LBB63_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB63_36
.LBB63_35:
	beq r8, r0, .LBB63_54
	jal r0, .LBB63_37
.LBB63_36:
	stw r14+0, r0
	beq r8, r0, .LBB63_54
.LBB63_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB63_54
.LBB63_38:
	addi r7, r21, 1
	bge r7, r4, .LBB63_42
.LBB63_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB63_41
.LBB63_40:
	addi r8, r0, 43
	bne r5, r8, .LBB63_42
.LBB63_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB63_42:
	bge r7, r4, .LBB63_44
.LBB63_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bleu r5, r20, .LBB63_45
.LBB63_44:
	add r21, r7, r0
	jal r0, .LBB63_2
.LBB63_45:
	addi r21, r7, 1
	bne r21, r4, .LBB63_47
.LBB63_46:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB63_51
.LBB63_47:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB63_50
.LBB63_48:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB63_47
.LBB63_49:
	add r21, r4, r0
.LBB63_50:
	mul r5, r5, r6
.LBB63_51:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI63_0)
	addi r6, r6, %lo(.LCPI63_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI63_1)
	addi r6, r6, %lo(.LCPI63_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB63_53
.LBB63_52:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB63_52
.LBB63_53:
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
.LBB63_54:
	bge r21, r4, .LBB63_1
.LBB63_55:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB63_1
.LBB63_56:
	addi r21, r21, 1
	bne r4, r21, .LBB63_55
	jal r0, .LBB63_58
.LBB63_57:
	stw r11+4, r0
	stw r11+0, r0
.LBB63_58:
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
.Lfunc_end63:
	.size	char_num, .Lfunc_end63-char_num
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
	beq r1, r0, .LBB64_2
.LBB64_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB64_7
.LBB64_2:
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
	blt r3, r1, .LBB64_5
.LBB64_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB64_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB64_4
	jal r0, .LBB64_6
.LBB64_5:
	add r4, r0, r0
.LBB64_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB64_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_char2int, .Lfunc_end64-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI65_0,@object
.LCPI65_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI65_0, 8
	.type	.LCPI65_1,@object
.LCPI65_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI65_1, 8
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
	beq r1, r0, .LBB65_2
.LBB65_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB65_9
.LBB65_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI65_0)
	addi r1, r1, %lo(.LCPI65_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB65_5
.LBB65_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI65_1)
	addi r7, r7, %lo(.LCPI65_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB65_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB65_4
.LBB65_5:
	ldw r3, sp+40
	blt r3, r1, .LBB65_8
.LBB65_6:
	lui r1, %hi(.LCPI65_1)
	addi r1, r1, %lo(.LCPI65_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB65_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB65_7
.LBB65_8:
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
.LBB65_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_char2dbl, .Lfunc_end65-pli_char2dbl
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
	blt r1, r9, .LBB66_12
.LBB66_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB66_4
.LBB66_2:
	or  r15, r16, r15
.LBB66_3:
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
	beq r1, r13, .LBB66_12
.LBB66_4:
	srli r14, r13, 3
	bge r13, r6, .LBB66_7
.LBB66_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB66_8
.LBB66_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB66_9
	jal r0, .LBB66_2
.LBB66_7:
	add r15, r0, r0
	blt r13, r8, .LBB66_6
.LBB66_8:
	add r16, r0, r0
	beq r3, r9, .LBB66_2
.LBB66_9:
	bne r3, r0, .LBB66_11
.LBB66_10:
	and r15, r16, r15
	jal r0, .LBB66_3
.LBB66_11:
	xor r15, r16, r15
	jal r0, .LBB66_3
.LBB66_12:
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
.Lfunc_end66:
	.size	pli_bitop, .Lfunc_end66-pli_bitop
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
	blt r5, r1, .LBB67_3
.LBB67_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB67_2:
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
	bne r5, r8, .LBB67_2
.LBB67_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end67:
	.size	pli_bitnot, .Lfunc_end67-pli_bitnot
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
	blt r16, r4, .LBB68_3
.LBB68_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB68_2:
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
	bne r16, r6, .LBB68_2
.LBB68_3:
	blt r13, r4, .LBB68_6
.LBB68_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB68_5:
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
	bne r13, r5, .LBB68_5
.LBB68_6:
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
.Lfunc_end68:
	.size	pli_bitcat, .Lfunc_end68-pli_bitcat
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
	blt r1, r7, .LBB69_9
.LBB69_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB69_4
.LBB69_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB69_8
.LBB69_3:
	addi r8, r8, 1
	beq r1, r8, .LBB69_9
.LBB69_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB69_6
.LBB69_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB69_2
	jal r0, .LBB69_7
.LBB69_6:
	add r9, r0, r0
	blt r8, r6, .LBB69_2
.LBB69_7:
	add r10, r0, r0
	beq r9, r10, .LBB69_3
.LBB69_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB69_10
.LBB69_9:
	add r1, r0, r0
.LBB69_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_bitcmp, .Lfunc_end69-pli_bitcmp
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
	bge r6, r1, .LBB70_2
.LBB70_1:
	bge r11, r15, .LBB70_3
	jal r0, .LBB70_5
.LBB70_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB70_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB70_4:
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
	bne r11, r6, .LBB70_4
.LBB70_5:
	blt r12, r15, .LBB70_11
.LBB70_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB70_9
.LBB70_7:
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
.LBB70_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB70_11
.LBB70_9:
	srli r7, r6, 3
	blt r6, r11, .LBB70_7
.LBB70_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB70_8
.LBB70_11:
	addi r1, sp, 28
	beq r3, r1, .LBB70_13
.LBB70_12:
	jal r31, free
.LBB70_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_bitmove, .Lfunc_end70-pli_bitmove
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
	blt r6, r1, .LBB71_3
.LBB71_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB71_2:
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
	bne r6, r9, .LBB71_2
.LBB71_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_bitsub, .Lfunc_end71-pli_bitsub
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
	bge r7, r1, .LBB72_2
.LBB72_1:
	addi r1, r0, 1
	bge r11, r1, .LBB72_3
	jal r0, .LBB72_5
.LBB72_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB72_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB72_4:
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
	bne r11, r6, .LBB72_4
.LBB72_5:
	blt r12, r16, .LBB72_10
.LBB72_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB72_8
.LBB72_7:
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
	beq r12, r6, .LBB72_10
.LBB72_8:
	add r7, r16, r0
	bge r6, r11, .LBB72_7
.LBB72_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB72_7
.LBB72_10:
	addi r1, sp, 24
	beq r3, r1, .LBB72_12
.LBB72_11:
	jal r31, free
.LBB72_12:
	ldw r16, sp+536
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_bitput, .Lfunc_end72-pli_bitput
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB73_3
.LBB73_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB73_2:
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
	bne r4, r6, .LBB73_2
	jal r0, .LBB73_4
.LBB73_3:
	add r1, r0, r0
.LBB73_4:
	jalr r0, r31, 0
.Lfunc_end73:
	.size	pli_bit2int, .Lfunc_end73-pli_bit2int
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
	blt r5, r1, .LBB74_3
.LBB74_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB74_2:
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
	bgtu r5, r1, .LBB74_2
.LBB74_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end74:
	.size	pli_int2bit, .Lfunc_end74-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB75_3
.LBB75_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB75_2:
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
	bne r5, r6, .LBB75_2
.LBB75_3:
	jalr r0, r31, 0
.Lfunc_end75:
	.size	pli_bit2char, .Lfunc_end75-pli_bit2char
                                        # -- End function
	.globl	pli_char2bit                    # -- Begin function pli_char2bit
	.p2align	2
	.type	pli_char2bit,@function
pli_char2bit:                           # @pli_char2bit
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
	add r13, r6, r0
	add r11, r5, r0
	add r12, r3, r0
	stw sp+32, r4
	stw sp+28, r5
	addi r15, r0, 1
	addi r16, r0, 48
	lui r17, %hi(conv_pos)
	addi r14, r0, 615
	add r1, r5, r0
	blt r1, r15, .LBB76_4
.LBB76_1:
	ldw r4, sp+32
	add r3, r0, r0
.LBB76_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB76_5
.LBB76_3:
	addi r3, r3, 1
	bne r1, r3, .LBB76_2
	jal r0, .LBB76_7
.LBB76_4:
	add r3, r0, r0
.LBB76_5:
	beq r3, r1, .LBB76_7
.LBB76_6:
	stw r17+%lo(conv_pos), r3
	addi r3, sp, 32
	addi r4, sp, 28
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+28
	bge r1, r15, .LBB76_1
	jal r0, .LBB76_4
.LBB76_7:
	blt r11, r15, .LBB76_12
.LBB76_8:
	ldw r3, sp+32
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB76_10
.LBB76_9:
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
	beq r11, r7, .LBB76_12
.LBB76_10:
	add r8, r15, r0
	bge r7, r1, .LBB76_9
.LBB76_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB76_9
.LBB76_12:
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
.Lfunc_end76:
	.size	pli_char2bit, .Lfunc_end76-pli_char2bit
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
	addi r18, r0, 52
	mul r19, r11, r18
	add r1, r1, r19
	ldw r1, r1+32
	xori r3, r1, 1
	sgt r1, r1, r12
	sub r1, r0, r1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB77_13
.LBB77_1:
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
	bne r5, r1, .LBB77_4
.LBB77_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB77_8
.LBB77_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB77_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB77_6
.LBB77_5:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r11, .LBB77_5
.LBB77_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB77_7:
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
.LBB77_8:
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
	ble r1, r12, .LBB77_10
.LBB77_9:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB77_9
.LBB77_10:
	ble r1, r11, .LBB77_12
.LBB77_11:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB77_11
.LBB77_12:
	add r12, r0, r0
	jal r0, .LBB77_7
.LBB77_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end77:
	.size	conv_retry, .Lfunc_end77-conv_retry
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
	blt r12, r3, .LBB78_3
.LBB78_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB78_2:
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
	bne r12, r7, .LBB78_2
.LBB78_3:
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
.Lfunc_end78:
	.size	pli_put_bits, .Lfunc_end78-pli_put_bits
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
	blt r6, r7, .LBB79_9
.LBB79_1:
	bgt r6, r4, .LBB79_9
.LBB79_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB79_3:
	add r1, r0, r0
.LBB79_4:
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
	bne r9, r0, .LBB79_6
.LBB79_5:
	addi r1, r1, 1
	bne r6, r1, .LBB79_4
	jal r0, .LBB79_8
.LBB79_6:
	beq r6, r1, .LBB79_8
.LBB79_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB79_3
	jal r0, .LBB79_9
.LBB79_8:
	addi r1, r7, 1
.LBB79_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end79:
	.size	pli_bitindex, .Lfunc_end79-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB80_4
.LBB80_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB80_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB80_5
.LBB80_3:
	addi r6, r6, 1
	bne r4, r6, .LBB80_2
.LBB80_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB80_5:
	jalr r0, r31, 0
.Lfunc_end80:
	.size	pli_every, .Lfunc_end80-pli_every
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
	blt r1, r9, .LBB81_8
.LBB81_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB81_4
.LBB81_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB81_3:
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
	beq r1, r12, .LBB81_8
.LBB81_4:
	srli r13, r12, 3
	bge r12, r5, .LBB81_6
.LBB81_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB81_2
	jal r0, .LBB81_7
.LBB81_6:
	add r14, r0, r0
	blt r12, r7, .LBB81_2
.LBB81_7:
	andi r15, r12, 7
	jal r0, .LBB81_3
.LBB81_8:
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
.Lfunc_end81:
	.size	pli_bool, .Lfunc_end81-pli_bool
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
	blt r14, r1, .LBB82_2
.LBB82_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB82_2:
	bge r13, r11, .LBB82_4
.LBB82_3:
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
.LBB82_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_cmove, .Lfunc_end82-pli_cmove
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
	blt r1, r4, .LBB83_2
.LBB83_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB83_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_vmove, .Lfunc_end83-pli_vmove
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
	blt r5, r15, .LBB84_2
.LBB84_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB84_2:
	blt r11, r15, .LBB84_4
.LBB84_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB84_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end84:
	.size	pli_cat, .Lfunc_end84-pli_cat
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
	blt r1, r7, .LBB85_8
.LBB85_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB85_2:
	add r9, r7, r0
	bge r8, r4, .LBB85_5
.LBB85_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB85_6
.LBB85_4:
	beq r9, r10, .LBB85_7
	jal r0, .LBB85_9
.LBB85_5:
	add r10, r7, r0
	bge r8, r6, .LBB85_4
.LBB85_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB85_9
.LBB85_7:
	addi r8, r8, 1
	bne r1, r8, .LBB85_2
.LBB85_8:
	add r1, r0, r0
	jal r0, .LBB85_10
.LBB85_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB85_10:
	jalr r0, r31, 0
.Lfunc_end85:
	.size	pli_ccmp, .Lfunc_end85-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB86_9
.LBB86_1:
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
	blt r4, r3, .LBB86_8
.LBB86_2:
	add r11, r6, r0
	blt r6, r3, .LBB86_8
.LBB86_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB86_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB86_7
.LBB86_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB86_4
.LBB86_6:
	add r1, r0, r0
	jal r0, .LBB86_8
.LBB86_7:
	addi r1, r15, 1
.LBB86_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB86_9:
	jalr r0, r31, 0
.Lfunc_end86:
	.size	pli_index, .Lfunc_end86-pli_index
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
	bge r4, r13, .LBB87_3
.LBB87_1:
	add r1, r0, r0
.LBB87_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB87_3:
	blt r11, r1, .LBB87_1
.LBB87_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB87_2
.LBB87_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB87_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB87_8
.LBB87_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB87_6
	jal r0, .LBB87_1
.LBB87_8:
	add r1, r13, r16
	jal r0, .LBB87_2
.Lfunc_end87:
	.size	pli_index_from, .Lfunc_end87-pli_index_from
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
	bgt r12, r4, .LBB88_4
.LBB88_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB88_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB88_5
.LBB88_3:
	addi r12, r12, 1
	bne r16, r12, .LBB88_2
.LBB88_4:
	add r12, r0, r0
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
	.size	pli_verify, .Lfunc_end88-pli_verify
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
	blt r4, r1, .LBB89_5
.LBB89_1:
	add r11, r6, r0
	blt r6, r1, .LBB89_5
.LBB89_2:
	add r14, r4, r0
	bgt r11, r4, .LBB89_5
.LBB89_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB89_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB89_4
.LBB89_5:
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
.Lfunc_end89:
	.size	pli_tally, .Lfunc_end89-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB90_10
.LBB90_1:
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
	jal r0, .LBB90_3
.LBB90_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB90_9
.LBB90_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB90_7
.LBB90_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB90_2
.LBB90_5:
	sub r1, r1, r12
	blt r1, r0, .LBB90_2
.LBB90_6:
	add r18, r19, r0
	bge r1, r13, .LBB90_2
	jal r0, .LBB90_8
.LBB90_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB90_2
.LBB90_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB90_2
.LBB90_9:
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
.LBB90_10:
	jalr r0, r31, 0
.Lfunc_end90:
	.size	pli_translate, .Lfunc_end90-pli_translate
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
	ble r6, r1, .LBB91_4
.LBB91_1:
	beq r11, r0, .LBB91_7
.LBB91_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB91_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB91_3
	jal r0, .LBB91_7
.LBB91_4:
	lui r1, %hi(.L.str.26)
	addi r1, r1, %lo(.L.str.26)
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
	ble r1, r13, .LBB91_7
.LBB91_5:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB91_6:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB91_6
.LBB91_7:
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
.Lfunc_end91:
	.size	pli_copy, .Lfunc_end91-pli_copy
                                        # -- End function
	.globl	pli_bitrep                      # -- Begin function pli_bitrep
	.p2align	2
	.type	pli_bitrep,@function
pli_bitrep:                             # @pli_bitrep
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	addi r1, r0, 1
	blt r6, r1, .LBB92_6
.LBB92_1:
	blt r5, r1, .LBB92_6
.LBB92_2:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
	add r10, r0, r0
.LBB92_3:
	add lr, r0, r0
.LBB92_4:
	add r11, r9, lr
	srli r12, lr, 3
	add r12, r4, r12
	ldbu r12, r12+0
	andi r13, lr, 7
	sll r12, r12, r13
	andi r12, r12, 128
	seq r12, r12, r1
	srai r13, r11, 3
	add r13, r3, r13
	ldbu r14, r13+0
	andi r11, r11, 7
	sra r15, r7, r11
	and r15, r14, r15
	srl r11, r8, r11
	or  r11, r14, r11
	xor r14, r15, r11
	sub r12, r0, r12
	and r12, r14, r12
	xor r11, r11, r12
	stb r13+0, r11
	addi lr, lr, 1
	bne r5, lr, .LBB92_4
.LBB92_5:
	addi r10, r10, 1
	add r9, r9, lr
	bne r10, r6, .LBB92_3
.LBB92_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_bitrep, .Lfunc_end92-pli_bitrep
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
	blt r5, r1, .LBB93_3
.LBB93_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB93_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB93_2
.LBB93_3:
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
.Lfunc_end93:
	.size	pli_reverse, .Lfunc_end93-pli_reverse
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
	blt r5, r1, .LBB94_6
.LBB94_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB94_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB94_5
.LBB94_3:
	addi r18, r18, 1
	bne r12, r18, .LBB94_2
.LBB94_4:
	add r18, r12, r0
.LBB94_5:
	bgt r12, r18, .LBB94_7
	jal r0, .LBB94_10
.LBB94_6:
	add r18, r0, r0
	ble r12, r18, .LBB94_10
.LBB94_7:
	addi r16, r13, -1
.LBB94_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB94_10
.LBB94_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB94_8
.LBB94_10:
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
.Lfunc_end94:
	.size	pli_trim, .Lfunc_end94-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB95_2
.LBB95_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB95_2:
	jalr r0, r31, 0
.Lfunc_end95:
	.size	pli_fill, .Lfunc_end95-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB96_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB96_1
.LBB96_2:
	jalr r0, r31, 0
.Lfunc_end96:
	.size	pli_collate, .Lfunc_end96-pli_collate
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
	lui r5, %hi(.L.str.27)
	addi r5, r5, %lo(.L.str.27)
	addi r3, sp, 36
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 16
	addi r1, r0, 1
	beq r12, r1, .LBB97_3
.LBB97_1:
	bne r12, r0, .LBB97_4
.LBB97_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB97_5
.LBB97_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB97_5
.LBB97_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB97_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_datetime, .Lfunc_end97-pli_datetime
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
.Lfunc_end98:
	.size	pli_blk_enter, .Lfunc_end98-pli_blk_enter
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
	blt r1, r3, .LBB99_4
.LBB99_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB99_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	blt r5, r11, .LBB99_4
.LBB99_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB99_2
.LBB99_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end99:
	.size	pli_blk_exit, .Lfunc_end99-pli_blk_exit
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
	blt r1, r3, .LBB100_4
.LBB100_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB100_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	ble r5, r11, .LBB100_4
.LBB100_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB100_2
.LBB100_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end100:
	.size	pli_blk_resume, .Lfunc_end100-pli_blk_resume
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
	blt r1, r19, .LBB101_7
.LBB101_1:
	addi r4, r0, 52
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -52
	jal r0, .LBB101_3
.LBB101_2:
	addi r3, r3, -1
	addi r1, r1, -52
	bleu r3, r19, .LBB101_7
.LBB101_3:
	ldw r4, r1+0
	bne r4, r15, .LBB101_7
.LBB101_4:
	ldw r4, r1+4
	bne r4, r19, .LBB101_2
.LBB101_5:
	ldw r4, r1+8
	bne r4, r16, .LBB101_2
.LBB101_6:
	stw r1+20, r14
	stw r1+24, r13
	stw r1+12, r11
	jal r0, .LBB101_11
.LBB101_7:
	addi r3, sp, 24
	addi r12, r0, 52
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	stw sp+24, r15
	stw sp+28, r19
	stw sp+32, r16
	stw sp+44, r14
	stw sp+48, r13
	stw sp+36, r11
	ldw r11, r17+%lo(on_n)
	lui r3, %hi(on_cap)
	ldw r4, r3+%lo(on_cap)
	ldw r1, r18+%lo(on_st)
	bne r11, r4, .LBB101_10
.LBB101_8:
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
	beq r1, r0, .LBB101_12
.LBB101_9:
	ldw r11, r17+%lo(on_n)
.LBB101_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 24
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB101_11:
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
.LBB101_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.85)
	addi r4, r4, %lo(.L.str.85)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end101:
	.size	pli_on, .Lfunc_end101-pli_on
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
	blt r1, r5, .LBB102_7
.LBB102_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 52
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB102_3
.LBB102_2:
	addi r6, r6, -1
	addi r8, r8, -52
	bleu r6, r5, .LBB102_7
.LBB102_3:
	add r1, r7, r8
	ldw r9, r1+-52
	bne r9, r4, .LBB102_7
.LBB102_4:
	ldw r9, r1+-48
	bne r9, r5, .LBB102_2
.LBB102_5:
	ldw r9, r1+-44
	bne r9, r3, .LBB102_2
.LBB102_6:
	sub r5, r0, r8
	addi r3, r1, -52
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB102_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_revert, .Lfunc_end102-pli_revert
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
	addi r3, sp, 20
	addi r11, r0, 52
	add r4, r0, r0
	add r5, r11, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+20, r3
	addi r22, r0, 2
	stw sp+24, r22
	stw sp+28, r17
	stw sp+36, r13
	addi r23, r0, 15
	blt r17, r23, .LBB103_8
.LBB103_1:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB103_2:
	ldw r1, r3+0
	beq r1, r0, .LBB103_8
.LBB103_3:
	addi r4, r1, 208
	addi r3, r1, 216
	bgtu r4, r17, .LBB103_2
.LBB103_4:
	bleu r3, r17, .LBB103_2
.LBB103_5:
	addi r1, r1, 88
	stw sp+60, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB103_11
.LBB103_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+64, r1
	beq r1, r0, .LBB103_11
.LBB103_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+68, r1
	jal r0, .LBB103_11
.LBB103_8:
	addi r1, r0, 1
	bne r17, r1, .LBB103_11
.LBB103_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB103_11
.LBB103_10:
	addi r1, r1, 88
	stw sp+60, r1
.LBB103_11:
	lui r19, %hi(conv_pos)
	beq r18, r0, .LBB103_14
.LBB103_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+48, r1
	beq r1, r0, .LBB103_60
.LBB103_13:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+52, r14
	ldw r1, r19+%lo(conv_pos)
	slt r3, r1, r14
	addi r4, r0, 0
	sgt r4, r1, r4
	sub r4, r0, r4
	and r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	stw sp+56, r1
.LBB103_14:
	addi r1, r0, -1
	stw r19+%lo(conv_pos), r1
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB103_17
.LBB103_15:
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
	beq r1, r0, .LBB103_61
.LBB103_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB103_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 20
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB103_19
	jal r0, .LBB103_28
.LBB103_18:
	addi r1, r1, -1
	addi r24, r24, -52
	bleu r1, r21, .LBB103_28
.LBB103_19:
	add r3, r18, r24
	ldw r4, r3+-48
	bne r4, r21, .LBB103_18
.LBB103_20:
	ldw r4, r3+-44
	bne r4, r17, .LBB103_18
.LBB103_21:
	ldw r1, r3+-40
	andi r3, r1, 1
	beq r3, r0, .LBB103_23
.LBB103_22:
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
	ldw r1, r1+-40
.LBB103_23:
	andi r1, r1, 2
	bne r1, r0, .LBB103_28
.LBB103_24:
	addi r1, r0, 8
	beq r17, r1, .LBB103_67
.LBB103_25:
	lui r22, %hi(err_quiet)
	stb r22+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
	addi r1, r0, 12
	beq r17, r1, .LBB103_50
.LBB103_26:
	addi r1, r17, -2
	addi r3, r0, 3
	bltu r1, r3, .LBB103_68
.LBB103_27:
	addi r1, r0, 6
	bne r17, r1, .LBB103_59
	jal r0, .LBB103_68
.LBB103_28:
	blt r17, r23, .LBB103_39
.LBB103_29:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB103_30:
	ldw r18, r1+0
	beq r18, r0, .LBB103_39
.LBB103_31:
	addi r3, r18, 208
	addi r1, r18, 216
	bgtu r3, r17, .LBB103_30
.LBB103_32:
	bleu r1, r17, .LBB103_30
.LBB103_33:
	sub r1, r17, r3
	addi r3, r0, 7
	beq r1, r3, .LBB103_41
.LBB103_34:
	addi r3, r0, 6
	beq r1, r3, .LBB103_59
.LBB103_35:
	bne r1, r21, .LBB103_48
.LBB103_36:
	ldw r1, r18+168
	bne r1, r22, .LBB103_56
.LBB103_37:
	ldw r1, r18+176
	ldw r3, r18+180
	bge r1, r3, .LBB103_57
.LBB103_38:
	ldw r3, r18+172
	addi r4, r1, 1
	stw r18+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB103_58
.LBB103_39:
	addi r1, r0, 14
	bgtu r17, r1, .LBB103_44
.LBB103_40:
	sll r1, r21, r17
	lui r3, 6
	addi r3, r3, 32
	and r3, r1, r3
	beq r3, r0, .LBB103_42
.LBB103_41:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	jal r0, .LBB103_59
.LBB103_42:
	addi r3, r0, 9
	beq r17, r3, .LBB103_59
.LBB103_43:
	andi r1, r1, 1280
	bne r1, r0, .LBB103_63
.LBB103_44:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, 11
	beq r17, r1, .LBB103_59
.LBB103_45:
	addi r1, r17, -15
	addi r3, r0, -14
	bltu r1, r3, .LBB103_59
.LBB103_46:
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
	ble r1, r12, .LBB103_59
.LBB103_47:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB103_47
	jal r0, .LBB103_59
.LBB103_48:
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
	ble r1, r12, .LBB103_59
.LBB103_49:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB103_49
	jal r0, .LBB103_59
.LBB103_50:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB103_52
.LBB103_51:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB103_52:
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
	beq r15, r0, .LBB103_54
.LBB103_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	add r5, r15, r0
	jal r31, fprintf
.LBB103_54:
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
	ble r1, r12, .LBB103_59
.LBB103_55:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r12, .LBB103_55
	jal r0, .LBB103_59
.LBB103_56:
	ldw r4, r18+84
	addi r3, r0, 12
	jal r31, putc
	jal r0, .LBB103_58
.LBB103_57:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	jal r31, pli_raise
.LBB103_58:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+124, r0
.LBB103_59:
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
.LBB103_60:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r0, .LBB103_62
.LBB103_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.85)
	addi r4, r4, %lo(.L.str.85)
.LBB103_62:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB103_63:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB103_65
.LBB103_64:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB103_66
.LBB103_65:
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB103_66:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB103_67:
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
.LBB103_68:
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
	bne r3, r0, .LBB103_70
.LBB103_69:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB103_70:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end103:
	.size	interrupt, .Lfunc_end103-interrupt
                                        # -- End function
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 208
	jalr r0, r31, 0
.Lfunc_end104:
	.size	pli_iocond, .Lfunc_end104-pli_iocond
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
	blt r4, r1, .LBB105_6
.LBB105_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 52
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB105_2:
	add r6, r1, r12
	ldw r7, r6+-36
	beq r7, r5, .LBB105_4
.LBB105_3:
	addi r12, r12, -52
	addi r4, r4, -1
	bge r4, r5, .LBB105_2
	jal r0, .LBB105_6
.LBB105_4:
	ldw r1, r6+0
	beq r1, r0, .LBB105_6
.LBB105_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB105_7
.LBB105_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
.LBB105_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end105:
	.size	pli_onfile, .Lfunc_end105-pli_onfile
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
	blt r3, r1, .LBB106_8
.LBB106_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB106_2:
	ldw r1, r1+0
	beq r1, r0, .LBB106_8
.LBB106_3:
	addi r4, r1, 208
	addi r1, r1, 216
	bgtu r4, r3, .LBB106_2
.LBB106_4:
	bleu r1, r3, .LBB106_2
.LBB106_5:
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
	ble r1, r11, .LBB106_18
.LBB106_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB106_7:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB106_7
	jal r0, .LBB106_18
.LBB106_8:
	addi r1, r0, 1
	bne r3, r1, .LBB106_12
.LBB106_9:
	lui r8, %hi(.L.str.5)
	addi r8, r8, %lo(.L.str.5)
	addi r3, r0, 1
	addi r4, r0, 600
	add r7, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB106_18
.LBB106_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB106_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB106_11
	jal r0, .LBB106_18
.LBB106_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB106_15
.LBB106_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB106_15
.LBB106_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB106_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB106_18
.LBB106_16:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB106_17:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB106_17
.LBB106_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_signal, .Lfunc_end106-pli_signal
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
	blt r3, r17, .LBB107_3
.LBB107_1:
	blt r12, r0, .LBB107_3
.LBB107_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB107_10
.LBB107_3:
	lui r7, %hi(.L.str.28)
	addi r7, r7, %lo(.L.str.28)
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
	ble r1, r16, .LBB107_6
.LBB107_4:
	lui r19, %hi(on_st)
	addi r20, r0, 52
.LBB107_5:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r19+%lo(on_st)
	ldw r3, r18+%lo(on_n)
	mul r3, r3, r20
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r16, .LBB107_5
.LBB107_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB107_8
.LBB107_7:
	add r12, r0, r0
	jal r0, .LBB107_13
.LBB107_8:
	beq r15, r0, .LBB107_11
.LBB107_9:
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
	jal r0, .LBB107_12
.LBB107_10:
	add r1, r14, r0
	jal r0, .LBB107_13
.LBB107_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB107_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB107_13:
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
.Lfunc_end107:
	.size	pli_strg, .Lfunc_end107-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI108_0,@object
.LCPI108_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI108_0, 16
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
	beq r4, r0, .LBB108_2
.LBB108_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB108_3
.LBB108_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB108_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB108_11
.LBB108_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI108_0)
	addi r3, r3, %lo(.LCPI108_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB108_11
.LBB108_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB108_11
.LBB108_6:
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
	ble r1, r13, .LBB108_9
.LBB108_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB108_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB108_8
.LBB108_9:
	beq r12, r0, .LBB108_14
.LBB108_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB108_15
.LBB108_11:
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
	ble r1, r11, .LBB108_16
.LBB108_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB108_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB108_13
	jal r0, .LBB108_16
.LBB108_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB108_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB108_16:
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
	.size	pli_fltchk, .Lfunc_end108-pli_fltchk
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
	beq r8, r0, .LBB109_4
.LBB109_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB109_2:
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
	bgtu lr, r10, .LBB109_2
.LBB109_3:
	addi r3, r9, 1
	jal r0, .LBB109_5
.LBB109_4:
	addi r3, r0, 1
.LBB109_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB109_12
.LBB109_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB109_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB109_7
.LBB109_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB109_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB109_11
.LBB109_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB109_9
	jal r0, .LBB109_12
.LBB109_11:
	add r3, r8, r0
.LBB109_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB109_16
.LBB109_13:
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
	ble r1, r11, .LBB109_16
.LBB109_14:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB109_15:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB109_15
.LBB109_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_size_dec, .Lfunc_end109-pli_size_dec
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
	beq r13, r0, .LBB110_3
.LBB110_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB110_2:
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
	bgtu r7, r6, .LBB110_2
.LBB110_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB110_7
.LBB110_4:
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
	ble r1, r11, .LBB110_7
.LBB110_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB110_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB110_6
.LBB110_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_size_int, .Lfunc_end110-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB111_4
.LBB111_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 52
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -48
	addi r3, r3, 1
	addi r4, r0, 2
.LBB111_2:
	ldw r5, r1+0
	beq r5, r4, .LBB111_5
.LBB111_3:
	addi r1, r1, -52
	addi r3, r3, -1
	bge r3, r4, .LBB111_2
.LBB111_4:
	add r1, r0, r0
	jal r0, .LBB111_6
.LBB111_5:
	ldw r1, r1+12
.LBB111_6:
	jalr r0, r31, 0
.Lfunc_end111:
	.size	pli_oncode, .Lfunc_end111-pli_oncode
                                        # -- End function
	.globl	pli_onsource                    # -- Begin function pli_onsource
	.p2align	2
	.type	pli_onsource,@function
pli_onsource:                           # @pli_onsource
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	addi r4, r0, 1
	blt r5, r4, .LBB112_6
.LBB112_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -24
	addi r5, r5, 1
	addi r6, r0, 2
.LBB112_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB112_4
.LBB112_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB112_2
	jal r0, .LBB112_6
.LBB112_4:
	ldw r5, r4+0
	beq r5, r0, .LBB112_6
.LBB112_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB112_7
.LBB112_6:
	add r4, r0, r0
.LBB112_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end112:
	.size	pli_onsource, .Lfunc_end112-pli_onsource
                                        # -- End function
	.globl	pli_onchar                      # -- Begin function pli_onchar
	.p2align	2
	.type	pli_onchar,@function
pli_onchar:                             # @pli_onchar
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	addi r4, r0, 1
	blt r5, r4, .LBB113_4
.LBB113_1:
	lui r1, %hi(on_st)
	ldw r6, r1+%lo(on_st)
	addi r1, r5, 1
	addi r7, r0, 52
	mul r5, r5, r7
	add r5, r5, r6
	addi r5, r5, -24
	addi r6, r0, 2
.LBB113_2:
	ldw r7, r5+-24
	beq r7, r6, .LBB113_6
.LBB113_3:
	addi r1, r1, -1
	addi r5, r5, -52
	bgt r1, r4, .LBB113_2
.LBB113_4:
	stw r3+0, r4
	lui r1, %hi(.L.str.29)
	addi r1, r1, %lo(.L.str.29)
.LBB113_5:
	jalr r0, r31, 0
.LBB113_6:
	stw r3+0, r4
	ldw r3, r5+0
	lui r1, %hi(.L.str.29)
	addi r1, r1, %lo(.L.str.29)
	beq r3, r0, .LBB113_5
.LBB113_7:
	ldw r6, r5+4
	blt r6, r4, .LBB113_5
.LBB113_8:
	ldw r1, r5+8
	add r1, r3, r1
	jal r0, .LBB113_5
.Lfunc_end113:
	.size	pli_onchar, .Lfunc_end113-pli_onchar
                                        # -- End function
	.globl	pli_onchar_set                  # -- Begin function pli_onchar_set
	.p2align	2
	.type	pli_onchar_set,@function
pli_onchar_set:                         # @pli_onchar_set
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	lui r13, %hi(on_st)
	addi r6, r0, 1
	addi r14, r0, 52
	blt r1, r6, .LBB114_8
.LBB114_1:
	ldw r8, r13+%lo(on_st)
	addi r7, r1, 1
	mul r1, r1, r14
	add r1, r1, r8
	addi r1, r1, -24
	addi r8, r0, 2
.LBB114_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB114_4
.LBB114_3:
	addi r7, r7, -1
	addi r1, r1, -52
	bge r7, r8, .LBB114_2
	jal r0, .LBB114_8
.LBB114_4:
	ldw r7, r1+0
	beq r7, r0, .LBB114_8
.LBB114_5:
	ldw r5, r1+4
	blt r5, r6, .LBB114_10
.LBB114_6:
	blt r4, r6, .LBB114_11
.LBB114_7:
	ldbu r3, r3+0
	jal r0, .LBB114_12
.LBB114_8:
	lui r7, %hi(.L.str.30)
	addi r7, r7, %lo(.L.str.30)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB114_10
.LBB114_9:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB114_9
.LBB114_10:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB114_11:
	addi r3, r0, 32
.LBB114_12:
	ldw r1, r1+8
	add r1, r7, r1
	stb r1+0, r3
	jal r0, .LBB114_10
.Lfunc_end114:
	.size	pli_onchar_set, .Lfunc_end114-pli_onchar_set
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
	addi r14, r0, 52
	blt r7, r6, .LBB115_10
.LBB115_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -24
	addi r7, r7, 1
	addi r8, r0, 2
.LBB115_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB115_4
.LBB115_3:
	addi r1, r1, -52
	addi r7, r7, -1
	bge r7, r8, .LBB115_2
	jal r0, .LBB115_10
.LBB115_4:
	ldw r7, r1+0
	beq r7, r0, .LBB115_10
.LBB115_5:
	ldw r5, r1+4
	blt r5, r6, .LBB115_12
.LBB115_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB115_8
.LBB115_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB115_12
.LBB115_8:
	add r7, r5, r0
	bge r6, r4, .LBB115_7
.LBB115_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB115_7
.LBB115_10:
	lui r7, %hi(.L.str.31)
	addi r7, r7, %lo(.L.str.31)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB115_12
.LBB115_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB115_11
.LBB115_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end115:
	.size	pli_onsource_set, .Lfunc_end115-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	lui r3, %hi(pli_sysprint+88)
	addi r3, r3, %lo(pli_sysprint+88)
	jal r31, strcpy
	lui r4, %hi(.L.str.33)
	addi r4, r4, %lo(.L.str.33)
	lui r3, %hi(pli_sysin+88)
	addi r3, r3, %lo(pli_sysin+88)
	jal r31, strcpy
	lui r1, %hi(pli_files)
	ldw r3, r1+%lo(pli_files)
	beq r3, r0, .LBB116_4
.LBB116_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB116_5
.LBB116_2:
	ldw r5, r5+216
	beq r5, r0, .LBB116_4
.LBB116_3:
	bne r5, r4, .LBB116_2
	jal r0, .LBB116_5
.LBB116_4:
	lui r4, %hi(pli_sysin+216)
	stw r4+%lo(pli_sysin+216), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB116_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB116_9
.LBB116_6:
	ldw r5, r5+216
	beq r5, r0, .LBB116_8
.LBB116_7:
	bne r5, r4, .LBB116_6
	jal r0, .LBB116_9
.LBB116_8:
	lui r5, %hi(pli_sysprint+216)
	stw r5+%lo(pli_sysprint+216), r3
	stw r1+%lo(pli_files), r4
.LBB116_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end116:
	.size	pli_start, .Lfunc_end116-pli_start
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
	beq r11, r0, .LBB117_2
.LBB117_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+216
	bne r11, r0, .LBB117_1
.LBB117_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end117:
	.size	pli_finish, .Lfunc_end117-pli_finish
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
	beq r11, r0, .LBB118_2
.LBB118_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+216
	bne r11, r0, .LBB118_1
.LBB118_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end118:
	.size	end_line, .Lfunc_end118-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB119_5
.LBB119_1:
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
	ble r1, r11, .LBB119_4
.LBB119_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB119_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB119_3
.LBB119_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB119_5:
	jalr r0, r31, 0
.Lfunc_end119:
	.size	pli_end_main, .Lfunc_end119-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end120:
	.size	pli_retc, .Lfunc_end120-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end121:
	.size	pli_retv, .Lfunc_end121-pli_retv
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
.Lfunc_end122:
	.size	pli_stop, .Lfunc_end122-pli_stop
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
	bne r4, r0, .LBB123_4
.LBB123_1:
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
	ble r1, r12, .LBB123_4
.LBB123_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB123_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB123_3
.LBB123_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end123:
	.size	terminate, .Lfunc_end123-terminate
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
	bne r1, r0, .LBB124_4
.LBB124_1:
	lui r7, %hi(.L.str.34)
	addi r7, r7, %lo(.L.str.34)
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
	ble r1, r12, .LBB124_4
.LBB124_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB124_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB124_3
.LBB124_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end124:
	.size	pli_alloc, .Lfunc_end124-pli_alloc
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
	bne r3, r0, .LBB125_4
.LBB125_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB125_4
.LBB125_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB125_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB125_3
.LBB125_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end125:
	.size	pli_free, .Lfunc_end125-pli_free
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
	blt r5, r0, .LBB126_2
.LBB126_1:
	addi r1, r0, -1
	bgt r13, r1, .LBB126_5
.LBB126_2:
	lui r7, %hi(.L.str.36)
	addi r7, r7, %lo(.L.str.36)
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
	ble r1, r14, .LBB126_5
.LBB126_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB126_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r14, .LBB126_4
.LBB126_5:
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
.Lfunc_end126:
	.size	pli_ctl_alloc, .Lfunc_end126-pli_ctl_alloc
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
	bne r1, r0, .LBB127_4
.LBB127_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB127_4
.LBB127_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB127_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB127_3
.LBB127_4:
	ldw r1, r11+0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end127:
	.size	pli_ctl_cur, .Lfunc_end127-pli_ctl_cur
                                        # -- End function
	.globl	pli_ctl_free                    # -- Begin function pli_ctl_free
	.p2align	2
	.type	pli_ctl_free,@function
pli_ctl_free:                           # @pli_ctl_free
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+0
	beq r3, r0, .LBB128_2
.LBB128_1:
	ldw r4, r3+0
	stw r1+0, r4
	jal r0, free
.LBB128_2:
	jalr r0, r31, 0
.Lfunc_end128:
	.size	pli_ctl_free, .Lfunc_end128-pli_ctl_free
                                        # -- End function
	.globl	pli_ctl_count                   # -- Begin function pli_ctl_count
	.p2align	2
	.type	pli_ctl_count,@function
pli_ctl_count:                          # @pli_ctl_count
# %bb.0:
	addi r1, r0, -1
.LBB129_1:
	ldw r3, r3+0
	addi r1, r1, 1
	bne r3, r0, .LBB129_1
.LBB129_2:
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_ctl_count, .Lfunc_end129-pli_ctl_count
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
	ble r3, r4, .LBB130_5
.LBB130_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.38)
	addi r13, r13, %lo(.L.str.38)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 52
	jal r0, .LBB130_3
.LBB130_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB130_5
.LBB130_3:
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
	ble r1, r16, .LBB130_2
.LBB130_4:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r21
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r16, .LBB130_4
	jal r0, .LBB130_2
.LBB130_5:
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
.Lfunc_end130:
	.size	pli_area_alloc, .Lfunc_end130-pli_area_alloc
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
	blt r14, r0, .LBB131_2
.LBB131_1:
	ldw r1, r11+0
	blt r14, r1, .LBB131_5
.LBB131_2:
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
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
	ble r1, r13, .LBB131_5
.LBB131_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB131_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r16+%lo(on_st)
	ldw r3, r15+%lo(on_n)
	mul r3, r3, r17
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r13, .LBB131_4
.LBB131_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB131_7
.LBB131_6:
	stw r11+4, r14
.LBB131_7:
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
.Lfunc_end131:
	.size	pli_area_free, .Lfunc_end131-pli_area_free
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
	bge r4, r14, .LBB132_3
.LBB132_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB132_2:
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
	blt r11, r14, .LBB132_2
.LBB132_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end132:
	.size	pli_replicate, .Lfunc_end132-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end133:
	.size	pli_area_init, .Lfunc_end133-pli_area_init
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
	ble r5, r1, .LBB134_5
.LBB134_1:
	lui r14, %hi(.L.str.40)
	addi r14, r14, %lo(.L.str.40)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 52
	jal r0, .LBB134_3
.LBB134_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB134_5
.LBB134_3:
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
	ble r1, r17, .LBB134_2
.LBB134_4:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r19+%lo(on_st)
	ldw r3, r18+%lo(on_n)
	mul r3, r3, r20
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r17, .LBB134_4
	jal r0, .LBB134_2
.LBB134_5:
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
.Lfunc_end134:
	.size	pli_area_copy, .Lfunc_end134-pli_area_copy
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
	ble r1, r11, .LBB135_3
.LBB135_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB135_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB135_2
.LBB135_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end135:
	.size	pli_select_error, .Lfunc_end135-pli_select_error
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
	ble r1, r11, .LBB136_3
.LBB136_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB136_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB136_2
.LBB136_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end136:
	.size	pli_no_return, .Lfunc_end136-pli_no_return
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
	srli r1, r5, 31
	stw sp+140, r1
	stw sp+144, r0
	lui r3, 838861
	beq r5, r0, .LBB137_3
.LBB137_1:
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
.LBB137_2:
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
	bne r18, r0, .LBB137_2
	jal r0, .LBB137_4
.LBB137_3:
	add r1, r0, r0
.LBB137_4:
	add r4, r0, r0
	stw sp+148, r0
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r17, r0, 0
	add r10, r0, r0
.LBB137_5:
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
	bne r16, r0, .LBB137_5
.LBB137_6:
	addi r15, r13, 3
	addi r18, r0, 1
	addi r1, sp, 92
	blt r15, r18, .LBB137_9
.LBB137_7:
	addi r4, r0, 32
	add r6, r15, r0
.LBB137_8:
	stb r1+0, r4
	addi r6, r6, -1
	addi r1, r1, 1
	bne r6, r0, .LBB137_8
.LBB137_9:
	addi r1, sp, 92
	add r1, r1, r13
	addi r6, sp, 232
	add r7, r0, r0
.LBB137_10:
	ldbu r4, r6+0
	add r8, r1, r7
	stb r8+2, r4
	addi r4, r7, -1
	add r8, r3, r7
	addi r6, r6, 1
	add r7, r4, r0
	bne r8, r18, .LBB137_10
.LBB137_11:
	addi r19, r0, -1
	bgt r5, r19, .LBB137_14
.LBB137_12:
	add r1, r13, r4
	addi r1, r1, 3
	blt r1, r18, .LBB137_14
.LBB137_13:
	addi r1, sp, 92
	add r1, r1, r13
	add r1, r1, r4
	addi r3, r0, 45
	stb r1+2, r3
.LBB137_14:
	addi r16, sp, 232
	addi r4, sp, 140
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r4, sp+236
	blt r4, r18, .LBB137_17
.LBB137_15:
	addi r1, sp, 232
	addi r5, r1, 11
	addi r6, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB137_16:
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
	bgtu r7, r18, .LBB137_16
	jal r0, .LBB137_18
.LBB137_17:
	add r1, r0, r0
	add r3, r0, r0
.LBB137_18:
	addi r4, r0, 64
	slt r4, r14, r4
	sub r4, r0, r4
	xori r5, r14, 64
	and r4, r5, r4
	xori r9, r4, 64
	addi r4, sp, 28
	blt r14, r18, .LBB137_21
.LBB137_19:
	addi r5, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
.LBB137_20:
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
	bne r5, r19, .LBB137_20
.LBB137_21:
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
.Lfunc_end137:
	.size	pli_eout_int, .Lfunc_end137-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI138_0,@object
.LCPI138_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI138_0, 8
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
	bleu r3, r19, .LBB138_1
	jal r0, .LBB138_188
.LBB138_1:
	add r15, r7, r0
	add r16, r6, r0
	ldw r17, r4+4
	ldw r18, r4+8
	ldw r12, r4+20
	slli r3, r3, 2
	lui r6, %hi(.LJTI138_0)
	addi r6, r6, %lo(.LJTI138_0)
	add r3, r6, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB138_2:
	addi r14, r0, 0
	sgt r15, r18, r14
	sub r1, r0, r15
	and r13, r18, r1
	ldw r1, r5+0
	beq r1, r0, .LBB138_43
.LBB138_3:
	ldw r3, r5+4
	addi r1, r0, 1
	blt r3, r1, .LBB138_51
.LBB138_4:
	addi r1, r5, 12
	addi r4, r3, -1
.LBB138_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r16, r4, r14
	bne r4, r0, .LBB138_7
.LBB138_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB138_5
.LBB138_7:
	ldw r1, r5+8
	ble r1, r13, .LBB138_58
	jal r0, .LBB138_52
.LBB138_8:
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
	blt r16, r3, .LBB138_37
.LBB138_9:
	add r14, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.82)
	addi r18, r18, %lo(.L.str.82)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB138_11
.LBB138_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB138_38
.LBB138_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB138_13
.LBB138_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB138_10
.LBB138_13:
	slli r3, r3, 1
	bge r1, r13, .LBB138_12
.LBB138_14:
	add r5, r14, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB138_12
.LBB138_15:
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
	beq r1, r0, .LBB138_41
.LBB138_16:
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
	bge r12, r1, .LBB138_17
	jal r0, .LBB138_188
.LBB138_17:
	addi r13, sp, 64
.LBB138_18:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB138_18
	jal r0, .LBB138_188
.LBB138_19:
	addi r1, r0, 0
	slt r1, r17, r1
	xor r3, r15, r17
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r17, r1
	addi r1, r0, 1
	bge r12, r1, .LBB138_20
	jal r0, .LBB138_188
.LBB138_20:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB138_22
.LBB138_21:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB138_22
	jal r0, .LBB138_188
.LBB138_22:
	add r4, r13, r0
	bge r14, r15, .LBB138_21
.LBB138_23:
	add r1, r16, r14
	ldbu r4, r1+0
	jal r0, .LBB138_21
.LBB138_24:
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
	lui r14, %hi(.LCPI138_0)
	addi r14, r14, %lo(.LCPI138_0)
	add r16, r10, r0
	beq r10, r0, .LBB138_44
.LBB138_25:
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
	lui r5, %hi(.L.str.120)
	addi r5, r5, %lo(.L.str.120)
	addi r13, sp, 64
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r3, r13, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB138_27
.LBB138_26:
	addi r3, r3, 1
.LBB138_27:
	ldbu r6, r3+-1
	beq r6, r1, .LBB138_26
.LBB138_28:
	beq r6, r0, .LBB138_35
.LBB138_29:
	beq r6, r4, .LBB138_35
.LBB138_30:
	addi r7, r5, 1
	addi r8, sp, 24
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB138_26
.LBB138_31:
	ldw r1, r11+168
	beq r1, r0, .LBB138_48
.LBB138_32:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.119)
	addi r7, r7, %lo(.L.str.119)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB138_188
.LBB138_33:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB138_34:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB138_34
	jal r0, .LBB138_188
.LBB138_35:
	addi r1, sp, 24
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB138_83
.LBB138_36:
	jal r31, atoi
	add r13, r1, r0
	jal r0, .LBB138_84
.LBB138_37:
	add r16, r0, r0
.LBB138_38:
	ble r15, r16, .LBB138_188
.LBB138_39:
	sub r13, r15, r16
	addi r12, r0, 32
.LBB138_40:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB138_40
	jal r0, .LBB138_188
.LBB138_41:
	addi r4, r0, 63
.LBB138_42:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB138_188
.LBB138_43:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB138_58
	jal r0, .LBB138_52
.LBB138_44:
	addi r3, sp, 64
	addi r1, r0, 92
	add r13, r5, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, memcpy
	ldw r5, sp+68
	addi r6, r0, 1
	blt r5, r6, .LBB138_85
.LBB138_45:
	addi r1, sp, 64
	addi r7, r1, 11
	add r1, r13, r0
	add r3, r16, r0
.LBB138_46:
	add r4, r5, r0
	addi r5, r5, -1
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r0, .LBB138_87
.LBB138_47:
	stw sp+68, r5
	bgtu r4, r6, .LBB138_46
	jal r0, .LBB138_86
.LBB138_48:
	addi r1, r0, 1
	blt r15, r1, .LBB138_50
.LBB138_49:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r15, r15, -1
	addi r16, r16, 1
	bne r15, r0, .LBB138_49
.LBB138_50:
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
.LBB138_51:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB138_58
.LBB138_52:
	addi r3, r0, -1
	xor r3, r13, r3
	add r1, r1, r3
	ldw r3, r5+4
	bge r1, r3, .LBB138_58
.LBB138_53:
	addi r20, r5, 12
	add r1, r20, r1
	ldbu r22, r1+0
	add r3, r5, r0
	add r4, r13, r0
	add r21, r5, r0
	jal r31, dec_rescale
	add r4, r21, r0
	bltu r22, r19, .LBB138_59
.LBB138_54:
	ldw r1, r4+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r5, r0, 80
	add r6, r0, r0
.LBB138_55:
	beq r1, r6, .LBB138_140
.LBB138_56:
	add r7, r20, r6
	ldbu r8, r7+0
	bleu r8, r3, .LBB138_141
.LBB138_57:
	stb r7+0, r0
	addi r6, r6, 1
	bne r6, r5, .LBB138_55
	jal r0, .LBB138_59
.LBB138_58:
	add r3, r5, r0
	add r4, r13, r0
	add r14, r5, r0
	jal r31, dec_rescale
	add r4, r14, r0
.LBB138_59:
	ldw r1, r4+4
	addi r14, r0, 1
	blt r1, r14, .LBB138_63
.LBB138_60:
	addi r3, r4, 11
.LBB138_61:
	add r5, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB138_65
.LBB138_62:
	addi r1, r5, -1
	stw r4+4, r1
	bgtu r5, r14, .LBB138_61
	jal r0, .LBB138_64
.LBB138_63:
	bne r1, r0, .LBB138_65
.LBB138_64:
	stw r4+0, r0
.LBB138_65:
	addi r1, r17, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB138_69
.LBB138_66:
	blt r17, r14, .LBB138_188
.LBB138_67:
	addi r12, r0, 42
.LBB138_68:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_68
	jal r0, .LBB138_188
.LBB138_69:
	or  r1, r15, r16
	beq r1, r0, .LBB138_77
.LBB138_70:
	ble r18, r0, .LBB138_120
.LBB138_71:
	beq r16, r0, .LBB138_122
.LBB138_72:
	addi r1, r13, 2
	ble r17, r1, .LBB138_142
.LBB138_73:
	addi r1, r0, 17
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r5, r3, -2
	sub r1, r5, r13
	ble r1, r0, .LBB138_142
.LBB138_74:
	sub r5, r17, r5
	addi r6, r0, 3
	blt r5, r6, .LBB138_189
.LBB138_75:
	sub r3, r17, r3
	addi r6, r0, 66
	add r5, r0, r0
.LBB138_76:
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
	bne r3, r5, .LBB138_76
	jal r0, .LBB138_190
.LBB138_77:
	addi r1, r0, 15
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r17, r3
	addi r5, r3, -1
	beq r1, r0, .LBB138_80
.LBB138_78:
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
.LBB138_79:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r8, r0, .LBB138_79
.LBB138_80:
	beq r5, r0, .LBB138_133
.LBB138_81:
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
.LBB138_82:
	add r7, r5, r1
	stb r7+0, r3
	addi r1, r1, 1
	bne r1, r6, .LBB138_82
	jal r0, .LBB138_132
.LBB138_83:
	add r13, r0, r0
.LBB138_84:
	add r1, r19, r0
	add r3, r16, r0
	jal r0, .LBB138_91
.LBB138_85:
	add r6, r0, r0
	add r1, r13, r0
	add r3, r16, r0
	bne r5, r0, .LBB138_90
.LBB138_86:
	lui r4, %hi(.L.str.121)
	addi r4, r4, %lo(.L.str.121)
	addi r3, sp, 24
	jal r31, strcpy
	add r3, r16, r0
	add r1, r13, r0
	add r13, r0, r0
	jal r0, .LBB138_91
.LBB138_87:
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
.LBB138_88:
	ldbu r9, r7+0
	addi r9, r9, 48
	stb r8+0, r9
	addi r6, r6, -1
	addi r8, r8, 1
	addi r7, r7, -1
	bne r6, r0, .LBB138_88
.LBB138_89:
	addi r6, r5, 1
	add r5, r4, r0
.LBB138_90:
	addi r4, sp, 24
	add r4, r4, r6
	stb r4+0, r0
	ldw r4, sp+72
	addi r6, r0, -1
	xor r4, r4, r6
	add r13, r5, r4
.LBB138_91:
	beq r3, r0, .LBB138_93
.LBB138_92:
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r19, r20, r4
	jal r0, .LBB138_99
.LBB138_93:
	ldw r3, r1+0
	beq r3, r0, .LBB138_98
.LBB138_94:
	ldw r3, r1+4
	addi r19, r0, 1
	blt r3, r19, .LBB138_98
.LBB138_95:
	addi r1, r1, 12
.LBB138_96:
	ldbu r4, r1+0
	bne r4, r0, .LBB138_99
.LBB138_97:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB138_96
.LBB138_98:
	add r19, r0, r0
.LBB138_99:
	addi r23, r0, 1
	addi r1, sp, 24
	addi r21, r0, 48
	jal r0, .LBB138_101
.LBB138_100:
	addi r1, r1, 1
.LBB138_101:
	ldbu r3, r1+0
	beq r3, r21, .LBB138_100
.LBB138_102:
	beq r3, r0, .LBB138_104
.LBB138_103:
	add r23, r0, r0
	jal r0, .LBB138_100
.LBB138_104:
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
	blt r22, r14, .LBB138_109
.LBB138_105:
	add r3, r0, r0
	jal r0, .LBB138_107
.LBB138_106:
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
	beq r18, r3, .LBB138_109
.LBB138_107:
	add r4, r21, r0
	bge r3, r1, .LBB138_106
.LBB138_108:
	addi r4, sp, 24
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB138_106
.LBB138_109:
	xor r16, r15, r16
	add r15, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB138_149
.LBB138_110:
	addi r3, sp, 24
	jal r31, strlen
	ble r1, r18, .LBB138_147
.LBB138_111:
	addi r1, sp, 24
	add r1, r1, r18
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB138_147
.LBB138_112:
	blt r22, r14, .LBB138_119
.LBB138_113:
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
.LBB138_114:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB138_146
.LBB138_115:
	stb r5+0, r21
	addi r1, r1, -1
	bgt r1, r0, .LBB138_114
.LBB138_116:
	beq r22, r14, .LBB138_119
.LBB138_117:
	add r1, r18, r0
.LBB138_118:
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
	bgt r1, r14, .LBB138_118
.LBB138_119:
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
	jal r0, .LBB138_148
.LBB138_120:
	bne r17, r14, .LBB138_127
.LBB138_121:
	addi r4, r0, 42
	jal r0, .LBB138_42
.LBB138_122:
	addi r1, r13, 1
	ble r17, r1, .LBB138_144
.LBB138_123:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r13
	ble r3, r14, .LBB138_144
.LBB138_124:
	addi r3, r3, -2
	sub r1, r17, r1
	blt r1, r14, .LBB138_195
.LBB138_125:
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
.LBB138_126:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB138_126
	jal r0, .LBB138_196
.LBB138_127:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r17, r1
	beq r3, r0, .LBB138_130
.LBB138_128:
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
.LBB138_129:
	stb r5+0, r6
	addi r5, r5, 1
	addi r3, r3, -1
	bne r3, r0, .LBB138_129
.LBB138_130:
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
.LBB138_131:
	add r7, r3, r1
	stb r7+0, r5
	addi r1, r1, 1
	bne r1, r6, .LBB138_131
.LBB138_132:
	add r1, r17, r1
.LBB138_133:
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
.LBB138_134:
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
	beq r1, r0, .LBB138_138
.LBB138_135:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1388
	blt r12, r14, .LBB138_188
.LBB138_136:
	addi r13, sp, 64
.LBB138_137:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB138_137
	jal r0, .LBB138_188
.LBB138_138:
	addi r12, r0, 42
.LBB138_139:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_139
	jal r0, .LBB138_188
.LBB138_140:
	add r3, r20, r1
	addi r5, r0, 1
	stb r3+0, r5
	addi r1, r1, 1
	stw r4+4, r1
	jal r0, .LBB138_59
.LBB138_141:
	addi r1, r8, 1
	stb r7+0, r1
	jal r0, .LBB138_59
.LBB138_142:
	addi r12, r0, 42
.LBB138_143:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_143
	jal r0, .LBB138_188
.LBB138_144:
	addi r12, r0, 42
.LBB138_145:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_145
	jal r0, .LBB138_188
.LBB138_146:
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
.LBB138_147:
	add r15, r13, r0
.LBB138_148:
	add r20, r19, r0
.LBB138_149:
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
	bgtu r4, r5, .LBB138_153
.LBB138_150:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB138_154
.LBB138_151:
	addi r4, r0, 4
	ble r3, r4, .LBB138_154
.LBB138_152:
	addi r3, r3, -5
	addi r13, r0, 3
	jal r0, .LBB138_162
.LBB138_153:
	addi r4, r0, 3
	bgt r3, r4, .LBB138_161
.LBB138_154:
	beq r12, r0, .LBB138_158
.LBB138_155:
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
	ble r1, r12, .LBB138_158
.LBB138_156:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB138_157:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB138_157
.LBB138_158:
	blt r17, r14, .LBB138_188
.LBB138_159:
	addi r12, r0, 42
.LBB138_160:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_160
	jal r0, .LBB138_188
.LBB138_161:
	addi r3, r3, -4
	addi r13, r0, 2
.LBB138_162:
	beq r3, r0, .LBB138_165
.LBB138_163:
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
.LBB138_164:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB138_164
.LBB138_165:
	beq r20, r0, .LBB138_167
.LBB138_166:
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
	jal r0, .LBB138_168
.LBB138_167:
	add r4, r3, r0
.LBB138_168:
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
.LBB138_169:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB138_169
.LBB138_170:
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
	beq r16, r0, .LBB138_176
.LBB138_171:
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
	blt r16, r14, .LBB138_175
.LBB138_172:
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
.LBB138_173:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r16, r5, .LBB138_173
.LBB138_174:
	add r1, r1, r5
.LBB138_175:
	addi r1, r1, 2
	jal r0, .LBB138_177
.LBB138_176:
	addi r1, r1, 1
.LBB138_177:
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
	beq r1, r0, .LBB138_185
.LBB138_178:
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
	blt r12, r14, .LBB138_181
.LBB138_179:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1132
.LBB138_180:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB138_180
.LBB138_181:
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
.LBB138_182:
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
	bgtu r7, r14, .LBB138_182
.LBB138_183:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
.LBB138_184:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r12, r12, 1
	bne r13, r0, .LBB138_184
	jal r0, .LBB138_188
.LBB138_185:
	blt r17, r14, .LBB138_188
.LBB138_186:
	addi r12, r0, 42
.LBB138_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB138_187
.LBB138_188:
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
.LBB138_189:
	add r5, r0, r0
.LBB138_190:
	addi r6, r0, 45
.LBB138_191:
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
	bne r1, r0, .LBB138_191
.LBB138_192:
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
.LBB138_193:
	add r7, r1, r6
	stb r7+3, r5
	addi r6, r6, 1
	bne r18, r6, .LBB138_193
.LBB138_194:
	add r1, r3, r6
	addi r5, r1, 3
	jal r0, .LBB138_134
.LBB138_195:
	add r1, r0, r0
.LBB138_196:
	beq r3, r0, .LBB138_199
.LBB138_197:
	addi r5, r0, 90
.LBB138_198:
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
	bne r3, r0, .LBB138_198
.LBB138_199:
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
.LBB138_200:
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
	bne r18, r0, .LBB138_200
	jal r0, .LBB138_134
.Lfunc_end138:
	.size	eout, .Lfunc_end138-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI138_0,@object
.LJTI138_0:
	.word	.LBB138_2
	.word	.LBB138_24
	.word	.LBB138_15
	.word	.LBB138_19
	.word	.LBB138_8
	.word	.LBB138_31
	.size	.LJTI138_0, 24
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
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
	beq r3, r0, .LBB139_4
.LBB139_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB139_2:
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
	bgtu r9, r8, .LBB139_2
.LBB139_3:
	addi r3, r7, 1
	jal r0, .LBB139_5
.LBB139_4:
	addi r3, r0, 1
.LBB139_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB139_11
.LBB139_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB139_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB139_7
.LBB139_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB139_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB139_12
.LBB139_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB139_9
.LBB139_11:
	stw sp+128, r0
.LBB139_12:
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
	blt r5, r4, .LBB139_15
.LBB139_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB139_14:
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
	bgtu r8, r4, .LBB139_14
	jal r0, .LBB139_16
.LBB139_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB139_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB139_19
.LBB139_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB139_18:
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
	bne r4, r10, .LBB139_18
.LBB139_19:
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
.Lfunc_end139:
	.size	pli_eout_dec, .Lfunc_end139-pli_eout_dec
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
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
	beq r3, r0, .LBB140_4
.LBB140_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB140_2:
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
	bgtu r7, r6, .LBB140_2
.LBB140_3:
	addi r3, r5, 1
	jal r0, .LBB140_5
.LBB140_4:
	addi r3, r0, 1
.LBB140_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+96, r3
	beq r16, r0, .LBB140_11
.LBB140_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB140_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB140_7
.LBB140_8:
	addi r1, sp, 92
	addi r1, r1, 11
	addi r4, r0, 1
.LBB140_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB140_12
.LBB140_10:
	addi r3, r5, -1
	stw sp+96, r3
	bgtu r5, r4, .LBB140_9
.LBB140_11:
	stw sp+92, r0
.LBB140_12:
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
	blt r5, r4, .LBB140_15
.LBB140_13:
	addi r1, sp, 184
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB140_14:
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
	bgtu r8, r4, .LBB140_14
	jal r0, .LBB140_16
.LBB140_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB140_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB140_19
.LBB140_17:
	addi r4, r9, -1
	addi r5, sp, 28
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB140_18:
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
	bne r4, r10, .LBB140_18
.LBB140_19:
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
.Lfunc_end140:
	.size	pli_eout_pic, .Lfunc_end140-pli_eout_pic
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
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
	blt r5, r4, .LBB141_3
.LBB141_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB141_2:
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
	bgtu r8, r4, .LBB141_2
	jal r0, .LBB141_4
.LBB141_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB141_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB141_7
.LBB141_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB141_6:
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
	bne r4, r10, .LBB141_6
.LBB141_7:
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
.Lfunc_end141:
	.size	pli_eout_flt, .Lfunc_end141-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI142_0,@object
.LCPI142_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI142_0, 8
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
	lui r1, %hi(.LCPI142_0)
	addi r1, r1, %lo(.LCPI142_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB142_2
.LBB142_1:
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
.LBB142_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.120)
	addi r5, r5, %lo(.L.str.120)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB142_4
.LBB142_3:
	addi r3, r3, 1
.LBB142_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB142_3
.LBB142_5:
	beq r6, r0, .LBB142_8
.LBB142_6:
	beq r6, r4, .LBB142_8
.LBB142_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB142_3
.LBB142_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB142_10
.LBB142_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB142_11
.LBB142_10:
	add r12, r0, r0
.LBB142_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB142_14
.LBB142_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB142_18
.LBB142_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB142_1
.LBB142_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB142_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB142_17
.LBB142_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB142_15
.LBB142_17:
	stw r11+8, r0
.LBB142_18:
	blt r1, r3, .LBB142_22
.LBB142_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB142_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB142_23
.LBB142_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB142_20
.LBB142_22:
	ldw r4, r11+4
	blt r4, r3, .LBB142_26
.LBB142_23:
	addi r1, r11, 11
.LBB142_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB142_1
.LBB142_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB142_24
	jal r0, .LBB142_27
.LBB142_26:
	bne r4, r0, .LBB142_1
.LBB142_27:
	stw r11+0, r0
	jal r0, .LBB142_1
.Lfunc_end142:
	.size	dec_from_dbl, .Lfunc_end142-dec_from_dbl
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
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
	bgtu r1, r3, .LBB143_3
.LBB143_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB143_3
.LBB143_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
.LBB143_3:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB143_15
.LBB143_4:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB143_10
.LBB143_5:
	blt r11, r16, .LBB143_10
.LBB143_6:
	addi r3, r0, 48
	add r4, r0, r0
.LBB143_7:
	add r5, r12, r4
	ldbu r5, r5+0
	andi r6, r5, 254
	bne r6, r3, .LBB143_12
.LBB143_8:
	addi r6, r4, 1
	add r4, r1, r4
	stb r4+0, r5
	add r4, r6, r0
	bne r11, r6, .LBB143_7
.LBB143_9:
	add r9, r11, r0
.LBB143_10:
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
.LBB143_11:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB143_12:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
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
	ble r1, r11, .LBB143_11
.LBB143_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB143_14:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB143_14
	jal r0, .LBB143_11
.LBB143_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.43)
	addi r4, r4, %lo(.L.str.43)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end143:
	.size	pli_eout_char, .Lfunc_end143-pli_eout_char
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
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
	addi r16, r0, 1
	sgt r1, r6, r16
	sub r1, r0, r1
	xori r3, r6, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB144_9
.LBB144_1:
	add r14, r1, r0
	blt r11, r16, .LBB144_7
.LBB144_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB144_3:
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
	bne r11, r5, .LBB144_3
.LBB144_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB144_8
.LBB144_5:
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
.LBB144_6:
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
	bne r15, r0, .LBB144_6
	jal r0, .LBB144_8
.LBB144_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB144_8:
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
.LBB144_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.43)
	addi r4, r4, %lo(.L.str.43)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end144:
	.size	pli_eout_bits, .Lfunc_end144-pli_eout_bits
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
	ldw r5, r3+168
	addi r3, r0, 11
	beq r4, r3, .LBB145_7
.LBB145_1:
	beq r5, r0, .LBB145_7
.LBB145_2:
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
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
	ble r1, r11, .LBB145_5
.LBB145_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB145_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB145_4
.LBB145_5:
	add r12, r0, r0
.LBB145_6:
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
.LBB145_7:
	addi r1, r0, 1
	beq r5, r1, .LBB145_14
.LBB145_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB145_14
.LBB145_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB145_5
.LBB145_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI145_0)
	addi r4, r4, %lo(.LJTI145_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB145_11:
	addi r1, r0, 1
	blt r13, r1, .LBB145_5
.LBB145_12:
	addi r14, r0, 32
.LBB145_13:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB145_13
	jal r0, .LBB145_6
.LBB145_14:
	addi r1, r0, 16
	beq r4, r1, .LBB145_31
.LBB145_15:
	addi r1, r0, 12
	beq r4, r1, .LBB145_25
.LBB145_16:
	bne r4, r3, .LBB145_43
.LBB145_17:
	addi r1, r0, 1
	blt r13, r1, .LBB145_5
.LBB145_18:
	addi r16, r0, -2
	addi r12, r0, -1
	add r15, r0, r0
	jal r0, .LBB145_21
.LBB145_19:
	addi r15, r15, -1
.LBB145_20:
	addi r15, r15, 1
	bge r15, r13, .LBB145_5
.LBB145_21:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB145_19
.LBB145_22:
	bne r1, r12, .LBB145_20
.LBB145_23:
	beq r15, r0, .LBB145_46
.LBB145_24:
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r14, r0
	add r6, r0, r0
	jal r31, pli_raise
	jal r0, .LBB145_6
.LBB145_25:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB145_28
.LBB145_26:
	addi r12, r12, -1
.LBB145_27:
	ble r12, r0, .LBB145_5
.LBB145_28:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB145_26
.LBB145_29:
	bne r1, r14, .LBB145_27
.LBB145_30:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB145_5
.LBB145_31:
	add r3, r11, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB145_46
.LBB145_32:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r13, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB145_38
.LBB145_33:
	ldw r1, r11+140
	blt r1, r13, .LBB145_39
.LBB145_34:
	addi r14, r0, -2
.LBB145_35:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r14, .LBB145_38
.LBB145_36:
	bne r1, r12, .LBB145_35
.LBB145_37:
	add r3, r11, r0
	jal r31, end_of_data
.LBB145_38:
	add r1, r0, r0
.LBB145_39:
	addi r3, r13, -1
	bge r1, r3, .LBB145_5
.LBB145_40:
	xor r1, r1, r12
	add r13, r1, r13
	addi r14, r0, -3
.LBB145_41:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r14, .LBB145_5
.LBB145_42:
	add r3, r11, r0
	jal r31, in_next
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB145_41
	jal r0, .LBB145_6
.LBB145_43:
	lui r7, %hi(.L.str.47)
	addi r7, r7, %lo(.L.str.47)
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
	ble r1, r11, .LBB145_5
.LBB145_44:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB145_45:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB145_45
	jal r0, .LBB145_5
.LBB145_46:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB145_6
.LBB145_47:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB145_5
.LBB145_48:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, pli_put_line
	jal r0, .LBB145_5
.LBB145_49:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB145_5
.LBB145_50:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB145_5
.LBB145_51:
	blt r13, r1, .LBB145_53
.LBB145_52:
	ldw r3, r11+12
	ble r13, r3, .LBB145_54
.LBB145_53:
	add r13, r1, r0
.LBB145_54:
	ldw r1, r11+0
	addi r14, r13, -1
	bge r1, r14, .LBB145_57
.LBB145_55:
	addi r13, r0, 32
.LBB145_56:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB145_56
	jal r0, .LBB145_6
.LBB145_57:
	bltu r1, r13, .LBB145_5
.LBB145_58:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r14, .LBB145_5
.LBB145_59:
	addi r13, r0, 32
.LBB145_60:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB145_60
	jal r0, .LBB145_6
.Lfunc_end145:
	.size	pli_fmt_ctl, .Lfunc_end145-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI145_0,@object
.LJTI145_0:
	.word	.LBB145_11
	.word	.LBB145_50
	.word	.LBB145_48
	.word	.LBB145_49
	.word	.LBB145_47
	.word	.LBB145_51
	.size	.LJTI145_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB146_27
.LBB146_1:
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
	blt r1, r12, .LBB146_6
.LBB146_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB146_4
.LBB146_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB146_7
.LBB146_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB146_3
.LBB146_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB146_3
.LBB146_6:
	add r5, r0, r0
.LBB146_7:
	bge r5, r13, .LBB146_13
.LBB146_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB146_26
.LBB146_9:
	ldw r3, r11+28
	beq r3, r12, .LBB146_26
.LBB146_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB146_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB146_23
.LBB146_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB146_11
	jal r0, .LBB146_26
.LBB146_13:
	blt r13, r12, .LBB146_26
.LBB146_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB146_16
.LBB146_15:
	addi r16, r16, 1
	beq r16, r13, .LBB146_26
.LBB146_16:
	ldw r1, r11+24
	blt r1, r12, .LBB146_15
.LBB146_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB146_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB146_20
.LBB146_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB146_18
	jal r0, .LBB146_15
.LBB146_20:
	blt r5, r0, .LBB146_15
.LBB146_21:
	addi r17, r5, -1
.LBB146_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB146_22
	jal r0, .LBB146_15
.LBB146_23:
	blt r5, r0, .LBB146_26
.LBB146_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB146_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB146_25
.LBB146_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB146_27:
	jalr r0, r31, 0
.Lfunc_end146:
	.size	tab, .Lfunc_end146-tab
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
	addi sp, sp, -1264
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
	stw r1+1268, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1264, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1260, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1256, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1252, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1248, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1244, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1240, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1236, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1232, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1228, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1224, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1220, r23
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1216, r24
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1212, r25
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1208, r26
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1204, r27
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1200, r28
	add r12, r6, r0
	add r13, r5, r0
	add r11, r3, r0
	ldw r25, r4+0
	addi r1, r0, 6
	bne r25, r1, .LBB147_5
.LBB147_1:
	ldw r1, r11+168
	beq r1, r0, .LBB147_20
.LBB147_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.119)
	addi r7, r7, %lo(.L.str.119)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r16, r0, -1
	ble r1, r11, .LBB147_129
.LBB147_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB147_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB147_4
	jal r0, .LBB147_129
.LBB147_5:
	ldw r23, r4+8
	ldw r17, r4+16
	addi r21, r0, 3
	bne r25, r21, .LBB147_11
.LBB147_6:
	ldw r14, r4+12
	add r3, r14, r0
	jal r31, strlen
	addi r3, sp, 60
	add r4, r14, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB147_125
.LBB147_7:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r14, r1+0
	addi r24, r0, -1
	bgt r14, r24, .LBB147_12
.LBB147_8:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.122)
	addi r7, r7, %lo(.L.str.122)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB147_125
.LBB147_9:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB147_10:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB147_10
	jal r0, .LBB147_125
.LBB147_11:
	ldw r14, r4+4
	addi r24, r0, -1
	ble r14, r24, .LBB147_8
.LBB147_12:
	beq r14, r0, .LBB147_32
.LBB147_13:
	addi r16, r0, -2
	lui r19, %hi(tokcap)
	lui r18, %hi(tokb)
	addi r26, r0, 0
	add r15, r0, r0
	add r20, r0, r0
	jal r0, .LBB147_16
.LBB147_14:
	addi r4, r15, 1
	add r3, r3, r15
	stb r3+0, r1
	addi r20, r20, 1
	add r15, r4, r0
.LBB147_15:
	bge r20, r14, .LBB147_26
.LBB147_16:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB147_15
.LBB147_17:
	beq r1, r24, .LBB147_39
.LBB147_18:
	addi r5, r15, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r18+%lo(tokb)
	blt r5, r4, .LBB147_14
.LBB147_19:
	seq r5, r4, r26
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
	stw r18+%lo(tokb), r3
	bne r3, r0, .LBB147_14
	jal r0, .LBB147_38
.LBB147_20:
	add r3, r11, r0
	jal r31, in_peek
	addi r16, r0, -1
	beq r1, r16, .LBB147_33
.LBB147_21:
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	addi r1, r0, -3
	bleu r14, r1, .LBB147_34
.LBB147_22:
	add r15, r0, r0
.LBB147_23:
	addi r5, r15, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r14, %hi(tokb)
	ldw r1, r14+%lo(tokb)
	blt r5, r4, .LBB147_25
.LBB147_24:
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
	stw r14+%lo(tokb), r1
	beq r1, r0, .LBB147_38
.LBB147_25:
	add r3, r1, r15
	stb r3+0, r0
	stw r13+0, r1
	stw r12+0, r15
	jal r0, .LBB147_31
.LBB147_26:
	ldw r1, r18+%lo(tokb)
	add r1, r1, r15
	stb r1+0, r0
	lui r27, %hi(ein.vcap)
	ldw r1, r27+%lo(ein.vcap)
	slli r3, r15, 2
	addi r4, r3, 80
	lui r22, %hi(ein.vb)
	bge r1, r4, .LBB147_28
.LBB147_27:
	stw r27+%lo(ein.vcap), r4
	ldw r3, r22+%lo(ein.vb)
	jal r31, realloc
	stw r22+%lo(ein.vb), r1
	beq r1, r0, .LBB147_38
.LBB147_28:
	addi r16, r15, 1
	add r3, r16, r0
	jal r31, malloc
	beq r1, r0, .LBB147_38
.LBB147_29:
	add r14, r1, r0
	ldw r4, r18+%lo(tokb)
	add r3, r1, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r1, sp, 60
	addi r3, r0, 4
	bne r25, r3, .LBB147_43
.LBB147_30:
	ldw r3, r22+%lo(ein.vb)
	add r4, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	stw r12+0, r15
	ldw r1, r22+%lo(ein.vb)
	stw r13+0, r1
	add r3, r14, r0
	jal r31, free
.LBB147_31:
	addi r16, r0, 1
	jal r0, .LBB147_128
.LBB147_32:
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r13+0, r1
	stw r12+0, r0
	addi r1, r0, 5
	seq r1, r25, r1
	addi r3, r0, 4
	seq r3, r25, r3
	sub r3, r0, r3
	andi r3, r3, 2
	xori r4, r3, 3
	sub r1, r0, r1
	addi r3, r3, 1
	and r1, r3, r1
	xor r16, r4, r1
	jal r0, .LBB147_128
.LBB147_33:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB147_129
.LBB147_34:
	lui r16, %hi(tokcap)
	lui r17, %hi(tokb)
	addi r18, r0, -2
	addi r19, r0, 0
	add r20, r0, r0
	jal r0, .LBB147_36
.LBB147_35:
	addi r15, r20, 1
	add r1, r1, r20
	stb r1+0, r14
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	add r20, r15, r0
	bgeu r1, r18, .LBB147_23
.LBB147_36:
	addi r4, r20, 2
	ldw r3, r16+%lo(tokcap)
	ldw r1, r17+%lo(tokb)
	blt r4, r3, .LBB147_35
.LBB147_37:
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
	bne r1, r0, .LBB147_35
.LBB147_38:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.80)
	addi r4, r4, %lo(.L.str.80)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB147_39:
	beq r20, r0, .LBB147_124
.LBB147_40:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.123)
	addi r7, r7, %lo(.L.str.123)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB147_125
.LBB147_41:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB147_42:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB147_42
	jal r0, .LBB147_125
.LBB147_43:
	seq r3, r25, r21
	lui r4, 4
	stw sp+24, r4
	addi r4, r4, 1036
	add r1, r1, r4
	ldw r19, r1+0
	addi r5, r0, 1
	sgt r1, r17, r5
	sub r1, r0, r1
	xori r4, r17, 1
	and r1, r4, r1
	xori r4, r1, 1
	stw sp+32, r5
	sll r1, r5, r4
	stw sp+56, r1
	sub r1, r0, r3
	andi r1, r1, 55
	xori r1, r1, 604
	stw sp+44, r1
	stw sp+52, r4
	addi r1, r4, -1
	stw sp+48, r1
	addi r17, r25, -1
	addi r16, r0, 2
	addi fp, r0, 32
	addi r1, r0, 45
	stw sp+28, r1
	add r18, r14, r0
	stw sp+40, r19
	stw sp+36, r17
	lui r20, %hi(.L.str.82)
	addi r20, r20, %lo(.L.str.82)
	bltu r17, r16, .LBB147_66
.LBB147_44:
	beq r25, r21, .LBB147_49
.LBB147_45:
	addi r1, r0, 5
	bne r25, r1, .LBB147_89
.LBB147_46:
	add r28, r0, r0
	addi r1, r0, 1
	blt r15, r1, .LBB147_52
.LBB147_47:
	add r1, r18, r28
	ldbu r1, r1+0
	bne r1, fp, .LBB147_52
.LBB147_48:
	addi r28, r28, 1
	bne r15, r28, .LBB147_47
	jal r0, .LBB147_126
.LBB147_49:
	bne r15, r19, .LBB147_51
.LBB147_50:
	addi r3, sp, 60
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1136
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1120
	add r4, r18, r0
	add r5, r19, r0
	jal r31, pic_valid
	bne r1, r0, .LBB147_131
.LBB147_51:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r15
	ldw r5, sp+44
	jal r0, .LBB147_93
.LBB147_52:
	bge r28, r15, .LBB147_60
.LBB147_53:
	add r17, r0, r0
.LBB147_54:
	add r1, r18, r28
	ldbu r3, r1+0
	beq r3, fp, .LBB147_61
.LBB147_55:
	jal r31, toupper
	add r19, r1, r0
	add r3, r20, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r26
	sne r4, r19, r26
	sub r1, r1, r20
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r3, r1, r24
	blt r3, r0, .LBB147_89
.LBB147_56:
	ldw r1, sp+56
	bge r3, r1, .LBB147_89
.LBB147_57:
	ldw r4, r22+%lo(ein.vb)
	ldw r1, sp+52
	add r1, r17, r1
	add r4, r4, r17
	ldw r5, sp+48
.LBB147_58:
	srl r6, r3, r5
	andi r6, r6, 1
	seq r6, r6, r26
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r24, .LBB147_58
.LBB147_59:
	addi r28, r28, 1
	add r17, r1, r0
	bne r28, r15, .LBB147_54
	jal r0, .LBB147_127
.LBB147_60:
	add r1, r0, r0
	jal r0, .LBB147_62
.LBB147_61:
	add r1, r17, r0
.LBB147_62:
	bge r28, r15, .LBB147_65
.LBB147_63:
	add r3, r18, r28
	ldbu r3, r3+0
	bne r3, fp, .LBB147_65
.LBB147_64:
	addi r28, r28, 1
	bne r15, r28, .LBB147_63
	jal r0, .LBB147_127
.LBB147_65:
	bne r28, r15, .LBB147_89
	jal r0, .LBB147_127
.LBB147_66:
	ldw r1, r27+%lo(ein.vcap)
	slli r3, r15, 1
	addi r4, r3, 80
	ldw r3, r22+%lo(ein.vb)
	bge r1, r4, .LBB147_68
.LBB147_67:
	stw r27+%lo(ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r22+%lo(ein.vb), r1
.LBB147_68:
	ldw r1, sp+32
	blt r15, r1, .LBB147_72
.LBB147_69:
	add r4, r0, r0
.LBB147_70:
	add r1, r18, r4
	ldbu r1, r1+0
	bne r1, fp, .LBB147_73
.LBB147_71:
	addi r4, r4, 1
	bne r15, r4, .LBB147_70
	jal r0, .LBB147_121
.LBB147_72:
	add r4, r0, r0
.LBB147_73:
	beq r4, r15, .LBB147_121
.LBB147_74:
	add r1, r18, r4
	ldbu r1, r1+0
	ldw r5, sp+28
	beq r1, r5, .LBB147_76
.LBB147_75:
	addi r5, r0, 43
	bne r1, r5, .LBB147_77
.LBB147_76:
	ldw r5, sp+28
	sne r5, r1, r5
	addi r4, r4, 1
	blt r4, r15, .LBB147_78
	jal r0, .LBB147_89
.LBB147_77:
	ldw r5, sp+32
	bge r4, r15, .LBB147_89
.LBB147_78:
	add r1, r0, r0
	add r6, r0, r0
	add r9, r0, r0
	jal r0, .LBB147_81
.LBB147_79:
	addi r7, r1, 1
	addi r17, sp, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r8, r17, 1136
	add r1, r8, r1
	stb r1+0, r10
	add r1, r7, r0
.LBB147_80:
	addi r4, r4, 1
	beq r15, r4, .LBB147_88
.LBB147_81:
	add r7, r18, r4
	ldbu r10, r7+0
	andi r7, r10, 254
	addi r8, r0, 56
	beq r7, r8, .LBB147_85
.LBB147_82:
	andi lr, r10, 248
	addi r7, r0, 48
	beq lr, r7, .LBB147_85
.LBB147_83:
	bne r6, r0, .LBB147_95
.LBB147_84:
	addi lr, r0, 46
	beq r10, lr, .LBB147_86
	jal r0, .LBB147_95
.LBB147_85:
	addi r7, r0, 46
	bne r10, r7, .LBB147_87
.LBB147_86:
	addi r6, r0, 1
	addi r7, r0, 59
	bgt r1, r7, .LBB147_80
	jal r0, .LBB147_79
.LBB147_87:
	addi r9, r9, 1
	sne r6, r6, r26
	addi r7, r0, 59
	bgt r1, r7, .LBB147_80
	jal r0, .LBB147_79
.LBB147_88:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r4, r7, 1136
	add r4, r4, r1
	stb r4+0, r0
	bne r9, r0, .LBB147_133
.LBB147_89:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r15
	addi r1, r0, 2
	beq r25, r1, .LBB147_92
.LBB147_90:
	addi r1, r0, 5
	ldw r5, sp+44
	ldw r19, sp+40
	ldw r17, sp+36
	bne r25, r1, .LBB147_93
.LBB147_91:
	addi r5, r0, 610
	jal r0, .LBB147_93
.LBB147_92:
	addi r5, r0, 607
	ldw r19, sp+40
	ldw r17, sp+36
.LBB147_93:
	lui r1, %hi(io_line)
	ldw r6, r1+%lo(io_line)
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1136
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1120
	jal r31, conv_retry
	beq r1, r0, .LBB147_130
.LBB147_94:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1136
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1120
	bgeu r17, r16, .LBB147_44
	jal r0, .LBB147_66
.LBB147_95:
	addi r17, sp, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi r17, r17, 2047
	addi lr, r17, 1136
	add lr, lr, r1
	stb lr+0, r0
	beq r9, r0, .LBB147_89
.LBB147_96:
	addi r9, r0, 2
	bne r25, r9, .LBB147_101
.LBB147_97:
	beq r10, fp, .LBB147_101
.LBB147_98:
	addi r9, r0, 69
	beq r10, r9, .LBB147_100
.LBB147_99:
	addi r9, r0, 101
	bne r10, r9, .LBB147_106
.LBB147_100:
	addi r4, r4, 1
	add r9, r0, r0
	jal r0, .LBB147_107
.LBB147_101:
	add r19, r0, r0
.LBB147_102:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1120
	add r7, r7, r19
	stb r7+0, r0
	bge r4, r15, .LBB147_105
.LBB147_103:
	add r7, r18, r4
	ldbu r7, r7+0
	bne r7, fp, .LBB147_105
.LBB147_104:
	addi r4, r4, 1
	bne r15, r4, .LBB147_103
	jal r0, .LBB147_134
.LBB147_105:
	bne r4, r15, .LBB147_89
	jal r0, .LBB147_134
.LBB147_106:
	addi r9, r0, 1
.LBB147_107:
	bge r4, r15, .LBB147_111
.LBB147_108:
	add r10, r18, r4
	ldbu r10, r10+0
	ldw lr, sp+28
	beq r10, lr, .LBB147_110
.LBB147_109:
	addi lr, r0, 43
	bne r10, lr, .LBB147_111
.LBB147_110:
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	stb r9+1120, r10
	addi r4, r4, 1
	addi r19, r0, 1
	jal r0, .LBB147_112
.LBB147_111:
	add r19, r0, r0
	bne r9, r0, .LBB147_89
.LBB147_112:
	bge r4, r15, .LBB147_118
.LBB147_113:
	add r9, r19, r15
	sub r9, r9, r4
.LBB147_114:
	add r10, r18, r4
	ldbu r10, r10+0
	andi lr, r10, 248
	sne lr, lr, r7
	andi r17, r10, 254
	sne r17, r17, r8
	and lr, r17, lr
	bne lr, r0, .LBB147_118
.LBB147_115:
	addi lr, r0, 11
	bgtu r19, lr, .LBB147_118
.LBB147_116:
	addi r4, r4, 1
	addi lr, r19, 1
	addi r28, sp, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r28, r28, 2047
	addi r17, r28, 1120
	add r17, r17, r19
	stb r17+0, r10
	add r19, lr, r0
	bne r15, r4, .LBB147_114
.LBB147_117:
	add r19, r9, r0
	add r4, r15, r0
	jal r0, .LBB147_119
.LBB147_118:
	beq r19, r0, .LBB147_89
.LBB147_119:
	addi r10, sp, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r9, r10, 1120
	add r9, r9, r19
	ldbu r9, r9+-1
	andi r10, r9, 254
	beq r10, r8, .LBB147_102
.LBB147_120:
	andi r8, r9, 248
	bne r8, r7, .LBB147_89
	jal r0, .LBB147_102
.LBB147_121:
	lui r4, %hi(.L.str.121)
	addi r4, r4, %lo(.L.str.121)
	jal r31, strcpy
.LBB147_122:
	ldw r3, r22+%lo(ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r12+0, r1
.LBB147_123:
	add r3, r14, r0
	jal r31, free
	add r16, r21, r0
	jal r0, .LBB147_128
.LBB147_124:
	add r3, r11, r0
	jal r31, end_of_data
.LBB147_125:
	addi r16, r0, -1
	jal r0, .LBB147_129
.LBB147_126:
	add r1, r0, r0
.LBB147_127:
	ldw r3, r22+%lo(ein.vb)
	stw r13+0, r3
	stw r12+0, r1
	add r3, r14, r0
	jal r31, free
.LBB147_128:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB147_129:
	add r1, r16, r0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r28, r3+1200
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r27, r3+1204
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r26, r3+1208
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r25, r3+1212
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r24, r3+1216
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r23, r3+1220
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r22, r3+1224
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1228
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1232
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1236
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1240
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1244
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1248
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1252
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1256
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1260
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1264
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1268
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
	addi sp, sp, 1272
	jalr r0, r31, 0
.LBB147_130:
	add r3, r14, r0
	jal r31, free
	jal r0, .LBB147_125
.LBB147_131:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r3, r1+1120
	ldw r1, r22+%lo(ein.vb)
	ble r3, r24, .LBB147_149
.LBB147_132:
	add r3, r0, r0
	jal r0, .LBB147_150
.LBB147_133:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	stb r4+1120, r0
	add r19, r0, r0
.LBB147_134:
	add r4, r0, r0
	bne r5, r0, .LBB147_136
.LBB147_135:
	ldw r4, sp+28
	stb r3+0, r4
	addi r4, r0, 1
.LBB147_136:
	addi r5, r0, 1
	blt r23, r5, .LBB147_144
.LBB147_137:
	bne r6, r0, .LBB147_144
.LBB147_138:
	sub r6, r1, r23
	blt r6, r5, .LBB147_147
.LBB147_139:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1136
	addi r6, r0, 46
	jal r0, .LBB147_142
.LBB147_140:
	addi r7, r4, 1
	add r4, r3, r4
	stb r4+0, r6
.LBB147_141:
	ldbu r8, r5+0
	addi r4, r7, 1
	add r7, r3, r7
	stb r7+0, r8
	addi r1, r1, -1
	addi r5, r5, 1
	beq r1, r0, .LBB147_163
.LBB147_142:
	beq r23, r1, .LBB147_140
.LBB147_143:
	add r7, r4, r0
	jal r0, .LBB147_141
.LBB147_144:
	blt r1, r5, .LBB147_163
.LBB147_145:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1136
.LBB147_146:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB147_146
	jal r0, .LBB147_163
.LBB147_147:
	add r7, r3, r4
	addi r8, r0, 46
	stb r7+0, r8
	addi r7, r4, 1
	ble r6, r24, .LBB147_157
.LBB147_148:
	add r4, r7, r0
	jal r0, .LBB147_160
.LBB147_149:
	ldw r3, sp+28
	stb r1+0, r3
	addi r3, r0, 1
.LBB147_150:
	ldw r6, sp+24
	addi r4, r6, 1028
	addi r5, sp, 60
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, r0, 1
	blt r4, r5, .LBB147_156
.LBB147_151:
	addi r5, r6, 1032
	addi r6, sp, 60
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
	addi r6, r7, 1136
	addi r7, r0, 46
	jal r0, .LBB147_154
.LBB147_152:
	addi r8, r3, 1
	add r3, r1, r3
	stb r3+0, r7
.LBB147_153:
	ldbu r9, r6+0
	addi r3, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	beq r4, r0, .LBB147_156
.LBB147_154:
	beq r5, r4, .LBB147_152
.LBB147_155:
	add r8, r3, r0
	jal r0, .LBB147_153
.LBB147_156:
	add r4, r1, r3
	stb r4+0, r0
	stw r13+0, r1
	stw r12+0, r3
	jal r0, .LBB147_123
.LBB147_157:
	sub r6, r0, r6
	sgt r8, r6, r5
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r4, r4, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB147_158:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB147_158
.LBB147_159:
	addi r4, r4, 1
.LBB147_160:
	blt r1, r5, .LBB147_163
.LBB147_161:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1136
.LBB147_162:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB147_162
.LBB147_163:
	beq r19, r0, .LBB147_165
.LBB147_164:
	addi r16, r4, 1
	add r1, r3, r4
	addi r4, r0, 69
	stb r1+0, r4
	add r1, r3, r16
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1120
	add r15, r3, r0
	add r3, r1, r0
	jal r31, strcpy
	add r3, r15, r0
	add r4, r16, r19
.LBB147_165:
	add r1, r3, r4
	stb r1+0, r0
	jal r0, .LBB147_122
.Lfunc_end147:
	.size	pli_ein, .Lfunc_end147-pli_ein
                                        # -- End function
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
	beq r1, r0, .LBB148_4
.LBB148_1:
	stw sp+28, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 160
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+24, r1
	addi r14, r0, 618
.LBB148_2:
	ldw r4, sp+28
	ldw r5, sp+24
	addi r3, sp, 160
	addi r6, sp, 128
	addi r7, sp, 124
	jal r31, pic_valid
	bne r1, r0, .LBB148_7
.LBB148_3:
	addi r3, sp, 28
	addi r4, sp, 24
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB148_2
	jal r0, .LBB148_17
.LBB148_4:
	lui r7, %hi(.L.str.48)
	addi r7, r7, %lo(.L.str.48)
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
	ble r1, r11, .LBB148_17
.LBB148_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB148_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB148_6
	jal r0, .LBB148_17
.LBB148_7:
	addi r3, sp, 32
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 160
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB148_10
.LBB148_8:
	addi r4, sp, 32
	addi r4, r4, 12
	addi r5, sp, 128
	addi r5, r5, -1
.LBB148_9:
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
	bgtu r6, r1, .LBB148_9
.LBB148_10:
	addi r3, r15, 1032
	addi r4, sp, 160
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+40, r3
	ldw r3, sp+124
	srli r3, r3, 31
	stw sp+32, r3
	ldw r3, sp+36
	blt r3, r1, .LBB148_14
.LBB148_11:
	addi r4, sp, 32
	addi r4, r4, 11
.LBB148_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB148_16
.LBB148_13:
	addi r3, r5, -1
	stw sp+36, r3
	bgtu r5, r1, .LBB148_12
	jal r0, .LBB148_15
.LBB148_14:
	bne r3, r0, .LBB148_16
.LBB148_15:
	stw sp+32, r0
.LBB148_16:
	addi r5, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB148_17:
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
.Lfunc_end148:
	.size	pli_pic_value, .Lfunc_end148-pli_pic_value
                                        # -- End function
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
	add r9, r3, r8
	addi r8, r1, 1036
	add r10, r3, r8
	addi r8, r1, 1040
	add lr, r3, r8
	addi r8, r1, 1044
	add r11, r3, r8
	addi r1, r1, 1048
	add r12, r3, r1
	stw r6+24, r0
	stw r6+20, r0
	stw r6+16, r0
	stw r6+12, r0
	stw r6+8, r0
	stw r6+4, r0
	stw r6+0, r0
	addi r13, sp, 40
	addi r1, r0, 1024
	add r8, r0, r0
.LBB149_1:
	add r14, r13, r8
	stw r14+0, r0
	addi r8, r8, 4
	bne r8, r1, .LBB149_1
.LBB149_2:
	addi r14, r0, 1
	blt r5, r14, .LBB149_59
.LBB149_3:
	stw sp+32, lr
	addi r15, r0, 127
	addi r8, r0, 136
	addi r16, r0, 67
	addi r17, r0, 90
	addi r18, r0, 62
	addi r19, r0, 54
	lui r1, %hi(.LJTI149_1)
	addi r1, r1, %lo(.LJTI149_1)
	stw sp+36, r1
	addi r21, r0, 66
	addi r22, r0, 24
	add r25, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB149_7
.LBB149_4:
	addi r23, r23, 1
.LBB149_5:
	ldw r1, r26+132
	ldw lr, r10+0
	add r25, lr, r1
	stw r10+0, r25
.LBB149_6:
	bge r23, r5, .LBB149_54
.LBB149_7:
	ldw r1, r6+0
	bgt r1, r15, .LBB149_59
.LBB149_8:
	addi r20, r1, 1
	stw r6+0, r20
	mul r1, r1, r8
	add r26, r3, r1
	stw r26+132, r0
	add r20, r4, r23
	ldbu r20, r20+0
	addi r27, r20, -60
	bgtu r27, r18, .LBB149_30
.LBB149_9:
	add r1, r0, r0
	slli r27, r27, 2
	lui r28, %hi(.LJTI149_0)
	addi r28, r28, %lo(.LJTI149_0)
	add r27, r28, r27
	ldw lr, r27+0
	add fp, r14, r0
	add r27, r16, r0
	add r28, r17, r0
	jalr r0, lr, 0
.LBB149_10:
	addi r23, r23, 1
	addi r1, r0, 60
	stb r26+0, r1
	bge r23, r5, .LBB149_5
.LBB149_11:
	addi r25, r26, 1
.LBB149_12:
	add lr, r4, r23
	ldbu r20, lr+0
	beq r20, r1, .LBB149_14
.LBB149_13:
	bne r20, r18, .LBB149_20
	jal r0, .LBB149_4
.LBB149_14:
	addi r27, r23, 1
	bge r27, r5, .LBB149_20
.LBB149_15:
	add r27, r4, r27
	ldbu lr, r27+0
	bne lr, r1, .LBB149_17
.LBB149_16:
	ldw lr, r26+132
	addi r20, lr, 1
	stw r26+132, r20
	add lr, r25, lr
	stb lr+0, r1
	jal r0, .LBB149_19
.LBB149_17:
	ldbu lr, r27+0
	bne lr, r18, .LBB149_20
.LBB149_18:
	ldw lr, r26+132
	addi r20, lr, 1
	stw r26+132, r20
	add lr, r25, lr
	stb lr+0, r18
.LBB149_19:
	addi r23, r23, 2
	blt r23, r5, .LBB149_12
	jal r0, .LBB149_5
.LBB149_20:
	ldw r27, r26+132
	addi lr, r0, 126
	bgt r27, lr, .LBB149_59
.LBB149_21:
	addi r23, r23, 1
	addi lr, r27, 1
	stw r26+132, lr
	add lr, r25, r27
	stb lr+0, r20
	blt r23, r5, .LBB149_12
	jal r0, .LBB149_5
.LBB149_22:
	addi r27, r0, 68
	add fp, r0, r0
.LBB149_23:
	addi r1, r23, 1
	bge r1, r5, .LBB149_59
.LBB149_24:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r28, r1, -98
	bgtu r28, r22, .LBB149_34
.LBB149_25:
	add r20, r21, r0
	beq r28, r0, .LBB149_35
.LBB149_26:
	addi lr, r0, 16
	bne r28, lr, .LBB149_33
.LBB149_27:
	addi r20, r0, 82
	jal r0, .LBB149_35
.LBB149_28:
	addi r28, r0, 83
	jal r0, .LBB149_39
.LBB149_29:
	addi r28, r0, 66
	jal r0, .LBB149_39
.LBB149_30:
	addi r1, r20, -67
	andi r1, r1, 255
	bgtu r1, r14, .LBB149_37
.LBB149_31:
	seq fp, r20, r16
	add r27, r20, r0
	addi r1, r23, 1
	blt r1, r5, .LBB149_24
	jal r0, .LBB149_59
.LBB149_32:
	addi r28, r0, 86
	jal r0, .LBB149_39
.LBB149_33:
	addi lr, r0, 1
	sll lr, lr, r28
	lui r20, 4384
	addi r20, r20, 14
	and lr, lr, r20
	bne lr, r0, .LBB149_59
.LBB149_34:
	add r20, r1, r0
.LBB149_35:
	sub r1, r0, fp
	andi r1, r1, 16
	addi r1, r1, 66
	bne r20, r1, .LBB149_59
.LBB149_36:
	stb r26+0, r27
	addi r25, r25, 2
	stw r10+0, r25
	addi r1, r0, 1
	stw r12+0, r1
	addi r23, r23, 2
	jal r0, .LBB149_6
.LBB149_37:
	addi r1, r20, -36
	bgtu r1, r19, .LBB149_59
.LBB149_38:
	slli r1, r1, 2
	ldw lr, sp+36
	add r1, lr, r1
	ldw lr, r1+0
	add r28, r20, r0
	add r1, r0, r0
	jalr r0, lr, 0
.LBB149_39:
	stb r26+0, r28
	addi r23, r23, 1
	addi r1, r0, 86
	bne r28, r1, .LBB149_42
.LBB149_40:
	bne r24, r0, .LBB149_59
.LBB149_41:
	addi r24, r0, 1
	jal r0, .LBB149_6
.LBB149_42:
	addi r25, r25, 1
	stw r10+0, r25
	addi r26, r28, -36
	bgtu r26, r19, .LBB149_6
.LBB149_43:
	slli r27, r26, 2
	lui r1, %hi(.LJTI149_2)
	addi r1, r1, %lo(.LJTI149_2)
	add r1, r1, r27
	ldw lr, r1+0
	slli r1, r28, 2
	jalr r0, lr, 0
.LBB149_44:
	addi lr, r0, 1
	stw r12+0, lr
	addi r20, r28, -40
	addi lr, r0, 43
	bgtu r20, lr, .LBB149_6
.LBB149_45:
	slli lr, r20, 2
	lui r20, %hi(.LJTI149_3)
	addi r20, r20, %lo(.LJTI149_3)
	add lr, r20, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB149_46:
	add lr, r13, r1
	ldw lr, lr+0
	bne lr, r0, .LBB149_49
	jal r0, .LBB149_51
.LBB149_47:
	addi lr, r0, 1
	stw r11+0, lr
	jal r0, .LBB149_49
.LBB149_48:
	addi lr, r0, 1
	ldw r20, sp+32
	stw r20+0, lr
.LBB149_49:
	ldw lr, r7+0
	addi lr, lr, 1
	stw r7+0, lr
	beq r24, r0, .LBB149_51
.LBB149_50:
	ldw lr, r9+0
	addi lr, lr, 1
	stw r9+0, lr
.LBB149_51:
	addi lr, r0, 47
	bgtu r26, lr, .LBB149_6
.LBB149_52:
	lui lr, %hi(.LJTI149_4)
	addi lr, lr, %lo(.LJTI149_4)
	add lr, lr, r27
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB149_53:
	add r1, r13, r1
	addi lr, r0, 1
	stw r1+0, lr
	jal r0, .LBB149_6
.LBB149_54:
	ldw r1, r7+0
	addi r1, r1, -16
	addi r4, r0, -15
	bltu r1, r4, .LBB149_59
.LBB149_55:
	ldw r1, r6+0
	addi r4, r0, 1
	blt r1, r4, .LBB149_61
.LBB149_56:
	addi r5, r0, 41
	add r6, r3, r0
	add r9, r1, r0
	add r7, r0, r0
.LBB149_57:
	ldbu r10, r6+0
	seq r10, r10, r5
	add r7, r7, r10
	addi r9, r9, -1
	addi r6, r6, 136
	bne r9, r0, .LBB149_57
.LBB149_58:
	bleu r7, r4, .LBB149_62
.LBB149_59:
	add r1, r0, r0
.LBB149_60:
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
.LBB149_61:
	ldw r6, sp+200
	jal r0, .LBB149_64
.LBB149_62:
	ldw r6, sp+200
	bne r7, r4, .LBB149_64
.LBB149_63:
	mul r1, r1, r8
	add r1, r3, r1
	ldbu r1, r1+-136
	seq r1, r1, r5
	jal r0, .LBB149_65
.LBB149_64:
	add r1, r0, r0
.LBB149_65:
	seq r1, r6, r1
	jal r0, .LBB149_60
.Lfunc_end149:
	.size	pic_parse, .Lfunc_end149-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI149_0,@object
.LJTI149_0:
	.word	.LBB149_10
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_29
	.word	.LBB149_23
	.word	.LBB149_22
	.word	.LBB149_60
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_60
	.word	.LBB149_28
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_32
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_30
	.word	.LBB149_39
	.size	.LJTI149_0, 252
	.type	.LJTI149_1,@object
.LJTI149_1:
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_60
	.word	.LBB149_39
	.size	.LJTI149_1, 220
	.type	.LJTI149_2,@object
.LJTI149_2:
	.word	.LBB149_46
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_44
	.word	.LBB149_6
	.word	.LBB149_47
	.word	.LBB149_44
	.word	.LBB149_6
	.word	.LBB149_44
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_48
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_49
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_44
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_49
	.size	.LJTI149_2, 220
	.type	.LJTI149_3,@object
.LJTI149_3:
	.word	.LBB149_46
	.word	.LBB149_6
	.word	.LBB149_49
	.word	.LBB149_46
	.word	.LBB149_6
	.word	.LBB149_46
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_49
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_49
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_46
	.size	.LJTI149_3, 176
	.type	.LJTI149_4,@object
.LJTI149_4:
	.word	.LBB149_53
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_53
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_53
	.word	.LBB149_6
	.word	.LBB149_53
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_6
	.word	.LBB149_53
	.size	.LJTI149_4, 192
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
	bne r5, r4, .LBB150_38
.LBB150_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB150_38
.LBB150_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r16, r1+0
	addi r12, r0, 1
	blt r16, r12, .LBB150_17
.LBB150_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI150_0)
	addi r9, r9, %lo(.LJTI150_0)
	addi r10, r0, 48
	addi lr, r0, 56
	add r17, r0, r0
	add r19, r0, r0
	add r18, r0, r0
	jal r0, .LBB150_6
.LBB150_4:
	ldw r20, r21+132
	add r17, r20, r17
.LBB150_5:
	addi r18, r18, 1
	bge r18, r16, .LBB150_17
.LBB150_6:
	mul r20, r18, r4
	add r21, r3, r20
	ldbu r20, r21+0
	beq r20, r5, .LBB150_5
.LBB150_7:
	beq r20, r6, .LBB150_4
.LBB150_8:
	addi r21, r20, -67
	andi r21, r21, 255
	bgtu r21, r7, .LBB150_10
.LBB150_9:
	addi r17, r17, 2
	jal r0, .LBB150_5
.LBB150_10:
	addi r21, r20, -36
	bgtu r21, r8, .LBB150_16
.LBB150_11:
	slli r21, r21, 2
	add r21, r9, r21
	ldw r21, r21+0
	jalr r0, r21, 0
.LBB150_12:
	add r21, r18, r0
	add r22, r3, r0
	beq r18, r0, .LBB150_16
.LBB150_13:
	ldbu r23, r22+0
	beq r23, r20, .LBB150_15
.LBB150_14:
	addi r22, r22, 136
	addi r21, r21, -1
	bne r21, r0, .LBB150_13
	jal r0, .LBB150_16
.LBB150_15:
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
.LBB150_16:
	addi r17, r17, 1
	jal r0, .LBB150_5
.LBB150_17:
	addi r6, sp, 28
	add r17, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB150_37
.LBB150_18:
	addi r18, r0, 24
	lui r1, 4400
	addi r19, r1, 15
	lui r20, %hi(.Lswitch.table.pic_expand)
	addi r20, r20, %lo(.Lswitch.table.pic_expand)
	add r1, r0, r0
	add r3, r17, r0
.LBB150_19:
	addi r4, sp, 28
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r18, .LBB150_22
.LBB150_20:
	srl r6, r19, r5
	andi r6, r6, 1
	beq r6, r0, .LBB150_22
.LBB150_21:
	add r4, r5, r20
	ldbu r4, r4+0
.LBB150_22:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r18, .LBB150_25
.LBB150_23:
	srl r7, r19, r6
	andi r7, r7, 1
	beq r7, r0, .LBB150_25
.LBB150_24:
	add r5, r6, r20
	ldbu r5, r5+0
.LBB150_25:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB150_28
.LBB150_26:
	addi r1, r1, 1
	bne r13, r1, .LBB150_19
.LBB150_27:
	add r16, r12, r0
	jal r0, .LBB150_37
.LBB150_28:
	addi r16, r0, -1
	addi r17, sp, 28
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB150_29:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r18, .LBB150_32
.LBB150_30:
	srl r4, r19, r3
	andi r4, r4, 1
	beq r4, r0, .LBB150_32
.LBB150_31:
	add r1, r3, r20
	ldbu r1, r1+0
.LBB150_32:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r18, .LBB150_35
.LBB150_33:
	srl r5, r19, r4
	andi r5, r5, 1
	beq r5, r0, .LBB150_35
.LBB150_34:
	add r3, r4, r20
	ldbu r3, r3+0
.LBB150_35:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB150_39
.LBB150_36:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB150_29
.LBB150_37:
	stw r11+0, r16
.LBB150_38:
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
.LBB150_39:
	add r12, r0, r0
	jal r0, .LBB150_38
.Lfunc_end150:
	.size	pic_valid, .Lfunc_end150-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI150_0,@object
.LJTI150_0:
	.word	.LBB150_12
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_12
	.word	.LBB150_16
	.word	.LBB150_15
	.word	.LBB150_12
	.word	.LBB150_16
	.word	.LBB150_12
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_15
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_15
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_12
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_16
	.word	.LBB150_15
	.size	.LJTI150_0, 220
                                        # -- End function
	.text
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
	beq r7, r0, .LBB151_4
.LBB151_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB151_2:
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
	bgtu lr, r10, .LBB151_2
.LBB151_3:
	addi r5, r6, 1
	jal r0, .LBB151_5
.LBB151_4:
	addi r5, r0, 1
.LBB151_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB151_11
.LBB151_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB151_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB151_7
.LBB151_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB151_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB151_12
.LBB151_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB151_9
.LBB151_11:
	stw sp+276, r0
.LBB151_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB151_14
.LBB151_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB151_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end151:
	.size	pli_pic_store, .Lfunc_end151-pli_pic_store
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
	beq r1, r0, .LBB152_5
.LBB152_1:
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
	blt r3, r15, .LBB152_6
.LBB152_2:
	addi r4, r0, 1
.LBB152_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB152_9
.LBB152_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB152_3
	jal r0, .LBB152_8
.LBB152_5:
	add r1, r0, r0
	jal r0, .LBB152_32
.LBB152_6:
	bne r3, r0, .LBB152_10
.LBB152_7:
	add r3, r0, r0
.LBB152_8:
	stw r16+0, r0
	jal r0, .LBB152_10
.LBB152_9:
	add r3, r5, r0
.LBB152_10:
	addi r4, r18, 1028
	addi r5, sp, 56
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 24
	blt r4, r15, .LBB152_15
.LBB152_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB152_13
.LBB152_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB152_15
.LBB152_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB152_12
.LBB152_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB152_12
.LBB152_15:
	addi r1, sp, 24
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB152_20
.LBB152_16:
	ble r3, r4, .LBB152_20
.LBB152_17:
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
	ble r1, r17, .LBB152_20
.LBB152_18:
	lui r20, %hi(on_st)
	addi r21, r0, 52
.LBB152_19:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r19+%lo(on_n)
	mul r3, r3, r21
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r17, .LBB152_19
.LBB152_20:
	ldw r1, r16+0
	beq r1, r0, .LBB152_26
.LBB152_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB152_26
.LBB152_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB152_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB152_25
.LBB152_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB152_23
	jal r0, .LBB152_26
.LBB152_25:
	add r15, r3, r0
.LBB152_26:
	addi r3, sp, 56
	addi r4, sp, 24
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB152_31
.LBB152_27:
	bne r1, r0, .LBB152_31
.LBB152_28:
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
	ble r1, r12, .LBB152_31
.LBB152_29:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB152_30:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB152_30
.LBB152_31:
	addi r1, r18, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB152_32:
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
.Lfunc_end152:
	.size	edit_pic, .Lfunc_end152-edit_pic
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
	beq r1, r0, .LBB153_2
.LBB153_1:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 28
	addi r7, sp, 24
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB153_3
.LBB153_2:
	add r1, r0, r0
.LBB153_3:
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
.Lfunc_end153:
	.size	pli_pic_valid, .Lfunc_end153-pli_pic_valid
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
	blt r1, r0, .LBB154_3
.LBB154_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 20
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB154_3
.LBB154_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 20
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB154_7
.LBB154_3:
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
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
	ble r1, r11, .LBB154_6
.LBB154_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB154_5:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB154_5
.LBB154_6:
	add r1, r0, r0
.LBB154_7:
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
.Lfunc_end154:
	.size	pli_pic_len, .Lfunc_end154-pli_pic_len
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
	blt r4, r6, .LBB155_51
.LBB155_1:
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
	jal r0, .LBB155_3
.LBB155_2:
	bge r16, r4, .LBB155_52
.LBB155_3:
	add r17, r3, r16
	ldbu r19, r17+0
	bne r19, r10, .LBB155_15
.LBB155_4:
	addi r18, r16, 1
	bge r18, r4, .LBB155_19
.LBB155_5:
	add r18, r3, r18
	ldbu r18, r18+0
	andi r19, r18, 254
	beq r19, lr, .LBB155_7
.LBB155_6:
	andi r18, r18, 248
	bne r18, r11, .LBB155_19
.LBB155_7:
	add r19, r16, r0
	add r18, r0, r0
	jal r0, .LBB155_9
.LBB155_8:
	slli r20, r21, 24
	srai r20, r20, 24
	mul r18, r18, r14
	add r18, r18, r20
	addi r18, r18, -48
	addi r19, r19, 1
	beq r8, r19, .LBB155_19
.LBB155_9:
	add r20, r3, r19
	ldbu r21, r20+1
	andi r22, r21, 254
	beq r22, lr, .LBB155_8
.LBB155_10:
	andi r22, r21, 248
	beq r22, r11, .LBB155_8
.LBB155_11:
	bne r21, r12, .LBB155_19
.LBB155_12:
	beq r18, r0, .LBB155_50
.LBB155_13:
	addi r16, r19, 2
	bge r16, r4, .LBB155_50
.LBB155_14:
	ldbu r19, r20+2
	bne r19, r13, .LBB155_16
	jal r0, .LBB155_50
.LBB155_15:
	add r18, r6, r0
.LBB155_16:
	add r17, r3, r16
	addi r20, r19, -67
	bltu r20, r15, .LBB155_18
.LBB155_17:
	addi r20, r19, -99
	bgeu r20, r15, .LBB155_30
.LBB155_18:
	add r19, r15, r0
	add r16, r19, r16
	ble r16, r4, .LBB155_21
	jal r0, .LBB155_50
.LBB155_19:
	add r18, r6, r0
.LBB155_20:
	add r19, r6, r0
	add r16, r19, r16
	bgt r16, r4, .LBB155_50
.LBB155_21:
	addi r20, r0, 1
	blt r18, r20, .LBB155_2
.LBB155_22:
	addi r20, r0, 256
	sub r20, r20, r19
	add r21, r0, r0
	jal r0, .LBB155_24
.LBB155_23:
	addi r21, r21, 1
	beq r21, r18, .LBB155_2
.LBB155_24:
	bge r1, r20, .LBB155_50
.LBB155_25:
	add r22, r17, r0
	add r23, r19, r0
	jal r0, .LBB155_27
.LBB155_26:
	addi r1, r24, 1
	add r24, r24, r5
	stb r24+0, r25
	addi r23, r23, -1
	addi r22, r22, 1
	beq r23, r0, .LBB155_23
.LBB155_27:
	add r24, r1, r0
	ldbu r25, r22+0
	addi r1, r25, -98
	andi r1, r1, 255
	addi r26, r0, 24
	bgtu r1, r26, .LBB155_26
.LBB155_28:
	lui r26, 4400
	addi r26, r26, 15
	srl r26, r26, r1
	andi r26, r26, 1
	beq r26, r0, .LBB155_26
.LBB155_29:
	lui r25, %hi(.Lswitch.table.pic_expand)
	addi r25, r25, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r25
	ldbu r25, r1+0
	jal r0, .LBB155_26
.LBB155_30:
	bne r19, r13, .LBB155_20
.LBB155_31:
	addi r18, r16, 1
	bge r18, r4, .LBB155_50
.LBB155_32:
	add r17, r3, r18
	ldbu r19, r17+0
	addi r17, r0, 62
	beq r19, r17, .LBB155_45
.LBB155_33:
	addi r18, r16, 2
	beq r18, r4, .LBB155_50
.LBB155_34:
	add r20, r3, r18
	ldbu r20, r20+0
	bne r20, r17, .LBB155_36
.LBB155_35:
	bne r19, r13, .LBB155_45
.LBB155_36:
	addi r18, r16, 3
	beq r18, r4, .LBB155_50
.LBB155_37:
	add r18, r9, r16
	add r19, r3, r16
	add r20, r0, r0
	jal r0, .LBB155_39
.LBB155_38:
	addi r20, r20, 1
	add r21, r18, r20
	beq r21, r0, .LBB155_50
.LBB155_39:
	add r21, r19, r20
	ldbu r22, r21+3
	bne r22, r17, .LBB155_38
.LBB155_40:
	add r22, r16, r20
	addi r23, r22, 2
	ble r23, r16, .LBB155_44
.LBB155_41:
	ldbu r23, r21+2
	andi r23, r23, 255
	bne r23, r13, .LBB155_44
.LBB155_42:
	addi r23, r0, -1
	beq r20, r23, .LBB155_38
.LBB155_43:
	ldbu r21, r21+1
	bne r21, r13, .LBB155_38
.LBB155_44:
	addi r18, r22, 3
.LBB155_45:
	sub r17, r1, r16
	add r17, r17, r18
	addi r17, r17, 1
	addi r19, r0, 255
	bgt r17, r19, .LBB155_50
.LBB155_46:
	bgt r16, r18, .LBB155_2
.LBB155_47:
	addi r17, r18, 1
	sub r18, r17, r16
	add r16, r3, r16
.LBB155_48:
	add r19, r1, r0
	ldbu r20, r16+0
	addi r1, r1, 1
	add r19, r19, r5
	stb r19+0, r20
	addi r18, r18, -1
	addi r16, r16, 1
	bne r18, r0, .LBB155_48
.LBB155_49:
	add r16, r17, r0
	jal r0, .LBB155_2
.LBB155_50:
	add r1, r7, r0
	jal r0, .LBB155_53
.LBB155_51:
	add r1, r0, r0
.LBB155_52:
	add r3, r1, r5
	stb r3+0, r0
.LBB155_53:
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
.Lfunc_end155:
	.size	pic_expand, .Lfunc_end155-pic_expand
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
	beq r8, r0, .LBB156_4
.LBB156_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB156_2:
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
	bgtu r10, r9, .LBB156_2
.LBB156_3:
	addi r6, r7, 1
	jal r0, .LBB156_5
.LBB156_4:
	addi r6, r0, 1
.LBB156_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB156_11
.LBB156_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB156_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB156_7
.LBB156_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB156_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB156_12
.LBB156_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB156_9
.LBB156_11:
	stw sp+16, r0
.LBB156_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB156_15
.LBB156_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB156_15
.LBB156_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB156_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end156:
	.size	pli_edit_dec, .Lfunc_end156-pli_edit_dec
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
	blt r1, r0, .LBB157_3
.LBB157_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB157_3
.LBB157_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB157_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end157:
	.size	pli_edit_dbl, .Lfunc_end157-pli_edit_dbl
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
	beq r1, r0, .LBB158_2
.LBB158_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB158_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB158_5
.LBB158_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB158_5
.LBB158_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB158_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end158:
	.size	pli_edit_char, .Lfunc_end158-pli_edit_char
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
	bne r1, r0, .LBB159_9
.LBB159_1:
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
	bne r1, r0, .LBB159_9
.LBB159_2:
	addi r3, r11, 210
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
	ble r1, r13, .LBB159_5
.LBB159_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB159_4:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB159_4
.LBB159_5:
	ldw r1, r11+72
	bne r1, r0, .LBB159_9
.LBB159_6:
	lui r7, %hi(.L.str.50)
	addi r7, r7, %lo(.L.str.50)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB159_9
.LBB159_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB159_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r16
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB159_8
.LBB159_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB159_13
.LBB159_10:
	lui r7, %hi(.L.str.51)
	addi r7, r7, %lo(.L.str.51)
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
	ble r1, r12, .LBB159_13
.LBB159_11:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB159_12:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB159_12
.LBB159_13:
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
.Lfunc_end159:
	.size	pli_rec_begin, .Lfunc_end159-pli_rec_begin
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
	beq r1, r0, .LBB160_8
.LBB160_1:
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r12, r3, r0
	ldw r16, r3+184
	ldw r3, r3+196
	beq r3, r0, .LBB160_3
.LBB160_2:
	jal r31, free
	stw r12+196, r0
.LBB160_3:
	ldw r1, r12+80
	beq r15, r0, .LBB160_11
.LBB160_4:
	andi r1, r1, 256
	bne r1, r0, .LBB160_15
.LBB160_5:
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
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
	ble r3, r11, .LBB160_38
.LBB160_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB160_7:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB160_7
	jal r0, .LBB160_37
.LBB160_8:
	lui r7, %hi(.L.str.52)
	addi r7, r7, %lo(.L.str.52)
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
	ble r3, r11, .LBB160_38
.LBB160_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB160_10:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB160_10
	jal r0, .LBB160_37
.LBB160_11:
	andi r1, r1, 64
	bne r1, r0, .LBB160_31
.LBB160_12:
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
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
	ble r3, r11, .LBB160_38
.LBB160_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB160_14:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB160_14
	jal r0, .LBB160_37
.LBB160_15:
	ldw r4, r16+4
	addi r3, r0, 1
	blt r4, r3, .LBB160_26
.LBB160_16:
	ldw r1, r16+0
	addi r6, r0, 32
	add r7, r0, r0
.LBB160_17:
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
	blt r9, r3, .LBB160_30
.LBB160_18:
	ldw r10, r10+0
	add lr, r0, r0
.LBB160_19:
	add r15, r6, r0
	bge lr, r8, .LBB160_22
.LBB160_20:
	add r15, r10, lr
	ldbu r15, r15+0
	add r16, r6, r0
	blt lr, r13, .LBB160_23
.LBB160_21:
	beq r15, r16, .LBB160_24
	jal r0, .LBB160_25
.LBB160_22:
	add r16, r6, r0
	bge lr, r13, .LBB160_21
.LBB160_23:
	add r16, r14, lr
	ldbu r16, r16+0
	bne r15, r16, .LBB160_25
.LBB160_24:
	addi lr, lr, 1
	bne r9, lr, .LBB160_19
	jal r0, .LBB160_30
.LBB160_25:
	sltu r8, r15, r16
	addi r9, r5, 1
	xor r9, r9, r7
	sub r8, r0, r8
	and r9, r9, r8
	xor r7, r7, r9
	xor r4, r4, r5
	and r4, r4, r8
	xor r4, r5, r4
	blt r7, r4, .LBB160_17
.LBB160_26:
	lui r15, %hi(onkey_s)
	stw r15+%lo(onkey_s), r14
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r13
	addi r3, r12, 212
	addi r6, r12, 88
	lui r7, %hi(.L.str.54)
	addi r7, r7, %lo(.L.str.54)
	addi r4, r0, 51
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB160_29
.LBB160_27:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB160_28:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB160_28
.LBB160_29:
	stw r15+%lo(onkey_s), r0
	addi r1, r0, -1
	jal r0, .LBB160_38
.LBB160_30:
	stw r12+188, r5
	jal r0, .LBB160_33
.LBB160_31:
	ldw r1, r12+188
	addi r5, r1, 1
	ldw r1, r16+4
	bge r5, r1, .LBB160_34
.LBB160_32:
	stw r12+188, r5
	ldw r1, r16+0
.LBB160_33:
	slli r3, r5, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB160_38
.LBB160_34:
	stw r12+188, r1
	addi r3, r12, 208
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
	ble r3, r11, .LBB160_38
.LBB160_35:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB160_36:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r14+%lo(on_st)
	mul r3, r3, r15
	add r1, r3, r1
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r3, r12+%lo(on_n)
	bgt r3, r11, .LBB160_36
.LBB160_37:
	add r1, r13, r0
.LBB160_38:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end160:
	.size	pli_read, .Lfunc_end160-pli_read
                                        # -- End function
	.globl	pli_read_into                   # -- Begin function pli_read_into
	.p2align	2
	.type	pli_read_into,@function
pli_read_into:                          # @pli_read_into
# %bb.0:
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r7, r3+188
	slli r7, r7, 4
	add r1, r1, r7
	ldw r7, r1+12
	bne r7, r5, .LBB161_2
.LBB161_1:
	ldw r1, r1+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB161_2:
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
	lui r7, %hi(.L.str.57)
	addi r7, r7, %lo(.L.str.57)
	lui r9, %hi(.L.str.56)
	addi r9, r9, %lo(.L.str.56)
	xor r9, r9, r7
	sub r5, r0, r5
	and r5, r9, r5
	xor r7, r7, r5
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r8
	lui r5, %hi(onkey_n)
	stw r5+%lo(onkey_n), r1
	addi r1, r3, 213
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
	ble r1, r11, .LBB161_5
.LBB161_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB161_4:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB161_4
.LBB161_5:
	stw r12+%lo(onkey_s), r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end161:
	.size	pli_read_into, .Lfunc_end161-pli_read_into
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
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r7, r3+188
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB162_5
.LBB162_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	addi r1, r3, 213
	addi r8, r3, 88
	lui r7, %hi(.L.str.58)
	addi r7, r7, %lo(.L.str.58)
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
	ble r1, r11, .LBB162_4
.LBB162_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB162_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB162_3
.LBB162_4:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB162_6
.LBB162_5:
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
.LBB162_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end162:
	.size	pli_read_into_var, .Lfunc_end162-pli_read_into_var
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
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r3, r3+188
	slli r3, r3, 4
	add r12, r1, r3
	ldw r1, r12+12
	addi r3, r1, 1
	jal r31, malloc
	stw r11+196, r1
	beq r1, r0, .LBB163_2
.LBB163_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+196
	jal r0, .LBB163_6
.LBB163_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.59)
	addi r7, r7, %lo(.L.str.59)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB163_5
.LBB163_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB163_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB163_4
.LBB163_5:
	add r1, r0, r0
.LBB163_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end163:
	.size	pli_read_set, .Lfunc_end163-pli_read_set
                                        # -- End function
	.globl	pli_read_keyto                  # -- Begin function pli_read_keyto
	.p2align	2
	.type	pli_read_keyto,@function
pli_read_keyto:                         # @pli_read_keyto
# %bb.0:
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r3, r3+188
	slli r3, r3, 4
	add r1, r1, r3
	ldw r3, r1+4
	stw r4+0, r3
	ldw r1, r1+0
	addi r3, r0, 0
	seq r3, r1, r3
	lui r4, %hi(.L.str.5)
	addi r4, r4, %lo(.L.str.5)
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r1, r1, r3
	jalr r0, r31, 0
.Lfunc_end164:
	.size	pli_read_keyto, .Lfunc_end164-pli_read_keyto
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
	ldw r16, r3+184
	ldw r3, r3+196
	beq r3, r0, .LBB165_2
.LBB165_1:
	jal r31, free
	stw r11+196, r0
.LBB165_2:
	ldw r3, r11+80
	andi r1, r3, 24
	beq r1, r0, .LBB165_16
.LBB165_3:
	addi r4, r0, 0
	sne r1, r18, r4
	andi r3, r3, 256
	seq r3, r3, r4
	xor r3, r1, r3
	beq r3, r0, .LBB165_19
.LBB165_4:
	ldw r4, r16+4
	addi r19, r0, 1
	beq r18, r0, .LBB165_26
.LBB165_5:
	blt r4, r19, .LBB165_27
.LBB165_6:
	ldw r1, r16+0
	addi r3, r0, 32
	add r18, r0, r0
.LBB165_7:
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
	blt r7, r19, .LBB165_22
.LBB165_8:
	ldw r8, r8+0
	add r9, r0, r0
.LBB165_9:
	add r10, r3, r0
	blt r9, r6, .LBB165_12
.LBB165_10:
	add lr, r3, r0
	blt r9, r15, .LBB165_13
.LBB165_11:
	beq r10, lr, .LBB165_14
	jal r0, .LBB165_15
.LBB165_12:
	add r10, r8, r9
	ldbu r10, r10+0
	add lr, r3, r0
	bge r9, r15, .LBB165_11
.LBB165_13:
	add lr, r17, r9
	ldbu lr, lr+0
	bne r10, lr, .LBB165_15
.LBB165_14:
	addi r9, r9, 1
	bne r7, r9, .LBB165_9
	jal r0, .LBB165_22
.LBB165_15:
	sltu r6, r10, lr
	addi r7, r5, 1
	xor r7, r7, r18
	sub r6, r0, r6
	and r7, r7, r6
	xor r18, r18, r7
	xor r4, r4, r5
	and r4, r4, r6
	xor r4, r5, r4
	blt r18, r4, .LBB165_7
	jal r0, .LBB165_28
.LBB165_16:
	lui r7, %hi(.L.str.60)
	addi r7, r7, %lo(.L.str.60)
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
	ble r1, r11, .LBB165_30
.LBB165_17:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB165_18:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB165_18
	jal r0, .LBB165_30
.LBB165_19:
	lui r3, %hi(.L.str.62)
	addi r3, r3, %lo(.L.str.62)
	lui r4, %hi(.L.str.61)
	addi r4, r4, %lo(.L.str.61)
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
	ble r1, r11, .LBB165_30
.LBB165_20:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB165_21:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB165_21
	jal r0, .LBB165_30
.LBB165_22:
	lui r13, %hi(onkey_s)
	stw r13+%lo(onkey_s), r17
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r15
	addi r3, r11, 212
	addi r6, r11, 88
	lui r7, %hi(.L.str.63)
	addi r7, r7, %lo(.L.str.63)
	addi r11, r0, 52
	add r4, r11, r0
	add r5, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r12, .LBB165_25
.LBB165_23:
	lui r15, %hi(on_st)
.LBB165_24:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r15+%lo(on_st)
	ldw r3, r14+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r12, .LBB165_24
.LBB165_25:
	stw r13+%lo(onkey_s), r0
	jal r0, .LBB165_30
.LBB165_26:
	add r3, r16, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
	ldw r1, r16+4
	addi r18, r1, -1
	jal r0, .LBB165_29
.LBB165_27:
	add r18, r0, r0
.LBB165_28:
	add r3, r16, r0
	add r4, r18, r0
	add r5, r17, r0
	add r6, r15, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
.LBB165_29:
	stw r11+188, r18
	stw r11+192, r19
.LBB165_30:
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
.Lfunc_end165:
	.size	pli_write, .Lfunc_end165-pli_write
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
	bne r5, r3, .LBB166_3
.LBB166_1:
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
	beq r1, r0, .LBB166_8
.LBB166_2:
	ldw r5, r11+4
.LBB166_3:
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
	beq r15, r0, .LBB166_6
.LBB166_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB166_8
.LBB166_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB166_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB166_8
.LBB166_7:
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
.LBB166_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end166:
	.size	rec_add, .Lfunc_end166-rec_add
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
	bne r1, r0, .LBB167_4
.LBB167_1:
	lui r7, %hi(.L.str.64)
	addi r7, r7, %lo(.L.str.64)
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
	ble r1, r11, .LBB167_32
.LBB167_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB167_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB167_3
	jal r0, .LBB167_32
.LBB167_4:
	add r11, r5, r0
	beq r9, r0, .LBB167_20
.LBB167_5:
	ldw r1, r3+184
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB167_16
.LBB167_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB167_7:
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
	blt r15, r9, .LBB167_23
.LBB167_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB167_9:
	add r18, r12, r0
	blt r17, r14, .LBB167_12
.LBB167_10:
	add r19, r12, r0
	blt r17, r8, .LBB167_13
.LBB167_11:
	beq r18, r19, .LBB167_14
	jal r0, .LBB167_15
.LBB167_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB167_11
.LBB167_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB167_15
.LBB167_14:
	addi r17, r17, 1
	bne r15, r17, .LBB167_9
	jal r0, .LBB167_23
.LBB167_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB167_7
.LBB167_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	addi r1, r3, 212
	addi r6, r3, 88
	lui r7, %hi(.L.str.54)
	addi r7, r7, %lo(.L.str.54)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r10, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB167_19
.LBB167_17:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB167_18:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB167_18
.LBB167_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB167_32
.LBB167_20:
	ldw r5, r3+188
	blt r5, r0, .LBB167_26
.LBB167_21:
	ldw r1, r3+184
	ldw r7, r1+4
	bge r5, r7, .LBB167_26
.LBB167_22:
	ldw r1, r1+0
.LBB167_23:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB167_29
.LBB167_24:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB167_33
.LBB167_25:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB167_31
.LBB167_26:
	lui r7, %hi(.L.str.65)
	addi r7, r7, %lo(.L.str.65)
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
	ble r1, r11, .LBB167_32
.LBB167_27:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB167_28:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB167_28
	jal r0, .LBB167_32
.LBB167_29:
	ldw r4, r3+196
	beq r4, r0, .LBB167_31
.LBB167_30:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB167_31:
	addi r1, r0, 1
	stw r3+192, r1
.LBB167_32:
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
.LBB167_33:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.43)
	addi r4, r4, %lo(.L.str.43)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end167:
	.size	pli_rewrite, .Lfunc_end167-pli_rewrite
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
	bne r1, r0, .LBB168_4
.LBB168_1:
	lui r1, %hi(.L.str.66)
	addi r1, r1, %lo(.L.str.66)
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
	ble r1, r11, .LBB168_30
.LBB168_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB168_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB168_3
	jal r0, .LBB168_30
.LBB168_4:
	ldw r11, r3+184
	beq r6, r0, .LBB168_21
.LBB168_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB168_16
.LBB168_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB168_7:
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
	blt r14, r6, .LBB168_20
.LBB168_8:
	add r15, r0, r0
.LBB168_9:
	add r16, r10, r0
	bge r15, r13, .LBB168_12
.LBB168_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB168_13
.LBB168_11:
	beq r16, r17, .LBB168_14
	jal r0, .LBB168_15
.LBB168_12:
	add r17, r10, r0
	bge r15, r5, .LBB168_11
.LBB168_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB168_15
.LBB168_14:
	addi r15, r15, 1
	bne r14, r15, .LBB168_9
	jal r0, .LBB168_20
.LBB168_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB168_7
.LBB168_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	addi r1, r3, 212
	addi r6, r3, 88
	lui r8, %hi(.L.str.54)
	addi r8, r8, %lo(.L.str.54)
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
	ble r1, r11, .LBB168_19
.LBB168_17:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB168_18:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB168_18
.LBB168_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB168_30
.LBB168_20:
	add r13, r3, r0
	jal r0, .LBB168_24
.LBB168_21:
	ldw r12, r3+188
	blt r12, r0, .LBB168_27
.LBB168_22:
	ldw r1, r11+4
	bge r12, r1, .LBB168_27
.LBB168_23:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB168_24:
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
	ldw r1, r13+188
	blt r1, r12, .LBB168_26
.LBB168_25:
	addi r1, r1, -1
	stw r13+188, r1
.LBB168_26:
	addi r1, r0, 1
	stw r13+192, r1
	jal r0, .LBB168_30
.LBB168_27:
	lui r1, %hi(.L.str.67)
	addi r1, r1, %lo(.L.str.67)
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
	ble r1, r11, .LBB168_30
.LBB168_28:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB168_29:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB168_29
.LBB168_30:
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
.Lfunc_end168:
	.size	pli_delete, .Lfunc_end168-pli_delete
                                        # -- End function
	.globl	pli_onkey                       # -- Begin function pli_onkey
	.p2align	2
	.type	pli_onkey,@function
pli_onkey:                              # @pli_onkey
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	addi r4, r0, 1
	blt r5, r4, .LBB169_6
.LBB169_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB169_2:
	ldw r7, r4+-40
	beq r7, r6, .LBB169_4
.LBB169_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB169_2
	jal r0, .LBB169_6
.LBB169_4:
	ldw r5, r4+0
	beq r5, r0, .LBB169_6
.LBB169_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB169_7
.LBB169_6:
	add r4, r0, r0
.LBB169_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end169:
	.size	pli_onkey, .Lfunc_end169-pli_onkey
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
	bgtu r1, r3, .LBB170_3
.LBB170_1:
	lui r4, %hi(.L.str.74)
	addi r4, r4, %lo(.L.str.74)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB170_3
.LBB170_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB170_4
.LBB170_3:
	add r3, r12, r0
.LBB170_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB170_6
.LBB170_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.72)
	addi r4, r4, %lo(.L.str.72)
	lui r5, %hi(.L.str.73)
	addi r5, r5, %lo(.L.str.73)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB170_7
.LBB170_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.70)
	addi r5, r5, %lo(.L.str.70)
	lui r6, %hi(.L.str.71)
	addi r6, r6, %lo(.L.str.71)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.69)
	addi r5, r5, %lo(.L.str.69)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB170_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end170:
	.size	open_dataset, .Lfunc_end170-open_dataset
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
	beq r1, r0, .LBB171_18
.LBB171_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB171_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB171_17
.LBB171_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB171_6
.LBB171_4:
	add r17, r15, r0
.LBB171_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB171_6:
	beq r16, r18, .LBB171_10
.LBB171_7:
	beq r16, r23, .LBB171_10
.LBB171_8:
	addi r25, r24, 1
	blt r25, r14, .LBB171_4
.LBB171_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB171_5
	jal r0, .LBB171_16
.LBB171_10:
	beq r24, r0, .LBB171_12
.LBB171_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB171_13
	jal r0, .LBB171_15
.LBB171_12:
	add r8, r0, r0
.LBB171_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB171_13
.LBB171_14:
	add r8, r20, r0
.LBB171_15:
	ldw r3, r12+184
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB171_2
	jal r0, .LBB171_17
.LBB171_16:
	add r11, r0, r0
.LBB171_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB171_19
.LBB171_18:
	add r11, r0, r0
.LBB171_19:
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
.Lfunc_end171:
	.size	card_load, .Lfunc_end171-card_load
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
.LBB172_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB172_7
.LBB172_2:
	beq r16, r20, .LBB172_21
.LBB172_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_21
.LBB172_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_21
.LBB172_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_21
.LBB172_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB172_15
.LBB172_7:
	beq r16, r20, .LBB172_21
.LBB172_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_21
.LBB172_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB172_18
.LBB172_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB172_18
.LBB172_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_18
.LBB172_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_18
.LBB172_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_18
.LBB172_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB172_18
.LBB172_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB172_19
.LBB172_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB172_19
.LBB172_17:
	ldw r3, r12+184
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
	jal r0, .LBB172_1
.LBB172_18:
	add r16, r14, r0
	jal r0, .LBB172_20
.LBB172_19:
	add r3, r14, r0
	jal r31, free
.LBB172_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB172_21:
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
.Lfunc_end172:
	.size	rec_load, .Lfunc_end172-rec_load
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
	blt r14, r15, .LBB173_38
.LBB173_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB173_3
.LBB173_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB173_34
.LBB173_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB173_6
.LBB173_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB173_4
.LBB173_5:
	ldw r1, sp+124
	jal r0, .LBB173_7
.LBB173_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB173_15
.LBB173_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB173_12
.LBB173_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB173_11
.LBB173_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB173_8
.LBB173_10:
	addi r1, r3, 1
	jal r0, .LBB173_14
.LBB173_11:
	addi r1, r1, 1
	jal r0, .LBB173_15
.LBB173_12:
	add r1, r3, r0
	bne r3, r0, .LBB173_15
.LBB173_13:
	add r1, r0, r0
.LBB173_14:
	stw sp+120, r0
.LBB173_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB173_18
.LBB173_16:
	stw sp+28, r0
.LBB173_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB173_18:
	bne r1, r23, .LBB173_22
.LBB173_19:
	add r3, r24, r0
	blt r23, r15, .LBB173_24
.LBB173_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB173_23
.LBB173_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB173_20
	jal r0, .LBB173_24
.LBB173_22:
	bge r1, r23, .LBB173_24
	jal r0, .LBB173_2
.LBB173_23:
	bltu r4, r5, .LBB173_2
.LBB173_24:
	blt r1, r15, .LBB173_33
.LBB173_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB173_28
.LBB173_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB173_27:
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
	beq r1, r3, .LBB173_30
.LBB173_28:
	blt r3, r23, .LBB173_26
.LBB173_29:
	add r5, r0, r0
	jal r0, .LBB173_27
.LBB173_30:
	stw sp+32, r1
.LBB173_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB173_17
.LBB173_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB173_31
	jal r0, .LBB173_16
.LBB173_33:
	stw sp+32, r1
	bne r1, r0, .LBB173_17
	jal r0, .LBB173_16
.LBB173_34:
	ldw r14, r12+4
	blt r14, r15, .LBB173_38
.LBB173_35:
	addi r1, r12, 11
.LBB173_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB173_40
.LBB173_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB173_36
	jal r0, .LBB173_39
.LBB173_38:
	bne r14, r0, .LBB173_40
.LBB173_39:
	stw r12+0, r0
.LBB173_40:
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
.Lfunc_end173:
	.size	mag_divmod, .Lfunc_end173-mag_divmod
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
	blt r1, r3, .LBB174_2
.LBB174_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB174_2:
	addi r1, r0, 15
	blt r16, r1, .LBB174_8
.LBB174_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB174_4:
	ldw r1, r3+0
	beq r1, r0, .LBB174_8
.LBB174_5:
	addi r4, r1, 208
	addi r3, r1, 216
	bgtu r4, r16, .LBB174_4
.LBB174_6:
	bleu r3, r16, .LBB174_4
.LBB174_7:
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
	bne r11, r0, .LBB174_13
	jal r0, .LBB174_14
.LBB174_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB174_11
.LBB174_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB174_11
.LBB174_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	jal r0, .LBB174_12
.LBB174_11:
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
.LBB174_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB174_14
.LBB174_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	add r5, r11, r0
	jal r31, fprintf
.LBB174_14:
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
.Lfunc_end174:
	.size	comment, .Lfunc_end174-comment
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
	ble r5, r7, .LBB175_2
.LBB175_1:
	addi r1, r0, 1
	jal r0, .LBB175_3
.LBB175_2:
	addi r1, lr, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r8, r0, 0
	sne r1, r1, r8
.LBB175_3:
	addi r8, lr, 1040
	add r8, r3, r8
	ldw r8, r8+0
	beq r8, r0, .LBB175_113
.LBB175_4:
	addi r8, lr, 1024
	add r8, r3, r8
	ldw r14, r8+0
	addi r11, r0, 1
	blt r14, r11, .LBB175_120
.LBB175_5:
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
	jal r0, .LBB175_9
.LBB175_6:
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
.LBB175_7:
	addi r22, r22, 1
.LBB175_8:
	ldw r14, r8+0
	addi r20, r20, -1
	addi r16, r16, 136
	addi r17, r17, 136
	bge r23, r14, .LBB175_120
.LBB175_9:
	add r27, r23, r0
	mul lr, r23, r18
	add r26, r3, lr
	ldbu fp, r26+0
	addi r15, fp, -36
	addi r23, r23, 1
	bgtu r15, r19, .LBB175_48
.LBB175_10:
	slli lr, r15, 2
	lui r13, %hi(.LJTI175_0)
	addi r13, r13, %lo(.LJTI175_0)
	add r13, r13, lr
	ldw r13, r13+0
	jalr r0, r13, 0
.LBB175_11:
	add r25, r3, r0
	add r28, r14, r0
	add r13, r0, r0
.LBB175_12:
	ldbu r12, r25+0
	seq r12, r12, fp
	add r13, r13, r12
	addi r28, r28, -1
	addi r25, r25, 136
	bne r28, r0, .LBB175_12
.LBB175_13:
	addi r25, r0, 1
	bne r13, r25, .LBB175_18
.LBB175_14:
	addi r13, r0, 36
	addi lr, r0, 44
	bgt fp, lr, .LBB175_25
.LBB175_15:
	addi lr, r0, 40
	beq fp, lr, .LBB175_32
.LBB175_16:
	addi r12, r0, 43
	add lr, r13, r0
	bne fp, r12, .LBB175_33
.LBB175_17:
	ldw lr, sp+28
	jal r0, .LBB175_33
.LBB175_18:
	addi r12, r0, 47
	bgtu r15, r12, .LBB175_48
.LBB175_19:
	lui r12, %hi(.LJTI175_1)
	addi r12, r12, %lo(.LJTI175_1)
	add r12, r12, lr
	ldw r12, r12+0
	jalr r0, r12, 0
.LBB175_20:
	add r13, r27, r0
	add r28, r3, r0
	beq r27, r0, .LBB175_23
.LBB175_21:
	ldbu r12, r28+0
	beq r12, fp, .LBB175_34
.LBB175_22:
	addi r28, r28, 136
	addi r13, r13, -1
	bne r13, r0, .LBB175_21
.LBB175_23:
	addi r9, r22, 1
	add lr, r6, r22
	addi r12, r0, 32
	stb lr+0, r12
	add r22, r9, r0
	add r9, r25, r0
	add r21, fp, r0
	jal r0, .LBB175_8
.LBB175_24:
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
	jal r0, .LBB175_95
.LBB175_25:
	addi r12, r0, 45
	ldw lr, sp+36
	beq fp, r12, .LBB175_33
.LBB175_26:
	addi r12, r0, 83
	add lr, r13, r0
	bne fp, r12, .LBB175_33
.LBB175_27:
	ldw lr, sp+24
	jal r0, .LBB175_33
.LBB175_28:
	addi r26, r24, 1
	add r24, r4, r24
	beq r9, r0, .LBB175_80
.LBB175_29:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB175_80
.LBB175_30:
	slli r9, r9, 2
	lui lr, %hi(.LJTI175_5)
	addi lr, lr, %lo(.LJTI175_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB175_31:
	ldw r9, sp+32
	jal r0, .LBB175_79
.LBB175_32:
	ldw lr, sp+32
.LBB175_33:
	addi r12, r22, 1
	add r13, r6, r22
	stb r13+0, lr
	add r22, r12, r0
	jal r0, .LBB175_8
.LBB175_34:
	addi r12, r0, 50
	bgtu r15, r12, .LBB175_48
.LBB175_35:
	lui r12, %hi(.LJTI175_2)
	addi r12, r12, %lo(.LJTI175_2)
	add lr, r12, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB175_36:
	add r26, r4, r24
	ldbu lr, r26+0
	beq r9, r0, .LBB175_93
.LBB175_37:
	andi r9, lr, 255
	addi lr, r0, 48
	bne r9, lr, .LBB175_69
.LBB175_38:
	addi r9, r0, 1
	addi lr, r0, 32
	jal r0, .LBB175_94
.LBB175_39:
	bge r23, r14, .LBB175_59
.LBB175_40:
	add lr, r14, r20
	add r25, r16, r0
	add r15, r0, r0
.LBB175_41:
	ldbu r12, r25+0
	addi r13, r0, 62
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xor r15, r15, r12
	addi lr, lr, -1
	addi r25, r25, 136
	bne lr, r0, .LBB175_41
.LBB175_42:
	beq r15, r0, .LBB175_59
.LBB175_43:
	ldw r7, r26+132
	addi r21, r0, 60
	addi r9, r0, 1
	blt r7, r9, .LBB175_47
.LBB175_44:
	add r7, r6, r22
	add lr, r0, r0
.LBB175_45:
	add r12, r7, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r26+132
	blt lr, r12, .LBB175_45
.LBB175_46:
	add r22, r22, lr
.LBB175_47:
	add r7, r27, r0
	jal r0, .LBB175_8
.LBB175_48:
	addi lr, fp, -67
	andi lr, lr, 255
	addi r13, r0, 1
	bgtu lr, r13, .LBB175_65
.LBB175_49:
	add lr, r6, r22
	blt r5, r13, .LBB175_72
.LBB175_50:
	addi r12, r0, 32
	stb lr+0, r12
	jal r0, .LBB175_75
.LBB175_51:
	beq r9, r0, .LBB175_107
.LBB175_52:
	ldw r9, sp+20
	ldw r9, r9+0
	ble r9, r24, .LBB175_68
.LBB175_53:
	sub r9, r9, r24
	add lr, r4, r24
	add r15, r0, r0
.LBB175_54:
	ldbu r12, lr+0
	addi r13, r0, 48
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xori r15, r12, 1
	addi r9, r9, -1
	addi lr, lr, 1
	bne r9, r0, .LBB175_54
.LBB175_55:
	beq r15, r0, .LBB175_68
.LBB175_56:
	andi lr, r21, 255
	add r9, r0, r0
	addi lr, lr, -36
	addi r12, r0, 47
	bgtu lr, r12, .LBB175_108
.LBB175_57:
	slli lr, lr, 2
	lui r12, %hi(.LJTI175_3)
	addi r12, r12, %lo(.LJTI175_3)
	add lr, r12, lr
	ldw r12, lr+0
	add lr, r21, r0
	jalr r0, r12, 0
.LBB175_58:
	ldw lr, sp+32
	jal r0, .LBB175_106
.LBB175_59:
	ldw lr, r26+132
	addi r12, r0, 1
	blt lr, r12, .LBB175_8
.LBB175_60:
	add lr, r6, r22
	add r15, r0, r0
	jal r0, .LBB175_63
.LBB175_61:
	addi r13, r0, 32
.LBB175_62:
	add r12, lr, r15
	stb r12+0, r13
	addi r15, r15, 1
	ldw r12, r26+132
	bge r15, r12, .LBB175_67
.LBB175_63:
	bne r9, r0, .LBB175_61
.LBB175_64:
	add r12, r17, r15
	ldbu r13, r12+0
	jal r0, .LBB175_62
.LBB175_65:
	addi lr, r0, 41
	bne fp, lr, .LBB175_8
.LBB175_66:
	addi lr, r22, 1
	add r12, r6, r22
	ldw r13, sp+16
	stb r12+0, r13
	add r22, lr, r0
	jal r0, .LBB175_8
.LBB175_67:
	add r22, r22, r15
	jal r0, .LBB175_8
.LBB175_68:
	add r9, r11, r0
	jal r0, .LBB175_108
.LBB175_69:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB175_92
.LBB175_70:
	slli r9, r9, 2
	lui lr, %hi(.LJTI175_4)
	addi lr, lr, %lo(.LJTI175_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB175_71:
	ldw r9, sp+32
	jal r0, .LBB175_91
.LBB175_72:
	addi r13, r0, 67
	bne fp, r13, .LBB175_74
.LBB175_73:
	stb lr+0, r13
	addi r12, r0, 82
	jal r0, .LBB175_75
.LBB175_74:
	addi r12, r0, 68
	stb lr+0, r12
	addi r12, r0, 66
.LBB175_75:
	stb lr+1, r12
	addi r22, r22, 2
	jal r0, .LBB175_8
.LBB175_76:
	ldw r9, sp+28
	jal r0, .LBB175_79
.LBB175_77:
	ldw r9, sp+24
	jal r0, .LBB175_79
.LBB175_78:
	ldw r9, sp+36
.LBB175_79:
	add lr, r6, r22
	stb lr+-1, r9
.LBB175_80:
	ldbu r9, r24+0
	addi lr, r22, 1
	add r13, r6, r22
	stb r13+0, r9
	add r24, r26, r0
	add r22, lr, r0
	add r9, r0, r0
	jal r0, .LBB175_8
.LBB175_81:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	blt r9, r11, .LBB175_80
.LBB175_82:
	add r9, r6, r22
	add r13, r0, r0
.LBB175_83:
	add r14, r9, r13
	addi r15, r0, 32
	stb r14+0, r15
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB175_83
.LBB175_84:
	blt r14, r11, .LBB175_80
.LBB175_85:
	addi r13, lr, 1
	add r14, r0, r0
.LBB175_86:
	add r15, r13, r14
	ldbu r15, r15+0
	add r25, r9, r14
	stb r25+0, r15
	addi r14, r14, 1
	ldw r15, lr+132
	blt r14, r15, .LBB175_86
.LBB175_87:
	add r22, r22, r14
	jal r0, .LBB175_80
.LBB175_88:
	ldw r9, sp+28
	jal r0, .LBB175_91
.LBB175_89:
	ldw r9, sp+24
	jal r0, .LBB175_91
.LBB175_90:
	ldw r9, sp+36
.LBB175_91:
	add lr, r6, r22
	stb lr+-1, r9
.LBB175_92:
	ldbu lr, r26+0
.LBB175_93:
	add r9, r0, r0
.LBB175_94:
	add r12, r6, r22
	stb r12+0, lr
.LBB175_95:
	addi r24, r24, 1
	jal r0, .LBB175_7
.LBB175_96:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	addi r15, r0, 1
	blt r9, r15, .LBB175_92
.LBB175_97:
	add r9, r6, r22
	add r13, r0, r0
.LBB175_98:
	add r12, r9, r13
	addi r14, r0, 32
	stb r12+0, r14
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB175_98
.LBB175_99:
	blt r14, r15, .LBB175_92
.LBB175_100:
	addi r13, lr, 1
	add r14, r0, r0
.LBB175_101:
	add r12, r13, r14
	ldbu r12, r12+0
	add r15, r9, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, lr+132
	blt r14, r12, .LBB175_101
.LBB175_102:
	add r22, r22, r14
	jal r0, .LBB175_92
.LBB175_103:
	ldw lr, sp+28
	jal r0, .LBB175_106
.LBB175_104:
	ldw lr, sp+24
	jal r0, .LBB175_106
.LBB175_105:
	ldw lr, sp+36
.LBB175_106:
	add r9, r6, r22
	stb r9+-1, lr
.LBB175_107:
	add r9, r0, r0
.LBB175_108:
	andi lr, r21, 255
	sgtu r12, lr, r11
	sub r12, r0, r12
	xori lr, lr, 1
	and lr, lr, r12
	xori r21, lr, 1
	jal r0, .LBB175_8
.LBB175_109:
	mul r9, r7, r18
	add r9, r3, r9
	ldw lr, r9+132
	sub r22, r22, lr
	addi r12, r0, 1
	blt lr, r12, .LBB175_107
.LBB175_110:
	addi lr, r9, 1
	add r13, r6, r22
	add r14, r0, r0
.LBB175_111:
	add r12, lr, r14
	ldbu r12, r12+0
	add r15, r13, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, r9+132
	blt r14, r12, .LBB175_111
.LBB175_112:
	add r22, r22, r14
	jal r0, .LBB175_107
.LBB175_113:
	addi r8, lr, 1028
	add r8, r3, r8
	ldw r9, r8+0
	addi r8, r0, 1
	blt r9, r8, .LBB175_117
.LBB175_114:
	addi r10, r0, 48
	add r12, r4, r0
	add r11, r8, r0
.LBB175_115:
	ldbu r13, r12+0
	seq r13, r13, r10
	sub r13, r0, r13
	and r11, r11, r13
	addi r9, r9, -1
	addi r12, r12, 1
	bne r9, r0, .LBB175_115
.LBB175_116:
	beq r11, r0, .LBB175_4
.LBB175_117:
	addi r4, lr, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r8, .LBB175_120
.LBB175_118:
	addi r5, lr, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB175_119:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB175_119
.LBB175_120:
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
.Lfunc_end175:
	.size	pic_edit, .Lfunc_end175-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI175_0,@object
.LJTI175_0:
	.word	.LBB175_11
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_11
	.word	.LBB175_48
	.word	.LBB175_24
	.word	.LBB175_11
	.word	.LBB175_6
	.word	.LBB175_11
	.word	.LBB175_6
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_28
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_39
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_11
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_51
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_24
	.size	.LJTI175_0, 220
	.type	.LJTI175_1,@object
.LJTI175_1:
	.word	.LBB175_20
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_20
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_20
	.word	.LBB175_6
	.word	.LBB175_20
	.word	.LBB175_6
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_39
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_20
	.size	.LJTI175_1, 192
	.type	.LJTI175_2,@object
.LJTI175_2:
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_6
	.word	.LBB175_36
	.word	.LBB175_6
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_39
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_6
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_36
	.word	.LBB175_48
	.word	.LBB175_48
	.word	.LBB175_51
	.size	.LJTI175_2, 204
	.type	.LJTI175_3,@object
.LJTI175_3:
	.word	.LBB175_106
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_58
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_103
	.word	.LBB175_108
	.word	.LBB175_105
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_109
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_108
	.word	.LBB175_104
	.size	.LJTI175_3, 192
	.type	.LJTI175_4,@object
.LJTI175_4:
	.word	.LBB175_91
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_71
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_88
	.word	.LBB175_92
	.word	.LBB175_90
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_96
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_92
	.word	.LBB175_89
	.size	.LJTI175_4, 192
	.type	.LJTI175_5,@object
.LJTI175_5:
	.word	.LBB175_79
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_31
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_76
	.word	.LBB175_80
	.word	.LBB175_78
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_81
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_80
	.word	.LBB175_77
	.size	.LJTI175_5, 192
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
	.size	pli_sysprint, 220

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

	.type	gd_raw,@object                  # @gd_raw
	.local	gd_raw
	.comm	gd_raw,4,4
	.type	gd_rlen,@object                 # @gd_rlen
	.local	gd_rlen
	.comm	gd_rlen,4,4
	.type	.L.str.4,@object                # @.str.4
.L.str.4:
	.asciz	"GET STRING DATA: a name not in the data list"
	.size	.L.str.4, 45

	.type	gd_nsub,@object                 # @gd_nsub
	.local	gd_nsub
	.comm	gd_nsub,4,4
	.type	gd_name,@object                 # @gd_name
	.local	gd_name
	.comm	gd_name,300,4
	.type	gd_subs,@object                 # @gd_subs
	.local	gd_subs
	.comm	gd_subs,64,4
	.type	.L.str.5,@object                # @.str.5
.L.str.5:
	.zero	1
	.size	.L.str.5, 1

	.type	sfile_in,@object                # @sfile_in
	.local	sfile_in
	.comm	sfile_in,220,4
	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.6, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,220,4
	.type	.L.str.7,@object                # @.str.7
.L.str.7:
	.asciz	"%s"
	.size	.L.str.7, 3

	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"%s%d"
	.size	.L.str.8, 5

	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	","
	.size	.L.str.9, 2

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"("
	.size	.L.str.10, 2

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"a decimal result past its precision"
	.size	.L.str.11, 36

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	"%.*f"
	.size	.L.str.12, 5

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"%.20e"
	.size	.L.str.13, 6

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"SQRT of a negative value"
	.size	.L.str.14, 25

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"LOG of a value not positive"
	.size	.L.str.15, 28

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.16, 29

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.17, 30

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.18, 21

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.19, 21

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.20, 22

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"ATAN(0,0)"
	.size	.L.str.21, 10

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"ATAND(0,0)"
	.size	.L.str.22, 11

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.23, 56

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"zero to a negative power (G 9.4.2.15)"
	.size	.L.str.24, 38

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"%.*e"
	.size	.L.str.25, 5

	.type	conv_pos,@object                # @conv_pos
	.data
	.p2align	2, 0x0
conv_pos:
	.word	4294967295                      # 0xffffffff
	.size	conv_pos, 4

	.type	.L.str.26,@object               # @.str.26
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.26:
	.asciz	"COPY with a negative count"
	.size	.L.str.26, 27

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.27, 29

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

	.type	.L.str.28,@object               # @.str.28
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.28:
	.asciz	"SUBSTR outside its string"
	.size	.L.str.28, 26

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	" "
	.size	.L.str.29, 2

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"ONCHAR assigned outside an ON-unit for CONVERSION"
	.size	.L.str.30, 50

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.31, 52

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"SYSPRINT"
	.size	.L.str.32, 9

	.type	pli_sysin,@object               # @pli_sysin
	.bss
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	220
	.size	pli_sysin, 220

	.type	.L.str.33,@object               # @.str.33
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.33:
	.asciz	"SYSIN"
	.size	.L.str.33, 6

	.type	finishing,@object               # @finishing
	.local	finishing
	.comm	finishing,1,4
	.type	pli_rc,@object                  # @pli_rc
	.local	pli_rc
	.comm	pli_rc,4,4
	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.34, 24

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"FREE of the null pointer"
	.size	.L.str.35, 25

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"ALLOCATE: more storage than there can be"
	.size	.L.str.36, 41

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"ALLOCATE: an asterisk takes the current generation's extent, and there is none"
	.size	.L.str.37, 79

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"the area is full"
	.size	.L.str.38, 17

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.39, 41

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"the target area is too small"
	.size	.L.str.40, 29

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.41, 54

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.42, 44

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"pli: no storage\n"
	.size	.L.str.43, 17

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.44, 31

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.45, 66

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.46, 37

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.47, 45

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.48, 35

	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.49, 50

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.50, 41

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.51, 49

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.52, 46

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.53, 29

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"no record has the key"
	.size	.L.str.54, 22

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.55, 34

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.56, 40

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"the record is larger than the variable"
	.size	.L.str.57, 39

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.58, 55

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"no storage for READ SET"
	.size	.L.str.59, 24

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.60, 46

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.61, 28

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.62, 36

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"a record has the key already"
	.size	.L.str.63, 29

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.64, 38

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"REWRITE without a record read"
	.size	.L.str.65, 30

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.66, 37

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"DELETE without a record read"
	.size	.L.str.67, 29

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.68, 31

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"rb"
	.size	.L.str.69, 3

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"r+b"
	.size	.L.str.70, 4

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"wb"
	.size	.L.str.71, 3

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"r"
	.size	.L.str.72, 2

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"w"
	.size	.L.str.73, 2

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"DD_"
	.size	.L.str.74, 4

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.75, 35

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.76, 42

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.77, 41

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.78, 33

	.type	tokb,@object                    # @tokb
	.local	tokb
	.comm	tokb,4,4
	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"the end of the data inside a quoted string"
	.size	.L.str.79, 43

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"pli: no storage for input\n"
	.size	.L.str.80, 27

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"a bit string with a digit its radix lacks"
	.size	.L.str.81, 42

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

	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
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
	.asciz	"the L format is for a file"
	.size	.L.str.119, 27

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"%.17e"
	.size	.L.str.120, 6

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"0"
	.size	.L.str.121, 2

	.type	ein.vb,@object                  # @ein.vb
	.local	ein.vb
	.comm	ein.vb,4,4
	.type	ein.vcap,@object                # @ein.vcap
	.local	ein.vcap
	.comm	ein.vcap,4,4
	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"an input format item needs its width"
	.size	.L.str.122, 37

	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.123, 39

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
