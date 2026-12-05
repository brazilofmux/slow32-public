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
	addi r4, r0, 212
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
	ldw r5, r5+208
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+208, r4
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
	addi r3, r11, 202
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
	stw r12+176, r1
	beq r1, r0, .LBB3_44
.LBB3_35:
	add r4, r12, r0
	addi r1, r0, -1
	stw r12+180, r1
	stw r12+184, r19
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
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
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
	ldw r3, r11+184
	beq r3, r0, .LBB5_17
.LBB5_3:
	ldw r12, r11+84
	beq r12, r0, .LBB5_17
.LBB5_4:
	ldw r14, r11+176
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
	lui r4, %hi(.L.str.75)
	addi r4, r4, %lo(.L.str.75)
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
	lui r4, %hi(.L.str.72)
	addi r4, r4, %lo(.L.str.72)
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
	lui r7, %hi(.L.str.76)
	addi r7, r7, %lo(.L.str.76)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB5_17:
	ldw r1, r11+176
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
	ldw r1, r11+176
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+8
	jal r31, free
	addi r13, r13, 1
	ldw r1, r11+176
	ldw r3, r1+4
	addi r12, r12, 16
	blt r13, r3, .LBB5_20
.LBB5_21:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+176
	jal r31, free
	stw r11+176, r0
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
	addi r3, r13, 202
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
	lui r7, %hi(.L.str.51)
	addi r7, r7, %lo(.L.str.51)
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
	lui r3, %hi(.L.str.77)
	addi r3, r3, %lo(.L.str.77)
	lui r5, %hi(.L.str.78)
	addi r5, r5, %lo(.L.str.78)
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
	jal r0, .LBB14_2
.LBB14_1:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
	ble r13, r0, .LBB14_5
.LBB14_2:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB14_6
.LBB14_3:
	stw r11+148, r12
	bne r1, r15, .LBB14_1
.LBB14_4:
	stw r11+144, r0
	addi r13, r13, -1
	bgt r13, r0, .LBB14_2
.LBB14_5:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB14_6:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, end_of_data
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
	add r11, r3, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB15_4
.LBB15_1:
	addi r3, r0, 1
	stw r11+148, r3
	addi r3, r0, -2
	bne r1, r3, .LBB15_3
.LBB15_2:
	stw r11+144, r0
	jal r0, .LBB15_4
.LBB15_3:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB15_4:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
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
	ldw r1, r3+160
	lui r4, %hi(io_line)
	ldw r5, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB16_4
.LBB16_1:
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
	addi r1, r3, 200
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
	lui r17, %hi(.LJTI17_0)
	addi r17, r17, %lo(.LJTI17_0)
	addi r14, r0, -1
	addi r16, r0, 1
	addi r18, r0, -2
	jal r0, .LBB17_2
.LBB17_1:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_2:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB17_13
.LBB17_3:
	slli r3, r3, 2
	add r3, r17, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB17_4:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_2
.LBB17_5:
	stw r13+148, r16
	bne r1, r18, .LBB17_1
.LBB17_6:
	stw r13+144, r0
	jal r0, .LBB17_2
.LBB17_7:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_10
.LBB17_8:
	stw r13+148, r16
	bne r1, r18, .LBB17_11
.LBB17_9:
	stw r13+144, r0
.LBB17_10:
	ldw r1, r13+152
	beq r1, r0, .LBB17_12
	jal r0, .LBB17_31
.LBB17_11:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
	ldw r1, r13+152
	bne r1, r0, .LBB17_31
.LBB17_12:
	stw r13+152, r16
	jal r0, .LBB17_2
.LBB17_13:
	addi r20, r0, 43
	addi r17, r0, -1
	addi r21, r0, 32
	lui r22, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r16, r0, 1
	addi r23, r0, 0
	addi r24, r0, 59
	addi r19, r0, 44
	add r14, r0, r0
	jal r0, .LBB17_16
.LBB17_14:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_15:
	add r3, r13, r0
	jal r31, in_peek
	addi r14, r14, 1
.LBB17_16:
	ble r1, r20, .LBB17_19
.LBB17_17:
	bne r1, r24, .LBB17_22
.LBB17_18:
	ldw r3, r13+156
	beq r3, r0, .LBB17_23
	jal r0, .LBB17_40
.LBB17_19:
	beq r1, r18, .LBB17_36
.LBB17_20:
	beq r1, r17, .LBB17_40
.LBB17_21:
	bne r1, r21, .LBB17_23
	jal r0, .LBB17_36
.LBB17_22:
	beq r1, r19, .LBB17_36
.LBB17_23:
	addi r5, r14, 2
	ldw r4, r22+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB17_25
.LBB17_24:
	seq r5, r4, r23
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r22+%lo(tokcap), r4
	add r25, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r25, r0
	stw r15+%lo(tokb), r3
	beq r3, r0, .LBB17_136
.LBB17_25:
	add r3, r3, r14
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB17_15
.LBB17_26:
	stw r13+148, r16
	bne r1, r18, .LBB17_14
.LBB17_27:
	stw r13+144, r0
	jal r0, .LBB17_15
.LBB17_28:
	ldw r1, r13+152
	beq r1, r0, .LBB17_35
.LBB17_29:
	ldw r1, r13+148
	beq r1, r0, .LBB17_35
.LBB17_30:
	stw r13+152, r0
.LBB17_31:
	stw r12+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r11+0, r1
	add r14, r0, r0
	jal r0, .LBB17_70
.LBB17_32:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_42
.LBB17_33:
	stw r13+148, r16
	bne r1, r18, .LBB17_41
.LBB17_34:
	stw r13+144, r0
	jal r0, .LBB17_42
.LBB17_35:
	add r3, r13, r0
	jal r31, end_of_data
	jal r0, .LBB17_70
.LBB17_36:
	stw r13+152, r0
	add r3, r13, r0
	add r20, r1, r0
	jal r31, in_peek
	bne r20, r19, .LBB17_63
.LBB17_37:
	beq r1, r17, .LBB17_67
.LBB17_38:
	stw r13+148, r16
	bne r1, r18, .LBB17_66
.LBB17_39:
	stw r13+144, r0
	stw r13+152, r16
	jal r0, .LBB17_69
.LBB17_40:
	stw r13+152, r0
	jal r0, .LBB17_69
.LBB17_41:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_42:
	addi r17, r0, 39
	lui r20, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r21, r0, 0
	add r22, r0, r0
	jal r0, .LBB17_44
.LBB17_43:
	ldw r3, r13+140
	addi r3, r3, 1
	stw r13+140, r3
	bne r1, r18, .LBB17_47
.LBB17_44:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_60
.LBB17_45:
	stw r13+148, r16
	bne r1, r18, .LBB17_43
.LBB17_46:
	stw r13+144, r0
	beq r1, r18, .LBB17_44
.LBB17_47:
	beq r1, r17, .LBB17_51
.LBB17_48:
	beq r1, r14, .LBB17_60
.LBB17_49:
	addi r5, r22, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB17_59
.LBB17_50:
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
	bne r3, r0, .LBB17_59
	jal r0, .LBB17_136
.LBB17_51:
	add r3, r13, r0
	jal r31, in_peek
	add r15, r1, r0
	add r3, r13, r0
	jal r31, in_peek
	bne r15, r17, .LBB17_71
.LBB17_52:
	beq r1, r14, .LBB17_56
.LBB17_53:
	stw r13+148, r16
	bne r1, r18, .LBB17_55
.LBB17_54:
	stw r13+144, r0
	jal r0, .LBB17_56
.LBB17_55:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_56:
	addi r4, r22, 2
	ldw r1, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	bge r4, r1, .LBB17_58
.LBB17_57:
	add r1, r17, r0
	jal r0, .LBB17_59
.LBB17_58:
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
	add r1, r17, r0
	beq r3, r0, .LBB17_136
.LBB17_59:
	add r3, r3, r22
	stb r3+0, r1
	addi r22, r22, 1
	jal r0, .LBB17_44
.LBB17_60:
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
	ble r1, r11, .LBB17_70
.LBB17_61:
	lui r13, %hi(on_st)
	addi r15, r0, 48
.LBB17_62:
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
	bgt r1, r11, .LBB17_62
	jal r0, .LBB17_70
.LBB17_63:
	beq r1, r17, .LBB17_69
.LBB17_64:
	stw r13+148, r16
	bne r1, r18, .LBB17_68
.LBB17_65:
	stw r13+144, r0
	jal r0, .LBB17_69
.LBB17_66:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_67:
	stw r13+152, r16
	jal r0, .LBB17_69
.LBB17_68:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_69:
	ldw r1, r15+%lo(tokb)
	add r3, r1, r14
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r14
	addi r14, r0, 3
.LBB17_70:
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
.LBB17_71:
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB17_75
.LBB17_72:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_77
.LBB17_73:
	addi r3, r0, 1
	stw r13+148, r3
	bne r1, r18, .LBB17_76
.LBB17_74:
	stw r13+144, r0
	jal r0, .LBB17_77
.LBB17_75:
	add r17, r22, r0
	jal r0, .LBB17_104
.LBB17_76:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_77:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB17_81
.LBB17_78:
	addi r3, r0, 49
	beq r1, r3, .LBB17_82
.LBB17_79:
	addi r3, r0, 50
	bne r1, r3, .LBB17_83
.LBB17_80:
	addi r23, r0, 2
	jal r0, .LBB17_84
.LBB17_81:
	addi r23, r0, 1
	jal r0, .LBB17_88
.LBB17_82:
	addi r23, r0, 1
	jal r0, .LBB17_84
.LBB17_83:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r23, r1, 4
.LBB17_84:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB17_88
.LBB17_85:
	addi r3, r0, 1
	stw r13+148, r3
	bne r1, r18, .LBB17_87
.LBB17_86:
	stw r13+144, r0
	jal r0, .LBB17_88
.LBB17_87:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_88:
	slli r1, r22, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB17_136
.LBB17_89:
	add r15, r1, r0
	beq r22, r0, .LBB17_102
.LBB17_90:
	addi r24, r0, 1
	sll r25, r24, r23
	addi r26, r23, -1
	lui r16, %hi(.L.str.80)
	addi r16, r16, %lo(.L.str.80)
	add r27, r15, r0
	add r17, r0, r0
	add r28, r0, r0
.LBB17_91:
	add fp, r17, r0
	ldw r1, r19+%lo(tokb)
	add r1, r1, r28
	ldbu r3, r1+0
	jal r31, toupper
	add r17, r1, r0
	add r3, r16, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r21
	sne r4, r17, r21
	sub r1, r1, r16
	xor r1, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r1, r1, r14
	blt r1, r0, .LBB17_114
.LBB17_92:
	bge r1, r25, .LBB17_114
.LBB17_93:
	add r17, fp, r23
	add r3, r26, r0
	add r4, r27, r0
.LBB17_94:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r21
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r14, .LBB17_94
.LBB17_95:
	addi r28, r28, 1
	add r27, r27, r23
	bne r28, r22, .LBB17_91
.LBB17_96:
	blt r17, r24, .LBB17_102
.LBB17_97:
	ldw r3, r20+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	add r16, r23, fp
	add r22, r0, r0
	jal r0, .LBB17_99
.LBB17_98:
	addi r4, r22, 1
	add r5, r1, r22
	stb r5+0, r23
	add r22, r4, r0
	beq r16, r4, .LBB17_103
.LBB17_99:
	add r4, r15, r22
	ldbu r23, r4+0
	addi r4, r22, 2
	blt r4, r3, .LBB17_98
.LBB17_100:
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
	beq r1, r0, .LBB17_136
.LBB17_101:
	ldw r3, r20+%lo(tokcap)
	jal r0, .LBB17_98
.LBB17_102:
	add r17, r0, r0
.LBB17_103:
	add r3, r15, r0
	jal r31, free
	addi r16, r0, 2
.LBB17_104:
	add r3, r13, r0
	jal r31, in_peek
	stw r13+152, r0
	addi r3, r0, 31
	ble r1, r3, .LBB17_109
.LBB17_105:
	addi r3, r0, 32
	beq r1, r3, .LBB17_111
.LBB17_106:
	addi r3, r0, 59
	beq r1, r3, .LBB17_117
.LBB17_107:
	addi r3, r0, 44
	bne r1, r3, .LBB17_118
.LBB17_108:
	add r3, r13, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r13+152, r1
	jal r0, .LBB17_134
.LBB17_109:
	beq r1, r18, .LBB17_111
.LBB17_110:
	beq r1, r14, .LBB17_134
	jal r0, .LBB17_118
.LBB17_111:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_134
.LBB17_112:
	addi r3, r0, 1
	stw r13+148, r3
	bne r1, r18, .LBB17_133
.LBB17_113:
	stw r13+144, r0
	jal r0, .LBB17_134
.LBB17_114:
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
	ble r1, r11, .LBB17_70
.LBB17_115:
	lui r13, %hi(on_st)
	addi r15, r0, 48
.LBB17_116:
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
	bgt r1, r11, .LBB17_116
	jal r0, .LBB17_70
.LBB17_117:
	ldw r3, r13+156
	bne r3, r0, .LBB17_134
.LBB17_118:
	addi r15, r0, 3
	addi r16, r0, 58
	addi r22, r0, 2
	addi r23, r0, 32
	addi r24, r0, 44
	addi r25, r0, 1
	addi r26, r0, 59
	jal r0, .LBB17_121
.LBB17_119:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_120:
	add r3, r13, r0
	jal r31, in_peek
	addi r17, r17, 1
.LBB17_121:
	ble r1, r16, .LBB17_124
.LBB17_122:
	bne r1, r26, .LBB17_127
.LBB17_123:
	ldw r3, r13+156
	beq r3, r0, .LBB17_127
	jal r0, .LBB17_132
.LBB17_124:
	addi r3, r1, 2
	bltu r3, r22, .LBB17_132
.LBB17_125:
	beq r1, r23, .LBB17_132
.LBB17_126:
	beq r1, r24, .LBB17_132
.LBB17_127:
	addi r5, r17, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB17_129
.LBB17_128:
	seq r5, r4, r21
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r20+%lo(tokcap), r4
	add r27, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r27, r0
	stw r19+%lo(tokb), r3
	beq r3, r0, .LBB17_136
.LBB17_129:
	add r3, r3, r17
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r14, .LBB17_120
.LBB17_130:
	stw r13+148, r25
	bne r1, r18, .LBB17_119
.LBB17_131:
	stw r13+144, r0
	jal r0, .LBB17_120
.LBB17_132:
	add r14, r15, r0
	jal r0, .LBB17_135
.LBB17_133:
	ldw r1, r13+140
	addi r1, r1, 1
	stw r13+140, r1
.LBB17_134:
	add r14, r16, r0
.LBB17_135:
	ldw r1, r19+%lo(tokb)
	add r3, r1, r17
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r17
	jal r0, .LBB17_70
.LBB17_136:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end17:
	.size	pli_get_item, .Lfunc_end17-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI17_0,@object
.LJTI17_0:
	.word	.LBB17_4
	.word	.LBB17_28
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_4
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_32
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_13
	.word	.LBB17_7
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
	ldw r1, r11+160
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
	ldw r1, r11+160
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
	add r11, r3, r0
	lui r14, %hi(gd_field)
	ldw r1, r14+%lo(gd_field)
	lui r13, %hi(gd_flen)
	ldw r3, r13+%lo(gd_flen)
	beq r4, r0, .LBB20_35
.LBB20_1:
	addi r5, r3, 2
	lui r15, %hi(gd_fcap)
	ldw r4, r15+%lo(gd_fcap)
	blt r5, r4, .LBB20_4
.LBB20_2:
	addi r3, r0, 0
	seq r3, r4, r3
	slli r4, r4, 1
	sub r3, r0, r3
	xori r5, r4, 128
	and r3, r5, r3
	xor r4, r4, r3
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_3:
	ldw r3, r13+%lo(gd_flen)
.LBB20_4:
	addi r4, r3, 1
	stw r13+%lo(gd_flen), r4
	add r1, r1, r3
	addi r3, r0, 61
	stb r1+0, r3
	addi r4, sp, 28
	addi r5, sp, 24
	add r3, r11, r0
	jal r31, pli_get_item
	add r12, r1, r0
	addi r16, r1, -1
	addi r17, r0, 1
	bgtu r16, r17, .LBB20_9
.LBB20_5:
	ldw r3, r13+%lo(gd_flen)
	addi r5, r3, 2
	ldw r4, r15+%lo(gd_fcap)
	ldw r1, r14+%lo(gd_field)
	blt r5, r4, .LBB20_8
.LBB20_6:
	addi r3, r0, 0
	seq r3, r4, r3
	slli r4, r4, 1
	sub r3, r0, r3
	xori r5, r4, 128
	and r3, r5, r3
	xor r4, r4, r3
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_7:
	ldw r3, r13+%lo(gd_flen)
.LBB20_8:
	addi r4, r3, 1
	stw r13+%lo(gd_flen), r4
	add r1, r1, r3
	addi r3, r0, 39
	stb r1+0, r3
	jal r0, .LBB20_10
.LBB20_9:
	ble r12, r0, .LBB20_34
.LBB20_10:
	ldw r18, sp+24
	ldw r1, r14+%lo(gd_field)
	ldw r3, r13+%lo(gd_flen)
	blt r18, r17, .LBB20_24
.LBB20_11:
	ldw r19, sp+28
	addi r20, r0, 39
	addi r21, r0, 0
	jal r0, .LBB20_14
.LBB20_12:
	add r3, r4, r0
.LBB20_13:
	addi r18, r18, -1
	addi r19, r19, 1
	beq r18, r0, .LBB20_23
.LBB20_14:
	ldbu r22, r19+0
	addi r5, r3, 2
	ldw r4, r15+%lo(gd_fcap)
	blt r5, r4, .LBB20_17
.LBB20_15:
	seq r3, r4, r21
	slli r4, r4, 1
	sub r3, r0, r3
	xori r5, r4, 128
	and r3, r5, r3
	xor r4, r4, r3
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_16:
	ldw r3, r13+%lo(gd_flen)
.LBB20_17:
	addi r4, r3, 1
	stw r13+%lo(gd_flen), r4
	add r5, r1, r3
	stb r5+0, r22
	bne r12, r17, .LBB20_12
.LBB20_18:
	ldbu r5, r19+0
	bne r5, r20, .LBB20_12
.LBB20_19:
	addi r5, r3, 3
	ldw r3, r15+%lo(gd_fcap)
	ldw r1, r14+%lo(gd_field)
	blt r5, r3, .LBB20_22
.LBB20_20:
	seq r4, r3, r21
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 128
	and r4, r5, r4
	xor r4, r3, r4
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_21:
	ldw r4, r13+%lo(gd_flen)
.LBB20_22:
	addi r3, r4, 1
	stw r13+%lo(gd_flen), r3
	add r4, r1, r4
	stb r4+0, r20
	jal r0, .LBB20_13
.LBB20_23:
	ldw r1, r14+%lo(gd_field)
	ldw r3, r13+%lo(gd_flen)
.LBB20_24:
	bgtu r16, r17, .LBB20_35
.LBB20_25:
	addi r5, r3, 2
	ldw r4, r15+%lo(gd_fcap)
	blt r5, r4, .LBB20_28
.LBB20_26:
	addi r3, r0, 0
	seq r3, r4, r3
	slli r4, r4, 1
	sub r3, r0, r3
	xori r5, r4, 128
	and r3, r5, r3
	xor r4, r4, r3
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_27:
	ldw r3, r13+%lo(gd_flen)
.LBB20_28:
	addi r4, r3, 1
	stw r13+%lo(gd_flen), r4
	add r5, r1, r3
	addi r6, r0, 39
	stb r5+0, r6
	addi r5, r0, 2
	bne r12, r5, .LBB20_33
.LBB20_29:
	addi r5, r3, 3
	ldw r3, r15+%lo(gd_fcap)
	blt r5, r3, .LBB20_32
.LBB20_30:
	addi r4, r0, 0
	seq r4, r3, r4
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 128
	and r4, r5, r4
	xor r4, r3, r4
	stw r15+%lo(gd_fcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r14+%lo(gd_field), r1
	beq r1, r0, .LBB20_43
.LBB20_31:
	ldw r4, r13+%lo(gd_flen)
.LBB20_32:
	addi r3, r4, 1
	stw r13+%lo(gd_flen), r3
	add r4, r1, r4
	addi r5, r0, 66
	stb r4+0, r5
	jal r0, .LBB20_35
.LBB20_33:
	add r3, r4, r0
	jal r0, .LBB20_35
.LBB20_34:
	ldw r1, r14+%lo(gd_field)
	ldw r3, r13+%lo(gd_flen)
.LBB20_35:
	add r3, r1, r3
	stb r3+0, r0
	ldw r3, r11+160
	lui r4, %hi(io_line)
	ldw r5, r4+%lo(io_line)
	addi r4, r0, 1
	bne r3, r4, .LBB20_39
.LBB20_36:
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
	ble r1, r11, .LBB20_42
.LBB20_37:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB20_38:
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
	bgt r1, r11, .LBB20_38
	jal r0, .LBB20_42
.LBB20_39:
	addi r3, r11, 207
	addi r6, r11, 88
	addi r4, r0, 10
	add r7, r1, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB20_42
.LBB20_40:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB20_41:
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
	bgt r1, r11, .LBB20_41
.LBB20_42:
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
.LBB20_43:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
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
	addi r18, r0, 31
	addi r17, r0, -2
	addi r12, r0, -1
	addi r19, r0, 32
	addi r13, r0, 44
	jal r0, .LBB21_2
.LBB21_1:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB21_2:
	add r3, r11, r0
	jal r31, in_peek
	ble r1, r18, .LBB21_5
.LBB21_3:
	beq r1, r19, .LBB21_6
.LBB21_4:
	beq r1, r13, .LBB21_6
	jal r0, .LBB21_9
.LBB21_5:
	bne r1, r17, .LBB21_13
.LBB21_6:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r12, .LBB21_2
.LBB21_7:
	stw r11+148, r16
	bne r1, r17, .LBB21_1
.LBB21_8:
	stw r11+144, r0
	jal r0, .LBB21_2
.LBB21_9:
	addi r3, r0, 59
	bne r1, r3, .LBB21_15
.LBB21_10:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r12, .LBB21_40
.LBB21_11:
	stw r11+148, r16
	bne r1, r17, .LBB21_39
.LBB21_12:
	stw r11+144, r0
	jal r0, .LBB21_40
.LBB21_13:
	bne r1, r12, .LBB21_15
.LBB21_14:
	add r3, r11, r0
	jal r31, end_of_data
	stw r11+156, r0
	jal r0, .LBB21_47
.LBB21_15:
	lui r14, %hi(gd_flen)
	stw r14+%lo(gd_flen), r0
	lui r21, %hi(gd_fcap)
	lui r15, %hi(gd_field)
	addi r22, r0, 0
	addi r23, r0, 59
	addi r20, r0, 61
	jal r0, .LBB21_18
.LBB21_16:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB21_17:
	add r3, r11, r0
	jal r31, in_peek
.LBB21_18:
	ble r1, r18, .LBB21_22
.LBB21_19:
	beq r1, r19, .LBB21_28
.LBB21_20:
	beq r1, r23, .LBB21_31
.LBB21_21:
	bne r1, r20, .LBB21_24
	jal r0, .LBB21_31
.LBB21_22:
	beq r1, r17, .LBB21_28
.LBB21_23:
	beq r1, r12, .LBB21_31
.LBB21_24:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r21+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB21_27
.LBB21_25:
	add r24, r1, r0
	seq r1, r5, r22
	slli r4, r5, 1
	sub r1, r0, r1
	xori r5, r4, 128
	and r1, r5, r1
	xor r4, r4, r1
	stw r21+%lo(gd_fcap), r4
	jal r31, realloc
	stw r15+%lo(gd_field), r1
	beq r1, r0, .LBB21_83
.LBB21_26:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r24, r0
.LBB21_27:
	addi r5, r4, 1
	stw r14+%lo(gd_flen), r5
	add r3, r3, r4
	stb r3+0, r1
.LBB21_28:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r12, .LBB21_17
.LBB21_29:
	stw r11+148, r16
	bne r1, r17, .LBB21_16
.LBB21_30:
	stw r11+144, r0
	jal r0, .LBB21_17
.LBB21_31:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r21+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB21_34
.LBB21_32:
	add r18, r1, r0
	seq r1, r5, r22
	slli r4, r5, 1
	sub r1, r0, r1
	xori r5, r4, 128
	and r1, r5, r1
	xor r4, r4, r1
	stw r21+%lo(gd_fcap), r4
	jal r31, realloc
	stw r15+%lo(gd_field), r1
	beq r1, r0, .LBB21_83
.LBB21_33:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r18, r0
.LBB21_34:
	add r3, r3, r4
	stb r3+0, r0
	stw r14+%lo(gd_flen), r4
	bne r1, r20, .LBB21_38
.LBB21_35:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r12, .LBB21_42
.LBB21_36:
	stw r11+148, r16
	bne r1, r17, .LBB21_41
.LBB21_37:
	stw r11+144, r0
	jal r0, .LBB21_42
.LBB21_38:
	add r3, r11, r0
	add r4, r0, r0
	jal r0, .LBB21_46
.LBB21_39:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB21_40:
	stw r11+156, r0
	add r12, r0, r0
	jal r0, .LBB21_47
.LBB21_41:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB21_42:
	lui r17, %hi(gd_nsub)
	stw r17+%lo(gd_nsub), r0
	ldw r1, r14+%lo(gd_flen)
	blt r1, r16, .LBB21_44
.LBB21_43:
	ldw r1, r15+%lo(gd_field)
	ldbu r3, r1+0
	addi r19, r0, 40
	bne r3, r19, .LBB21_48
.LBB21_44:
	lui r1, %hi(gd_name)
	stb r1+%lo(gd_name), r0
.LBB21_45:
	addi r4, r0, 1
	add r3, r11, r0
.LBB21_46:
	jal r31, pli_gd_noname
	addi r12, r0, 2
.LBB21_47:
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
.LBB21_48:
	addi r20, r0, 29
	addi r22, r0, 95
	lui r21, %hi(gd_name)
	addi r21, r21, %lo(gd_name)
	lui r1, 131073
	addi r23, r1, -2045
	addi r24, r0, 298
	add r4, r16, r0
	add r25, r0, r0
.LBB21_49:
	add r18, r4, r0
	andi r3, r3, 255
	jal r31, toupper
	add r12, r1, r0
	add r3, r1, r0
	jal r31, isalnum
	beq r1, r0, .LBB21_51
.LBB21_50:
	addi r1, r25, 1
	add r3, r25, r21
	stb r3+0, r12
	add r25, r1, r0
	jal r0, .LBB21_57
.LBB21_51:
	addi r1, r12, -35
	bgtu r1, r20, .LBB21_53
.LBB21_52:
	sll r3, r16, r1
	and r3, r3, r23
	bne r3, r0, .LBB21_54
.LBB21_53:
	bne r12, r22, .LBB21_55
.LBB21_54:
	addi r3, r25, 1
	add r4, r25, r21
	stb r4+0, r12
	add r25, r3, r0
.LBB21_55:
	bgtu r1, r20, .LBB21_60
.LBB21_56:
	sll r1, r16, r1
	and r1, r1, r23
	beq r1, r0, .LBB21_60
.LBB21_57:
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB21_61
.LBB21_58:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r19, .LBB21_61
.LBB21_59:
	addi r4, r18, 1
	ble r25, r24, .LBB21_49
	jal r0, .LBB21_61
.LBB21_60:
	beq r12, r22, .LBB21_57
	jal r0, .LBB21_45
.LBB21_61:
	add r3, r25, r21
	stb r3+0, r0
	beq r25, r0, .LBB21_45
.LBB21_62:
	addi r12, r0, 1
	beq r18, r1, .LBB21_47
.LBB21_63:
	addi r16, r0, 45
	addi r19, r0, 43
	addi r20, r0, 15
	lui r21, %hi(gd_subs)
	addi r21, r21, %lo(gd_subs)
	addi r22, r0, 10
.LBB21_64:
	addi r24, r18, 1
	bge r24, r1, .LBB21_68
.LBB21_65:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r24
	ldbu r3, r3+0
	beq r3, r16, .LBB21_67
.LBB21_66:
	add r23, r12, r0
	bne r3, r19, .LBB21_69
.LBB21_67:
	addi r24, r18, 2
	sne r23, r3, r16
	jal r0, .LBB21_69
.LBB21_68:
	add r23, r12, r0
.LBB21_69:
	bge r24, r1, .LBB21_45
.LBB21_70:
	ldw r1, r15+%lo(gd_field)
	add r26, r0, r0
	add r25, r0, r0
.LBB21_71:
	add r1, r1, r24
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB21_75
.LBB21_72:
	beq r26, r22, .LBB21_45
.LBB21_73:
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
	blt r18, r4, .LBB21_71
.LBB21_74:
	add r26, r12, r0
	jal r0, .LBB21_76
.LBB21_75:
	add r18, r24, r26
.LBB21_76:
	beq r26, r0, .LBB21_45
.LBB21_77:
	ldw r1, r17+%lo(gd_nsub)
	bgt r1, r20, .LBB21_45
.LBB21_78:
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
	bge r18, r1, .LBB21_45
.LBB21_79:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r13, .LBB21_64
.LBB21_80:
	addi r4, r0, 41
	bne r3, r4, .LBB21_45
.LBB21_81:
	addi r3, r18, 1
	bne r3, r1, .LBB21_45
.LBB21_82:
	addi r12, r0, 1
	jal r0, .LBB21_47
.LBB21_83:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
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
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r11, r3, r0
	lui r12, %hi(gd_field)
	ldw r3, r12+%lo(gd_field)
	beq r3, r0, .LBB24_2
.LBB24_1:
	jal r31, strlen
	ldw r3, r12+%lo(gd_field)
	jal r0, .LBB24_3
.LBB24_2:
	add r3, r0, r0
	add r1, r0, r0
.LBB24_3:
	stw r11+0, r1
	addi r1, r0, 0
	seq r1, r3, r1
	lui r4, %hi(.L.str.4)
	addi r4, r4, %lo(.L.str.4)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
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
	addi r5, r0, 212
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r13, r0, 1
	lui r1, %hi(sfile_in+160)
	stw r1+%lo(sfile_in+160), r13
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
	addi r5, r0, 212
	add r3, r13, r0
	add r4, r0, r0
	jal r31, memset
	addi r1, r0, 2
	lui r3, %hi(sfile_out+160)
	stw r3+%lo(sfile_out+160), r1
	lui r1, %hi(sfile_out+164)
	stw r1+%lo(sfile_out+164), r12
	lui r1, %hi(sfile_out+172)
	stw r1+%lo(sfile_out+172), r11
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
	ldw r1, r3+168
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
	addi r3, r11, 201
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
	ldw r1, r3+160
	addi r5, r0, 2
	bne r1, r5, .LBB29_3
.LBB29_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+168
	ldw r5, r3+172
	bge r1, r5, .LBB29_4
.LBB29_2:
	ldw r5, r3+164
	addi r6, r1, 1
	stw r3+168, r6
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
	lui r7, %hi(.L.str.82)
	addi r7, r7, %lo(.L.str.82)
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
	ldw r1, r3+160
	addi r3, r0, 2
	bne r1, r3, .LBB30_3
.LBB30_1:
	ldw r1, r11+168
	ldw r3, r11+172
	bge r1, r3, .LBB30_5
.LBB30_2:
	ldw r3, r11+164
	addi r4, r1, 1
	stw r11+168, r4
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
	lui r7, %hi(.L.str.82)
	addi r7, r7, %lo(.L.str.82)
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
	addi r3, r11, 201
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
	ldw r1, r3+160
	addi r3, r0, 2
	beq r1, r3, .LBB33_16
.LBB33_1:
	ldw r1, r11+20
	beq r1, r0, .LBB33_14
.LBB33_2:
	addi r13, r11, 201
	addi r14, r11, 88
	addi r15, r11, 206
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
	beq r3, r0, .LBB52_4
.LBB52_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB52_2:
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
	bgtu r7, r6, .LBB52_2
.LBB52_3:
	addi r3, r5, 1
	jal r0, .LBB52_5
.LBB52_4:
	addi r3, r0, 1
.LBB52_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB52_11
.LBB52_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB52_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB52_7
.LBB52_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB52_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB52_12
.LBB52_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB52_9
.LBB52_11:
	stw sp+24, r0
.LBB52_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB52_15
.LBB52_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB52_14:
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
	bgtu r8, r4, .LBB52_14
	jal r0, .LBB52_16
.LBB52_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB52_16:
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
.Lfunc_end52:
	.size	pli_dec2char, .Lfunc_end52-pli_dec2char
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
.Lfunc_end53:
	.size	pli_put_dec, .Lfunc_end53-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI54_0,@object
.LCPI54_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI54_0, 8
	.type	.LCPI54_1,@object
.LCPI54_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI54_1, 8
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
	beq r5, r0, .LBB54_4
.LBB54_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB54_2:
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
	bgtu r10, r9, .LBB54_2
.LBB54_3:
	addi r3, r8, 1
	jal r0, .LBB54_5
.LBB54_4:
	addi r3, r0, 1
.LBB54_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB54_11
.LBB54_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB54_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB54_7
.LBB54_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB54_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB54_12
.LBB54_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB54_9
.LBB54_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB54_13
.LBB54_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB54_13:
	lui r8, %hi(.LCPI54_0)
	addi r8, r8, %lo(.LCPI54_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB54_16
.LBB54_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI54_1)
	addi r9, r9, %lo(.LCPI54_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB54_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB54_15
.LBB54_16:
	beq r1, r0, .LBB54_19
.LBB54_17:
	lui r8, %hi(.LCPI54_1)
	addi r8, r8, %lo(.LCPI54_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB54_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB54_18
.LBB54_19:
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
.Lfunc_end54:
	.size	pli_dec2dbl, .Lfunc_end54-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI55_0,@object
.LCPI55_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI55_0, 8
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
	lui r1, %hi(.LCPI55_0)
	addi r1, r1, %lo(.LCPI55_0)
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
	blt r1, r4, .LBB55_11
.LBB55_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB55_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB55_4
.LBB55_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB55_4:
	blt r4, r1, .LBB55_6
.LBB55_5:
	addi r4, r4, -1
	blt r3, r7, .LBB55_2
.LBB55_6:
	blt r3, r1, .LBB55_10
.LBB55_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB55_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB55_12
.LBB55_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB55_8
	jal r0, .LBB55_11
.LBB55_10:
	bne r3, r0, .LBB55_12
.LBB55_11:
	stw sp+24, r0
.LBB55_12:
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
.Lfunc_end55:
	.size	pli_dbl2dec, .Lfunc_end55-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI56_0,@object
.LCPI56_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI56_0, 8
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
	lui r1, %hi(.LCPI56_0)
	addi r1, r1, %lo(.LCPI56_0)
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
	beq r1, r0, .LBB56_2
.LBB56_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB56_3
.LBB56_2:
	add r1, r0, r0
.LBB56_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB56_9
.LBB56_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB56_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB56_7
.LBB56_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB56_7:
	bgeu r4, r13, .LBB56_9
.LBB56_8:
	addi r4, r4, 1
	blt r7, r6, .LBB56_5
.LBB56_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB56_18
.LBB56_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB56_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB56_17
.LBB56_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB56_11
.LBB56_13:
	addi r4, r0, 2
	blt r12, r4, .LBB56_16
.LBB56_14:
	add r4, r3, r0
.LBB56_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB56_15
.LBB56_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB56_18
.LBB56_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB56_18:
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
	blt r12, r1, .LBB56_21
.LBB56_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB56_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB56_20
.LBB56_21:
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
	bltu r3, r4, .LBB56_23
.LBB56_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB56_24
.LBB56_23:
	add r1, r5, r0
.LBB56_24:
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
.Lfunc_end56:
	.size	pli_flt2char, .Lfunc_end56-pli_flt2char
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
.Lfunc_end57:
	.size	pli_put_flt, .Lfunc_end57-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI58_0,@object
.LCPI58_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI58_0, 8
	.type	.LCPI58_1,@object
.LCPI58_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI58_1, 8
	.type	.LCPI58_2,@object
.LCPI58_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI58_2, 8
	.type	.LCPI58_3,@object
.LCPI58_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI58_3, 8
	.type	.LCPI58_4,@object
.LCPI58_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI58_4, 8
	.type	.LCPI58_5,@object
.LCPI58_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI58_5, 8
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
	lui r1, %hi(.LCPI58_0)
	addi r1, r1, %lo(.LCPI58_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 33
	bgtu r3, r1, .LBB58_74
.LBB58_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI58_0)
	addi r3, r3, %lo(.LJTI58_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB58_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_4
.LBB58_3:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_4:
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
.LBB58_5:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB58_66
.LBB58_6:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_8
.LBB58_7:
	lui r7, %hi(.L.str.26)
	addi r7, r7, %lo(.L.str.26)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_8:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_11
.LBB58_9:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_11
.LBB58_10:
	lui r7, %hi(.L.str.27)
	addi r7, r7, %lo(.L.str.27)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_11:
	feq.d r1, r12, r16
	bne r1, r0, .LBB58_74
	jal r0, .LBB58_22
.LBB58_12:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB58_74
.LBB58_13:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_15
.LBB58_14:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB58_15:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB58_74
.LBB58_16:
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
.LBB58_17:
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
.LBB58_18:
	feq.d r11, r12, r16
	xori r1, r11, 1
	bne r1, r0, .LBB58_21
.LBB58_19:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_21
.LBB58_20:
	lui r7, %hi(.L.str.27)
	addi r7, r7, %lo(.L.str.27)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_21:
	bne r11, r0, .LBB58_74
.LBB58_22:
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
.LBB58_23:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_26
.LBB58_24:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_26
.LBB58_25:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_26:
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
.LBB58_27:
	flt.d r1, r14, r12
	jal r0, .LBB58_53
.LBB58_28:
	feq.d r1, r12, r16
	bne r1, r0, .LBB58_74
.LBB58_29:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+20
	fcvt.d.w r16, r1
	jal r0, .LBB58_74
.LBB58_30:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB58_60
.LBB58_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB58_57
.LBB58_32:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_34
.LBB58_33:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_34:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI58_5)
	addi r1, r1, %lo(.LCPI58_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB58_74
.LBB58_35:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_37
.LBB58_36:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_37:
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
.LBB58_38:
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
.LBB58_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI58_3)
	addi r1, r1, %lo(.LCPI58_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB58_41
.LBB58_40:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_41:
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
.LBB58_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI58_3)
	addi r1, r1, %lo(.LCPI58_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB58_44
.LBB58_43:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_44:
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
.LBB58_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI58_3)
	addi r1, r1, %lo(.LCPI58_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB58_47
.LBB58_46:
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_47:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI58_4)
	addi r1, r1, %lo(.LCPI58_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB58_74
.LBB58_48:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_50
.LBB58_49:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_50:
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
.LBB58_51:
	lui r1, %hi(.LCPI58_2)
	addi r1, r1, %lo(.LCPI58_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI58_1)
	addi r1, r1, %lo(.LCPI58_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB58_55
.LBB58_52:
	flt.d r1, r12, r14
.LBB58_53:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB58_74
.LBB58_54:
	add r3, r12, r0
	add r4, r13, r0
.LBB58_55:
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
.LBB58_56:
	lui r1, %hi(.LCPI58_2)
	addi r1, r1, %lo(.LCPI58_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI58_1)
	addi r1, r1, %lo(.LCPI58_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB58_57:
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
.LBB58_58:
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
.LBB58_59:
	lui r1, %hi(.LCPI58_2)
	addi r1, r1, %lo(.LCPI58_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI58_1)
	addi r1, r1, %lo(.LCPI58_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB58_60:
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
.LBB58_61:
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
.LBB58_62:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_65
.LBB58_63:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_65
.LBB58_64:
	lui r7, %hi(.L.str.25)
	addi r7, r7, %lo(.L.str.25)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB58_65:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
.LBB58_66:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI58_1)
	addi r1, r1, %lo(.LCPI58_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI58_2)
	addi r1, r1, %lo(.LCPI58_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB58_74
.LBB58_67:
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
	jal r0, .LBB58_73
.LBB58_68:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB58_70
.LBB58_69:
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
.LBB58_70:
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
.LBB58_71:
	feq.d r1, r12, r16
	bne r1, r0, .LBB58_74
.LBB58_72:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r14
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB58_73:
	add r16, r1, r0
	add r17, r2, r0
.LBB58_74:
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
.Lfunc_end58:
	.size	pli_math, .Lfunc_end58-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI58_0,@object
.LJTI58_0:
	.word	.LBB58_2
	.word	.LBB58_38
	.word	.LBB58_48
	.word	.LBB58_32
	.word	.LBB58_35
	.word	.LBB58_54
	.word	.LBB58_30
	.word	.LBB58_31
	.word	.LBB58_42
	.word	.LBB58_39
	.word	.LBB58_58
	.word	.LBB58_17
	.word	.LBB58_16
	.word	.LBB58_61
	.word	.LBB58_45
	.word	.LBB58_51
	.word	.LBB58_59
	.word	.LBB58_56
	.word	.LBB58_5
	.word	.LBB58_23
	.word	.LBB58_62
	.word	.LBB58_6
	.word	.LBB58_18
	.word	.LBB58_12
	.word	.LBB58_69
	.word	.LBB58_70
	.word	.LBB58_68
	.word	.LBB58_67
	.word	.LBB58_13
	.word	.LBB58_27
	.word	.LBB58_52
	.word	.LBB58_74
	.word	.LBB58_28
	.word	.LBB58_71
	.size	.LJTI58_0, 136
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
	beq r1, r0, .LBB59_2
.LBB59_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB59_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end59:
	.size	pli_char2dec, .Lfunc_end59-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI60_0,@object
.LCPI60_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI60_0, 8
	.type	.LCPI60_1,@object
.LCPI60_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI60_1, 8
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
	jal r0, .LBB60_3
.LBB60_1:
	beq r21, r4, .LBB60_57
.LBB60_2:
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB60_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB60_6
.LBB60_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB60_6
.LBB60_5:
	addi r21, r21, 1
	bne r4, r21, .LBB60_4
	jal r0, .LBB60_56
.LBB60_6:
	beq r21, r4, .LBB60_56
.LBB60_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB60_9
.LBB60_8:
	addi r5, r0, 43
	bne r1, r5, .LBB60_10
.LBB60_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB60_2
	jal r0, .LBB60_11
.LBB60_10:
	add r1, r0, r0
	bge r21, r4, .LBB60_2
.LBB60_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB60_16
.LBB60_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB60_20
.LBB60_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB60_14:
	add r5, r10, r0
.LBB60_15:
	addi r21, r21, 1
	beq r4, r21, .LBB60_26
.LBB60_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB60_21
.LBB60_17:
	beq r5, r0, .LBB60_23
.LBB60_18:
	addi r7, r0, 79
	ble r5, r7, .LBB60_12
.LBB60_19:
	add r10, r5, r0
	bne r8, r0, .LBB60_13
.LBB60_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB60_14
.LBB60_21:
	bne r8, r0, .LBB60_27
.LBB60_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB60_15
	jal r0, .LBB60_27
.LBB60_23:
	bne r8, r0, .LBB60_12
.LBB60_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB60_12
.LBB60_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB60_15
.LBB60_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB60_28
	jal r0, .LBB60_2
.LBB60_27:
	add r8, r17, r0
	beq r7, r0, .LBB60_2
.LBB60_28:
	addi r6, r0, 1
	blt r5, r6, .LBB60_34
.LBB60_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB60_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB60_30
.LBB60_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB60_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB60_35
.LBB60_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB60_32
	jal r0, .LBB60_36
.LBB60_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB60_36
.LBB60_35:
	beq r8, r0, .LBB60_53
	jal r0, .LBB60_37
.LBB60_36:
	stw r14+0, r0
	beq r8, r0, .LBB60_53
.LBB60_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB60_53
.LBB60_38:
	addi r7, r21, 1
	bge r7, r4, .LBB60_42
.LBB60_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB60_41
.LBB60_40:
	addi r8, r0, 43
	bne r5, r8, .LBB60_42
.LBB60_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB60_42:
	bge r7, r4, .LBB60_2
.LBB60_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bgtu r5, r20, .LBB60_2
.LBB60_44:
	addi r21, r7, 1
	bne r21, r4, .LBB60_46
.LBB60_45:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB60_50
.LBB60_46:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB60_49
.LBB60_47:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB60_46
.LBB60_48:
	add r21, r4, r0
.LBB60_49:
	mul r5, r5, r6
.LBB60_50:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI60_0)
	addi r6, r6, %lo(.LCPI60_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI60_1)
	addi r6, r6, %lo(.LCPI60_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB60_52
.LBB60_51:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB60_51
.LBB60_52:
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
.LBB60_53:
	bge r21, r4, .LBB60_1
.LBB60_54:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB60_1
.LBB60_55:
	addi r21, r21, 1
	bne r4, r21, .LBB60_54
	jal r0, .LBB60_57
.LBB60_56:
	stw r11+4, r0
	stw r11+0, r0
.LBB60_57:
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
.Lfunc_end60:
	.size	char_num, .Lfunc_end60-char_num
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
	beq r1, r0, .LBB61_2
.LBB61_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB61_7
.LBB61_2:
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
	blt r3, r1, .LBB61_5
.LBB61_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB61_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB61_4
	jal r0, .LBB61_6
.LBB61_5:
	add r4, r0, r0
.LBB61_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB61_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_char2int, .Lfunc_end61-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI62_0,@object
.LCPI62_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI62_0, 8
	.type	.LCPI62_1,@object
.LCPI62_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI62_1, 8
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
	beq r1, r0, .LBB62_2
.LBB62_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB62_9
.LBB62_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI62_0)
	addi r1, r1, %lo(.LCPI62_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB62_5
.LBB62_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI62_1)
	addi r7, r7, %lo(.LCPI62_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB62_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB62_4
.LBB62_5:
	ldw r3, sp+40
	blt r3, r1, .LBB62_8
.LBB62_6:
	lui r1, %hi(.LCPI62_1)
	addi r1, r1, %lo(.LCPI62_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB62_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB62_7
.LBB62_8:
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
.LBB62_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end62:
	.size	pli_char2dbl, .Lfunc_end62-pli_char2dbl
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
	blt r1, r9, .LBB63_12
.LBB63_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB63_4
.LBB63_2:
	or  r15, r16, r15
.LBB63_3:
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
	beq r1, r13, .LBB63_12
.LBB63_4:
	srli r14, r13, 3
	bge r13, r6, .LBB63_7
.LBB63_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB63_8
.LBB63_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB63_9
	jal r0, .LBB63_2
.LBB63_7:
	add r15, r0, r0
	blt r13, r8, .LBB63_6
.LBB63_8:
	add r16, r0, r0
	beq r3, r9, .LBB63_2
.LBB63_9:
	bne r3, r0, .LBB63_11
.LBB63_10:
	and r15, r16, r15
	jal r0, .LBB63_3
.LBB63_11:
	xor r15, r16, r15
	jal r0, .LBB63_3
.LBB63_12:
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
.Lfunc_end63:
	.size	pli_bitop, .Lfunc_end63-pli_bitop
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
	blt r5, r1, .LBB64_3
.LBB64_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB64_2:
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
	bne r5, r8, .LBB64_2
.LBB64_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_bitnot, .Lfunc_end64-pli_bitnot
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
	blt r16, r4, .LBB65_3
.LBB65_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB65_2:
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
	bne r16, r6, .LBB65_2
.LBB65_3:
	blt r13, r4, .LBB65_6
.LBB65_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB65_5:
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
	bne r13, r5, .LBB65_5
.LBB65_6:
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
.Lfunc_end65:
	.size	pli_bitcat, .Lfunc_end65-pli_bitcat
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
	blt r1, r7, .LBB66_9
.LBB66_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB66_4
.LBB66_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB66_8
.LBB66_3:
	addi r8, r8, 1
	beq r1, r8, .LBB66_9
.LBB66_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB66_6
.LBB66_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB66_2
	jal r0, .LBB66_7
.LBB66_6:
	add r9, r0, r0
	blt r8, r6, .LBB66_2
.LBB66_7:
	add r10, r0, r0
	beq r9, r10, .LBB66_3
.LBB66_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB66_10
.LBB66_9:
	add r1, r0, r0
.LBB66_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end66:
	.size	pli_bitcmp, .Lfunc_end66-pli_bitcmp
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
	bge r6, r1, .LBB67_2
.LBB67_1:
	bge r11, r15, .LBB67_3
	jal r0, .LBB67_5
.LBB67_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB67_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB67_4:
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
	bne r11, r6, .LBB67_4
.LBB67_5:
	blt r12, r15, .LBB67_11
.LBB67_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB67_9
.LBB67_7:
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
.LBB67_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB67_11
.LBB67_9:
	srli r7, r6, 3
	blt r6, r11, .LBB67_7
.LBB67_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB67_8
.LBB67_11:
	addi r1, sp, 28
	beq r3, r1, .LBB67_13
.LBB67_12:
	jal r31, free
.LBB67_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end67:
	.size	pli_bitmove, .Lfunc_end67-pli_bitmove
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
	blt r6, r1, .LBB68_3
.LBB68_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB68_2:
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
	bne r6, r9, .LBB68_2
.LBB68_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end68:
	.size	pli_bitsub, .Lfunc_end68-pli_bitsub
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
	bge r7, r1, .LBB69_2
.LBB69_1:
	addi r1, r0, 1
	bge r11, r1, .LBB69_3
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
	bne r11, r6, .LBB69_4
.LBB69_5:
	blt r12, r16, .LBB69_10
.LBB69_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB69_8
.LBB69_7:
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
	beq r12, r6, .LBB69_10
.LBB69_8:
	add r7, r16, r0
	bge r6, r11, .LBB69_7
.LBB69_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB69_7
.LBB69_10:
	addi r1, sp, 24
	beq r3, r1, .LBB69_12
.LBB69_11:
	jal r31, free
.LBB69_12:
	ldw r16, sp+536
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_bitput, .Lfunc_end69-pli_bitput
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB70_3
.LBB70_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB70_2:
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
	bne r4, r6, .LBB70_2
	jal r0, .LBB70_4
.LBB70_3:
	add r1, r0, r0
.LBB70_4:
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_bit2int, .Lfunc_end70-pli_bit2int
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
	blt r5, r1, .LBB71_3
.LBB71_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB71_2:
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
	bgtu r5, r1, .LBB71_2
.LBB71_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_int2bit, .Lfunc_end71-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB72_3
.LBB72_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB72_2:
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
	bne r5, r6, .LBB72_2
.LBB72_3:
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_bit2char, .Lfunc_end72-pli_bit2char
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
	blt r1, r15, .LBB73_4
.LBB73_1:
	ldw r4, sp+20
	add r3, r0, r0
.LBB73_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB73_5
.LBB73_3:
	addi r3, r3, 1
	bne r1, r3, .LBB73_2
	jal r0, .LBB73_7
.LBB73_4:
	add r3, r0, r0
.LBB73_5:
	beq r3, r1, .LBB73_7
.LBB73_6:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+16
	bge r1, r15, .LBB73_1
	jal r0, .LBB73_4
.LBB73_7:
	blt r11, r15, .LBB73_12
.LBB73_8:
	ldw r3, sp+20
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB73_10
.LBB73_9:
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
	beq r11, r7, .LBB73_12
.LBB73_10:
	add r8, r15, r0
	bge r7, r1, .LBB73_9
.LBB73_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB73_9
.LBB73_12:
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
	.size	pli_char2bit, .Lfunc_end73-pli_char2bit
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
	lui r7, %hi(.L.str.115)
	addi r7, r7, %lo(.L.str.115)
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
	beq r1, r0, .LBB74_13
.LBB74_1:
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
	bne r5, r1, .LBB74_4
.LBB74_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB74_8
.LBB74_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB74_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB74_6
.LBB74_5:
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
	bgt r1, r11, .LBB74_5
.LBB74_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB74_7:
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
.LBB74_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.116)
	addi r7, r7, %lo(.L.str.116)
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
	ble r1, r12, .LBB74_10
.LBB74_9:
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
	bgt r1, r12, .LBB74_9
.LBB74_10:
	ble r1, r11, .LBB74_12
.LBB74_11:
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
	bgt r1, r11, .LBB74_11
.LBB74_12:
	add r12, r0, r0
	jal r0, .LBB74_7
.LBB74_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.84)
	addi r4, r4, %lo(.L.str.84)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end74:
	.size	conv_retry, .Lfunc_end74-conv_retry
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
	blt r12, r3, .LBB75_3
.LBB75_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB75_2:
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
	bne r12, r7, .LBB75_2
.LBB75_3:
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
.Lfunc_end75:
	.size	pli_put_bits, .Lfunc_end75-pli_put_bits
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
	blt r6, r7, .LBB76_9
.LBB76_1:
	bgt r6, r4, .LBB76_9
.LBB76_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB76_3:
	add r1, r0, r0
.LBB76_4:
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
	bne r9, r0, .LBB76_6
.LBB76_5:
	addi r1, r1, 1
	bne r6, r1, .LBB76_4
	jal r0, .LBB76_8
.LBB76_6:
	beq r6, r1, .LBB76_8
.LBB76_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB76_3
	jal r0, .LBB76_9
.LBB76_8:
	addi r1, r7, 1
.LBB76_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end76:
	.size	pli_bitindex, .Lfunc_end76-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB77_4
.LBB77_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB77_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB77_5
.LBB77_3:
	addi r6, r6, 1
	bne r4, r6, .LBB77_2
.LBB77_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB77_5:
	jalr r0, r31, 0
.Lfunc_end77:
	.size	pli_every, .Lfunc_end77-pli_every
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
	blt r1, r9, .LBB78_8
.LBB78_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB78_4
.LBB78_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB78_3:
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
	beq r1, r12, .LBB78_8
.LBB78_4:
	srli r13, r12, 3
	bge r12, r5, .LBB78_6
.LBB78_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB78_2
	jal r0, .LBB78_7
.LBB78_6:
	add r14, r0, r0
	blt r12, r7, .LBB78_2
.LBB78_7:
	andi r15, r12, 7
	jal r0, .LBB78_3
.LBB78_8:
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
	.size	pli_bool, .Lfunc_end78-pli_bool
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
	blt r14, r1, .LBB79_2
.LBB79_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB79_2:
	bge r13, r11, .LBB79_4
.LBB79_3:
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
.LBB79_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end79:
	.size	pli_cmove, .Lfunc_end79-pli_cmove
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
	blt r1, r4, .LBB80_2
.LBB80_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB80_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end80:
	.size	pli_vmove, .Lfunc_end80-pli_vmove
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
	blt r5, r15, .LBB81_2
.LBB81_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB81_2:
	blt r11, r15, .LBB81_4
.LBB81_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB81_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_cat, .Lfunc_end81-pli_cat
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
	blt r1, r7, .LBB82_8
.LBB82_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB82_2:
	add r9, r7, r0
	bge r8, r4, .LBB82_5
.LBB82_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB82_6
.LBB82_4:
	beq r9, r10, .LBB82_7
	jal r0, .LBB82_9
.LBB82_5:
	add r10, r7, r0
	bge r8, r6, .LBB82_4
.LBB82_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB82_9
.LBB82_7:
	addi r8, r8, 1
	bne r1, r8, .LBB82_2
.LBB82_8:
	add r1, r0, r0
	jal r0, .LBB82_10
.LBB82_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB82_10:
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_ccmp, .Lfunc_end82-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB83_9
.LBB83_1:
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
	blt r4, r3, .LBB83_8
.LBB83_2:
	add r11, r6, r0
	blt r6, r3, .LBB83_8
.LBB83_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB83_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB83_7
.LBB83_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB83_4
.LBB83_6:
	add r1, r0, r0
	jal r0, .LBB83_8
.LBB83_7:
	addi r1, r15, 1
.LBB83_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB83_9:
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_index, .Lfunc_end83-pli_index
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
	bge r4, r13, .LBB84_3
.LBB84_1:
	add r1, r0, r0
.LBB84_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB84_3:
	blt r11, r1, .LBB84_1
.LBB84_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB84_2
.LBB84_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB84_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB84_8
.LBB84_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB84_6
	jal r0, .LBB84_1
.LBB84_8:
	add r1, r13, r16
	jal r0, .LBB84_2
.Lfunc_end84:
	.size	pli_index_from, .Lfunc_end84-pli_index_from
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
	bgt r12, r4, .LBB85_4
.LBB85_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB85_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB85_5
.LBB85_3:
	addi r12, r12, 1
	bne r16, r12, .LBB85_2
.LBB85_4:
	add r12, r0, r0
.LBB85_5:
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
.Lfunc_end85:
	.size	pli_verify, .Lfunc_end85-pli_verify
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
	blt r4, r1, .LBB86_5
.LBB86_1:
	add r11, r6, r0
	blt r6, r1, .LBB86_5
.LBB86_2:
	add r14, r4, r0
	bgt r11, r4, .LBB86_5
.LBB86_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB86_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB86_4
.LBB86_5:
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
.Lfunc_end86:
	.size	pli_tally, .Lfunc_end86-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB87_10
.LBB87_1:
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
	jal r0, .LBB87_3
.LBB87_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB87_9
.LBB87_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB87_7
.LBB87_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB87_2
.LBB87_5:
	sub r1, r1, r12
	blt r1, r0, .LBB87_2
.LBB87_6:
	add r18, r19, r0
	bge r1, r13, .LBB87_2
	jal r0, .LBB87_8
.LBB87_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB87_2
.LBB87_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB87_2
.LBB87_9:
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
.LBB87_10:
	jalr r0, r31, 0
.Lfunc_end87:
	.size	pli_translate, .Lfunc_end87-pli_translate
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
	ble r6, r1, .LBB88_4
.LBB88_1:
	beq r11, r0, .LBB88_7
.LBB88_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB88_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB88_3
	jal r0, .LBB88_7
.LBB88_4:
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
	ble r1, r13, .LBB88_7
.LBB88_5:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB88_6:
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
	bgt r1, r13, .LBB88_6
.LBB88_7:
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
.Lfunc_end88:
	.size	pli_copy, .Lfunc_end88-pli_copy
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
	blt r5, r1, .LBB89_3
.LBB89_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB89_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB89_2
.LBB89_3:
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
.Lfunc_end89:
	.size	pli_reverse, .Lfunc_end89-pli_reverse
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
	blt r5, r1, .LBB90_6
.LBB90_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB90_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB90_5
.LBB90_3:
	addi r18, r18, 1
	bne r12, r18, .LBB90_2
.LBB90_4:
	add r18, r12, r0
.LBB90_5:
	bgt r12, r18, .LBB90_7
	jal r0, .LBB90_10
.LBB90_6:
	add r18, r0, r0
	ble r12, r18, .LBB90_10
.LBB90_7:
	addi r16, r13, -1
.LBB90_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB90_10
.LBB90_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB90_8
.LBB90_10:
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
.Lfunc_end90:
	.size	pli_trim, .Lfunc_end90-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB91_2
.LBB91_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB91_2:
	jalr r0, r31, 0
.Lfunc_end91:
	.size	pli_fill, .Lfunc_end91-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB92_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB92_1
.LBB92_2:
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_collate, .Lfunc_end92-pli_collate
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
	beq r12, r1, .LBB93_3
.LBB93_1:
	bne r12, r0, .LBB93_4
.LBB93_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB93_5
.LBB93_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB93_5
.LBB93_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB93_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end93:
	.size	pli_datetime, .Lfunc_end93-pli_datetime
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
.Lfunc_end94:
	.size	pli_blk_enter, .Lfunc_end94-pli_blk_enter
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
	blt r1, r3, .LBB95_4
.LBB95_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB95_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	blt r5, r11, .LBB95_4
.LBB95_3:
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
	bgt r1, r0, .LBB95_2
.LBB95_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end95:
	.size	pli_blk_exit, .Lfunc_end95-pli_blk_exit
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
	blt r1, r3, .LBB96_4
.LBB96_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB96_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	ble r5, r11, .LBB96_4
.LBB96_3:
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
	bgt r1, r0, .LBB96_2
.LBB96_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end96:
	.size	pli_blk_resume, .Lfunc_end96-pli_blk_resume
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
	blt r1, r19, .LBB97_7
.LBB97_1:
	addi r4, r0, 48
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -24
	jal r0, .LBB97_3
.LBB97_2:
	addi r3, r3, -1
	addi r1, r1, -48
	bleu r3, r19, .LBB97_7
.LBB97_3:
	ldw r4, r1+-24
	bne r4, r15, .LBB97_7
.LBB97_4:
	ldw r4, r1+-20
	bne r4, r19, .LBB97_2
.LBB97_5:
	ldw r4, r1+-16
	bne r4, r16, .LBB97_2
.LBB97_6:
	stw r1+-4, r14
	stw r1+0, r13
	stw r1+-12, r11
	jal r0, .LBB97_11
.LBB97_7:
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
	bne r11, r4, .LBB97_10
.LBB97_8:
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
	beq r1, r0, .LBB97_12
.LBB97_9:
	ldw r11, r17+%lo(on_n)
.LBB97_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 28
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB97_11:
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
.LBB97_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end97:
	.size	pli_on, .Lfunc_end97-pli_on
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
	blt r1, r5, .LBB98_7
.LBB98_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 48
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB98_3
.LBB98_2:
	addi r6, r6, -1
	addi r8, r8, -48
	bleu r6, r5, .LBB98_7
.LBB98_3:
	add r1, r7, r8
	ldw r9, r1+-48
	bne r9, r4, .LBB98_7
.LBB98_4:
	ldw r9, r1+-44
	bne r9, r5, .LBB98_2
.LBB98_5:
	ldw r9, r1+-40
	bne r9, r3, .LBB98_2
.LBB98_6:
	sub r5, r0, r8
	addi r3, r1, -48
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB98_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end98:
	.size	pli_revert, .Lfunc_end98-pli_revert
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
	blt r17, r23, .LBB99_8
.LBB99_1:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB99_2:
	ldw r1, r3+0
	beq r1, r0, .LBB99_8
.LBB99_3:
	addi r4, r1, 200
	addi r3, r1, 208
	bgtu r4, r17, .LBB99_2
.LBB99_4:
	bleu r3, r17, .LBB99_2
.LBB99_5:
	addi r1, r1, 88
	stw sp+60, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB99_11
.LBB99_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+64, r1
	beq r1, r0, .LBB99_11
.LBB99_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+68, r1
	jal r0, .LBB99_11
.LBB99_8:
	addi r1, r0, 1
	bne r17, r1, .LBB99_11
.LBB99_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB99_11
.LBB99_10:
	addi r1, r1, 88
	stw sp+60, r1
.LBB99_11:
	beq r18, r0, .LBB99_14
.LBB99_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+52, r1
	beq r1, r0, .LBB99_60
.LBB99_13:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+56, r14
.LBB99_14:
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB99_17
.LBB99_15:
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
	beq r1, r0, .LBB99_61
.LBB99_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB99_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 24
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB99_19
	jal r0, .LBB99_28
.LBB99_18:
	addi r1, r1, -1
	addi r24, r24, -48
	bleu r1, r21, .LBB99_28
.LBB99_19:
	add r3, r18, r24
	ldw r4, r3+-44
	bne r4, r21, .LBB99_18
.LBB99_20:
	ldw r4, r3+-40
	bne r4, r17, .LBB99_18
.LBB99_21:
	ldw r1, r3+-36
	andi r3, r1, 1
	beq r3, r0, .LBB99_23
.LBB99_22:
	lui r8, %hi(.L.str.85)
	addi r8, r8, %lo(.L.str.85)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-36
.LBB99_23:
	andi r1, r1, 2
	bne r1, r0, .LBB99_28
.LBB99_24:
	addi r1, r0, 8
	beq r17, r1, .LBB99_67
.LBB99_25:
	lui r22, %hi(err_quiet)
	stb r22+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
	addi r1, r0, 12
	beq r17, r1, .LBB99_50
.LBB99_26:
	addi r1, r17, -2
	addi r3, r0, 3
	bltu r1, r3, .LBB99_68
.LBB99_27:
	addi r1, r0, 6
	bne r17, r1, .LBB99_59
	jal r0, .LBB99_68
.LBB99_28:
	blt r17, r23, .LBB99_39
.LBB99_29:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB99_30:
	ldw r18, r1+0
	beq r18, r0, .LBB99_39
.LBB99_31:
	addi r3, r18, 200
	addi r1, r18, 208
	bgtu r3, r17, .LBB99_30
.LBB99_32:
	bleu r1, r17, .LBB99_30
.LBB99_33:
	sub r1, r17, r3
	addi r3, r0, 7
	beq r1, r3, .LBB99_41
.LBB99_34:
	addi r3, r0, 6
	beq r1, r3, .LBB99_59
.LBB99_35:
	bne r1, r21, .LBB99_48
.LBB99_36:
	ldw r1, r18+160
	bne r1, r22, .LBB99_56
.LBB99_37:
	ldw r1, r18+168
	ldw r3, r18+172
	bge r1, r3, .LBB99_57
.LBB99_38:
	ldw r3, r18+164
	addi r4, r1, 1
	stw r18+168, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB99_58
.LBB99_39:
	addi r1, r0, 14
	bgtu r17, r1, .LBB99_44
.LBB99_40:
	sll r1, r21, r17
	lui r3, 6
	addi r3, r3, 32
	and r3, r1, r3
	beq r3, r0, .LBB99_42
.LBB99_41:
	lui r8, %hi(.L.str.114)
	addi r8, r8, %lo(.L.str.114)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	jal r0, .LBB99_59
.LBB99_42:
	addi r3, r0, 9
	beq r17, r3, .LBB99_59
.LBB99_43:
	andi r1, r1, 1280
	bne r1, r0, .LBB99_63
.LBB99_44:
	lui r8, %hi(.L.str.114)
	addi r8, r8, %lo(.L.str.114)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, 11
	beq r17, r1, .LBB99_59
.LBB99_45:
	addi r1, r17, -15
	addi r3, r0, -14
	bltu r1, r3, .LBB99_59
.LBB99_46:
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
	ble r1, r12, .LBB99_59
.LBB99_47:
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
	bgt r1, r12, .LBB99_47
	jal r0, .LBB99_59
.LBB99_48:
	lui r8, %hi(.L.str.114)
	addi r8, r8, %lo(.L.str.114)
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
	ble r1, r12, .LBB99_59
.LBB99_49:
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
	bgt r1, r12, .LBB99_49
	jal r0, .LBB99_59
.LBB99_50:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB99_52
.LBB99_51:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB99_52:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	lui r5, %hi(.L.str.111)
	addi r5, r5, %lo(.L.str.111)
	lui r6, %hi(.L.str.87)
	addi r6, r6, %lo(.L.str.87)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB99_54
.LBB99_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	add r5, r15, r0
	jal r31, fprintf
.LBB99_54:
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
	ble r1, r12, .LBB99_59
.LBB99_55:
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
	bgt r1, r12, .LBB99_55
	jal r0, .LBB99_59
.LBB99_56:
	ldw r4, r18+84
	addi r3, r0, 12
	jal r31, putc
	jal r0, .LBB99_58
.LBB99_57:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.82)
	addi r7, r7, %lo(.L.str.82)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	jal r31, pli_raise
.LBB99_58:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+124, r0
.LBB99_59:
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
.LBB99_60:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.84)
	addi r4, r4, %lo(.L.str.84)
	jal r0, .LBB99_62
.LBB99_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
.LBB99_62:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB99_63:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB99_65
.LBB99_64:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB99_66
.LBB99_65:
	lui r8, %hi(.L.str.114)
	addi r8, r8, %lo(.L.str.114)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB99_66:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB99_67:
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
.LBB99_68:
	lui r8, %hi(.L.str.86)
	addi r8, r8, %lo(.L.str.86)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB99_70
.LBB99_69:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB99_70:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end99:
	.size	interrupt, .Lfunc_end99-interrupt
                                        # -- End function
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 200
	jalr r0, r31, 0
.Lfunc_end100:
	.size	pli_iocond, .Lfunc_end100-pli_iocond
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
	blt r4, r1, .LBB101_6
.LBB101_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 48
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB101_2:
	add r6, r1, r12
	ldw r7, r6+-32
	beq r7, r5, .LBB101_4
.LBB101_3:
	addi r12, r12, -48
	addi r4, r4, -1
	bge r4, r5, .LBB101_2
	jal r0, .LBB101_6
.LBB101_4:
	ldw r1, r6+0
	beq r1, r0, .LBB101_6
.LBB101_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB101_7
.LBB101_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
.LBB101_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end101:
	.size	pli_onfile, .Lfunc_end101-pli_onfile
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
	blt r3, r1, .LBB102_8
.LBB102_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB102_2:
	ldw r1, r1+0
	beq r1, r0, .LBB102_8
.LBB102_3:
	addi r4, r1, 200
	addi r1, r1, 208
	bgtu r4, r3, .LBB102_2
.LBB102_4:
	bleu r1, r3, .LBB102_2
.LBB102_5:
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
	ble r1, r11, .LBB102_18
.LBB102_6:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB102_7:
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
	bgt r1, r11, .LBB102_7
	jal r0, .LBB102_18
.LBB102_8:
	addi r1, r0, 1
	bne r3, r1, .LBB102_12
.LBB102_9:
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
	ble r1, r11, .LBB102_18
.LBB102_10:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB102_11:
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
	bgt r1, r11, .LBB102_11
	jal r0, .LBB102_18
.LBB102_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB102_15
.LBB102_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB102_15
.LBB102_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB102_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB102_18
.LBB102_16:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB102_17:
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
	bgt r1, r11, .LBB102_17
.LBB102_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_signal, .Lfunc_end102-pli_signal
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
	blt r3, r17, .LBB103_3
.LBB103_1:
	blt r12, r0, .LBB103_3
.LBB103_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB103_10
.LBB103_3:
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
	ble r1, r16, .LBB103_6
.LBB103_4:
	lui r19, %hi(on_st)
	addi r20, r0, 48
.LBB103_5:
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
	bgt r1, r16, .LBB103_5
.LBB103_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB103_8
.LBB103_7:
	add r12, r0, r0
	jal r0, .LBB103_13
.LBB103_8:
	beq r15, r0, .LBB103_11
.LBB103_9:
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
	jal r0, .LBB103_12
.LBB103_10:
	add r1, r14, r0
	jal r0, .LBB103_13
.LBB103_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB103_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB103_13:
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
.Lfunc_end103:
	.size	pli_strg, .Lfunc_end103-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI104_0,@object
.LCPI104_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI104_0, 16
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
	beq r4, r0, .LBB104_2
.LBB104_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB104_3
.LBB104_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB104_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB104_11
.LBB104_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI104_0)
	addi r3, r3, %lo(.LCPI104_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB104_11
.LBB104_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB104_11
.LBB104_6:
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
	ble r1, r13, .LBB104_9
.LBB104_7:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB104_8:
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
	bgt r1, r13, .LBB104_8
.LBB104_9:
	beq r12, r0, .LBB104_14
.LBB104_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB104_15
.LBB104_11:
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
	ble r1, r11, .LBB104_16
.LBB104_12:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB104_13:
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
	bgt r1, r11, .LBB104_13
	jal r0, .LBB104_16
.LBB104_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB104_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB104_16:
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
	.size	pli_fltchk, .Lfunc_end104-pli_fltchk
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
	beq r8, r0, .LBB105_4
.LBB105_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB105_2:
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
	bgtu lr, r10, .LBB105_2
.LBB105_3:
	addi r3, r9, 1
	jal r0, .LBB105_5
.LBB105_4:
	addi r3, r0, 1
.LBB105_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB105_12
.LBB105_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB105_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB105_7
.LBB105_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB105_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB105_11
.LBB105_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB105_9
	jal r0, .LBB105_12
.LBB105_11:
	add r3, r8, r0
.LBB105_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB105_16
.LBB105_13:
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
	ble r1, r11, .LBB105_16
.LBB105_14:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB105_15:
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
	bgt r1, r11, .LBB105_15
.LBB105_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end105:
	.size	pli_size_dec, .Lfunc_end105-pli_size_dec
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
	beq r13, r0, .LBB106_3
.LBB106_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB106_2:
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
	bgtu r7, r6, .LBB106_2
.LBB106_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB106_7
.LBB106_4:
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
	ble r1, r11, .LBB106_7
.LBB106_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB106_6:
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
	bgt r1, r11, .LBB106_6
.LBB106_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_size_int, .Lfunc_end106-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB107_4
.LBB107_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 48
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -44
	addi r3, r3, 1
	addi r4, r0, 2
.LBB107_2:
	ldw r5, r1+0
	beq r5, r4, .LBB107_5
.LBB107_3:
	addi r1, r1, -48
	addi r3, r3, -1
	bge r3, r4, .LBB107_2
.LBB107_4:
	add r1, r0, r0
	jal r0, .LBB107_6
.LBB107_5:
	ldw r1, r1+12
.LBB107_6:
	jalr r0, r31, 0
.Lfunc_end107:
	.size	pli_oncode, .Lfunc_end107-pli_oncode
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
	blt r5, r4, .LBB108_6
.LBB108_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -20
	addi r5, r5, 1
	addi r6, r0, 2
.LBB108_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB108_4
.LBB108_3:
	addi r4, r4, -48
	addi r5, r5, -1
	bge r5, r6, .LBB108_2
	jal r0, .LBB108_6
.LBB108_4:
	ldw r5, r4+0
	beq r5, r0, .LBB108_6
.LBB108_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB108_7
.LBB108_6:
	add r4, r0, r0
.LBB108_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end108:
	.size	pli_onsource, .Lfunc_end108-pli_onsource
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
	blt r7, r6, .LBB109_10
.LBB109_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -20
	addi r7, r7, 1
	addi r8, r0, 2
.LBB109_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB109_4
.LBB109_3:
	addi r1, r1, -48
	addi r7, r7, -1
	bge r7, r8, .LBB109_2
	jal r0, .LBB109_10
.LBB109_4:
	ldw r7, r1+0
	beq r7, r0, .LBB109_10
.LBB109_5:
	ldw r5, r1+4
	blt r5, r6, .LBB109_12
.LBB109_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB109_8
.LBB109_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB109_12
.LBB109_8:
	add r7, r5, r0
	bge r6, r4, .LBB109_7
.LBB109_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB109_7
.LBB109_10:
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
	ble r1, r11, .LBB109_12
.LBB109_11:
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
	bgt r1, r11, .LBB109_11
.LBB109_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_onsource_set, .Lfunc_end109-pli_onsource_set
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
	beq r3, r0, .LBB110_4
.LBB110_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB110_5
.LBB110_2:
	ldw r5, r5+208
	beq r5, r0, .LBB110_4
.LBB110_3:
	bne r5, r4, .LBB110_2
	jal r0, .LBB110_5
.LBB110_4:
	lui r4, %hi(pli_sysin+208)
	stw r4+%lo(pli_sysin+208), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB110_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB110_9
.LBB110_6:
	ldw r5, r5+208
	beq r5, r0, .LBB110_8
.LBB110_7:
	bne r5, r4, .LBB110_6
	jal r0, .LBB110_9
.LBB110_8:
	lui r5, %hi(pli_sysprint+208)
	stw r5+%lo(pli_sysprint+208), r3
	stw r1+%lo(pli_files), r4
.LBB110_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_start, .Lfunc_end110-pli_start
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
	beq r11, r0, .LBB111_2
.LBB111_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+208
	bne r11, r0, .LBB111_1
.LBB111_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end111:
	.size	pli_finish, .Lfunc_end111-pli_finish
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
	beq r11, r0, .LBB112_2
.LBB112_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+208
	bne r11, r0, .LBB112_1
.LBB112_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end112:
	.size	end_line, .Lfunc_end112-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB113_5
.LBB113_1:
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
	ble r1, r11, .LBB113_4
.LBB113_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB113_3:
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
	bgt r1, r11, .LBB113_3
.LBB113_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB113_5:
	jalr r0, r31, 0
.Lfunc_end113:
	.size	pli_end_main, .Lfunc_end113-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end114:
	.size	pli_retc, .Lfunc_end114-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end115:
	.size	pli_retv, .Lfunc_end115-pli_retv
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
.Lfunc_end116:
	.size	pli_stop, .Lfunc_end116-pli_stop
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
	bne r4, r0, .LBB117_4
.LBB117_1:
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
	ble r1, r12, .LBB117_4
.LBB117_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB117_3:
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
	bgt r1, r12, .LBB117_3
.LBB117_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end117:
	.size	terminate, .Lfunc_end117-terminate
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
	bne r1, r0, .LBB118_4
.LBB118_1:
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
	ble r1, r12, .LBB118_4
.LBB118_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB118_3:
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
	bgt r1, r12, .LBB118_3
.LBB118_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end118:
	.size	pli_alloc, .Lfunc_end118-pli_alloc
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
	bne r3, r0, .LBB119_4
.LBB119_1:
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
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end119:
	.size	pli_free, .Lfunc_end119-pli_free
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
	ble r3, r4, .LBB120_5
.LBB120_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.37)
	addi r13, r13, %lo(.L.str.37)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 48
	jal r0, .LBB120_3
.LBB120_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB120_5
.LBB120_3:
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
	ble r1, r16, .LBB120_2
.LBB120_4:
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
	bgt r1, r16, .LBB120_4
	jal r0, .LBB120_2
.LBB120_5:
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
.Lfunc_end120:
	.size	pli_area_alloc, .Lfunc_end120-pli_area_alloc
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
	blt r14, r0, .LBB121_2
.LBB121_1:
	ldw r1, r11+0
	blt r14, r1, .LBB121_5
.LBB121_2:
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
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
	ble r1, r13, .LBB121_5
.LBB121_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB121_4:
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
	bgt r1, r13, .LBB121_4
.LBB121_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB121_7
.LBB121_6:
	stw r11+4, r14
.LBB121_7:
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
.Lfunc_end121:
	.size	pli_area_free, .Lfunc_end121-pli_area_free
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
	bge r4, r14, .LBB122_3
.LBB122_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB122_2:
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
	blt r11, r14, .LBB122_2
.LBB122_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end122:
	.size	pli_replicate, .Lfunc_end122-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_area_init, .Lfunc_end123-pli_area_init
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
	ble r5, r1, .LBB124_5
.LBB124_1:
	lui r14, %hi(.L.str.39)
	addi r14, r14, %lo(.L.str.39)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 48
	jal r0, .LBB124_3
.LBB124_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB124_5
.LBB124_3:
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
	ble r1, r17, .LBB124_2
.LBB124_4:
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
	bgt r1, r17, .LBB124_4
	jal r0, .LBB124_2
.LBB124_5:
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
.Lfunc_end124:
	.size	pli_area_copy, .Lfunc_end124-pli_area_copy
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
	ble r1, r11, .LBB125_3
.LBB125_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB125_2:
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
	bgt r1, r11, .LBB125_2
.LBB125_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_select_error, .Lfunc_end125-pli_select_error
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
	ble r1, r11, .LBB126_3
.LBB126_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB126_2:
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
	bgt r1, r11, .LBB126_2
.LBB126_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end126:
	.size	pli_no_return, .Lfunc_end126-pli_no_return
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
	beq r5, r0, .LBB127_3
.LBB127_1:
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
.LBB127_2:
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
	bne r18, r0, .LBB127_2
	jal r0, .LBB127_4
.LBB127_3:
	add r1, r0, r0
.LBB127_4:
	add r4, r0, r0
	stw sp+148, r0
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r17, r0, 0
	add r10, r0, r0
.LBB127_5:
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
	bne r16, r0, .LBB127_5
.LBB127_6:
	addi r15, r13, 3
	addi r18, r0, 1
	addi r1, sp, 92
	blt r15, r18, .LBB127_9
.LBB127_7:
	addi r4, r0, 32
	add r6, r15, r0
.LBB127_8:
	stb r1+0, r4
	addi r6, r6, -1
	addi r1, r1, 1
	bne r6, r0, .LBB127_8
.LBB127_9:
	addi r1, sp, 92
	add r1, r1, r13
	addi r6, sp, 232
	add r7, r0, r0
.LBB127_10:
	ldbu r4, r6+0
	add r8, r1, r7
	stb r8+2, r4
	addi r4, r7, -1
	add r8, r3, r7
	addi r6, r6, 1
	add r7, r4, r0
	bne r8, r18, .LBB127_10
.LBB127_11:
	addi r19, r0, -1
	bgt r5, r19, .LBB127_14
.LBB127_12:
	add r1, r13, r4
	addi r1, r1, 3
	blt r1, r18, .LBB127_14
.LBB127_13:
	addi r1, sp, 92
	add r1, r1, r13
	add r1, r1, r4
	addi r3, r0, 45
	stb r1+2, r3
.LBB127_14:
	addi r16, sp, 232
	addi r4, sp, 140
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r4, sp+236
	blt r4, r18, .LBB127_17
.LBB127_15:
	addi r1, sp, 232
	addi r5, r1, 11
	addi r6, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB127_16:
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
	bgtu r7, r18, .LBB127_16
	jal r0, .LBB127_18
.LBB127_17:
	add r1, r0, r0
	add r3, r0, r0
.LBB127_18:
	addi r4, r0, 64
	slt r4, r14, r4
	sub r4, r0, r4
	xori r5, r14, 64
	and r4, r5, r4
	xori r9, r4, 64
	addi r4, sp, 28
	blt r14, r18, .LBB127_21
.LBB127_19:
	addi r5, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
.LBB127_20:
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
	bne r5, r19, .LBB127_20
.LBB127_21:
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
.Lfunc_end127:
	.size	pli_eout_int, .Lfunc_end127-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI128_0,@object
.LCPI128_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI128_0, 8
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
	bleu r3, r19, .LBB128_1
	jal r0, .LBB128_188
.LBB128_1:
	add r15, r7, r0
	add r16, r6, r0
	ldw r17, r4+4
	ldw r18, r4+8
	ldw r12, r4+20
	slli r3, r3, 2
	lui r6, %hi(.LJTI128_0)
	addi r6, r6, %lo(.LJTI128_0)
	add r3, r6, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB128_2:
	addi r14, r0, 0
	sgt r15, r18, r14
	sub r1, r0, r15
	and r13, r18, r1
	ldw r1, r5+0
	beq r1, r0, .LBB128_43
.LBB128_3:
	ldw r3, r5+4
	addi r1, r0, 1
	blt r3, r1, .LBB128_51
.LBB128_4:
	addi r1, r5, 12
	addi r4, r3, -1
.LBB128_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r16, r4, r14
	bne r4, r0, .LBB128_7
.LBB128_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB128_5
.LBB128_7:
	ldw r1, r5+8
	ble r1, r13, .LBB128_58
	jal r0, .LBB128_52
.LBB128_8:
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
	blt r16, r3, .LBB128_37
.LBB128_9:
	add r14, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.80)
	addi r18, r18, %lo(.L.str.80)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB128_11
.LBB128_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB128_38
.LBB128_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB128_13
.LBB128_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB128_10
.LBB128_13:
	slli r3, r3, 1
	bge r1, r13, .LBB128_12
.LBB128_14:
	add r5, r14, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB128_12
.LBB128_15:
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
	beq r1, r0, .LBB128_41
.LBB128_16:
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
	bge r12, r1, .LBB128_17
	jal r0, .LBB128_188
.LBB128_17:
	addi r13, sp, 64
.LBB128_18:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB128_18
	jal r0, .LBB128_188
.LBB128_19:
	addi r1, r0, 0
	slt r1, r17, r1
	xor r3, r15, r17
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r17, r1
	addi r1, r0, 1
	bge r12, r1, .LBB128_20
	jal r0, .LBB128_188
.LBB128_20:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB128_22
.LBB128_21:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB128_22
	jal r0, .LBB128_188
.LBB128_22:
	add r4, r13, r0
	bge r14, r15, .LBB128_21
.LBB128_23:
	add r1, r16, r14
	ldbu r4, r1+0
	jal r0, .LBB128_21
.LBB128_24:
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
	lui r14, %hi(.LCPI128_0)
	addi r14, r14, %lo(.LCPI128_0)
	add r16, r10, r0
	beq r10, r0, .LBB128_44
.LBB128_25:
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
	lui r5, %hi(.L.str.117)
	addi r5, r5, %lo(.L.str.117)
	addi r13, sp, 64
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r3, r13, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB128_27
.LBB128_26:
	addi r3, r3, 1
.LBB128_27:
	ldbu r6, r3+-1
	beq r6, r1, .LBB128_26
.LBB128_28:
	beq r6, r0, .LBB128_35
.LBB128_29:
	beq r6, r4, .LBB128_35
.LBB128_30:
	addi r7, r5, 1
	addi r8, sp, 24
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB128_26
.LBB128_31:
	ldw r1, r11+160
	beq r1, r0, .LBB128_48
.LBB128_32:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.47)
	addi r7, r7, %lo(.L.str.47)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB128_188
.LBB128_33:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB128_34:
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
	bgt r1, r11, .LBB128_34
	jal r0, .LBB128_188
.LBB128_35:
	addi r1, sp, 24
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB128_83
.LBB128_36:
	jal r31, atoi
	add r13, r1, r0
	jal r0, .LBB128_84
.LBB128_37:
	add r16, r0, r0
.LBB128_38:
	ble r15, r16, .LBB128_188
.LBB128_39:
	sub r13, r15, r16
	addi r12, r0, 32
.LBB128_40:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB128_40
	jal r0, .LBB128_188
.LBB128_41:
	addi r4, r0, 63
.LBB128_42:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB128_188
.LBB128_43:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB128_58
	jal r0, .LBB128_52
.LBB128_44:
	addi r3, sp, 64
	addi r1, r0, 92
	add r13, r5, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, memcpy
	ldw r5, sp+68
	addi r6, r0, 1
	blt r5, r6, .LBB128_85
.LBB128_45:
	addi r1, sp, 64
	addi r7, r1, 11
	add r1, r13, r0
	add r3, r16, r0
.LBB128_46:
	add r4, r5, r0
	addi r5, r5, -1
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r0, .LBB128_87
.LBB128_47:
	stw sp+68, r5
	bgtu r4, r6, .LBB128_46
	jal r0, .LBB128_86
.LBB128_48:
	addi r1, r0, 1
	blt r15, r1, .LBB128_50
.LBB128_49:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r15, r15, -1
	addi r16, r16, 1
	bne r15, r0, .LBB128_49
.LBB128_50:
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
.LBB128_51:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB128_58
.LBB128_52:
	addi r3, r0, -1
	xor r3, r13, r3
	add r1, r1, r3
	ldw r3, r5+4
	bge r1, r3, .LBB128_58
.LBB128_53:
	addi r20, r5, 12
	add r1, r20, r1
	ldbu r22, r1+0
	add r3, r5, r0
	add r4, r13, r0
	add r21, r5, r0
	jal r31, dec_rescale
	add r4, r21, r0
	bltu r22, r19, .LBB128_59
.LBB128_54:
	ldw r1, r4+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r5, r0, 80
	add r6, r0, r0
.LBB128_55:
	beq r1, r6, .LBB128_140
.LBB128_56:
	add r7, r20, r6
	ldbu r8, r7+0
	bleu r8, r3, .LBB128_141
.LBB128_57:
	stb r7+0, r0
	addi r6, r6, 1
	bne r6, r5, .LBB128_55
	jal r0, .LBB128_59
.LBB128_58:
	add r3, r5, r0
	add r4, r13, r0
	add r14, r5, r0
	jal r31, dec_rescale
	add r4, r14, r0
.LBB128_59:
	ldw r1, r4+4
	addi r14, r0, 1
	blt r1, r14, .LBB128_63
.LBB128_60:
	addi r3, r4, 11
.LBB128_61:
	add r5, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB128_65
.LBB128_62:
	addi r1, r5, -1
	stw r4+4, r1
	bgtu r5, r14, .LBB128_61
	jal r0, .LBB128_64
.LBB128_63:
	bne r1, r0, .LBB128_65
.LBB128_64:
	stw r4+0, r0
.LBB128_65:
	addi r1, r17, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB128_69
.LBB128_66:
	blt r17, r14, .LBB128_188
.LBB128_67:
	addi r12, r0, 42
.LBB128_68:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_68
	jal r0, .LBB128_188
.LBB128_69:
	or  r1, r15, r16
	beq r1, r0, .LBB128_77
.LBB128_70:
	ble r18, r0, .LBB128_120
.LBB128_71:
	beq r16, r0, .LBB128_122
.LBB128_72:
	addi r1, r13, 2
	ble r17, r1, .LBB128_142
.LBB128_73:
	addi r1, r0, 17
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r5, r3, -2
	sub r1, r5, r13
	ble r1, r0, .LBB128_142
.LBB128_74:
	sub r5, r17, r5
	addi r6, r0, 3
	blt r5, r6, .LBB128_189
.LBB128_75:
	sub r3, r17, r3
	addi r6, r0, 66
	add r5, r0, r0
.LBB128_76:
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
	bne r3, r5, .LBB128_76
	jal r0, .LBB128_190
.LBB128_77:
	addi r1, r0, 15
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r17, r3
	addi r5, r3, -1
	beq r1, r0, .LBB128_80
.LBB128_78:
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
.LBB128_79:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r8, r0, .LBB128_79
.LBB128_80:
	beq r5, r0, .LBB128_133
.LBB128_81:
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
.LBB128_82:
	add r7, r5, r1
	stb r7+0, r3
	addi r1, r1, 1
	bne r1, r6, .LBB128_82
	jal r0, .LBB128_132
.LBB128_83:
	add r13, r0, r0
.LBB128_84:
	add r1, r19, r0
	add r3, r16, r0
	jal r0, .LBB128_91
.LBB128_85:
	add r6, r0, r0
	add r1, r13, r0
	add r3, r16, r0
	bne r5, r0, .LBB128_90
.LBB128_86:
	lui r4, %hi(.L.str.118)
	addi r4, r4, %lo(.L.str.118)
	addi r3, sp, 24
	jal r31, strcpy
	add r3, r16, r0
	add r1, r13, r0
	add r13, r0, r0
	jal r0, .LBB128_91
.LBB128_87:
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
.LBB128_88:
	ldbu r9, r7+0
	addi r9, r9, 48
	stb r8+0, r9
	addi r6, r6, -1
	addi r8, r8, 1
	addi r7, r7, -1
	bne r6, r0, .LBB128_88
.LBB128_89:
	addi r6, r5, 1
	add r5, r4, r0
.LBB128_90:
	addi r4, sp, 24
	add r4, r4, r6
	stb r4+0, r0
	ldw r4, sp+72
	addi r6, r0, -1
	xor r4, r4, r6
	add r13, r5, r4
.LBB128_91:
	beq r3, r0, .LBB128_93
.LBB128_92:
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r19, r20, r4
	jal r0, .LBB128_99
.LBB128_93:
	ldw r3, r1+0
	beq r3, r0, .LBB128_98
.LBB128_94:
	ldw r3, r1+4
	addi r19, r0, 1
	blt r3, r19, .LBB128_98
.LBB128_95:
	addi r1, r1, 12
.LBB128_96:
	ldbu r4, r1+0
	bne r4, r0, .LBB128_99
.LBB128_97:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB128_96
.LBB128_98:
	add r19, r0, r0
.LBB128_99:
	addi r23, r0, 1
	addi r1, sp, 24
	addi r16, r0, 48
	jal r0, .LBB128_101
.LBB128_100:
	addi r1, r1, 1
.LBB128_101:
	ldbu r3, r1+0
	beq r3, r16, .LBB128_100
.LBB128_102:
	beq r3, r0, .LBB128_104
.LBB128_103:
	add r23, r0, r0
	jal r0, .LBB128_100
.LBB128_104:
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
	blt r22, r14, .LBB128_109
.LBB128_105:
	add r3, r0, r0
	jal r0, .LBB128_107
.LBB128_106:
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
	beq r21, r3, .LBB128_109
.LBB128_107:
	add r4, r16, r0
	bge r3, r1, .LBB128_106
.LBB128_108:
	addi r4, sp, 24
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB128_106
.LBB128_109:
	xor r18, r15, r18
	add r15, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB128_149
.LBB128_110:
	addi r3, sp, 24
	jal r31, strlen
	ble r1, r21, .LBB128_147
.LBB128_111:
	addi r1, sp, 24
	add r1, r1, r21
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB128_147
.LBB128_112:
	blt r22, r14, .LBB128_119
.LBB128_113:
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
.LBB128_114:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB128_146
.LBB128_115:
	stb r5+0, r16
	addi r1, r1, -1
	bgt r1, r0, .LBB128_114
.LBB128_116:
	beq r22, r14, .LBB128_119
.LBB128_117:
	add r1, r21, r0
.LBB128_118:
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
	bgt r1, r14, .LBB128_118
.LBB128_119:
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
	jal r0, .LBB128_148
.LBB128_120:
	bne r17, r14, .LBB128_127
.LBB128_121:
	addi r4, r0, 42
	jal r0, .LBB128_42
.LBB128_122:
	addi r1, r13, 1
	ble r17, r1, .LBB128_144
.LBB128_123:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r13
	ble r3, r14, .LBB128_144
.LBB128_124:
	addi r3, r3, -2
	sub r1, r17, r1
	blt r1, r14, .LBB128_195
.LBB128_125:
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
.LBB128_126:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB128_126
	jal r0, .LBB128_196
.LBB128_127:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r17, r1
	beq r3, r0, .LBB128_130
.LBB128_128:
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
.LBB128_129:
	stb r5+0, r6
	addi r5, r5, 1
	addi r3, r3, -1
	bne r3, r0, .LBB128_129
.LBB128_130:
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
.LBB128_131:
	add r7, r3, r1
	stb r7+0, r5
	addi r1, r1, 1
	bne r1, r6, .LBB128_131
.LBB128_132:
	add r1, r17, r1
.LBB128_133:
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
.LBB128_134:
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
	beq r1, r0, .LBB128_138
.LBB128_135:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1388
	blt r12, r14, .LBB128_188
.LBB128_136:
	addi r13, sp, 64
.LBB128_137:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB128_137
	jal r0, .LBB128_188
.LBB128_138:
	addi r12, r0, 42
.LBB128_139:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_139
	jal r0, .LBB128_188
.LBB128_140:
	add r3, r20, r1
	addi r5, r0, 1
	stb r3+0, r5
	addi r1, r1, 1
	stw r4+4, r1
	jal r0, .LBB128_59
.LBB128_141:
	addi r1, r8, 1
	stb r7+0, r1
	jal r0, .LBB128_59
.LBB128_142:
	addi r12, r0, 42
.LBB128_143:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_143
	jal r0, .LBB128_188
.LBB128_144:
	addi r12, r0, 42
.LBB128_145:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_145
	jal r0, .LBB128_188
.LBB128_146:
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
.LBB128_147:
	add r15, r13, r0
.LBB128_148:
	add r20, r19, r0
.LBB128_149:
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
	bgtu r4, r5, .LBB128_153
.LBB128_150:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB128_154
.LBB128_151:
	addi r4, r0, 4
	ble r3, r4, .LBB128_154
.LBB128_152:
	addi r3, r3, -5
	addi r13, r0, 3
	jal r0, .LBB128_162
.LBB128_153:
	addi r4, r0, 3
	bgt r3, r4, .LBB128_161
.LBB128_154:
	beq r12, r0, .LBB128_158
.LBB128_155:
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
	ble r1, r12, .LBB128_158
.LBB128_156:
	lui r15, %hi(on_st)
.LBB128_157:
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
	bgt r1, r12, .LBB128_157
.LBB128_158:
	blt r17, r14, .LBB128_188
.LBB128_159:
	addi r12, r0, 42
.LBB128_160:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_160
	jal r0, .LBB128_188
.LBB128_161:
	addi r3, r3, -4
	addi r13, r0, 2
.LBB128_162:
	beq r3, r0, .LBB128_165
.LBB128_163:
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
.LBB128_164:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB128_164
.LBB128_165:
	beq r20, r0, .LBB128_167
.LBB128_166:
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
	jal r0, .LBB128_168
.LBB128_167:
	add r4, r3, r0
.LBB128_168:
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
.LBB128_169:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB128_169
.LBB128_170:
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
	beq r18, r0, .LBB128_176
.LBB128_171:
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
	blt r18, r14, .LBB128_175
.LBB128_172:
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
.LBB128_173:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r18, r5, .LBB128_173
.LBB128_174:
	add r1, r1, r5
.LBB128_175:
	addi r1, r1, 2
	jal r0, .LBB128_177
.LBB128_176:
	addi r1, r1, 1
.LBB128_177:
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
	beq r1, r0, .LBB128_185
.LBB128_178:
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
	blt r12, r14, .LBB128_181
.LBB128_179:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1132
.LBB128_180:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB128_180
.LBB128_181:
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
.LBB128_182:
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
	bgtu r7, r14, .LBB128_182
.LBB128_183:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
.LBB128_184:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r12, r12, 1
	bne r13, r0, .LBB128_184
	jal r0, .LBB128_188
.LBB128_185:
	blt r17, r14, .LBB128_188
.LBB128_186:
	addi r12, r0, 42
.LBB128_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB128_187
.LBB128_188:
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
.LBB128_189:
	add r5, r0, r0
.LBB128_190:
	addi r6, r0, 45
.LBB128_191:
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
	bne r1, r0, .LBB128_191
.LBB128_192:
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
.LBB128_193:
	add r7, r1, r6
	stb r7+3, r5
	addi r6, r6, 1
	bne r18, r6, .LBB128_193
.LBB128_194:
	add r1, r3, r6
	addi r5, r1, 3
	jal r0, .LBB128_134
.LBB128_195:
	add r1, r0, r0
.LBB128_196:
	beq r3, r0, .LBB128_199
.LBB128_197:
	addi r5, r0, 90
.LBB128_198:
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
	bne r3, r0, .LBB128_198
.LBB128_199:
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
.LBB128_200:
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
	bne r18, r0, .LBB128_200
	jal r0, .LBB128_134
.Lfunc_end128:
	.size	eout, .Lfunc_end128-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI128_0,@object
.LJTI128_0:
	.word	.LBB128_2
	.word	.LBB128_24
	.word	.LBB128_15
	.word	.LBB128_19
	.word	.LBB128_8
	.word	.LBB128_31
	.size	.LJTI128_0, 24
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
	beq r3, r0, .LBB129_4
.LBB129_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB129_2:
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
	bgtu r9, r8, .LBB129_2
.LBB129_3:
	addi r3, r7, 1
	jal r0, .LBB129_5
.LBB129_4:
	addi r3, r0, 1
.LBB129_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB129_11
.LBB129_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB129_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB129_7
.LBB129_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB129_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB129_12
.LBB129_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB129_9
.LBB129_11:
	stw sp+128, r0
.LBB129_12:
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
	blt r5, r4, .LBB129_15
.LBB129_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB129_14:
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
	bgtu r8, r4, .LBB129_14
	jal r0, .LBB129_16
.LBB129_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB129_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB129_19
.LBB129_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB129_18:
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
	bne r4, r10, .LBB129_18
.LBB129_19:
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
.Lfunc_end129:
	.size	pli_eout_dec, .Lfunc_end129-pli_eout_dec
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
	beq r3, r0, .LBB130_4
.LBB130_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB130_2:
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
	bgtu r7, r6, .LBB130_2
.LBB130_3:
	addi r3, r5, 1
	jal r0, .LBB130_5
.LBB130_4:
	addi r3, r0, 1
.LBB130_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+96, r3
	beq r16, r0, .LBB130_11
.LBB130_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB130_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB130_7
.LBB130_8:
	addi r1, sp, 92
	addi r1, r1, 11
	addi r4, r0, 1
.LBB130_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB130_12
.LBB130_10:
	addi r3, r5, -1
	stw sp+96, r3
	bgtu r5, r4, .LBB130_9
.LBB130_11:
	stw sp+92, r0
.LBB130_12:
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
	blt r5, r4, .LBB130_15
.LBB130_13:
	addi r1, sp, 184
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB130_14:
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
	bgtu r8, r4, .LBB130_14
	jal r0, .LBB130_16
.LBB130_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB130_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB130_19
.LBB130_17:
	addi r4, r9, -1
	addi r5, sp, 28
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB130_18:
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
	bne r4, r10, .LBB130_18
.LBB130_19:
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
.Lfunc_end130:
	.size	pli_eout_pic, .Lfunc_end130-pli_eout_pic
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
	blt r5, r4, .LBB131_3
.LBB131_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB131_2:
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
	bgtu r8, r4, .LBB131_2
	jal r0, .LBB131_4
.LBB131_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB131_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB131_7
.LBB131_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB131_6:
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
	bne r4, r10, .LBB131_6
.LBB131_7:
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
.Lfunc_end131:
	.size	pli_eout_flt, .Lfunc_end131-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI132_0,@object
.LCPI132_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI132_0, 8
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
	lui r1, %hi(.LCPI132_0)
	addi r1, r1, %lo(.LCPI132_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB132_2
.LBB132_1:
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
.LBB132_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.117)
	addi r5, r5, %lo(.L.str.117)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB132_4
.LBB132_3:
	addi r3, r3, 1
.LBB132_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB132_3
.LBB132_5:
	beq r6, r0, .LBB132_8
.LBB132_6:
	beq r6, r4, .LBB132_8
.LBB132_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB132_3
.LBB132_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB132_10
.LBB132_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB132_11
.LBB132_10:
	add r12, r0, r0
.LBB132_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB132_14
.LBB132_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB132_18
.LBB132_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB132_1
.LBB132_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB132_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB132_17
.LBB132_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB132_15
.LBB132_17:
	stw r11+8, r0
.LBB132_18:
	blt r1, r3, .LBB132_22
.LBB132_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB132_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB132_23
.LBB132_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB132_20
.LBB132_22:
	ldw r4, r11+4
	blt r4, r3, .LBB132_26
.LBB132_23:
	addi r1, r11, 11
.LBB132_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB132_1
.LBB132_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB132_24
	jal r0, .LBB132_27
.LBB132_26:
	bne r4, r0, .LBB132_1
.LBB132_27:
	stw r11+0, r0
	jal r0, .LBB132_1
.Lfunc_end132:
	.size	dec_from_dbl, .Lfunc_end132-dec_from_dbl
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
	bgtu r1, r3, .LBB133_3
.LBB133_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB133_3
.LBB133_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
.LBB133_3:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB133_15
.LBB133_4:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB133_10
.LBB133_5:
	blt r11, r16, .LBB133_10
.LBB133_6:
	addi r16, r0, 48
	add r3, r0, r0
.LBB133_7:
	add r4, r12, r3
	ldbu r4, r4+0
	andi r5, r4, 254
	bne r5, r16, .LBB133_12
.LBB133_8:
	addi r5, r3, 1
	add r3, r1, r3
	stb r3+0, r4
	add r3, r5, r0
	bne r11, r5, .LBB133_7
.LBB133_9:
	add r9, r11, r0
.LBB133_10:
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
.LBB133_11:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB133_12:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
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
	ble r1, r11, .LBB133_11
.LBB133_13:
	lui r13, %hi(on_st)
.LBB133_14:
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
	bgt r1, r11, .LBB133_14
	jal r0, .LBB133_11
.LBB133_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end133:
	.size	pli_eout_char, .Lfunc_end133-pli_eout_char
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
	beq r1, r0, .LBB134_9
.LBB134_1:
	add r14, r1, r0
	blt r11, r16, .LBB134_7
.LBB134_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB134_3:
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
	bne r11, r5, .LBB134_3
.LBB134_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB134_8
.LBB134_5:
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
.LBB134_6:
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
	bne r15, r0, .LBB134_6
	jal r0, .LBB134_8
.LBB134_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB134_8:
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
.LBB134_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end134:
	.size	pli_eout_bits, .Lfunc_end134-pli_eout_bits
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
	ldw r5, r3+160
	addi r3, r0, 11
	beq r4, r3, .LBB135_7
.LBB135_1:
	beq r5, r0, .LBB135_7
.LBB135_2:
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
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
	ble r1, r11, .LBB135_5
.LBB135_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB135_4:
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
	bgt r1, r11, .LBB135_4
.LBB135_5:
	add r1, r0, r0
.LBB135_6:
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
.LBB135_7:
	addi r1, r0, 1
	beq r5, r1, .LBB135_14
.LBB135_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB135_14
.LBB135_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB135_5
.LBB135_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI135_0)
	addi r4, r4, %lo(.LJTI135_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB135_11:
	addi r1, r0, 1
	blt r12, r1, .LBB135_5
.LBB135_12:
	addi r13, r0, 32
.LBB135_13:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	addi r12, r12, -1
	add r1, r0, r0
	bne r12, r0, .LBB135_13
	jal r0, .LBB135_6
.LBB135_14:
	addi r1, r0, 16
	beq r4, r1, .LBB135_28
.LBB135_15:
	addi r1, r0, 12
	beq r4, r1, .LBB135_23
.LBB135_16:
	bne r4, r3, .LBB135_36
.LBB135_17:
	addi r14, r0, 1
	blt r12, r14, .LBB135_5
.LBB135_18:
	add r15, r6, r0
	addi r13, r0, -1
	addi r17, r0, -2
	add r16, r0, r0
	jal r0, .LBB135_20
.LBB135_19:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
	addi r16, r16, 1
	add r1, r0, r0
	bge r16, r12, .LBB135_6
.LBB135_20:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB135_40
.LBB135_21:
	stw r11+148, r14
	bne r1, r17, .LBB135_19
.LBB135_22:
	stw r11+144, r0
	add r1, r0, r0
	blt r16, r12, .LBB135_20
	jal r0, .LBB135_6
.LBB135_23:
	addi r13, r0, 1
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r14, r0, -1
	addi r15, r0, -2
	jal r0, .LBB135_25
.LBB135_24:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
	ble r12, r0, .LBB135_5
.LBB135_25:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB135_39
.LBB135_26:
	stw r11+148, r13
	bne r1, r15, .LBB135_24
.LBB135_27:
	stw r11+144, r0
	addi r12, r12, -1
	bgt r12, r0, .LBB135_25
	jal r0, .LBB135_5
.LBB135_28:
	add r3, r11, r0
	jal r31, in_peek
	addi r13, r0, -1
	beq r1, r13, .LBB135_42
.LBB135_29:
	addi r14, r0, 1
	sgt r1, r12, r14
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB135_58
.LBB135_30:
	ldw r1, r11+140
	blt r1, r12, .LBB135_59
.LBB135_31:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB135_35
.LBB135_32:
	addi r15, r0, -2
.LBB135_33:
	stw r11+148, r14
	beq r1, r15, .LBB135_57
.LBB135_34:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
	add r3, r11, r0
	jal r31, in_peek
	bne r1, r13, .LBB135_33
.LBB135_35:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB135_58
.LBB135_36:
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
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
	ble r1, r11, .LBB135_5
.LBB135_37:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB135_38:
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
	bgt r1, r11, .LBB135_38
	jal r0, .LBB135_5
.LBB135_39:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB135_5
.LBB135_40:
	beq r16, r0, .LBB135_42
.LBB135_41:
	add r5, r15, r0
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	jal r31, pli_raise
	add r1, r13, r0
	jal r0, .LBB135_6
.LBB135_42:
	add r3, r11, r0
	jal r31, end_of_data
	add r1, r13, r0
	jal r0, .LBB135_6
.LBB135_43:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB135_5
.LBB135_44:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_line
	jal r0, .LBB135_5
.LBB135_45:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB135_5
.LBB135_46:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB135_5
.LBB135_47:
	blt r12, r1, .LBB135_49
.LBB135_48:
	ldw r3, r11+12
	ble r12, r3, .LBB135_50
.LBB135_49:
	add r12, r1, r0
.LBB135_50:
	ldw r1, r11+0
	addi r13, r12, -1
	bge r1, r13, .LBB135_53
.LBB135_51:
	addi r12, r0, 32
.LBB135_52:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB135_52
	jal r0, .LBB135_6
.LBB135_53:
	bltu r1, r12, .LBB135_5
.LBB135_54:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r13, .LBB135_5
.LBB135_55:
	addi r12, r0, 32
.LBB135_56:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB135_56
	jal r0, .LBB135_6
.LBB135_57:
	stw r11+144, r0
.LBB135_58:
	add r1, r0, r0
.LBB135_59:
	addi r3, r12, -1
	bge r1, r3, .LBB135_5
.LBB135_60:
	xor r1, r1, r13
	add r12, r1, r12
	addi r15, r0, -3
	addi r16, r0, -2
	jal r0, .LBB135_63
.LBB135_61:
	ldw r1, r11+140
	addi r1, r1, 1
	stw r11+140, r1
.LBB135_62:
	addi r12, r12, -1
	add r1, r0, r0
	beq r12, r0, .LBB135_6
.LBB135_63:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r15, .LBB135_5
.LBB135_64:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB135_62
.LBB135_65:
	stw r11+148, r14
	bne r1, r16, .LBB135_61
.LBB135_66:
	stw r11+144, r0
	jal r0, .LBB135_62
.Lfunc_end135:
	.size	pli_fmt_ctl, .Lfunc_end135-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI135_0,@object
.LJTI135_0:
	.word	.LBB135_11
	.word	.LBB135_46
	.word	.LBB135_44
	.word	.LBB135_45
	.word	.LBB135_43
	.word	.LBB135_47
	.size	.LJTI135_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB136_27
.LBB136_1:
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
	blt r1, r12, .LBB136_6
.LBB136_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB136_4
.LBB136_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB136_7
.LBB136_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB136_3
.LBB136_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB136_3
.LBB136_6:
	add r5, r0, r0
.LBB136_7:
	bge r5, r13, .LBB136_13
.LBB136_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB136_26
.LBB136_9:
	ldw r3, r11+28
	beq r3, r12, .LBB136_26
.LBB136_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB136_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB136_23
.LBB136_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB136_11
	jal r0, .LBB136_26
.LBB136_13:
	blt r13, r12, .LBB136_26
.LBB136_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB136_16
.LBB136_15:
	addi r16, r16, 1
	beq r16, r13, .LBB136_26
.LBB136_16:
	ldw r1, r11+24
	blt r1, r12, .LBB136_15
.LBB136_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB136_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB136_20
.LBB136_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB136_18
	jal r0, .LBB136_15
.LBB136_20:
	blt r5, r0, .LBB136_15
.LBB136_21:
	addi r17, r5, -1
.LBB136_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB136_22
	jal r0, .LBB136_15
.LBB136_23:
	blt r5, r0, .LBB136_26
.LBB136_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB136_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB136_25
.LBB136_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB136_27:
	jalr r0, r31, 0
.Lfunc_end136:
	.size	tab, .Lfunc_end136-tab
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
	add r12, r6, r0
	add r13, r5, r0
	add r14, r3, r0
	ldw r23, r4+0
	addi r1, r0, 6
	bne r23, r1, .LBB137_5
.LBB137_1:
	ldw r1, r14+160
	beq r1, r0, .LBB137_97
.LBB137_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.47)
	addi r7, r7, %lo(.L.str.47)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	addi r11, r0, -1
	ble r1, r12, .LBB137_122
.LBB137_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB137_4:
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
	bgt r1, r12, .LBB137_4
	jal r0, .LBB137_122
.LBB137_5:
	ldw r26, r4+8
	ldw r17, r4+16
	addi r11, r0, 3
	bne r23, r11, .LBB137_11
.LBB137_6:
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	addi r3, sp, 76
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB137_106
.LBB137_7:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 76
	add r1, r3, r1
	ldw r16, r1+0
	addi r20, r0, -1
	bgt r16, r20, .LBB137_12
.LBB137_8:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.48)
	addi r7, r7, %lo(.L.str.48)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB137_121
.LBB137_9:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB137_10:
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
	bgt r1, r11, .LBB137_10
	jal r0, .LBB137_121
.LBB137_11:
	ldw r16, r4+4
	addi r20, r0, -1
	ble r16, r20, .LBB137_8
.LBB137_12:
	beq r16, r0, .LBB137_105
.LBB137_13:
	addi r25, r0, 1
	addi r18, r0, -2
	lui r19, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r24, r0, 0
	add r27, r0, r0
	add r21, r0, r0
	jal r0, .LBB137_15
.LBB137_14:
	stw r14+144, r0
	bge r21, r16, .LBB137_20
.LBB137_15:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r20, .LBB137_107
.LBB137_16:
	stw r14+148, r25
	beq r1, r18, .LBB137_14
.LBB137_17:
	ldw r3, r14+140
	addi r3, r3, 1
	stw r14+140, r3
	addi r5, r27, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB137_19
.LBB137_18:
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
	beq r3, r0, .LBB137_104
.LBB137_19:
	addi r4, r27, 1
	add r3, r3, r27
	stb r3+0, r1
	addi r21, r21, 1
	add r27, r4, r0
	blt r21, r16, .LBB137_15
.LBB137_20:
	ldw r1, r15+%lo(tokb)
	add r1, r1, r27
	stb r1+0, r0
	lui r14, %hi(pli_ein.vcap)
	ldw r1, r14+%lo(pli_ein.vcap)
	slli r3, r27, 2
	addi r4, r3, 80
	lui r21, %hi(pli_ein.vb)
	bge r1, r4, .LBB137_22
.LBB137_21:
	stw r14+%lo(pli_ein.vcap), r4
	ldw r3, r21+%lo(pli_ein.vb)
	jal r31, realloc
	stw r21+%lo(pli_ein.vb), r1
	beq r1, r0, .LBB137_104
.LBB137_22:
	stw sp+24, r26
	addi r16, r27, 1
	add r3, r16, r0
	jal r31, malloc
	beq r1, r0, .LBB137_104
.LBB137_23:
	add r18, r1, r0
	stw sp+40, r14
	seq r14, r23, r11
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
	lui r3, %hi(.LJTI137_0)
	addi r3, r3, %lo(.LJTI137_0)
	add r1, r3, r1
	stw sp+68, r1
	addi r14, r0, 32
	stw sp+28, r18
	add r17, r18, r0
	add r26, r27, r0
	bgtu r16, fp, .LBB137_92
.LBB137_24:
	ldw r1, sp+68
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB137_25:
	ldw r5, sp+40
	ldw r1, r5+%lo(pli_ein.vcap)
	slli r3, r26, 1
	addi r4, r3, 80
	ldw r3, r21+%lo(pli_ein.vb)
	bge r1, r4, .LBB137_27
.LBB137_26:
	stw r5+%lo(pli_ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r21+%lo(pli_ein.vb), r1
.LBB137_27:
	add r5, r0, r0
	blt r26, r25, .LBB137_30
.LBB137_28:
	add r1, r17, r5
	ldbu r1, r1+0
	bne r1, r14, .LBB137_30
.LBB137_29:
	addi r5, r5, 1
	bne r26, r5, .LBB137_28
	jal r0, .LBB137_112
.LBB137_30:
	beq r5, r26, .LBB137_112
.LBB137_31:
	add r1, r17, r5
	ldbu r1, r1+0
	addi r4, r0, 45
	beq r1, r4, .LBB137_33
.LBB137_32:
	addi r6, r0, 43
	bne r1, r6, .LBB137_54
.LBB137_33:
	sne r6, r1, r4
	addi r5, r5, 1
	blt r5, r26, .LBB137_55
	jal r0, .LBB137_92
.LBB137_34:
	ldw r5, sp+32
	bne r26, r5, .LBB137_36
.LBB137_35:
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
	bne r1, r0, .LBB137_125
.LBB137_36:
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
	jal r0, .LBB137_95
.LBB137_37:
	add r15, r0, r0
	blt r26, r25, .LBB137_41
.LBB137_38:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB137_41
.LBB137_39:
	addi r15, r15, 1
	bne r26, r15, .LBB137_38
.LBB137_40:
	add r22, r0, r0
	jal r0, .LBB137_49
.LBB137_41:
	add r22, r0, r0
	bge r15, r26, .LBB137_50
.LBB137_42:
	add r1, r17, r15
	ldbu r3, r1+0
	beq r3, r14, .LBB137_50
.LBB137_43:
	jal r31, toupper
	add r18, r1, r0
	lui r19, %hi(.L.str.80)
	addi r19, r19, %lo(.L.str.80)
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
	blt r1, r0, .LBB137_92
.LBB137_44:
	ldw r3, sp+64
	bge r1, r3, .LBB137_92
.LBB137_45:
	ldw r4, r21+%lo(pli_ein.vb)
	add r3, r22, r28
	add r4, r4, r22
	ldw r5, sp+60
.LBB137_46:
	srl r6, r1, r5
	andi r6, r6, 1
	seq r6, r6, r24
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r20, .LBB137_46
.LBB137_47:
	addi r15, r15, 1
	add r22, r3, r0
	bne r15, r26, .LBB137_42
.LBB137_48:
	add r22, r3, r0
.LBB137_49:
	add r15, r26, r0
	jal r0, .LBB137_53
.LBB137_50:
	bge r15, r26, .LBB137_53
.LBB137_51:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB137_53
.LBB137_52:
	addi r15, r15, 1
	blt r15, r26, .LBB137_51
.LBB137_53:
	bne r15, r26, .LBB137_92
	jal r0, .LBB137_124
.LBB137_54:
	addi r6, r0, 1
	bge r5, r26, .LBB137_92
.LBB137_55:
	add r1, r0, r0
	add r7, r0, r0
	add r10, r0, r0
	jal r0, .LBB137_58
.LBB137_56:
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
.LBB137_57:
	addi r5, r5, 1
	beq r26, r5, .LBB137_65
.LBB137_58:
	add r15, r17, r5
	ldbu lr, r15+0
	andi r8, lr, 254
	addi r9, r0, 56
	beq r8, r9, .LBB137_62
.LBB137_59:
	andi r18, lr, 248
	addi r8, r0, 48
	beq r18, r8, .LBB137_62
.LBB137_60:
	bne r7, r0, .LBB137_66
.LBB137_61:
	addi r18, r0, 46
	beq lr, r18, .LBB137_63
	jal r0, .LBB137_66
.LBB137_62:
	addi r8, r0, 46
	bne lr, r8, .LBB137_64
.LBB137_63:
	addi r7, r0, 1
	addi r8, r0, 59
	bgt r1, r8, .LBB137_57
	jal r0, .LBB137_56
.LBB137_64:
	addi r10, r10, 1
	sne r7, r7, r24
	addi r8, r0, 59
	bgt r1, r8, .LBB137_57
	jal r0, .LBB137_56
.LBB137_65:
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
	beq r10, r0, .LBB137_92
	jal r0, .LBB137_127
.LBB137_66:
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
	beq r10, r0, .LBB137_92
.LBB137_67:
	addi r10, r0, 2
	bne r23, r10, .LBB137_72
.LBB137_68:
	ldbu r10, r15+0
	beq r10, r14, .LBB137_72
.LBB137_69:
	addi lr, r0, 69
	beq r10, lr, .LBB137_71
.LBB137_70:
	addi lr, r0, 101
	bne r10, lr, .LBB137_77
.LBB137_71:
	addi r5, r5, 1
	add r10, r0, r0
	jal r0, .LBB137_78
.LBB137_72:
	add r18, r0, r0
.LBB137_73:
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
	bge r5, r26, .LBB137_76
.LBB137_74:
	add r8, r17, r5
	ldbu r8, r8+0
	bne r8, r14, .LBB137_76
.LBB137_75:
	addi r5, r5, 1
	bne r26, r5, .LBB137_74
	jal r0, .LBB137_128
.LBB137_76:
	bne r5, r26, .LBB137_92
	jal r0, .LBB137_128
.LBB137_77:
	addi r10, r0, 1
.LBB137_78:
	bge r5, r26, .LBB137_82
.LBB137_79:
	add lr, r17, r5
	ldbu lr, lr+0
	beq lr, r4, .LBB137_81
.LBB137_80:
	addi r15, r0, 43
	bne lr, r15, .LBB137_82
.LBB137_81:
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
	jal r0, .LBB137_83
.LBB137_82:
	add r18, r0, r0
	bne r10, r0, .LBB137_92
.LBB137_83:
	bge r5, r26, .LBB137_89
.LBB137_84:
	add r10, r18, r26
	sub r10, r10, r5
.LBB137_85:
	add lr, r17, r5
	ldbu lr, lr+0
	andi r15, lr, 248
	sne r15, r15, r8
	andi r19, lr, 254
	sne r19, r19, r9
	and r15, r19, r15
	bne r15, r0, .LBB137_89
.LBB137_86:
	addi r15, r0, 11
	bgtu r18, r15, .LBB137_89
.LBB137_87:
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
	bne r26, r5, .LBB137_85
.LBB137_88:
	add r18, r10, r0
	add r5, r26, r0
	jal r0, .LBB137_90
.LBB137_89:
	beq r18, r0, .LBB137_92
.LBB137_90:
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
	beq lr, r9, .LBB137_73
.LBB137_91:
	andi r9, r10, 248
	beq r9, r8, .LBB137_73
.LBB137_92:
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
	beq r23, r1, .LBB137_95
.LBB137_93:
	ldw r5, sp+48
	ldw r1, sp+44
	bne r23, r1, .LBB137_95
.LBB137_94:
	ldw r5, sp+36
.LBB137_95:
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
	beq r1, r0, .LBB137_120
.LBB137_96:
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
	bleu r16, fp, .LBB137_24
	jal r0, .LBB137_92
.LBB137_97:
	add r3, r14, r0
	jal r31, in_peek
	addi r11, r0, -1
	beq r1, r11, .LBB137_111
.LBB137_98:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r11, .LBB137_114
.LBB137_99:
	add r15, r1, r0
	addi r16, r0, 1
	addi r17, r0, -2
	lui r18, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r20, r0, 0
	add r22, r0, r0
	jal r0, .LBB137_101
.LBB137_100:
	addi r21, r22, 1
	add r1, r1, r22
	stb r1+0, r15
	add r3, r14, r0
	jal r31, in_peek
	add r15, r1, r0
	add r22, r21, r0
	beq r1, r11, .LBB137_116
.LBB137_101:
	stw r14+148, r16
	beq r15, r17, .LBB137_115
.LBB137_102:
	ldw r1, r14+140
	addi r1, r1, 1
	stw r14+140, r1
	addi r4, r22, 2
	ldw r3, r18+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	blt r4, r3, .LBB137_100
.LBB137_103:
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
	bne r1, r0, .LBB137_100
.LBB137_104:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB137_105:
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r13+0, r1
	stw r12+0, r0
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
	xor r11, r4, r1
	jal r0, .LBB137_122
.LBB137_106:
	addi r11, r0, -1
	jal r0, .LBB137_122
.LBB137_107:
	beq r21, r0, .LBB137_119
.LBB137_108:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.119)
	addi r7, r7, %lo(.L.str.119)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB137_121
.LBB137_109:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB137_110:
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
	bgt r1, r11, .LBB137_110
	jal r0, .LBB137_121
.LBB137_111:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB137_122
.LBB137_112:
	lui r4, %hi(.L.str.118)
	addi r4, r4, %lo(.L.str.118)
	jal r31, strcpy
	ldw r16, sp+28
.LBB137_113:
	ldw r3, r21+%lo(pli_ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r12+0, r1
	add r3, r16, r0
	jal r31, free
	jal r0, .LBB137_122
.LBB137_114:
	add r21, r0, r0
	jal r0, .LBB137_116
.LBB137_115:
	stw r14+144, r0
	add r21, r22, r0
.LBB137_116:
	addi r5, r21, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r11, %hi(tokb)
	ldw r1, r11+%lo(tokb)
	blt r5, r4, .LBB137_118
.LBB137_117:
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
	stw r11+%lo(tokb), r1
	beq r1, r0, .LBB137_104
.LBB137_118:
	add r3, r1, r21
	stb r3+0, r0
	stw r13+0, r1
	stw r12+0, r21
	addi r11, r0, 1
	jal r0, .LBB137_122
.LBB137_119:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB137_121
.LBB137_120:
	ldw r3, sp+28
	jal r31, free
.LBB137_121:
	add r11, r20, r0
.LBB137_122:
	add r1, r11, r0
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
.LBB137_123:
	ldw r3, r21+%lo(pli_ein.vb)
	ldw r11, sp+28
	add r4, r11, r0
	add r5, r27, r0
	jal r31, memcpy
	stw r12+0, r27
	ldw r1, r21+%lo(pli_ein.vb)
	stw r13+0, r1
	add r3, r11, r0
	jal r31, free
	add r11, r25, r0
	jal r0, .LBB137_122
.LBB137_124:
	ldw r1, r21+%lo(pli_ein.vb)
	stw r13+0, r1
	stw r12+0, r22
	ldw r3, sp+28
	jal r31, free
	ldw r11, sp+56
	jal r0, .LBB137_122
.LBB137_125:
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
	ble r3, r20, .LBB137_144
.LBB137_126:
	add r10, r0, r0
	jal r0, .LBB137_145
.LBB137_127:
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
.LBB137_128:
	add r5, r0, r0
	bne r6, r0, .LBB137_130
.LBB137_129:
	stb r3+0, r4
	addi r5, r0, 1
.LBB137_130:
	addi r4, r0, 1
	ldw r16, sp+28
	ldw r8, sp+24
	blt r8, r4, .LBB137_139
.LBB137_131:
	bne r7, r0, .LBB137_139
.LBB137_132:
	sgt r6, r8, r24
	sub r6, r0, r6
	and r6, r8, r6
	sub r8, r1, r6
	blt r8, r4, .LBB137_142
.LBB137_133:
	blt r1, r4, .LBB137_158
.LBB137_134:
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
	jal r0, .LBB137_137
.LBB137_135:
	addi r8, r5, 1
	add r5, r3, r5
	stb r5+0, r7
.LBB137_136:
	ldbu r9, r4+0
	addi r5, r8, 1
	add r8, r3, r8
	stb r8+0, r9
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB137_158
.LBB137_137:
	beq r6, r1, .LBB137_135
.LBB137_138:
	add r8, r5, r0
	jal r0, .LBB137_136
.LBB137_139:
	blt r1, r4, .LBB137_158
.LBB137_140:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB137_141:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB137_141
	jal r0, .LBB137_158
.LBB137_142:
	add r6, r3, r5
	addi r7, r0, 46
	stb r6+0, r7
	addi r7, r5, 1
	ble r8, r20, .LBB137_152
.LBB137_143:
	add r5, r7, r0
	jal r0, .LBB137_155
.LBB137_144:
	addi r3, r0, 45
	stb r1+0, r3
	addi r10, r0, 1
.LBB137_145:
	ldw r3, sp+28
	ldw r6, sp+20
	addi r4, r6, 1028
	addi r5, sp, 76
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, r0, 1
	blt r4, r5, .LBB137_151
.LBB137_146:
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
	jal r0, .LBB137_149
.LBB137_147:
	addi r8, r10, 1
	add r9, r1, r10
	stb r9+0, r7
.LBB137_148:
	ldbu r9, r6+0
	addi r10, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	beq r4, r0, .LBB137_151
.LBB137_149:
	beq r5, r4, .LBB137_147
.LBB137_150:
	add r8, r10, r0
	jal r0, .LBB137_148
.LBB137_151:
	add r4, r1, r10
	stb r4+0, r0
	stw r13+0, r1
	stw r12+0, r10
	jal r31, free
	jal r0, .LBB137_122
.LBB137_152:
	sub r6, r0, r8
	sgt r8, r6, r4
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r5, r5, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB137_153:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB137_153
.LBB137_154:
	addi r5, r5, 1
.LBB137_155:
	blt r1, r4, .LBB137_158
.LBB137_156:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB137_157:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB137_157
.LBB137_158:
	beq r18, r0, .LBB137_160
.LBB137_159:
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
.LBB137_160:
	add r1, r3, r5
	stb r1+0, r0
	jal r0, .LBB137_113
.Lfunc_end137:
	.size	pli_ein, .Lfunc_end137-pli_ein
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI137_0,@object
.LJTI137_0:
	.word	.LBB137_25
	.word	.LBB137_25
	.word	.LBB137_34
	.word	.LBB137_123
	.word	.LBB137_37
	.size	.LJTI137_0, 20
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
.LBB138_1:
	add r14, r12, r13
	stw r14+0, r0
	addi r13, r13, 4
	bne r13, r1, .LBB138_1
.LBB138_2:
	addi r13, r0, 1
	blt r5, r13, .LBB138_54
.LBB138_3:
	stw sp+32, r10
	addi r14, r0, 127
	addi r15, r0, 136
	addi r16, r0, 67
	addi r17, r0, 90
	addi r18, r0, 62
	addi r19, r0, 54
	lui r1, %hi(.LJTI138_1)
	addi r1, r1, %lo(.LJTI138_1)
	stw sp+36, r1
	addi r21, r0, 66
	addi r22, r0, 24
	add r25, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB138_7
.LBB138_4:
	addi r23, r23, 1
.LBB138_5:
	ldw r1, r26+132
	ldw r10, r9+0
	add r25, r10, r1
	stw r9+0, r25
.LBB138_6:
	bge r23, r5, .LBB138_56
.LBB138_7:
	ldw r1, r6+0
	bgt r1, r14, .LBB138_54
.LBB138_8:
	addi r20, r1, 1
	stw r6+0, r20
	mul r1, r1, r15
	add r26, r3, r1
	stw r26+132, r0
	add r20, r4, r23
	ldbu r20, r20+0
	addi r27, r20, -60
	bgtu r27, r18, .LBB138_30
.LBB138_9:
	add r1, r0, r0
	slli r27, r27, 2
	lui r28, %hi(.LJTI138_0)
	addi r28, r28, %lo(.LJTI138_0)
	add r27, r28, r27
	ldw r10, r27+0
	add fp, r13, r0
	add r27, r16, r0
	add r28, r17, r0
	jalr r0, r10, 0
.LBB138_10:
	addi r23, r23, 1
	addi r1, r0, 60
	stb r26+0, r1
	bge r23, r5, .LBB138_5
.LBB138_11:
	addi r25, r26, 1
.LBB138_12:
	add r10, r4, r23
	ldbu r20, r10+0
	beq r20, r1, .LBB138_14
.LBB138_13:
	bne r20, r18, .LBB138_20
	jal r0, .LBB138_4
.LBB138_14:
	addi r27, r23, 1
	bge r27, r5, .LBB138_20
.LBB138_15:
	add r27, r4, r27
	ldbu r10, r27+0
	bne r10, r1, .LBB138_17
.LBB138_16:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r1
	jal r0, .LBB138_19
.LBB138_17:
	ldbu r10, r27+0
	bne r10, r18, .LBB138_20
.LBB138_18:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r18
.LBB138_19:
	addi r23, r23, 2
	blt r23, r5, .LBB138_12
	jal r0, .LBB138_5
.LBB138_20:
	ldw r27, r26+132
	addi r10, r0, 126
	bgt r27, r10, .LBB138_54
.LBB138_21:
	addi r23, r23, 1
	addi r10, r27, 1
	stw r26+132, r10
	add r10, r25, r27
	stb r10+0, r20
	blt r23, r5, .LBB138_12
	jal r0, .LBB138_5
.LBB138_22:
	addi r27, r0, 68
	add fp, r0, r0
.LBB138_23:
	addi r1, r23, 1
	bge r1, r5, .LBB138_54
.LBB138_24:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r28, r1, -98
	bgtu r28, r22, .LBB138_34
.LBB138_25:
	add r20, r21, r0
	beq r28, r0, .LBB138_35
.LBB138_26:
	addi r10, r0, 16
	bne r28, r10, .LBB138_33
.LBB138_27:
	addi r20, r0, 82
	jal r0, .LBB138_35
.LBB138_28:
	addi r28, r0, 83
	jal r0, .LBB138_39
.LBB138_29:
	addi r28, r0, 66
	jal r0, .LBB138_39
.LBB138_30:
	addi r1, r20, -67
	andi r1, r1, 255
	bgtu r1, r13, .LBB138_37
.LBB138_31:
	seq fp, r20, r16
	add r27, r20, r0
	addi r1, r23, 1
	blt r1, r5, .LBB138_24
	jal r0, .LBB138_54
.LBB138_32:
	addi r28, r0, 86
	jal r0, .LBB138_39
.LBB138_33:
	addi r10, r0, 1
	sll r10, r10, r28
	lui r20, 4384
	addi r20, r20, 14
	and r10, r10, r20
	bne r10, r0, .LBB138_54
.LBB138_34:
	add r20, r1, r0
.LBB138_35:
	sub r1, r0, fp
	andi r1, r1, 16
	addi r1, r1, 66
	bne r20, r1, .LBB138_54
.LBB138_36:
	stb r26+0, r27
	addi r25, r25, 2
	stw r9+0, r25
	addi r1, r0, 1
	stw r11+0, r1
	addi r23, r23, 2
	jal r0, .LBB138_6
.LBB138_37:
	addi r1, r20, -36
	bgtu r1, r19, .LBB138_54
.LBB138_38:
	slli r1, r1, 2
	ldw r10, sp+36
	add r1, r10, r1
	ldw r10, r1+0
	add r28, r20, r0
	add r1, r0, r0
	jalr r0, r10, 0
.LBB138_39:
	stb r26+0, r28
	addi r23, r23, 1
	addi r1, r0, 86
	bne r28, r1, .LBB138_42
.LBB138_40:
	bne r24, r0, .LBB138_54
.LBB138_41:
	addi r24, r0, 1
	jal r0, .LBB138_6
.LBB138_42:
	addi r25, r25, 1
	stw r9+0, r25
	addi r26, r28, -36
	bgtu r26, r19, .LBB138_6
.LBB138_43:
	slli r27, r26, 2
	lui r1, %hi(.LJTI138_2)
	addi r1, r1, %lo(.LJTI138_2)
	add r1, r1, r27
	ldw r10, r1+0
	slli r1, r28, 2
	jalr r0, r10, 0
.LBB138_44:
	addi r10, r0, 1
	stw r11+0, r10
	addi r20, r28, -40
	addi r10, r0, 43
	bgtu r20, r10, .LBB138_6
.LBB138_45:
	slli r10, r20, 2
	lui r20, %hi(.LJTI138_3)
	addi r20, r20, %lo(.LJTI138_3)
	add r10, r20, r10
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB138_46:
	add r10, r12, r1
	ldw r10, r10+0
	bne r10, r0, .LBB138_49
	jal r0, .LBB138_51
.LBB138_47:
	addi r10, r0, 1
	stw lr+0, r10
	jal r0, .LBB138_49
.LBB138_48:
	addi r10, r0, 1
	ldw r20, sp+32
	stw r20+0, r10
.LBB138_49:
	ldw r10, r7+0
	addi r10, r10, 1
	stw r7+0, r10
	beq r24, r0, .LBB138_51
.LBB138_50:
	ldw r10, r8+0
	addi r10, r10, 1
	stw r8+0, r10
.LBB138_51:
	addi r10, r0, 47
	bgtu r26, r10, .LBB138_6
.LBB138_52:
	lui r10, %hi(.LJTI138_4)
	addi r10, r10, %lo(.LJTI138_4)
	add r10, r10, r27
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB138_53:
	add r1, r12, r1
	addi r10, r0, 1
	stw r1+0, r10
	jal r0, .LBB138_6
.LBB138_54:
	add r1, r0, r0
.LBB138_55:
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
.LBB138_56:
	ldw r1, r7+0
	addi r1, r1, -1
	addi r3, r0, 15
	sltu r1, r1, r3
	jal r0, .LBB138_55
.Lfunc_end138:
	.size	pic_parse, .Lfunc_end138-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI138_0,@object
.LJTI138_0:
	.word	.LBB138_10
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_29
	.word	.LBB138_23
	.word	.LBB138_22
	.word	.LBB138_55
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_55
	.word	.LBB138_28
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_32
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_30
	.word	.LBB138_39
	.size	.LJTI138_0, 252
	.type	.LJTI138_1,@object
.LJTI138_1:
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_55
	.word	.LBB138_39
	.size	.LJTI138_1, 220
	.type	.LJTI138_2,@object
.LJTI138_2:
	.word	.LBB138_46
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_44
	.word	.LBB138_6
	.word	.LBB138_47
	.word	.LBB138_44
	.word	.LBB138_6
	.word	.LBB138_44
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_48
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_49
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_44
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_49
	.size	.LJTI138_2, 220
	.type	.LJTI138_3,@object
.LJTI138_3:
	.word	.LBB138_46
	.word	.LBB138_6
	.word	.LBB138_49
	.word	.LBB138_46
	.word	.LBB138_6
	.word	.LBB138_46
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_49
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_49
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_46
	.size	.LJTI138_3, 176
	.type	.LJTI138_4,@object
.LJTI138_4:
	.word	.LBB138_53
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_53
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_53
	.word	.LBB138_6
	.word	.LBB138_53
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_6
	.word	.LBB138_53
	.size	.LJTI138_4, 192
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
	bne r5, r4, .LBB139_38
.LBB139_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB139_38
.LBB139_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r16, r1+0
	addi r12, r0, 1
	blt r16, r12, .LBB139_17
.LBB139_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI139_0)
	addi r9, r9, %lo(.LJTI139_0)
	addi r10, r0, 48
	addi lr, r0, 56
	add r17, r0, r0
	add r19, r0, r0
	add r18, r0, r0
	jal r0, .LBB139_6
.LBB139_4:
	ldw r20, r21+132
	add r17, r20, r17
.LBB139_5:
	addi r18, r18, 1
	bge r18, r16, .LBB139_17
.LBB139_6:
	mul r20, r18, r4
	add r21, r3, r20
	ldbu r20, r21+0
	beq r20, r5, .LBB139_5
.LBB139_7:
	beq r20, r6, .LBB139_4
.LBB139_8:
	addi r21, r20, -67
	andi r21, r21, 255
	bgtu r21, r7, .LBB139_10
.LBB139_9:
	addi r17, r17, 2
	jal r0, .LBB139_5
.LBB139_10:
	addi r21, r20, -36
	bgtu r21, r8, .LBB139_16
.LBB139_11:
	slli r21, r21, 2
	add r21, r9, r21
	ldw r21, r21+0
	jalr r0, r21, 0
.LBB139_12:
	add r21, r18, r0
	add r22, r3, r0
	beq r18, r0, .LBB139_16
.LBB139_13:
	ldbu r23, r22+0
	beq r23, r20, .LBB139_15
.LBB139_14:
	addi r22, r22, 136
	addi r21, r21, -1
	bne r21, r0, .LBB139_13
	jal r0, .LBB139_16
.LBB139_15:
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
.LBB139_16:
	addi r17, r17, 1
	jal r0, .LBB139_5
.LBB139_17:
	addi r6, sp, 28
	add r17, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB139_37
.LBB139_18:
	addi r18, r0, 24
	lui r1, 4400
	addi r19, r1, 15
	lui r20, %hi(.Lswitch.table.pic_expand)
	addi r20, r20, %lo(.Lswitch.table.pic_expand)
	add r1, r0, r0
	add r3, r17, r0
.LBB139_19:
	addi r4, sp, 28
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r18, .LBB139_22
.LBB139_20:
	srl r6, r19, r5
	andi r6, r6, 1
	beq r6, r0, .LBB139_22
.LBB139_21:
	add r4, r5, r20
	ldbu r4, r4+0
.LBB139_22:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r18, .LBB139_25
.LBB139_23:
	srl r7, r19, r6
	andi r7, r7, 1
	beq r7, r0, .LBB139_25
.LBB139_24:
	add r5, r6, r20
	ldbu r5, r5+0
.LBB139_25:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB139_28
.LBB139_26:
	addi r1, r1, 1
	bne r13, r1, .LBB139_19
.LBB139_27:
	add r16, r12, r0
	jal r0, .LBB139_37
.LBB139_28:
	addi r16, r0, -1
	addi r17, sp, 28
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB139_29:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r18, .LBB139_32
.LBB139_30:
	srl r4, r19, r3
	andi r4, r4, 1
	beq r4, r0, .LBB139_32
.LBB139_31:
	add r1, r3, r20
	ldbu r1, r1+0
.LBB139_32:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r18, .LBB139_35
.LBB139_33:
	srl r5, r19, r4
	andi r5, r5, 1
	beq r5, r0, .LBB139_35
.LBB139_34:
	add r3, r4, r20
	ldbu r3, r3+0
.LBB139_35:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB139_39
.LBB139_36:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB139_29
.LBB139_37:
	stw r11+0, r16
.LBB139_38:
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
.LBB139_39:
	add r12, r0, r0
	jal r0, .LBB139_38
.Lfunc_end139:
	.size	pic_valid, .Lfunc_end139-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI139_0,@object
.LJTI139_0:
	.word	.LBB139_12
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_12
	.word	.LBB139_16
	.word	.LBB139_15
	.word	.LBB139_12
	.word	.LBB139_16
	.word	.LBB139_12
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_15
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_15
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_12
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_16
	.word	.LBB139_15
	.size	.LJTI139_0, 220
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
	beq r1, r0, .LBB140_4
.LBB140_1:
	stw sp+28, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 160
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+24, r1
	addi r14, r0, 618
.LBB140_2:
	ldw r4, sp+28
	ldw r5, sp+24
	addi r3, sp, 160
	addi r6, sp, 128
	addi r7, sp, 124
	jal r31, pic_valid
	bne r1, r0, .LBB140_7
.LBB140_3:
	addi r3, sp, 28
	addi r4, sp, 24
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB140_2
	jal r0, .LBB140_17
.LBB140_4:
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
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
	ble r1, r11, .LBB140_17
.LBB140_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB140_6:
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
	bgt r1, r11, .LBB140_6
	jal r0, .LBB140_17
.LBB140_7:
	addi r3, sp, 32
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 160
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB140_10
.LBB140_8:
	addi r4, sp, 32
	addi r4, r4, 12
	addi r5, sp, 128
	addi r5, r5, -1
.LBB140_9:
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
	bgtu r6, r1, .LBB140_9
.LBB140_10:
	addi r3, r15, 1032
	addi r4, sp, 160
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+40, r3
	ldw r3, sp+124
	srli r3, r3, 31
	stw sp+32, r3
	ldw r3, sp+36
	blt r3, r1, .LBB140_14
.LBB140_11:
	addi r4, sp, 32
	addi r4, r4, 11
.LBB140_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB140_16
.LBB140_13:
	addi r3, r5, -1
	stw sp+36, r3
	bgtu r5, r1, .LBB140_12
	jal r0, .LBB140_15
.LBB140_14:
	bne r3, r0, .LBB140_16
.LBB140_15:
	stw sp+32, r0
.LBB140_16:
	addi r5, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB140_17:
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
.Lfunc_end140:
	.size	pli_pic_value, .Lfunc_end140-pli_pic_value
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
	beq r7, r0, .LBB141_4
.LBB141_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB141_2:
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
	bgtu lr, r10, .LBB141_2
.LBB141_3:
	addi r5, r6, 1
	jal r0, .LBB141_5
.LBB141_4:
	addi r5, r0, 1
.LBB141_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB141_11
.LBB141_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB141_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB141_7
.LBB141_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB141_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB141_12
.LBB141_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB141_9
.LBB141_11:
	stw sp+276, r0
.LBB141_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB141_14
.LBB141_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB141_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end141:
	.size	pli_pic_store, .Lfunc_end141-pli_pic_store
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
	beq r1, r0, .LBB142_5
.LBB142_1:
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
	blt r3, r15, .LBB142_6
.LBB142_2:
	addi r4, r0, 1
.LBB142_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB142_9
.LBB142_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB142_3
	jal r0, .LBB142_8
.LBB142_5:
	add r1, r0, r0
	jal r0, .LBB142_32
.LBB142_6:
	bne r3, r0, .LBB142_10
.LBB142_7:
	add r3, r0, r0
.LBB142_8:
	stw r16+0, r0
	jal r0, .LBB142_10
.LBB142_9:
	add r3, r5, r0
.LBB142_10:
	addi r4, r18, 1028
	addi r5, sp, 56
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 24
	blt r4, r15, .LBB142_15
.LBB142_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB142_13
.LBB142_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB142_15
.LBB142_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB142_12
.LBB142_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB142_12
.LBB142_15:
	addi r1, sp, 24
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB142_20
.LBB142_16:
	ble r3, r4, .LBB142_20
.LBB142_17:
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
	ble r1, r17, .LBB142_20
.LBB142_18:
	lui r20, %hi(on_st)
	addi r21, r0, 48
.LBB142_19:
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
	bgt r1, r17, .LBB142_19
.LBB142_20:
	ldw r1, r16+0
	beq r1, r0, .LBB142_26
.LBB142_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB142_26
.LBB142_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB142_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB142_25
.LBB142_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB142_23
	jal r0, .LBB142_26
.LBB142_25:
	add r15, r3, r0
.LBB142_26:
	addi r3, sp, 56
	addi r4, sp, 24
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB142_31
.LBB142_27:
	bne r1, r0, .LBB142_31
.LBB142_28:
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
	ble r1, r12, .LBB142_31
.LBB142_29:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB142_30:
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
	bgt r1, r12, .LBB142_30
.LBB142_31:
	addi r1, r18, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB142_32:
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
.Lfunc_end142:
	.size	edit_pic, .Lfunc_end142-edit_pic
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
	beq r1, r0, .LBB143_2
.LBB143_1:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 28
	addi r7, sp, 24
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB143_3
.LBB143_2:
	add r1, r0, r0
.LBB143_3:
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
.Lfunc_end143:
	.size	pli_pic_valid, .Lfunc_end143-pli_pic_valid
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
	blt r1, r0, .LBB144_3
.LBB144_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 20
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB144_3
.LBB144_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 20
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB144_7
.LBB144_3:
	lui r7, %hi(.L.str.50)
	addi r7, r7, %lo(.L.str.50)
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
	ble r1, r11, .LBB144_6
.LBB144_4:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB144_5:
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
	bgt r1, r11, .LBB144_5
.LBB144_6:
	add r1, r0, r0
.LBB144_7:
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
.Lfunc_end144:
	.size	pli_pic_len, .Lfunc_end144-pli_pic_len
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
	blt r4, r6, .LBB145_51
.LBB145_1:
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
	jal r0, .LBB145_3
.LBB145_2:
	bge r16, r4, .LBB145_52
.LBB145_3:
	add r17, r3, r16
	ldbu r19, r17+0
	bne r19, r10, .LBB145_15
.LBB145_4:
	addi r18, r16, 1
	bge r18, r4, .LBB145_19
.LBB145_5:
	add r18, r3, r18
	ldbu r18, r18+0
	andi r19, r18, 254
	beq r19, lr, .LBB145_7
.LBB145_6:
	andi r18, r18, 248
	bne r18, r11, .LBB145_19
.LBB145_7:
	add r19, r16, r0
	add r18, r0, r0
	jal r0, .LBB145_9
.LBB145_8:
	slli r20, r21, 24
	srai r20, r20, 24
	mul r18, r18, r14
	add r18, r18, r20
	addi r18, r18, -48
	addi r19, r19, 1
	beq r8, r19, .LBB145_19
.LBB145_9:
	add r20, r3, r19
	ldbu r21, r20+1
	andi r22, r21, 254
	beq r22, lr, .LBB145_8
.LBB145_10:
	andi r22, r21, 248
	beq r22, r11, .LBB145_8
.LBB145_11:
	bne r21, r12, .LBB145_19
.LBB145_12:
	beq r18, r0, .LBB145_50
.LBB145_13:
	addi r16, r19, 2
	bge r16, r4, .LBB145_50
.LBB145_14:
	ldbu r19, r20+2
	bne r19, r13, .LBB145_16
	jal r0, .LBB145_50
.LBB145_15:
	add r18, r6, r0
.LBB145_16:
	add r17, r3, r16
	addi r20, r19, -67
	bltu r20, r15, .LBB145_18
.LBB145_17:
	addi r20, r19, -99
	bgeu r20, r15, .LBB145_30
.LBB145_18:
	add r19, r15, r0
	add r16, r19, r16
	ble r16, r4, .LBB145_21
	jal r0, .LBB145_50
.LBB145_19:
	add r18, r6, r0
.LBB145_20:
	add r19, r6, r0
	add r16, r19, r16
	bgt r16, r4, .LBB145_50
.LBB145_21:
	addi r20, r0, 1
	blt r18, r20, .LBB145_2
.LBB145_22:
	addi r20, r0, 256
	sub r20, r20, r19
	add r21, r0, r0
	jal r0, .LBB145_24
.LBB145_23:
	addi r21, r21, 1
	beq r21, r18, .LBB145_2
.LBB145_24:
	bge r1, r20, .LBB145_50
.LBB145_25:
	add r22, r17, r0
	add r23, r19, r0
	jal r0, .LBB145_27
.LBB145_26:
	addi r1, r24, 1
	add r24, r24, r5
	stb r24+0, r25
	addi r23, r23, -1
	addi r22, r22, 1
	beq r23, r0, .LBB145_23
.LBB145_27:
	add r24, r1, r0
	ldbu r25, r22+0
	addi r1, r25, -98
	andi r1, r1, 255
	addi r26, r0, 24
	bgtu r1, r26, .LBB145_26
.LBB145_28:
	lui r26, 4400
	addi r26, r26, 15
	srl r26, r26, r1
	andi r26, r26, 1
	beq r26, r0, .LBB145_26
.LBB145_29:
	lui r25, %hi(.Lswitch.table.pic_expand)
	addi r25, r25, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r25
	ldbu r25, r1+0
	jal r0, .LBB145_26
.LBB145_30:
	bne r19, r13, .LBB145_20
.LBB145_31:
	addi r18, r16, 1
	bge r18, r4, .LBB145_50
.LBB145_32:
	add r17, r3, r18
	ldbu r19, r17+0
	addi r17, r0, 62
	beq r19, r17, .LBB145_45
.LBB145_33:
	addi r18, r16, 2
	beq r18, r4, .LBB145_50
.LBB145_34:
	add r20, r3, r18
	ldbu r20, r20+0
	bne r20, r17, .LBB145_36
.LBB145_35:
	bne r19, r13, .LBB145_45
.LBB145_36:
	addi r18, r16, 3
	beq r18, r4, .LBB145_50
.LBB145_37:
	add r18, r9, r16
	add r19, r3, r16
	add r20, r0, r0
	jal r0, .LBB145_39
.LBB145_38:
	addi r20, r20, 1
	add r21, r18, r20
	beq r21, r0, .LBB145_50
.LBB145_39:
	add r21, r19, r20
	ldbu r22, r21+3
	bne r22, r17, .LBB145_38
.LBB145_40:
	add r22, r16, r20
	addi r23, r22, 2
	ble r23, r16, .LBB145_44
.LBB145_41:
	ldbu r23, r21+2
	andi r23, r23, 255
	bne r23, r13, .LBB145_44
.LBB145_42:
	addi r23, r0, -1
	beq r20, r23, .LBB145_38
.LBB145_43:
	ldbu r21, r21+1
	bne r21, r13, .LBB145_38
.LBB145_44:
	addi r18, r22, 3
.LBB145_45:
	sub r17, r1, r16
	add r17, r17, r18
	addi r17, r17, 1
	addi r19, r0, 255
	bgt r17, r19, .LBB145_50
.LBB145_46:
	bgt r16, r18, .LBB145_2
.LBB145_47:
	addi r17, r18, 1
	sub r18, r17, r16
	add r16, r3, r16
.LBB145_48:
	add r19, r1, r0
	ldbu r20, r16+0
	addi r1, r1, 1
	add r19, r19, r5
	stb r19+0, r20
	addi r18, r18, -1
	addi r16, r16, 1
	bne r18, r0, .LBB145_48
.LBB145_49:
	add r16, r17, r0
	jal r0, .LBB145_2
.LBB145_50:
	add r1, r7, r0
	jal r0, .LBB145_53
.LBB145_51:
	add r1, r0, r0
.LBB145_52:
	add r3, r1, r5
	stb r3+0, r0
.LBB145_53:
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
.Lfunc_end145:
	.size	pic_expand, .Lfunc_end145-pic_expand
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
	beq r8, r0, .LBB146_4
.LBB146_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB146_2:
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
	bgtu r10, r9, .LBB146_2
.LBB146_3:
	addi r6, r7, 1
	jal r0, .LBB146_5
.LBB146_4:
	addi r6, r0, 1
.LBB146_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB146_11
.LBB146_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB146_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB146_7
.LBB146_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB146_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB146_12
.LBB146_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB146_9
.LBB146_11:
	stw sp+16, r0
.LBB146_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB146_15
.LBB146_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB146_15
.LBB146_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB146_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end146:
	.size	pli_edit_dec, .Lfunc_end146-pli_edit_dec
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
	blt r1, r0, .LBB147_3
.LBB147_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB147_3
.LBB147_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB147_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end147:
	.size	pli_edit_dbl, .Lfunc_end147-pli_edit_dbl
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
	beq r1, r0, .LBB148_2
.LBB148_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB148_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB148_5
.LBB148_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB148_5
.LBB148_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB148_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end148:
	.size	pli_edit_char, .Lfunc_end148-pli_edit_char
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
	bne r1, r0, .LBB149_9
.LBB149_1:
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
	bne r1, r0, .LBB149_9
.LBB149_2:
	addi r3, r11, 202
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
	ble r1, r13, .LBB149_5
.LBB149_3:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB149_4:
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
	bgt r1, r13, .LBB149_4
.LBB149_5:
	ldw r1, r11+72
	bne r1, r0, .LBB149_9
.LBB149_6:
	lui r7, %hi(.L.str.51)
	addi r7, r7, %lo(.L.str.51)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB149_9
.LBB149_7:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB149_8:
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
	bgt r1, r13, .LBB149_8
.LBB149_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB149_13
.LBB149_10:
	lui r7, %hi(.L.str.52)
	addi r7, r7, %lo(.L.str.52)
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
	ble r1, r12, .LBB149_13
.LBB149_11:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB149_12:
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
	bgt r1, r12, .LBB149_12
.LBB149_13:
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
.Lfunc_end149:
	.size	pli_rec_begin, .Lfunc_end149-pli_rec_begin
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
	beq r1, r0, .LBB150_8
.LBB150_1:
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r12, r3, r0
	ldw r16, r3+176
	ldw r3, r3+188
	beq r3, r0, .LBB150_3
.LBB150_2:
	jal r31, free
	stw r12+188, r0
.LBB150_3:
	ldw r1, r12+80
	beq r15, r0, .LBB150_11
.LBB150_4:
	andi r1, r1, 256
	bne r1, r0, .LBB150_15
.LBB150_5:
	lui r7, %hi(.L.str.54)
	addi r7, r7, %lo(.L.str.54)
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
	ble r3, r11, .LBB150_38
.LBB150_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB150_7:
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
	bgt r3, r11, .LBB150_7
	jal r0, .LBB150_37
.LBB150_8:
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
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
	ble r3, r11, .LBB150_38
.LBB150_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB150_10:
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
	bgt r3, r11, .LBB150_10
	jal r0, .LBB150_37
.LBB150_11:
	andi r1, r1, 64
	bne r1, r0, .LBB150_31
.LBB150_12:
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
	ble r3, r11, .LBB150_38
.LBB150_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB150_14:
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
	bgt r3, r11, .LBB150_14
	jal r0, .LBB150_37
.LBB150_15:
	ldw r4, r16+4
	addi r3, r0, 1
	blt r4, r3, .LBB150_26
.LBB150_16:
	ldw r1, r16+0
	addi r6, r0, 32
	add r7, r0, r0
.LBB150_17:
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
	blt r9, r3, .LBB150_30
.LBB150_18:
	ldw r10, r10+0
	add lr, r0, r0
.LBB150_19:
	add r15, r6, r0
	bge lr, r8, .LBB150_22
.LBB150_20:
	add r15, r10, lr
	ldbu r15, r15+0
	add r16, r6, r0
	blt lr, r13, .LBB150_23
.LBB150_21:
	beq r15, r16, .LBB150_24
	jal r0, .LBB150_25
.LBB150_22:
	add r16, r6, r0
	bge lr, r13, .LBB150_21
.LBB150_23:
	add r16, r14, lr
	ldbu r16, r16+0
	bne r15, r16, .LBB150_25
.LBB150_24:
	addi lr, lr, 1
	bne r9, lr, .LBB150_19
	jal r0, .LBB150_30
.LBB150_25:
	sltu r8, r15, r16
	addi r9, r5, 1
	xor r9, r9, r7
	sub r8, r0, r8
	and r9, r9, r8
	xor r7, r7, r9
	xor r4, r4, r5
	and r4, r4, r8
	xor r4, r5, r4
	blt r7, r4, .LBB150_17
.LBB150_26:
	lui r15, %hi(onkey_s)
	stw r15+%lo(onkey_s), r14
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r13
	addi r3, r12, 204
	addi r6, r12, 88
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
	addi r4, r0, 51
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB150_29
.LBB150_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB150_28:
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
	bgt r1, r11, .LBB150_28
.LBB150_29:
	stw r15+%lo(onkey_s), r0
	addi r1, r0, -1
	jal r0, .LBB150_38
.LBB150_30:
	stw r12+180, r5
	jal r0, .LBB150_33
.LBB150_31:
	ldw r1, r12+180
	addi r5, r1, 1
	ldw r1, r16+4
	bge r5, r1, .LBB150_34
.LBB150_32:
	stw r12+180, r5
	ldw r1, r16+0
.LBB150_33:
	slli r3, r5, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB150_38
.LBB150_34:
	stw r12+180, r1
	addi r3, r12, 200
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
	ble r3, r11, .LBB150_38
.LBB150_35:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB150_36:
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
	bgt r3, r11, .LBB150_36
.LBB150_37:
	add r1, r13, r0
.LBB150_38:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end150:
	.size	pli_read, .Lfunc_end150-pli_read
                                        # -- End function
	.globl	pli_read_into                   # -- Begin function pli_read_into
	.p2align	2
	.type	pli_read_into,@function
pli_read_into:                          # @pli_read_into
# %bb.0:
	ldw r1, r3+176
	ldw r1, r1+0
	ldw r7, r3+180
	slli r7, r7, 4
	add r1, r1, r7
	ldw r7, r1+12
	bne r7, r5, .LBB151_2
.LBB151_1:
	ldw r1, r1+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB151_2:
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
	lui r7, %hi(.L.str.58)
	addi r7, r7, %lo(.L.str.58)
	lui r9, %hi(.L.str.57)
	addi r9, r9, %lo(.L.str.57)
	xor r9, r9, r7
	sub r5, r0, r5
	and r5, r9, r5
	xor r7, r7, r5
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r8
	lui r5, %hi(onkey_n)
	stw r5+%lo(onkey_n), r1
	addi r1, r3, 205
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
	ble r1, r11, .LBB151_5
.LBB151_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB151_4:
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
	bgt r1, r11, .LBB151_4
.LBB151_5:
	stw r12+%lo(onkey_s), r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end151:
	.size	pli_read_into, .Lfunc_end151-pli_read_into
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
	ldw r1, r3+176
	ldw r1, r1+0
	ldw r7, r3+180
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB152_5
.LBB152_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	addi r1, r3, 205
	addi r8, r3, 88
	lui r7, %hi(.L.str.59)
	addi r7, r7, %lo(.L.str.59)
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
	ble r1, r11, .LBB152_4
.LBB152_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB152_3:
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
	bgt r1, r11, .LBB152_3
.LBB152_4:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB152_6
.LBB152_5:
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
.LBB152_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end152:
	.size	pli_read_into_var, .Lfunc_end152-pli_read_into_var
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
	ldw r1, r3+176
	ldw r1, r1+0
	ldw r3, r3+180
	slli r3, r3, 4
	add r12, r1, r3
	ldw r1, r12+12
	addi r3, r1, 1
	jal r31, malloc
	stw r11+188, r1
	beq r1, r0, .LBB153_2
.LBB153_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+188
	jal r0, .LBB153_6
.LBB153_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.60)
	addi r7, r7, %lo(.L.str.60)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB153_5
.LBB153_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB153_4:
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
	bgt r1, r11, .LBB153_4
.LBB153_5:
	add r1, r0, r0
.LBB153_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end153:
	.size	pli_read_set, .Lfunc_end153-pli_read_set
                                        # -- End function
	.globl	pli_read_keyto                  # -- Begin function pli_read_keyto
	.p2align	2
	.type	pli_read_keyto,@function
pli_read_keyto:                         # @pli_read_keyto
# %bb.0:
	ldw r1, r3+176
	ldw r1, r1+0
	ldw r3, r3+180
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
.Lfunc_end154:
	.size	pli_read_keyto, .Lfunc_end154-pli_read_keyto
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
	ldw r16, r3+176
	ldw r3, r3+188
	beq r3, r0, .LBB155_2
.LBB155_1:
	jal r31, free
	stw r11+188, r0
.LBB155_2:
	ldw r3, r11+80
	andi r1, r3, 24
	beq r1, r0, .LBB155_16
.LBB155_3:
	addi r4, r0, 0
	sne r1, r18, r4
	andi r3, r3, 256
	seq r3, r3, r4
	xor r3, r1, r3
	beq r3, r0, .LBB155_19
.LBB155_4:
	ldw r4, r16+4
	addi r19, r0, 1
	beq r18, r0, .LBB155_26
.LBB155_5:
	blt r4, r19, .LBB155_27
.LBB155_6:
	ldw r1, r16+0
	addi r3, r0, 32
	add r18, r0, r0
.LBB155_7:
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
	blt r7, r19, .LBB155_22
.LBB155_8:
	ldw r8, r8+0
	add r9, r0, r0
.LBB155_9:
	add r10, r3, r0
	blt r9, r6, .LBB155_12
.LBB155_10:
	add lr, r3, r0
	blt r9, r15, .LBB155_13
.LBB155_11:
	beq r10, lr, .LBB155_14
	jal r0, .LBB155_15
.LBB155_12:
	add r10, r8, r9
	ldbu r10, r10+0
	add lr, r3, r0
	bge r9, r15, .LBB155_11
.LBB155_13:
	add lr, r17, r9
	ldbu lr, lr+0
	bne r10, lr, .LBB155_15
.LBB155_14:
	addi r9, r9, 1
	bne r7, r9, .LBB155_9
	jal r0, .LBB155_22
.LBB155_15:
	sltu r6, r10, lr
	addi r7, r5, 1
	xor r7, r7, r18
	sub r6, r0, r6
	and r7, r7, r6
	xor r18, r18, r7
	xor r4, r4, r5
	and r4, r4, r6
	xor r4, r5, r4
	blt r18, r4, .LBB155_7
	jal r0, .LBB155_28
.LBB155_16:
	lui r7, %hi(.L.str.61)
	addi r7, r7, %lo(.L.str.61)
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
	ble r1, r11, .LBB155_30
.LBB155_17:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB155_18:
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
	bgt r1, r11, .LBB155_18
	jal r0, .LBB155_30
.LBB155_19:
	lui r3, %hi(.L.str.63)
	addi r3, r3, %lo(.L.str.63)
	lui r4, %hi(.L.str.62)
	addi r4, r4, %lo(.L.str.62)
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
	ble r1, r11, .LBB155_30
.LBB155_20:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB155_21:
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
	bgt r1, r11, .LBB155_21
	jal r0, .LBB155_30
.LBB155_22:
	lui r13, %hi(onkey_s)
	stw r13+%lo(onkey_s), r17
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r15
	addi r3, r11, 204
	addi r6, r11, 88
	lui r7, %hi(.L.str.64)
	addi r7, r7, %lo(.L.str.64)
	addi r4, r0, 52
	add r5, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB155_25
.LBB155_23:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB155_24:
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
	bgt r1, r11, .LBB155_24
.LBB155_25:
	stw r13+%lo(onkey_s), r0
	jal r0, .LBB155_30
.LBB155_26:
	add r3, r16, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
	ldw r1, r16+4
	addi r18, r1, -1
	jal r0, .LBB155_29
.LBB155_27:
	add r18, r0, r0
.LBB155_28:
	add r3, r16, r0
	add r4, r18, r0
	add r5, r17, r0
	add r6, r15, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
.LBB155_29:
	stw r11+180, r18
	stw r11+184, r19
.LBB155_30:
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
.Lfunc_end155:
	.size	pli_write, .Lfunc_end155-pli_write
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
	bne r5, r3, .LBB156_3
.LBB156_1:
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
	beq r1, r0, .LBB156_8
.LBB156_2:
	ldw r5, r11+4
.LBB156_3:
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
	beq r15, r0, .LBB156_6
.LBB156_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB156_8
.LBB156_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB156_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB156_8
.LBB156_7:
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
.LBB156_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end156:
	.size	rec_add, .Lfunc_end156-rec_add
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
	bne r1, r0, .LBB157_4
.LBB157_1:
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
	ble r1, r11, .LBB157_32
.LBB157_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB157_3:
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
	bgt r1, r11, .LBB157_3
	jal r0, .LBB157_32
.LBB157_4:
	add r11, r5, r0
	beq r9, r0, .LBB157_20
.LBB157_5:
	ldw r1, r3+176
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB157_16
.LBB157_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB157_7:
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
	blt r15, r9, .LBB157_23
.LBB157_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB157_9:
	add r18, r12, r0
	blt r17, r14, .LBB157_12
.LBB157_10:
	add r19, r12, r0
	blt r17, r8, .LBB157_13
.LBB157_11:
	beq r18, r19, .LBB157_14
	jal r0, .LBB157_15
.LBB157_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB157_11
.LBB157_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB157_15
.LBB157_14:
	addi r17, r17, 1
	bne r15, r17, .LBB157_9
	jal r0, .LBB157_23
.LBB157_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB157_7
.LBB157_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	addi r1, r3, 204
	addi r6, r3, 88
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r10, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB157_19
.LBB157_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB157_18:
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
	bgt r1, r11, .LBB157_18
.LBB157_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB157_32
.LBB157_20:
	ldw r5, r3+180
	blt r5, r0, .LBB157_26
.LBB157_21:
	ldw r1, r3+176
	ldw r7, r1+4
	bge r5, r7, .LBB157_26
.LBB157_22:
	ldw r1, r1+0
.LBB157_23:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB157_29
.LBB157_24:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB157_33
.LBB157_25:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB157_31
.LBB157_26:
	lui r7, %hi(.L.str.66)
	addi r7, r7, %lo(.L.str.66)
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
	ble r1, r11, .LBB157_32
.LBB157_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB157_28:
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
	bgt r1, r11, .LBB157_28
	jal r0, .LBB157_32
.LBB157_29:
	ldw r4, r3+188
	beq r4, r0, .LBB157_31
.LBB157_30:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB157_31:
	addi r1, r0, 1
	stw r3+184, r1
.LBB157_32:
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
.LBB157_33:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end157:
	.size	pli_rewrite, .Lfunc_end157-pli_rewrite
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
	bne r1, r0, .LBB158_4
.LBB158_1:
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
	ble r1, r11, .LBB158_30
.LBB158_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB158_3:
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
	bgt r1, r11, .LBB158_3
	jal r0, .LBB158_30
.LBB158_4:
	ldw r11, r3+176
	beq r6, r0, .LBB158_21
.LBB158_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB158_16
.LBB158_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB158_7:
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
	blt r14, r6, .LBB158_20
.LBB158_8:
	add r15, r0, r0
.LBB158_9:
	add r16, r10, r0
	bge r15, r13, .LBB158_12
.LBB158_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB158_13
.LBB158_11:
	beq r16, r17, .LBB158_14
	jal r0, .LBB158_15
.LBB158_12:
	add r17, r10, r0
	bge r15, r5, .LBB158_11
.LBB158_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB158_15
.LBB158_14:
	addi r15, r15, 1
	bne r14, r15, .LBB158_9
	jal r0, .LBB158_20
.LBB158_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB158_7
.LBB158_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	addi r1, r3, 204
	addi r6, r3, 88
	lui r8, %hi(.L.str.55)
	addi r8, r8, %lo(.L.str.55)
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
	ble r1, r11, .LBB158_19
.LBB158_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB158_18:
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
	bgt r1, r11, .LBB158_18
.LBB158_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB158_30
.LBB158_20:
	add r13, r3, r0
	jal r0, .LBB158_24
.LBB158_21:
	ldw r12, r3+180
	blt r12, r0, .LBB158_27
.LBB158_22:
	ldw r1, r11+4
	bge r12, r1, .LBB158_27
.LBB158_23:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB158_24:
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
	ldw r1, r13+180
	blt r1, r12, .LBB158_26
.LBB158_25:
	addi r1, r1, -1
	stw r13+180, r1
.LBB158_26:
	addi r1, r0, 1
	stw r13+184, r1
	jal r0, .LBB158_30
.LBB158_27:
	lui r1, %hi(.L.str.68)
	addi r1, r1, %lo(.L.str.68)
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
	ble r1, r11, .LBB158_30
.LBB158_28:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB158_29:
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
	bgt r1, r11, .LBB158_29
.LBB158_30:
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
.Lfunc_end158:
	.size	pli_delete, .Lfunc_end158-pli_delete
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
	blt r5, r4, .LBB159_6
.LBB159_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB159_2:
	ldw r7, r4+-36
	beq r7, r6, .LBB159_4
.LBB159_3:
	addi r4, r4, -48
	addi r5, r5, -1
	bge r5, r6, .LBB159_2
	jal r0, .LBB159_6
.LBB159_4:
	ldw r5, r4+0
	beq r5, r0, .LBB159_6
.LBB159_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB159_7
.LBB159_6:
	add r4, r0, r0
.LBB159_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end159:
	.size	pli_onkey, .Lfunc_end159-pli_onkey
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
	bgtu r1, r3, .LBB160_3
.LBB160_1:
	lui r4, %hi(.L.str.75)
	addi r4, r4, %lo(.L.str.75)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB160_3
.LBB160_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB160_4
.LBB160_3:
	add r3, r12, r0
.LBB160_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB160_6
.LBB160_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.73)
	addi r4, r4, %lo(.L.str.73)
	lui r5, %hi(.L.str.74)
	addi r5, r5, %lo(.L.str.74)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB160_7
.LBB160_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.71)
	addi r5, r5, %lo(.L.str.71)
	lui r6, %hi(.L.str.72)
	addi r6, r6, %lo(.L.str.72)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.70)
	addi r5, r5, %lo(.L.str.70)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB160_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end160:
	.size	open_dataset, .Lfunc_end160-open_dataset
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
	beq r1, r0, .LBB161_18
.LBB161_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB161_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB161_17
.LBB161_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB161_6
.LBB161_4:
	add r17, r15, r0
.LBB161_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB161_6:
	beq r16, r18, .LBB161_10
.LBB161_7:
	beq r16, r23, .LBB161_10
.LBB161_8:
	addi r25, r24, 1
	blt r25, r14, .LBB161_4
.LBB161_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB161_5
	jal r0, .LBB161_16
.LBB161_10:
	beq r24, r0, .LBB161_12
.LBB161_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB161_13
	jal r0, .LBB161_15
.LBB161_12:
	add r8, r0, r0
.LBB161_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB161_13
.LBB161_14:
	add r8, r20, r0
.LBB161_15:
	ldw r3, r12+176
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB161_2
	jal r0, .LBB161_17
.LBB161_16:
	add r11, r0, r0
.LBB161_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB161_19
.LBB161_18:
	add r11, r0, r0
.LBB161_19:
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
.Lfunc_end161:
	.size	card_load, .Lfunc_end161-card_load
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
.LBB162_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB162_7
.LBB162_2:
	beq r16, r20, .LBB162_21
.LBB162_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_21
.LBB162_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_21
.LBB162_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_21
.LBB162_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB162_15
.LBB162_7:
	beq r16, r20, .LBB162_21
.LBB162_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_21
.LBB162_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB162_18
.LBB162_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB162_18
.LBB162_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_18
.LBB162_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_18
.LBB162_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_18
.LBB162_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB162_18
.LBB162_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB162_19
.LBB162_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB162_19
.LBB162_17:
	ldw r3, r12+176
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
	jal r0, .LBB162_1
.LBB162_18:
	add r16, r14, r0
	jal r0, .LBB162_20
.LBB162_19:
	add r3, r14, r0
	jal r31, free
.LBB162_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB162_21:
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
.Lfunc_end162:
	.size	rec_load, .Lfunc_end162-rec_load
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
	blt r14, r15, .LBB163_38
.LBB163_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB163_3
.LBB163_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB163_34
.LBB163_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB163_6
.LBB163_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB163_4
.LBB163_5:
	ldw r1, sp+124
	jal r0, .LBB163_7
.LBB163_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB163_15
.LBB163_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB163_12
.LBB163_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB163_11
.LBB163_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB163_8
.LBB163_10:
	addi r1, r3, 1
	jal r0, .LBB163_14
.LBB163_11:
	addi r1, r1, 1
	jal r0, .LBB163_15
.LBB163_12:
	add r1, r3, r0
	bne r3, r0, .LBB163_15
.LBB163_13:
	add r1, r0, r0
.LBB163_14:
	stw sp+120, r0
.LBB163_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB163_18
.LBB163_16:
	stw sp+28, r0
.LBB163_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB163_18:
	bne r1, r23, .LBB163_22
.LBB163_19:
	add r3, r24, r0
	blt r23, r15, .LBB163_24
.LBB163_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB163_23
.LBB163_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB163_20
	jal r0, .LBB163_24
.LBB163_22:
	bge r1, r23, .LBB163_24
	jal r0, .LBB163_2
.LBB163_23:
	bltu r4, r5, .LBB163_2
.LBB163_24:
	blt r1, r15, .LBB163_33
.LBB163_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB163_28
.LBB163_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB163_27:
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
	beq r1, r3, .LBB163_30
.LBB163_28:
	blt r3, r23, .LBB163_26
.LBB163_29:
	add r5, r0, r0
	jal r0, .LBB163_27
.LBB163_30:
	stw sp+32, r1
.LBB163_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB163_17
.LBB163_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB163_31
	jal r0, .LBB163_16
.LBB163_33:
	stw sp+32, r1
	bne r1, r0, .LBB163_17
	jal r0, .LBB163_16
.LBB163_34:
	ldw r14, r12+4
	blt r14, r15, .LBB163_38
.LBB163_35:
	addi r1, r12, 11
.LBB163_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB163_40
.LBB163_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB163_36
	jal r0, .LBB163_39
.LBB163_38:
	bne r14, r0, .LBB163_40
.LBB163_39:
	stw r12+0, r0
.LBB163_40:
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
.Lfunc_end163:
	.size	mag_divmod, .Lfunc_end163-mag_divmod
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
	blt r1, r3, .LBB164_2
.LBB164_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB164_2:
	addi r1, r0, 15
	blt r16, r1, .LBB164_8
.LBB164_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB164_4:
	ldw r1, r3+0
	beq r1, r0, .LBB164_8
.LBB164_5:
	addi r4, r1, 200
	addi r3, r1, 208
	bgtu r4, r16, .LBB164_4
.LBB164_6:
	bleu r3, r16, .LBB164_4
.LBB164_7:
	sub r4, r16, r4
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 88
	lui r4, %hi(.L.str.88)
	addi r4, r4, %lo(.L.str.88)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB164_13
	jal r0, .LBB164_14
.LBB164_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB164_11
.LBB164_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB164_11
.LBB164_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r0, .LBB164_12
.LBB164_11:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.91)
	addi r4, r4, %lo(.L.str.91)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.90)
	addi r4, r4, %lo(.L.str.90)
.LBB164_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB164_14
.LBB164_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	add r5, r11, r0
	jal r31, fprintf
.LBB164_14:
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
.Lfunc_end164:
	.size	comment, .Lfunc_end164-comment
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
	ble r5, r7, .LBB165_2
.LBB165_1:
	addi r1, r0, 1
	jal r0, .LBB165_3
.LBB165_2:
	addi r1, lr, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r8, r0, 0
	sne r1, r1, r8
.LBB165_3:
	addi r8, lr, 1040
	add r8, r3, r8
	ldw r8, r8+0
	beq r8, r0, .LBB165_113
.LBB165_4:
	addi r8, lr, 1024
	add r8, r3, r8
	ldw r14, r8+0
	addi r11, r0, 1
	blt r14, r11, .LBB165_120
.LBB165_5:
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
	jal r0, .LBB165_9
.LBB165_6:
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
.LBB165_7:
	addi r22, r22, 1
.LBB165_8:
	ldw r14, r8+0
	addi r20, r20, -1
	addi r16, r16, 136
	addi r17, r17, 136
	bge r23, r14, .LBB165_120
.LBB165_9:
	add r27, r23, r0
	mul lr, r23, r18
	add r26, r3, lr
	ldbu fp, r26+0
	addi r15, fp, -36
	addi r23, r23, 1
	bgtu r15, r19, .LBB165_48
.LBB165_10:
	slli lr, r15, 2
	lui r13, %hi(.LJTI165_0)
	addi r13, r13, %lo(.LJTI165_0)
	add r13, r13, lr
	ldw r13, r13+0
	jalr r0, r13, 0
.LBB165_11:
	add r25, r3, r0
	add r28, r14, r0
	add r13, r0, r0
.LBB165_12:
	ldbu r12, r25+0
	seq r12, r12, fp
	add r13, r13, r12
	addi r28, r28, -1
	addi r25, r25, 136
	bne r28, r0, .LBB165_12
.LBB165_13:
	addi r25, r0, 1
	bne r13, r25, .LBB165_18
.LBB165_14:
	addi r13, r0, 36
	addi lr, r0, 44
	bgt fp, lr, .LBB165_25
.LBB165_15:
	addi lr, r0, 40
	beq fp, lr, .LBB165_32
.LBB165_16:
	addi r12, r0, 43
	add lr, r13, r0
	bne fp, r12, .LBB165_33
.LBB165_17:
	ldw lr, sp+28
	jal r0, .LBB165_33
.LBB165_18:
	addi r12, r0, 47
	bgtu r15, r12, .LBB165_48
.LBB165_19:
	lui r12, %hi(.LJTI165_1)
	addi r12, r12, %lo(.LJTI165_1)
	add r12, r12, lr
	ldw r12, r12+0
	jalr r0, r12, 0
.LBB165_20:
	add r13, r27, r0
	add r28, r3, r0
	beq r27, r0, .LBB165_23
.LBB165_21:
	ldbu r12, r28+0
	beq r12, fp, .LBB165_34
.LBB165_22:
	addi r28, r28, 136
	addi r13, r13, -1
	bne r13, r0, .LBB165_21
.LBB165_23:
	addi r9, r22, 1
	add lr, r6, r22
	addi r12, r0, 32
	stb lr+0, r12
	add r22, r9, r0
	add r9, r25, r0
	add r21, fp, r0
	jal r0, .LBB165_8
.LBB165_24:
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
	jal r0, .LBB165_95
.LBB165_25:
	addi r12, r0, 45
	ldw lr, sp+36
	beq fp, r12, .LBB165_33
.LBB165_26:
	addi r12, r0, 83
	add lr, r13, r0
	bne fp, r12, .LBB165_33
.LBB165_27:
	ldw lr, sp+24
	jal r0, .LBB165_33
.LBB165_28:
	addi r26, r24, 1
	add r24, r4, r24
	beq r9, r0, .LBB165_80
.LBB165_29:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB165_80
.LBB165_30:
	slli r9, r9, 2
	lui lr, %hi(.LJTI165_5)
	addi lr, lr, %lo(.LJTI165_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB165_31:
	ldw r9, sp+32
	jal r0, .LBB165_79
.LBB165_32:
	ldw lr, sp+32
.LBB165_33:
	addi r12, r22, 1
	add r13, r6, r22
	stb r13+0, lr
	add r22, r12, r0
	jal r0, .LBB165_8
.LBB165_34:
	addi r12, r0, 50
	bgtu r15, r12, .LBB165_48
.LBB165_35:
	lui r12, %hi(.LJTI165_2)
	addi r12, r12, %lo(.LJTI165_2)
	add lr, r12, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB165_36:
	add r26, r4, r24
	ldbu lr, r26+0
	beq r9, r0, .LBB165_93
.LBB165_37:
	andi r9, lr, 255
	addi lr, r0, 48
	bne r9, lr, .LBB165_69
.LBB165_38:
	addi r9, r0, 1
	addi lr, r0, 32
	jal r0, .LBB165_94
.LBB165_39:
	bge r23, r14, .LBB165_59
.LBB165_40:
	add lr, r14, r20
	add r25, r16, r0
	add r15, r0, r0
.LBB165_41:
	ldbu r12, r25+0
	addi r13, r0, 62
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xor r15, r15, r12
	addi lr, lr, -1
	addi r25, r25, 136
	bne lr, r0, .LBB165_41
.LBB165_42:
	beq r15, r0, .LBB165_59
.LBB165_43:
	ldw r7, r26+132
	addi r21, r0, 60
	addi r9, r0, 1
	blt r7, r9, .LBB165_47
.LBB165_44:
	add r7, r6, r22
	add lr, r0, r0
.LBB165_45:
	add r12, r7, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r26+132
	blt lr, r12, .LBB165_45
.LBB165_46:
	add r22, r22, lr
.LBB165_47:
	add r7, r27, r0
	jal r0, .LBB165_8
.LBB165_48:
	addi lr, fp, -67
	andi lr, lr, 255
	addi r13, r0, 1
	bgtu lr, r13, .LBB165_65
.LBB165_49:
	add lr, r6, r22
	blt r5, r13, .LBB165_72
.LBB165_50:
	addi r12, r0, 32
	stb lr+0, r12
	jal r0, .LBB165_75
.LBB165_51:
	beq r9, r0, .LBB165_107
.LBB165_52:
	ldw r9, sp+20
	ldw r9, r9+0
	ble r9, r24, .LBB165_68
.LBB165_53:
	sub r9, r9, r24
	add lr, r4, r24
	add r15, r0, r0
.LBB165_54:
	ldbu r12, lr+0
	addi r13, r0, 48
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xori r15, r12, 1
	addi r9, r9, -1
	addi lr, lr, 1
	bne r9, r0, .LBB165_54
.LBB165_55:
	beq r15, r0, .LBB165_68
.LBB165_56:
	andi lr, r21, 255
	add r9, r0, r0
	addi lr, lr, -36
	addi r12, r0, 47
	bgtu lr, r12, .LBB165_108
.LBB165_57:
	slli lr, lr, 2
	lui r12, %hi(.LJTI165_3)
	addi r12, r12, %lo(.LJTI165_3)
	add lr, r12, lr
	ldw r12, lr+0
	add lr, r21, r0
	jalr r0, r12, 0
.LBB165_58:
	ldw lr, sp+32
	jal r0, .LBB165_106
.LBB165_59:
	ldw lr, r26+132
	addi r12, r0, 1
	blt lr, r12, .LBB165_8
.LBB165_60:
	add lr, r6, r22
	add r15, r0, r0
	jal r0, .LBB165_63
.LBB165_61:
	addi r13, r0, 32
.LBB165_62:
	add r12, lr, r15
	stb r12+0, r13
	addi r15, r15, 1
	ldw r12, r26+132
	bge r15, r12, .LBB165_67
.LBB165_63:
	bne r9, r0, .LBB165_61
.LBB165_64:
	add r12, r17, r15
	ldbu r13, r12+0
	jal r0, .LBB165_62
.LBB165_65:
	addi lr, r0, 41
	bne fp, lr, .LBB165_8
.LBB165_66:
	addi lr, r22, 1
	add r12, r6, r22
	ldw r13, sp+16
	stb r12+0, r13
	add r22, lr, r0
	jal r0, .LBB165_8
.LBB165_67:
	add r22, r22, r15
	jal r0, .LBB165_8
.LBB165_68:
	add r9, r11, r0
	jal r0, .LBB165_108
.LBB165_69:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB165_92
.LBB165_70:
	slli r9, r9, 2
	lui lr, %hi(.LJTI165_4)
	addi lr, lr, %lo(.LJTI165_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB165_71:
	ldw r9, sp+32
	jal r0, .LBB165_91
.LBB165_72:
	addi r13, r0, 67
	bne fp, r13, .LBB165_74
.LBB165_73:
	stb lr+0, r13
	addi r12, r0, 82
	jal r0, .LBB165_75
.LBB165_74:
	addi r12, r0, 68
	stb lr+0, r12
	addi r12, r0, 66
.LBB165_75:
	stb lr+1, r12
	addi r22, r22, 2
	jal r0, .LBB165_8
.LBB165_76:
	ldw r9, sp+28
	jal r0, .LBB165_79
.LBB165_77:
	ldw r9, sp+24
	jal r0, .LBB165_79
.LBB165_78:
	ldw r9, sp+36
.LBB165_79:
	add lr, r6, r22
	stb lr+-1, r9
.LBB165_80:
	ldbu r9, r24+0
	addi lr, r22, 1
	add r13, r6, r22
	stb r13+0, r9
	add r24, r26, r0
	add r22, lr, r0
	add r9, r0, r0
	jal r0, .LBB165_8
.LBB165_81:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	blt r9, r11, .LBB165_80
.LBB165_82:
	add r9, r6, r22
	add r13, r0, r0
.LBB165_83:
	add r14, r9, r13
	addi r15, r0, 32
	stb r14+0, r15
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB165_83
.LBB165_84:
	blt r14, r11, .LBB165_80
.LBB165_85:
	addi r13, lr, 1
	add r14, r0, r0
.LBB165_86:
	add r15, r13, r14
	ldbu r15, r15+0
	add r25, r9, r14
	stb r25+0, r15
	addi r14, r14, 1
	ldw r15, lr+132
	blt r14, r15, .LBB165_86
.LBB165_87:
	add r22, r22, r14
	jal r0, .LBB165_80
.LBB165_88:
	ldw r9, sp+28
	jal r0, .LBB165_91
.LBB165_89:
	ldw r9, sp+24
	jal r0, .LBB165_91
.LBB165_90:
	ldw r9, sp+36
.LBB165_91:
	add lr, r6, r22
	stb lr+-1, r9
.LBB165_92:
	ldbu lr, r26+0
.LBB165_93:
	add r9, r0, r0
.LBB165_94:
	add r12, r6, r22
	stb r12+0, lr
.LBB165_95:
	addi r24, r24, 1
	jal r0, .LBB165_7
.LBB165_96:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	addi r15, r0, 1
	blt r9, r15, .LBB165_92
.LBB165_97:
	add r9, r6, r22
	add r13, r0, r0
.LBB165_98:
	add r12, r9, r13
	addi r14, r0, 32
	stb r12+0, r14
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB165_98
.LBB165_99:
	blt r14, r15, .LBB165_92
.LBB165_100:
	addi r13, lr, 1
	add r14, r0, r0
.LBB165_101:
	add r12, r13, r14
	ldbu r12, r12+0
	add r15, r9, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, lr+132
	blt r14, r12, .LBB165_101
.LBB165_102:
	add r22, r22, r14
	jal r0, .LBB165_92
.LBB165_103:
	ldw lr, sp+28
	jal r0, .LBB165_106
.LBB165_104:
	ldw lr, sp+24
	jal r0, .LBB165_106
.LBB165_105:
	ldw lr, sp+36
.LBB165_106:
	add r9, r6, r22
	stb r9+-1, lr
.LBB165_107:
	add r9, r0, r0
.LBB165_108:
	andi lr, r21, 255
	sgtu r12, lr, r11
	sub r12, r0, r12
	xori lr, lr, 1
	and lr, lr, r12
	xori r21, lr, 1
	jal r0, .LBB165_8
.LBB165_109:
	mul r9, r7, r18
	add r9, r3, r9
	ldw lr, r9+132
	sub r22, r22, lr
	addi r12, r0, 1
	blt lr, r12, .LBB165_107
.LBB165_110:
	addi lr, r9, 1
	add r13, r6, r22
	add r14, r0, r0
.LBB165_111:
	add r12, lr, r14
	ldbu r12, r12+0
	add r15, r13, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, r9+132
	blt r14, r12, .LBB165_111
.LBB165_112:
	add r22, r22, r14
	jal r0, .LBB165_107
.LBB165_113:
	addi r8, lr, 1028
	add r8, r3, r8
	ldw r9, r8+0
	addi r8, r0, 1
	blt r9, r8, .LBB165_117
.LBB165_114:
	addi r10, r0, 48
	add r12, r4, r0
	add r11, r8, r0
.LBB165_115:
	ldbu r13, r12+0
	seq r13, r13, r10
	sub r13, r0, r13
	and r11, r11, r13
	addi r9, r9, -1
	addi r12, r12, 1
	bne r9, r0, .LBB165_115
.LBB165_116:
	beq r11, r0, .LBB165_4
.LBB165_117:
	addi r4, lr, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r8, .LBB165_120
.LBB165_118:
	addi r5, lr, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB165_119:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB165_119
.LBB165_120:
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
.Lfunc_end165:
	.size	pic_edit, .Lfunc_end165-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI165_0,@object
.LJTI165_0:
	.word	.LBB165_11
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_11
	.word	.LBB165_48
	.word	.LBB165_24
	.word	.LBB165_11
	.word	.LBB165_6
	.word	.LBB165_11
	.word	.LBB165_6
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_28
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_39
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_11
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_51
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_24
	.size	.LJTI165_0, 220
	.type	.LJTI165_1,@object
.LJTI165_1:
	.word	.LBB165_20
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_20
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_20
	.word	.LBB165_6
	.word	.LBB165_20
	.word	.LBB165_6
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_39
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_20
	.size	.LJTI165_1, 192
	.type	.LJTI165_2,@object
.LJTI165_2:
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_6
	.word	.LBB165_36
	.word	.LBB165_6
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_39
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_6
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_36
	.word	.LBB165_48
	.word	.LBB165_48
	.word	.LBB165_51
	.size	.LJTI165_2, 204
	.type	.LJTI165_3,@object
.LJTI165_3:
	.word	.LBB165_106
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_58
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_103
	.word	.LBB165_108
	.word	.LBB165_105
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_109
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_108
	.word	.LBB165_104
	.size	.LJTI165_3, 192
	.type	.LJTI165_4,@object
.LJTI165_4:
	.word	.LBB165_91
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_71
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_88
	.word	.LBB165_92
	.word	.LBB165_90
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_96
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_92
	.word	.LBB165_89
	.size	.LJTI165_4, 192
	.type	.LJTI165_5,@object
.LJTI165_5:
	.word	.LBB165_79
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_31
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_76
	.word	.LBB165_80
	.word	.LBB165_78
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_81
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_80
	.word	.LBB165_77
	.size	.LJTI165_5, 192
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
	.size	pli_sysprint, 212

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

	.type	gd_field,@object                # @gd_field
	.local	gd_field
	.comm	gd_field,4,4
	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"GET STRING DATA: a name not in the data list"
	.size	.L.str.8, 45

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
	.comm	sfile_in,212,4
	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.9, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,212,4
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
	.zero	212
	.size	pli_sysin, 212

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
	.asciz	"the area is full"
	.size	.L.str.37, 17

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.38, 41

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"the target area is too small"
	.size	.L.str.39, 29

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.40, 54

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.41, 44

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"pli: no storage\n"
	.size	.L.str.42, 17

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.43, 31

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.44, 66

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.45, 37

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.46, 45

	.type	pli_ein.vb,@object              # @pli_ein.vb
	.local	pli_ein.vb
	.comm	pli_ein.vb,4,4
	.type	pli_ein.vcap,@object            # @pli_ein.vcap
	.local	pli_ein.vcap
	.comm	pli_ein.vcap,4,4
	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"the L format is for a file"
	.size	.L.str.47, 27

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"an input format item needs its width"
	.size	.L.str.48, 37

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.49, 35

	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.50, 50

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.51, 41

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.52, 49

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.53, 46

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.54, 29

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"no record has the key"
	.size	.L.str.55, 22

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.56, 34

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.57, 40

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"the record is larger than the variable"
	.size	.L.str.58, 39

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.59, 55

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"no storage for READ SET"
	.size	.L.str.60, 24

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.61, 46

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.62, 28

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.63, 36

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"a record has the key already"
	.size	.L.str.64, 29

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.65, 38

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"REWRITE without a record read"
	.size	.L.str.66, 30

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.67, 37

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"DELETE without a record read"
	.size	.L.str.68, 29

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.69, 31

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"rb"
	.size	.L.str.70, 3

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"r+b"
	.size	.L.str.71, 4

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"wb"
	.size	.L.str.72, 3

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"r"
	.size	.L.str.73, 2

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"w"
	.size	.L.str.74, 2

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"DD_"
	.size	.L.str.75, 4

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.76, 35

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.77, 42

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.78, 41

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.79, 33

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.80, 17

	.type	gd_fcap,@object                 # @gd_fcap
	.local	gd_fcap
	.comm	gd_fcap,4,4
	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"pli: no storage for GET DATA\n"
	.size	.L.str.81, 30

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.82, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.83, 30

	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.84, 30

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"SNAP"
	.size	.L.str.85, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.86, 43

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"ON-unit returned normally"
	.size	.L.str.87, 26

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.88, 38

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.93
	.word	.L.str.94
	.word	.L.str.95
	.word	.L.str.96
	.word	.L.str.97
	.word	.L.str.98
	.word	.L.str.99
	.word	.L.str.100
	.size	io_names, 32

	.type	.L.str.89,@object               # @.str.89
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.89:
	.asciz	": %s"
	.size	.L.str.89, 5

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.90, 45

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"?"
	.size	.L.str.91, 2

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.92, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.91
	.word	.L.str.101
	.word	.L.str.102
	.word	.L.str.103
	.word	.L.str.104
	.word	.L.str.105
	.word	.L.str.106
	.word	.L.str.107
	.word	.L.str.108
	.word	.L.str.109
	.word	.L.str.110
	.word	.L.str.91
	.word	.L.str.111
	.word	.L.str.112
	.word	.L.str.113
	.size	cond_names, 60

	.type	.L.str.93,@object               # @.str.93
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.93:
	.asciz	"ENDFILE"
	.size	.L.str.93, 8

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"ENDPAGE"
	.size	.L.str.94, 8

	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.95, 14

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"TRANSMIT"
	.size	.L.str.96, 9

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"KEY"
	.size	.L.str.97, 4

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"RECORD"
	.size	.L.str.98, 7

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"BEGINPAGE"
	.size	.L.str.99, 10

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"NAME"
	.size	.L.str.100, 5

	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"CONVERSION"
	.size	.L.str.101, 11

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.102, 14

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"OVERFLOW"
	.size	.L.str.103, 9

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"SIZE"
	.size	.L.str.104, 5

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"UNDERFLOW"
	.size	.L.str.105, 10

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"ZERODIVIDE"
	.size	.L.str.106, 11

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"AREA"
	.size	.L.str.107, 5

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"ERROR"
	.size	.L.str.108, 6

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"FINISH"
	.size	.L.str.109, 7

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"STORAGE"
	.size	.L.str.110, 8

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"SUBSCRIPTRANGE"
	.size	.L.str.111, 15

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"STRINGRANGE"
	.size	.L.str.112, 12

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"STRINGSIZE"
	.size	.L.str.113, 11

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"condition raised"
	.size	.L.str.114, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"a character string that is not a number"
	.size	.L.str.115, 40

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.116, 60

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"%.17e"
	.size	.L.str.117, 6

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"0"
	.size	.L.str.118, 2

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.119, 39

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
