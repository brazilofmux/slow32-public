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
	addi r4, r0, 248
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
	ldw r5, r5+244
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+244, r4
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
	addi r3, r11, 238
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
	lui r4, %hi(.L.str.113)
	addi r4, r4, %lo(.L.str.113)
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
	beq r1, r0, .LBB5_34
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
	ldbu r1, r3+80
	andi r1, r1, 2
	beq r1, r0, .LBB5_24
.LBB5_2:
	ldw r12, r11+200
	beq r12, r0, .LBB5_4
.LBB5_3:
	ldw r13, r11+212
	stw r11+200, r0
	stw r11+212, r0
	ldw r1, r11+204
	add r4, r12, r1
	ldw r5, r11+208
	ldw r7, r11+216
	ldw r8, r11+220
	ldw r9, r11+224
	add r3, r11, r0
	add r6, r13, r0
	jal r31, rec_put
	add r3, r12, r0
	jal r31, free
	add r3, r13, r0
	jal r31, free
.LBB5_4:
	ldw r1, r11+192
	beq r1, r0, .LBB5_19
.LBB5_5:
	ldw r12, r11+84
	beq r12, r0, .LBB5_19
.LBB5_6:
	ldw r14, r11+184
	beq r14, r0, .LBB5_19
.LBB5_7:
	ldbu r1, r11+80
	andi r1, r1, 16
	beq r1, r0, .LBB5_13
.LBB5_8:
	add r3, r12, r0
	jal r31, fclose
	ldw r12, r11+120
	add r3, r12, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB5_11
.LBB5_9:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB5_11
.LBB5_10:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB5_12
.LBB5_11:
	add r3, r12, r0
.LBB5_12:
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fopen
	add r12, r1, r0
	stw r11+84, r1
	beq r1, r0, .LBB5_18
.LBB5_13:
	ldw r1, r14+4
	addi r3, r0, 1
	blt r1, r3, .LBB5_19
.LBB5_14:
	addi r13, r0, 1
	add r15, r0, r0
	add r16, r0, r0
	jal r0, .LBB5_16
.LBB5_15:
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
	bge r16, r1, .LBB5_19
.LBB5_16:
	ldbu r1, r11+81
	andi r1, r1, 1
	beq r1, r0, .LBB5_15
.LBB5_17:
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
	jal r0, .LBB5_15
.LBB5_18:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.116)
	addi r7, r7, %lo(.L.str.116)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB5_19:
	ldw r1, r11+184
	beq r1, r0, .LBB5_24
.LBB5_20:
	ldw r3, r1+4
	addi r4, r0, 1
	blt r3, r4, .LBB5_23
.LBB5_21:
	add r12, r0, r0
	add r13, r0, r0
.LBB5_22:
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
	blt r13, r3, .LBB5_22
.LBB5_23:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+184
	jal r31, free
	stw r11+184, r0
.LBB5_24:
	ldw r1, r11+80
	andi r1, r1, 9
	addi r3, r0, 9
	bne r1, r3, .LBB5_27
.LBB5_25:
	ldw r1, r11+0
	addi r3, r0, 1
	blt r1, r3, .LBB5_27
.LBB5_26:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB5_27:
	ldw r3, r11+84
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r3, r0, .LBB5_31
.LBB5_28:
	beq r3, r1, .LBB5_31
.LBB5_29:
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	beq r3, r4, .LBB5_31
.LBB5_30:
	jal r31, fclose
	jal r0, .LBB5_33
.LBB5_31:
	bne r3, r1, .LBB5_33
.LBB5_32:
	add r3, r1, r0
	jal r31, fflush
.LBB5_33:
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
.LBB5_34:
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
	addi r3, r13, 238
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
	lui r7, %hi(.L.str.94)
	addi r7, r7, %lo(.L.str.94)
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
	lui r3, %hi(.L.str.117)
	addi r3, r3, %lo(.L.str.117)
	lui r5, %hi(.L.str.118)
	addi r5, r5, %lo(.L.str.118)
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
	lui r4, %hi(.L.str.124)
	addi r4, r4, %lo(.L.str.124)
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
	addi r1, r3, 236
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
	lui r4, %hi(.L.str.121)
	addi r4, r4, %lo(.L.str.121)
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
	lui r7, %hi(.L.str.120)
	addi r7, r7, %lo(.L.str.120)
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
	lui r16, %hi(.L.str.123)
	addi r16, r16, %lo(.L.str.123)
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
	lui r7, %hi(.L.str.122)
	addi r7, r7, %lo(.L.str.122)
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
	addi r3, r11, 243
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
	lui r4, %hi(.L.str.124)
	addi r4, r4, %lo(.L.str.124)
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
	lui r4, %hi(.L.str.121)
	addi r4, r4, %lo(.L.str.121)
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
	lui r4, %hi(.L.str.124)
	addi r4, r4, %lo(.L.str.124)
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
	addi r5, r0, 248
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
	addi r5, r0, 248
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
	addi r3, r11, 237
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
	lui r7, %hi(.L.str.125)
	addi r7, r7, %lo(.L.str.125)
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
	lui r7, %hi(.L.str.125)
	addi r7, r7, %lo(.L.str.125)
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
	addi r3, r11, 237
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
	addi r13, r11, 237
	addi r14, r11, 88
	addi r15, r11, 242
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
	srai r1, r5, 31
	xor r4, r4, r1
	sltu r8, r4, r1
	xor r9, r5, r1
	sub r9, r9, r1
	sub lr, r9, r8
	sub r13, r4, r1
	lui r4, 838861
	addi r1, r4, -819
	addi r11, r0, -4
	addi r12, r4, -820
	addi r8, sp, 36
	addi r10, r0, 9
	addi r9, r0, 0
	add r4, r0, r0
.LBB44_1:
	add r14, r4, r0
	srli r4, r13, 1
	slli r15, lr, 31
	or  r4, r4, r15
	srli r15, lr, 1
	add r16, r4, r15
	sltu r17, r16, r4
	add r16, r16, r17
	mulhu r17, r16, r1
	and r18, r17, r11
	srli r17, r17, 2
	add r17, r18, r17
	sub r16, r16, r17
	sub r17, r4, r16
	mul r18, r17, r12
	mulhu r19, r17, r1
	add r18, r19, r18
	sltu r4, r4, r16
	sub r4, r15, r4
	mul r4, r4, r1
	add r15, r18, r4
	mul r16, r17, r1
	slli r4, r17, 1
	sub r4, r13, r4
	ori  r17, r4, 48
	addi r4, r14, 1
	add r14, r8, r14
	stb r14+0, r17
	sgtu r13, r13, r10
	sne r14, lr, r9
	xor r13, r13, r14
	seq lr, lr, r9
	and lr, r13, lr
	xor r14, r14, lr
	add r13, r16, r0
	add lr, r15, r0
	bne r14, r0, .LBB44_1
.LBB44_2:
	blt r7, r0, .LBB44_15
.LBB44_3:
	bgt r7, r6, .LBB44_15
.LBB44_4:
	addi r9, r4, -1
	bge r9, r7, .LBB44_8
.LBB44_5:
	add r10, r8, r4
	addi r1, r7, 1
	sub r4, r7, r4
	addi r4, r4, 1
	addi lr, r0, 48
.LBB44_6:
	stb r10+0, lr
	addi r4, r4, -1
	addi r10, r10, 1
	bne r4, r0, .LBB44_6
.LBB44_7:
	add r4, r1, r0
.LBB44_8:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB44_11
.LBB44_9:
	addi r10, r0, 32
	add lr, r3, r0
	add r11, r1, r0
.LBB44_10:
	stb lr+0, r10
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB44_10
.LBB44_11:
	beq r7, r0, .LBB44_27
.LBB44_12:
	addi r10, r3, 2
	add lr, r7, r0
.LBB44_13:
	ldbu r11, r8+0
	add r12, r10, r6
	stb r12+0, r11
	addi r6, r6, -1
	addi lr, lr, -1
	addi r8, r8, 1
	bne lr, r0, .LBB44_13
.LBB44_14:
	addi r8, r6, 1
	add r6, r3, r6
	addi r10, r0, 46
	stb r6+2, r10
	blt r7, r4, .LBB44_28
	jal r0, .LBB44_30
.LBB44_15:
	srai r8, r7, 31
	xor lr, r7, r8
	sub r13, lr, r8
	add lr, r3, r6
	addi r8, r0, 10
	addi r12, sp, 28
	add r11, r0, r0
.LBB44_16:
	add r14, r13, r0
	add r15, r11, r0
	mulhu r11, r13, r1
	srli r13, r11, 3
	mul r11, r13, r8
	sub r11, r14, r11
	ori  r16, r11, 48
	addi r11, r15, 1
	add r15, r12, r15
	stb r15+0, r16
	bgtu r14, r10, .LBB44_16
.LBB44_17:
	add r1, r6, r11
	addi r1, r1, 3
	addi r8, r0, 1
	blt r1, r8, .LBB44_20
.LBB44_18:
	addi r10, r0, 32
	add r13, r0, r0
.LBB44_19:
	add r14, r3, r13
	stb r14+0, r10
	addi r13, r13, 1
	bne r1, r13, .LBB44_19
.LBB44_20:
	addi r10, r11, -1
	addi r3, r0, -1
.LBB44_21:
	ldbu r13, r12+0
	add r14, lr, r11
	stb r14+2, r13
	addi r11, r11, -1
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r3, .LBB44_21
.LBB44_22:
	slt r7, r7, r9
	sub r7, r0, r7
	andi r7, r7, 6
	xori r9, r7, 45
	add r7, lr, r11
	stb r7+2, r9
	addi r9, r0, 70
	stb r7+1, r9
	add r6, r6, r11
	addi r6, r6, 1
	addi r9, sp, 36
	add r10, r0, r0
.LBB44_23:
	add lr, r9, r10
	ldbu lr, lr+0
	stb r7+0, lr
	addi r10, r10, 1
	addi r6, r6, -1
	addi r7, r7, -1
	bne r4, r10, .LBB44_23
.LBB44_24:
	bgt r5, r3, .LBB44_33
.LBB44_25:
	blt r6, r8, .LBB44_33
.LBB44_26:
	addi r3, r0, 45
	stb r7+0, r3
	jal r0, .LBB44_33
.LBB44_27:
	addi r8, r6, 2
	bge r7, r4, .LBB44_30
.LBB44_28:
	xor r4, r7, r9
	sgt r6, r7, r9
	sub r6, r0, r6
	and r4, r4, r6
	xor r4, r9, r4
	sub r4, r4, r7
	addi r4, r4, 1
	addi r6, sp, 36
	add r6, r6, r7
.LBB44_29:
	add r7, r8, r0
	ldbu r9, r6+0
	addi r8, r8, -1
	add r7, r3, r7
	stb r7+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	bne r4, r0, .LBB44_29
.LBB44_30:
	addi r4, r0, -1
	bgt r5, r4, .LBB44_33
.LBB44_31:
	blt r8, r0, .LBB44_33
.LBB44_32:
	add r3, r3, r8
	addi r4, r0, 45
	stb r3+0, r4
.LBB44_33:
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
	slli r1, r7, 16
	srai r15, r1, 24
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
	slli r3, r9, 16
	srai r3, r3, 24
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
	slli r1, r11, 16
	srai r16, r1, 24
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
	slli r1, r11, 16
	srai r4, r1, 24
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
	slli r1, r4, 16
	srai r4, r1, 24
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
	slli r1, r4, 16
	srai r1, r1, 24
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
	slli r6, r6, 16
	srai r6, r6, 24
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
	slli r4, r4, 16
	srai r4, r4, 24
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
	add r14, r6, r0
	add r13, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r3, sp, 52
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	srai r1, r13, 31
	xor r3, r13, r1
	sub r1, r3, r1
	addi r7, r0, -1
	ble r14, r7, .LBB53_13
.LBB53_1:
	addi r3, r0, 31
	sgtu r3, r14, r3
	sub r3, r0, r3
	beq r14, r0, .LBB53_6
.LBB53_2:
	sll r6, r7, r14
	xori r4, r14, 31
	lui r5, 524288
	addi r5, r5, -1
	srl r5, r5, r4
	or  r8, r6, r5
	addi r5, r14, -32
	sll r9, r7, r5
	xor r9, r9, r8
	and r9, r9, r3
	xor r8, r8, r9
	and r9, r6, r3
	xor r9, r6, r9
	xor r6, r8, r7
	xor r7, r9, r7
	addi r8, sp, 20
	addi r9, r0, 10
	add r10, r14, r0
	add lr, r1, r0
	add r15, r0, r0
.LBB53_3:
	and r15, r15, r6
	and lr, lr, r7
	mulhu r16, lr, r9
	mul r15, r15, r9
	add r15, r16, r15
	mul lr, lr, r9
	srl r16, r15, r5
	slli r17, r15, 1
	sll r17, r17, r4
	srl r18, lr, r14
	or  r17, r18, r17
	xor r16, r16, r17
	and r16, r16, r3
	xor r16, r17, r16
	stb r8+0, r16
	addi r10, r10, -1
	addi r8, r8, 1
	bne r10, r0, .LBB53_3
.LBB53_4:
	addi r4, sp, 52
	addi r4, r4, 12
	addi r5, sp, 20
	addi r5, r5, -1
	addi r6, r0, 1
	add r7, r14, r0
.LBB53_5:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r5, r8
	ldbu r9, r9+0
	ldw r10, sp+56
	addi lr, r10, 1
	stw sp+56, lr
	add r10, r4, r10
	stb r10+0, r9
	bgtu r8, r6, .LBB53_5
.LBB53_6:
	srl r1, r1, r14
	and r3, r1, r3
	xor r1, r1, r3
	beq r1, r0, .LBB53_9
.LBB53_7:
	addi r3, sp, 52
	addi r3, r3, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB53_8:
	add r7, r1, r0
	mulhu r1, r1, r4
	srli r1, r1, 3
	mul r8, r1, r5
	sub r8, r7, r8
	ldw r9, sp+56
	addi r10, r9, 1
	stw sp+56, r10
	add r9, r3, r9
	stb r9+0, r8
	bgtu r7, r6, .LBB53_8
.LBB53_9:
	stw sp+60, r14
	srli r1, r13, 31
	stw sp+52, r1
	ldw r3, sp+56
	addi r1, r0, 1
	blt r3, r1, .LBB53_20
.LBB53_10:
	addi r4, sp, 52
	addi r4, r4, 11
.LBB53_11:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB53_22
.LBB53_12:
	addi r3, r5, -1
	stw sp+56, r3
	bgtu r5, r1, .LBB53_11
	jal r0, .LBB53_21
.LBB53_13:
	sub r4, r0, r14
	addi r3, r0, 31
	sgtu r3, r4, r3
	sub r5, r0, r3
	sll r3, r1, r4
	and r6, r3, r5
	xor r3, r3, r6
	addi r6, r0, -32
	sub r6, r6, r14
	sll r6, r1, r6
	srli r1, r1, 1
	xori r4, r4, 31
	srl r1, r1, r4
	xor r4, r6, r1
	and r4, r4, r5
	xor r1, r1, r4
	or  r4, r3, r1
	beq r4, r0, .LBB53_16
.LBB53_14:
	addi r4, sp, 52
	addi r4, r4, 12
	lui r7, 838861
	addi r5, r7, -819
	addi r6, r0, -4
	addi r7, r7, -820
	addi r8, r0, 9
	addi r9, r0, 0
.LBB53_15:
	srli r10, r3, 1
	slli lr, r1, 31
	or  r10, r10, lr
	srli lr, r1, 1
	add r14, r10, lr
	sltu r15, r14, r10
	add r14, r14, r15
	mulhu r15, r14, r5
	and r16, r15, r6
	srli r15, r15, 2
	add r15, r16, r15
	sub r14, r14, r15
	sub r15, r10, r14
	mul r16, r15, r7
	mulhu r17, r15, r5
	add r16, r17, r16
	sltu r10, r10, r14
	sub r10, lr, r10
	mul r10, r10, r5
	add r10, r16, r10
	mul lr, r15, r5
	slli r14, r15, 1
	sub r14, r3, r14
	ldw r15, sp+56
	addi r16, r15, 1
	stw sp+56, r16
	add r15, r4, r15
	stb r15+0, r14
	sgtu r3, r3, r8
	sne r14, r1, r9
	xor r3, r3, r14
	seq r1, r1, r9
	and r1, r3, r1
	xor r14, r14, r1
	add r3, lr, r0
	add r1, r10, r0
	bne r14, r0, .LBB53_15
.LBB53_16:
	stw sp+60, r0
	srli r1, r13, 31
	stw sp+52, r1
	ldw r3, sp+56
	addi r1, r0, 1
	blt r3, r1, .LBB53_20
.LBB53_17:
	addi r4, sp, 52
	addi r4, r4, 11
.LBB53_18:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB53_22
.LBB53_19:
	addi r3, r5, -1
	stw sp+56, r3
	bgtu r5, r1, .LBB53_18
	jal r0, .LBB53_21
.LBB53_20:
	bne r3, r0, .LBB53_22
.LBB53_21:
	stw sp+52, r0
.LBB53_22:
	addi r5, sp, 52
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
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
	add r11, r5, r0
	andi r5, r4, 255
	srli r6, r5, 1
	slli r1, r4, 16
	srai r1, r1, 24
	stw sp+24, r1
	add r4, r3, r6
	ldbu r7, r4+0
	andi r4, r7, 15
	addi r8, r0, 13
	seq r8, r4, r8
	addi r9, r0, 11
	seq r4, r4, r9
	or  r4, r8, r4
	stw sp+16, r4
	addi r4, sp, 16
	srli r7, r7, 4
	stb sp+28, r7
	beq r6, r0, .LBB54_4
.LBB54_1:
	addi r3, r3, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB54_2:
	add r9, r6, r0
	addi r6, r6, -1
	add r10, r3, r9
	ldbu r10, r10+0
	andi lr, r10, 15
	addi r12, sp, 16
	add r12, r12, r7
	stb r12+13, lr
	srli r10, r10, 4
	stb r12+14, r10
	addi r7, r7, 2
	bgtu r9, r8, .LBB54_2
.LBB54_3:
	addi r3, r7, 1
	jal r0, .LBB54_5
.LBB54_4:
	addi r3, r0, 1
.LBB54_5:
	xor r6, r3, r5
	slt r3, r3, r5
	sub r3, r0, r3
	and r3, r6, r3
	xor r3, r5, r3
	stw sp+20, r3
	beq r5, r0, .LBB54_11
.LBB54_6:
	addi r4, r4, 12
	addi r5, r0, 9
	add r6, r3, r0
.LBB54_7:
	ldbu r7, r4+0
	sgtu r8, r7, r5
	sub r8, r0, r8
	and r8, r7, r8
	xor r7, r7, r8
	stb r4+0, r7
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB54_7
.LBB54_8:
	addi r4, sp, 16
	addi r4, r4, 11
	addi r5, r0, 1
.LBB54_9:
	add r6, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB54_21
.LBB54_10:
	addi r3, r6, -1
	stw sp+20, r3
	bgtu r6, r5, .LBB54_9
.LBB54_11:
	stw sp+16, r0
	addi r4, r0, -1
	ble r1, r4, .LBB54_22
.LBB54_12:
	ble r3, r1, .LBB54_23
.LBB54_13:
	addi r4, sp, 16
	addi r6, r4, 11
	addi r7, r0, 10
	add r8, r3, r0
	add r5, r0, r0
	add r4, r0, r0
.LBB54_14:
	addi r9, r8, -1
	mul r10, r5, r7
	mulhu r5, r5, r7
	mul r4, r4, r7
	add r8, r6, r8
	ldbu r8, r8+0
	add r4, r5, r4
	add r5, r10, r8
	sltu r8, r5, r10
	add r4, r4, r8
	add r8, r9, r0
	bgt r9, r1, .LBB54_14
.LBB54_15:
	addi r10, r0, 1
	blt r1, r10, .LBB54_24
.LBB54_16:
	addi r6, sp, 16
	addi lr, r6, 11
	addi r12, r0, 1
	addi r13, r0, 10
	add r6, r12, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r0, .LBB54_19
.LBB54_17:
	add r1, lr, r14
	ldbu r1, r1+0
.LBB54_18:
	mulhu r15, r8, r13
	mul r9, r9, r13
	add r9, r15, r9
	mul r15, r8, r13
	add r8, r15, r1
	sltu r1, r8, r15
	add r9, r9, r1
	mulhu r1, r6, r13
	mul r7, r7, r13
	add r7, r1, r7
	mul r6, r6, r13
	addi r1, r14, -1
	bleu r14, r12, .LBB54_25
.LBB54_19:
	add r14, r1, r0
	ble r1, r3, .LBB54_17
.LBB54_20:
	add r1, r0, r0
	jal r0, .LBB54_18
.LBB54_21:
	add r3, r6, r0
	addi r4, r0, -1
	bgt r1, r4, .LBB54_12
.LBB54_22:
	addi r3, sp, 16
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+20
	ldw r1, sp+24
	bgt r3, r1, .LBB54_13
.LBB54_23:
	add r5, r0, r0
	add r4, r0, r0
	addi r10, r0, 1
	bge r1, r10, .LBB54_16
.LBB54_24:
	add r8, r0, r0
	add r9, r0, r0
	add r6, r10, r0
	add r7, r0, r0
.LBB54_25:
	blt r11, r10, .LBB54_28
.LBB54_26:
	add r1, r11, r0
.LBB54_27:
	srli r3, r8, 31
	slli r9, r9, 1
	or  r3, r9, r3
	slli r8, r8, 1
	srli r9, r5, 31
	slli r4, r4, 1
	or  r4, r4, r9
	slli r5, r5, 1
	sgeu r9, r8, r6
	sgeu r10, r3, r7
	xor r9, r9, r10
	seq lr, r3, r7
	and r9, r9, lr
	xor r9, r10, r9
	or  r5, r5, r9
	sub r9, r0, r9
	and r10, r7, r9
	and lr, r6, r9
	sltu r9, r8, lr
	sub r3, r3, r10
	sub r9, r3, r9
	sub r8, r8, lr
	addi r1, r1, -1
	bne r1, r0, .LBB54_27
.LBB54_28:
	srai r1, r11, 31
	and r1, r11, r1
	sub r3, r0, r1
	srl r5, r5, r3
	xori r6, r3, 31
	slli r7, r4, 1
	sll r6, r7, r6
	or  r5, r5, r6
	addi r6, r0, -32
	sub r1, r6, r1
	srl r1, r4, r1
	xor r1, r1, r5
	addi r4, r0, 31
	sgtu r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r5, r1
	ldw r3, sp+16
	addi r4, r0, 0
	seq r3, r3, r4
	sub r4, r0, r1
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r4, r1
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
	slli r1, r5, 16
	srai r11, r1, 24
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
	slli r1, r4, 16
	srai r1, r1, 24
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
	blt r1, r8, .LBB57_19
.LBB57_17:
	lui r8, %hi(.LCPI57_1)
	addi r8, r8, %lo(.LCPI57_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB57_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB57_18
	jal r0, .LBB57_22
.LBB57_19:
	addi r4, r0, -1
	bgt r1, r4, .LBB57_22
.LBB57_20:
	lui r9, %hi(.LCPI57_1)
	addi r9, r9, %lo(.LCPI57_1)
	ldw r5, r9+4
	ldw r4, r9+0
.LBB57_21:
	fmul.d r6, r6, r4
	addi r9, r1, 1
	sltu r10, r9, r1
	add r1, r9, r0
	bne r10, r8, .LBB57_21
.LBB57_22:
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
	slli r1, r4, 16
	srai r1, r1, 24
	addi r3, r0, 0
	sgt r3, r1, r3
	sub r3, r0, r3
	and r16, r1, r3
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
	add r3, r0, r0
.LBB58_2:
	addi r7, sp, 116
	add r7, r7, r4
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r8, r7, 255
	bgtu r8, r6, .LBB58_4
.LBB58_3:
	addi r8, r3, 1
	stw sp+28, r8
	add r3, r5, r3
	stb r3+0, r7
	ldw r3, sp+28
.LBB58_4:
	blt r4, r1, .LBB58_6
.LBB58_5:
	addi r4, r4, -1
	addi r7, r0, 80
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
	lui r7, %hi(.L.str.137)
	addi r7, r7, %lo(.L.str.137)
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
	lui r7, %hi(.L.str.138)
	addi r7, r7, %lo(.L.str.138)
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
	lui r4, %hi(.L.str.127)
	addi r4, r4, %lo(.L.str.127)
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
	lui r4, %hi(.L.str.126)
	addi r4, r4, %lo(.L.str.126)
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
	addi r4, r1, 236
	addi r3, r1, 244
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
	lui r8, %hi(.L.str.128)
	addi r8, r8, %lo(.L.str.128)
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
	addi r3, r18, 236
	addi r1, r18, 244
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
	lui r8, %hi(.L.str.136)
	addi r8, r8, %lo(.L.str.136)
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
	lui r8, %hi(.L.str.136)
	addi r8, r8, %lo(.L.str.136)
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
	lui r8, %hi(.L.str.136)
	addi r8, r8, %lo(.L.str.136)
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
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	lui r5, %hi(.L.str.158)
	addi r5, r5, %lo(.L.str.158)
	lui r6, %hi(.L.str.130)
	addi r6, r6, %lo(.L.str.130)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB103_54
.LBB103_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.132)
	addi r4, r4, %lo(.L.str.132)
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
	lui r7, %hi(.L.str.125)
	addi r7, r7, %lo(.L.str.125)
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
	lui r4, %hi(.L.str.127)
	addi r4, r4, %lo(.L.str.127)
	jal r0, .LBB103_62
.LBB103_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.126)
	addi r4, r4, %lo(.L.str.126)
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
	lui r8, %hi(.L.str.136)
	addi r8, r8, %lo(.L.str.136)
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
	lui r8, %hi(.L.str.129)
	addi r8, r8, %lo(.L.str.129)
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
	addi r1, r1, 236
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
	.globl	pli_display                     # -- Begin function pli_display
	.p2align	2
	.type	pli_display,@function
pli_display:                            # @pli_display
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ble r4, r0, .LBB106_2
.LBB106_1:
	add r11, r3, r0
	addi r1, r0, 72
	sltu r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 72
	and r1, r3, r1
	xori r12, r1, 72
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r13, %hi(stderr)
	ldw r6, r13+%lo(stderr)
	addi r4, r0, 1
	add r3, r11, r0
	add r5, r12, r0
	jal r31, fwrite
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	ldw r3, r13+%lo(stderr)
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.LBB106_2:
	lui r7, %hi(.L.str.28)
	addi r7, r7, %lo(.L.str.28)
	addi r3, r0, 8
	addi r4, r0, 1005
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB106_5
.LBB106_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB106_4:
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
	bgt r1, r11, .LBB106_4
.LBB106_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_display, .Lfunc_end106-pli_display
                                        # -- End function
	.globl	pli_display_reply               # -- Begin function pli_display_reply
	.p2align	2
	.type	pli_display_reply,@function
pli_display_reply:                      # @pli_display_reply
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
	add r11, r5, r0
	add r5, r7, r0
	jal r31, pli_display
	addi r1, r0, 126
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 126
	and r1, r3, r1
	xori r14, r1, 126
	lui r15, %hi(stdin)
	addi r16, r0, -1
	addi r17, r0, 10
	add r13, r0, r0
.LBB107_1:
	ldw r3, r15+%lo(stdin)
	jal r31, getc
	beq r1, r16, .LBB107_5
.LBB107_2:
	beq r1, r17, .LBB107_5
.LBB107_3:
	bge r13, r14, .LBB107_1
.LBB107_4:
	addi r3, r13, 1
	add r4, r11, r13
	stb r4+0, r1
	add r13, r3, r0
	jal r0, .LBB107_1
.LBB107_5:
	beq r13, r0, .LBB107_7
.LBB107_6:
	addi r1, r13, -1
	add r3, r11, r1
	ldbu r3, r3+0
	addi r4, r0, 13
	seq r3, r3, r4
	xor r1, r1, r13
	sub r3, r0, r3
	and r1, r1, r3
	xor r13, r13, r1
.LBB107_7:
	ble r12, r13, .LBB107_10
.LBB107_8:
	sub r1, r12, r13
	add r3, r11, r13
	addi r4, r0, 32
.LBB107_9:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB107_9
.LBB107_10:
	add r1, r13, r0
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
.Lfunc_end107:
	.size	pli_display_reply, .Lfunc_end107-pli_display_reply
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
	blt r3, r1, .LBB108_8
.LBB108_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB108_2:
	ldw r1, r1+0
	beq r1, r0, .LBB108_8
.LBB108_3:
	addi r4, r1, 236
	addi r1, r1, 244
	bgtu r4, r3, .LBB108_2
.LBB108_4:
	bleu r1, r3, .LBB108_2
.LBB108_5:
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
	ble r1, r11, .LBB108_18
.LBB108_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB108_7:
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
	bgt r1, r11, .LBB108_7
	jal r0, .LBB108_18
.LBB108_8:
	addi r1, r0, 1
	bne r3, r1, .LBB108_12
.LBB108_9:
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
	ble r1, r11, .LBB108_18
.LBB108_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB108_11:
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
	bgt r1, r11, .LBB108_11
	jal r0, .LBB108_18
.LBB108_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB108_15
.LBB108_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB108_15
.LBB108_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB108_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB108_18
.LBB108_16:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB108_17:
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
	bgt r1, r11, .LBB108_17
.LBB108_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end108:
	.size	pli_signal, .Lfunc_end108-pli_signal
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
	blt r3, r17, .LBB109_3
.LBB109_1:
	blt r12, r0, .LBB109_3
.LBB109_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB109_10
.LBB109_3:
	lui r7, %hi(.L.str.29)
	addi r7, r7, %lo(.L.str.29)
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
	ble r1, r16, .LBB109_6
.LBB109_4:
	lui r19, %hi(on_st)
	addi r20, r0, 52
.LBB109_5:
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
	bgt r1, r16, .LBB109_5
.LBB109_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB109_8
.LBB109_7:
	add r12, r0, r0
	jal r0, .LBB109_13
.LBB109_8:
	beq r15, r0, .LBB109_11
.LBB109_9:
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
	jal r0, .LBB109_12
.LBB109_10:
	add r1, r14, r0
	jal r0, .LBB109_13
.LBB109_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB109_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB109_13:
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
.Lfunc_end109:
	.size	pli_strg, .Lfunc_end109-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI110_0,@object
.LCPI110_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI110_0, 16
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
	beq r4, r0, .LBB110_2
.LBB110_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB110_3
.LBB110_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB110_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB110_11
.LBB110_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI110_0)
	addi r3, r3, %lo(.LCPI110_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB110_11
.LBB110_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB110_11
.LBB110_6:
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
	ble r1, r13, .LBB110_9
.LBB110_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB110_8:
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
	bgt r1, r13, .LBB110_8
.LBB110_9:
	beq r12, r0, .LBB110_14
.LBB110_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB110_15
.LBB110_11:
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
	ble r1, r11, .LBB110_16
.LBB110_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB110_13:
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
	bgt r1, r11, .LBB110_13
	jal r0, .LBB110_16
.LBB110_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB110_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB110_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_fltchk, .Lfunc_end110-pli_fltchk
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
	slli r1, r4, 16
	srai r1, r1, 24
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
	beq r8, r0, .LBB111_4
.LBB111_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB111_2:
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
	bgtu lr, r10, .LBB111_2
.LBB111_3:
	addi r3, r9, 1
	jal r0, .LBB111_5
.LBB111_4:
	addi r3, r0, 1
.LBB111_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB111_12
.LBB111_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB111_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB111_7
.LBB111_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB111_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB111_11
.LBB111_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB111_9
	jal r0, .LBB111_12
.LBB111_11:
	add r3, r8, r0
.LBB111_12:
	andi r4, r5, 255
	slli r5, r5, 16
	srai r5, r5, 24
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB111_16
.LBB111_13:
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
	ble r1, r11, .LBB111_16
.LBB111_14:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB111_15:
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
	bgt r1, r11, .LBB111_15
.LBB111_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end111:
	.size	pli_size_dec, .Lfunc_end111-pli_size_dec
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
	beq r13, r0, .LBB112_3
.LBB112_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB112_2:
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
	bgtu r7, r6, .LBB112_2
.LBB112_3:
	andi r1, r12, 255
	slli r3, r12, 16
	srai r3, r3, 24
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB112_7
.LBB112_4:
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
	ble r1, r11, .LBB112_7
.LBB112_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB112_6:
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
	bgt r1, r11, .LBB112_6
.LBB112_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end112:
	.size	pli_size_int, .Lfunc_end112-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB113_4
.LBB113_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 52
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -48
	addi r3, r3, 1
	addi r4, r0, 2
.LBB113_2:
	ldw r5, r1+0
	beq r5, r4, .LBB113_5
.LBB113_3:
	addi r1, r1, -52
	addi r3, r3, -1
	bge r3, r4, .LBB113_2
.LBB113_4:
	add r1, r0, r0
	jal r0, .LBB113_6
.LBB113_5:
	ldw r1, r1+12
.LBB113_6:
	jalr r0, r31, 0
.Lfunc_end113:
	.size	pli_oncode, .Lfunc_end113-pli_oncode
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
	blt r5, r4, .LBB114_6
.LBB114_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -24
	addi r5, r5, 1
	addi r6, r0, 2
.LBB114_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB114_4
.LBB114_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB114_2
	jal r0, .LBB114_6
.LBB114_4:
	ldw r5, r4+0
	beq r5, r0, .LBB114_6
.LBB114_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB114_7
.LBB114_6:
	add r4, r0, r0
.LBB114_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end114:
	.size	pli_onsource, .Lfunc_end114-pli_onsource
                                        # -- End function
	.globl	pli_onchar                      # -- Begin function pli_onchar
	.p2align	2
	.type	pli_onchar,@function
pli_onchar:                             # @pli_onchar
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	addi r4, r0, 1
	blt r5, r4, .LBB115_4
.LBB115_1:
	lui r1, %hi(on_st)
	ldw r6, r1+%lo(on_st)
	addi r1, r5, 1
	addi r7, r0, 52
	mul r5, r5, r7
	add r5, r5, r6
	addi r5, r5, -24
	addi r6, r0, 2
.LBB115_2:
	ldw r7, r5+-24
	beq r7, r6, .LBB115_6
.LBB115_3:
	addi r1, r1, -1
	addi r5, r5, -52
	bgt r1, r4, .LBB115_2
.LBB115_4:
	stw r3+0, r4
	lui r1, %hi(.L.str.30)
	addi r1, r1, %lo(.L.str.30)
.LBB115_5:
	jalr r0, r31, 0
.LBB115_6:
	stw r3+0, r4
	ldw r3, r5+0
	lui r1, %hi(.L.str.30)
	addi r1, r1, %lo(.L.str.30)
	beq r3, r0, .LBB115_5
.LBB115_7:
	ldw r6, r5+4
	blt r6, r4, .LBB115_5
.LBB115_8:
	ldw r1, r5+8
	add r1, r3, r1
	jal r0, .LBB115_5
.Lfunc_end115:
	.size	pli_onchar, .Lfunc_end115-pli_onchar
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
	blt r1, r6, .LBB116_8
.LBB116_1:
	ldw r8, r13+%lo(on_st)
	addi r7, r1, 1
	mul r1, r1, r14
	add r1, r1, r8
	addi r1, r1, -24
	addi r8, r0, 2
.LBB116_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB116_4
.LBB116_3:
	addi r7, r7, -1
	addi r1, r1, -52
	bge r7, r8, .LBB116_2
	jal r0, .LBB116_8
.LBB116_4:
	ldw r7, r1+0
	beq r7, r0, .LBB116_8
.LBB116_5:
	ldw r5, r1+4
	blt r5, r6, .LBB116_10
.LBB116_6:
	blt r4, r6, .LBB116_11
.LBB116_7:
	ldbu r3, r3+0
	jal r0, .LBB116_12
.LBB116_8:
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
	ble r1, r11, .LBB116_10
.LBB116_9:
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
	bgt r1, r11, .LBB116_9
.LBB116_10:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB116_11:
	addi r3, r0, 32
.LBB116_12:
	ldw r1, r1+8
	add r1, r7, r1
	stb r1+0, r3
	jal r0, .LBB116_10
.Lfunc_end116:
	.size	pli_onchar_set, .Lfunc_end116-pli_onchar_set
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
	blt r7, r6, .LBB117_10
.LBB117_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -24
	addi r7, r7, 1
	addi r8, r0, 2
.LBB117_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB117_4
.LBB117_3:
	addi r1, r1, -52
	addi r7, r7, -1
	bge r7, r8, .LBB117_2
	jal r0, .LBB117_10
.LBB117_4:
	ldw r7, r1+0
	beq r7, r0, .LBB117_10
.LBB117_5:
	ldw r5, r1+4
	blt r5, r6, .LBB117_12
.LBB117_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB117_8
.LBB117_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB117_12
.LBB117_8:
	add r7, r5, r0
	bge r6, r4, .LBB117_7
.LBB117_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB117_7
.LBB117_10:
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
	ble r1, r11, .LBB117_12
.LBB117_11:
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
	bgt r1, r11, .LBB117_11
.LBB117_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end117:
	.size	pli_onsource_set, .Lfunc_end117-pli_onsource_set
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
	beq r3, r0, .LBB118_4
.LBB118_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB118_5
.LBB118_2:
	ldw r5, r5+244
	beq r5, r0, .LBB118_4
.LBB118_3:
	bne r5, r4, .LBB118_2
	jal r0, .LBB118_5
.LBB118_4:
	lui r4, %hi(pli_sysin+244)
	stw r4+%lo(pli_sysin+244), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB118_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB118_9
.LBB118_6:
	ldw r5, r5+244
	beq r5, r0, .LBB118_8
.LBB118_7:
	bne r5, r4, .LBB118_6
	jal r0, .LBB118_9
.LBB118_8:
	lui r5, %hi(pli_sysprint+244)
	stw r5+%lo(pli_sysprint+244), r3
	stw r1+%lo(pli_files), r4
.LBB118_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end118:
	.size	pli_start, .Lfunc_end118-pli_start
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
	beq r11, r0, .LBB119_2
.LBB119_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB119_1
.LBB119_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end119:
	.size	pli_finish, .Lfunc_end119-pli_finish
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
	beq r11, r0, .LBB120_2
.LBB120_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB120_1
.LBB120_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end120:
	.size	end_line, .Lfunc_end120-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB121_5
.LBB121_1:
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
	ble r1, r11, .LBB121_4
.LBB121_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB121_3:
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
	bgt r1, r11, .LBB121_3
.LBB121_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB121_5:
	jalr r0, r31, 0
.Lfunc_end121:
	.size	pli_end_main, .Lfunc_end121-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end122:
	.size	pli_retc, .Lfunc_end122-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_retv, .Lfunc_end123-pli_retv
                                        # -- End function
	.globl	pli_dump                        # -- Begin function pli_dump
	.p2align	2
	.type	pli_dump,@function
pli_dump:                               # @pli_dump
# %bb.0:
	addi sp, sp, -208
	stw sp+0, lr
	stw sp+4, fp
	stw sp+204, r11
	stw sp+200, r12
	stw sp+196, r13
	stw sp+192, r14
	stw sp+188, r15
	stw sp+184, r16
	stw sp+180, r17
	stw sp+176, r18
	stw sp+172, r19
	stw sp+168, r20
	stw sp+164, r21
	stw sp+160, r22
	stw sp+156, r23
	stw sp+152, r24
	stw sp+148, r25
	stw sp+144, r26
	stw sp+140, r27
	stw sp+136, r28
	add r21, r9, r0
	add r13, r8, r0
	add r20, r7, r0
	add r15, r4, r0
	addi r1, r3, -6
	addi r4, r0, -5
	sltu r1, r1, r4
	sub r1, r0, r1
	xori r4, r3, 1
	and r1, r4, r1
	xor r14, r3, r1
	addi r1, r14, -3
	addi r3, r0, 2
	sltu r1, r1, r3
	addi r23, r0, 5
	addi r19, r0, 1
	stw sp+32, r14
	stw sp+52, r1
	bne r14, r23, .LBB124_17
.LBB124_1:
	add r12, r6, r0
	lui r16, %hi(.L.str.39)
	addi r16, r16, %lo(.L.str.39)
	blt r6, r19, .LBB124_18
.LBB124_2:
	add r17, r5, r0
	stw sp+48, r20
	addi r22, r0, 78
	addi r24, r0, 70
	addi r25, r0, 84
	addi r26, r0, 69
	addi r27, r0, 83
	addi r28, r0, 67
	add r14, r0, r0
	add fp, r19, r0
	add r11, r19, r0
	jal r0, .LBB124_6
.LBB124_3:
	add r3, r0, r0
.LBB124_4:
	seq r1, r1, r28
	sub r1, r0, r1
	ldw r4, sp+52
	and r1, r4, r1
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r4, r1
	stw sp+52, r4
.LBB124_5:
	addi r14, r14, 1
	bge r14, r12, .LBB124_19
.LBB124_6:
	add r1, r17, r14
	ldbu r3, r1+0
	jal r31, toupper
	add r18, r1, r0
	beq r1, r22, .LBB124_10
.LBB124_7:
	add r1, r18, r0
	beq r1, r24, .LBB124_12
.LBB124_8:
	bne r1, r25, .LBB124_13
.LBB124_9:
	sne r11, r18, r22
	jal r0, .LBB124_5
.LBB124_10:
	addi r20, r14, 1
	add r1, r22, r0
	add r3, r19, r0
	bge r20, r12, .LBB124_4
.LBB124_11:
	add r1, r17, r20
	ldbu r3, r1+0
	jal r31, toupper
	add r14, r20, r0
	bne r1, r24, .LBB124_8
.LBB124_12:
	sne fp, r18, r22
	jal r0, .LBB124_5
.LBB124_13:
	beq r18, r22, .LBB124_3
.LBB124_14:
	beq r1, r26, .LBB124_16
.LBB124_15:
	add r3, r19, r0
	bne r1, r27, .LBB124_4
.LBB124_16:
	stw sp+52, r19
	jal r0, .LBB124_5
.LBB124_17:
	lui r16, %hi(.L.str.41)
	addi r16, r16, %lo(.L.str.41)
.LBB124_18:
	add r18, r0, r0
	add r17, r0, r0
	jal r0, .LBB124_20
.LBB124_19:
	addi r1, r0, 0
	seq r18, r11, r1
	seq r17, fp, r1
	ldw r14, sp+32
	ldw r20, sp+48
.LBB124_20:
	add r3, r16, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB124_23
.LBB124_21:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r12, sp, 56
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r16, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB124_23
.LBB124_22:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB124_24
.LBB124_23:
	add r3, r16, r0
.LBB124_24:
	seq r1, r14, r23
	slli r1, r1, 2
	lui r4, %hi(dump_used)
	addi r4, r4, %lo(dump_used)
	add r11, r1, r4
	ldw r1, r11+0
	addi r22, r0, 0
	seq r1, r1, r22
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	lui r5, %hi(.L.str.43)
	addi r5, r5, %lo(.L.str.43)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r31, fopen
	beq r1, r0, .LBB124_63
.LBB124_25:
	add r12, r1, r0
	stw r11+0, r19
	stw sp+36, r17
	bne r14, r23, .LBB124_28
.LBB124_26:
	lui r4, %hi(.L.str.45)
	addi r4, r4, %lo(.L.str.45)
	lui r5, %hi(.L.str.39)
	addi r5, r5, %lo(.L.str.39)
	add r3, r12, r0
	add r6, r21, r0
	jal r31, fprintf
	blt r13, r19, .LBB124_30
.LBB124_27:
	addi r4, r0, 1
	add r3, r20, r0
	add r5, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	stw sp+28, r21
	beq r18, r0, .LBB124_31
	jal r0, .LBB124_32
.LBB124_28:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r6, r1+0
	blt r15, r0, .LBB124_62
.LBB124_29:
	addi r1, r0, 127
	sltu r1, r15, r1
	sub r1, r0, r1
	xori r3, r15, 127
	and r1, r3, r1
	xori r5, r1, 127
	lui r4, %hi(.L.str.46)
	addi r4, r4, %lo(.L.str.46)
	add r3, r12, r0
	add r7, r21, r0
	jal r31, fprintf
.LBB124_30:
	stw sp+28, r21
	bne r18, r0, .LBB124_32
.LBB124_31:
	lui r4, %hi(.L.str.47)
	addi r4, r4, %lo(.L.str.47)
	add r3, r12, r0
	jal r31, fprintf
.LBB124_32:
	lui r4, %hi(.L.str.48)
	addi r4, r4, %lo(.L.str.48)
	add r3, r12, r0
	jal r31, fprintf
	lui r1, %hi(on_n)
	ldw r21, r1+%lo(on_n)
	lui r18, %hi(pli_files)
	addi r18, r18, %lo(pli_files)
	blt r21, r19, .LBB124_47
.LBB124_33:
	lui r23, %hi(on_st)
	ldw r1, r23+%lo(on_st)
	addi r24, r0, 52
	addi r25, r0, 15
	lui r3, %hi(io_names)
	addi r3, r3, %lo(io_names)
	stw sp+44, r3
	lui r3, %hi(.L.str.49)
	addi r3, r3, %lo(.L.str.49)
	stw sp+40, r3
	addi r27, r0, 11
	lui r3, %hi(.L.str.50)
	addi r3, r3, %lo(.L.str.50)
	stw sp+48, r3
	addi r28, r0, -15
	lui fp, %hi(cond_names)
	addi fp, fp, %lo(cond_names)
	lui r15, %hi(.L.str.51)
	addi r15, r15, %lo(.L.str.51)
	lui r17, %hi(.L.str.53)
	addi r17, r17, %lo(.L.str.53)
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	xor r20, r3, r17
	lui r26, %hi(.L.str.54)
	addi r26, r26, %lo(.L.str.54)
	xor r13, r3, r26
	lui r16, %hi(.L.str.52)
	addi r16, r16, %lo(.L.str.52)
	jal r0, .LBB124_37
.LBB124_34:
	add r3, r12, r0
	ldw r4, sp+48
.LBB124_35:
	jal r31, fprintf
	ldw r1, r23+%lo(on_st)
	add r1, r1, r14
	ldw r1, r1+12
	andi r3, r1, 2
	seq r3, r3, r22
	sub r3, r0, r3
	and r3, r20, r3
	xor r5, r17, r3
	andi r1, r1, 1
	seq r1, r1, r22
	sub r1, r0, r1
	and r1, r13, r1
	xor r6, r26, r1
	add r3, r12, r0
	add r4, r16, r0
	jal r31, fprintf
	ldw r1, r23+%lo(on_st)
.LBB124_36:
	ble r11, r19, .LBB124_47
.LBB124_37:
	add r11, r21, r0
	addi r21, r21, -1
	mul r14, r21, r24
	add r3, r1, r14
	ldw r4, r3+4
	bne r4, r19, .LBB124_36
.LBB124_38:
	ldw r1, r3+8
	blt r1, r25, .LBB124_44
.LBB124_39:
	add r4, r18, r0
.LBB124_40:
	ldw r3, r4+0
	beq r3, r0, .LBB124_44
.LBB124_41:
	addi r5, r3, 236
	addi r4, r3, 244
	bgtu r5, r1, .LBB124_40
.LBB124_42:
	bleu r4, r1, .LBB124_40
.LBB124_43:
	sub r1, r1, r5
	slli r1, r1, 2
	ldw r4, sp+44
	add r1, r1, r4
	ldw r5, r1+0
	addi r6, r3, 88
	add r3, r12, r0
	ldw r4, sp+40
	jal r0, .LBB124_35
.LBB124_44:
	beq r1, r27, .LBB124_34
.LBB124_45:
	addi r3, r1, -15
	bleu r3, r28, .LBB124_34
.LBB124_46:
	slli r1, r1, 2
	add r1, r1, fp
	ldw r5, r1+0
	add r3, r12, r0
	add r4, r15, r0
	jal r0, .LBB124_35
.LBB124_47:
	ldw r1, sp+36
	bne r1, r0, .LBB124_60
.LBB124_48:
	lui r4, %hi(.L.str.55)
	addi r4, r4, %lo(.L.str.55)
	add r3, r12, r0
	jal r31, fprintf
	ldw r11, r18+0
	beq r11, r0, .LBB124_60
.LBB124_49:
	lui r23, %hi(.L.str.57)
	addi r23, r23, %lo(.L.str.57)
	lui r1, %hi(.L.str.58)
	addi r1, r1, %lo(.L.str.58)
	xor r24, r1, r23
	lui r25, %hi(.L.str.60)
	addi r25, r25, %lo(.L.str.60)
	lui r1, %hi(.L.str.61)
	addi r1, r1, %lo(.L.str.61)
	xor r26, r1, r25
	lui r27, %hi(.L.str.59)
	addi r27, r27, %lo(.L.str.59)
	lui r13, %hi(.L.str.56)
	addi r13, r13, %lo(.L.str.56)
	addi r14, r0, 10
	lui r1, %hi(.L.str.67)
	addi r1, r1, %lo(.L.str.67)
	stw sp+44, r1
	lui r28, %hi(.L.str.64)
	addi r28, r28, %lo(.L.str.64)
	lui r1, %hi(.L.str.65)
	addi r1, r1, %lo(.L.str.65)
	xor r1, r1, r28
	stw sp+48, r1
	lui fp, %hi(.L.str.66)
	addi fp, fp, %lo(.L.str.66)
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	xor r15, r1, fp
	lui r16, %hi(.L.str.63)
	addi r16, r16, %lo(.L.str.63)
	lui r17, %hi(.L.str.62)
	addi r17, r17, %lo(.L.str.62)
	jal r0, .LBB124_52
.LBB124_50:
	add r3, r14, r0
	add r4, r12, r0
	jal r31, fputc
.LBB124_51:
	ldw r11, r11+244
	beq r11, r0, .LBB124_60
.LBB124_52:
	ldw r1, r11+72
	beq r1, r0, .LBB124_51
.LBB124_53:
	ldw r21, r11+80
	addi r18, r11, 88
	andi r20, r21, 2
	seq r1, r20, r22
	sub r1, r0, r1
	and r1, r24, r1
	xor r6, r23, r1
	andi r1, r21, 16
	seq r1, r1, r22
	andi r3, r21, 8
	seq r3, r3, r22
	sub r3, r0, r3
	and r3, r26, r3
	xor r3, r25, r3
	xor r3, r3, r27
	sub r1, r0, r1
	and r1, r3, r1
	xor r7, r27, r1
	add r3, r12, r0
	add r4, r13, r0
	add r5, r18, r0
	jal r31, fprintf
	andi r1, r21, 32
	bne r1, r0, .LBB124_56
.LBB124_54:
	bne r20, r0, .LBB124_57
.LBB124_55:
	ldw r3, r11+120
	bne r3, r0, .LBB124_58
	jal r0, .LBB124_50
.LBB124_56:
	ldw r5, r11+4
	ldw r6, r11+8
	add r3, r12, r0
	add r4, r17, r0
	jal r31, fprintf
	beq r20, r0, .LBB124_55
.LBB124_57:
	andi r1, r21, 128
	seq r1, r1, r22
	sub r1, r0, r1
	ldw r3, sp+48
	and r1, r3, r1
	xor r5, r28, r1
	andi r1, r21, 256
	seq r1, r1, r22
	sub r1, r0, r1
	and r1, r15, r1
	xor r6, fp, r1
	ldw r1, r11+188
	addi r7, r1, 1
	add r3, r12, r0
	add r4, r16, r0
	jal r31, fprintf
	ldw r3, r11+120
	beq r3, r0, .LBB124_50
.LBB124_58:
	add r4, r18, r0
	jal r31, strcmp
	beq r1, r0, .LBB124_50
.LBB124_59:
	ldw r5, r11+120
	add r3, r12, r0
	ldw r4, sp+44
	jal r31, fprintf
	jal r0, .LBB124_50
.LBB124_60:
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	add r3, r12, r0
	jal r31, fclose
	ldw r1, sp+52
	bne r1, r0, .LBB124_66
.LBB124_61:
	ldw r28, sp+136
	ldw r27, sp+140
	ldw r26, sp+144
	ldw r25, sp+148
	ldw r24, sp+152
	ldw r23, sp+156
	ldw r22, sp+160
	ldw r21, sp+164
	ldw r20, sp+168
	ldw r19, sp+172
	ldw r18, sp+176
	ldw r17, sp+180
	ldw r16, sp+184
	ldw r15, sp+188
	ldw r14, sp+192
	ldw r13, sp+196
	ldw r12, sp+200
	ldw r11, sp+204
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 208
	jalr r0, r31, 0
.LBB124_62:
	lui r4, %hi(.L.str.45)
	addi r4, r4, %lo(.L.str.45)
	add r3, r12, r0
	add r5, r6, r0
	add r6, r21, r0
	jal r31, fprintf
	stw sp+28, r21
	beq r18, r0, .LBB124_31
	jal r0, .LBB124_32
.LBB124_63:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.44)
	addi r4, r4, %lo(.L.str.44)
	addi r3, sp, 56
	add r6, r16, r0
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r19, .LBB124_65
.LBB124_64:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB124_65:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.140)
	addi r4, r4, %lo(.L.str.140)
	addi r5, sp, 56
	add r6, r21, r0
	jal r0, .LBB124_69
.LBB124_66:
	ldw r1, sp+32
	slli r1, r1, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.68)
	addi r4, r4, %lo(.L.str.68)
	addi r3, sp, 56
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r11, %hi(stderr)
	blt r1, r19, .LBB124_68
.LBB124_67:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB124_68:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.140)
	addi r4, r4, %lo(.L.str.140)
	addi r5, sp, 56
	ldw r6, sp+28
.LBB124_69:
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end124:
	.size	pli_dump, .Lfunc_end124-pli_dump
                                        # -- End function
	.globl	pli_ckpt                        # -- Begin function pli_ckpt
	.p2align	2
	.type	pli_ckpt,@function
pli_ckpt:                               # @pli_ckpt
# %bb.0:
	addi r1, r0, 0
	sgt r1, r4, r1
	sub r1, r0, r1
	andi r1, r1, 4
	xori r1, r1, 12
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_ckpt, .Lfunc_end125-pli_ckpt
                                        # -- End function
	.globl	pli_restart                     # -- Begin function pli_restart
	.p2align	2
	.type	pli_restart,@function
pli_restart:                            # @pli_restart
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r11, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r12, %hi(stderr)
	blt r1, r3, .LBB126_2
.LBB126_1:
	ldw r4, r12+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB126_2:
	ldw r3, r12+%lo(stderr)
	lui r4, %hi(.L.str.140)
	addi r4, r4, %lo(.L.str.140)
	lui r5, %hi(.L.str.69)
	addi r5, r5, %lo(.L.str.69)
	add r6, r11, r0
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end126:
	.size	pli_restart, .Lfunc_end126-pli_restart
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
.Lfunc_end127:
	.size	pli_stop, .Lfunc_end127-pli_stop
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
	bne r4, r0, .LBB128_4
.LBB128_1:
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
	ble r1, r12, .LBB128_4
.LBB128_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB128_3:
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
	bgt r1, r12, .LBB128_3
.LBB128_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end128:
	.size	terminate, .Lfunc_end128-terminate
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
	bne r1, r0, .LBB129_4
.LBB129_1:
	lui r7, %hi(.L.str.70)
	addi r7, r7, %lo(.L.str.70)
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
	ble r1, r12, .LBB129_4
.LBB129_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB129_3:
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
	bgt r1, r12, .LBB129_3
.LBB129_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_alloc, .Lfunc_end129-pli_alloc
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
	bne r3, r0, .LBB130_4
.LBB130_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.71)
	addi r7, r7, %lo(.L.str.71)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB130_4
.LBB130_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB130_3:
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
	bgt r1, r12, .LBB130_3
.LBB130_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end130:
	.size	pli_free, .Lfunc_end130-pli_free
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
	blt r5, r0, .LBB131_2
.LBB131_1:
	addi r1, r0, -1
	bgt r13, r1, .LBB131_5
.LBB131_2:
	lui r7, %hi(.L.str.72)
	addi r7, r7, %lo(.L.str.72)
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
	ble r1, r14, .LBB131_5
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
	bgt r1, r14, .LBB131_4
.LBB131_5:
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
.Lfunc_end131:
	.size	pli_ctl_alloc, .Lfunc_end131-pli_ctl_alloc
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
	bne r1, r0, .LBB132_4
.LBB132_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.73)
	addi r7, r7, %lo(.L.str.73)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB132_4
.LBB132_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB132_3:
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
	bgt r1, r12, .LBB132_3
.LBB132_4:
	ldw r1, r11+0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end132:
	.size	pli_ctl_cur, .Lfunc_end132-pli_ctl_cur
                                        # -- End function
	.globl	pli_ctl_free                    # -- Begin function pli_ctl_free
	.p2align	2
	.type	pli_ctl_free,@function
pli_ctl_free:                           # @pli_ctl_free
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+0
	beq r3, r0, .LBB133_2
.LBB133_1:
	ldw r4, r3+0
	stw r1+0, r4
	jal r0, free
.LBB133_2:
	jalr r0, r31, 0
.Lfunc_end133:
	.size	pli_ctl_free, .Lfunc_end133-pli_ctl_free
                                        # -- End function
	.globl	pli_ctl_count                   # -- Begin function pli_ctl_count
	.p2align	2
	.type	pli_ctl_count,@function
pli_ctl_count:                          # @pli_ctl_count
# %bb.0:
	addi r1, r0, -1
.LBB134_1:
	ldw r3, r3+0
	addi r1, r1, 1
	bne r3, r0, .LBB134_1
.LBB134_2:
	jalr r0, r31, 0
.Lfunc_end134:
	.size	pli_ctl_count, .Lfunc_end134-pli_ctl_count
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
	ble r3, r4, .LBB135_5
.LBB135_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.74)
	addi r13, r13, %lo(.L.str.74)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 52
	jal r0, .LBB135_3
.LBB135_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB135_5
.LBB135_3:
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
	ble r1, r16, .LBB135_2
.LBB135_4:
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
	bgt r1, r16, .LBB135_4
	jal r0, .LBB135_2
.LBB135_5:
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
.Lfunc_end135:
	.size	pli_area_alloc, .Lfunc_end135-pli_area_alloc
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
	blt r14, r0, .LBB136_2
.LBB136_1:
	ldw r1, r11+0
	blt r14, r1, .LBB136_5
.LBB136_2:
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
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
	ble r1, r13, .LBB136_5
.LBB136_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB136_4:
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
	bgt r1, r13, .LBB136_4
.LBB136_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB136_7
.LBB136_6:
	stw r11+4, r14
.LBB136_7:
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
.Lfunc_end136:
	.size	pli_area_free, .Lfunc_end136-pli_area_free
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
	bge r4, r14, .LBB137_3
.LBB137_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB137_2:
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
	blt r11, r14, .LBB137_2
.LBB137_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end137:
	.size	pli_replicate, .Lfunc_end137-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end138:
	.size	pli_area_init, .Lfunc_end138-pli_area_init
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
	ble r5, r1, .LBB139_5
.LBB139_1:
	lui r14, %hi(.L.str.76)
	addi r14, r14, %lo(.L.str.76)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 52
	jal r0, .LBB139_3
.LBB139_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB139_5
.LBB139_3:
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
	ble r1, r17, .LBB139_2
.LBB139_4:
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
	bgt r1, r17, .LBB139_4
	jal r0, .LBB139_2
.LBB139_5:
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
.Lfunc_end139:
	.size	pli_area_copy, .Lfunc_end139-pli_area_copy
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
	lui r7, %hi(.L.str.77)
	addi r7, r7, %lo(.L.str.77)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB140_3
.LBB140_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB140_2:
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
	bgt r1, r11, .LBB140_2
.LBB140_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end140:
	.size	pli_select_error, .Lfunc_end140-pli_select_error
                                        # -- End function
	.globl	pli_no_return                   # -- Begin function pli_no_return
	.p2align	2
	.type	pli_no_return,@function
pli_no_return:                          # @pli_no_return
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(sort_e15)
	ldw r1, r1+%lo(sort_e15)
	beq r1, r0, .LBB141_2
.LBB141_1:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r3, r0, 12
	bne r1, r3, .LBB141_6
.LBB141_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.78)
	addi r7, r7, %lo(.L.str.78)
	addi r3, r0, 8
	addi r4, r0, 3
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
	addi r14, r0, 52
.LBB141_4:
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
	bgt r1, r11, .LBB141_4
.LBB141_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB141_6:
	jalr r0, r31, 0
.Lfunc_end141:
	.size	pli_no_return, .Lfunc_end141-pli_no_return
                                        # -- End function
	.globl	pli_eout_int                    # -- Begin function pli_eout_int
	.p2align	2
	.type	pli_eout_int,@function
pli_eout_int:                           # @pli_eout_int
# %bb.0:
	addi sp, sp, -352
	stw sp+0, lr
	stw sp+348, r11
	stw sp+344, r12
	stw sp+340, r13
	stw sp+336, r14
	stw sp+332, r15
	stw sp+328, r16
	stw sp+324, r17
	stw sp+320, r18
	stw sp+316, r19
	stw sp+312, r20
	add r14, r7, r0
	add r13, r6, r0
	add r1, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	ldw r3, r3+164
	addi r3, r3, 1
	stw r12+164, r3
	srli r3, r5, 31
	stw sp+128, r3
	stw sp+132, r0
	srai r5, r5, 31
	beq r1, r0, .LBB142_3
.LBB142_1:
	xor r3, r1, r5
	sub r6, r3, r5
	addi r3, sp, 128
	addi r3, r3, 12
	lui r8, 838861
	addi r4, r8, -819
	addi r7, r0, -4
	addi r8, r8, -820
	addi r9, r0, 9
	addi r10, r0, 0
	add lr, r0, r0
.LBB142_2:
	srli r15, r6, 1
	slli r16, lr, 31
	or  r15, r15, r16
	srli r16, lr, 1
	add r17, r15, r16
	sltu r18, r17, r15
	add r17, r17, r18
	mulhu r18, r17, r4
	and r19, r18, r7
	srli r18, r18, 2
	add r18, r19, r18
	sub r17, r17, r18
	sub r18, r15, r17
	mul r19, r18, r8
	mulhu r20, r18, r4
	add r19, r20, r19
	sltu r15, r15, r17
	sub r15, r16, r15
	mul r15, r15, r4
	add r15, r19, r15
	mul r16, r18, r4
	slli r17, r18, 1
	sub r17, r6, r17
	ldw r18, sp+132
	addi r19, r18, 1
	stw sp+132, r19
	add r18, r3, r18
	stb r18+0, r17
	sgtu r6, r6, r9
	sne r17, lr, r10
	xor r6, r6, r17
	seq lr, lr, r10
	and r6, r6, lr
	xor r17, r17, r6
	add r6, r16, r0
	add lr, r15, r0
	bne r17, r0, .LBB142_2
.LBB142_3:
	stw sp+136, r0
	addi r3, sp, 80
	add r4, r1, r0
	add r6, r13, r0
	add r7, r0, r0
	jal r31, fix_chars
	add r15, r1, r0
	addi r16, sp, 220
	addi r4, sp, 128
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+224
	addi r4, r0, 1
	blt r5, r4, .LBB142_6
.LBB142_4:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB142_5:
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
	bgtu r8, r4, .LBB142_5
	jal r0, .LBB142_7
.LBB142_6:
	add r1, r0, r0
	add r3, r0, r0
.LBB142_7:
	addi r5, r0, 64
	slt r5, r14, r5
	sub r5, r0, r5
	xori r6, r14, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 16
	blt r14, r4, .LBB142_10
.LBB142_8:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB142_9:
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
	bne r4, r10, .LBB142_9
.LBB142_10:
	addi sp, sp, -16
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r13
	addi r5, sp, 144
	addi r6, sp, 96
	addi r8, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	add r7, r15, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r20, sp+312
	ldw r19, sp+316
	ldw r18, sp+320
	ldw r17, sp+324
	ldw r16, sp+328
	ldw r15, sp+332
	ldw r14, sp+336
	ldw r13, sp+340
	ldw r12, sp+344
	ldw r11, sp+348
	ldw lr, sp+0
	addi sp, sp, 352
	jalr r0, r31, 0
.Lfunc_end142:
	.size	pli_eout_int, .Lfunc_end142-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI143_0,@object
.LCPI143_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI143_0, 8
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
	addi sp, sp, -1616
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1620, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1616, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1612, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1608, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1604, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1600, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1596, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1592, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1588, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1584, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1580, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1576, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1572, r23
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1568, r24
	add r11, r3, r0
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1624
	ldw r1, r4+0
	addi r1, r1, -1
	addi r22, r0, 5
	bleu r1, r22, .LBB143_1
	jal r0, .LBB143_230
.LBB143_1:
	add r16, r7, r0
	add r17, r6, r0
	add r13, r5, r0
	addi r3, r3, 4
	ldw r21, r3+0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1624
	ldw r18, r4+4
	ldw r19, r4+8
	ldw r12, r4+20
	slli r1, r1, 2
	lui r3, %hi(.LJTI143_0)
	addi r3, r3, %lo(.LJTI143_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB143_2:
	addi r15, r0, 0
	sgt r16, r19, r15
	sub r1, r0, r16
	and r14, r19, r1
	ldw r1, r13+0
	beq r1, r0, .LBB143_74
.LBB143_3:
	ldw r3, r13+4
	addi r1, r0, 1
	blt r3, r1, .LBB143_88
.LBB143_4:
	addi r1, r13, 12
	addi r4, r3, -1
.LBB143_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r17, r4, r15
	bne r4, r0, .LBB143_7
.LBB143_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB143_5
.LBB143_7:
	ldw r1, r13+8
	ble r1, r14, .LBB143_95
	jal r0, .LBB143_89
.LBB143_8:
	add r14, r9, r0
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
	mul r5, r12, r18
	sle r4, r4, r5
	addi r5, r0, 0
	slt r5, r18, r5
	xor r6, r1, r18
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r18, r4
	xor r1, r1, r4
	sub r5, r0, r5
	and r1, r1, r5
	xor r16, r4, r1
	and r1, r6, r5
	xor r13, r18, r1
	blt r16, r3, .LBB143_70
.LBB143_9:
	add r15, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.123)
	addi r18, r18, %lo(.L.str.123)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB143_11
.LBB143_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB143_71
.LBB143_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB143_13
.LBB143_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB143_10
.LBB143_13:
	slli r3, r3, 1
	bge r1, r14, .LBB143_12
.LBB143_14:
	add r5, r15, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB143_12
.LBB143_15:
	add r23, r10, r0
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	add r14, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB143_60
.LBB143_16:
	addi r3, r0, 87
	addi r18, r0, 57
	addi r19, r0, 65
	addi r22, r0, 88
	addi r4, r0, 97
	addi r5, r0, 120
	add r6, r15, r0
	add r7, r14, r0
	add r8, r0, r0
	jal r0, .LBB143_18
.LBB143_17:
	addi r7, r7, -1
	addi r6, r6, 1
	beq r7, r0, .LBB143_42
.LBB143_18:
	ldbu r9, r6+0
	ble r9, r3, .LBB143_22
.LBB143_19:
	add r8, r1, r0
	beq r9, r22, .LBB143_17
.LBB143_20:
	add r8, r1, r0
	beq r9, r4, .LBB143_17
.LBB143_21:
	add r8, r1, r0
	beq r9, r5, .LBB143_17
	jal r0, .LBB143_60
.LBB143_22:
	beq r9, r18, .LBB143_17
.LBB143_23:
	add r8, r1, r0
	beq r9, r19, .LBB143_17
	jal r0, .LBB143_60
.LBB143_24:
	addi r1, r0, 0
	slt r1, r18, r1
	xor r3, r16, r18
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r18, r1
	addi r1, r0, 1
	bge r12, r1, .LBB143_25
	jal r0, .LBB143_230
.LBB143_25:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB143_27
.LBB143_26:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB143_27
	jal r0, .LBB143_230
.LBB143_27:
	add r4, r13, r0
	bge r14, r16, .LBB143_26
.LBB143_28:
	add r1, r17, r14
	ldbu r4, r1+0
	jal r0, .LBB143_26
.LBB143_29:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1632
	lui r16, %hi(.LCPI143_0)
	addi r16, r16, %lo(.LCPI143_0)
	add r17, r10, r0
	beq r10, r0, .LBB143_75
.LBB143_30:
	ldw r5, r16+4
	ldw r4, r16+0
	flt.d r1, r20, r4
	fneg.d r4, r20
	xor r3, r5, r21
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r21, r3
	xor r3, r4, r20
	and r1, r3, r1
	xor r6, r20, r1
	lui r5, %hi(.L.str.162)
	addi r5, r5, %lo(.L.str.162)
	addi r14, sp, 68
	addi r4, r0, 64
	add r3, r14, r0
	jal r31, snprintf
	addi r3, r14, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB143_32
.LBB143_31:
	addi r3, r3, 1
.LBB143_32:
	ldbu r6, r3+-1
	beq r6, r1, .LBB143_31
.LBB143_33:
	beq r6, r0, .LBB143_40
.LBB143_34:
	beq r6, r4, .LBB143_40
.LBB143_35:
	addi r7, r5, 1
	addi r8, sp, 28
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB143_31
.LBB143_36:
	ldw r1, r11+168
	beq r1, r0, .LBB143_79
.LBB143_37:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.161)
	addi r7, r7, %lo(.L.str.161)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB143_38
	jal r0, .LBB143_230
.LBB143_38:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB143_39:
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
	bgt r1, r11, .LBB143_39
	jal r0, .LBB143_230
.LBB143_40:
	addi r1, sp, 28
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB143_120
.LBB143_41:
	jal r31, atoi
	add r14, r1, r0
	add r1, r17, r0
	jal r0, .LBB143_131
.LBB143_42:
	beq r8, r0, .LBB143_60
.LBB143_43:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1144, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1400, r16
	addi r1, r0, 256
	slt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 256
	and r1, r3, r1
	xori r13, r1, 256
	add r16, r15, r14
	addi r17, r0, 32
	lui r20, %hi(io_line)
	addi r12, r0, 618
	addi r21, r0, 230
	addi r23, r0, 56
	addi r24, r0, 48
	jal r0, .LBB143_46
.LBB143_44:
	ldbu r1, r16+0
	beq r1, r0, .LBB143_160
.LBB143_45:
	ldw r6, r20+%lo(io_line)
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1144
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1400
	add r5, r12, r0
	jal r31, conv_retry
	bne r1, r0, .LBB143_46
	jal r0, .LBB143_230
.LBB143_46:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r1, r3+1400
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	ldw r3, r4+1144
	add r4, r0, r0
	jal r0, .LBB143_48
.LBB143_47:
	addi r6, sp, 68
	add r6, r6, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r13, r4, .LBB143_50
.LBB143_48:
	add r5, r17, r0
	bge r4, r1, .LBB143_47
.LBB143_49:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB143_47
.LBB143_50:
	addi r1, sp, 68
	add r3, r15, r0
	add r4, r14, r0
	jal r0, .LBB143_53
.LBB143_51:
	addi r5, r5, -91
	andi r5, r5, 255
	bltu r5, r21, .LBB143_45
.LBB143_52:
	addi r4, r4, -1
	addi r1, r1, 1
	addi r3, r3, 1
	beq r4, r0, .LBB143_44
.LBB143_53:
	ldbu r6, r3+0
	beq r6, r0, .LBB143_45
.LBB143_54:
	andi r7, r6, 223
	beq r7, r22, .LBB143_52
.LBB143_55:
	ldbu r5, r1+0
	beq r5, r17, .LBB143_52
.LBB143_56:
	beq r7, r19, .LBB143_51
.LBB143_57:
	bne r6, r18, .LBB143_52
.LBB143_58:
	andi r6, r5, 254
	beq r6, r23, .LBB143_52
.LBB143_59:
	andi r5, r5, 248
	beq r5, r24, .LBB143_52
	jal r0, .LBB143_45
.LBB143_60:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB143_82
.LBB143_61:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB143_86
.LBB143_62:
	bne r23, r0, .LBB143_64
.LBB143_63:
	add r3, r13, r0
	jal r31, dec_to_dbl
	add r20, r1, r0
	add r21, r2, r0
.LBB143_64:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	addi r4, sp, 68
	add r5, r20, r0
	add r6, r21, r0
	jal r31, pic_fedit
	bne r1, r0, .LBB143_67
.LBB143_65:
	beq r12, r0, .LBB143_67
.LBB143_66:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r0, 4
	addi r4, r0, 341
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	addi r4, sp, 68
	add r5, r20, r0
	add r6, r21, r0
	jal r31, pic_fedit
.LBB143_67:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	lui r3, %hi(fpm+17420)
	ldw r3, r3+%lo(fpm+17420)
	add r1, r15, r1
	ldbu r1, r1+0
	addi r4, r1, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB143_121
.LBB143_68:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB143_121
.LBB143_69:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB143_122
.LBB143_70:
	add r16, r0, r0
.LBB143_71:
	ble r13, r16, .LBB143_230
.LBB143_72:
	sub r13, r13, r16
	addi r12, r0, 32
.LBB143_73:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB143_73
	jal r0, .LBB143_230
.LBB143_74:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r14, .LBB143_95
	jal r0, .LBB143_89
.LBB143_75:
	addi r3, sp, 68
	addi r5, r0, 92
	add r4, r13, r0
	jal r31, memcpy
	ldw r4, sp+72
	addi r5, r0, 1
	blt r4, r5, .LBB143_125
.LBB143_76:
	addi r1, sp, 68
	addi r6, r1, 11
	add r1, r17, r0
.LBB143_77:
	add r3, r4, r0
	addi r4, r4, -1
	add r7, r6, r3
	ldbu r7, r7+0
	bne r7, r0, .LBB143_127
.LBB143_78:
	stw sp+72, r4
	bgtu r3, r5, .LBB143_77
	jal r0, .LBB143_126
.LBB143_79:
	addi r1, r0, 1
	blt r16, r1, .LBB143_81
.LBB143_80:
	ldbu r4, r17+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r16, r16, -1
	addi r17, r17, 1
	bne r16, r0, .LBB143_80
.LBB143_81:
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
	ldw r24, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1600
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1604
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1608
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1612
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1616
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1620
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1624
	jal r0, pli_put_skip
.LBB143_82:
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 68
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1144
	add r3, r15, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB143_86
.LBB143_83:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1144
	addi r1, r0, 1
	blt r12, r1, .LBB143_230
.LBB143_84:
	addi r13, sp, 68
.LBB143_85:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB143_85
	jal r0, .LBB143_230
.LBB143_86:
	addi r4, r0, 63
.LBB143_87:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB143_230
.LBB143_88:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r14, .LBB143_95
.LBB143_89:
	addi r3, r0, -1
	xor r3, r14, r3
	add r1, r1, r3
	ldw r3, r13+4
	bge r1, r3, .LBB143_95
.LBB143_90:
	addi r20, r13, 12
	add r1, r20, r1
	ldbu r21, r1+0
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
	bltu r21, r22, .LBB143_96
.LBB143_91:
	ldw r1, r13+4
	sgt r3, r1, r15
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r4, r0, 80
	add r5, r0, r0
.LBB143_92:
	beq r1, r5, .LBB143_182
.LBB143_93:
	add r6, r20, r5
	ldbu r7, r6+0
	bleu r7, r3, .LBB143_183
.LBB143_94:
	stb r6+0, r0
	addi r5, r5, 1
	bne r5, r4, .LBB143_92
	jal r0, .LBB143_96
.LBB143_95:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
.LBB143_96:
	ldw r1, r13+4
	addi r15, r0, 1
	blt r1, r15, .LBB143_100
.LBB143_97:
	addi r3, r13, 11
.LBB143_98:
	add r4, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB143_102
.LBB143_99:
	addi r1, r4, -1
	stw r13+4, r1
	bgtu r4, r15, .LBB143_98
	jal r0, .LBB143_101
.LBB143_100:
	bne r1, r0, .LBB143_102
.LBB143_101:
	stw r13+0, r0
.LBB143_102:
	addi r1, r18, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB143_106
.LBB143_103:
	blt r18, r15, .LBB143_230
.LBB143_104:
	addi r12, r0, 42
.LBB143_105:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_105
	jal r0, .LBB143_230
.LBB143_106:
	or  r1, r16, r17
	beq r1, r0, .LBB143_114
.LBB143_107:
	ble r19, r0, .LBB143_162
.LBB143_108:
	beq r17, r0, .LBB143_164
.LBB143_109:
	addi r1, r14, 2
	ble r18, r1, .LBB143_184
.LBB143_110:
	addi r1, r0, 17
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r4, r3, -2
	sub r1, r4, r14
	ble r1, r0, .LBB143_184
.LBB143_111:
	sub r4, r18, r4
	addi r5, r0, 3
	blt r4, r5, .LBB143_231
.LBB143_112:
	sub r3, r18, r3
	addi r5, r0, 66
	add r4, r0, r0
.LBB143_113:
	add r6, r4, r0
	addi r4, r4, 1
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1144
	add r6, r7, r6
	stb r6+0, r5
	bne r3, r4, .LBB143_113
	jal r0, .LBB143_232
.LBB143_114:
	addi r1, r0, 15
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r18, r3
	addi r4, r3, -1
	beq r1, r0, .LBB143_117
.LBB143_115:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1144
	addi r6, r0, 66
	add r7, r1, r0
.LBB143_116:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB143_116
.LBB143_117:
	beq r4, r0, .LBB143_175
.LBB143_118:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r1, r4, 1144
	add r4, r1, r18
	sub r1, r0, r3
	addi r3, r0, 90
	addi r5, r0, -1
.LBB143_119:
	add r6, r4, r1
	stb r6+0, r3
	addi r1, r1, 1
	bne r1, r5, .LBB143_119
	jal r0, .LBB143_174
.LBB143_120:
	add r14, r0, r0
	add r1, r17, r0
	jal r0, .LBB143_131
.LBB143_121:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB143_122:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r12, r1, r3
	addi r1, r0, 1
	blt r12, r1, .LBB143_230
.LBB143_123:
	addi r13, sp, 68
.LBB143_124:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB143_124
	jal r0, .LBB143_230
.LBB143_125:
	add r5, r0, r0
	add r1, r17, r0
	bne r4, r0, .LBB143_130
.LBB143_126:
	lui r4, %hi(.L.str.163)
	addi r4, r4, %lo(.L.str.163)
	addi r3, sp, 28
	jal r31, strcpy
	add r1, r17, r0
	add r14, r0, r0
	jal r0, .LBB143_131
.LBB143_127:
	addi r5, r0, 37
	sltu r5, r4, r5
	sub r5, r0, r5
	xori r4, r4, 37
	and r4, r4, r5
	xori r4, r4, 37
	addi r5, r4, 1
	addi r6, sp, 68
	add r6, r6, r3
	addi r6, r6, 11
	addi r7, sp, 28
.LBB143_128:
	ldbu r8, r6+0
	addi r8, r8, 48
	stb r7+0, r8
	addi r5, r5, -1
	addi r7, r7, 1
	addi r6, r6, -1
	bne r5, r0, .LBB143_128
.LBB143_129:
	addi r5, r4, 1
	add r4, r3, r0
.LBB143_130:
	addi r3, sp, 28
	add r3, r3, r5
	stb r3+0, r0
	ldw r3, sp+76
	addi r5, r0, -1
	xor r3, r3, r5
	add r14, r4, r3
.LBB143_131:
	beq r1, r0, .LBB143_133
.LBB143_132:
	ldw r5, r16+4
	ldw r4, r16+0
	flt.d r17, r20, r4
	jal r0, .LBB143_139
.LBB143_133:
	ldw r1, r13+0
	beq r1, r0, .LBB143_138
.LBB143_134:
	ldw r1, r13+4
	addi r17, r0, 1
	blt r1, r17, .LBB143_138
.LBB143_135:
	addi r3, r13, 12
.LBB143_136:
	ldbu r4, r3+0
	bne r4, r0, .LBB143_139
.LBB143_137:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB143_136
.LBB143_138:
	add r17, r0, r0
.LBB143_139:
	addi r23, r0, 1
	addi r1, sp, 28
	addi r20, r0, 48
	jal r0, .LBB143_141
.LBB143_140:
	addi r1, r1, 1
.LBB143_141:
	ldbu r3, r1+0
	beq r3, r20, .LBB143_140
.LBB143_142:
	beq r3, r0, .LBB143_144
.LBB143_143:
	add r23, r0, r0
	jal r0, .LBB143_140
.LBB143_144:
	addi r1, r0, -1
	sgt r1, r19, r1
	addi r3, r19, 1
	addi r13, r0, 1
	sgt r4, r15, r13
	sub r4, r0, r4
	xori r5, r15, 1
	and r4, r5, r4
	xori r4, r4, 1
	addi r15, r4, -1
	xor r3, r3, r4
	sub r1, r0, r1
	and r3, r3, r1
	xor r22, r4, r3
	xor r3, r19, r15
	and r16, r3, r1
	xori r1, r22, 33
	addi r3, r0, 33
	slt r3, r22, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r21, r1, 33
	addi r3, sp, 28
	jal r31, strlen
	blt r22, r13, .LBB143_149
.LBB143_145:
	add r3, r0, r0
	jal r0, .LBB143_147
.LBB143_146:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1528
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r21, r3, .LBB143_149
.LBB143_147:
	add r4, r20, r0
	bge r3, r1, .LBB143_146
.LBB143_148:
	addi r4, sp, 28
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB143_146
.LBB143_149:
	xor r16, r15, r16
	add r15, r0, r0
	add r19, r0, r0
	bne r23, r0, .LBB143_191
.LBB143_150:
	addi r3, sp, 28
	jal r31, strlen
	ble r1, r21, .LBB143_189
.LBB143_151:
	addi r1, sp, 28
	add r1, r1, r21
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB143_189
.LBB143_152:
	blt r22, r13, .LBB143_159
.LBB143_153:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1528
	addi r3, r1, -1
	addi r4, r0, 56
	add r1, r21, r0
.LBB143_154:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB143_188
.LBB143_155:
	stb r5+0, r20
	addi r1, r1, -1
	bgt r1, r0, .LBB143_154
.LBB143_156:
	beq r22, r13, .LBB143_159
.LBB143_157:
	add r1, r21, r0
.LBB143_158:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1528
	add r3, r3, r1
	ldbu r4, r3+-2
	stb r3+-1, r4
	addi r1, r1, -1
	bgt r1, r13, .LBB143_158
.LBB143_159:
	addi r1, r0, 49
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	stb r3+1528, r1
	addi r15, r14, 1
	jal r0, .LBB143_190
.LBB143_160:
	addi r12, sp, 68
.LBB143_161:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r12, r12, 1
	bne r14, r0, .LBB143_161
	jal r0, .LBB143_230
.LBB143_162:
	bne r18, r15, .LBB143_169
.LBB143_163:
	addi r4, r0, 42
	jal r0, .LBB143_87
.LBB143_164:
	addi r1, r14, 1
	ble r18, r1, .LBB143_186
.LBB143_165:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r14
	ble r3, r15, .LBB143_186
.LBB143_166:
	addi r3, r3, -2
	sub r1, r18, r1
	blt r1, r15, .LBB143_237
.LBB143_167:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1144
	addi r5, r0, 66
	add r6, r1, r0
.LBB143_168:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB143_168
	jal r0, .LBB143_238
.LBB143_169:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r18, r1
	beq r3, r0, .LBB143_172
.LBB143_170:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1144
	addi r5, r0, 66
.LBB143_171:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB143_171
.LBB143_172:
	sub r1, r0, r1
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1144
	add r3, r3, r18
	addi r4, r0, 45
	addi r5, r0, -1
.LBB143_173:
	add r6, r3, r1
	stb r6+0, r4
	addi r1, r1, 1
	bne r1, r5, .LBB143_173
.LBB143_174:
	add r1, r18, r1
.LBB143_175:
	addi r4, r1, 1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1144
	add r1, r3, r1
	addi r3, r0, 57
	stb r1+0, r3
.LBB143_176:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1144
	add r1, r3, r4
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 68
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1400
	add r4, r13, r0
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB143_180
.LBB143_177:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1400
	blt r12, r15, .LBB143_230
.LBB143_178:
	addi r13, sp, 68
.LBB143_179:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB143_179
	jal r0, .LBB143_230
.LBB143_180:
	addi r12, r0, 42
.LBB143_181:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_181
	jal r0, .LBB143_230
.LBB143_182:
	add r3, r20, r1
	addi r4, r0, 1
	stb r3+0, r4
	addi r1, r1, 1
	stw r13+4, r1
	jal r0, .LBB143_96
.LBB143_183:
	addi r1, r7, 1
	stb r6+0, r1
	jal r0, .LBB143_96
.LBB143_184:
	addi r12, r0, 42
.LBB143_185:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_185
	jal r0, .LBB143_230
.LBB143_186:
	addi r12, r0, 42
.LBB143_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_187
	jal r0, .LBB143_230
.LBB143_188:
	addi r3, r6, 1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1528
	add r1, r4, r1
	stb r1+-1, r3
.LBB143_189:
	add r15, r14, r0
.LBB143_190:
	add r19, r17, r0
.LBB143_191:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1528
	add r1, r1, r21
	stb r1+0, r0
	sub r1, r21, r16
	xori r3, r1, 1
	sgt r1, r1, r13
	sub r1, r0, r1
	and r1, r3, r1
	xori r1, r1, 1
	addi r17, r0, 0
	sne r3, r16, r17
	sub r3, r18, r3
	add r4, r16, r1
	add r4, r4, r19
	sub r3, r3, r4
	addi r4, r15, -100
	addi r5, r0, -200
	bgtu r4, r5, .LBB143_195
.LBB143_192:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB143_196
.LBB143_193:
	addi r4, r0, 4
	ble r3, r4, .LBB143_196
.LBB143_194:
	addi r3, r3, -5
	addi r14, r0, 3
	jal r0, .LBB143_204
.LBB143_195:
	addi r4, r0, 3
	bgt r3, r4, .LBB143_203
.LBB143_196:
	beq r12, r0, .LBB143_200
.LBB143_197:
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
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r12, .LBB143_200
.LBB143_198:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB143_199:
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
	bgt r1, r12, .LBB143_199
.LBB143_200:
	blt r18, r13, .LBB143_230
.LBB143_201:
	addi r12, r0, 42
.LBB143_202:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_202
	jal r0, .LBB143_230
.LBB143_203:
	addi r3, r3, -4
	addi r14, r0, 2
.LBB143_204:
	beq r3, r0, .LBB143_207
.LBB143_205:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1400
	addi r5, r0, 66
	add r6, r3, r0
.LBB143_206:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB143_206
.LBB143_207:
	beq r19, r0, .LBB143_209
.LBB143_208:
	addi r4, r3, 1
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1400
	add r3, r5, r3
	addi r5, r0, 45
	stb r3+0, r5
	jal r0, .LBB143_210
.LBB143_209:
	add r4, r3, r0
.LBB143_210:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1400
	add r6, r3, r4
	addi r3, r0, 57
	add r5, r0, r0
.LBB143_211:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB143_211
.LBB143_212:
	add r1, r4, r5
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1400
	add r6, r1, r6
	addi r7, r0, 86
	stb r6+0, r7
	beq r16, r0, .LBB143_218
.LBB143_213:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1400
	add r6, r1, r6
	addi r7, r0, 46
	stb r6+1, r7
	blt r16, r13, .LBB143_217
.LBB143_214:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1400
	add r4, r6, r4
	add r4, r4, r5
	add r5, r0, r0
.LBB143_215:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r16, r5, .LBB143_215
.LBB143_216:
	add r1, r1, r5
.LBB143_217:
	addi r1, r1, 2
	jal r0, .LBB143_219
.LBB143_218:
	addi r1, r1, 1
.LBB143_219:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r12, r3, 1400
	add r1, r12, r1
	stb r1+0, r0
	add r3, r12, r0
	jal r31, strlen
	addi r3, sp, 68
	add r4, r12, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB143_227
.LBB143_220:
	seq r1, r19, r17
	addi r1, r1, -1
	ori  r5, r1, 1
	addi r12, sp, 68
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1528
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1144
	add r3, r12, r0
	jal r31, pic_edit
	lui r1, 4
	addi r1, r1, 1036
	add r1, r12, r1
	ldw r12, r1+0
	blt r12, r13, .LBB143_223
.LBB143_221:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1144
.LBB143_222:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB143_222
.LBB143_223:
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, out_symbol
	slt r1, r15, r17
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
	addi r1, r3, 1136
	addi r1, r1, -1
	lui r3, 838861
	addi r3, r3, -819
	addi r5, r0, 10
	add r6, r14, r0
.LBB143_224:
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
	bgtu r7, r13, .LBB143_224
.LBB143_225:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1136
.LBB143_226:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r12, r12, 1
	bne r14, r0, .LBB143_226
	jal r0, .LBB143_230
.LBB143_227:
	blt r18, r13, .LBB143_230
.LBB143_228:
	addi r12, r0, 42
.LBB143_229:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB143_229
.LBB143_230:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r24, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1600
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1604
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1608
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1612
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1616
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1620
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1624
	jalr r0, r31, 0
.LBB143_231:
	add r4, r0, r0
.LBB143_232:
	addi r5, r0, 45
.LBB143_233:
	addi r3, r4, 1
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1144
	add r4, r6, r4
	stb r4+0, r5
	addi r1, r1, -1
	add r4, r3, r0
	bne r1, r0, .LBB143_233
.LBB143_234:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r1, r4, 1144
	add r1, r1, r3
	addi r4, r0, 57
	stb r1+0, r4
	addi r5, r0, 86
	stb r1+1, r5
	addi r5, r0, 46
	stb r1+2, r5
	add r5, r0, r0
.LBB143_235:
	add r6, r1, r5
	stb r6+3, r4
	addi r5, r5, 1
	bne r19, r5, .LBB143_235
.LBB143_236:
	add r1, r3, r5
	addi r4, r1, 3
	jal r0, .LBB143_176
.LBB143_237:
	add r1, r0, r0
.LBB143_238:
	beq r3, r0, .LBB143_241
.LBB143_239:
	addi r4, r0, 90
.LBB143_240:
	add r5, r1, r0
	addi r1, r1, 1
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1144
	add r5, r6, r5
	stb r5+0, r4
	addi r3, r3, -1
	bne r3, r0, .LBB143_240
.LBB143_241:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1144
	add r5, r3, r1
	addi r3, r0, 57
	stb r5+0, r3
	addi r4, r0, 86
	stb r5+1, r4
	addi r4, r1, 3
	addi r1, r0, 46
	stb r5+2, r1
.LBB143_242:
	add r1, r4, r0
	addi r4, r4, 1
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1144
	add r1, r5, r1
	stb r1+0, r3
	addi r19, r19, -1
	bne r19, r0, .LBB143_242
	jal r0, .LBB143_176
.Lfunc_end143:
	.size	eout, .Lfunc_end143-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI143_0,@object
.LJTI143_0:
	.word	.LBB143_2
	.word	.LBB143_29
	.word	.LBB143_15
	.word	.LBB143_24
	.word	.LBB143_8
	.word	.LBB143_36
	.size	.LJTI143_0, 24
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
	slli r1, r6, 16
	srai r1, r1, 24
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
	beq r3, r0, .LBB144_4
.LBB144_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB144_2:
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
	bgtu r9, r8, .LBB144_2
.LBB144_3:
	addi r3, r7, 1
	jal r0, .LBB144_5
.LBB144_4:
	addi r3, r0, 1
.LBB144_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB144_11
.LBB144_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB144_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB144_7
.LBB144_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB144_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB144_12
.LBB144_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB144_9
.LBB144_11:
	stw sp+128, r0
.LBB144_12:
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
	blt r5, r4, .LBB144_15
.LBB144_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB144_14:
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
	bgtu r8, r4, .LBB144_14
	jal r0, .LBB144_16
.LBB144_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB144_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB144_19
.LBB144_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB144_18:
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
	bne r4, r10, .LBB144_18
.LBB144_19:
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
.Lfunc_end144:
	.size	pli_eout_dec, .Lfunc_end144-pli_eout_dec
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
	slli r1, r6, 16
	srai r1, r1, 24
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
	beq r3, r0, .LBB145_4
.LBB145_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB145_2:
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
	bgtu r7, r6, .LBB145_2
.LBB145_3:
	addi r3, r5, 1
	jal r0, .LBB145_5
.LBB145_4:
	addi r3, r0, 1
.LBB145_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+96, r3
	beq r16, r0, .LBB145_11
.LBB145_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB145_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB145_7
.LBB145_8:
	addi r1, sp, 92
	addi r1, r1, 11
	addi r4, r0, 1
.LBB145_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB145_12
.LBB145_10:
	addi r3, r5, -1
	stw sp+96, r3
	bgtu r5, r4, .LBB145_9
.LBB145_11:
	stw sp+92, r0
.LBB145_12:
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
	blt r5, r4, .LBB145_15
.LBB145_13:
	addi r1, sp, 184
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB145_14:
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
	bgtu r8, r4, .LBB145_14
	jal r0, .LBB145_16
.LBB145_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB145_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB145_19
.LBB145_17:
	addi r4, r9, -1
	addi r5, sp, 28
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB145_18:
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
	bne r4, r10, .LBB145_18
.LBB145_19:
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
.Lfunc_end145:
	.size	pli_eout_pic, .Lfunc_end145-pli_eout_pic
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
	blt r5, r4, .LBB146_3
.LBB146_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB146_2:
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
	bgtu r8, r4, .LBB146_2
	jal r0, .LBB146_4
.LBB146_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB146_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB146_7
.LBB146_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB146_6:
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
	bne r4, r10, .LBB146_6
.LBB146_7:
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
.Lfunc_end146:
	.size	pli_eout_flt, .Lfunc_end146-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI147_0,@object
.LCPI147_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI147_0, 8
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
	lui r1, %hi(.LCPI147_0)
	addi r1, r1, %lo(.LCPI147_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB147_2
.LBB147_1:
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
.LBB147_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.162)
	addi r5, r5, %lo(.L.str.162)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB147_4
.LBB147_3:
	addi r3, r3, 1
.LBB147_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB147_3
.LBB147_5:
	beq r6, r0, .LBB147_8
.LBB147_6:
	beq r6, r4, .LBB147_8
.LBB147_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB147_3
.LBB147_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB147_10
.LBB147_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB147_11
.LBB147_10:
	add r12, r0, r0
.LBB147_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB147_14
.LBB147_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB147_18
.LBB147_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB147_1
.LBB147_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB147_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB147_17
.LBB147_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB147_15
.LBB147_17:
	stw r11+8, r0
.LBB147_18:
	blt r1, r3, .LBB147_22
.LBB147_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB147_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB147_23
.LBB147_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB147_20
.LBB147_22:
	ldw r4, r11+4
	blt r4, r3, .LBB147_26
.LBB147_23:
	addi r1, r11, 11
.LBB147_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB147_1
.LBB147_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB147_24
	jal r0, .LBB147_27
.LBB147_26:
	bne r4, r0, .LBB147_1
.LBB147_27:
	stw r11+0, r0
	jal r0, .LBB147_1
.Lfunc_end147:
	.size	dec_from_dbl, .Lfunc_end147-dec_from_dbl
                                        # -- End function
	.globl	pli_eout_fltpic                 # -- Begin function pli_eout_fltpic
	.p2align	2
	.type	pli_eout_fltpic,@function
pli_eout_fltpic:                        # @pli_eout_fltpic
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
	stw sp+272, r18
	stw sp+268, r19
	stw sp+264, r20
	add r11, r9, r0
	add r12, r8, r0
	add r15, r7, r0
	add r17, r6, r0
	add r16, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
	addi r18, sp, 80
	add r3, r18, r0
	jal r31, dec_from_dbl
	addi r1, r0, 332
	mul r1, r15, r1
	addi r1, r1, 99
	lui r3, 335544
	addi r3, r3, 1311
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 5
	add r20, r1, r3
	addi r19, sp, 172
	addi r5, r0, 92
	add r3, r19, r0
	add r4, r18, r0
	jal r31, memcpy
	add r3, r19, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+176
	addi r4, r0, 1
	blt r5, r4, .LBB148_3
.LBB148_1:
	addi r1, sp, 172
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB148_2:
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
	bgtu r8, r4, .LBB148_2
	jal r0, .LBB148_4
.LBB148_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB148_4:
	addi r5, r0, 64
	slt r5, r20, r5
	sub r5, r0, r5
	xori r6, r20, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 16
	blt r15, r4, .LBB148_7
.LBB148_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB148_6:
	srl lr, r1, r4
	xori r18, r4, 31
	sll r18, r6, r18
	or  lr, lr, r18
	addi r18, r4, -32
	srl r18, r3, r18
	xor r18, r18, lr
	sgtu r19, r4, r7
	and r18, r18, r19
	xor lr, lr, r18
	andi lr, lr, 1
	seq lr, lr, r8
	xori lr, lr, 49
	stb r5+0, lr
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r10, .LBB148_6
.LBB148_7:
	addi sp, sp, -16
	stw sp+4, r17
	stw sp+0, r16
	stw sp+8, r15
	addi r5, sp, 96
	addi r8, sp, 32
	addi r10, r0, 1
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, eout
	addi sp, sp, 16
	ldw r20, sp+264
	ldw r19, sp+268
	ldw r18, sp+272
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
.Lfunc_end148:
	.size	pli_eout_fltpic, .Lfunc_end148-pli_eout_fltpic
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
	addi r3, r1, -1
	addi r4, r0, 2
	bgeu r3, r4, .LBB149_3
.LBB149_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB149_15
.LBB149_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
	jal r0, .LBB149_15
.LBB149_3:
	addi r3, r0, 3
	bne r1, r3, .LBB149_15
.LBB149_4:
	ldw r16, r13+12
	beq r16, r0, .LBB149_1
.LBB149_5:
	add r3, r16, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r1, r3, .LBB149_1
.LBB149_6:
	addi r4, r0, 87
	addi r5, r0, 57
	addi r6, r0, 65
	addi r7, r0, 88
	addi r8, r0, 97
	addi r9, r0, 120
	add r10, r0, r0
	jal r0, .LBB149_8
.LBB149_7:
	addi r1, r1, -1
	addi r16, r16, 1
	beq r1, r0, .LBB149_14
.LBB149_8:
	ldbu lr, r16+0
	ble lr, r4, .LBB149_12
.LBB149_9:
	add r10, r3, r0
	beq lr, r7, .LBB149_7
.LBB149_10:
	add r10, r3, r0
	beq lr, r8, .LBB149_7
.LBB149_11:
	add r10, r3, r0
	beq lr, r9, .LBB149_7
	jal r0, .LBB149_1
.LBB149_12:
	beq lr, r5, .LBB149_7
.LBB149_13:
	add r10, r3, r0
	beq lr, r6, .LBB149_7
	jal r0, .LBB149_1
.LBB149_14:
	beq r10, r0, .LBB149_1
.LBB149_15:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB149_27
.LBB149_16:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB149_22
.LBB149_17:
	blt r11, r16, .LBB149_22
.LBB149_18:
	addi r3, r0, 48
	add r4, r0, r0
.LBB149_19:
	add r5, r12, r4
	ldbu r5, r5+0
	andi r6, r5, 254
	bne r6, r3, .LBB149_24
.LBB149_20:
	addi r6, r4, 1
	add r4, r1, r4
	stb r4+0, r5
	add r4, r6, r0
	bne r11, r6, .LBB149_19
.LBB149_21:
	add r9, r11, r0
.LBB149_22:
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
.LBB149_23:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB149_24:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.80)
	addi r7, r7, %lo(.L.str.80)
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
	ble r1, r11, .LBB149_23
.LBB149_25:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB149_26:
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
	bgt r1, r11, .LBB149_26
	jal r0, .LBB149_23
.LBB149_27:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.79)
	addi r4, r4, %lo(.L.str.79)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end149:
	.size	pli_eout_char, .Lfunc_end149-pli_eout_char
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
	beq r1, r0, .LBB150_9
.LBB150_1:
	add r14, r1, r0
	blt r11, r16, .LBB150_7
.LBB150_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB150_3:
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
	bne r11, r5, .LBB150_3
.LBB150_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB150_8
.LBB150_5:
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
.LBB150_6:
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
	bne r15, r0, .LBB150_6
	jal r0, .LBB150_8
.LBB150_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB150_8:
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
.LBB150_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.79)
	addi r4, r4, %lo(.L.str.79)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end150:
	.size	pli_eout_bits, .Lfunc_end150-pli_eout_bits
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
	beq r4, r3, .LBB151_7
.LBB151_1:
	beq r5, r0, .LBB151_7
.LBB151_2:
	lui r7, %hi(.L.str.81)
	addi r7, r7, %lo(.L.str.81)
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
	ble r1, r11, .LBB151_5
.LBB151_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB151_4:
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
	bgt r1, r11, .LBB151_4
.LBB151_5:
	add r12, r0, r0
.LBB151_6:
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
.LBB151_7:
	addi r1, r0, 1
	beq r5, r1, .LBB151_14
.LBB151_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB151_14
.LBB151_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB151_5
.LBB151_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI151_0)
	addi r4, r4, %lo(.LJTI151_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB151_11:
	addi r1, r0, 1
	blt r13, r1, .LBB151_5
.LBB151_12:
	addi r14, r0, 32
.LBB151_13:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB151_13
	jal r0, .LBB151_6
.LBB151_14:
	addi r1, r0, 16
	beq r4, r1, .LBB151_31
.LBB151_15:
	addi r1, r0, 12
	beq r4, r1, .LBB151_25
.LBB151_16:
	bne r4, r3, .LBB151_43
.LBB151_17:
	addi r1, r0, 1
	blt r13, r1, .LBB151_5
.LBB151_18:
	addi r16, r0, -2
	addi r12, r0, -1
	add r15, r0, r0
	jal r0, .LBB151_21
.LBB151_19:
	addi r15, r15, -1
.LBB151_20:
	addi r15, r15, 1
	bge r15, r13, .LBB151_5
.LBB151_21:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB151_19
.LBB151_22:
	bne r1, r12, .LBB151_20
.LBB151_23:
	beq r15, r0, .LBB151_46
.LBB151_24:
	lui r7, %hi(.L.str.82)
	addi r7, r7, %lo(.L.str.82)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r14, r0
	add r6, r0, r0
	jal r31, pli_raise
	jal r0, .LBB151_6
.LBB151_25:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB151_28
.LBB151_26:
	addi r12, r12, -1
.LBB151_27:
	ble r12, r0, .LBB151_5
.LBB151_28:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB151_26
.LBB151_29:
	bne r1, r14, .LBB151_27
.LBB151_30:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB151_5
.LBB151_31:
	add r3, r11, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB151_46
.LBB151_32:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r13, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB151_38
.LBB151_33:
	ldw r1, r11+140
	blt r1, r13, .LBB151_39
.LBB151_34:
	addi r14, r0, -2
.LBB151_35:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r14, .LBB151_38
.LBB151_36:
	bne r1, r12, .LBB151_35
.LBB151_37:
	add r3, r11, r0
	jal r31, end_of_data
.LBB151_38:
	add r1, r0, r0
.LBB151_39:
	addi r3, r13, -1
	bge r1, r3, .LBB151_5
.LBB151_40:
	xor r1, r1, r12
	add r13, r1, r13
	addi r14, r0, -3
.LBB151_41:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r14, .LBB151_5
.LBB151_42:
	add r3, r11, r0
	jal r31, in_next
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB151_41
	jal r0, .LBB151_6
.LBB151_43:
	lui r7, %hi(.L.str.83)
	addi r7, r7, %lo(.L.str.83)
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
	ble r1, r11, .LBB151_5
.LBB151_44:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB151_45:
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
	bgt r1, r11, .LBB151_45
	jal r0, .LBB151_5
.LBB151_46:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB151_6
.LBB151_47:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB151_5
.LBB151_48:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, pli_put_line
	jal r0, .LBB151_5
.LBB151_49:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB151_5
.LBB151_50:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB151_5
.LBB151_51:
	blt r13, r1, .LBB151_53
.LBB151_52:
	ldw r3, r11+12
	ble r13, r3, .LBB151_54
.LBB151_53:
	add r13, r1, r0
.LBB151_54:
	ldw r1, r11+0
	addi r14, r13, -1
	bge r1, r14, .LBB151_57
.LBB151_55:
	addi r13, r0, 32
.LBB151_56:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB151_56
	jal r0, .LBB151_6
.LBB151_57:
	bltu r1, r13, .LBB151_5
.LBB151_58:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r14, .LBB151_5
.LBB151_59:
	addi r13, r0, 32
.LBB151_60:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB151_60
	jal r0, .LBB151_6
.Lfunc_end151:
	.size	pli_fmt_ctl, .Lfunc_end151-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI151_0,@object
.LJTI151_0:
	.word	.LBB151_11
	.word	.LBB151_50
	.word	.LBB151_48
	.word	.LBB151_49
	.word	.LBB151_47
	.word	.LBB151_51
	.size	.LJTI151_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB152_27
.LBB152_1:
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
	blt r1, r12, .LBB152_6
.LBB152_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB152_4
.LBB152_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB152_7
.LBB152_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB152_3
.LBB152_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB152_3
.LBB152_6:
	add r5, r0, r0
.LBB152_7:
	bge r5, r13, .LBB152_13
.LBB152_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB152_26
.LBB152_9:
	ldw r3, r11+28
	beq r3, r12, .LBB152_26
.LBB152_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB152_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB152_23
.LBB152_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB152_11
	jal r0, .LBB152_26
.LBB152_13:
	blt r13, r12, .LBB152_26
.LBB152_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB152_16
.LBB152_15:
	addi r16, r16, 1
	beq r16, r13, .LBB152_26
.LBB152_16:
	ldw r1, r11+24
	blt r1, r12, .LBB152_15
.LBB152_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB152_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB152_20
.LBB152_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB152_18
	jal r0, .LBB152_15
.LBB152_20:
	blt r5, r0, .LBB152_15
.LBB152_21:
	addi r17, r5, -1
.LBB152_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB152_22
	jal r0, .LBB152_15
.LBB152_23:
	blt r5, r0, .LBB152_26
.LBB152_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB152_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB152_25
.LBB152_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB152_27:
	jalr r0, r31, 0
.Lfunc_end152:
	.size	tab, .Lfunc_end152-tab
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
	add r11, r3, r0
	ldw r24, r4+0
	addi r1, r0, 6
	bne r24, r1, .LBB153_5
.LBB153_1:
	ldw r1, r11+168
	beq r1, r0, .LBB153_19
.LBB153_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.161)
	addi r7, r7, %lo(.L.str.161)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r17, r0, -1
	ble r1, r11, .LBB153_185
.LBB153_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB153_4:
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
	bgt r1, r11, .LBB153_4
	jal r0, .LBB153_185
.LBB153_5:
	ldw fp, r4+8
	ldw r15, r4+12
	ldw r18, r4+16
	addi r22, r0, 3
	bne r24, r22, .LBB153_15
.LBB153_6:
	add r3, r15, r0
	jal r31, strlen
	add r14, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB153_26
.LBB153_7:
	addi r3, r0, 87
	addi r4, r0, 57
	addi r5, r0, 65
	addi r6, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r10, r0, r0
	add r9, r0, r0
	jal r0, .LBB153_9
.LBB153_8:
	addi r9, r9, 1
	beq r14, r9, .LBB153_25
.LBB153_9:
	add lr, r15, r9
	ldbu lr, lr+0
	ble lr, r3, .LBB153_13
.LBB153_10:
	add r10, r1, r0
	beq lr, r6, .LBB153_8
.LBB153_11:
	add r10, r1, r0
	beq lr, r7, .LBB153_8
.LBB153_12:
	add r10, r1, r0
	beq lr, r8, .LBB153_8
	jal r0, .LBB153_26
.LBB153_13:
	beq lr, r4, .LBB153_8
.LBB153_14:
	add r10, r1, r0
	beq lr, r5, .LBB153_8
	jal r0, .LBB153_26
.LBB153_15:
	ldw r14, r4+4
	addi r26, r0, -1
	bgt r14, r26, .LBB153_35
.LBB153_16:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.167)
	addi r7, r7, %lo(.L.str.167)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB153_180
.LBB153_17:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB153_18:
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
	bgt r1, r11, .LBB153_18
	jal r0, .LBB153_180
.LBB153_19:
	add r3, r11, r0
	jal r31, in_peek
	addi r17, r0, -1
	beq r1, r17, .LBB153_31
.LBB153_20:
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	addi r1, r0, -3
	bleu r14, r1, .LBB153_50
.LBB153_21:
	add r15, r0, r0
.LBB153_22:
	addi r5, r15, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r14, %hi(tokb)
	ldw r1, r14+%lo(tokb)
	blt r5, r4, .LBB153_24
.LBB153_23:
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
	beq r1, r0, .LBB153_54
.LBB153_24:
	add r3, r1, r15
	stb r3+0, r0
	stw r13+0, r1
	stw r12+0, r15
	jal r0, .LBB153_48
.LBB153_25:
	bne r10, r0, .LBB153_34
.LBB153_26:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB153_32
.LBB153_27:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB153_180
.LBB153_28:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	lui r3, %hi(fpm+17420)
	ldw r3, r3+%lo(fpm+17420)
	add r1, r15, r1
	ldbu r1, r1+0
	addi r4, r1, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB153_175
.LBB153_29:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB153_175
.LBB153_30:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB153_176
.LBB153_31:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB153_185
.LBB153_32:
	addi r3, sp, 68
	add r4, r15, r0
	add r5, r14, r0
	jal r31, pic_parse
	beq r1, r0, .LBB153_180
.LBB153_33:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 68
	add r1, r3, r1
	ldw r14, r1+0
.LBB153_34:
	addi r26, r0, -1
	ble r14, r26, .LBB153_16
.LBB153_35:
	beq r14, r0, .LBB153_49
.LBB153_36:
	addi r17, r0, -2
	lui r20, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r27, r0, 0
	add r16, r0, r0
	add r21, r0, r0
	jal r0, .LBB153_39
.LBB153_37:
	addi r4, r16, 1
	add r3, r3, r16
	stb r3+0, r1
	addi r21, r21, 1
	add r16, r4, r0
.LBB153_38:
	bge r21, r14, .LBB153_43
.LBB153_39:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r17, .LBB153_38
.LBB153_40:
	beq r1, r26, .LBB153_55
.LBB153_41:
	addi r5, r16, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB153_37
.LBB153_42:
	seq r5, r4, r27
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r20+%lo(tokcap), r4
	add r23, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r23, r0
	stw r19+%lo(tokb), r3
	bne r3, r0, .LBB153_37
	jal r0, .LBB153_54
.LBB153_43:
	ldw r1, r19+%lo(tokb)
	add r1, r1, r16
	stb r1+0, r0
	lui r28, %hi(ein.vcap)
	ldw r1, r28+%lo(ein.vcap)
	slli r3, r16, 2
	addi r4, r3, 80
	lui r25, %hi(ein.vb)
	bge r1, r4, .LBB153_45
.LBB153_44:
	stw r28+%lo(ein.vcap), r4
	ldw r3, r25+%lo(ein.vb)
	jal r31, realloc
	stw r25+%lo(ein.vb), r1
	beq r1, r0, .LBB153_54
.LBB153_45:
	addi r17, r16, 1
	add r3, r17, r0
	jal r31, malloc
	beq r1, r0, .LBB153_54
.LBB153_46:
	add r14, r1, r0
	ldw r4, r19+%lo(tokb)
	add r3, r1, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 68
	addi r3, r0, 4
	bne r24, r3, .LBB153_59
.LBB153_47:
	ldw r3, r25+%lo(ein.vb)
	add r4, r14, r0
	add r5, r16, r0
	jal r31, memcpy
	stw r12+0, r16
	ldw r1, r25+%lo(ein.vb)
	stw r13+0, r1
	add r3, r14, r0
	jal r31, free
.LBB153_48:
	addi r17, r0, 1
	jal r0, .LBB153_184
.LBB153_49:
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r13+0, r1
	stw r12+0, r0
	addi r1, r0, 5
	seq r1, r24, r1
	addi r3, r0, 4
	seq r3, r24, r3
	sub r3, r0, r3
	andi r3, r3, 2
	xori r4, r3, 3
	sub r1, r0, r1
	addi r3, r3, 1
	and r1, r3, r1
	xor r17, r4, r1
	jal r0, .LBB153_184
.LBB153_50:
	lui r16, %hi(tokcap)
	lui r17, %hi(tokb)
	addi r18, r0, -2
	addi r19, r0, 0
	add r20, r0, r0
	jal r0, .LBB153_52
.LBB153_51:
	addi r15, r20, 1
	add r1, r1, r20
	stb r1+0, r14
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	add r20, r15, r0
	bgeu r1, r18, .LBB153_22
.LBB153_52:
	addi r4, r20, 2
	ldw r3, r16+%lo(tokcap)
	ldw r1, r17+%lo(tokb)
	blt r4, r3, .LBB153_51
.LBB153_53:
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
	bne r1, r0, .LBB153_51
.LBB153_54:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.121)
	addi r4, r4, %lo(.L.str.121)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB153_55:
	beq r21, r0, .LBB153_179
.LBB153_56:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.168)
	addi r7, r7, %lo(.L.str.168)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB153_180
.LBB153_57:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB153_58:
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
	bgt r1, r11, .LBB153_58
	jal r0, .LBB153_180
.LBB153_59:
	stw sp+36, fp
	lui r3, 4
	stw sp+32, r3
	addi r3, r3, 1036
	add r1, r1, r3
	ldw r1, r1+0
	stw sp+40, r1
	addi r4, r0, 1
	sgt r1, r18, r4
	sub r1, r0, r1
	xori r3, r18, 1
	and r1, r3, r1
	xori r1, r1, 1
	stw sp+48, r4
	sll r3, r4, r1
	stw sp+60, r3
	stw sp+56, r1
	addi r1, r1, -1
	stw sp+52, r1
	addi r1, r24, -1
	stw sp+64, r1
	addi r17, r0, 2
	addi fp, r0, 32
	addi r1, r0, 45
	stw sp+44, r1
	add r19, r14, r0
	lui r21, %hi(.L.str.123)
	addi r21, r21, %lo(.L.str.123)
	ldw r1, sp+64
	bltu r1, r17, .LBB153_106
.LBB153_60:
	beq r24, r22, .LBB153_65
.LBB153_61:
	addi r1, r0, 5
	bne r24, r1, .LBB153_129
.LBB153_62:
	add r18, r0, r0
	addi r1, r0, 1
	blt r16, r1, .LBB153_75
.LBB153_63:
	add r1, r19, r18
	ldbu r1, r1+0
	bne r1, fp, .LBB153_75
.LBB153_64:
	addi r18, r18, 1
	bne r16, r18, .LBB153_63
	jal r0, .LBB153_181
.LBB153_65:
	add r3, r15, r0
	jal r31, strlen
	add r20, r1, r0
	addi r1, r0, 1
	blt r20, r1, .LBB153_86
.LBB153_66:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB153_69
.LBB153_67:
	add r4, r1, r0
	bne r5, r6, .LBB153_86
.LBB153_68:
	addi r3, r3, 1
	beq r20, r3, .LBB153_83
.LBB153_69:
	add r5, r15, r3
	ldbu r5, r5+0
	addi r6, r0, 87
	ble r5, r6, .LBB153_73
.LBB153_70:
	addi r6, r0, 88
	add r4, r1, r0
	beq r5, r6, .LBB153_68
.LBB153_71:
	addi r6, r0, 97
	add r4, r1, r0
	beq r5, r6, .LBB153_68
.LBB153_72:
	addi r6, r0, 120
	jal r0, .LBB153_67
.LBB153_73:
	addi r6, r0, 57
	beq r5, r6, .LBB153_68
.LBB153_74:
	addi r6, r0, 65
	jal r0, .LBB153_67
.LBB153_75:
	bge r18, r16, .LBB153_88
.LBB153_76:
	add r23, r0, r0
.LBB153_77:
	add r1, r19, r18
	ldbu r3, r1+0
	beq r3, fp, .LBB153_100
.LBB153_78:
	jal r31, toupper
	add r20, r1, r0
	add r3, r21, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r27
	sne r4, r20, r27
	sub r1, r1, r21
	xor r1, r1, r26
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r3, r1, r26
	blt r3, r0, .LBB153_129
.LBB153_79:
	ldw r1, sp+60
	bge r3, r1, .LBB153_129
.LBB153_80:
	ldw r4, r25+%lo(ein.vb)
	ldw r1, sp+56
	add r1, r23, r1
	add r4, r4, r23
	ldw r5, sp+52
.LBB153_81:
	srl r6, r3, r5
	andi r6, r6, 1
	seq r6, r6, r27
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r26, .LBB153_81
.LBB153_82:
	addi r18, r18, 1
	add r23, r1, r0
	bne r18, r16, .LBB153_77
	jal r0, .LBB153_182
.LBB153_83:
	beq r4, r0, .LBB153_86
.LBB153_84:
	bne r16, r20, .LBB153_129
.LBB153_85:
	add r1, r0, r0
	jal r0, .LBB153_91
.LBB153_86:
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB153_98
.LBB153_87:
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fparse
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	ldw r6, r25+%lo(ein.vb)
	add r4, r19, r0
	add r5, r16, r0
	jal r31, pic_fvalid
	beq r1, r0, .LBB153_129
	jal r0, .LBB153_201
.LBB153_88:
	add r1, r0, r0
	jal r0, .LBB153_101
.LBB153_89:
	addi r3, r4, -91
	andi r3, r3, 255
	addi r4, r0, 230
	bltu r3, r4, .LBB153_129
.LBB153_90:
	addi r1, r1, 1
	beq r16, r1, .LBB153_105
.LBB153_91:
	add r3, r15, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB153_129
.LBB153_92:
	andi r5, r3, 223
	addi r4, r0, 88
	beq r5, r4, .LBB153_90
.LBB153_93:
	add r4, r19, r1
	ldbu r4, r4+0
	beq r4, fp, .LBB153_90
.LBB153_94:
	addi r6, r0, 65
	beq r5, r6, .LBB153_89
.LBB153_95:
	addi r5, r0, 57
	bne r3, r5, .LBB153_90
.LBB153_96:
	andi r3, r4, 254
	addi r5, r0, 56
	beq r3, r5, .LBB153_90
.LBB153_97:
	andi r3, r4, 248
	addi r4, r0, 48
	beq r3, r4, .LBB153_90
	jal r0, .LBB153_129
.LBB153_98:
	ldw r1, sp+40
	bne r16, r1, .LBB153_129
.LBB153_99:
	addi r3, sp, 68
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
	add r4, r19, r0
	ldw r5, sp+40
	jal r31, pic_valid
	beq r1, r0, .LBB153_129
	jal r0, .LBB153_204
.LBB153_100:
	add r1, r23, r0
.LBB153_101:
	bge r18, r16, .LBB153_104
.LBB153_102:
	add r3, r19, r18
	ldbu r3, r3+0
	bne r3, fp, .LBB153_104
.LBB153_103:
	addi r18, r18, 1
	bne r16, r18, .LBB153_102
	jal r0, .LBB153_182
.LBB153_104:
	bne r18, r16, .LBB153_129
	jal r0, .LBB153_182
.LBB153_105:
	add r1, r15, r16
	ldbu r1, r1+0
	bne r1, r0, .LBB153_129
	jal r0, .LBB153_215
.LBB153_106:
	ldw r1, r28+%lo(ein.vcap)
	slli r3, r16, 1
	addi r4, r3, 300
	ldw r3, r25+%lo(ein.vb)
	bge r1, r4, .LBB153_108
.LBB153_107:
	stw r28+%lo(ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r25+%lo(ein.vb), r1
.LBB153_108:
	ldw r1, sp+48
	blt r16, r1, .LBB153_112
.LBB153_109:
	add r4, r0, r0
.LBB153_110:
	add r1, r19, r4
	ldbu r1, r1+0
	bne r1, fp, .LBB153_113
.LBB153_111:
	addi r4, r4, 1
	bne r16, r4, .LBB153_110
	jal r0, .LBB153_177
.LBB153_112:
	add r4, r0, r0
.LBB153_113:
	beq r4, r16, .LBB153_177
.LBB153_114:
	add r1, r19, r4
	ldbu r1, r1+0
	ldw r5, sp+44
	beq r1, r5, .LBB153_116
.LBB153_115:
	addi r5, r0, 43
	bne r1, r5, .LBB153_117
.LBB153_116:
	ldw r5, sp+44
	sne r5, r1, r5
	addi r4, r4, 1
	blt r4, r16, .LBB153_118
	jal r0, .LBB153_129
.LBB153_117:
	ldw r5, sp+48
	bge r4, r16, .LBB153_129
.LBB153_118:
	add r1, r0, r0
	add r6, r0, r0
	add r9, r0, r0
	jal r0, .LBB153_121
.LBB153_119:
	addi r7, r1, 1
	addi r18, sp, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r8, r18, 1152
	add r1, r8, r1
	stb r1+0, r10
	add r1, r7, r0
.LBB153_120:
	addi r4, r4, 1
	beq r16, r4, .LBB153_128
.LBB153_121:
	add r7, r19, r4
	ldbu r10, r7+0
	andi r7, r10, 254
	addi r8, r0, 56
	beq r7, r8, .LBB153_125
.LBB153_122:
	andi lr, r10, 248
	addi r7, r0, 48
	beq lr, r7, .LBB153_125
.LBB153_123:
	bne r6, r0, .LBB153_149
.LBB153_124:
	addi lr, r0, 46
	beq r10, lr, .LBB153_126
	jal r0, .LBB153_149
.LBB153_125:
	addi r7, r0, 46
	bne r10, r7, .LBB153_127
.LBB153_126:
	addi r6, r0, 1
	addi r7, r0, 59
	bgt r1, r7, .LBB153_120
	jal r0, .LBB153_119
.LBB153_127:
	addi r9, r9, 1
	sne r6, r6, r27
	addi r7, r0, 59
	bgt r1, r7, .LBB153_120
	jal r0, .LBB153_119
.LBB153_128:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r4, r7, 1152
	add r4, r4, r1
	stb r4+0, r0
	bne r9, r0, .LBB153_187
.LBB153_129:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1152, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r16
	addi r1, r0, 2
	beq r24, r1, .LBB153_132
.LBB153_130:
	addi r1, r0, 5
	bne r24, r1, .LBB153_133
.LBB153_131:
	addi r5, r0, 610
	jal r0, .LBB153_147
.LBB153_132:
	addi r5, r0, 607
	jal r0, .LBB153_147
.LBB153_133:
	addi r1, r0, 3
	bne r24, r1, .LBB153_143
.LBB153_134:
	add r3, r15, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r1, r3, .LBB153_146
.LBB153_135:
	add r4, r15, r0
	add r5, r0, r0
	jal r0, .LBB153_137
.LBB153_136:
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB153_144
.LBB153_137:
	ldbu r6, r4+0
	addi r7, r0, 87
	ble r6, r7, .LBB153_141
.LBB153_138:
	addi r7, r0, 88
	add r5, r3, r0
	beq r6, r7, .LBB153_136
.LBB153_139:
	addi r7, r0, 97
	add r5, r3, r0
	beq r6, r7, .LBB153_136
.LBB153_140:
	addi r7, r0, 120
	add r5, r3, r0
	beq r6, r7, .LBB153_136
	jal r0, .LBB153_146
.LBB153_141:
	addi r7, r0, 57
	beq r6, r7, .LBB153_136
.LBB153_142:
	addi r7, r0, 65
	add r5, r3, r0
	beq r6, r7, .LBB153_136
	jal r0, .LBB153_146
.LBB153_143:
	addi r5, r0, 604
	jal r0, .LBB153_147
.LBB153_144:
	beq r5, r0, .LBB153_146
.LBB153_145:
	addi r5, r0, 625
	jal r0, .LBB153_147
.LBB153_146:
	addi r5, r0, 622
.LBB153_147:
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
	beq r1, r0, .LBB153_186
.LBB153_148:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1152
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1136
	ldw r1, sp+64
	bgeu r1, r17, .LBB153_60
	jal r0, .LBB153_106
.LBB153_149:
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
	beq r9, r0, .LBB153_129
.LBB153_150:
	addi r9, r0, 2
	bne r24, r9, .LBB153_155
.LBB153_151:
	beq r10, fp, .LBB153_155
.LBB153_152:
	addi r9, r0, 69
	beq r10, r9, .LBB153_154
.LBB153_153:
	addi r9, r0, 101
	bne r10, r9, .LBB153_160
.LBB153_154:
	addi r4, r4, 1
	add r9, r0, r0
	jal r0, .LBB153_161
.LBB153_155:
	add r20, r0, r0
.LBB153_156:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1136
	add r7, r7, r20
	stb r7+0, r0
	bge r4, r16, .LBB153_159
.LBB153_157:
	add r7, r19, r4
	ldbu r7, r7+0
	bne r7, fp, .LBB153_159
.LBB153_158:
	addi r4, r4, 1
	bne r16, r4, .LBB153_157
	jal r0, .LBB153_188
.LBB153_159:
	bne r4, r16, .LBB153_129
	jal r0, .LBB153_188
.LBB153_160:
	addi r9, r0, 1
.LBB153_161:
	bge r4, r16, .LBB153_165
.LBB153_162:
	add r10, r19, r4
	ldbu r10, r10+0
	ldw lr, sp+44
	beq r10, lr, .LBB153_164
.LBB153_163:
	addi lr, r0, 43
	bne r10, lr, .LBB153_165
.LBB153_164:
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	stb r9+1136, r10
	addi r4, r4, 1
	addi r20, r0, 1
	jal r0, .LBB153_166
.LBB153_165:
	add r20, r0, r0
	bne r9, r0, .LBB153_129
.LBB153_166:
	bge r4, r16, .LBB153_172
.LBB153_167:
	add r9, r20, r16
	sub r9, r9, r4
.LBB153_168:
	add r10, r19, r4
	ldbu r10, r10+0
	andi lr, r10, 248
	sne lr, lr, r7
	andi r18, r10, 254
	sne r18, r18, r8
	and lr, r18, lr
	bne lr, r0, .LBB153_172
.LBB153_169:
	addi lr, r0, 11
	bgtu r20, lr, .LBB153_172
.LBB153_170:
	addi r4, r4, 1
	addi lr, r20, 1
	addi r23, sp, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r23, r23, 2047
	addi r18, r23, 1136
	add r18, r18, r20
	stb r18+0, r10
	add r20, lr, r0
	bne r16, r4, .LBB153_168
.LBB153_171:
	add r20, r9, r0
	add r4, r16, r0
	jal r0, .LBB153_173
.LBB153_172:
	beq r20, r0, .LBB153_129
.LBB153_173:
	addi r10, sp, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r9, r10, 1136
	add r9, r9, r20
	ldbu r9, r9+-1
	andi r10, r9, 254
	beq r10, r8, .LBB153_156
.LBB153_174:
	andi r8, r9, 248
	bne r8, r7, .LBB153_129
	jal r0, .LBB153_156
.LBB153_175:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB153_176:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r14, r1, r3
	addi r26, r0, -1
	bgt r14, r26, .LBB153_35
	jal r0, .LBB153_16
.LBB153_177:
	lui r4, %hi(.L.str.163)
	addi r4, r4, %lo(.L.str.163)
	jal r31, strcpy
.LBB153_178:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r12+0, r1
	add r3, r14, r0
	jal r31, free
	addi r17, r0, 3
	jal r0, .LBB153_184
.LBB153_179:
	add r3, r11, r0
	jal r31, end_of_data
.LBB153_180:
	addi r17, r0, -1
	jal r0, .LBB153_185
.LBB153_181:
	add r1, r0, r0
.LBB153_182:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	stw r12+0, r1
.LBB153_183:
	add r3, r14, r0
	jal r31, free
.LBB153_184:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB153_185:
	add r1, r17, r0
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
.LBB153_186:
	add r3, r14, r0
	jal r31, free
	jal r0, .LBB153_180
.LBB153_187:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	stb r4+1136, r0
	add r20, r0, r0
.LBB153_188:
	add r4, r0, r0
	bne r5, r0, .LBB153_190
.LBB153_189:
	ldw r4, sp+44
	stb r3+0, r4
	addi r4, r0, 1
.LBB153_190:
	addi r5, r0, 1
	ldw r9, sp+36
	blt r9, r5, .LBB153_198
.LBB153_191:
	bne r6, r0, .LBB153_198
.LBB153_192:
	sub r6, r1, r9
	blt r6, r5, .LBB153_202
.LBB153_193:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1152
	addi r6, r0, 46
	jal r0, .LBB153_196
.LBB153_194:
	addi r7, r4, 1
	add r4, r3, r4
	stb r4+0, r6
.LBB153_195:
	ldbu r8, r5+0
	addi r4, r7, 1
	add r7, r3, r7
	stb r7+0, r8
	addi r1, r1, -1
	addi r5, r5, 1
	beq r1, r0, .LBB153_212
.LBB153_196:
	beq r9, r1, .LBB153_194
.LBB153_197:
	add r7, r4, r0
	jal r0, .LBB153_195
.LBB153_198:
	blt r1, r5, .LBB153_212
.LBB153_199:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1152
.LBB153_200:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB153_200
	jal r0, .LBB153_212
.LBB153_201:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	jal r31, strlen
	add r16, r1, r0
	jal r0, .LBB153_230
.LBB153_202:
	add r7, r3, r4
	addi r8, r0, 46
	stb r7+0, r8
	addi r7, r4, 1
	ble r6, r26, .LBB153_206
.LBB153_203:
	add r4, r7, r0
	jal r0, .LBB153_209
.LBB153_204:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r3, r1+1136
	ldw r1, r25+%lo(ein.vb)
	ble r3, r26, .LBB153_216
.LBB153_205:
	add r16, r0, r0
	jal r0, .LBB153_217
.LBB153_206:
	sub r6, r0, r6
	sgt r8, r6, r5
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r4, r4, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB153_207:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB153_207
.LBB153_208:
	addi r4, r4, 1
.LBB153_209:
	blt r1, r5, .LBB153_212
.LBB153_210:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1152
.LBB153_211:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB153_211
.LBB153_212:
	beq r20, r0, .LBB153_214
.LBB153_213:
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
	addi r4, r5, 1136
	add r15, r3, r0
	add r3, r1, r0
	jal r31, strcpy
	add r3, r15, r0
	add r4, r16, r20
.LBB153_214:
	add r1, r3, r4
	stb r1+0, r0
	jal r0, .LBB153_178
.LBB153_215:
	ldw r3, r25+%lo(ein.vb)
	add r4, r19, r0
	add r5, r16, r0
	jal r31, memcpy
	ldw r1, r25+%lo(ein.vb)
	stw r13+0, r1
	addi r17, r0, 1
	jal r0, .LBB153_231
.LBB153_216:
	ldw r3, sp+44
	stb r1+0, r3
	addi r16, r0, 1
.LBB153_217:
	ldw r5, sp+32
	addi r3, r5, 1032
	addi r4, sp, 68
	add r3, r4, r3
	ldw r3, r3+0
	addi r5, r5, 1028
	add r4, r4, r5
	ldw r4, r4+0
	addi r5, r0, 46
	ble r3, r4, .LBB153_220
.LBB153_218:
	add r6, r1, r16
	stb r6+0, r5
	addi r7, r16, 1
	add r6, r7, r3
	sub r16, r6, r4
	sub r6, r3, r4
	add r7, r1, r7
	addi r8, r0, 48
.LBB153_219:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB153_219
.LBB153_220:
	addi r6, r0, 1
	blt r4, r6, .LBB153_226
.LBB153_221:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1152
	jal r0, .LBB153_224
.LBB153_222:
	addi r8, r16, 1
	add r9, r1, r16
	stb r9+0, r5
.LBB153_223:
	ldbu r9, r7+0
	addi r16, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r7, r7, 1
	beq r4, r0, .LBB153_226
.LBB153_224:
	beq r3, r4, .LBB153_222
.LBB153_225:
	add r8, r16, r0
	jal r0, .LBB153_223
.LBB153_226:
	bgt r3, r26, .LBB153_229
.LBB153_227:
	addi r4, r0, 48
.LBB153_228:
	add r5, r16, r0
	addi r16, r16, 1
	add r5, r1, r5
	stb r5+0, r4
	addi r5, r3, 1
	sltu r7, r5, r3
	add r3, r5, r0
	bne r7, r6, .LBB153_228
.LBB153_229:
	add r3, r1, r16
	stb r3+0, r0
	stw r13+0, r1
.LBB153_230:
	add r17, r22, r0
.LBB153_231:
	stw r12+0, r16
	jal r0, .LBB153_183
.Lfunc_end153:
	.size	pli_ein, .Lfunc_end153-pli_ein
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
	addi sp, sp, -1248
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1252, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1248, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1244, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1240, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1236, r15
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	add r3, r6, r0
	jal r31, strlen
	addi r3, sp, 168
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB154_4
.LBB154_1:
	stw sp+36, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 168
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+32, r1
	addi r14, r0, 618
.LBB154_2:
	ldw r4, sp+36
	ldw r5, sp+32
	addi r3, sp, 168
	addi r6, sp, 136
	addi r7, sp, 132
	jal r31, pic_valid
	bne r1, r0, .LBB154_7
.LBB154_3:
	addi r3, sp, 36
	addi r4, sp, 32
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB154_2
	jal r0, .LBB154_17
.LBB154_4:
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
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
	ble r1, r11, .LBB154_17
.LBB154_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB154_6:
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
	bgt r1, r11, .LBB154_6
	jal r0, .LBB154_17
.LBB154_7:
	addi r3, sp, 40
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 168
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB154_10
.LBB154_8:
	addi r4, sp, 40
	addi r4, r4, 12
	addi r5, sp, 136
	addi r5, r5, -1
.LBB154_9:
	add r6, r3, r0
	addi r3, r3, -1
	add r7, r5, r6
	ldbu r7, r7+0
	addi r7, r7, -48
	ldw r8, sp+44
	addi r9, r8, 1
	stw sp+44, r9
	add r8, r4, r8
	stb r8+0, r7
	bgtu r6, r1, .LBB154_9
.LBB154_10:
	addi r3, r15, 1032
	addi r4, sp, 168
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+48, r3
	ldw r3, sp+132
	srli r3, r3, 31
	stw sp+40, r3
	ldw r3, sp+44
	blt r3, r1, .LBB154_14
.LBB154_11:
	addi r4, sp, 40
	addi r4, r4, 11
.LBB154_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB154_16
.LBB154_13:
	addi r3, r5, -1
	stw sp+44, r3
	bgtu r5, r1, .LBB154_12
	jal r0, .LBB154_15
.LBB154_14:
	bne r3, r0, .LBB154_16
.LBB154_15:
	stw sp+40, r0
.LBB154_16:
	addi r5, sp, 40
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB154_17:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1236
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1240
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1244
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1248
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1252
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1256
	jalr r0, r31, 0
.Lfunc_end154:
	.size	pli_pic_value, .Lfunc_end154-pli_pic_value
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
	add r8, r3, r7
	addi r7, r1, 1032
	add r7, r3, r7
	addi r9, r1, 1036
	add r11, r3, r9
	addi r9, r1, 1040
	add r12, r3, r9
	addi r9, r1, 1044
	add r16, r3, r9
	addi r9, r1, 1048
	add r14, r3, r9
	addi r9, r1, 1052
	add lr, r3, r9
	addi r1, r1, 1056
	add r13, r3, r1
	stw r6+32, r0
	stw r6+28, r0
	stw r6+24, r0
	stw r6+20, r0
	stw r6+16, r0
	stw r6+12, r0
	stw r6+8, r0
	stw r6+4, r0
	stw r6+0, r0
	addi r15, sp, 40
	addi r1, r0, 1024
	add r9, r0, r0
.LBB155_1:
	add r10, r15, r9
	stw r10+0, r0
	addi r9, r9, 4
	bne r9, r1, .LBB155_1
.LBB155_2:
	addi r10, r0, 1
	blt r5, r10, .LBB155_98
.LBB155_3:
	stw sp+28, r16
	stw sp+20, r13
	stw sp+24, lr
	addi r18, r0, 102
	addi r19, r0, 127
	addi r9, r0, 136
	addi r24, r0, 67
	addi r13, r0, 90
	addi r22, r0, 62
	addi r23, r0, 54
	lui r1, %hi(.LJTI155_1)
	addi r1, r1, %lo(.LJTI155_1)
	stw sp+32, r1
	addi r1, r0, 66
	stw sp+36, r1
	addi r26, r0, 24
	add r28, r0, r0
	add r27, r0, r0
	add r16, r0, r0
	jal r0, .LBB155_7
.LBB155_4:
	addi r16, r16, 1
.LBB155_5:
	ldw r1, fp+132
	ldw lr, r11+0
	add r28, lr, r1
	stw r11+0, r28
.LBB155_6:
	bge r16, r5, .LBB155_81
.LBB155_7:
	add lr, r4, r16
	ldbu r1, lr+0
	ori  r1, r1, 32
	beq r1, r18, .LBB155_65
.LBB155_8:
	ldw r1, r6+0
	bgt r1, r19, .LBB155_98
.LBB155_9:
	addi r17, r1, 1
	stw r6+0, r17
	mul r1, r1, r9
	add fp, r3, r1
	stw fp+132, r0
	ldbu r21, lr+0
	addi lr, r21, -60
	bgtu lr, r22, .LBB155_36
.LBB155_10:
	add r1, r0, r0
	slli lr, lr, 2
	lui r17, %hi(.LJTI155_0)
	addi r17, r17, %lo(.LJTI155_0)
	add lr, r17, lr
	ldw r25, lr+0
	add r17, r10, r0
	add r20, r24, r0
	add lr, r13, r0
	jalr r0, r25, 0
.LBB155_11:
	addi r16, r16, 1
	addi r1, r0, 60
	stb fp+0, r1
	bge r16, r5, .LBB155_5
.LBB155_12:
	addi r21, fp, 1
.LBB155_13:
	add lr, r4, r16
	ldbu lr, lr+0
	beq lr, r1, .LBB155_15
.LBB155_14:
	bne lr, r22, .LBB155_21
	jal r0, .LBB155_4
.LBB155_15:
	addi r17, r16, 1
	bge r17, r5, .LBB155_21
.LBB155_16:
	add r17, r4, r17
	ldbu r20, r17+0
	bne r20, r1, .LBB155_18
.LBB155_17:
	ldw lr, fp+132
	addi r17, lr, 1
	stw fp+132, r17
	add lr, r21, lr
	stb lr+0, r1
	jal r0, .LBB155_20
.LBB155_18:
	ldbu r17, r17+0
	bne r17, r22, .LBB155_21
.LBB155_19:
	ldw lr, fp+132
	addi r17, lr, 1
	stw fp+132, r17
	add lr, r21, lr
	stb lr+0, r22
.LBB155_20:
	addi r16, r16, 2
	blt r16, r5, .LBB155_13
	jal r0, .LBB155_5
.LBB155_21:
	ldw r17, fp+132
	addi r20, r0, 126
	bgt r17, r20, .LBB155_98
.LBB155_22:
	addi r16, r16, 1
	addi r20, r17, 1
	stw fp+132, r20
	add r17, r21, r17
	stb r17+0, lr
	blt r16, r5, .LBB155_13
	jal r0, .LBB155_5
.LBB155_23:
	addi r20, r0, 68
	add r17, r0, r0
.LBB155_24:
	addi r1, r16, 1
	bge r1, r5, .LBB155_98
.LBB155_25:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r21, r1, -98
	bgtu r21, r26, .LBB155_39
.LBB155_26:
	ldw lr, sp+36
	beq r21, r0, .LBB155_40
.LBB155_27:
	addi lr, r0, 16
	bne r21, lr, .LBB155_38
.LBB155_28:
	addi lr, r0, 82
	jal r0, .LBB155_40
.LBB155_29:
	addi lr, r0, 84
	jal r0, .LBB155_44
.LBB155_30:
	addi lr, r0, 73
	jal r0, .LBB155_44
.LBB155_31:
	addi lr, r0, 66
	jal r0, .LBB155_44
.LBB155_32:
	addi lr, r0, 89
	jal r0, .LBB155_44
.LBB155_33:
	addi lr, r0, 83
	jal r0, .LBB155_44
.LBB155_34:
	addi lr, r0, 82
	jal r0, .LBB155_44
.LBB155_35:
	addi lr, r0, 86
	jal r0, .LBB155_44
.LBB155_36:
	addi r1, r21, -67
	andi r1, r1, 255
	bgtu r1, r10, .LBB155_42
.LBB155_37:
	seq r17, r21, r24
	add r20, r21, r0
	addi r1, r16, 1
	blt r1, r5, .LBB155_25
	jal r0, .LBB155_98
.LBB155_38:
	addi lr, r0, 1
	sll lr, lr, r21
	lui r21, 6496
	addi r21, r21, 158
	and lr, lr, r21
	bne lr, r0, .LBB155_98
.LBB155_39:
	add lr, r1, r0
.LBB155_40:
	sub r1, r0, r17
	andi r1, r1, 16
	addi r1, r1, 66
	bne lr, r1, .LBB155_98
.LBB155_41:
	stb fp+0, r20
	addi r28, r28, 2
	stw r11+0, r28
	addi r1, r0, 1
	stw r14+0, r1
	addi r16, r16, 2
	jal r0, .LBB155_6
.LBB155_42:
	addi r1, r21, -36
	bgtu r1, r23, .LBB155_98
.LBB155_43:
	slli r1, r1, 2
	ldw lr, sp+32
	add r1, lr, r1
	ldw r17, r1+0
	add lr, r21, r0
	add r1, r0, r0
	jalr r0, r17, 0
.LBB155_44:
	stb fp+0, lr
	addi r16, r16, 1
	addi r1, r0, 86
	bne lr, r1, .LBB155_47
.LBB155_45:
	bne r27, r0, .LBB155_98
.LBB155_46:
	addi r27, r0, 1
	jal r0, .LBB155_6
.LBB155_47:
	addi r28, r28, 1
	stw r11+0, r28
	addi r1, lr, -36
	bgtu r1, r23, .LBB155_6
.LBB155_48:
	slli fp, r1, 2
	lui r17, %hi(.LJTI155_2)
	addi r17, r17, %lo(.LJTI155_2)
	add r17, r17, fp
	ldw r17, r17+0
	jalr r0, r17, 0
.LBB155_49:
	addi r17, r0, 1
	stw r14+0, r17
	addi r17, lr, -40
	addi r20, r0, 43
	bgtu r17, r20, .LBB155_6
.LBB155_50:
	slli r17, r17, 2
	lui r20, %hi(.LJTI155_3)
	addi r20, r20, %lo(.LJTI155_3)
	add r17, r20, r17
	ldw r17, r17+0
	jalr r0, r17, 0
.LBB155_51:
	addi r17, r0, 1
	stw r12+0, r17
	addi r20, lr, -57
	addi r21, r0, 27
	bgtu r20, r21, .LBB155_6
.LBB155_52:
	sll r21, r17, r20
	lui r25, 40976
	and r25, r21, r25
	bne r25, r0, .LBB155_55
.LBB155_53:
	andi r21, r21, 33
	bne r21, r0, .LBB155_60
.LBB155_54:
	addi r21, r0, 26
	beq r20, r21, .LBB155_57
	jal r0, .LBB155_6
.LBB155_55:
	stw r14+0, r17
	addi r20, lr, -73
	addi r21, r0, 11
	bgtu r20, r21, .LBB155_6
.LBB155_56:
	slli r20, r20, 2
	lui r21, %hi(.LJTI155_4)
	addi r21, r21, %lo(.LJTI155_4)
	add r20, r21, r20
	ldw r20, r20+0
	jalr r0, r20, 0
.LBB155_57:
	stw r14+0, r17
.LBB155_58:
	slli r17, lr, 2
	add r17, r15, r17
	ldw r17, r17+0
	bne r17, r0, .LBB155_60
	jal r0, .LBB155_62
.LBB155_59:
	addi r17, r0, 1
	ldw r20, sp+28
	stw r20+0, r17
.LBB155_60:
	ldw r17, r8+0
	addi r17, r17, 1
	stw r8+0, r17
	beq r27, r0, .LBB155_62
.LBB155_61:
	ldw r17, r7+0
	addi r17, r17, 1
	stw r7+0, r17
.LBB155_62:
	addi r17, r0, 47
	bgtu r1, r17, .LBB155_6
.LBB155_63:
	lui r1, %hi(.LJTI155_5)
	addi r1, r1, %lo(.LJTI155_5)
	add r1, r1, fp
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB155_64:
	slli r1, lr, 2
	add r1, r15, r1
	addi lr, r0, 1
	stw r1+0, lr
	jal r0, .LBB155_6
.LBB155_65:
	addi r1, r16, 1
	bge r1, r5, .LBB155_98
.LBB155_66:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r10, r0, 40
	bne r1, r10, .LBB155_98
.LBB155_67:
	addi r1, r16, 2
	addi lr, r0, 1
	bge r1, r5, .LBB155_71
.LBB155_68:
	add r10, r4, r1
	ldbu r10, r10+0
	addi r11, r0, 45
	beq r10, r11, .LBB155_70
.LBB155_69:
	addi r12, r0, 43
	bne r10, r12, .LBB155_71
.LBB155_70:
	sne lr, r10, r11
	addi r1, r16, 3
.LBB155_71:
	ble r5, r1, .LBB155_98
.LBB155_72:
	sub r5, r5, r1
	add r11, r4, r1
	addi r12, r0, 56
	addi r13, r0, 48
	addi r14, r0, 10
	addi r15, r0, 999
	add r10, r0, r0
	add r4, r0, r0
.LBB155_73:
	add r1, r11, r10
	ldbu r1, r1+0
	andi r16, r1, 254
	beq r16, r12, .LBB155_75
.LBB155_74:
	andi r16, r1, 248
	bne r16, r13, .LBB155_77
.LBB155_75:
	slli r1, r1, 24
	srai r1, r1, 24
	mul r4, r4, r14
	add r1, r4, r1
	addi r4, r1, -48
	bgt r4, r15, .LBB155_98
.LBB155_76:
	addi r10, r10, 1
	add r1, r0, r0
	bne r5, r10, .LBB155_73
	jal r0, .LBB155_99
.LBB155_77:
	beq r10, r0, .LBB155_98
.LBB155_78:
	addi r11, r0, 41
	bne r1, r11, .LBB155_98
.LBB155_79:
	addi r5, r5, -1
	add r1, r0, r0
	bne r5, r10, .LBB155_99
.LBB155_80:
	sub r1, r0, r4
	xor r4, r4, r1
	sub r5, r0, lr
	and r4, r4, r5
	xor r1, r1, r4
	ldw r4, sp+24
	stw r4+0, r1
	addi r1, r0, 1
	ldw r4, sp+20
	stw r4+0, r1
.LBB155_81:
	ldw r1, r8+0
	addi r1, r1, -16
	addi r4, r0, -15
	bltu r1, r4, .LBB155_98
.LBB155_82:
	ldw r1, r7+0
	ldw r4, sp+24
	ldw r4, r4+0
	sub r1, r1, r4
	stw r7+0, r1
	addi r1, r1, -128
	addi r4, r0, -256
	bltu r1, r4, .LBB155_98
.LBB155_83:
	ldw r4, r6+0
	addi r1, r0, 1
	blt r4, r1, .LBB155_89
.LBB155_84:
	addi r5, r0, 41
	add r7, r3, r0
	add r8, r4, r0
	add r6, r0, r0
.LBB155_85:
	ldbu r10, r7+0
	seq r10, r10, r5
	add r6, r6, r10
	addi r8, r8, -1
	addi r7, r7, 136
	bne r8, r0, .LBB155_85
.LBB155_86:
	bgtu r6, r1, .LBB155_98
.LBB155_87:
	ldw r7, sp+200
	bne r6, r1, .LBB155_90
.LBB155_88:
	mul r6, r4, r9
	add r6, r3, r6
	ldbu r6, r6+-136
	seq r5, r6, r5
	jal r0, .LBB155_91
.LBB155_89:
	ldw r1, sp+200
	addi r3, r0, 0
	seq r1, r1, r3
	jal r0, .LBB155_99
.LBB155_90:
	add r5, r0, r0
.LBB155_91:
	bne r7, r5, .LBB155_98
.LBB155_92:
	addi r5, r0, 73
	addi r7, r0, 84
	addi r8, r0, 82
	add r9, r3, r0
	add r10, r4, r0
	add r6, r0, r0
	jal r0, .LBB155_94
.LBB155_93:
	add r6, r6, lr
	addi r10, r10, -1
	addi r9, r9, 136
	beq r10, r0, .LBB155_97
.LBB155_94:
	ldbu r11, r9+0
	add lr, r1, r0
	beq r11, r5, .LBB155_93
.LBB155_95:
	add lr, r1, r0
	beq r11, r7, .LBB155_93
.LBB155_96:
	seq lr, r11, r8
	jal r0, .LBB155_93
.LBB155_97:
	addi r5, r0, 1
	bleu r6, r5, .LBB155_100
.LBB155_98:
	add r1, r0, r0
.LBB155_99:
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
.LBB155_100:
	bne r6, r5, .LBB155_105
.LBB155_101:
	addi r6, r0, 43
	lui r7, %hi(.LJTI155_6)
	addi r7, r7, %lo(.LJTI155_6)
	jal r0, .LBB155_103
.LBB155_102:
	addi r4, r4, -1
	addi r3, r3, 136
	beq r4, r0, .LBB155_105
.LBB155_103:
	ldbu r1, r3+0
	addi r1, r1, -40
	bgtu r1, r6, .LBB155_102
.LBB155_104:
	slli r1, r1, 2
	add r1, r7, r1
	ldw r8, r1+0
	add r1, r0, r0
	jalr r0, r8, 0
.LBB155_105:
	add r1, r5, r0
	jal r0, .LBB155_99
.Lfunc_end155:
	.size	pic_parse, .Lfunc_end155-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI155_0,@object
.LJTI155_0:
	.word	.LBB155_11
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_31
	.word	.LBB155_24
	.word	.LBB155_23
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_30
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_34
	.word	.LBB155_33
	.word	.LBB155_29
	.word	.LBB155_36
	.word	.LBB155_35
	.word	.LBB155_36
	.word	.LBB155_36
	.word	.LBB155_32
	.word	.LBB155_44
	.size	.LJTI155_0, 252
	.type	.LJTI155_1,@object
.LJTI155_1:
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_44
	.word	.LBB155_44
	.size	.LJTI155_1, 220
	.type	.LJTI155_2,@object
.LJTI155_2:
	.word	.LBB155_58
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_49
	.word	.LBB155_6
	.word	.LBB155_59
	.word	.LBB155_49
	.word	.LBB155_6
	.word	.LBB155_49
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_51
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_51
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_51
	.word	.LBB155_49
	.word	.LBB155_51
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_60
	.size	.LJTI155_2, 220
	.type	.LJTI155_3,@object
.LJTI155_3:
	.word	.LBB155_58
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_58
	.word	.LBB155_6
	.word	.LBB155_58
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_58
	.size	.LJTI155_3, 176
	.type	.LJTI155_4,@object
.LJTI155_4:
	.word	.LBB155_60
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_60
	.word	.LBB155_57
	.word	.LBB155_60
	.size	.LJTI155_4, 48
	.type	.LJTI155_5,@object
.LJTI155_5:
	.word	.LBB155_64
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_64
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_64
	.word	.LBB155_6
	.word	.LBB155_64
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_6
	.word	.LBB155_64
	.size	.LJTI155_5, 192
	.type	.LJTI155_6,@object
.LJTI155_6:
	.word	.LBB155_99
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_99
	.word	.LBB155_102
	.word	.LBB155_99
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_99
	.word	.LBB155_99
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_102
	.word	.LBB155_99
	.size	.LJTI155_6, 176
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_valid
	.type	pic_valid,@function
pic_valid:                              # @pic_valid
# %bb.0:
	addi sp, sp, -352
	stw sp+0, lr
	stw sp+348, r11
	stw sp+344, r12
	stw sp+340, r13
	stw sp+336, r14
	stw sp+332, r15
	stw sp+328, r16
	stw sp+324, r17
	stw sp+320, r18
	stw sp+316, r19
	stw sp+312, r20
	stw sp+308, r21
	stw sp+304, r22
	stw sp+300, r23
	stw sp+296, r24
	stw sp+292, r25
	stw sp+288, r26
	stw sp+284, r27
	stw sp+280, r28
	add r14, r4, r0
	lui r1, 4
	addi r4, r1, 1036
	add r4, r3, r4
	ldw r4, r4+0
	add r12, r0, r0
	bne r5, r4, .LBB156_55
.LBB156_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB156_55
.LBB156_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r4, r1+0
	addi r12, r0, 1
	lui r17, 6512
	lui r18, %hi(.Lswitch.table.pic_expand)
	addi r18, r18, %lo(.Lswitch.table.pic_expand)
	blt r4, r12, .LBB156_34
.LBB156_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI156_0)
	addi r9, r9, %lo(.LJTI156_0)
	addi r10, r0, 48
	addi lr, r0, 56
	addi r16, r0, 24
	addi r19, r17, 159
	lui r20, %hi(.LJTI156_1)
	addi r20, r20, %lo(.LJTI156_1)
	addi r21, r0, 49
	add r22, r0, r0
	add r23, r0, r0
	add r24, r0, r0
	jal r0, .LBB156_6
.LBB156_4:
	ldw r25, r26+132
	add r22, r25, r22
.LBB156_5:
	addi r24, r24, 1
	ldw r25, r1+0
	bge r24, r25, .LBB156_34
.LBB156_6:
	mul r25, r24, r4
	add r26, r3, r25
	ldbu r25, r26+0
	beq r25, r5, .LBB156_5
.LBB156_7:
	beq r25, r6, .LBB156_4
.LBB156_8:
	addi r26, r25, -67
	andi r26, r26, 255
	bgtu r26, r7, .LBB156_10
.LBB156_9:
	addi r22, r22, 2
	jal r0, .LBB156_5
.LBB156_10:
	addi r26, r25, -36
	bgtu r26, r8, .LBB156_33
.LBB156_11:
	slli r26, r26, 2
	add r26, r9, r26
	ldw r26, r26+0
	jalr r0, r26, 0
.LBB156_12:
	add r26, r24, r0
	add r27, r3, r0
	beq r24, r0, .LBB156_33
.LBB156_13:
	ldbu r28, r27+0
	beq r28, r25, .LBB156_15
.LBB156_14:
	addi r27, r27, 136
	addi r26, r26, -1
	bne r26, r0, .LBB156_13
	jal r0, .LBB156_33
.LBB156_15:
	add r25, r14, r22
	ldbu r25, r25+0
	andi r26, r25, 248
	sne r26, r26, r10
	andi r27, r25, 254
	sne r27, r27, lr
	xori r28, r25, 48
	sub r26, r0, r26
	and r26, r28, r26
	sub r27, r0, r27
	and r26, r26, r27
	xor r25, r25, r26
	addi r26, r23, 1
	add r23, r15, r23
	stb r23+0, r25
	add r23, r26, r0
	jal r0, .LBB156_33
.LBB156_16:
	add r25, r14, r22
	ldbu r25, r25+0
	addi r26, r25, -98
	andi r26, r26, 255
	bgtu r26, r16, .LBB156_19
.LBB156_17:
	srl r27, r19, r26
	andi r27, r27, 1
	beq r27, r0, .LBB156_19
.LBB156_18:
	add r25, r26, r18
	ldbu r25, r25+0
.LBB156_19:
	andi r26, r25, 254
	beq r26, lr, .LBB156_32
.LBB156_20:
	andi r26, r25, 248
	beq r26, r10, .LBB156_32
.LBB156_21:
	andi r25, r25, 255
	addi r25, r25, -65
	bgtu r25, r6, .LBB156_56
.LBB156_22:
	slli r25, r25, 2
	add r25, r20, r25
	ldw r26, r25+0
	add r25, r10, r0
	jalr r0, r26, 0
.LBB156_23:
	add r25, r21, r0
	jal r0, .LBB156_32
.LBB156_24:
	addi r25, r0, 52
	jal r0, .LBB156_32
.LBB156_25:
	add r25, r8, r0
	jal r0, .LBB156_32
.LBB156_26:
	addi r25, r0, 53
	jal r0, .LBB156_32
.LBB156_27:
	addi r25, r0, 51
	jal r0, .LBB156_32
.LBB156_28:
	add r25, lr, r0
	jal r0, .LBB156_32
.LBB156_29:
	addi r25, r0, 50
	jal r0, .LBB156_32
.LBB156_30:
	addi r25, r0, 55
	jal r0, .LBB156_32
.LBB156_31:
	addi r25, r0, 57
.LBB156_32:
	add r26, r15, r23
	stb r26+0, r25
	addi r23, r23, 1
.LBB156_33:
	addi r22, r22, 1
	jal r0, .LBB156_5
.LBB156_34:
	addi r6, sp, 24
	add r21, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB156_54
.LBB156_35:
	addi r19, r0, 24
	addi r20, r17, 159
	add r1, r0, r0
	add r3, r21, r0
.LBB156_36:
	addi r4, sp, 24
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r19, .LBB156_39
.LBB156_37:
	srl r6, r20, r5
	andi r6, r6, 1
	beq r6, r0, .LBB156_39
.LBB156_38:
	add r4, r5, r18
	ldbu r4, r4+0
.LBB156_39:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r19, .LBB156_42
.LBB156_40:
	srl r7, r20, r6
	andi r7, r7, 1
	beq r7, r0, .LBB156_42
.LBB156_41:
	add r5, r6, r18
	ldbu r5, r5+0
.LBB156_42:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB156_45
.LBB156_43:
	addi r1, r1, 1
	bne r13, r1, .LBB156_36
.LBB156_44:
	add r16, r12, r0
	jal r0, .LBB156_54
.LBB156_45:
	addi r16, r0, -1
	addi r17, sp, 24
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB156_46:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r19, .LBB156_49
.LBB156_47:
	srl r4, r20, r3
	andi r4, r4, 1
	beq r4, r0, .LBB156_49
.LBB156_48:
	add r1, r3, r18
	ldbu r1, r1+0
.LBB156_49:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r19, .LBB156_52
.LBB156_50:
	srl r5, r20, r4
	andi r5, r5, 1
	beq r5, r0, .LBB156_52
.LBB156_51:
	add r3, r4, r18
	ldbu r3, r3+0
.LBB156_52:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB156_57
.LBB156_53:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB156_46
.LBB156_54:
	stw r11+0, r16
.LBB156_55:
	add r1, r12, r0
	ldw r28, sp+280
	ldw r27, sp+284
	ldw r26, sp+288
	ldw r25, sp+292
	ldw r24, sp+296
	ldw r23, sp+300
	ldw r22, sp+304
	ldw r21, sp+308
	ldw r20, sp+312
	ldw r19, sp+316
	ldw r18, sp+320
	ldw r17, sp+324
	ldw r16, sp+328
	ldw r15, sp+332
	ldw r14, sp+336
	ldw r13, sp+340
	ldw r12, sp+344
	ldw r11, sp+348
	ldw lr, sp+0
	addi sp, sp, 352
	jalr r0, r31, 0
.LBB156_56:
	add r1, r15, r23
	stb r1+0, r0
.LBB156_57:
	add r12, r0, r0
	jal r0, .LBB156_55
.Lfunc_end156:
	.size	pic_valid, .Lfunc_end156-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI156_0,@object
.LJTI156_0:
	.word	.LBB156_12
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_12
	.word	.LBB156_33
	.word	.LBB156_15
	.word	.LBB156_12
	.word	.LBB156_33
	.word	.LBB156_12
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_15
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_15
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_16
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_16
	.word	.LBB156_12
	.word	.LBB156_16
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_33
	.word	.LBB156_15
	.word	.LBB156_15
	.size	.LJTI156_0, 220
	.type	.LJTI156_1,@object
.LJTI156_1:
	.word	.LBB156_23
	.word	.LBB156_29
	.word	.LBB156_27
	.word	.LBB156_24
	.word	.LBB156_26
	.word	.LBB156_25
	.word	.LBB156_30
	.word	.LBB156_28
	.word	.LBB156_31
	.word	.LBB156_23
	.word	.LBB156_29
	.word	.LBB156_27
	.word	.LBB156_24
	.word	.LBB156_26
	.word	.LBB156_25
	.word	.LBB156_30
	.word	.LBB156_28
	.word	.LBB156_31
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_56
	.word	.LBB156_32
	.word	.LBB156_56
	.word	.LBB156_32
	.size	.LJTI156_1, 244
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
	slli r4, r6, 16
	srai r4, r4, 24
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
	beq r7, r0, .LBB157_4
.LBB157_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB157_2:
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
	bgtu lr, r10, .LBB157_2
.LBB157_3:
	addi r5, r6, 1
	jal r0, .LBB157_5
.LBB157_4:
	addi r5, r0, 1
.LBB157_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB157_11
.LBB157_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB157_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB157_7
.LBB157_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB157_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB157_12
.LBB157_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB157_9
.LBB157_11:
	stw sp+276, r0
.LBB157_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB157_14
.LBB157_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB157_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end157:
	.size	pli_pic_store, .Lfunc_end157-pli_pic_store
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
	addi sp, sp, -1168
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1172, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1168, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1164, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1160, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1156, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1152, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1148, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1144, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1140, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1132, r21
	add r12, r8, r0
	add r11, r7, r0
	add r14, r6, r0
	add r13, r5, r0
	add r16, r4, r0
	add r15, r3, r0
	jal r31, strlen
	addi r3, sp, 64
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB158_5
.LBB158_1:
	lui r18, 4
	addi r1, r18, 1032
	addi r3, sp, 64
	add r1, r3, r1
	ldw r4, r1+0
	add r3, r16, r0
	jal r31, dec_rescale
	ldw r3, r16+4
	addi r15, r0, 1
	addi r1, r16, 11
	blt r3, r15, .LBB158_6
.LBB158_2:
	addi r4, r0, 1
.LBB158_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB158_9
.LBB158_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB158_3
	jal r0, .LBB158_8
.LBB158_5:
	add r1, r0, r0
	jal r0, .LBB158_32
.LBB158_6:
	bne r3, r0, .LBB158_10
.LBB158_7:
	add r3, r0, r0
.LBB158_8:
	stw r16+0, r0
	jal r0, .LBB158_10
.LBB158_9:
	add r3, r5, r0
.LBB158_10:
	addi r4, r18, 1028
	addi r5, sp, 64
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 32
	blt r4, r15, .LBB158_15
.LBB158_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB158_13
.LBB158_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB158_15
.LBB158_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB158_12
.LBB158_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB158_12
.LBB158_15:
	addi r1, sp, 32
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB158_20
.LBB158_16:
	ble r3, r4, .LBB158_20
.LBB158_17:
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
	ble r1, r17, .LBB158_20
.LBB158_18:
	lui r20, %hi(on_st)
	addi r21, r0, 52
.LBB158_19:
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
	bgt r1, r17, .LBB158_19
.LBB158_20:
	ldw r1, r16+0
	beq r1, r0, .LBB158_26
.LBB158_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB158_26
.LBB158_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB158_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB158_25
.LBB158_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB158_23
	jal r0, .LBB158_26
.LBB158_25:
	add r15, r3, r0
.LBB158_26:
	addi r3, sp, 64
	addi r4, sp, 32
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB158_31
.LBB158_27:
	bne r1, r0, .LBB158_31
.LBB158_28:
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
	ble r1, r12, .LBB158_31
.LBB158_29:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB158_30:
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
	bgt r1, r12, .LBB158_30
.LBB158_31:
	addi r1, r18, 1036
	addi r3, sp, 64
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB158_32:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1132
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1136
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1140
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1144
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1148
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1152
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1156
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1160
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1164
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1168
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1172
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1176
	jalr r0, r31, 0
.Lfunc_end158:
	.size	edit_pic, .Lfunc_end158-edit_pic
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
	addi sp, sp, -1136
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1140, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1132, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1128, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r15
	add r12, r4, r0
	add r11, r3, r0
	add r3, r4, r0
	jal r31, strlen
	add r13, r1, r0
	addi r5, r0, 1
	blt r1, r5, .LBB159_11
.LBB159_1:
	addi r6, r0, 87
	addi r1, r0, 57
	addi r3, r0, 65
	addi r4, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r9, r12, r0
	add r10, r13, r0
	add lr, r0, r0
	jal r0, .LBB159_3
.LBB159_2:
	addi r10, r10, -1
	addi r9, r9, 1
	beq r10, r0, .LBB159_9
.LBB159_3:
	ldbu r14, r9+0
	ble r14, r6, .LBB159_7
.LBB159_4:
	add lr, r5, r0
	beq r14, r4, .LBB159_2
.LBB159_5:
	add lr, r5, r0
	beq r14, r7, .LBB159_2
.LBB159_6:
	add lr, r5, r0
	beq r14, r8, .LBB159_2
	jal r0, .LBB159_11
.LBB159_7:
	beq r14, r1, .LBB159_2
.LBB159_8:
	add lr, r5, r0
	beq r14, r3, .LBB159_2
	jal r0, .LBB159_11
.LBB159_9:
	beq lr, r0, .LBB159_11
.LBB159_10:
	addi r5, r0, 32
	addi r6, r0, 230
	addi r7, r0, 56
	addi r8, r0, 48
	add r9, r12, r0
	add r10, r13, r0
	jal r0, .LBB159_18
.LBB159_11:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB159_25
.LBB159_12:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB159_27
.LBB159_13:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	add r1, r12, r1
	ldb r3, r1+0
	lui r1, %hi(fpm+17420)
	ldw r1, r1+%lo(fpm+17420)
	addi r4, r3, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB159_28
.LBB159_14:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB159_28
.LBB159_15:
	lui r5, %hi(.Lswitch.table.pli_fpic_store)
	addi r5, r5, %lo(.Lswitch.table.pli_fpic_store)
	add r4, r4, r5
	ldbu r4, r4+0
	jal r0, .LBB159_29
.LBB159_16:
	addi lr, lr, -91
	andi lr, lr, 255
	bltu lr, r6, .LBB159_27
.LBB159_17:
	addi r10, r10, -1
	addi r11, r11, 1
	addi r9, r9, 1
	beq r10, r0, .LBB159_30
.LBB159_18:
	ldbu r14, r9+0
	beq r14, r0, .LBB159_27
.LBB159_19:
	andi r15, r14, 223
	beq r15, r4, .LBB159_17
.LBB159_20:
	ldbu lr, r11+0
	beq lr, r5, .LBB159_17
.LBB159_21:
	beq r15, r3, .LBB159_16
.LBB159_22:
	bne r14, r1, .LBB159_17
.LBB159_23:
	andi r14, lr, 254
	beq r14, r7, .LBB159_17
.LBB159_24:
	andi lr, lr, 248
	beq lr, r8, .LBB159_17
	jal r0, .LBB159_27
.LBB159_25:
	addi r3, sp, 56
	add r4, r12, r0
	add r5, r13, r0
	jal r31, pic_parse
	beq r1, r0, .LBB159_27
.LBB159_26:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 24
	addi r7, sp, 20
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB159_31
.LBB159_27:
	add r1, r0, r0
	jal r0, .LBB159_31
.LBB159_28:
	addi r4, r0, 69
	seq r4, r3, r4
.LBB159_29:
	add r1, r4, r1
	lui r4, %hi(fpe+17420)
	ldw r4, r4+%lo(fpe+17420)
	add r5, r1, r4
	addi r6, sp, 56
	add r4, r11, r0
	jal r31, pic_fvalid
	jal r0, .LBB159_31
.LBB159_30:
	add r1, r12, r13
	ldbu r1, r1+0
	addi r3, r0, 0
	seq r1, r1, r3
.LBB159_31:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1124
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1128
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1132
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1136
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1140
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1144
	jalr r0, r31, 0
.Lfunc_end159:
	.size	pli_pic_valid, .Lfunc_end159-pli_pic_valid
                                        # -- End function
	.p2align	2                               # -- Begin function pic_fdelim
	.type	pic_fdelim,@function
pic_fdelim:                             # @pic_fdelim
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB160_8
.LBB160_1:
	addi r5, r0, -1
	addi r6, r0, 47
	lui r7, %hi(.LJTI160_0)
	addi r7, r7, %lo(.LJTI160_0)
	add r9, r5, r0
	add r8, r0, r0
	jal r0, .LBB160_4
.LBB160_2:
	add r9, r10, r0
.LBB160_3:
	addi r8, r8, 1
	add r1, r9, r0
	beq r4, r8, .LBB160_9
.LBB160_4:
	add r10, r9, r0
	add r1, r3, r8
	ldbu r1, r1+0
	addi r1, r1, -60
	bgtu r1, r6, .LBB160_2
.LBB160_5:
	slli r1, r1, 2
	add r1, r7, r1
	ldw lr, r1+0
	add r9, r10, r0
	add r1, r5, r0
	jalr r0, lr, 0
.LBB160_6:
	add r9, r8, r0
	ble r10, r5, .LBB160_3
.LBB160_7:
	add r1, r5, r0
	jal r0, .LBB160_9
.LBB160_8:
	addi r1, r0, -1
.LBB160_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end160:
	.size	pic_fdelim, .Lfunc_end160-pic_fdelim
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI160_0,@object
.LJTI160_0:
	.word	.LBB160_9
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_6
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_6
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_6
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_3
	.word	.LBB160_6
	.size	.LJTI160_0, 192
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_fparse
	.type	pic_fparse,@function
pic_fparse:                             # @pic_fparse
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r11, r4, r0
	add r13, r3, r0
	jal r31, pic_fdelim
	add r14, r1, r0
	add r1, r0, r0
	addi r15, r0, 1
	blt r14, r15, .LBB161_11
.LBB161_1:
	addi r3, r11, -1
	beq r14, r3, .LBB161_11
.LBB161_2:
	lui r12, %hi(fpm)
	addi r12, r12, %lo(fpm)
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, pic_parse
	beq r1, r0, .LBB161_10
.LBB161_3:
	add r1, r13, r14
	addi r4, r1, 1
	addi r1, r0, -1
	xor r1, r14, r1
	add r5, r11, r1
	lui r11, %hi(fpe)
	addi r11, r11, %lo(fpe)
	add r3, r11, r0
	jal r31, pic_parse
	beq r1, r0, .LBB161_10
.LBB161_4:
	lui r1, %hi(fpm+17440)
	ldw r1, r1+%lo(fpm+17440)
	lui r3, %hi(fpe+17440)
	ldw r3, r3+%lo(fpe+17440)
	or  r1, r1, r3
	bne r1, r0, .LBB161_10
.LBB161_5:
	lui r1, %hi(fpm+17408)
	ldw r1, r1+%lo(fpm+17408)
	blt r1, r15, .LBB161_12
.LBB161_6:
	addi r3, r0, 29
	lui r4, 99328
	addi r4, r4, 3
	jal r0, .LBB161_8
.LBB161_7:
	addi r1, r1, -1
	addi r12, r12, 136
	beq r1, r0, .LBB161_12
.LBB161_8:
	ldbu r5, r12+0
	addi r5, r5, -40
	andi r5, r5, 255
	bgeu r5, r3, .LBB161_7
.LBB161_9:
	srl r5, r4, r5
	andi r5, r5, 1
	beq r5, r0, .LBB161_7
.LBB161_10:
	add r1, r0, r0
.LBB161_11:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB161_12:
	lui r1, %hi(fpe+17408)
	ldw r1, r1+%lo(fpe+17408)
	blt r1, r15, .LBB161_17
.LBB161_13:
	addi r3, r0, 47
	lui r4, %hi(.LJTI161_0)
	addi r4, r4, %lo(.LJTI161_0)
.LBB161_14:
	ldbu r5, r11+0
	addi r5, r5, -43
	bgtu r5, r3, .LBB161_10
.LBB161_15:
	slli r5, r5, 2
	add r5, r4, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB161_16:
	addi r1, r1, -1
	addi r11, r11, 136
	bne r1, r0, .LBB161_14
.LBB161_17:
	lui r1, %hi(fpe+17412)
	ldw r1, r1+%lo(fpe+17412)
	addi r3, r0, 4
	slt r1, r1, r3
	jal r0, .LBB161_11
.Lfunc_end161:
	.size	pic_fparse, .Lfunc_end161-pic_fparse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI161_0,@object
.LJTI161_0:
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_16
	.word	.LBB161_16
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_10
	.word	.LBB161_16
	.word	.LBB161_16
	.size	.LJTI161_0, 192
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_fvalid
	.type	pic_fvalid,@function
pic_fvalid:                             # @pic_fvalid
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	stw sp+92, r11
	stw sp+88, r12
	stw sp+84, r13
	stw sp+80, r14
	stw sp+76, r15
	add r11, r4, r0
	add r13, r3, r0
	lui r1, %hi(fpm+17420)
	ldw r12, r1+%lo(fpm+17420)
	addi r1, r3, -98
	andi r1, r1, 255
	addi r3, r0, 25
	bgeu r1, r3, .LBB162_3
.LBB162_1:
	lui r3, 6512
	addi r3, r3, 159
	srl r3, r3, r1
	andi r3, r3, 1
	beq r3, r0, .LBB162_3
.LBB162_2:
	lui r3, %hi(.Lswitch.table.pli_fpic_store)
	addi r3, r3, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r1, r3
	ldbu r1, r1+0
	jal r0, .LBB162_4
.LBB162_3:
	addi r1, r0, 69
	seq r1, r13, r1
.LBB162_4:
	add r1, r1, r12
	lui r3, %hi(fpe+17420)
	ldw r14, r3+%lo(fpe+17420)
	add r1, r1, r14
	bne r5, r1, .LBB162_13
.LBB162_5:
	add r15, r6, r0
	lui r3, %hi(fpm)
	addi r3, r3, %lo(fpm)
	addi r6, sp, 44
	addi r7, sp, 32
	add r4, r11, r0
	add r5, r12, r0
	jal r31, pic_valid
	beq r1, r0, .LBB162_13
.LBB162_6:
	ori  r3, r13, 32
	addi r1, r0, 101
	bne r3, r1, .LBB162_9
.LBB162_7:
	add r3, r11, r12
	ldbu r3, r3+0
	ori  r3, r3, 32
	bne r3, r1, .LBB162_13
.LBB162_8:
	addi r12, r12, 1
.LBB162_9:
	add r4, r11, r12
	lui r3, %hi(fpe)
	addi r3, r3, %lo(fpe)
	addi r6, sp, 36
	addi r7, sp, 28
	add r5, r14, r0
	jal r31, pic_valid
	beq r1, r0, .LBB162_13
.LBB162_10:
	lui r1, %hi(fpe+17412)
	ldw r4, r1+%lo(fpe+17412)
	addi r1, r0, 1
	blt r4, r1, .LBB162_15
.LBB162_11:
	addi r5, sp, 36
	addi r6, r0, 10
	add r7, r0, r0
	add r3, r15, r0
.LBB162_12:
	mul r7, r7, r6
	ldb r8, r5+0
	add r7, r7, r8
	addi r7, r7, -48
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r0, .LBB162_12
	jal r0, .LBB162_16
.LBB162_13:
	add r1, r0, r0
.LBB162_14:
	ldw r15, sp+76
	ldw r14, sp+80
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.LBB162_15:
	add r7, r0, r0
	add r3, r15, r0
.LBB162_16:
	ldw r4, sp+28
	mul r5, r4, r7
	lui r4, %hi(fpm+17416)
	ldw r6, r4+%lo(fpm+17416)
	ldw r4, sp+32
	addi r7, r0, -1
	ble r4, r7, .LBB162_18
.LBB162_17:
	add r4, r0, r0
	jal r0, .LBB162_19
.LBB162_18:
	addi r4, r0, 45
	stb r3+0, r4
	addi r4, r0, 1
.LBB162_19:
	sub r5, r5, r6
	lui r6, %hi(fpm+17412)
	ldw r7, r6+%lo(fpm+17412)
	blt r7, r1, .LBB162_23
.LBB162_20:
	add r7, r3, r4
	add r8, r0, r0
.LBB162_21:
	addi r9, sp, 44
	add r9, r9, r8
	ldbu r9, r9+0
	add r10, r7, r8
	stb r10+0, r9
	addi r8, r8, 1
	ldw r9, r6+%lo(fpm+17412)
	blt r8, r9, .LBB162_21
.LBB162_22:
	add r11, r1, r0
	add r4, r4, r8
	jal r0, .LBB162_24
.LBB162_23:
	add r11, r1, r0
.LBB162_24:
	add r3, r3, r4
	lui r4, %hi(.L.str.166)
	addi r4, r4, %lo(.L.str.166)
	jal r31, sprintf
	add r1, r11, r0
	jal r0, .LBB162_14
.Lfunc_end162:
	.size	pic_fvalid, .Lfunc_end162-pic_fvalid
                                        # -- End function
	.globl	pli_fpic_value                  # -- Begin function pli_fpic_value
	.p2align	2
	.type	pli_fpic_value,@function
pli_fpic_value:                         # @pli_fpic_value
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	stw sp+92, r15
	stw sp+88, r16
	add r12, r6, r0
	add r13, r5, r0
	add r15, r4, r0
	add r11, r3, r0
	add r3, r5, r0
	jal r31, strlen
	add r14, r1, r0
	stw r11+4, r0
	stw r11+0, r0
	add r3, r13, r0
	add r4, r1, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB163_10
.LBB163_1:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	lui r3, %hi(fpm+17420)
	ldw r3, r3+%lo(fpm+17420)
	add r1, r13, r1
	ldbu r1, r1+0
	addi r4, r1, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB163_4
.LBB163_2:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB163_4
.LBB163_3:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB163_5
.LBB163_4:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB163_5:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r16, r1, r3
	stw sp+20, r15
	stw sp+16, r16
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r13, r1
	ldb r3, r1+0
	addi r6, sp, 24
	add r4, r15, r0
	add r5, r16, r0
	jal r31, pic_fvalid
	bne r1, r0, .LBB163_9
.LBB163_6:
	addi r15, r0, 618
.LBB163_7:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r15, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB163_13
.LBB163_8:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fparse
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r13, r1
	ldb r3, r1+0
	ldw r4, sp+20
	ldw r5, sp+16
	addi r6, sp, 24
	jal r31, pic_fvalid
	beq r1, r0, .LBB163_7
.LBB163_9:
	addi r3, sp, 24
	add r4, r0, r0
	jal r31, strtod
	stw r11+4, r2
	stw r11+0, r1
	jal r0, .LBB163_13
.LBB163_10:
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB163_13
.LBB163_11:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB163_12:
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
	bgt r1, r11, .LBB163_12
.LBB163_13:
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end163:
	.size	pli_fpic_value, .Lfunc_end163-pli_fpic_value
                                        # -- End function
	.globl	pli_fpic_store                  # -- Begin function pli_fpic_store
	.p2align	2
	.type	pli_fpic_store,@function
pli_fpic_store:                         # @pli_fpic_store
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
	stw sp+272, r18
	add r15, r7, r0
	add r16, r6, r0
	add r14, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	add r3, r4, r0
	jal r31, strlen
	add r13, r1, r0
	add r3, r12, r0
	add r4, r1, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB164_12
.LBB164_1:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	add r1, r12, r1
	ldb r3, r1+0
	ldw r6, r14+4
	ldw r5, r14+0
	addi r4, sp, 16
	jal r31, pic_fedit
	beq r16, r0, .LBB164_7
.LBB164_2:
	bne r1, r0, .LBB164_7
.LBB164_3:
	addi r3, r0, 4
	addi r4, r0, 341
	add r5, r15, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r15, r1, r0
	lui r16, %hi(on_n)
	ldw r1, r16+%lo(on_n)
	ble r1, r15, .LBB164_6
.LBB164_4:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB164_5:
	addi r3, r1, -1
	stw r16+%lo(on_n), r3
	ldw r3, r17+%lo(on_st)
	mul r1, r1, r18
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r17+%lo(on_st)
	ldw r3, r16+%lo(on_n)
	mul r3, r3, r18
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r16+%lo(on_n)
	bgt r1, r15, .LBB164_5
.LBB164_6:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fparse
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	add r1, r12, r1
	ldb r3, r1+0
	ldw r6, r14+4
	ldw r5, r14+0
	addi r4, sp, 16
	jal r31, pic_fedit
.LBB164_7:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	lui r3, %hi(fpm+17420)
	ldw r3, r3+%lo(fpm+17420)
	add r1, r12, r1
	ldbu r1, r1+0
	addi r4, r1, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB164_10
.LBB164_8:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB164_10
.LBB164_9:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB164_11
.LBB164_10:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB164_11:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r5, r1, r3
	addi r4, sp, 16
	add r3, r11, r0
	jal r31, memcpy
	jal r0, .LBB164_15
.LBB164_12:
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 3
	add r5, r15, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB164_15
.LBB164_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB164_14:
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
	bgt r1, r11, .LBB164_14
.LBB164_15:
	ldw r18, sp+272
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
.Lfunc_end164:
	.size	pli_fpic_store, .Lfunc_end164-pli_fpic_store
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pic_fedit
	.type	.LCPI165_0,@object
.LCPI165_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI165_0, 8
	.text
	.p2align	2
	.type	pic_fedit,@function
pic_fedit:                              # @pic_fedit
# %bb.0:
	addi sp, sp, -144
	stw sp+0, lr
	stw sp+140, r11
	stw sp+136, r12
	stw sp+132, r13
	stw sp+128, r14
	stw sp+124, r15
	add r11, r4, r0
	add r9, r6, r0
	add r8, r5, r0
	add r12, r3, r0
	lui r1, %hi(.LCPI165_0)
	addi r1, r1, %lo(.LCPI165_0)
	ldw r5, r1+4
	ldw r4, r1+0
	flt.d r1, r8, r4
	sub r1, r0, r1
	ori  r13, r1, 1
	feq.d r3, r8, r4
	xori r3, r3, 1
	bne r3, r0, .LBB165_5
.LBB165_1:
	lui r1, %hi(fpm+17412)
	ldw r1, r1+%lo(fpm+17412)
	addi r3, r0, 1
	blt r1, r3, .LBB165_4
.LBB165_2:
	addi r3, sp, 28
	addi r4, r0, 48
.LBB165_3:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB165_3
.LBB165_4:
	add r14, r0, r0
	jal r0, .LBB165_22
.LBB165_5:
	fneg.d r4, r8
	xor r3, r5, r9
	and r3, r3, r1
	xor r6, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r5, r8, r1
	lui r4, %hi(.L.str.170)
	addi r4, r4, %lo(.L.str.170)
	addi r14, sp, 60
	add r3, r14, r0
	jal r31, sprintf
	lui r15, %hi(fpm+17412)
	ldw r1, r15+%lo(fpm+17412)
	add r3, r0, r0
	jal r0, .LBB165_8
.LBB165_6:
	addi r5, r3, 1
	addi r6, sp, 28
	add r3, r6, r3
	stb r3+0, r4
	add r3, r5, r0
.LBB165_7:
	addi r14, r14, 1
.LBB165_8:
	ldbu r4, r14+0
	beq r4, r0, .LBB165_13
.LBB165_9:
	addi r5, r0, 101
	beq r4, r5, .LBB165_13
.LBB165_10:
	ble r1, r3, .LBB165_13
.LBB165_11:
	andi r5, r4, 254
	addi r6, r0, 56
	beq r5, r6, .LBB165_6
.LBB165_12:
	andi r5, r4, 248
	addi r6, r0, 48
	bne r5, r6, .LBB165_7
	jal r0, .LBB165_6
.LBB165_13:
	ble r1, r3, .LBB165_16
.LBB165_14:
	addi r4, sp, 28
	add r4, r4, r3
	sub r3, r1, r3
	addi r5, r0, 48
.LBB165_15:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB165_15
.LBB165_16:
	addi r3, sp, 60
	addi r3, r3, 1
	addi r4, r0, 101
	ldbu r5, r3+-1
	beq r5, r0, .LBB165_19
.LBB165_17:
	beq r5, r4, .LBB165_20
.LBB165_18:
	addi r3, r3, 1
	ldbu r5, r3+-1
	bne r5, r0, .LBB165_17
.LBB165_19:
	addi r3, r0, 1
	jal r0, .LBB165_21
.LBB165_20:
	jal r31, atoi
	addi r3, r1, 1
	ldw r1, r15+%lo(fpm+17412)
.LBB165_21:
	lui r4, %hi(fpm+17416)
	ldw r4, r4+%lo(fpm+17416)
	sub r1, r3, r1
	add r14, r1, r4
.LBB165_22:
	lui r3, %hi(fpm)
	addi r3, r3, %lo(fpm)
	addi r4, sp, 28
	add r5, r13, r0
	add r6, r11, r0
	jal r31, pic_edit
	add r13, r1, r0
	lui r1, %hi(fpm+17420)
	ldw r3, r1+%lo(fpm+17420)
	ori  r1, r12, 32
	addi r4, r0, 101
	bne r1, r4, .LBB165_24
.LBB165_23:
	addi r1, r3, 1
	add r3, r11, r3
	addi r4, r0, 69
	stb r3+0, r4
	jal r0, .LBB165_25
.LBB165_24:
	add r1, r3, r0
.LBB165_25:
	srai r3, r14, 31
	xor r4, r14, r3
	sub r4, r4, r3
	lui r5, %hi(fpe+17412)
	ldw r6, r5+%lo(fpe+17412)
	addi r5, r0, 1
	blt r6, r5, .LBB165_28
.LBB165_26:
	addi r7, sp, 60
	addi r7, r7, -1
	lui r8, 838861
	addi r8, r8, -819
	addi r9, r0, 10
.LBB165_27:
	add r10, r6, r0
	add lr, r4, r0
	addi r6, r6, -1
	mulhu r4, r4, r8
	srli r4, r4, 3
	mul r12, r4, r9
	sub lr, lr, r12
	ori  lr, lr, 48
	add r12, r7, r10
	stb r12+0, lr
	bgtu r10, r5, .LBB165_27
.LBB165_28:
	addi r12, r0, 0
	sne r14, r4, r12
	ori  r5, r3, 1
	add r6, r11, r1
	lui r3, %hi(fpe)
	addi r3, r3, %lo(fpe)
	addi r4, sp, 60
	jal r31, pic_edit
	seq r1, r1, r12
	sub r3, r0, r14
	and r3, r13, r3
	xor r3, r13, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r3, r1
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.Lfunc_end165:
	.size	pic_fedit, .Lfunc_end165-pic_fedit
                                        # -- End function
	.globl	pli_cpic_move                   # -- Begin function pli_cpic_move
	.p2align	2
	.type	pli_cpic_move,@function
pli_cpic_move:                          # @pli_cpic_move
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
	add r12, r8, r0
	add r13, r7, r0
	add r11, r4, r0
	add r14, r3, r0
	stw sp+32, r5
	stw sp+28, r6
	addi r3, r4, 1
	jal r31, malloc
	beq r1, r0, .LBB166_23
.LBB166_1:
	add r15, r1, r0
	add r17, r13, r11
	addi r18, r0, 1
	addi r19, r0, 32
	addi r20, r0, 88
	addi r21, r0, 65
	addi r22, r0, 230
	addi r23, r0, 57
	addi r24, r0, 56
	addi r25, r0, 48
	addi r16, r0, 618
	jal r0, .LBB166_4
.LBB166_2:
	ldbu r1, r17+0
	beq r1, r0, .LBB166_21
.LBB166_3:
	addi r3, sp, 32
	addi r4, sp, 28
	add r5, r16, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB166_22
.LBB166_4:
	blt r11, r18, .LBB166_19
.LBB166_5:
	ldw r1, sp+28
	ldw r3, sp+32
	add r4, r0, r0
	jal r0, .LBB166_7
.LBB166_6:
	add r6, r15, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r11, r4, .LBB166_9
.LBB166_7:
	add r5, r19, r0
	bge r4, r1, .LBB166_6
.LBB166_8:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB166_6
.LBB166_9:
	add r1, r0, r0
	jal r0, .LBB166_12
.LBB166_10:
	addi r3, r4, -91
	andi r3, r3, 255
	bltu r3, r22, .LBB166_3
.LBB166_11:
	addi r1, r1, 1
	beq r11, r1, .LBB166_2
.LBB166_12:
	add r3, r13, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB166_20
.LBB166_13:
	andi r5, r3, 223
	beq r5, r20, .LBB166_11
.LBB166_14:
	add r4, r15, r1
	ldbu r4, r4+0
	beq r4, r19, .LBB166_11
.LBB166_15:
	beq r5, r21, .LBB166_10
.LBB166_16:
	bne r3, r23, .LBB166_11
.LBB166_17:
	andi r3, r4, 254
	beq r3, r24, .LBB166_11
.LBB166_18:
	andi r3, r4, 248
	beq r3, r25, .LBB166_11
	jal r0, .LBB166_3
.LBB166_19:
	add r1, r0, r0
.LBB166_20:
	beq r1, r11, .LBB166_2
	jal r0, .LBB166_3
.LBB166_21:
	add r3, r14, r0
	add r4, r15, r0
	add r5, r11, r0
	jal r31, memcpy
.LBB166_22:
	add r3, r15, r0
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
	jal r0, free
.LBB166_23:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.79)
	addi r4, r4, %lo(.L.str.79)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end166:
	.size	pli_cpic_move, .Lfunc_end166-pli_cpic_move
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
	addi sp, sp, -1104
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1108, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1104, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1100, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1096, r14
	add r11, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB167_3
.LBB167_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 28
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB167_3
.LBB167_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 28
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB167_7
.LBB167_3:
	lui r7, %hi(.L.str.85)
	addi r7, r7, %lo(.L.str.85)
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
	ble r1, r11, .LBB167_6
.LBB167_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB167_5:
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
	bgt r1, r11, .LBB167_5
.LBB167_6:
	add r1, r0, r0
.LBB167_7:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1096
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1100
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1104
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1108
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1112
	jalr r0, r31, 0
.Lfunc_end167:
	.size	pli_pic_len, .Lfunc_end167-pli_pic_len
                                        # -- End function
	.p2align	2                               # -- Begin function pic_expand
	.type	pic_expand,@function
pic_expand:                             # @pic_expand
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
	addi r7, r0, 1
	lui r5, %hi(eb)
	addi r5, r5, %lo(eb)
	blt r4, r7, .LBB168_61
.LBB168_1:
	addi r8, r4, -1
	addi r9, r3, 1
	sub r10, r7, r4
	addi r1, r0, 3
	sub lr, r1, r4
	addi r11, r0, 40
	addi r12, r0, 56
	addi r13, r0, 48
	addi r14, r0, 41
	addi r6, r0, -1
	addi r15, r0, 60
	addi r16, r0, 10
	addi r17, r0, 2
	addi r18, r0, 42
	add r1, r0, r0
	add r19, r0, r0
	jal r0, .LBB168_3
.LBB168_2:
	bge r19, r4, .LBB168_62
.LBB168_3:
	add r20, r3, r19
	ldbu r23, r20+0
	bne r23, r11, .LBB168_15
.LBB168_4:
	addi r21, r19, 1
	bge r21, r4, .LBB168_25
.LBB168_5:
	add r21, r3, r21
	ldbu r21, r21+0
	andi r22, r21, 254
	beq r22, r12, .LBB168_7
.LBB168_6:
	andi r21, r21, 248
	bne r21, r13, .LBB168_25
.LBB168_7:
	add r22, r19, r0
	add r21, r0, r0
	jal r0, .LBB168_9
.LBB168_8:
	slli r23, r24, 24
	srai r23, r23, 24
	mul r21, r21, r16
	add r21, r21, r23
	addi r21, r21, -48
	addi r22, r22, 1
	beq r8, r22, .LBB168_25
.LBB168_9:
	add r23, r3, r22
	ldbu r24, r23+1
	andi r25, r24, 254
	beq r25, r12, .LBB168_8
.LBB168_10:
	andi r25, r24, 248
	beq r25, r13, .LBB168_8
.LBB168_11:
	bne r24, r14, .LBB168_25
.LBB168_12:
	beq r21, r0, .LBB168_60
.LBB168_13:
	addi r19, r22, 2
	bge r19, r4, .LBB168_60
.LBB168_14:
	ldbu r23, r23+2
	bne r23, r15, .LBB168_16
	jal r0, .LBB168_60
.LBB168_15:
	add r21, r7, r0
.LBB168_16:
	add r20, r3, r19
	addi r22, r23, -60
	bgtu r22, r18, .LBB168_26
.LBB168_17:
	slli r22, r22, 2
	lui r24, %hi(.LJTI168_0)
	addi r24, r24, %lo(.LJTI168_0)
	add r22, r24, r22
	ldw r24, r22+0
	add r22, r17, r0
	jalr r0, r24, 0
.LBB168_18:
	addi r22, r19, 1
	bge r22, r4, .LBB168_37
.LBB168_19:
	add r22, r3, r22
	ldbu r22, r22+0
	bne r22, r11, .LBB168_37
.LBB168_20:
	addi r20, r0, 254
	bgt r1, r20, .LBB168_60
.LBB168_21:
	add r20, r1, r5
	addi r21, r0, 70
	stb r20+0, r21
	add r21, r9, r19
	add r22, r10, r19
	add r23, r0, r0
.LBB168_22:
	add r20, r1, r23
	add r24, r21, r23
	ldbu r24, r24+0
	beq r24, r14, .LBB168_57
.LBB168_23:
	addi r25, r0, 253
	bgt r20, r25, .LBB168_60
.LBB168_24:
	lui r25, %hi(eb+1)
	addi r25, r25, %lo(eb+1)
	add r20, r20, r25
	stb r20+0, r24
	addi r23, r23, 1
	add r20, r22, r23
	bne r20, r0, .LBB168_22
	jal r0, .LBB168_60
.LBB168_25:
	add r21, r7, r0
.LBB168_26:
	add r22, r7, r0
.LBB168_27:
	add r19, r22, r19
	bgt r19, r4, .LBB168_60
.LBB168_28:
	addi r23, r0, 1
	blt r21, r23, .LBB168_2
.LBB168_29:
	addi r23, r0, 256
	sub r23, r23, r22
	add r24, r0, r0
	jal r0, .LBB168_31
.LBB168_30:
	addi r24, r24, 1
	beq r24, r21, .LBB168_2
.LBB168_31:
	bge r1, r23, .LBB168_60
.LBB168_32:
	add r25, r20, r0
	add r26, r22, r0
	jal r0, .LBB168_34
.LBB168_33:
	addi r1, r27, 1
	add r27, r27, r5
	stb r27+0, r28
	addi r26, r26, -1
	addi r25, r25, 1
	beq r26, r0, .LBB168_30
.LBB168_34:
	add r27, r1, r0
	ldbu r28, r25+0
	addi r1, r28, -98
	andi r1, r1, 255
	addi fp, r0, 24
	bgtu r1, fp, .LBB168_33
.LBB168_35:
	lui fp, 6512
	addi fp, fp, 159
	srl fp, fp, r1
	andi fp, fp, 1
	beq fp, r0, .LBB168_33
.LBB168_36:
	lui r28, %hi(.Lswitch.table.pic_expand)
	addi r28, r28, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r28
	ldbu r28, r1+0
	jal r0, .LBB168_33
.LBB168_37:
	addi r22, r23, -99
	andi r23, r22, 255
	addi r22, r0, 2
	bgeu r23, r22, .LBB168_26
	jal r0, .LBB168_27
.LBB168_38:
	addi r21, r19, 1
	bge r21, r4, .LBB168_60
.LBB168_39:
	add r20, r3, r21
	ldbu r22, r20+0
	addi r20, r0, 62
	beq r22, r20, .LBB168_52
.LBB168_40:
	addi r21, r19, 2
	beq r21, r4, .LBB168_60
.LBB168_41:
	add r23, r3, r21
	ldbu r23, r23+0
	bne r23, r20, .LBB168_43
.LBB168_42:
	bne r22, r15, .LBB168_52
.LBB168_43:
	addi r21, r19, 3
	beq r21, r4, .LBB168_60
.LBB168_44:
	add r21, lr, r19
	add r22, r3, r19
	add r23, r0, r0
	jal r0, .LBB168_46
.LBB168_45:
	addi r23, r23, 1
	add r24, r21, r23
	beq r24, r0, .LBB168_60
.LBB168_46:
	add r24, r22, r23
	ldbu r25, r24+3
	bne r25, r20, .LBB168_45
.LBB168_47:
	add r25, r19, r23
	addi r26, r25, 2
	ble r26, r19, .LBB168_51
.LBB168_48:
	ldbu r26, r24+2
	andi r26, r26, 255
	bne r26, r15, .LBB168_51
.LBB168_49:
	addi r26, r0, -1
	beq r23, r26, .LBB168_45
.LBB168_50:
	ldbu r24, r24+1
	bne r24, r15, .LBB168_45
.LBB168_51:
	addi r21, r25, 3
.LBB168_52:
	sub r20, r1, r19
	add r20, r20, r21
	addi r20, r20, 1
	addi r22, r0, 255
	bgt r20, r22, .LBB168_60
.LBB168_53:
	bgt r19, r21, .LBB168_2
.LBB168_54:
	addi r20, r21, 1
	sub r21, r20, r19
	add r19, r3, r19
.LBB168_55:
	add r22, r1, r0
	ldbu r23, r19+0
	addi r1, r1, 1
	add r22, r22, r5
	stb r22+0, r23
	addi r21, r21, -1
	addi r19, r19, 1
	bne r21, r0, .LBB168_55
.LBB168_56:
	add r19, r20, r0
	jal r0, .LBB168_2
.LBB168_57:
	add r21, r19, r23
	addi r1, r21, 1
	bge r1, r4, .LBB168_60
.LBB168_58:
	addi r1, r0, 253
	bgt r20, r1, .LBB168_60
.LBB168_59:
	addi r1, r20, 2
	addi r19, r21, 2
	add r21, r21, r9
	ldbu r21, r21+0
	lui r22, %hi(eb+1)
	addi r22, r22, %lo(eb+1)
	add r20, r20, r22
	stb r20+0, r21
	jal r0, .LBB168_2
.LBB168_60:
	add r1, r6, r0
	jal r0, .LBB168_63
.LBB168_61:
	add r1, r0, r0
.LBB168_62:
	add r3, r1, r5
	stb r3+0, r0
.LBB168_63:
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
.Lfunc_end168:
	.size	pic_expand, .Lfunc_end168-pic_expand
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI168_0,@object
.LJTI168_0:
	.word	.LBB168_38
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_27
	.word	.LBB168_27
	.word	.LBB168_26
	.word	.LBB168_18
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_26
	.word	.LBB168_27
	.word	.LBB168_27
	.word	.LBB168_26
	.word	.LBB168_18
	.size	.LJTI168_0, 172
                                        # -- End function
	.text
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
	slli r3, r7, 16
	srai r3, r3, 24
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
	beq r8, r0, .LBB169_4
.LBB169_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB169_2:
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
	bgtu r10, r9, .LBB169_2
.LBB169_3:
	addi r6, r7, 1
	jal r0, .LBB169_5
.LBB169_4:
	addi r6, r0, 1
.LBB169_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB169_11
.LBB169_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB169_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB169_7
.LBB169_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB169_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB169_12
.LBB169_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB169_9
.LBB169_11:
	stw sp+16, r0
.LBB169_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB169_15
.LBB169_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB169_15
.LBB169_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB169_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end169:
	.size	pli_edit_dec, .Lfunc_end169-pli_edit_dec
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
	blt r1, r0, .LBB170_3
.LBB170_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB170_3
.LBB170_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB170_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end170:
	.size	pli_edit_dbl, .Lfunc_end170-pli_edit_dbl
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
	beq r1, r0, .LBB171_2
.LBB171_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB171_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB171_5
.LBB171_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB171_5
.LBB171_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB171_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end171:
	.size	pli_edit_char, .Lfunc_end171-pli_edit_char
                                        # -- End function
	.globl	pli_sort_open                   # -- Begin function pli_sort_open
	.p2align	2
	.type	pli_sort_open,@function
pli_sort_open:                          # @pli_sort_open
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
	add r19, r10, r0
	add r20, r9, r0
	add r18, r8, r0
	add r15, r7, r0
	add r13, r6, r0
	add r14, r5, r0
	add r16, r4, r0
	add r17, r3, r0
	addi r12, r0, 1
	addi r4, r0, 1108
	add r3, r12, r0
	jal r31, calloc
	beq r1, r0, .LBB172_221
.LBB172_1:
	add r11, r1, r0
	stw r1+0, r20
	addi r1, r0, -1
	stw r11+1048, r1
	stw r11+1104, r19
	addi r3, r11, 1060
	lui r4, %hi(.L.str.171)
	addi r4, r4, %lo(.L.str.171)
	jal r31, strcpy
	addi r19, r11, 1069
	lui r4, %hi(.L.str.172)
	addi r4, r4, %lo(.L.str.172)
	add r3, r19, r0
	jal r31, strcpy
	blt r18, r12, .LBB172_4
.LBB172_2:
	addi r1, r0, 4
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 4
	and r1, r3, r1
	xori r1, r1, 4
.LBB172_3:
	ldbu r3, r15+0
	stb r19+-9, r3
	stb r19+0, r3
	addi r1, r1, -1
	addi r19, r19, 1
	addi r15, r15, 1
	bne r1, r0, .LBB172_3
.LBB172_4:
	addi r3, r16, 1
	jal r31, malloc
	beq r1, r0, .LBB172_221
.LBB172_5:
	add r15, r1, r0
	add r3, r1, r0
	add r4, r17, r0
	add r5, r16, r0
	jal r31, memcpy
	add r1, r15, r16
	stb r1+0, r0
	stb sp+32, r0
	addi r16, r15, -1
	addi r21, r0, 32
.LBB172_6:
	add r1, r16, r0
	addi r16, r16, 1
	ldbu r1, r1+1
	beq r1, r21, .LBB172_6
.LBB172_7:
	lui r18, %hi(.L.str.173)
	addi r18, r18, %lo(.L.str.173)
	add r3, r18, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r16, r0
	add r4, r18, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_12
.LBB172_8:
	ldw r1, r11+4
	bne r1, r0, .LBB172_20
.LBB172_9:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r16, %hi(stderr)
	blt r1, r12, .LBB172_11
.LBB172_10:
	ldw r4, r16+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_11:
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.174)
	addi r6, r6, %lo(.L.str.174)
	jal r0, .LBB172_19
.LBB172_12:
	add r20, r16, r17
.LBB172_13:
	ldbu r1, r20+0
	addi r20, r20, 1
	beq r1, r21, .LBB172_13
.LBB172_14:
	lui r17, %hi(.L.str.175)
	addi r17, r17, %lo(.L.str.175)
	add r3, r17, r0
	jal r31, strlen
	add r16, r1, r0
	addi r3, r20, -1
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_30
.LBB172_15:
	ldw r1, r11+4
	bne r1, r0, .LBB172_20
.LBB172_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB172_18
.LBB172_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_18:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.176)
	addi r6, r6, %lo(.L.str.176)
.LBB172_19:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB172_20:
	stw r11+4, r12
	stw r11+8, r12
.LBB172_21:
	add r3, r15, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB172_89
.LBB172_22:
	addi r3, r13, 1
	jal r31, malloc
	beq r1, r0, .LBB172_221
.LBB172_23:
	add r15, r1, r0
	add r3, r1, r0
	add r4, r14, r0
	add r5, r13, r0
	jal r31, memcpy
	add r1, r15, r13
	stb r1+0, r0
	add r16, r15, r0
.LBB172_24:
	ldbu r1, r16+0
	addi r16, r16, 1
	beq r1, r21, .LBB172_24
.LBB172_25:
	lui r14, %hi(.L.str.205)
	addi r14, r14, %lo(.L.str.205)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -1
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_83
.LBB172_26:
	ldw r1, r11+4
	bne r1, r0, .LBB172_87
.LBB172_27:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.206)
	addi r13, r13, %lo(.L.str.206)
	ble r1, r0, .LBB172_29
.LBB172_28:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_29:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	add r6, r13, r0
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
	jal r0, .LBB172_87
.LBB172_30:
	add r26, r20, r16
	addi r18, r26, -1
	lui r19, %hi(.L.str.177)
	addi r19, r19, %lo(.L.str.177)
	add r3, r19, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r18, r0
	add r4, r19, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_90
.LBB172_31:
	ldbu r1, r26+-1
	addi r3, r0, 40
	bne r1, r3, .LBB172_167
.LBB172_32:
	addi r16, r11, 16
	ldw r1, r11+12
	addi r17, r0, 64
	addi r18, r0, 56
	addi r19, r0, 48
	addi r20, r0, 46
	addi r23, r0, 10
	add r22, r12, r0
	jal r0, .LBB172_34
.LBB172_33:
	addi r1, r3, 1
	stw r11+12, r1
	ldbu r3, r27+1
	addi r26, r27, 2
	stw sp+36, r26
	bne r3, r25, .LBB172_183
.LBB172_34:
	beq r1, r17, .LBB172_194
.LBB172_35:
	ldbu r24, r26+0
	andi r3, r24, 254
	beq r3, r18, .LBB172_39
.LBB172_36:
	andi r3, r24, 248
	beq r3, r19, .LBB172_39
.LBB172_37:
	add r22, r0, r0
	add r3, r0, r0
	beq r24, r20, .LBB172_43
.LBB172_38:
	add r4, r26, r0
	jal r0, .LBB172_51
.LBB172_39:
	add r3, r0, r0
.LBB172_40:
	add r4, r26, r0
	mul r3, r3, r23
	slli r5, r24, 24
	srai r5, r5, 24
	add r3, r5, r3
	addi r3, r3, -48
	addi r26, r26, 1
	ldbu r24, r4+1
	andi r4, r24, 254
	beq r4, r18, .LBB172_40
.LBB172_41:
	andi r4, r24, 248
	beq r4, r19, .LBB172_40
.LBB172_42:
	slli r3, r3, 3
	bne r24, r20, .LBB172_38
.LBB172_43:
	addi r4, r26, 1
	stw sp+36, r4
	ldbu r6, r26+1
	andi r5, r6, 254
	beq r5, r18, .LBB172_46
.LBB172_44:
	andi r5, r6, 248
	beq r5, r19, .LBB172_46
.LBB172_45:
	add r22, r0, r0
	add r5, r0, r0
	jal r0, .LBB172_50
.LBB172_46:
	addi r4, r26, 2
	add r5, r0, r0
.LBB172_47:
	mul r5, r5, r23
	slli r6, r6, 24
	srai r6, r6, 24
	add r5, r6, r5
	addi r5, r5, -48
	stw sp+36, r4
	ldbu r6, r4+0
	andi r7, r6, 254
	addi r4, r4, 1
	beq r7, r18, .LBB172_47
.LBB172_48:
	andi r7, r6, 248
	beq r7, r19, .LBB172_47
.LBB172_49:
	addi r6, r0, 7
	sgt r6, r5, r6
	sub r6, r0, r6
	and r6, r22, r6
	xor r22, r22, r6
	addi r4, r4, -1
.LBB172_50:
	add r3, r5, r3
.LBB172_51:
	addi r3, r3, -8
	slli r1, r1, 4
	add r1, r16, r1
	stw r1+0, r3
	addi r5, r4, 1
	stw sp+36, r5
	ldbu r3, r4+0
	addi r25, r0, 44
	ldbu r6, r4+1
	andi r4, r6, 254
	beq r4, r18, .LBB172_55
.LBB172_52:
	andi r4, r6, 248
	beq r4, r19, .LBB172_55
.LBB172_53:
	add r3, r0, r0
	add r4, r0, r0
	andi r26, r6, 255
	beq r26, r20, .LBB172_59
.LBB172_54:
	add r6, r5, r0
	jal r0, .LBB172_67
.LBB172_55:
	seq r3, r3, r25
	sub r3, r0, r3
	and r3, r22, r3
	add r4, r0, r0
.LBB172_56:
	add r7, r5, r0
	mul r4, r4, r23
	slli r5, r6, 24
	srai r5, r5, 24
	add r4, r5, r4
	addi r4, r4, -48
	addi r5, r7, 1
	ldbu r6, r7+1
	andi r7, r6, 254
	beq r7, r18, .LBB172_56
.LBB172_57:
	andi r7, r6, 248
	beq r7, r19, .LBB172_56
.LBB172_58:
	stw sp+36, r5
	slli r4, r4, 3
	ldbu r6, r5+0
	andi r26, r6, 255
	bne r26, r20, .LBB172_54
.LBB172_59:
	addi r6, r5, 1
	stw sp+36, r6
	ldbu r7, r5+1
	andi r8, r7, 254
	beq r8, r18, .LBB172_62
.LBB172_60:
	andi r8, r7, 248
	beq r8, r19, .LBB172_62
.LBB172_61:
	add r3, r0, r0
	add r5, r0, r0
	jal r0, .LBB172_66
.LBB172_62:
	addi r6, r5, 2
	add r5, r0, r0
.LBB172_63:
	mul r5, r5, r23
	slli r7, r7, 24
	srai r7, r7, 24
	add r5, r7, r5
	addi r5, r5, -48
	stw sp+36, r6
	ldbu r7, r6+0
	andi r8, r7, 254
	addi r6, r6, 1
	beq r8, r18, .LBB172_63
.LBB172_64:
	andi r8, r7, 248
	beq r8, r19, .LBB172_63
.LBB172_65:
	addi r7, r0, 7
	sgt r7, r5, r7
	sub r7, r0, r7
	and r7, r3, r7
	xor r3, r3, r7
	addi r6, r6, -1
.LBB172_66:
	add r4, r5, r4
.LBB172_67:
	stw r1+4, r4
	addi r4, r6, 1
	stw sp+36, r4
	ldbu r4, r6+0
	seq r4, r4, r25
	sub r4, r0, r4
	and r22, r3, r4
	addi r4, r1, 8
	stb r1+8, r0
	addi r3, sp, 36
	jal r31, sort_fmt
	ldw r3, sp+36
	beq r1, r0, .LBB172_69
.LBB172_68:
	addi r27, r3, 1
	ldbu r1, r3+0
	seq r1, r1, r25
	sub r1, r0, r1
	and r22, r22, r1
	jal r0, .LBB172_70
.LBB172_69:
	add r27, r3, r0
.LBB172_70:
	ldbu r1, r27+0
	addi r3, r0, 65
	beq r1, r3, .LBB172_72
.LBB172_71:
	addi r3, r0, 68
	bne r1, r3, .LBB172_198
.LBB172_72:
	addi r3, r0, 68
	seq r4, r1, r3
	ldw r3, r11+12
	slli r1, r3, 4
	add r1, r16, r1
	stw r1+12, r4
	beq r22, r0, .LBB172_201
.LBB172_73:
	ldw r4, r1+0
	blt r4, r0, .LBB172_201
.LBB172_74:
	ldw r4, r1+4
	ble r4, r0, .LBB172_201
.LBB172_75:
	beq r24, r20, .LBB172_77
.LBB172_76:
	bne r26, r20, .LBB172_33
.LBB172_77:
	addi r3, r1, 8
	lui r4, %hi(.L.str.182)
	addi r4, r4, %lo(.L.str.182)
	jal r31, strcmp
	ldw r3, r11+12
	beq r1, r0, .LBB172_33
.LBB172_78:
	slli r1, r3, 4
	add r1, r16, r1
	ldbu r1, r1+8
	beq r1, r0, .LBB172_33
.LBB172_79:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_80:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_82
.LBB172_81:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_82:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.183)
	addi r6, r6, %lo(.L.str.183)
	jal r0, .LBB172_209
.LBB172_83:
	add r16, r16, r13
.LBB172_84:
	ldbu r1, r16+-1
	addi r16, r16, 1
	beq r1, r21, .LBB172_84
.LBB172_85:
	lui r14, %hi(.L.str.207)
	addi r14, r14, %lo(.L.str.207)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -2
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_148
.LBB172_86:
	ldw r1, r11+4
	beq r1, r0, .LBB172_171
.LBB172_87:
	stw r11+4, r12
	stw r11+8, r12
.LBB172_88:
	add r3, r15, r0
	jal r31, free
.LBB172_89:
	add r1, r11, r0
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
.LBB172_90:
	add r1, r17, r16
	add r1, r20, r1
	addi r1, r1, -1
	stw sp+36, r1
	addi r22, r0, 1
	stw r11+1040, r22
.LBB172_91:
	addi r23, r0, 44
	lui r16, %hi(.L.str.185)
	addi r16, r16, %lo(.L.str.185)
	lui r17, %hi(.L.str.186)
	addi r17, r17, %lo(.L.str.186)
	addi r24, r0, 69
	addi r25, r0, 56
	addi r26, r0, 48
	addi r27, r0, 10
	jal r0, .LBB172_94
.LBB172_92:
	add r1, r18, r19
	stw sp+36, r1
	addi r3, sp, 36
	addi r4, sp, 32
	jal r31, sort_fmt
	beq r1, r0, .LBB172_205
.LBB172_93:
	beq r22, r0, .LBB172_172
.LBB172_94:
	ldw r28, sp+36
	ldbu r1, r28+0
	bne r1, r23, .LBB172_127
.LBB172_95:
	addi r18, r28, 1
	stw sp+36, r18
	add r3, r16, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r16, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_92
.LBB172_96:
	add r3, r17, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_103
.LBB172_97:
	lui r20, %hi(.L.str.187)
	addi r20, r20, %lo(.L.str.187)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_103
.LBB172_98:
	lui r20, %hi(.L.str.188)
	addi r20, r20, %lo(.L.str.188)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_118
.LBB172_99:
	lui r20, %hi(.L.str.189)
	addi r20, r20, %lo(.L.str.189)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_113
.LBB172_100:
	lui r20, %hi(.L.str.190)
	addi r20, r20, %lo(.L.str.190)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_113
.LBB172_101:
	lui r20, %hi(.L.str.191)
	addi r20, r20, %lo(.L.str.191)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB172_113
.LBB172_102:
	lui r4, %hi(.L.str.192)
	addi r4, r4, %lo(.L.str.192)
	addi r3, sp, 36
	jal r31, sort_kw
	bne r1, r0, .LBB172_93
	jal r0, .LBB172_218
.LBB172_103:
	add r3, r18, r19
	stw sp+36, r3
	ldbu r1, r3+0
	bne r1, r24, .LBB172_110
.LBB172_104:
	ldbu r1, r3+1
	andi r3, r1, 254
	beq r3, r25, .LBB172_106
.LBB172_105:
	andi r1, r1, 248
	bne r1, r26, .LBB172_172
.LBB172_106:
	add r1, r28, r19
	addi r1, r1, 3
.LBB172_107:
	ldbu r3, r1+0
	andi r4, r3, 254
	addi r1, r1, 1
	beq r4, r25, .LBB172_107
.LBB172_108:
	andi r3, r3, 248
	beq r3, r26, .LBB172_107
.LBB172_109:
	addi r1, r1, -1
	stw sp+36, r1
	jal r0, .LBB172_93
.LBB172_110:
	andi r3, r1, 254
	beq r3, r25, .LBB172_114
.LBB172_111:
	andi r3, r1, 248
	beq r3, r26, .LBB172_114
.LBB172_112:
	add r22, r0, r0
	stw r11+1048, r0
	jal r0, .LBB172_93
.LBB172_113:
	add r1, r18, r19
	stw sp+36, r1
	jal r0, .LBB172_93
.LBB172_114:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB172_115:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB172_115
.LBB172_116:
	andi r5, r1, 248
	beq r5, r26, .LBB172_115
.LBB172_117:
	addi r1, r4, -1
	stw sp+36, r1
	stw r11+1048, r3
	jal r0, .LBB172_93
.LBB172_118:
	add r1, r18, r19
	stw sp+36, r1
	ldbu r1, r1+0
	andi r3, r1, 254
	beq r3, r25, .LBB172_121
.LBB172_119:
	andi r3, r1, 248
	beq r3, r26, .LBB172_121
.LBB172_120:
	add r22, r0, r0
	add r3, r0, r0
	jal r0, .LBB172_125
.LBB172_121:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB172_122:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB172_122
.LBB172_123:
	andi r5, r1, 248
	beq r5, r26, .LBB172_122
.LBB172_124:
	addi r1, r4, -1
	stw sp+36, r1
.LBB172_125:
	stw r11+1044, r3
	jal r0, .LBB172_93
.LBB172_126:
	addi r3, r28, 1
	ldbu r1, r28+1
	add r28, r3, r0
.LBB172_127:
	andi r1, r1, 255
	beq r1, r21, .LBB172_126
.LBB172_128:
	bne r1, r0, .LBB172_190
.LBB172_129:
	stw sp+36, r28
	ldw r1, r11+12
	addi r3, r0, 1
	stw sp+20, r3
	blt r1, r3, .LBB172_21
.LBB172_130:
	addi r19, r11, 20
	lui r16, %hi(.L.str.182)
	addi r16, r16, %lo(.L.str.182)
	addi r20, r0, 70
	addi r22, r0, 73
	addi r1, r0, 71
	stw sp+28, r1
	addi r24, r0, 76
	addi r1, r0, -8
	stw sp+24, r1
	addi r1, r0, 64
	stw sp+16, r1
	addi r27, r0, 90
	addi r28, r0, 263
	lui r1, 1
	addi fp, r1, -2040
	addi r26, r0, 80
	addi r25, r0, 135
	add r23, r0, r0
.LBB172_131:
	addi r17, r19, 4
	ldbu r3, r19+4
	ldbu r1, sp+32
	andi r1, r1, 255
	beq r3, r0, .LBB172_133
.LBB172_132:
	beq r1, r0, .LBB172_135
	jal r0, .LBB172_216
.LBB172_133:
	beq r1, r0, .LBB172_219
.LBB172_134:
	addi r4, sp, 32
	add r3, r17, r0
	jal r31, strcpy
.LBB172_135:
	ldw r18, r19+0
	add r3, r17, r0
	add r4, r16, r0
	jal r31, strcmp
	beq r1, r0, .LBB172_137
.LBB172_136:
	ldbu r1, r19+0
	andi r1, r1, 7
	bne r1, r0, .LBB172_217
.LBB172_137:
	ldbu r1, r17+0
	bne r1, r20, .LBB172_143
.LBB172_138:
	ldbu r3, r19+5
	bne r3, r22, .LBB172_140
.LBB172_139:
	ldw r4, sp+28
	bgt r18, r4, .LBB172_211
.LBB172_140:
	andi r3, r3, 255
	bne r3, r24, .LBB172_145
.LBB172_141:
	ldw r3, sp+24
	and r3, r18, r3
	beq r3, r21, .LBB172_145
.LBB172_142:
	ldw r4, sp+16
	beq r3, r4, .LBB172_145
	jal r0, .LBB172_211
.LBB172_143:
	bne r1, r26, .LBB172_145
.LBB172_144:
	bgt r18, r25, .LBB172_211
.LBB172_145:
	seq r1, r1, r27
	sgt r3, r18, r28
	and r1, r1, r3
	bne r1, r0, .LBB172_211
.LBB172_146:
	bge r18, fp, .LBB172_211
.LBB172_147:
	addi r23, r23, 1
	ldw r1, r11+12
	addi r19, r19, 16
	blt r23, r1, .LBB172_131
	jal r0, .LBB172_21
.LBB172_148:
	add r1, r16, r13
	ldbu r3, r1+-2
	ori  r5, r3, 16
	addi r4, r0, 86
	bne r5, r4, .LBB172_176
.LBB172_149:
	addi r5, r1, -1
	seq r3, r3, r4
	stw r11+1052, r3
	ldbu r3, r1+-1
	addi r4, r0, 66
	seq r3, r3, r4
	xor r1, r1, r5
	sub r3, r0, r3
	and r1, r1, r3
	xor r22, r5, r1
	addi r17, r0, 44
	lui r13, %hi(.L.str.210)
	addi r13, r13, %lo(.L.str.210)
	addi r18, r0, 41
	addi r19, r0, 48
	addi r20, r0, 56
	jal r0, .LBB172_151
.LBB172_150:
	add r22, r3, r0
	bne r1, r0, .LBB172_165
.LBB172_151:
	ldbu r3, r22+0
	bne r3, r17, .LBB172_178
.LBB172_152:
	addi r16, r22, 1
	add r3, r13, r0
	jal r31, strlen
	add r14, r1, r0
	add r3, r16, r0
	add r4, r13, r0
	add r5, r1, r0
	jal r31, strncmp
	bne r1, r0, .LBB172_188
.LBB172_153:
	add r3, r16, r14
	ldbu r4, r3+0
	bne r4, r17, .LBB172_155
.LBB172_154:
	add r1, r0, r0
	jal r0, .LBB172_162
.LBB172_155:
	andi r1, r4, 248
	sne r1, r1, r19
	andi r5, r4, 254
	sne r5, r5, r20
	and r1, r5, r1
	add r5, r0, r0
	bne r1, r0, .LBB172_160
.LBB172_156:
	add r3, r22, r14
	addi r3, r3, 2
	add r5, r0, r0
.LBB172_157:
	addi r6, r0, 10
	mul r5, r5, r6
	slli r4, r4, 24
	srai r4, r4, 24
	add r4, r4, r5
	addi r5, r4, -48
	ldbu r4, r3+0
	andi r6, r4, 254
	addi r3, r3, 1
	beq r6, r20, .LBB172_157
.LBB172_158:
	andi r6, r4, 248
	beq r6, r19, .LBB172_157
.LBB172_159:
	addi r3, r3, -1
.LBB172_160:
	stw r11+1056, r5
	jal r0, .LBB172_162
.LBB172_161:
	addi r3, r3, 1
.LBB172_162:
	ldbu r4, r3+0
	beq r4, r0, .LBB172_150
.LBB172_163:
	bne r4, r18, .LBB172_161
.LBB172_164:
	addi r22, r3, 1
	beq r1, r0, .LBB172_151
.LBB172_165:
	ldw r1, r11+4
	bne r1, r0, .LBB172_87
.LBB172_166:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.212)
	addi r13, r13, %lo(.L.str.212)
	bgt r1, r0, .LBB172_28
	jal r0, .LBB172_29
.LBB172_167:
	ldw r1, r11+4
	bne r1, r0, .LBB172_20
.LBB172_168:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB172_170
.LBB172_169:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_170:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.178)
	addi r6, r6, %lo(.L.str.178)
	jal r0, .LBB172_19
.LBB172_171:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.208)
	addi r13, r13, %lo(.L.str.208)
	bgt r1, r0, .LBB172_28
	jal r0, .LBB172_29
.LBB172_172:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_173:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_175
.LBB172_174:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_175:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.194)
	addi r6, r6, %lo(.L.str.194)
	jal r0, .LBB172_209
.LBB172_176:
	ldw r1, r11+4
	bne r1, r0, .LBB172_87
.LBB172_177:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.209)
	addi r13, r13, %lo(.L.str.209)
	bgt r1, r0, .LBB172_28
	jal r0, .LBB172_29
.LBB172_178:
	addi r1, r22, 1
	andi r3, r3, 255
	bne r3, r21, .LBB172_180
.LBB172_179:
	ldbu r3, r1+0
	addi r1, r1, 1
	andi r3, r3, 255
	beq r3, r21, .LBB172_179
.LBB172_180:
	beq r3, r0, .LBB172_88
.LBB172_181:
	ldw r1, r11+4
	bne r1, r0, .LBB172_87
.LBB172_182:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.213)
	addi r13, r13, %lo(.L.str.213)
	bge r1, r12, .LBB172_28
	jal r0, .LBB172_29
.LBB172_183:
	addi r1, r0, 41
	beq r3, r1, .LBB172_91
.LBB172_184:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_185:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_187
.LBB172_186:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_187:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.184)
	addi r6, r6, %lo(.L.str.184)
	jal r0, .LBB172_209
.LBB172_188:
	ldw r1, r11+4
	bne r1, r0, .LBB172_87
.LBB172_189:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.211)
	addi r13, r13, %lo(.L.str.211)
	bgt r1, r0, .LBB172_28
	jal r0, .LBB172_29
.LBB172_190:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_191:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_193
.LBB172_192:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_193:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.195)
	addi r6, r6, %lo(.L.str.195)
	jal r0, .LBB172_209
.LBB172_194:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_195:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_197
.LBB172_196:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_197:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.179)
	addi r6, r6, %lo(.L.str.179)
	jal r0, .LBB172_209
.LBB172_198:
	beq r22, r0, .LBB172_201
.LBB172_199:
	addi r3, r0, 41
	beq r1, r3, .LBB172_201
.LBB172_200:
	bne r1, r25, .LBB172_205
.LBB172_201:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_202:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_204
.LBB172_203:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_204:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.181)
	addi r6, r6, %lo(.L.str.181)
	jal r0, .LBB172_209
.LBB172_205:
	ldw r1, r11+4
	bne r1, r0, .LBB172_210
.LBB172_206:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB172_208
.LBB172_207:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_208:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.180)
	addi r6, r6, %lo(.L.str.180)
.LBB172_209:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB172_210:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB172_21
.LBB172_211:
	ldw r1, r11+4
	ldw r17, sp+20
	bne r1, r0, .LBB172_215
.LBB172_212:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r17, .LBB172_214
.LBB172_213:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB172_214:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.199)
	addi r6, r6, %lo(.L.str.199)
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB172_215:
	stw r11+4, r17
	stw r11+8, r17
	jal r0, .LBB172_21
.LBB172_216:
	lui r4, %hi(.L.str.197)
	addi r4, r4, %lo(.L.str.197)
	jal r0, .LBB172_220
.LBB172_217:
	lui r4, %hi(.L.str.198)
	addi r4, r4, %lo(.L.str.198)
	jal r0, .LBB172_220
.LBB172_218:
	lui r4, %hi(.L.str.193)
	addi r4, r4, %lo(.L.str.193)
	jal r0, .LBB172_220
.LBB172_219:
	lui r4, %hi(.L.str.196)
	addi r4, r4, %lo(.L.str.196)
.LBB172_220:
	add r3, r11, r0
	jal r31, sort_fail
	jal r0, .LBB172_21
.LBB172_221:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end172:
	.size	pli_sort_open, .Lfunc_end172-pli_sort_open
                                        # -- End function
	.globl	pli_sort_more                   # -- Begin function pli_sort_more
	.p2align	2
	.type	pli_sort_more,@function
pli_sort_more:                          # @pli_sort_more
# %bb.0:
	ldw r4, r3+8
	add r1, r0, r0
	bne r4, r0, .LBB173_2
.LBB173_1:
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r3
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
.LBB173_2:
	jalr r0, r31, 0
.Lfunc_end173:
	.size	pli_sort_more, .Lfunc_end173-pli_sort_more
                                        # -- End function
	.globl	pli_sort_put                    # -- Begin function pli_sort_put
	.p2align	2
	.type	pli_sort_put,@function
pli_sort_put:                           # @pli_sort_put
# %bb.0:
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r0
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r6, r0, 16
	beq r1, r6, .LBB174_3
.LBB174_1:
	addi r6, r0, 12
	bne r1, r6, .LBB174_8
.LBB174_2:
	jal r0, sort_add
.LBB174_3:
	ldw r1, r3+4
	bne r1, r0, .LBB174_7
.LBB174_4:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stderr)
	blt r1, r3, .LBB174_6
.LBB174_5:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB174_6:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.87)
	addi r6, r6, %lo(.L.str.87)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB174_7:
	addi r1, r0, 1
	stw r3+4, r1
	jal r0, .LBB174_9
.LBB174_8:
	addi r1, r0, 1
.LBB174_9:
	stw r3+8, r1
	jalr r0, r31, 0
.Lfunc_end174:
	.size	pli_sort_put, .Lfunc_end174-pli_sort_put
                                        # -- End function
	.p2align	2                               # -- Begin function sort_add
	.type	sort_add,@function
sort_add:                               # @sort_add
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
	ldw r1, r3+4
	bne r1, r0, .LBB175_14
.LBB175_1:
	ldw r1, r3+1044
	addi r6, r0, 1
	blt r1, r6, .LBB175_3
.LBB175_2:
	addi r1, r1, -1
	stw r3+1044, r1
	jal r0, .LBB175_14
.LBB175_3:
	ldw r6, r3+1052
	ldw r1, r3+1056
	beq r6, r0, .LBB175_6
.LBB175_4:
	addi r6, r0, 5
	add r14, r5, r0
	blt r1, r6, .LBB175_7
.LBB175_5:
	addi r1, r1, -4
	xor r6, r5, r1
	slt r7, r5, r1
	sub r7, r0, r7
	and r6, r6, r7
	xor r14, r1, r6
	jal r0, .LBB175_7
.LBB175_6:
	addi r6, r0, 0
	sgt r6, r1, r6
	xor r1, r1, r5
	sub r6, r0, r6
	and r1, r1, r6
	xor r14, r5, r1
.LBB175_7:
	add r11, r4, r0
	add r13, r5, r0
	ldw r1, r3+1088
	ldw r4, r3+1092
	bne r1, r4, .LBB175_10
.LBB175_8:
	addi r4, r0, 0
	seq r4, r1, r4
	slli r1, r1, 1
	sub r4, r0, r4
	xori r5, r1, 64
	and r4, r5, r4
	xor r4, r1, r4
	stw r3+1092, r4
	ldw r1, r3+1080
	slli r4, r4, 2
	add r12, r3, r0
	add r3, r1, r0
	jal r31, realloc
	stw r12+1080, r1
	ldw r3, r12+1084
	ldw r1, r12+1092
	slli r4, r1, 2
	jal r31, realloc
	stw r12+1084, r1
	ldw r4, r12+1080
	beq r4, r0, .LBB175_15
.LBB175_9:
	add r3, r12, r0
	beq r1, r0, .LBB175_15
.LBB175_10:
	add r15, r3, r0
	addi r3, r14, 1
	jal r31, malloc
	beq r1, r0, .LBB175_15
.LBB175_11:
	add r12, r1, r0
	add r16, r13, r0
	xor r1, r13, r14
	slt r3, r13, r14
	sub r3, r0, r3
	and r1, r1, r3
	xor r13, r14, r1
	add r3, r12, r0
	add r4, r11, r0
	add r5, r13, r0
	jal r31, memcpy
	bge r16, r14, .LBB175_13
.LBB175_12:
	add r3, r12, r13
	sub r5, r14, r13
	addi r4, r0, 32
	jal r31, memset
.LBB175_13:
	ldw r1, r15+1080
	ldw r3, r15+1088
	slli r3, r3, 2
	add r1, r1, r3
	stw r1+0, r12
	ldw r1, r15+1084
	add r1, r1, r3
	stw r1+0, r14
	ldw r1, r15+1088
	addi r1, r1, 1
	stw r15+1088, r1
.LBB175_14:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB175_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end175:
	.size	sort_add, .Lfunc_end175-sort_add
                                        # -- End function
	.p2align	2                               # -- Begin function sort_fail
	.type	sort_fail,@function
sort_fail:                              # @sort_fail
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r11, r3, r0
	ldw r1, r3+4
	bne r1, r0, .LBB176_4
.LBB176_1:
	add r12, r4, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r13, %hi(stderr)
	blt r1, r3, .LBB176_3
.LBB176_2:
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB176_3:
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	add r6, r12, r0
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
.LBB176_4:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end176:
	.size	sort_fail, .Lfunc_end176-sort_fail
                                        # -- End function
	.globl	pli_sort_run                    # -- Begin function pli_sort_run
	.p2align	2
	.type	pli_sort_run,@function
pli_sort_run:                           # @pli_sort_run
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
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r0
	ldw r1, r3+4
	beq r1, r0, .LBB177_2
.LBB177_1:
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
.LBB177_2:
	add r11, r3, r0
	ldw r1, r3+0
	ori  r1, r1, 2
	addi r3, r0, 3
	bne r1, r3, .LBB177_10
.LBB177_3:
	addi r13, r11, 1060
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB177_6
.LBB177_4:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r12, sp, 20
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB177_6
.LBB177_5:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB177_7
.LBB177_6:
	add r3, r13, r0
.LBB177_7:
	lui r4, %hi(.L.str.88)
	addi r4, r4, %lo(.L.str.88)
	jal r31, fopen
	beq r1, r0, .LBB177_15
.LBB177_8:
	add r12, r1, r0
	ldw r1, r11+4
	beq r1, r0, .LBB177_38
.LBB177_9:
	add r3, r12, r0
	jal r31, fclose
	ldw r1, r11+4
	bne r1, r0, .LBB177_1
.LBB177_10:
	ldw r1, r11+1048
	ldw r3, r11+1088
	blt r1, r0, .LBB177_20
.LBB177_11:
	beq r3, r1, .LBB177_21
.LBB177_12:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r12, r0, 1
	blt r1, r12, .LBB177_14
.LBB177_13:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB177_14:
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.91)
	addi r6, r6, %lo(.L.str.91)
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
	stw r11+4, r12
	stw r11+8, r12
	jal r0, .LBB177_1
.LBB177_15:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, sp, 20
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB177_19
.LBB177_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB177_18
.LBB177_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB177_18:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	addi r6, sp, 20
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB177_19:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB177_1
.LBB177_20:
	add r1, r3, r0
.LBB177_21:
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	stw r11+1096, r1
	ldw r1, r11+1088
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	ldw r4, r11+1096
	beq r4, r0, .LBB177_56
.LBB177_22:
	beq r1, r0, .LBB177_56
.LBB177_23:
	ldw r6, r11+1088
	addi r14, r0, 1
	blt r6, r14, .LBB177_26
.LBB177_24:
	add r3, r4, r0
	add r5, r0, r0
.LBB177_25:
	stw r3+0, r5
	addi r5, r5, 1
	ldw r6, r11+1088
	addi r3, r3, 4
	blt r5, r6, .LBB177_25
.LBB177_26:
	ldw r3, r11+1040
	bne r3, r0, .LBB177_28
.LBB177_27:
	add r3, r11, r0
	add r5, r1, r0
	add r12, r1, r0
	jal r31, sort_merge
	add r1, r12, r0
.LBB177_28:
	add r3, r1, r0
	jal r31, free
	stw r11+8, r0
	ldw r1, r11+0
	addi r1, r1, -1
	bgtu r1, r14, .LBB177_1
.LBB177_29:
	addi r13, r11, 1069
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB177_32
.LBB177_30:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r12, sp, 20
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB177_32
.LBB177_31:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB177_33
.LBB177_32:
	add r3, r13, r0
.LBB177_33:
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fopen
	beq r1, r0, .LBB177_46
.LBB177_34:
	add r12, r1, r0
	ldw r1, r11+1088
	blt r1, r14, .LBB177_37
.LBB177_35:
	addi r13, r0, 1
	add r14, r0, r0
	add r15, r0, r0
.LBB177_36:
	ldw r1, r11+1084
	ldw r3, r11+1096
	add r3, r3, r14
	ldw r3, r3+0
	slli r3, r3, 2
	add r1, r1, r3
	ldw r16, r1+0
	srli r3, r16, 24
	add r4, r12, r0
	jal r31, putc
	srli r1, r16, 16
	andi r3, r1, 255
	add r4, r12, r0
	jal r31, putc
	srli r1, r16, 8
	andi r3, r1, 255
	add r4, r12, r0
	jal r31, putc
	andi r3, r16, 255
	add r4, r12, r0
	jal r31, putc
	ldw r1, r11+1080
	ldw r3, r11+1096
	add r3, r3, r14
	ldw r3, r3+0
	slli r4, r3, 2
	add r1, r1, r4
	ldw r3, r1+0
	ldw r1, r11+1084
	add r1, r1, r4
	ldw r5, r1+0
	add r4, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	addi r15, r15, 1
	ldw r1, r11+1088
	addi r14, r14, 4
	blt r15, r1, .LBB177_36
.LBB177_37:
	add r3, r12, r0
	jal r31, fclose
	jal r0, .LBB177_1
.LBB177_38:
	addi r17, r0, -1
	addi r13, r0, 1
.LBB177_39:
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB177_9
.LBB177_40:
	add r14, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB177_9
.LBB177_41:
	add r15, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB177_9
.LBB177_42:
	add r16, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB177_9
.LBB177_43:
	slli r3, r14, 16
	slli r4, r15, 8
	add r3, r3, r4
	add r3, r16, r3
	slli r3, r3, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	beq r1, r0, .LBB177_56
.LBB177_44:
	add r14, r1, r0
	add r3, r1, r0
	add r4, r13, r0
	add r5, r15, r0
	add r6, r12, r0
	jal r31, fread
	bne r1, r15, .LBB177_51
.LBB177_45:
	add r3, r11, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, sort_add
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	beq r1, r0, .LBB177_39
	jal r0, .LBB177_9
.LBB177_46:
	lui r4, %hi(.L.str.89)
	addi r4, r4, %lo(.L.str.89)
	addi r3, sp, 20
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB177_50
.LBB177_47:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r14, .LBB177_49
.LBB177_48:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB177_49:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	addi r6, sp, 20
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB177_50:
	stw r11+4, r14
	stw r11+8, r14
	jal r0, .LBB177_1
.LBB177_51:
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB177_55
.LBB177_52:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r13, .LBB177_54
.LBB177_53:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB177_54:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.90)
	addi r6, r6, %lo(.L.str.90)
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
.LBB177_55:
	stw r11+4, r13
	stw r11+8, r13
	jal r0, .LBB177_9
.LBB177_56:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.86)
	addi r4, r4, %lo(.L.str.86)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end177:
	.size	pli_sort_run, .Lfunc_end177-pli_sort_run
                                        # -- End function
	.p2align	2                               # -- Begin function sort_merge
	.type	sort_merge,@function
sort_merge:                             # @sort_merge
# %bb.0:
	addi sp, sp, -192
	stw sp+0, lr
	stw sp+4, fp
	stw sp+188, r11
	stw sp+184, r12
	stw sp+180, r13
	stw sp+176, r14
	stw sp+172, r15
	stw sp+168, r16
	stw sp+164, r17
	stw sp+160, r18
	stw sp+156, r19
	stw sp+152, r20
	stw sp+148, r21
	stw sp+144, r22
	stw sp+140, r23
	stw sp+136, r24
	stw sp+132, r25
	stw sp+128, r26
	stw sp+124, r27
	stw sp+120, r28
	addi r1, r0, 2
	blt r6, r1, .LBB178_103
.LBB178_1:
	add r25, r6, r0
	add r24, r5, r0
	add r13, r4, r0
	add r15, r3, r0
	srli r11, r6, 1
	add r6, r11, r0
	jal r31, sort_merge
	slli r1, r11, 2
	add r4, r13, r1
	sub r6, r25, r11
	add r3, r15, r0
	add r5, r24, r0
	jal r31, sort_merge
	addi r26, r15, 16
	addi r1, r24, 4
	addi r3, sp, 88
	addi r27, r3, -1
	addi r3, r0, 1
	addi fp, r0, 70
	stw sp+24, r3
	add r4, r0, r0
	stw sp+28, r11
	add r28, r11, r0
	add r5, r0, r0
.LBB178_2:
	stw sp+40, r4
	stw sp+48, r3
	stw sp+44, r1
	stw sp+52, r5
	slli r1, r5, 2
	add r22, r13, r1
	ldw r6, r15+12
	ldw r1, sp+24
	blt r6, r1, .LBB178_90
.LBB178_3:
	slli r1, r28, 2
	add r1, r13, r1
	stw sp+20, r1
	ldw r16, r1+0
	ldw r17, r22+0
	add r14, r0, r0
	stw sp+36, r22
	stw sp+32, r28
	jal r0, .LBB178_5
.LBB178_4:
	addi r14, r14, 1
	bge r14, r6, .LBB178_90
.LBB178_5:
	slli r1, r14, 4
	add r12, r26, r1
	ldw r4, r12+0
	srai r1, r4, 31
	srli r1, r1, 29
	add r1, r4, r1
	srai r19, r1, 3
	ldw r1, r12+4
	srai r3, r1, 31
	srli r3, r3, 29
	add r3, r1, r3
	srai r18, r3, 3
	ldbu r5, r12+8
	slli r20, r17, 2
	slli r3, r16, 2
	beq r5, fp, .LBB178_31
.LBB178_6:
	addi r7, r0, 67
	beq r5, r7, .LBB178_20
.LBB178_7:
	addi r7, r0, 66
	bne r5, r7, .LBB178_39
.LBB178_8:
	addi r5, r0, 1
	blt r1, r5, .LBB178_4
.LBB178_9:
	ldw r6, r15+1052
.LBB178_10:
	addi r7, r0, 0
	seq r8, r6, r7
	add r7, r4, r5
	addi r7, r7, -1
	srai r9, r7, 31
	srli r9, r9, 29
	add r10, r7, r9
	srai r9, r10, 3
	addi lr, r9, -4
	xor r11, r9, lr
	sub r8, r0, r8
	and r8, r11, r8
	xor r8, lr, r8
	blt r8, r0, .LBB178_13
.LBB178_11:
	ldw r10, r15+1084
	add lr, r10, r3
	ldw lr, lr+0
	bge r8, lr, .LBB178_14
.LBB178_12:
	ldw lr, r15+1080
	add lr, lr, r3
	ldw lr, lr+0
	add lr, lr, r8
	ldbu lr, lr+0
	jal r0, .LBB178_15
.LBB178_13:
	addi r8, r0, -8
	and r8, r10, r8
	sub r7, r8, r7
	addi r7, r7, 7
	add r9, r0, r0
	jal r0, .LBB178_17
.LBB178_14:
	add lr, r0, r0
.LBB178_15:
	slli r9, r9, 3
	sub r7, r9, r7
	addi r7, r7, 7
	srl r9, lr, r7
	andi r9, r9, 1
	add r10, r10, r20
	ldw r10, r10+0
	bge r8, r10, .LBB178_17
.LBB178_16:
	ldw r10, r15+1080
	add r10, r10, r20
	ldw r10, r10+0
	add r8, r10, r8
	ldbu r8, r8+0
	jal r0, .LBB178_18
.LBB178_17:
	add r8, r0, r0
.LBB178_18:
	srl r7, r8, r7
	andi r7, r7, 1
	sub r7, r9, r7
	bge r5, r1, .LBB178_76
.LBB178_19:
	addi r5, r5, 1
	beq r7, r0, .LBB178_10
	jal r0, .LBB178_76
.LBB178_20:
	addi r4, r0, 8
	blt r1, r4, .LBB178_4
.LBB178_21:
	ldw r1, r15+1052
	addi r4, r0, 1
	jal r0, .LBB178_24
.LBB178_22:
	ldw r7, r15+1080
	add r7, r7, r20
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	sub r7, r5, r6
	bge r4, r18, .LBB178_76
.LBB178_23:
	addi r4, r4, 1
	bne r7, r0, .LBB178_76
.LBB178_24:
	addi r5, r0, 0
	seq r5, r1, r5
	add r6, r19, r4
	sub r5, r0, r5
	addi r7, r0, -5
	or  r5, r5, r7
	add r6, r6, r5
	blt r6, r0, .LBB178_27
.LBB178_25:
	ldw r7, r15+1084
	add r5, r7, r3
	ldw r5, r5+0
	bge r6, r5, .LBB178_28
.LBB178_26:
	ldw r5, r15+1080
	add r5, r5, r3
	ldw r5, r5+0
	add r5, r5, r6
	ldbu r5, r5+0
	jal r0, .LBB178_29
.LBB178_27:
	add r5, r0, r0
	jal r0, .LBB178_30
.LBB178_28:
	add r5, r0, r0
.LBB178_29:
	add r7, r7, r20
	ldw r7, r7+0
	blt r6, r7, .LBB178_22
.LBB178_30:
	add r6, r0, r0
	sub r7, r5, r6
	blt r4, r18, .LBB178_23
	jal r0, .LBB178_76
.LBB178_31:
	ldbu r4, r12+9
	addi r5, r0, 73
	bne r4, r5, .LBB178_44
.LBB178_32:
	addi r6, r0, 8
	slli r4, r18, 3
	blt r1, r6, .LBB178_52
.LBB178_33:
	ldw r5, r15+1052
	add r7, r0, r0
	jal r0, .LBB178_36
.LBB178_34:
	add r8, r0, r0
.LBB178_35:
	addi r9, sp, 88
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB178_53
.LBB178_36:
	addi r8, r0, 0
	seq r8, r5, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB178_34
.LBB178_37:
	ldw r9, r15+1084
	add r9, r9, r3
	ldw r9, r9+0
	bge r8, r9, .LBB178_34
.LBB178_38:
	ldw r9, r15+1080
	add r9, r9, r3
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB178_35
.LBB178_39:
	addi r1, r0, 80
	seq r21, r5, r1
	addi r8, sp, 88
	add r3, r15, r0
	add r4, r16, r0
	add r5, r19, r0
	add r6, r18, r0
	add r7, r21, r0
	jal r31, sort_dec
	add r20, r1, r0
	addi r8, sp, 56
	add r3, r15, r0
	add r4, r17, r0
	add r5, r19, r0
	add r6, r18, r0
	add r7, r21, r0
	jal r31, sort_dec
	bne r20, r1, .LBB178_51
.LBB178_40:
	add r1, r0, r0
.LBB178_41:
	addi r3, sp, 88
	add r3, r3, r1
	ldb r3, r3+0
	addi r4, sp, 56
	add r4, r4, r1
	ldb r4, r4+0
	addi r5, r0, 30
	bgtu r1, r5, .LBB178_43
.LBB178_42:
	addi r1, r1, 1
	beq r3, r4, .LBB178_41
.LBB178_43:
	sub r1, r3, r4
	addi r3, r0, 0
	slt r3, r20, r3
	sub r4, r0, r1
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r7, r1, r3
	beq r7, r0, .LBB178_77
	jal r0, .LBB178_93
.LBB178_44:
	addi r4, r0, 7
	ble r1, r4, .LBB178_65
.LBB178_45:
	ldw r4, r15+1052
	add r5, r0, r0
	jal r0, .LBB178_48
.LBB178_46:
	add r6, r0, r0
.LBB178_47:
	addi r7, sp, 88
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r18, r5, .LBB178_66
.LBB178_48:
	addi r21, r0, 0
	seq r6, r4, r21
	add r7, r19, r5
	addi r8, r7, -4
	xor r7, r7, r8
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r8, r6
	blt r6, r0, .LBB178_46
.LBB178_49:
	ldw r7, r15+1084
	add r7, r7, r3
	ldw r7, r7+0
	bge r6, r7, .LBB178_46
.LBB178_50:
	ldw r7, r15+1080
	add r7, r7, r3
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	jal r0, .LBB178_47
.LBB178_51:
	slt r1, r20, r1
	sub r1, r0, r1
	ori  r7, r1, 1
	beq r7, r0, .LBB178_77
	jal r0, .LBB178_93
.LBB178_52:
	add r5, r0, r0
	add r3, r0, r0
	jal r0, .LBB178_56
.LBB178_53:
	add r7, r18, r0
	add r5, r0, r0
	add r3, r0, r0
.LBB178_54:
	srli r8, r5, 24
	slli r3, r3, 8
	or  r3, r3, r8
	slli r5, r5, 8
	add r8, r27, r7
	ldbu r8, r8+0
	or  r5, r5, r8
	addi r7, r7, -1
	bne r7, r0, .LBB178_54
.LBB178_55:
	addi r7, r0, 63
	bgtu r1, r7, .LBB178_58
.LBB178_56:
	addi r8, r4, -1
	srl r7, r5, r8
	slli r9, r3, 1
	xori r10, r8, 31
	sll r9, r9, r10
	or  r9, r7, r9
	addi r7, r4, -33
	srl r7, r3, r7
	xor r10, r7, r9
	addi r7, r0, 31
	sgtu r8, r8, r7
	and r8, r10, r8
	xor r8, r9, r8
	andi r8, r8, 1
	beq r8, r0, .LBB178_58
.LBB178_57:
	addi r8, r0, -1
	sll r9, r8, r4
	xori r10, r4, 31
	lui lr, 524288
	addi lr, lr, -1
	srl r10, lr, r10
	or  r10, r9, r10
	addi lr, r4, -32
	sll r8, r8, lr
	xor r8, r8, r10
	sgtu r7, r4, r7
	sub r7, r0, r7
	and r8, r8, r7
	xor r8, r10, r8
	and r7, r9, r7
	xor r7, r9, r7
	or  r3, r3, r8
	or  r5, r5, r7
.LBB178_58:
	blt r1, r6, .LBB178_68
.LBB178_59:
	ldw r6, r15+1052
	add r7, r0, r0
	jal r0, .LBB178_62
.LBB178_60:
	add r8, r0, r0
.LBB178_61:
	addi r9, sp, 88
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB178_69
.LBB178_62:
	addi r8, r0, 0
	seq r8, r6, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB178_60
.LBB178_63:
	ldw r9, r15+1084
	add r9, r9, r20
	ldw r9, r9+0
	bge r8, r9, .LBB178_60
.LBB178_64:
	ldw r9, r15+1080
	add r9, r9, r20
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB178_61
.LBB178_65:
	addi r3, sp, 56
	addi r4, sp, 88
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+60
	ldw r22, sp+56
	jal r0, .LBB178_88
.LBB178_66:
	add r28, r25, r0
	add r25, r13, r0
	add r13, r24, r0
	lui r3, 524288
	addi r3, r3, -8
	and r24, r1, r3
	addi r3, sp, 56
	addi r4, sp, 88
	addi r11, r0, 32
	bne r24, r11, .LBB178_78
.LBB178_67:
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+56
	fcvt.d.s r22, r1
	jal r0, .LBB178_79
.LBB178_68:
	add r7, r0, r0
	add r6, r0, r0
	jal r0, .LBB178_72
.LBB178_69:
	add r7, r0, r0
	add r6, r0, r0
.LBB178_70:
	srli r8, r7, 24
	slli r6, r6, 8
	or  r6, r6, r8
	slli r7, r7, 8
	add r8, r27, r18
	ldbu r8, r8+0
	or  r7, r7, r8
	addi r18, r18, -1
	bne r18, r0, .LBB178_70
.LBB178_71:
	addi r8, r0, 63
	bgtu r1, r8, .LBB178_74
.LBB178_72:
	addi r8, r4, -1
	srl r1, r7, r8
	slli r9, r6, 1
	xori r10, r8, 31
	sll r9, r9, r10
	or  r9, r1, r9
	addi r1, r4, -33
	srl r1, r6, r1
	xor r10, r1, r9
	addi r1, r0, 31
	sgtu r8, r8, r1
	and r8, r10, r8
	xor r8, r9, r8
	andi r8, r8, 1
	beq r8, r0, .LBB178_74
.LBB178_73:
	addi r8, r0, -1
	sll r9, r8, r4
	xori r10, r4, 31
	lui lr, 524288
	addi lr, lr, -1
	srl r10, lr, r10
	or  r10, r9, r10
	addi lr, r4, -32
	sll r8, r8, lr
	xor r8, r8, r10
	sgtu r1, r4, r1
	sub r1, r0, r1
	and r4, r8, r1
	xor r4, r10, r4
	and r1, r9, r1
	xor r1, r9, r1
	or  r6, r6, r4
	or  r7, r7, r1
.LBB178_74:
	sltu r1, r5, r7
	slt r4, r3, r6
	xor r8, r1, r4
	seq r1, r3, r6
	sub r1, r0, r1
	and r8, r8, r1
	xor r4, r4, r8
	bne r4, r0, .LBB178_92
.LBB178_75:
	sgtu r4, r5, r7
	sgt r3, r3, r6
	xor r4, r4, r3
	and r1, r4, r1
	xor r7, r3, r1
.LBB178_76:
	bne r7, r0, .LBB178_93
.LBB178_77:
	ldw r6, r15+12
	jal r0, .LBB178_4
.LBB178_78:
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+60
	ldw r22, sp+56
.LBB178_79:
	ldw r1, r15+1052
	add r3, r0, r0
	jal r0, .LBB178_82
.LBB178_80:
	add r4, r0, r0
.LBB178_81:
	addi r5, sp, 88
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r18, r3, .LBB178_85
.LBB178_82:
	seq r4, r1, r21
	add r5, r19, r3
	addi r6, r5, -4
	xor r5, r5, r6
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r6, r4
	blt r4, r0, .LBB178_80
.LBB178_83:
	ldw r5, r15+1084
	add r5, r5, r20
	ldw r5, r5+0
	bge r4, r5, .LBB178_80
.LBB178_84:
	ldw r5, r15+1080
	add r5, r5, r20
	ldw r5, r5+0
	add r4, r5, r4
	ldbu r4, r4+0
	jal r0, .LBB178_81
.LBB178_85:
	bne r24, r11, .LBB178_87
.LBB178_86:
	addi r3, sp, 56
	addi r4, sp, 88
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+56
	fcvt.d.s r4, r1
	add r24, r13, r0
	add r13, r25, r0
	add r25, r28, r0
	ldw r28, sp+32
	flt.d r1, r22, r4
	beq r1, r0, .LBB178_89
	jal r0, .LBB178_91
.LBB178_87:
	add r24, r13, r0
	add r13, r25, r0
	add r25, r28, r0
	ldw r28, sp+32
.LBB178_88:
	addi r3, sp, 56
	addi r4, sp, 88
	addi r5, r0, 8
	jal r31, memcpy
	ldw r5, sp+60
	ldw r4, sp+56
	flt.d r1, r22, r4
	bne r1, r0, .LBB178_91
.LBB178_89:
	flt.d r7, r4, r22
	ldw r22, sp+36
	beq r7, r0, .LBB178_77
	jal r0, .LBB178_93
.LBB178_90:
	ldw r5, sp+52
	addi r5, r5, 1
	jal r0, .LBB178_94
.LBB178_91:
	addi r7, r0, -1
	ldw r22, sp+36
	jal r0, .LBB178_93
.LBB178_92:
	addi r7, r0, -1
.LBB178_93:
	ldw r1, r12+12
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r7
	xor r4, r7, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
	addi r3, r0, -1
	sgt r3, r1, r3
	ldw r5, sp+52
	add r5, r5, r3
	srli r1, r1, 31
	add r28, r28, r1
	sub r1, r0, r3
	ldw r4, sp+20
	xor r3, r22, r4
	and r1, r3, r1
	xor r22, r4, r1
.LBB178_94:
	ldw r1, r22+0
	ldw r4, sp+40
	slli r3, r4, 2
	add r3, r24, r3
	stw r3+0, r1
	ldw r1, sp+28
	ldw r6, sp+44
	bleu r1, r5, .LBB178_96
.LBB178_95:
	addi r4, r4, 1
	ldw r1, sp+48
	addi r3, r1, 1
	addi r1, r6, 4
	bgt r25, r28, .LBB178_2
.LBB178_96:
	ldw r1, sp+28
	bleu r1, r5, .LBB178_99
.LBB178_97:
	ldw r1, sp+28
	sub r1, r1, r5
	slli r3, r5, 2
	add r3, r13, r3
.LBB178_98:
	ldw r4, r3+0
	stw r6+0, r4
	addi r6, r6, 4
	addi r1, r1, -1
	addi r3, r3, 4
	bne r1, r0, .LBB178_98
.LBB178_99:
	ble r25, r28, .LBB178_102
.LBB178_100:
	ldw r4, sp+28
	xor r1, r5, r4
	sgtu r3, r5, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r4, r1
	ldw r3, sp+48
	add r1, r1, r3
	sub r1, r1, r5
	slli r1, r1, 2
	add r1, r24, r1
	sub r3, r25, r28
	slli r4, r28, 2
	add r4, r13, r4
.LBB178_101:
	ldw r5, r4+0
	stw r1+0, r5
	addi r1, r1, 4
	addi r3, r3, -1
	addi r4, r4, 4
	bne r3, r0, .LBB178_101
.LBB178_102:
	slli r5, r25, 2
	add r3, r13, r0
	add r4, r24, r0
	jal r31, memcpy
.LBB178_103:
	ldw r28, sp+120
	ldw r27, sp+124
	ldw r26, sp+128
	ldw r25, sp+132
	ldw r24, sp+136
	ldw r23, sp+140
	ldw r22, sp+144
	ldw r21, sp+148
	ldw r20, sp+152
	ldw r19, sp+156
	ldw r18, sp+160
	ldw r17, sp+164
	ldw r16, sp+168
	ldw r15, sp+172
	ldw r14, sp+176
	ldw r13, sp+180
	ldw r12, sp+184
	ldw r11, sp+188
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 192
	jalr r0, r31, 0
.Lfunc_end178:
	.size	sort_merge, .Lfunc_end178-sort_merge
                                        # -- End function
	.globl	pli_sort_next                   # -- Begin function pli_sort_next
	.p2align	2
	.type	pli_sort_next,@function
pli_sort_next:                          # @pli_sort_next
# %bb.0:
	ldw r1, r3+4
	bne r1, r0, .LBB179_2
.LBB179_1:
	ldw r1, r3+8
	beq r1, r0, .LBB179_4
.LBB179_2:
	add r1, r0, r0
.LBB179_3:
	jalr r0, r31, 0
.LBB179_4:
	ldw r1, r3+1096
	beq r1, r0, .LBB179_2
.LBB179_5:
	ldw r1, r3+1100
	ldw r4, r3+1088
	bge r1, r4, .LBB179_2
.LBB179_6:
	addi r1, r1, 1
	stw r3+1100, r1
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
	jal r0, .LBB179_3
.Lfunc_end179:
	.size	pli_sort_next, .Lfunc_end179-pli_sort_next
                                        # -- End function
	.globl	pli_sort_rec                    # -- Begin function pli_sort_rec
	.p2align	2
	.type	pli_sort_rec,@function
pli_sort_rec:                           # @pli_sort_rec
# %bb.0:
	ldw r1, r3+1080
	ldw r4, r3+1096
	ldw r3, r3+1100
	slli r3, r3, 2
	add r3, r4, r3
	ldw r3, r3+-4
	slli r3, r3, 2
	add r1, r1, r3
	ldw r1, r1+0
	jalr r0, r31, 0
.Lfunc_end180:
	.size	pli_sort_rec, .Lfunc_end180-pli_sort_rec
                                        # -- End function
	.globl	pli_sort_len                    # -- Begin function pli_sort_len
	.p2align	2
	.type	pli_sort_len,@function
pli_sort_len:                           # @pli_sort_len
# %bb.0:
	ldw r1, r3+1084
	ldw r4, r3+1096
	ldw r3, r3+1100
	slli r3, r3, 2
	add r3, r4, r3
	ldw r3, r3+-4
	slli r3, r3, 2
	add r1, r1, r3
	ldw r1, r1+0
	jalr r0, r31, 0
.Lfunc_end181:
	.size	pli_sort_len, .Lfunc_end181-pli_sort_len
                                        # -- End function
	.globl	pli_sort_got                    # -- Begin function pli_sort_got
	.p2align	2
	.type	pli_sort_got,@function
pli_sort_got:                           # @pli_sort_got
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r4, r0, 8
	beq r1, r4, .LBB182_7
.LBB182_1:
	addi r4, r0, 16
	bne r1, r4, .LBB182_8
.LBB182_2:
	ldw r1, r3+4
	bne r1, r0, .LBB182_6
.LBB182_3:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stderr)
	blt r1, r3, .LBB182_5
.LBB182_4:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB182_5:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.214)
	addi r4, r4, %lo(.L.str.214)
	lui r6, %hi(.L.str.93)
	addi r6, r6, %lo(.L.str.93)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB182_6:
	addi r1, r0, 1
	stw r3+4, r1
.LBB182_7:
	addi r1, r0, 1
	stw r3+8, r1
.LBB182_8:
	jalr r0, r31, 0
.Lfunc_end182:
	.size	pli_sort_got, .Lfunc_end182-pli_sort_got
                                        # -- End function
	.globl	pli_sort_close                  # -- Begin function pli_sort_close
	.p2align	2
	.type	pli_sort_close,@function
pli_sort_close:                         # @pli_sort_close
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r11, r3, r0
	ldw r12, r3+4
	ldw r1, r3+1088
	addi r3, r0, 1
	blt r1, r3, .LBB183_3
.LBB183_1:
	add r13, r0, r0
	add r14, r0, r0
.LBB183_2:
	ldw r1, r11+1080
	add r1, r1, r13
	ldw r3, r1+0
	jal r31, free
	addi r14, r14, 1
	ldw r1, r11+1088
	addi r13, r13, 4
	blt r14, r1, .LBB183_2
.LBB183_3:
	ldw r3, r11+1080
	jal r31, free
	ldw r3, r11+1084
	jal r31, free
	ldw r3, r11+1096
	jal r31, free
	lui r1, %hi(sort_e15)
	ldw r3, r1+%lo(sort_e15)
	bne r3, r11, .LBB183_5
.LBB183_4:
	stw r1+%lo(sort_e15), r0
.LBB183_5:
	addi r1, r0, 0
	seq r1, r12, r1
	addi r1, r1, -1
	andi r12, r1, 16
	add r3, r11, r0
	jal r31, free
	add r1, r12, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end183:
	.size	pli_sort_close, .Lfunc_end183-pli_sort_close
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
	bne r1, r0, .LBB184_9
.LBB184_1:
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
	bne r1, r0, .LBB184_9
.LBB184_2:
	addi r3, r11, 238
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
	ble r1, r13, .LBB184_5
.LBB184_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB184_4:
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
	bgt r1, r13, .LBB184_4
.LBB184_5:
	ldw r1, r11+72
	bne r1, r0, .LBB184_9
.LBB184_6:
	lui r7, %hi(.L.str.94)
	addi r7, r7, %lo(.L.str.94)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB184_9
.LBB184_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB184_8:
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
	bgt r1, r13, .LBB184_8
.LBB184_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB184_13
.LBB184_10:
	lui r7, %hi(.L.str.95)
	addi r7, r7, %lo(.L.str.95)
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
	ble r1, r12, .LBB184_13
.LBB184_11:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB184_12:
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
	bgt r1, r12, .LBB184_12
.LBB184_13:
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
.Lfunc_end184:
	.size	pli_rec_begin, .Lfunc_end184-pli_rec_begin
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
	beq r1, r0, .LBB185_8
.LBB185_1:
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r12, r3, r0
	ldw r16, r3+184
	ldw r3, r3+196
	beq r3, r0, .LBB185_3
.LBB185_2:
	jal r31, free
	stw r12+196, r0
.LBB185_3:
	ldw r1, r12+80
	beq r15, r0, .LBB185_11
.LBB185_4:
	andi r1, r1, 256
	bne r1, r0, .LBB185_15
.LBB185_5:
	lui r7, %hi(.L.str.97)
	addi r7, r7, %lo(.L.str.97)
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
	ble r3, r11, .LBB185_38
.LBB185_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB185_7:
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
	bgt r3, r11, .LBB185_7
	jal r0, .LBB185_37
.LBB185_8:
	lui r7, %hi(.L.str.96)
	addi r7, r7, %lo(.L.str.96)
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
	ble r3, r11, .LBB185_38
.LBB185_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB185_10:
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
	bgt r3, r11, .LBB185_10
	jal r0, .LBB185_37
.LBB185_11:
	andi r1, r1, 64
	bne r1, r0, .LBB185_31
.LBB185_12:
	lui r7, %hi(.L.str.99)
	addi r7, r7, %lo(.L.str.99)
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
	ble r3, r11, .LBB185_38
.LBB185_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB185_14:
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
	bgt r3, r11, .LBB185_14
	jal r0, .LBB185_37
.LBB185_15:
	ldw r4, r16+4
	addi r3, r0, 1
	blt r4, r3, .LBB185_26
.LBB185_16:
	ldw r1, r16+0
	addi r6, r0, 32
	add r7, r0, r0
.LBB185_17:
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
	blt r9, r3, .LBB185_30
.LBB185_18:
	ldw r10, r10+0
	add lr, r0, r0
.LBB185_19:
	add r15, r6, r0
	bge lr, r8, .LBB185_22
.LBB185_20:
	add r15, r10, lr
	ldbu r15, r15+0
	add r16, r6, r0
	blt lr, r13, .LBB185_23
.LBB185_21:
	beq r15, r16, .LBB185_24
	jal r0, .LBB185_25
.LBB185_22:
	add r16, r6, r0
	bge lr, r13, .LBB185_21
.LBB185_23:
	add r16, r14, lr
	ldbu r16, r16+0
	bne r15, r16, .LBB185_25
.LBB185_24:
	addi lr, lr, 1
	bne r9, lr, .LBB185_19
	jal r0, .LBB185_30
.LBB185_25:
	sltu r8, r15, r16
	addi r9, r5, 1
	xor r9, r9, r7
	sub r8, r0, r8
	and r9, r9, r8
	xor r7, r7, r9
	xor r4, r4, r5
	and r4, r4, r8
	xor r4, r5, r4
	blt r7, r4, .LBB185_17
.LBB185_26:
	lui r15, %hi(onkey_s)
	stw r15+%lo(onkey_s), r14
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r13
	addi r3, r12, 240
	addi r6, r12, 88
	lui r7, %hi(.L.str.98)
	addi r7, r7, %lo(.L.str.98)
	addi r4, r0, 51
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB185_29
.LBB185_27:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB185_28:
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
	bgt r1, r11, .LBB185_28
.LBB185_29:
	stw r15+%lo(onkey_s), r0
	addi r1, r0, -1
	jal r0, .LBB185_38
.LBB185_30:
	stw r12+188, r5
	jal r0, .LBB185_33
.LBB185_31:
	ldw r1, r12+188
	addi r5, r1, 1
	ldw r1, r16+4
	bge r5, r1, .LBB185_34
.LBB185_32:
	stw r12+188, r5
	ldw r1, r16+0
.LBB185_33:
	slli r3, r5, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB185_38
.LBB185_34:
	stw r12+188, r1
	addi r3, r12, 236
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
	ble r3, r11, .LBB185_38
.LBB185_35:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB185_36:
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
	bgt r3, r11, .LBB185_36
.LBB185_37:
	add r1, r13, r0
.LBB185_38:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end185:
	.size	pli_read, .Lfunc_end185-pli_read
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
	bne r7, r5, .LBB186_2
.LBB186_1:
	ldw r1, r1+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB186_2:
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
	lui r7, %hi(.L.str.101)
	addi r7, r7, %lo(.L.str.101)
	lui r9, %hi(.L.str.100)
	addi r9, r9, %lo(.L.str.100)
	xor r9, r9, r7
	sub r5, r0, r5
	and r5, r9, r5
	xor r7, r7, r5
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r8
	lui r5, %hi(onkey_n)
	stw r5+%lo(onkey_n), r1
	addi r1, r3, 241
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
	ble r1, r11, .LBB186_5
.LBB186_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB186_4:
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
	bgt r1, r11, .LBB186_4
.LBB186_5:
	stw r12+%lo(onkey_s), r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end186:
	.size	pli_read_into, .Lfunc_end186-pli_read_into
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
	ble r1, r5, .LBB187_5
.LBB187_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	addi r1, r3, 241
	addi r8, r3, 88
	lui r7, %hi(.L.str.102)
	addi r7, r7, %lo(.L.str.102)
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
	ble r1, r11, .LBB187_4
.LBB187_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB187_3:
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
	bgt r1, r11, .LBB187_3
.LBB187_4:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB187_6
.LBB187_5:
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
.LBB187_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end187:
	.size	pli_read_into_var, .Lfunc_end187-pli_read_into_var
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
	beq r1, r0, .LBB188_2
.LBB188_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+196
	jal r0, .LBB188_6
.LBB188_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.103)
	addi r7, r7, %lo(.L.str.103)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB188_5
.LBB188_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB188_4:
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
	bgt r1, r11, .LBB188_4
.LBB188_5:
	add r1, r0, r0
.LBB188_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end188:
	.size	pli_read_set, .Lfunc_end188-pli_read_set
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
.Lfunc_end189:
	.size	pli_read_keyto, .Lfunc_end189-pli_read_keyto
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
	stw sp+24, r20
	add r11, r9, r0
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r16, r4, r0
	add r17, r3, r0
	lui r20, %hi(io_line)
	stw r20+%lo(io_line), r9
	ldw r3, r3+196
	beq r3, r0, .LBB190_2
.LBB190_1:
	jal r31, free
	stw r17+196, r0
.LBB190_2:
	lui r6, %hi(.L.str.104)
	addi r6, r6, %lo(.L.str.104)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB190_6
.LBB190_3:
	ldw r18, r17+200
	beq r18, r0, .LBB190_5
.LBB190_4:
	ldw r19, r17+212
	stw r17+200, r0
	stw r17+212, r0
	ldw r1, r17+204
	add r4, r18, r1
	ldw r5, r17+208
	ldw r7, r17+216
	ldw r8, r17+220
	ldw r9, r17+224
	add r3, r17, r0
	add r6, r19, r0
	jal r31, rec_put
	add r3, r18, r0
	jal r31, free
	add r3, r19, r0
	jal r31, free
.LBB190_5:
	stw r20+%lo(io_line), r11
	add r3, r17, r0
	add r4, r16, r0
	add r5, r15, r0
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	add r9, r11, r0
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
	jal r0, rec_put
.LBB190_6:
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
.Lfunc_end190:
	.size	pli_write, .Lfunc_end190-pli_write
                                        # -- End function
	.p2align	2                               # -- Begin function rec_out_check
	.type	rec_out_check,@function
rec_out_check:                          # @rec_out_check
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+80
	andi r3, r1, 24
	beq r3, r0, .LBB191_3
.LBB191_1:
	addi r3, r0, 0
	sne r7, r4, r3
	andi r1, r1, 256
	seq r1, r1, r3
	xor r1, r7, r1
	beq r1, r0, .LBB191_6
.LBB191_2:
	addi r1, r0, 1
	jal r0, .LBB191_13
.LBB191_3:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.216)
	addi r3, r3, %lo(.L.str.216)
	lui r4, %hi(.L.str.215)
	addi r4, r4, %lo(.L.str.215)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r7, r3, r1
	addi r3, r0, 8
	addi r4, r0, 1000
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB191_12
.LBB191_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB191_5:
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
	bgt r1, r11, .LBB191_5
	jal r0, .LBB191_12
.LBB191_6:
	beq r4, r0, .LBB191_8
.LBB191_7:
	lui r7, %hi(.L.str.217)
	addi r7, r7, %lo(.L.str.217)
	jal r0, .LBB191_9
.LBB191_8:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.219)
	addi r3, r3, %lo(.L.str.219)
	lui r4, %hi(.L.str.218)
	addi r4, r4, %lo(.L.str.218)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r7, r3, r1
.LBB191_9:
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB191_12
.LBB191_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB191_11:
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
	bgt r1, r11, .LBB191_11
.LBB191_12:
	add r1, r0, r0
.LBB191_13:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end191:
	.size	rec_out_check, .Lfunc_end191-rec_out_check
                                        # -- End function
	.p2align	2                               # -- Begin function rec_put
	.type	rec_put,@function
rec_put:                                # @rec_put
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
	add r10, r5, r0
	add r1, r4, r0
	add r11, r3, r0
	ldw r12, r3+184
	ldw r4, r12+4
	beq r8, r0, .LBB192_16
.LBB192_1:
	addi r3, r0, 1
	blt r4, r3, .LBB192_17
.LBB192_2:
	ldw r5, r12+0
	addi r8, r0, 32
	add r13, r0, r0
.LBB192_3:
	add lr, r13, r4
	srli lr, lr, 1
	slli r14, lr, 4
	add r16, r5, r14
	ldw r14, r16+4
	xor r15, r14, r7
	sgt r17, r14, r7
	sub r17, r0, r17
	and r15, r15, r17
	xor r15, r7, r15
	blt r15, r3, .LBB192_12
.LBB192_4:
	ldw r16, r16+0
	add r17, r0, r0
.LBB192_5:
	add r18, r8, r0
	blt r17, r14, .LBB192_8
.LBB192_6:
	add r19, r8, r0
	blt r17, r7, .LBB192_9
.LBB192_7:
	beq r18, r19, .LBB192_10
	jal r0, .LBB192_11
.LBB192_8:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r8, r0
	bge r17, r7, .LBB192_7
.LBB192_9:
	add r19, r6, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB192_11
.LBB192_10:
	addi r17, r17, 1
	bne r15, r17, .LBB192_5
	jal r0, .LBB192_12
.LBB192_11:
	sltu r14, r18, r19
	addi r15, lr, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor r4, r4, lr
	and r4, r4, r14
	xor r4, lr, r4
	blt r13, r4, .LBB192_3
	jal r0, .LBB192_18
.LBB192_12:
	lui r13, %hi(onkey_s)
	stw r13+%lo(onkey_s), r6
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r7
	addi r3, r11, 240
	addi r6, r11, 88
	lui r7, %hi(.L.str.220)
	addi r7, r7, %lo(.L.str.220)
	addi r11, r0, 52
	add r4, r11, r0
	add r5, r9, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r12, .LBB192_15
.LBB192_13:
	lui r15, %hi(on_st)
.LBB192_14:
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
	bgt r1, r12, .LBB192_14
.LBB192_15:
	stw r13+%lo(onkey_s), r0
	jal r0, .LBB192_20
.LBB192_16:
	add r3, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
	ldw r1, r12+4
	addi r13, r1, -1
	jal r0, .LBB192_19
.LBB192_17:
	add r13, r0, r0
.LBB192_18:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
.LBB192_19:
	stw r11+188, r13
	addi r1, r0, 1
	stw r11+192, r1
.LBB192_20:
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
.Lfunc_end192:
	.size	rec_put, .Lfunc_end192-rec_put
                                        # -- End function
	.globl	pli_locate                      # -- Begin function pli_locate
	.p2align	2
	.type	pli_locate,@function
pli_locate:                             # @pli_locate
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
	add r11, r9, r0
	add r12, r8, r0
	add r14, r7, r0
	add r16, r6, r0
	add r13, r5, r0
	add r17, r4, r0
	add r15, r3, r0
	lui r20, %hi(io_line)
	stw r20+%lo(io_line), r9
	lui r6, %hi(.L.str.105)
	addi r6, r6, %lo(.L.str.105)
	add r4, r8, r0
	add r5, r9, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB193_18
.LBB193_1:
	ldw r1, r15+80
	andi r1, r1, 80
	addi r3, r0, 64
	bne r1, r3, .LBB193_9
.LBB193_2:
	ldw r18, r15+200
	beq r18, r0, .LBB193_4
.LBB193_3:
	ldw r19, r15+212
	stw r15+200, r0
	stw r15+212, r0
	ldw r1, r15+204
	add r4, r18, r1
	ldw r5, r15+208
	ldw r7, r15+216
	ldw r8, r15+220
	ldw r9, r15+224
	add r3, r15, r0
	add r6, r19, r0
	jal r31, rec_put
	add r3, r18, r0
	jal r31, free
	add r3, r19, r0
	jal r31, free
.LBB193_4:
	stw r20+%lo(io_line), r11
	addi r1, r0, 0
	sgt r1, r17, r1
	sub r1, r0, r1
	and r18, r17, r1
	add r1, r13, r18
	addi r3, r1, 1
	addi r4, r0, 1
	jal r31, calloc
	beq r1, r0, .LBB193_12
.LBB193_5:
	add r17, r1, r0
	stw r15+212, r0
	beq r12, r0, .LBB193_8
.LBB193_6:
	addi r3, r14, 1
	jal r31, malloc
	stw r15+212, r1
	beq r1, r0, .LBB193_15
.LBB193_7:
	add r3, r1, r0
	add r4, r16, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB193_8:
	stw r15+200, r17
	stw r15+204, r13
	stw r15+208, r18
	stw r15+216, r14
	stw r15+220, r12
	stw r15+224, r11
	add r1, r17, r13
	jal r0, .LBB193_19
.LBB193_9:
	lui r7, %hi(.L.str.106)
	addi r7, r7, %lo(.L.str.106)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB193_18
.LBB193_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB193_11:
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
	bgt r1, r11, .LBB193_11
	jal r0, .LBB193_18
.LBB193_12:
	lui r7, %hi(.L.str.107)
	addi r7, r7, %lo(.L.str.107)
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB193_18
.LBB193_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB193_14:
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
	bgt r1, r11, .LBB193_14
	jal r0, .LBB193_18
.LBB193_15:
	add r3, r17, r0
	jal r31, free
	lui r7, %hi(.L.str.107)
	addi r7, r7, %lo(.L.str.107)
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	ble r3, r1, .LBB193_18
.LBB193_16:
	add r11, r1, r0
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB193_17:
	addi r1, r3, -1
	stw r12+%lo(on_n), r1
	ldw r1, r13+%lo(on_st)
	mul r3, r3, r14
	add r1, r3, r1
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r3, r12+%lo(on_n)
	add r1, r0, r0
	bgt r3, r11, .LBB193_17
	jal r0, .LBB193_19
.LBB193_18:
	add r1, r0, r0
.LBB193_19:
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
.Lfunc_end193:
	.size	pli_locate, .Lfunc_end193-pli_locate
                                        # -- End function
	.globl	pli_read_ignore                 # -- Begin function pli_read_ignore
	.p2align	2
	.type	pli_read_ignore,@function
pli_read_ignore:                        # @pli_read_ignore
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+80
	andi r6, r1, 20
	beq r6, r0, .LBB194_5
.LBB194_1:
	andi r1, r1, 64
	bne r1, r0, .LBB194_8
.LBB194_2:
	lui r7, %hi(.L.str.108)
	addi r7, r7, %lo(.L.str.108)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB194_17
.LBB194_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB194_4:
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
	bgt r1, r11, .LBB194_4
	jal r0, .LBB194_17
.LBB194_5:
	lui r7, %hi(.L.str.96)
	addi r7, r7, %lo(.L.str.96)
	addi r3, r0, 8
	addi r4, r0, 1001
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB194_17
.LBB194_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB194_7:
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
	bgt r1, r11, .LBB194_7
	jal r0, .LBB194_17
.LBB194_8:
	ldw r1, r3+196
	beq r1, r0, .LBB194_10
.LBB194_9:
	add r11, r3, r0
	add r3, r1, r0
	add r12, r5, r0
	add r13, r4, r0
	jal r31, free
	add r4, r13, r0
	add r3, r11, r0
	add r5, r12, r0
	stw r11+196, r0
.LBB194_10:
	addi r1, r0, 1
	blt r4, r1, .LBB194_17
.LBB194_11:
	ldw r6, r3+184
	ldw r6, r6+4
	ldw r7, r3+188
	addi r7, r7, 1
	addi r4, r4, 1
.LBB194_12:
	bge r7, r6, .LBB194_14
.LBB194_13:
	stw r3+188, r7
	addi r7, r7, 1
	addi r4, r4, -1
	bgt r4, r1, .LBB194_12
	jal r0, .LBB194_17
.LBB194_14:
	stw r3+188, r6
	addi r1, r3, 236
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
	ble r1, r11, .LBB194_17
.LBB194_15:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB194_16:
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
	bgt r1, r11, .LBB194_16
.LBB194_17:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end194:
	.size	pli_read_ignore, .Lfunc_end194-pli_read_ignore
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
	bne r1, r0, .LBB195_4
.LBB195_1:
	lui r7, %hi(.L.str.109)
	addi r7, r7, %lo(.L.str.109)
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
	ble r1, r11, .LBB195_32
.LBB195_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB195_3:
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
	bgt r1, r11, .LBB195_3
	jal r0, .LBB195_32
.LBB195_4:
	add r11, r5, r0
	beq r9, r0, .LBB195_20
.LBB195_5:
	ldw r1, r3+184
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB195_16
.LBB195_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB195_7:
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
	blt r15, r9, .LBB195_23
.LBB195_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB195_9:
	add r18, r12, r0
	blt r17, r14, .LBB195_12
.LBB195_10:
	add r19, r12, r0
	blt r17, r8, .LBB195_13
.LBB195_11:
	beq r18, r19, .LBB195_14
	jal r0, .LBB195_15
.LBB195_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB195_11
.LBB195_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB195_15
.LBB195_14:
	addi r17, r17, 1
	bne r15, r17, .LBB195_9
	jal r0, .LBB195_23
.LBB195_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB195_7
.LBB195_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	addi r1, r3, 240
	addi r6, r3, 88
	lui r7, %hi(.L.str.98)
	addi r7, r7, %lo(.L.str.98)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r10, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB195_19
.LBB195_17:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB195_18:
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
	bgt r1, r11, .LBB195_18
.LBB195_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB195_32
.LBB195_20:
	ldw r5, r3+188
	blt r5, r0, .LBB195_26
.LBB195_21:
	ldw r1, r3+184
	ldw r7, r1+4
	bge r5, r7, .LBB195_26
.LBB195_22:
	ldw r1, r1+0
.LBB195_23:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB195_29
.LBB195_24:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB195_33
.LBB195_25:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB195_31
.LBB195_26:
	lui r7, %hi(.L.str.110)
	addi r7, r7, %lo(.L.str.110)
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
	ble r1, r11, .LBB195_32
.LBB195_27:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB195_28:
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
	bgt r1, r11, .LBB195_28
	jal r0, .LBB195_32
.LBB195_29:
	ldw r4, r3+196
	beq r4, r0, .LBB195_31
.LBB195_30:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB195_31:
	addi r1, r0, 1
	stw r3+192, r1
.LBB195_32:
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
.LBB195_33:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.79)
	addi r4, r4, %lo(.L.str.79)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end195:
	.size	pli_rewrite, .Lfunc_end195-pli_rewrite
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
	bne r1, r0, .LBB196_4
.LBB196_1:
	lui r1, %hi(.L.str.111)
	addi r1, r1, %lo(.L.str.111)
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
	ble r1, r11, .LBB196_30
.LBB196_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB196_3:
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
	bgt r1, r11, .LBB196_3
	jal r0, .LBB196_30
.LBB196_4:
	ldw r11, r3+184
	beq r6, r0, .LBB196_21
.LBB196_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB196_16
.LBB196_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB196_7:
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
	blt r14, r6, .LBB196_20
.LBB196_8:
	add r15, r0, r0
.LBB196_9:
	add r16, r10, r0
	bge r15, r13, .LBB196_12
.LBB196_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB196_13
.LBB196_11:
	beq r16, r17, .LBB196_14
	jal r0, .LBB196_15
.LBB196_12:
	add r17, r10, r0
	bge r15, r5, .LBB196_11
.LBB196_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB196_15
.LBB196_14:
	addi r15, r15, 1
	bne r14, r15, .LBB196_9
	jal r0, .LBB196_20
.LBB196_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB196_7
.LBB196_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	addi r1, r3, 240
	addi r6, r3, 88
	lui r8, %hi(.L.str.98)
	addi r8, r8, %lo(.L.str.98)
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
	ble r1, r11, .LBB196_19
.LBB196_17:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB196_18:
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
	bgt r1, r11, .LBB196_18
.LBB196_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB196_30
.LBB196_20:
	add r13, r3, r0
	jal r0, .LBB196_24
.LBB196_21:
	ldw r12, r3+188
	blt r12, r0, .LBB196_27
.LBB196_22:
	ldw r1, r11+4
	bge r12, r1, .LBB196_27
.LBB196_23:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB196_24:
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
	blt r1, r12, .LBB196_26
.LBB196_25:
	addi r1, r1, -1
	stw r13+188, r1
.LBB196_26:
	addi r1, r0, 1
	stw r13+192, r1
	jal r0, .LBB196_30
.LBB196_27:
	lui r1, %hi(.L.str.112)
	addi r1, r1, %lo(.L.str.112)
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
	ble r1, r11, .LBB196_30
.LBB196_28:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB196_29:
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
	bgt r1, r11, .LBB196_29
.LBB196_30:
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
.Lfunc_end196:
	.size	pli_delete, .Lfunc_end196-pli_delete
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
	blt r5, r4, .LBB197_6
.LBB197_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB197_2:
	ldw r7, r4+-40
	beq r7, r6, .LBB197_4
.LBB197_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB197_2
	jal r0, .LBB197_6
.LBB197_4:
	ldw r5, r4+0
	beq r5, r0, .LBB197_6
.LBB197_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB197_7
.LBB197_6:
	add r4, r0, r0
.LBB197_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end197:
	.size	pli_onkey, .Lfunc_end197-pli_onkey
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
	bgtu r1, r3, .LBB198_3
.LBB198_1:
	lui r4, %hi(.L.str.139)
	addi r4, r4, %lo(.L.str.139)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB198_3
.LBB198_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB198_4
.LBB198_3:
	add r3, r12, r0
.LBB198_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB198_6
.LBB198_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.115)
	addi r4, r4, %lo(.L.str.115)
	lui r5, %hi(.L.str.43)
	addi r5, r5, %lo(.L.str.43)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB198_7
.LBB198_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.114)
	addi r5, r5, %lo(.L.str.114)
	lui r6, %hi(.L.str.92)
	addi r6, r6, %lo(.L.str.92)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.88)
	addi r5, r5, %lo(.L.str.88)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB198_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end198:
	.size	open_dataset, .Lfunc_end198-open_dataset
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
	beq r1, r0, .LBB199_18
.LBB199_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB199_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB199_17
.LBB199_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB199_6
.LBB199_4:
	add r17, r15, r0
.LBB199_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB199_6:
	beq r16, r18, .LBB199_10
.LBB199_7:
	beq r16, r23, .LBB199_10
.LBB199_8:
	addi r25, r24, 1
	blt r25, r14, .LBB199_4
.LBB199_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB199_5
	jal r0, .LBB199_16
.LBB199_10:
	beq r24, r0, .LBB199_12
.LBB199_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB199_13
	jal r0, .LBB199_15
.LBB199_12:
	add r8, r0, r0
.LBB199_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB199_13
.LBB199_14:
	add r8, r20, r0
.LBB199_15:
	ldw r3, r12+184
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB199_2
	jal r0, .LBB199_17
.LBB199_16:
	add r11, r0, r0
.LBB199_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB199_19
.LBB199_18:
	add r11, r0, r0
.LBB199_19:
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
.Lfunc_end199:
	.size	card_load, .Lfunc_end199-card_load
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
.LBB200_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB200_7
.LBB200_2:
	beq r16, r20, .LBB200_21
.LBB200_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_21
.LBB200_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_21
.LBB200_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_21
.LBB200_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB200_15
.LBB200_7:
	beq r16, r20, .LBB200_21
.LBB200_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_21
.LBB200_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB200_18
.LBB200_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB200_18
.LBB200_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_18
.LBB200_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_18
.LBB200_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_18
.LBB200_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB200_18
.LBB200_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB200_19
.LBB200_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB200_19
.LBB200_17:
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
	jal r0, .LBB200_1
.LBB200_18:
	add r16, r14, r0
	jal r0, .LBB200_20
.LBB200_19:
	add r3, r14, r0
	jal r31, free
.LBB200_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB200_21:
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
.Lfunc_end200:
	.size	rec_load, .Lfunc_end200-rec_load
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
	bne r5, r3, .LBB201_3
.LBB201_1:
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
	beq r1, r0, .LBB201_8
.LBB201_2:
	ldw r5, r11+4
.LBB201_3:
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
	beq r15, r0, .LBB201_6
.LBB201_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB201_8
.LBB201_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB201_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB201_8
.LBB201_7:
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
.LBB201_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.113)
	addi r4, r4, %lo(.L.str.113)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end201:
	.size	rec_add, .Lfunc_end201-rec_add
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
	blt r14, r15, .LBB202_38
.LBB202_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB202_3
.LBB202_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB202_34
.LBB202_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB202_6
.LBB202_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB202_4
.LBB202_5:
	ldw r1, sp+124
	jal r0, .LBB202_7
.LBB202_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB202_15
.LBB202_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB202_12
.LBB202_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB202_11
.LBB202_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB202_8
.LBB202_10:
	addi r1, r3, 1
	jal r0, .LBB202_14
.LBB202_11:
	addi r1, r1, 1
	jal r0, .LBB202_15
.LBB202_12:
	add r1, r3, r0
	bne r3, r0, .LBB202_15
.LBB202_13:
	add r1, r0, r0
.LBB202_14:
	stw sp+120, r0
.LBB202_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB202_18
.LBB202_16:
	stw sp+28, r0
.LBB202_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB202_18:
	bne r1, r23, .LBB202_22
.LBB202_19:
	add r3, r24, r0
	blt r23, r15, .LBB202_24
.LBB202_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB202_23
.LBB202_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB202_20
	jal r0, .LBB202_24
.LBB202_22:
	bge r1, r23, .LBB202_24
	jal r0, .LBB202_2
.LBB202_23:
	bltu r4, r5, .LBB202_2
.LBB202_24:
	blt r1, r15, .LBB202_33
.LBB202_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB202_28
.LBB202_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB202_27:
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
	beq r1, r3, .LBB202_30
.LBB202_28:
	blt r3, r23, .LBB202_26
.LBB202_29:
	add r5, r0, r0
	jal r0, .LBB202_27
.LBB202_30:
	stw sp+32, r1
.LBB202_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB202_17
.LBB202_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB202_31
	jal r0, .LBB202_16
.LBB202_33:
	stw sp+32, r1
	bne r1, r0, .LBB202_17
	jal r0, .LBB202_16
.LBB202_34:
	ldw r14, r12+4
	blt r14, r15, .LBB202_38
.LBB202_35:
	addi r1, r12, 11
.LBB202_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB202_40
.LBB202_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB202_36
	jal r0, .LBB202_39
.LBB202_38:
	bne r14, r0, .LBB202_40
.LBB202_39:
	stw r12+0, r0
.LBB202_40:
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
.Lfunc_end202:
	.size	mag_divmod, .Lfunc_end202-mag_divmod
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
	blt r1, r3, .LBB203_2
.LBB203_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB203_2:
	addi r1, r0, 15
	blt r16, r1, .LBB203_8
.LBB203_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB203_4:
	ldw r1, r3+0
	beq r1, r0, .LBB203_8
.LBB203_5:
	addi r4, r1, 236
	addi r3, r1, 244
	bgtu r4, r16, .LBB203_4
.LBB203_6:
	bleu r3, r16, .LBB203_4
.LBB203_7:
	sub r4, r16, r4
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 88
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB203_13
	jal r0, .LBB203_14
.LBB203_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB203_11
.LBB203_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB203_11
.LBB203_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.135)
	addi r4, r4, %lo(.L.str.135)
	jal r0, .LBB203_12
.LBB203_11:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.133)
	addi r4, r4, %lo(.L.str.133)
.LBB203_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB203_14
.LBB203_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.132)
	addi r4, r4, %lo(.L.str.132)
	add r5, r11, r0
	jal r31, fprintf
.LBB203_14:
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
.Lfunc_end203:
	.size	comment, .Lfunc_end203-comment
                                        # -- End function
	.p2align	2                               # -- Begin function dec_to_dbl
	.type	dec_to_dbl,@function
dec_to_dbl:                             # @dec_to_dbl
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	ldw r1, r3+0
	beq r1, r0, .LBB204_5
.LBB204_1:
	addi r1, r0, 45
	stb sp+28, r1
	addi r5, r0, 1
	ldw r4, r3+4
	beq r4, r0, .LBB204_6
.LBB204_2:
	addi r1, r0, 1
	blt r4, r1, .LBB204_7
.LBB204_3:
	add r1, r5, r4
	addi r6, sp, 28
	or  r5, r6, r5
	addi r6, r3, 11
.LBB204_4:
	addi r7, r4, -1
	add r4, r6, r4
	ldbu r4, r4+0
	addi r4, r4, 48
	stb r5+0, r4
	addi r5, r5, 1
	add r4, r7, r0
	bne r7, r0, .LBB204_4
	jal r0, .LBB204_8
.LBB204_5:
	add r5, r0, r0
	ldw r4, r3+4
	bne r4, r0, .LBB204_2
.LBB204_6:
	addi r1, r5, 1
	addi r4, sp, 28
	or  r4, r4, r5
	addi r5, r0, 48
	stb r4+0, r5
	jal r0, .LBB204_8
.LBB204_7:
	add r1, r5, r0
.LBB204_8:
	addi r11, sp, 28
	add r1, r11, r1
	ldw r3, r3+8
	sub r5, r0, r3
	lui r4, %hi(.L.str.166)
	addi r4, r4, %lo(.L.str.166)
	add r3, r1, r0
	jal r31, sprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end204:
	.size	dec_to_dbl, .Lfunc_end204-dec_to_dbl
                                        # -- End function
	.p2align	2                               # -- Begin function pic_edit
	.type	pic_edit,@function
pic_edit:                               # @pic_edit
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+4, fp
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
	stw sp+68, r25
	stw sp+64, r26
	stw sp+60, r27
	stw sp+56, r28
	addi r7, r0, -1
	lui r8, 4
	ble r5, r7, .LBB205_2
.LBB205_1:
	addi r1, r0, 1
	jal r0, .LBB205_3
.LBB205_2:
	addi r1, r8, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r9, r0, 0
	sne r1, r1, r9
.LBB205_3:
	stw sp+52, r1
	addi r9, r8, 1040
	add r9, r3, r9
	ldw r9, r9+0
	beq r9, r0, .LBB205_119
.LBB205_4:
	addi r8, r8, 1024
	add r8, r3, r8
	ldw r12, r8+0
	addi r14, r0, 1
	blt r12, r14, .LBB205_126
.LBB205_5:
	addi r10, r0, 0
	slt r1, r5, r10
	stw sp+44, r1
	sub r9, r0, r1
	andi lr, r9, 8
	addi r1, lr, 32
	stw sp+40, r1
	andi lr, r9, 13
	addi r1, lr, 32
	stw sp+48, r1
	andi lr, r9, 11
	xori r1, lr, 43
	stw sp+36, r1
	andi lr, r9, 6
	xori r1, lr, 43
	stw sp+32, r1
	lui lr, %hi(.L.str.164)
	addi lr, lr, %lo(.L.str.164)
	lui r11, %hi(.L.str.165)
	addi r11, r11, %lo(.L.str.165)
	xor r11, r11, lr
	and r11, r11, r9
	xor r1, lr, r11
	andi r9, r9, 9
	addi r9, r9, 32
	stw sp+28, r9
	addi r17, r3, 136
	addi r18, r3, 1
	addi r19, r0, 136
	addi r20, r0, 54
	add r21, r7, r0
	add r24, r0, r0
	add r9, r0, r0
	add r23, r0, r0
	add r22, r0, r0
	add r25, r0, r0
	jal r0, .LBB205_9
.LBB205_6:
	addi lr, r0, 66
	seq lr, r27, lr
	seq r11, r9, r10
	sub lr, r0, lr
	xori r12, r27, 32
	and lr, r12, lr
	xor lr, r27, lr
	andi r12, r24, 255
	addi r13, r0, 42
	seq r12, r12, r13
	sub r12, r0, r12
	andi r12, r12, 10
	addi r12, r12, 32
	xor lr, lr, r12
	sub r11, r0, r11
	and lr, lr, r11
	xor lr, r12, lr
	add r11, r6, r23
	stb r11+0, lr
.LBB205_7:
	addi r23, r23, 1
.LBB205_8:
	ldw r12, r8+0
	addi r21, r21, -1
	addi r17, r17, 136
	addi r18, r18, 136
	bge r25, r12, .LBB205_126
.LBB205_9:
	add fp, r25, r0
	mul lr, r25, r19
	add r28, r3, lr
	ldbu r27, r28+0
	addi r11, r27, -36
	addi r25, r25, 1
	bgtu r11, r20, .LBB205_69
.LBB205_10:
	slli r13, r11, 2
	lui lr, %hi(.LJTI205_0)
	addi lr, lr, %lo(.LJTI205_0)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB205_11:
	add r26, r3, r0
	add r16, r12, r0
	add lr, r0, r0
.LBB205_12:
	ldbu r15, r26+0
	seq r15, r15, r27
	add lr, lr, r15
	addi r16, r16, -1
	addi r26, r26, 136
	bne r16, r0, .LBB205_12
.LBB205_13:
	addi r26, r0, 1
	bne lr, r26, .LBB205_22
.LBB205_14:
	addi r11, r0, 36
	addi lr, r0, 44
	bgt r27, lr, .LBB205_29
.LBB205_15:
	addi lr, r0, 40
	beq r27, lr, .LBB205_32
.LBB205_16:
	addi r12, r0, 43
	add lr, r11, r0
	bne r27, r12, .LBB205_33
.LBB205_17:
	ldw lr, sp+36
	jal r0, .LBB205_33
.LBB205_18:
	beq r9, r0, .LBB205_38
.LBB205_19:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB205_38
.LBB205_20:
	slli r9, r9, 2
	lui lr, %hi(.LJTI205_5)
	addi lr, lr, %lo(.LJTI205_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB205_21:
	ldw r9, sp+40
	jal r0, .LBB205_37
.LBB205_22:
	addi lr, r0, 47
	bgtu r11, lr, .LBB205_69
.LBB205_23:
	lui lr, %hi(.LJTI205_1)
	addi lr, lr, %lo(.LJTI205_1)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB205_24:
	add lr, fp, r0
	add r16, r3, r0
	beq fp, r0, .LBB205_27
.LBB205_25:
	ldbu r15, r16+0
	beq r15, r27, .LBB205_55
.LBB205_26:
	addi r16, r16, 136
	addi lr, lr, -1
	bne lr, r0, .LBB205_25
.LBB205_27:
	addi r9, r23, 1
	add lr, r6, r23
	addi r11, r0, 32
	stb lr+0, r11
	add r23, r9, r0
	add r9, r26, r0
	add r24, r27, r0
	jal r0, .LBB205_8
.LBB205_28:
	addi lr, r0, 90
	seq lr, r27, lr
	andi r11, r24, 255
	seq r11, r11, r10
	xor r12, r27, r24
	sub r13, r0, r11
	and r12, r12, r13
	xor r24, r24, r12
	sne r9, r9, r10
	or  r9, r11, r9
	add r11, r4, r22
	ldbu r11, r11+0
	addi r12, r0, 48
	seq r12, r11, r12
	and r9, r9, r12
	sub lr, r0, lr
	andi lr, lr, 10
	xor lr, lr, r11
	sub r12, r0, r9
	xori lr, lr, 42
	and lr, lr, r12
	xor lr, r11, lr
	add r11, r6, r23
	stb r11+0, lr
	jal r0, .LBB205_111
.LBB205_29:
	addi r12, r0, 45
	ldw lr, sp+48
	beq r27, r12, .LBB205_33
.LBB205_30:
	addi r12, r0, 83
	add lr, r11, r0
	bne r27, r12, .LBB205_33
.LBB205_31:
	ldw lr, sp+32
	jal r0, .LBB205_33
.LBB205_32:
	ldw lr, sp+40
.LBB205_33:
	addi r11, r23, 1
	add r12, r6, r23
	stb r12+0, lr
	add r23, r11, r0
	jal r0, .LBB205_8
.LBB205_34:
	ldw r9, sp+36
	jal r0, .LBB205_37
.LBB205_35:
	ldw r9, sp+32
	jal r0, .LBB205_37
.LBB205_36:
	ldw r9, sp+48
.LBB205_37:
	add lr, r6, r23
	stb lr+-1, r9
.LBB205_38:
	add r9, r4, r22
	ldb r13, r9+0
	add r11, r6, r23
	stb r11+0, r13
	addi r23, r23, 1
	addi r22, r22, 1
	addi r9, r27, -73
	addi lr, r0, 16
	bgtu r9, lr, .LBB205_47
.LBB205_39:
	slli r9, r9, 2
	lui lr, %hi(.LJTI205_6)
	addi lr, lr, %lo(.LJTI205_6)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r0, r0
	jalr r0, lr, 0
.LBB205_40:
	addi r9, r0, 84
	bne r27, r9, .LBB205_42
.LBB205_41:
	add r9, r1, r13
	ldbu r13, r9+-48
	jal r0, .LBB205_44
.LBB205_42:
	addi r9, r0, -1
	sgt r9, r5, r9
	addi lr, r0, 73
	seq lr, r27, lr
	and r9, r9, lr
	bne r9, r0, .LBB205_41
.LBB205_43:
	addi r9, r0, 82
	seq r9, r27, r9
	ldw lr, sp+44
	and r9, lr, r9
	bne r9, r0, .LBB205_41
.LBB205_44:
	stb r11+0, r13
	add r9, r0, r0
	jal r0, .LBB205_8
.LBB205_45:
	addi r9, r0, 48
	bne r13, r9, .LBB205_47
.LBB205_46:
	addi r9, r0, 32
	stb r11+0, r9
.LBB205_47:
	add r9, r0, r0
	jal r0, .LBB205_8
.LBB205_48:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB205_38
.LBB205_49:
	add r9, r6, r23
	add lr, r0, r0
.LBB205_50:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB205_50
.LBB205_51:
	blt r12, r14, .LBB205_38
.LBB205_52:
	addi lr, r11, 1
	add r12, r0, r0
.LBB205_53:
	add r13, lr, r12
	ldbu r13, r13+0
	add r16, r9, r12
	stb r16+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB205_53
.LBB205_54:
	add r23, r23, r12
	jal r0, .LBB205_38
.LBB205_55:
	addi lr, r0, 50
	bgtu r11, lr, .LBB205_69
.LBB205_56:
	lui lr, %hi(.LJTI205_2)
	addi lr, lr, %lo(.LJTI205_2)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB205_57:
	add r16, r4, r22
	ldbu r11, r16+0
	beq r9, r0, .LBB205_109
.LBB205_58:
	andi r9, r11, 255
	addi lr, r0, 48
	bne r9, lr, .LBB205_85
.LBB205_59:
	addi r9, r0, 1
	addi r11, r0, 32
	jal r0, .LBB205_110
.LBB205_60:
	bge r25, r12, .LBB205_76
.LBB205_61:
	add r11, r12, r21
	add r16, r17, r0
	add r13, r0, r0
.LBB205_62:
	ldbu lr, r16+0
	addi r12, r0, 62
	seq lr, lr, r12
	sub lr, r0, lr
	xori r12, r13, 1
	and lr, r12, lr
	xor r13, r13, lr
	addi r11, r11, -1
	addi r16, r16, 136
	bne r11, r0, .LBB205_62
.LBB205_63:
	beq r13, r0, .LBB205_76
.LBB205_64:
	ldw r7, r28+132
	addi r24, r0, 60
	blt r7, r14, .LBB205_68
.LBB205_65:
	add r7, r6, r23
	add r9, r0, r0
.LBB205_66:
	add lr, r7, r9
	addi r11, r0, 32
	stb lr+0, r11
	addi r9, r9, 1
	ldw lr, r28+132
	blt r9, lr, .LBB205_66
.LBB205_67:
	add r23, r23, r9
.LBB205_68:
	add r9, r14, r0
	add r7, fp, r0
	jal r0, .LBB205_8
.LBB205_69:
	addi lr, r27, -67
	andi lr, lr, 255
	addi r11, r0, 1
	bgtu lr, r11, .LBB205_82
.LBB205_70:
	add lr, r6, r23
	blt r5, r11, .LBB205_88
.LBB205_71:
	addi r11, r0, 32
	stb lr+0, r11
	jal r0, .LBB205_91
.LBB205_72:
	beq r9, r0, .LBB205_96
.LBB205_73:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB205_96
.LBB205_74:
	slli r9, r9, 2
	lui lr, %hi(.LJTI205_3)
	addi lr, lr, %lo(.LJTI205_3)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB205_75:
	ldw r9, sp+40
	jal r0, .LBB205_95
.LBB205_76:
	ldw lr, r28+132
	blt lr, r14, .LBB205_8
.LBB205_77:
	add r11, r6, r23
	add r13, r0, r0
	jal r0, .LBB205_80
.LBB205_78:
	add lr, r18, r13
	ldbu lr, lr+0
.LBB205_79:
	add r12, r11, r13
	stb r12+0, lr
	addi r13, r13, 1
	ldw lr, r28+132
	bge r13, lr, .LBB205_84
.LBB205_80:
	beq r9, r0, .LBB205_78
.LBB205_81:
	addi lr, r0, 32
	jal r0, .LBB205_79
.LBB205_82:
	addi lr, r0, 41
	bne r27, lr, .LBB205_8
.LBB205_83:
	addi lr, r23, 1
	add r11, r6, r23
	ldw r12, sp+28
	stb r11+0, r12
	add r23, lr, r0
	jal r0, .LBB205_8
.LBB205_84:
	add r23, r23, r13
	jal r0, .LBB205_8
.LBB205_85:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB205_108
.LBB205_86:
	slli r9, r9, 2
	lui lr, %hi(.LJTI205_4)
	addi lr, lr, %lo(.LJTI205_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB205_87:
	ldw r9, sp+40
	jal r0, .LBB205_107
.LBB205_88:
	addi r11, r0, 67
	bne r27, r11, .LBB205_90
.LBB205_89:
	stb lr+0, r11
	addi r11, r0, 82
	jal r0, .LBB205_91
.LBB205_90:
	addi r11, r0, 68
	stb lr+0, r11
	addi r11, r0, 66
.LBB205_91:
	stb lr+1, r11
	addi r23, r23, 2
	jal r0, .LBB205_8
.LBB205_92:
	ldw r9, sp+36
	jal r0, .LBB205_95
.LBB205_93:
	ldw r9, sp+32
	jal r0, .LBB205_95
.LBB205_94:
	ldw r9, sp+48
.LBB205_95:
	add lr, r6, r23
	stb lr+-1, r9
.LBB205_96:
	andi r9, r24, 255
	sgtu lr, r9, r14
	sub lr, r0, lr
	xori r9, r9, 1
	and r9, r9, lr
	xori r24, r9, 1
	add r9, r0, r0
	jal r0, .LBB205_8
.LBB205_97:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB205_96
.LBB205_98:
	add r9, r6, r23
	add lr, r0, r0
.LBB205_99:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB205_99
.LBB205_100:
	blt r12, r14, .LBB205_96
.LBB205_101:
	addi lr, r11, 1
	add r12, r0, r0
.LBB205_102:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB205_102
.LBB205_103:
	add r23, r23, r12
	jal r0, .LBB205_96
.LBB205_104:
	ldw r9, sp+36
	jal r0, .LBB205_107
.LBB205_105:
	ldw r9, sp+32
	jal r0, .LBB205_107
.LBB205_106:
	ldw r9, sp+48
.LBB205_107:
	add lr, r6, r23
	stb lr+-1, r9
.LBB205_108:
	ldbu r11, r16+0
.LBB205_109:
	add r9, r0, r0
.LBB205_110:
	add lr, r6, r23
	stb lr+0, r11
.LBB205_111:
	addi r22, r22, 1
	jal r0, .LBB205_7
.LBB205_112:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	addi r13, r0, 1
	blt r9, r13, .LBB205_108
.LBB205_113:
	add r9, r6, r23
	add lr, r0, r0
.LBB205_114:
	add r12, r9, lr
	addi r15, r0, 32
	stb r12+0, r15
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB205_114
.LBB205_115:
	blt r12, r13, .LBB205_108
.LBB205_116:
	addi lr, r11, 1
	add r12, r0, r0
.LBB205_117:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB205_117
.LBB205_118:
	add r23, r23, r12
	jal r0, .LBB205_108
.LBB205_119:
	addi r9, r8, 1028
	add r9, r3, r9
	ldw r10, r9+0
	addi r9, r0, 1
	blt r10, r9, .LBB205_123
.LBB205_120:
	addi lr, r0, 48
	add r12, r4, r0
	add r11, r9, r0
.LBB205_121:
	ldbu r13, r12+0
	seq r13, r13, lr
	sub r13, r0, r13
	and r11, r11, r13
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r0, .LBB205_121
.LBB205_122:
	beq r11, r0, .LBB205_4
.LBB205_123:
	addi r4, r8, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r9, .LBB205_126
.LBB205_124:
	addi r5, r8, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB205_125:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB205_125
.LBB205_126:
	ldw r1, sp+52
	ldw r28, sp+56
	ldw r27, sp+60
	ldw r26, sp+64
	ldw r25, sp+68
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
	ldw fp, sp+4
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end205:
	.size	pic_edit, .Lfunc_end205-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI205_0,@object
.LJTI205_0:
	.word	.LBB205_11
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_11
	.word	.LBB205_69
	.word	.LBB205_28
	.word	.LBB205_11
	.word	.LBB205_6
	.word	.LBB205_11
	.word	.LBB205_6
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_18
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_60
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_18
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_18
	.word	.LBB205_11
	.word	.LBB205_18
	.word	.LBB205_69
	.word	.LBB205_72
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_18
	.word	.LBB205_28
	.size	.LJTI205_0, 220
	.type	.LJTI205_1,@object
.LJTI205_1:
	.word	.LBB205_24
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_24
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_24
	.word	.LBB205_6
	.word	.LBB205_24
	.word	.LBB205_6
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_60
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_24
	.size	.LJTI205_1, 192
	.type	.LJTI205_2,@object
.LJTI205_2:
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_6
	.word	.LBB205_57
	.word	.LBB205_6
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_60
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_6
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_57
	.word	.LBB205_69
	.word	.LBB205_69
	.word	.LBB205_72
	.size	.LJTI205_2, 204
	.type	.LJTI205_3,@object
.LJTI205_3:
	.word	.LBB205_95
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_75
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_92
	.word	.LBB205_96
	.word	.LBB205_94
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_97
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_96
	.word	.LBB205_93
	.size	.LJTI205_3, 192
	.type	.LJTI205_4,@object
.LJTI205_4:
	.word	.LBB205_107
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_87
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_104
	.word	.LBB205_108
	.word	.LBB205_106
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_112
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_108
	.word	.LBB205_105
	.size	.LJTI205_4, 192
	.type	.LJTI205_5,@object
.LJTI205_5:
	.word	.LBB205_37
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_21
	.word	.LBB205_38
	.word	.LBB205_38
	.word	.LBB205_34
	.word	.LBB205_38
	.word	.LBB205_36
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
	.word	.LBB205_48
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
	.word	.LBB205_35
	.size	.LJTI205_5, 192
	.type	.LJTI205_6,@object
.LJTI205_6:
	.word	.LBB205_40
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_40
	.word	.LBB205_8
	.word	.LBB205_40
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_8
	.word	.LBB205_45
	.size	.LJTI205_6, 68
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function sort_kw
	.type	sort_kw,@function
sort_kw:                                # @sort_kw
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r13, r4, r0
	add r11, r3, r0
	add r3, r4, r0
	jal r31, strlen
	add r12, r1, r0
	ldw r3, r11+0
	add r4, r13, r0
	add r5, r1, r0
	jal r31, strncmp
	add r3, r1, r0
	add r1, r0, r0
	bne r3, r0, .LBB206_2
.LBB206_1:
	ldw r1, r11+0
	add r1, r1, r12
	stw r11+0, r1
	addi r1, r0, 1
.LBB206_2:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end206:
	.size	sort_kw, .Lfunc_end206-sort_kw
                                        # -- End function
	.p2align	2                               # -- Begin function sort_fmt
	.type	sort_fmt,@function
sort_fmt:                               # @sort_fmt
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r12, r4, r0
	add r11, r3, r0
	ldw r3, r3+0
	lui r13, %hi(.L.str.200)
	addi r13, r13, %lo(.L.str.200)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB207_6
.LBB207_1:
	ldw r3, r11+0
	lui r13, %hi(.L.str.182)
	addi r13, r13, %lo(.L.str.182)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB207_6
.LBB207_2:
	ldw r3, r11+0
	lui r13, %hi(.L.str.201)
	addi r13, r13, %lo(.L.str.201)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB207_6
.LBB207_3:
	ldw r3, r11+0
	lui r13, %hi(.L.str.202)
	addi r13, r13, %lo(.L.str.202)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB207_6
.LBB207_4:
	ldw r3, r11+0
	lui r13, %hi(.L.str.203)
	addi r13, r13, %lo(.L.str.203)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB207_6
.LBB207_5:
	ldw r3, r11+0
	lui r13, %hi(.L.str.204)
	addi r13, r13, %lo(.L.str.204)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	add r3, r1, r0
	add r1, r0, r0
	bne r3, r0, .LBB207_7
.LBB207_6:
	ldbu r1, r13+0
	stb r12+0, r1
	ldbu r1, r13+1
	stb r12+1, r1
	stb r12+2, r0
	ldw r1, r11+0
	addi r1, r1, 2
	stw r11+0, r1
	addi r1, r0, 1
.LBB207_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end207:
	.size	sort_fmt, .Lfunc_end207-sort_fmt
                                        # -- End function
	.p2align	2                               # -- Begin function sort_dec
	.type	sort_dec,@function
sort_dec:                               # @sort_dec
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
	add r11, r8, r0
	beq r7, r0, .LBB208_10
.LBB208_1:
	addi r1, r0, 1
	blt r6, r1, .LBB208_19
.LBB208_2:
	ldw r7, r3+1052
	addi r1, r6, -1
	addi r8, r0, 0
	seq r7, r7, r8
	sub r7, r0, r7
	slli r4, r4, 2
	addi r8, r0, 13
	addi r9, r0, 11
	add r13, r0, r0
	add r14, r0, r0
	add r10, r0, r0
	jal r0, .LBB208_4
.LBB208_3:
	seq r13, r12, r8
	seq r12, r12, r9
	or  r13, r13, r12
	add r14, lr, r0
	addi r10, r10, 1
	beq r6, r10, .LBB208_32
.LBB208_4:
	add lr, r5, r10
	addi r12, lr, -4
	xor lr, lr, r12
	and lr, lr, r7
	xor lr, r12, lr
	blt lr, r0, .LBB208_7
.LBB208_5:
	ldw r12, r3+1084
	add r12, r12, r4
	ldw r12, r12+0
	bge lr, r12, .LBB208_7
.LBB208_6:
	ldw r12, r3+1080
	add r12, r12, r4
	ldw r12, r12+0
	add lr, r12, lr
	ldbu r12, lr+0
	jal r0, .LBB208_8
.LBB208_7:
	add r12, r0, r0
.LBB208_8:
	srli r15, r12, 4
	addi lr, r14, 1
	addi r16, sp, 28
	add r16, r16, r14
	stb r16+0, r15
	andi r12, r12, 15
	bge r10, r1, .LBB208_3
.LBB208_9:
	addi r14, r14, 2
	addi r15, sp, 28
	add lr, r15, lr
	stb lr+0, r12
	addi r10, r10, 1
	bne r6, r10, .LBB208_4
	jal r0, .LBB208_32
.LBB208_10:
	addi r7, r0, 1
	blt r6, r7, .LBB208_19
.LBB208_11:
	ldw r9, r3+1052
	addi r6, r6, -1
	beq r6, r0, .LBB208_20
.LBB208_12:
	addi r1, r0, 0
	seq r1, r9, r1
	sub r10, r0, r1
	slli lr, r4, 2
	addi r12, r0, 9
	addi r14, r0, 45
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
	jal r0, .LBB208_15
.LBB208_13:
	andi r15, r16, 255
	seq r15, r15, r14
	sub r15, r0, r15
	xori r16, r13, 1
	and r15, r16, r15
	xor r13, r13, r15
.LBB208_14:
	addi r8, r8, 1
	beq r6, r8, .LBB208_21
.LBB208_15:
	add r15, r5, r8
	addi r16, r15, -4
	xor r15, r15, r16
	and r15, r15, r10
	xor r15, r16, r15
	blt r15, r0, .LBB208_14
.LBB208_16:
	ldw r16, r3+1084
	add r16, r16, lr
	ldw r16, r16+0
	bge r15, r16, .LBB208_14
.LBB208_17:
	ldw r16, r3+1080
	add r16, r16, lr
	ldw r16, r16+0
	add r15, r16, r15
	ldbu r16, r15+0
	addi r15, r16, -48
	andi r17, r15, 255
	bgtu r17, r12, .LBB208_13
.LBB208_18:
	addi r16, r1, 1
	addi r17, sp, 28
	add r1, r17, r1
	stb r1+0, r15
	add r1, r16, r0
	jal r0, .LBB208_14
.LBB208_19:
	add r14, r0, r0
	add r13, r0, r0
	jal r0, .LBB208_32
.LBB208_20:
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
.LBB208_21:
	addi r10, r0, 0
	seq r9, r9, r10
	add r5, r8, r5
	addi r10, r5, -4
	xor r5, r5, r10
	sub r9, r0, r9
	and r5, r5, r9
	xor r5, r10, r5
	blt r5, r0, .LBB208_31
.LBB208_22:
	ldw r9, r3+1084
	slli r4, r4, 2
	add r9, r9, r4
	ldw r9, r9+0
	bge r5, r9, .LBB208_31
.LBB208_23:
	ldw r3, r3+1080
	add r3, r3, r4
	ldw r3, r3+0
	add r3, r3, r5
	ldbu r4, r3+0
	addi r3, r4, -48
	andi r5, r3, 255
	addi r9, r0, 10
	bgeu r5, r9, .LBB208_25
.LBB208_24:
	addi r14, r1, 1
	addi r4, sp, 28
	add r1, r4, r1
	stb r1+0, r3
	jal r0, .LBB208_32
.LBB208_25:
	addi r3, r0, 45
	bne r4, r3, .LBB208_27
.LBB208_26:
	add r14, r1, r0
	add r13, r7, r0
	jal r0, .LBB208_32
.LBB208_27:
	bne r8, r6, .LBB208_31
.LBB208_28:
	andi r3, r4, 240
	addi r5, r0, 208
	bne r3, r5, .LBB208_31
.LBB208_29:
	andi r3, r4, 15
	addi r4, r0, 9
	bgtu r3, r4, .LBB208_31
.LBB208_30:
	addi r13, r0, 1
	jal r0, .LBB208_24
.LBB208_31:
	add r14, r1, r0
.LBB208_32:
	addi r12, r0, 32
	add r3, r11, r0
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	addi r1, r0, 1
	blt r14, r1, .LBB208_35
.LBB208_33:
	sltu r1, r14, r12
	sub r1, r0, r1
	xori r3, r14, 32
	and r1, r3, r1
	xori r1, r1, 32
	addi r3, r11, 31
	addi r4, sp, 28
	add r4, r14, r4
	addi r4, r4, -1
	addi r5, r0, 9
.LBB208_34:
	ldb r6, r4+0
	sgt r7, r6, r5
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r3+0, r6
	addi r1, r1, -1
	addi r3, r3, -1
	addi r4, r4, -1
	bne r1, r0, .LBB208_34
.LBB208_35:
	add r1, r0, r0
.LBB208_36:
	add r3, r11, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB208_39
.LBB208_37:
	addi r1, r1, 1
	bne r1, r12, .LBB208_36
.LBB208_38:
	add r1, r0, r0
	jal r0, .LBB208_40
.LBB208_39:
	addi r1, r0, 0
	seq r1, r13, r1
	addi r1, r1, -1
	ori  r1, r1, 1
.LBB208_40:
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
.Lfunc_end208:
	.size	sort_dec, .Lfunc_end208-sort_dec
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
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.zero	8
	.zero	8
	.word	0
	.size	pli_sysprint, 248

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
	.comm	sfile_in,248,4
	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.6, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,248,4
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
	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"DISPLAY's message is empty"
	.size	.L.str.28, 27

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

	.type	.L.str.29,@object               # @.str.29
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.29:
	.asciz	"SUBSTR outside its string"
	.size	.L.str.29, 26

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	" "
	.size	.L.str.30, 2

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"ONCHAR assigned outside an ON-unit for CONVERSION"
	.size	.L.str.31, 50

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
	.zero	248
	.size	pli_sysin, 248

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
	.type	pli_dump.names,@object          # @pli_dump.names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
pli_dump.names:
	.word	.L.str.5
	.word	.L.str.35
	.word	.L.str.36
	.word	.L.str.37
	.word	.L.str.38
	.word	.L.str.39
	.size	pli_dump.names, 24

	.type	.L.str.35,@object               # @.str.35
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.35:
	.asciz	"IHEDUMC"
	.size	.L.str.35, 8

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"IHEDUMJ"
	.size	.L.str.36, 8

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"IHEDUMP"
	.size	.L.str.37, 8

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"IHEDUMT"
	.size	.L.str.38, 8

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"PLIDUMP"
	.size	.L.str.39, 8

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"PL1DUMP"
	.size	.L.str.41, 8

	.type	dump_used,@object               # @dump_used
	.local	dump_used
	.comm	dump_used,8,4
	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"a"
	.size	.L.str.42, 2

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"w"
	.size	.L.str.43, 2

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"%s: no %s data set; the program ends"
	.size	.L.str.44, 37

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"PL/I DUMP, %s at line %d\n"
	.size	.L.str.45, 26

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"PL/I DUMP %d, %s at line %d\n"
	.size	.L.str.46, 29

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"  calling trace: none kept\n"
	.size	.L.str.47, 28

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"  ON-units established, the latest first:\n"
	.size	.L.str.48, 43

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"    %s(%s)"
	.size	.L.str.49, 11

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.141
	.word	.L.str.142
	.word	.L.str.143
	.word	.L.str.144
	.word	.L.str.145
	.word	.L.str.57
	.word	.L.str.146
	.word	.L.str.147
	.size	io_names, 32

	.type	.L.str.50,@object               # @.str.50
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.50:
	.asciz	"    CONDITION"
	.size	.L.str.50, 14

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"    %s"
	.size	.L.str.51, 7

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.134
	.word	.L.str.148
	.word	.L.str.149
	.word	.L.str.150
	.word	.L.str.151
	.word	.L.str.152
	.word	.L.str.153
	.word	.L.str.154
	.word	.L.str.155
	.word	.L.str.156
	.word	.L.str.157
	.word	.L.str.134
	.word	.L.str.158
	.word	.L.str.159
	.word	.L.str.160
	.size	cond_names, 60

	.type	.L.str.52,@object               # @.str.52
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.52:
	.asciz	"%s%s\n"
	.size	.L.str.52, 6

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	" SYSTEM"
	.size	.L.str.53, 8

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	" SNAP"
	.size	.L.str.54, 6

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"  files open:\n"
	.size	.L.str.55, 15

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"    %s %s %s"
	.size	.L.str.56, 13

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"RECORD"
	.size	.L.str.57, 7

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"STREAM"
	.size	.L.str.58, 7

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"UPDATE"
	.size	.L.str.59, 7

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"OUTPUT"
	.size	.L.str.60, 7

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"INPUT"
	.size	.L.str.61, 6

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	" PRINT, line %d of page %d"
	.size	.L.str.62, 27

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	" %s%s, record %d"
	.size	.L.str.63, 17

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"DIRECT"
	.size	.L.str.64, 7

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"SEQUENTIAL"
	.size	.L.str.65, 11

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	" KEYED"
	.size	.L.str.66, 7

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	", TITLE('%s')"
	.size	.L.str.67, 14

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"%s ends the program"
	.size	.L.str.68, 20

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"IHEREST: no restart can be made; the program ends"
	.size	.L.str.69, 50

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.70, 24

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"FREE of the null pointer"
	.size	.L.str.71, 25

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"ALLOCATE: more storage than there can be"
	.size	.L.str.72, 41

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"ALLOCATE: an asterisk takes the current generation's extent, and there is none"
	.size	.L.str.73, 79

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"the area is full"
	.size	.L.str.74, 17

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.75, 41

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"the target area is too small"
	.size	.L.str.76, 29

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.77, 54

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.78, 44

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"pli: no storage\n"
	.size	.L.str.79, 17

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.80, 31

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.81, 66

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.82, 37

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.83, 45

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.84, 35

	.type	fpm,@object                     # @fpm
	.local	fpm
	.comm	fpm,17444,4
	.type	fpe,@object                     # @fpe
	.local	fpe
	.comm	fpe,17444,4
	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.85, 50

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"pli: no storage for the sort\n"
	.size	.L.str.86, 30

	.type	sort_e15,@object                # @sort_e15
	.local	sort_e15
	.comm	sort_e15,4,4
	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"the E15 exit's return code is 16"
	.size	.L.str.87, 33

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"rb"
	.size	.L.str.88, 3

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"%s cannot be opened"
	.size	.L.str.89, 20

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"a record of SORTIN is cut short"
	.size	.L.str.90, 32

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"not the number of records SIZE or FILSZ gives"
	.size	.L.str.91, 46

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"wb"
	.size	.L.str.92, 3

	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"the E35 exit's return code is 16"
	.size	.L.str.93, 33

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.94, 41

	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.95, 49

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.96, 46

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.97, 29

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"no record has the key"
	.size	.L.str.98, 22

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.99, 34

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.100, 40

	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"the record is larger than the variable"
	.size	.L.str.101, 39

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.102, 55

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"no storage for READ SET"
	.size	.L.str.103, 24

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"WRITE"
	.size	.L.str.104, 6

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"LOCATE"
	.size	.L.str.105, 7

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"LOCATE is for a SEQUENTIAL OUTPUT file"
	.size	.L.str.106, 39

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"no storage for LOCATE"
	.size	.L.str.107, 22

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"READ IGNORE on a DIRECT file"
	.size	.L.str.108, 29

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.109, 38

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"REWRITE without a record read"
	.size	.L.str.110, 30

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.111, 37

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"DELETE without a record read"
	.size	.L.str.112, 29

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.113, 31

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"r+b"
	.size	.L.str.114, 4

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"r"
	.size	.L.str.115, 2

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.116, 35

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.117, 42

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.118, 41

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.119, 33

	.type	tokb,@object                    # @tokb
	.local	tokb
	.comm	tokb,4,4
	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"the end of the data inside a quoted string"
	.size	.L.str.120, 43

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"pli: no storage for input\n"
	.size	.L.str.121, 27

	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"a bit string with a digit its radix lacks"
	.size	.L.str.122, 42

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.123, 17

	.type	gd_rcap,@object                 # @gd_rcap
	.local	gd_rcap
	.comm	gd_rcap,4,4
	.type	.L.str.124,@object              # @.str.124
.L.str.124:
	.asciz	"pli: no storage for GET DATA\n"
	.size	.L.str.124, 30

	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
	.type	gd_fcap,@object                 # @gd_fcap
	.local	gd_fcap
	.comm	gd_fcap,4,4
	.type	gd_field,@object                # @gd_field
	.local	gd_field
	.comm	gd_field,4,4
	.type	.L.str.125,@object              # @.str.125
.L.str.125:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.125, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.126,@object              # @.str.126
.L.str.126:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.126, 30

	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.127,@object              # @.str.127
.L.str.127:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.127, 30

	.type	.L.str.128,@object              # @.str.128
.L.str.128:
	.asciz	"SNAP"
	.size	.L.str.128, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.129,@object              # @.str.129
.L.str.129:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.129, 43

	.type	.L.str.130,@object              # @.str.130
.L.str.130:
	.asciz	"ON-unit returned normally"
	.size	.L.str.130, 26

	.type	.L.str.131,@object              # @.str.131
.L.str.131:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.131, 38

	.type	.L.str.132,@object              # @.str.132
.L.str.132:
	.asciz	": %s"
	.size	.L.str.132, 5

	.type	.L.str.133,@object              # @.str.133
.L.str.133:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.133, 45

	.type	.L.str.134,@object              # @.str.134
.L.str.134:
	.asciz	"?"
	.size	.L.str.134, 2

	.type	.L.str.135,@object              # @.str.135
.L.str.135:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.135, 34

	.type	.L.str.136,@object              # @.str.136
.L.str.136:
	.asciz	"condition raised"
	.size	.L.str.136, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.137,@object              # @.str.137
.L.str.137:
	.asciz	"a character string that is not a number"
	.size	.L.str.137, 40

	.type	.L.str.138,@object              # @.str.138
.L.str.138:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.138, 60

	.type	.L.str.139,@object              # @.str.139
.L.str.139:
	.asciz	"DD_"
	.size	.L.str.139, 4

	.type	.L.str.140,@object              # @.str.140
.L.str.140:
	.asciz	"pli: %s at line %d\n"
	.size	.L.str.140, 20

	.type	.L.str.141,@object              # @.str.141
.L.str.141:
	.asciz	"ENDFILE"
	.size	.L.str.141, 8

	.type	.L.str.142,@object              # @.str.142
.L.str.142:
	.asciz	"ENDPAGE"
	.size	.L.str.142, 8

	.type	.L.str.143,@object              # @.str.143
.L.str.143:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.143, 14

	.type	.L.str.144,@object              # @.str.144
.L.str.144:
	.asciz	"TRANSMIT"
	.size	.L.str.144, 9

	.type	.L.str.145,@object              # @.str.145
.L.str.145:
	.asciz	"KEY"
	.size	.L.str.145, 4

	.type	.L.str.146,@object              # @.str.146
.L.str.146:
	.asciz	"BEGINPAGE"
	.size	.L.str.146, 10

	.type	.L.str.147,@object              # @.str.147
.L.str.147:
	.asciz	"NAME"
	.size	.L.str.147, 5

	.type	.L.str.148,@object              # @.str.148
.L.str.148:
	.asciz	"CONVERSION"
	.size	.L.str.148, 11

	.type	.L.str.149,@object              # @.str.149
.L.str.149:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.149, 14

	.type	.L.str.150,@object              # @.str.150
.L.str.150:
	.asciz	"OVERFLOW"
	.size	.L.str.150, 9

	.type	.L.str.151,@object              # @.str.151
.L.str.151:
	.asciz	"SIZE"
	.size	.L.str.151, 5

	.type	.L.str.152,@object              # @.str.152
.L.str.152:
	.asciz	"UNDERFLOW"
	.size	.L.str.152, 10

	.type	.L.str.153,@object              # @.str.153
.L.str.153:
	.asciz	"ZERODIVIDE"
	.size	.L.str.153, 11

	.type	.L.str.154,@object              # @.str.154
.L.str.154:
	.asciz	"AREA"
	.size	.L.str.154, 5

	.type	.L.str.155,@object              # @.str.155
.L.str.155:
	.asciz	"ERROR"
	.size	.L.str.155, 6

	.type	.L.str.156,@object              # @.str.156
.L.str.156:
	.asciz	"FINISH"
	.size	.L.str.156, 7

	.type	.L.str.157,@object              # @.str.157
.L.str.157:
	.asciz	"STORAGE"
	.size	.L.str.157, 8

	.type	.L.str.158,@object              # @.str.158
.L.str.158:
	.asciz	"SUBSCRIPTRANGE"
	.size	.L.str.158, 15

	.type	.L.str.159,@object              # @.str.159
.L.str.159:
	.asciz	"STRINGRANGE"
	.size	.L.str.159, 12

	.type	.L.str.160,@object              # @.str.160
.L.str.160:
	.asciz	"STRINGSIZE"
	.size	.L.str.160, 11

	.type	.L.str.161,@object              # @.str.161
.L.str.161:
	.asciz	"the L format is for a file"
	.size	.L.str.161, 27

	.type	.L.str.162,@object              # @.str.162
.L.str.162:
	.asciz	"%.17e"
	.size	.L.str.162, 6

	.type	.L.str.163,@object              # @.str.163
.L.str.163:
	.asciz	"0"
	.size	.L.str.163, 2

	.type	.L.str.164,@object              # @.str.164
.L.str.164:
	.asciz	"{ABCDEFGHI"
	.size	.L.str.164, 11

	.type	.L.str.165,@object              # @.str.165
.L.str.165:
	.asciz	"}JKLMNOPQR"
	.size	.L.str.165, 11

	.type	.L.str.166,@object              # @.str.166
.L.str.166:
	.asciz	"E%d"
	.size	.L.str.166, 4

	.type	ein.vb,@object                  # @ein.vb
	.local	ein.vb
	.comm	ein.vb,4,4
	.type	ein.vcap,@object                # @ein.vcap
	.local	ein.vcap
	.comm	ein.vcap,4,4
	.type	.L.str.167,@object              # @.str.167
.L.str.167:
	.asciz	"an input format item needs its width"
	.size	.L.str.167, 37

	.type	.L.str.168,@object              # @.str.168
.L.str.168:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.168, 39

	.type	.L.str.170,@object              # @.str.170
.L.str.170:
	.asciz	"%.14e"
	.size	.L.str.170, 6

	.type	.L.str.171,@object              # @.str.171
.L.str.171:
	.asciz	"SORTIN"
	.size	.L.str.171, 7

	.type	.L.str.172,@object              # @.str.172
.L.str.172:
	.asciz	"SORTOUT"
	.size	.L.str.172, 8

	.type	.L.str.173,@object              # @.str.173
.L.str.173:
	.asciz	"SORT "
	.size	.L.str.173, 6

	.type	.L.str.174,@object              # @.str.174
.L.str.174:
	.asciz	"the SORT statement does not begin with SORT"
	.size	.L.str.174, 44

	.type	.L.str.175,@object              # @.str.175
.L.str.175:
	.asciz	"FIELDS="
	.size	.L.str.175, 8

	.type	.L.str.176,@object              # @.str.176
.L.str.176:
	.asciz	"the SORT statement has no FIELDS"
	.size	.L.str.176, 33

	.type	.L.str.177,@object              # @.str.177
.L.str.177:
	.asciz	"COPY"
	.size	.L.str.177, 5

	.type	.L.str.178,@object              # @.str.178
.L.str.178:
	.asciz	"FIELDS is not a list in parentheses"
	.size	.L.str.178, 36

	.type	.L.str.179,@object              # @.str.179
.L.str.179:
	.asciz	"more than 64 control fields"
	.size	.L.str.179, 28

	.type	.L.str.180,@object              # @.str.180
.L.str.180:
	.asciz	"a control field type that is not CH, BI, FI, PD, ZD or FL"
	.size	.L.str.180, 58

	.type	.L.str.181,@object              # @.str.181
.L.str.181:
	.asciz	"a control field is not b,l,f,s"
	.size	.L.str.181, 31

	.type	.L.str.182,@object              # @.str.182
.L.str.182:
	.asciz	"BI"
	.size	.L.str.182, 3

	.type	.L.str.183,@object              # @.str.183
.L.str.183:
	.asciz	"a control field starts or ends within a byte, and is not BI"
	.size	.L.str.183, 60

	.type	.L.str.184,@object              # @.str.184
.L.str.184:
	.asciz	"FIELDS is not b,l,f,s, ..."
	.size	.L.str.184, 27

	.type	.L.str.185,@object              # @.str.185
.L.str.185:
	.asciz	"FORMAT="
	.size	.L.str.185, 8

	.type	.L.str.186,@object              # @.str.186
.L.str.186:
	.asciz	"SIZE="
	.size	.L.str.186, 6

	.type	.L.str.187,@object              # @.str.187
.L.str.187:
	.asciz	"FILSZ="
	.size	.L.str.187, 7

	.type	.L.str.188,@object              # @.str.188
.L.str.188:
	.asciz	"SKIPREC="
	.size	.L.str.188, 9

	.type	.L.str.189,@object              # @.str.189
.L.str.189:
	.asciz	"CKPT"
	.size	.L.str.189, 5

	.type	.L.str.190,@object              # @.str.190
.L.str.190:
	.asciz	"CHKPT"
	.size	.L.str.190, 6

	.type	.L.str.191,@object              # @.str.191
.L.str.191:
	.asciz	"NOEQUALS"
	.size	.L.str.191, 9

	.type	.L.str.192,@object              # @.str.192
.L.str.192:
	.asciz	"EQUALS"
	.size	.L.str.192, 7

	.type	.L.str.193,@object              # @.str.193
.L.str.193:
	.asciz	"an option of the SORT statement this sort does not know"
	.size	.L.str.193, 56

	.type	.L.str.194,@object              # @.str.194
.L.str.194:
	.asciz	"an option of the SORT statement without its number"
	.size	.L.str.194, 51

	.type	.L.str.195,@object              # @.str.195
.L.str.195:
	.asciz	"the SORT statement goes on past its options"
	.size	.L.str.195, 44

	.type	.L.str.196,@object              # @.str.196
.L.str.196:
	.asciz	"a control field without a type, and no FORMAT"
	.size	.L.str.196, 46

	.type	.L.str.197,@object              # @.str.197
.L.str.197:
	.asciz	"control field types and FORMAT both"
	.size	.L.str.197, 36

	.type	.L.str.198,@object              # @.str.198
.L.str.198:
	.asciz	"a control field's length is in bytes"
	.size	.L.str.198, 37

	.type	.L.str.199,@object              # @.str.199
.L.str.199:
	.asciz	"a control field too long for its type"
	.size	.L.str.199, 38

	.type	.L.str.200,@object              # @.str.200
.L.str.200:
	.asciz	"CH"
	.size	.L.str.200, 3

	.type	.L.str.201,@object              # @.str.201
.L.str.201:
	.asciz	"FI"
	.size	.L.str.201, 3

	.type	.L.str.202,@object              # @.str.202
.L.str.202:
	.asciz	"PD"
	.size	.L.str.202, 3

	.type	.L.str.203,@object              # @.str.203
.L.str.203:
	.asciz	"ZD"
	.size	.L.str.203, 3

	.type	.L.str.204,@object              # @.str.204
.L.str.204:
	.asciz	"FL"
	.size	.L.str.204, 3

	.type	.L.str.205,@object              # @.str.205
.L.str.205:
	.asciz	"RECORD "
	.size	.L.str.205, 8

	.type	.L.str.206,@object              # @.str.206
.L.str.206:
	.asciz	"the RECORD statement does not begin with RECORD"
	.size	.L.str.206, 48

	.type	.L.str.207,@object              # @.str.207
.L.str.207:
	.asciz	"TYPE="
	.size	.L.str.207, 6

	.type	.L.str.208,@object              # @.str.208
.L.str.208:
	.asciz	"the RECORD statement has no TYPE"
	.size	.L.str.208, 33

	.type	.L.str.209,@object              # @.str.209
.L.str.209:
	.asciz	"a record TYPE that is not F or V"
	.size	.L.str.209, 33

	.type	.L.str.210,@object              # @.str.210
.L.str.210:
	.asciz	"LENGTH=("
	.size	.L.str.210, 9

	.type	.L.str.211,@object              # @.str.211
.L.str.211:
	.asciz	"an option of the RECORD statement this sort does not know"
	.size	.L.str.211, 58

	.type	.L.str.212,@object              # @.str.212
.L.str.212:
	.asciz	"the RECORD statement's LENGTH is not a number"
	.size	.L.str.212, 46

	.type	.L.str.213,@object              # @.str.213
.L.str.213:
	.asciz	"the RECORD statement goes on past its options"
	.size	.L.str.213, 46

	.type	.L.str.214,@object              # @.str.214
.L.str.214:
	.asciz	"pli: sort at line %d: %s\n"
	.size	.L.str.214, 26

	.type	.L.str.215,@object              # @.str.215
.L.str.215:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.215, 46

	.type	.L.str.216,@object              # @.str.216
.L.str.216:
	.asciz	"LOCATE on a file not open for OUTPUT"
	.size	.L.str.216, 37

	.type	.L.str.217,@object              # @.str.217
.L.str.217:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.217, 28

	.type	.L.str.218,@object              # @.str.218
.L.str.218:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.218, 36

	.type	.L.str.219,@object              # @.str.219
.L.str.219:
	.asciz	"LOCATE on a KEYED file needs KEYFROM"
	.size	.L.str.219, 37

	.type	.L.str.220,@object              # @.str.220
.L.str.220:
	.asciz	"a record has the key already"
	.size	.L.str.220, 29

	.type	.Lswitch.table.pli_fpic_store,@object # @switch.table.pli_fpic_store
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.Lswitch.table.pli_fpic_store:
	.byte	0                               # 0x0
	.byte	0                               # 0x0
	.byte	0                               # 0x0
	.byte	1                               # 0x1
	.byte	0                               # 0x0
	.zero	1
	.zero	1
	.byte	0                               # 0x0
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.zero	1
	.byte	0                               # 0x0
	.byte	0                               # 0x0
	.byte	0                               # 0x0
	.zero	1
	.byte	0                               # 0x0
	.zero	1
	.zero	1
	.byte	0                               # 0x0
	.byte	0                               # 0x0
	.size	.Lswitch.table.pli_fpic_store, 25

	.type	.Lswitch.table.pic_expand,@object # @switch.table.pic_expand
	.p2align	2, 0x0
.Lswitch.table.pic_expand:
	.byte	66                              # 0x42
	.byte	67                              # 0x43
	.byte	68                              # 0x44
	.byte	69                              # 0x45
	.byte	70                              # 0x46
	.zero	1
	.zero	1
	.byte	73                              # 0x49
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
	.byte	84                              # 0x54
	.zero	1
	.byte	86                              # 0x56
	.zero	1
	.zero	1
	.byte	89                              # 0x59
	.byte	90                              # 0x5a
	.size	.Lswitch.table.pic_expand, 25

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
