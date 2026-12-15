	.file	"libpli.c"
	.text
	.globl	pli_file_ref                    # -- Begin function pli_file_ref
	.p2align	2
	.type	pli_file_ref,@function
pli_file_ref:                           # @pli_file_ref
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	ldw r1, r3+0
	bne r1, r0, .LBB0_8
.LBB0_1:
	add r11, r4, r0
	add r13, r5, r0
	add r12, r3, r0
	addi r3, r0, 1
	addi r4, r0, 252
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
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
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
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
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
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB2_6:
	jalr r0, r31, 0
.Lfunc_end2:
	.size	pli_open, .Lfunc_end2-pli_open
                                        # -- End function
	.p2align	2                               # -- Begin function file_open
	.type	file_open,@function
file_open:                              # @file_open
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
	stw sp+260, r21
	ldw r1, r3+72
	beq r1, r0, .LBB3_2
.LBB3_1:
	addi r1, r0, 1
	jal r0, .LBB3_11
.LBB3_2:
	ldw r1, r3+76
	or  r4, r1, r4
	lui r15, 2
	and r9, r4, r15
	lui r1, 1
	beq r9, r0, .LBB3_5
.LBB3_3:
	addi r9, r1, 928
	and r9, r4, r9
	bne r9, r0, .LBB3_10
.LBB3_4:
	addi r9, r0, -1
	xor r9, r4, r9
	slli r9, r9, 1
	andi r9, r9, 2
	or  r4, r9, r4
.LBB3_5:
	and r9, r4, r1
	addi r14, r0, 0
	seq r9, r9, r14
	ori  r10, r4, 402
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 128
	seq r9, r9, r14
	ori  r10, r4, 258
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3408
	seq r9, r9, r14
	ori  r10, r4, 2
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3072
	sne r9, r9, r14
	andi r10, r4, 128
	seq r10, r10, r14
	ori  lr, r4, 64
	xor lr, lr, r4
	sub r10, r0, r10
	and r10, lr, r10
	sub r9, r0, r9
	and r9, r10, r9
	xor r4, r4, r9
	andi r9, r4, 544
	seq r9, r9, r14
	ori  r10, r4, 9
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3
	seq r9, r9, r14
	or  r9, r4, r9
	andi r4, r4, 28
	seq r4, r4, r14
	ori  r10, r9, 4
	xor r10, r10, r9
	sub r4, r0, r4
	and r4, r10, r4
	xor r4, r9, r4
	andi r9, r4, 194
	addi r10, r0, 2
	seq r9, r9, r10
	ori  r10, r4, 64
	xor r10, r10, r4
	sub r9, r0, r9
	and r9, r10, r9
	xor r4, r4, r9
	andi r9, r4, 2112
	addi r10, r0, 64
	seq r9, r9, r10
	ori  r10, r4, 1024
	xor r10, r10, r4
	sub r9, r0, r9
	and r9, r10, r9
	xor r9, r4, r9
	andi r4, r9, 3072
	addi r1, r1, -1024
	beq r4, r1, .LBB3_10
.LBB3_6:
	beq r4, r0, .LBB3_8
.LBB3_7:
	andi r1, r9, 128
	bne r1, r0, .LBB3_10
.LBB3_8:
	lui r20, %hi(pli_sysprint)
	addi r20, r20, %lo(pli_sysprint)
	sne r1, r3, r20
	addi r4, r15, 521
	and r10, r9, r4
	addi r4, r0, 9
	sne r10, r10, r4
	ori  lr, r9, 32
	xor r11, r9, lr
	sub r10, r0, r10
	and r10, r11, r10
	xor r10, lr, r10
	xor r9, r9, r10
	sub r1, r0, r1
	and r1, r9, r1
	xor r19, r10, r1
	andi r1, r19, 544
	addi r9, r0, 544
	beq r1, r9, .LBB3_10
.LBB3_9:
	andi r1, r19, 3
	addi r9, r0, 3
	bne r1, r9, .LBB3_12
.LBB3_10:
	add r1, r0, r0
.LBB3_11:
	ldw r21, sp+260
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
.LBB3_12:
	andi r1, r19, 192
	addi r9, r0, 192
	beq r1, r9, .LBB3_10
.LBB3_13:
	srli r1, r19, 2
	andi r1, r1, 1
	srli r9, r19, 3
	andi r9, r9, 1
	add r1, r1, r9
	srli r9, r19, 4
	andi r9, r9, 1
	add r9, r1, r9
	addi r16, r0, 1
	add r1, r0, r0
	bgtu r9, r16, .LBB3_11
.LBB3_14:
	andi r1, r19, 1
	beq r1, r0, .LBB3_16
.LBB3_15:
	andi r1, r19, 464
	bne r1, r0, .LBB3_10
.LBB3_16:
	blt r7, r16, .LBB3_18
.LBB3_17:
	andi r1, r19, 9
	bne r1, r4, .LBB3_10
.LBB3_18:
	blt r8, r16, .LBB3_20
.LBB3_19:
	andi r1, r19, 32
	beq r1, r0, .LBB3_10
.LBB3_20:
	add r17, r7, r0
	add r18, r8, r0
	add r11, r3, r0
	beq r5, r0, .LBB3_22
.LBB3_21:
	addi r1, r0, 255
	slt r1, r6, r1
	sub r1, r0, r1
	xori r3, r6, 255
	and r1, r3, r1
	xori r12, r1, 255
	addi r13, sp, 4
	add r3, r13, r0
	add r21, r5, r0
	add r4, r5, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r13, r12
	stb r1+0, r0
	jal r0, .LBB3_23
.LBB3_22:
	add r21, r5, r0
	addi r4, r3, 88
	addi r3, sp, 4
	jal r31, strcpy
.LBB3_23:
	addi r3, sp, 4
	jal r31, strlen
	blt r1, r16, .LBB3_28
.LBB3_24:
	addi r3, sp, 4
	addi r5, r3, -1
	addi r6, r0, 32
	addi r7, r0, 1
	add r3, r11, r0
	add r4, r21, r0
.LBB3_25:
	add r8, r1, r0
	add r9, r5, r1
	ldbu r1, r9+0
	bne r1, r6, .LBB3_29
.LBB3_26:
	addi r1, r8, -1
	stb r9+0, r0
	bgt r8, r7, .LBB3_25
.LBB3_27:
	add r1, r0, r0
	jal r0, .LBB3_30
.LBB3_28:
	add r3, r11, r0
	add r4, r21, r0
	jal r0, .LBB3_30
.LBB3_29:
	add r1, r8, r0
.LBB3_30:
	bne r3, r20, .LBB3_33
.LBB3_31:
	bne r4, r0, .LBB3_33
.LBB3_32:
	lui r1, %hi(stdout)
	addi r1, r1, %lo(stdout)
	jal r0, .LBB3_36
.LBB3_33:
	lui r5, %hi(pli_sysin)
	addi r5, r5, %lo(pli_sysin)
	bne r3, r5, .LBB3_44
.LBB3_34:
	bne r4, r0, .LBB3_44
.LBB3_35:
	lui r1, %hi(stdin)
	addi r1, r1, %lo(stdin)
.LBB3_36:
	ldw r1, r1+0
	stw r3+84, r1
.LBB3_37:
	ldw r3, r3+120
	jal r31, free
	addi r3, sp, 4
	jal r31, strlen
	addi r3, r1, 1
	jal r31, malloc
	add r4, r11, r0
	stw r11+120, r1
	beq r1, r0, .LBB3_39
.LBB3_38:
	addi r4, sp, 4
	add r3, r1, r0
	jal r31, strcpy
	add r4, r11, r0
.LBB3_39:
	and r1, r19, r15
	seq r1, r1, r14
	addi r3, r15, 28
	and r3, r19, r3
	xor r5, r19, r3
	sub r1, r0, r1
	and r1, r5, r1
	xor r12, r3, r1
	stw r4+248, r0
	stw r4+80, r12
	andi r1, r12, 2
	beq r1, r0, .LBB3_48
.LBB3_40:
	addi r3, r0, 1
	addi r4, r0, 12
	jal r31, calloc
	stw r11+184, r1
	beq r1, r0, .LBB3_50
.LBB3_41:
	add r4, r11, r0
	addi r1, r0, -1
	stw r11+188, r1
	andi r1, r12, 8
	srli r3, r1, 3
	stw r11+192, r3
	bne r1, r0, .LBB3_48
.LBB3_42:
	ldw r1, r4+84
	lui r3, %hi(stdin)
	ldw r3, r3+%lo(stdin)
	beq r1, r3, .LBB3_46
.LBB3_43:
	add r3, r11, r0
	jal r31, rec_load
	jal r0, .LBB3_47
.LBB3_44:
	beq r1, r0, .LBB3_10
.LBB3_45:
	srli r1, r19, 12
	andi r1, r1, 2
	or  r4, r1, r19
	addi r3, sp, 4
	jal r31, open_dataset
	add r3, r11, r0
	stw r11+84, r1
	bne r1, r0, .LBB3_37
	jal r0, .LBB3_10
.LBB3_46:
	add r3, r11, r0
	jal r31, card_load
.LBB3_47:
	add r4, r11, r0
	beq r1, r0, .LBB3_49
.LBB3_48:
	slt r1, r18, r16
	sgt r3, r17, r14
	stw r4+72, r16
	srli r5, r12, 5
	andi r5, r5, 1
	stw r4+20, r5
	sub r3, r0, r3
	xori r5, r17, 120
	and r3, r5, r3
	xori r3, r3, 120
	stw r4+12, r3
	sub r1, r0, r1
	xori r3, r18, 60
	and r1, r3, r1
	xor r1, r18, r1
	stw r4+16, r1
	stw r4+0, r0
	stw r4+4, r16
	stw r4+8, r16
	stw r4+60, r16
	stw r4+124, r0
	stw r4+144, r0
	stw r4+148, r0
	stw r4+140, r0
	andi r1, r12, 5
	addi r3, r0, 5
	seq r1, r1, r3
	stw r4+152, r1
	add r1, r16, r0
	jal r0, .LBB3_11
.LBB3_49:
	ldw r3, r4+84
	add r11, r4, r0
	jal r31, fclose
	stw r11+84, r0
	jal r0, .LBB3_10
.LBB3_50:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.129)
	addi r4, r4, %lo(.L.str.129)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end3:
	.size	file_open, .Lfunc_end3-file_open
                                        # -- End function
	.p2align	2                               # -- Begin function raise_io
	.type	raise_io,@function
raise_io:                               # @raise_io
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	lui r1, %hi(evio_cur)
	ldw r1, r1+%lo(evio_cur)
	beq r1, r0, .LBB4_2
.LBB4_1:
	ldw r8, r1+8
	beq r8, r3, .LBB4_6
.LBB4_2:
	add r1, r3, r4
	addi r1, r1, 236
	addi r8, r3, 88
	add r3, r1, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r8, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB4_5
.LBB4_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB4_4:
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
	bgt r1, r11, .LBB4_4
.LBB4_5:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB4_6:
	andi r8, r4, 3
	beq r8, r0, .LBB4_9
.LBB4_7:
	addi r8, r0, 5
	beq r4, r8, .LBB4_9
.LBB4_8:
	addi r8, r0, 3
	bne r4, r8, .LBB4_2
.LBB4_9:
	ldw r3, r1+204
	addi r8, r0, 7
	bgt r3, r8, .LBB4_5
.LBB4_10:
	addi r8, r0, 24
	mul r8, r3, r8
	add r14, r1, r8
	addi r3, r3, 1
	stw r1+204, r3
	stw r14+12, r4
	stw r14+16, r5
	stw r14+20, r6
	beq r7, r0, .LBB4_13
.LBB4_11:
	add r13, r7, r0
	add r3, r7, r0
	jal r31, strlen
	add r12, r1, r0
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB4_20
.LBB4_12:
	add r11, r1, r0
	add r3, r1, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r11, r12
	stb r1+0, r0
	jal r0, .LBB4_14
.LBB4_13:
	add r11, r0, r0
.LBB4_14:
	addi r14, r14, 12
	stw r14+12, r11
	lui r15, %hi(onkey_s)
	ldw r11, r15+%lo(onkey_s)
	beq r11, r0, .LBB4_18
.LBB4_15:
	lui r16, %hi(onkey_n)
	ldw r12, r16+%lo(onkey_n)
	addi r3, r12, 1
	jal r31, malloc
	beq r1, r0, .LBB4_20
.LBB4_16:
	add r13, r1, r0
	add r3, r1, r0
	add r4, r11, r0
	add r5, r12, r0
	jal r31, memcpy
	add r1, r13, r12
	stb r1+0, r0
	ldw r1, r15+%lo(onkey_s)
	stw r14+16, r13
	beq r1, r0, .LBB4_19
.LBB4_17:
	ldw r1, r16+%lo(onkey_n)
	stw r14+20, r1
	jal r0, .LBB4_5
.LBB4_18:
	stw r14+16, r0
.LBB4_19:
	stw r14+20, r0
	jal r0, .LBB4_5
.LBB4_20:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end4:
	.size	raise_io, .Lfunc_end4-raise_io
                                        # -- End function
	.globl	pli_close                       # -- Begin function pli_close
	.p2align	2
	.type	pli_close,@function
pli_close:                              # @pli_close
# %bb.0:
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r4
	jal r0, file_close
.Lfunc_end5:
	.size	pli_close, .Lfunc_end5-pli_close
                                        # -- End function
	.p2align	2                               # -- Begin function file_close
	.type	file_close,@function
file_close:                             # @file_close
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB6_42
.LBB6_1:
	addi sp, sp, -100
	stw sp+0, lr
	stw sp+96, r11
	stw sp+92, r12
	stw sp+88, r13
	stw sp+84, r14
	stw sp+80, r15
	stw sp+76, r16
	stw sp+72, r17
	stw sp+68, r18
	add r11, r3, r0
	lui r13, %hi(evio_all)
	addi r13, r13, %lo(evio_all)
	ldw r12, r13+0
	beq r12, r0, .LBB6_9
.LBB6_2:
	addi r14, r0, 0
	lui r15, 262144
	addi r16, r0, 1
	jal r0, .LBB6_4
.LBB6_3:
	addi r13, r12, 208
	ldw r12, r13+0
	beq r12, r0, .LBB6_9
.LBB6_4:
	ldw r1, r12+8
	bne r1, r11, .LBB6_3
.LBB6_5:
	ldw r1, r12+208
	stw r13+0, r1
	ldw r1, r12+204
	sne r1, r1, r14
	or  r1, r1, r15
	ldw r3, r12+0
	stw r3+0, r1
	ldw r1, r12+204
	blt r1, r16, .LBB6_8
.LBB6_6:
	addi r17, r12, 28
	add r18, r0, r0
.LBB6_7:
	ldw r3, r17+-4
	jal r31, free
	ldw r3, r17+0
	jal r31, free
	addi r18, r18, 1
	ldw r1, r12+204
	addi r17, r17, 24
	blt r18, r1, .LBB6_7
.LBB6_8:
	add r3, r12, r0
	jal r31, free
	ldw r12, r13+0
	bne r12, r0, .LBB6_4
.LBB6_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	beq r1, r0, .LBB6_32
.LBB6_10:
	ldw r12, r11+200
	beq r12, r0, .LBB6_12
.LBB6_11:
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
.LBB6_12:
	ldw r1, r11+192
	beq r1, r0, .LBB6_27
.LBB6_13:
	ldw r12, r11+84
	beq r12, r0, .LBB6_27
.LBB6_14:
	ldw r14, r11+184
	beq r14, r0, .LBB6_27
.LBB6_15:
	ldbu r1, r11+80
	andi r1, r1, 16
	beq r1, r0, .LBB6_21
.LBB6_16:
	add r3, r12, r0
	jal r31, fclose
	ldw r12, r11+120
	add r3, r12, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB6_19
.LBB6_17:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r13, sp, 4
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB6_19
.LBB6_18:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB6_20
.LBB6_19:
	add r3, r12, r0
.LBB6_20:
	lui r4, %hi(.L.str.106)
	addi r4, r4, %lo(.L.str.106)
	jal r31, fopen
	add r12, r1, r0
	stw r11+84, r1
	beq r1, r0, .LBB6_26
.LBB6_21:
	ldw r1, r14+4
	addi r3, r0, 1
	blt r1, r3, .LBB6_27
.LBB6_22:
	addi r13, r0, 1
	add r15, r0, r0
	add r16, r0, r0
	jal r0, .LBB6_24
.LBB6_23:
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
	bge r16, r1, .LBB6_27
.LBB6_24:
	ldbu r1, r11+81
	andi r1, r1, 1
	beq r1, r0, .LBB6_23
.LBB6_25:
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
	jal r0, .LBB6_23
.LBB6_26:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.132)
	addi r7, r7, %lo(.L.str.132)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB6_27:
	ldw r1, r11+184
	beq r1, r0, .LBB6_32
.LBB6_28:
	ldw r3, r1+4
	addi r4, r0, 1
	blt r3, r4, .LBB6_31
.LBB6_29:
	add r12, r0, r0
	add r13, r0, r0
.LBB6_30:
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
	blt r13, r3, .LBB6_30
.LBB6_31:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+184
	jal r31, free
	stw r11+184, r0
.LBB6_32:
	ldw r1, r11+80
	andi r1, r1, 9
	addi r3, r0, 9
	bne r1, r3, .LBB6_35
.LBB6_33:
	ldw r1, r11+0
	addi r3, r0, 1
	blt r1, r3, .LBB6_35
.LBB6_34:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB6_35:
	ldw r3, r11+84
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r3, r0, .LBB6_39
.LBB6_36:
	beq r3, r1, .LBB6_39
.LBB6_37:
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	beq r3, r4, .LBB6_39
.LBB6_38:
	jal r31, fclose
	jal r0, .LBB6_41
.LBB6_39:
	bne r3, r1, .LBB6_41
.LBB6_40:
	add r3, r1, r0
	jal r31, fflush
.LBB6_41:
	stw r11+84, r0
	stw r11+72, r0
	ldw r18, sp+68
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
.LBB6_42:
	jalr r0, r31, 0
.Lfunc_end6:
	.size	file_close, .Lfunc_end6-file_close
                                        # -- End function
	.globl	pli_put_begin                   # -- Begin function pli_put_begin
	.p2align	2
	.type	pli_put_begin,@function
pli_put_begin:                          # @pli_put_begin
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r5, r4, r0
	add r11, r3, r0
	addi r4, r0, 9
	jal r31, io_begin
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	stw r11+164, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end7:
	.size	pli_put_begin, .Lfunc_end7-pli_put_begin
                                        # -- End function
	.p2align	2                               # -- Begin function io_begin
	.type	io_begin,@function
io_begin:                               # @io_begin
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
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+72
	bne r1, r0, .LBB8_9
.LBB8_1:
	addi r7, r0, -1
	add r3, r13, r0
	add r4, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB8_9
.LBB8_2:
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
	ble r1, r14, .LBB8_5
.LBB8_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB8_4:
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
	bgt r1, r14, .LBB8_4
.LBB8_5:
	ldw r1, r13+72
	bne r1, r0, .LBB8_9
.LBB8_6:
	lui r7, %hi(.L.str.108)
	addi r7, r7, %lo(.L.str.108)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB8_9
.LBB8_7:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB8_8:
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
	bgt r1, r14, .LBB8_8
.LBB8_9:
	ldw r1, r13+80
	and r1, r1, r12
	beq r1, r12, .LBB8_13
.LBB8_10:
	andi r1, r12, 4
	addi r3, r0, 0
	seq r1, r1, r3
	sub r1, r0, r1
	andi r3, r1, 1
	xori r4, r3, 1001
	lui r3, %hi(.L.str.133)
	addi r3, r3, %lo(.L.str.133)
	lui r5, %hi(.L.str.134)
	addi r5, r5, %lo(.L.str.134)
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
	ble r1, r11, .LBB8_13
.LBB8_11:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB8_12:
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
	bgt r1, r11, .LBB8_12
.LBB8_13:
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
.Lfunc_end8:
	.size	io_begin, .Lfunc_end8-io_begin
                                        # -- End function
	.globl	pli_get_begin                   # -- Begin function pli_get_begin
	.p2align	2
	.type	pli_get_begin,@function
pli_get_begin:                          # @pli_get_begin
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r5, r4, r0
	add r11, r3, r0
	addi r4, r0, 5
	jal r31, io_begin
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	stw r11+164, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end9:
	.size	pli_get_begin, .Lfunc_end9-pli_get_begin
                                        # -- End function
	.globl	pli_fileread                    # -- Begin function pli_fileread
	.p2align	2
	.type	pli_fileread,@function
pli_fileread:                           # @pli_fileread
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r11, r5, r0
	add r12, r4, r0
	addi r4, r0, 1
	jal r31, bytes_begin
	beq r1, r0, .LBB10_2
.LBB10_1:
	addi r4, r0, 1
	add r3, r12, r0
	add r5, r11, r0
	add r6, r1, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, fread
.LBB10_2:
	add r1, r0, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_fileread, .Lfunc_end10-pli_fileread
                                        # -- End function
	.p2align	2                               # -- Begin function bytes_begin
	.type	bytes_begin,@function
bytes_begin:                            # @bytes_begin
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r6
	ldw r1, r3+72
	beq r1, r0, .LBB11_3
.LBB11_1:
	ldw r1, r3+80
	lui r7, 2
	and r7, r1, r7
	bne r7, r0, .LBB11_4
.LBB11_2:
	lui r7, %hi(.L.str.136)
	addi r7, r7, %lo(.L.str.136)
	jal r0, .LBB11_16
.LBB11_3:
	lui r7, %hi(.L.str.135)
	addi r7, r7, %lo(.L.str.135)
	jal r0, .LBB11_16
.LBB11_4:
	addi r7, r0, 1
	bne r4, r7, .LBB11_7
.LBB11_5:
	andi r7, r1, 8
	beq r7, r0, .LBB11_7
.LBB11_6:
	lui r7, %hi(.L.str.137)
	addi r7, r7, %lo(.L.str.137)
	jal r0, .LBB11_16
.LBB11_7:
	addi r7, r0, 2
	bne r4, r7, .LBB11_10
.LBB11_8:
	andi r1, r1, 4
	beq r1, r0, .LBB11_10
.LBB11_9:
	lui r7, %hi(.L.str.138)
	addi r7, r7, %lo(.L.str.138)
	jal r0, .LBB11_16
.LBB11_10:
	addi r1, r0, -1
	ble r5, r1, .LBB11_15
.LBB11_11:
	ldw r1, r3+248
	beq r1, r0, .LBB11_14
.LBB11_12:
	beq r1, r4, .LBB11_14
.LBB11_13:
	ldw r1, r3+84
	addi r5, r0, 1
	add r11, r3, r0
	add r3, r1, r0
	add r12, r4, r0
	add r4, r0, r0
	jal r31, fseek
	add r4, r12, r0
	add r3, r11, r0
.LBB11_14:
	stw r3+248, r4
	ldw r1, r3+84
	jal r0, .LBB11_20
.LBB11_15:
	lui r7, %hi(.L.str.139)
	addi r7, r7, %lo(.L.str.139)
.LBB11_16:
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
	ble r1, r11, .LBB11_19
.LBB11_17:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB11_18:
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
	bgt r1, r11, .LBB11_18
.LBB11_19:
	add r1, r0, r0
.LBB11_20:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end11:
	.size	bytes_begin, .Lfunc_end11-bytes_begin
                                        # -- End function
	.globl	pli_filewrite                   # -- Begin function pli_filewrite
	.p2align	2
	.type	pli_filewrite,@function
pli_filewrite:                          # @pli_filewrite
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r11, r5, r0
	add r12, r4, r0
	addi r4, r0, 2
	jal r31, bytes_begin
	beq r1, r0, .LBB12_2
.LBB12_1:
	addi r4, r0, 1
	add r3, r12, r0
	add r5, r11, r0
	add r6, r1, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jal r0, fwrite
.LBB12_2:
	add r1, r0, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end12:
	.size	pli_filewrite, .Lfunc_end12-pli_filewrite
                                        # -- End function
	.globl	pli_count                       # -- Begin function pli_count
	.p2align	2
	.type	pli_count,@function
pli_count:                              # @pli_count
# %bb.0:
	ldw r1, r3+164
	jalr r0, r31, 0
.Lfunc_end13:
	.size	pli_count, .Lfunc_end13-pli_count
                                        # -- End function
	.globl	pli_pageno                      # -- Begin function pli_pageno
	.p2align	2
	.type	pli_pageno,@function
pli_pageno:                             # @pli_pageno
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r5, r4, r0
	add r11, r3, r0
	ldw r1, r3+72
	beq r1, r0, .LBB14_2
.LBB14_1:
	ldw r1, r11+20
	bne r1, r0, .LBB14_5
.LBB14_2:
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
	ble r1, r12, .LBB14_5
.LBB14_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB14_4:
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
	bgt r1, r12, .LBB14_4
.LBB14_5:
	ldw r1, r11+8
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end14:
	.size	pli_pageno, .Lfunc_end14-pli_pageno
                                        # -- End function
	.globl	pli_lineno                      # -- Begin function pli_lineno
	.p2align	2
	.type	pli_lineno,@function
pli_lineno:                             # @pli_lineno
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r5, r4, r0
	add r11, r3, r0
	ldw r1, r3+72
	beq r1, r0, .LBB15_2
.LBB15_1:
	ldw r1, r11+20
	bne r1, r0, .LBB15_5
.LBB15_2:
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
	ble r1, r12, .LBB15_5
.LBB15_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB15_4:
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
	bgt r1, r12, .LBB15_4
.LBB15_5:
	ldw r1, r11+4
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end15:
	.size	pli_lineno, .Lfunc_end15-pli_lineno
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
.Lfunc_end16:
	.size	pli_fileopen, .Lfunc_end16-pli_fileopen
                                        # -- End function
	.globl	pli_set_pageno                  # -- Begin function pli_set_pageno
	.p2align	2
	.type	pli_set_pageno,@function
pli_set_pageno:                         # @pli_set_pageno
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
	ldw r1, r3+72
	beq r1, r0, .LBB17_2
.LBB17_1:
	ldw r1, r12+20
	bne r1, r0, .LBB17_5
.LBB17_2:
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
	ble r1, r13, .LBB17_5
.LBB17_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB17_4:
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
	bgt r1, r13, .LBB17_4
.LBB17_5:
	stw r12+8, r11
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end17:
	.size	pli_set_pageno, .Lfunc_end17-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	ldw r3, r1+%lo(io_cur)
	beq r3, r0, .LBB18_2
.LBB18_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB18_2:
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end18:
	.size	pli_io_end, .Lfunc_end18-pli_io_end
                                        # -- End function
	.globl	pli_get_skip                    # -- Begin function pli_get_skip
	.p2align	2
	.type	pli_get_skip,@function
pli_get_skip:                           # @pli_get_skip
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	addi r1, r0, 1
	sgt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB19_3
.LBB19_1:
	addi r12, r12, -1
.LBB19_2:
	ble r12, r0, .LBB19_6
.LBB19_3:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB19_1
.LBB19_4:
	bne r1, r14, .LBB19_2
.LBB19_5:
	add r3, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, end_of_data
.LBB19_6:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end19:
	.size	pli_get_skip, .Lfunc_end19-pli_get_skip
                                        # -- End function
	.p2align	2                               # -- Begin function in_next
	.type	in_next,@function
in_next:                                # @in_next
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r3, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB20_8
.LBB20_1:
	addi r3, r0, 1
	stw r11+148, r3
	addi r3, r0, -2
	bne r1, r3, .LBB20_3
.LBB20_2:
	stw r11+144, r0
	jal r0, .LBB20_8
.LBB20_3:
	ldw r3, r11+140
	addi r3, r3, 1
	stw r11+140, r3
	ldw r3, r11+160
	beq r3, r0, .LBB20_8
.LBB20_4:
	lui r11, %hi(gd_rlen)
	ldw r4, r11+%lo(gd_rlen)
	addi r7, r4, 2
	lui r5, %hi(gd_rcap)
	ldw r6, r5+%lo(gd_rcap)
	lui r13, %hi(gd_raw)
	ldw r3, r13+%lo(gd_raw)
	blt r7, r6, .LBB20_7
.LBB20_5:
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
	beq r1, r0, .LBB20_9
.LBB20_6:
	add r3, r1, r0
	ldw r4, r11+%lo(gd_rlen)
	add r1, r12, r0
.LBB20_7:
	addi r5, r4, 1
	stw r11+%lo(gd_rlen), r5
	add r4, r3, r4
	stb r4+0, r1
	add r3, r3, r5
	stb r3+0, r0
.LBB20_8:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB20_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end20:
	.size	in_next, .Lfunc_end20-in_next
                                        # -- End function
	.p2align	2                               # -- Begin function end_of_data
	.type	end_of_data,@function
end_of_data:                            # @end_of_data
# %bb.0:
	ldw r1, r3+168
	lui r4, %hi(io_line)
	ldw r6, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB21_5
.LBB21_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r7, %hi(.L.str.140)
	addi r7, r7, %lo(.L.str.140)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r6, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB21_4
.LBB21_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB21_3:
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
	bgt r1, r11, .LBB21_3
.LBB21_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB21_5:
	addi r5, r0, 70
	add r4, r0, r0
	add r7, r0, r0
	jal r0, raise_io
.Lfunc_end21:
	.size	end_of_data, .Lfunc_end21-end_of_data
                                        # -- End function
	.globl	pli_get_item                    # -- Begin function pli_get_item
	.p2align	2
	.type	pli_get_item,@function
pli_get_item:                           # @pli_get_item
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
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	addi r15, r0, 46
	lui r16, %hi(.LJTI22_0)
	addi r16, r16, %lo(.LJTI22_0)
	addi r14, r0, 1
	jal r0, .LBB22_2
.LBB22_1:
	add r3, r11, r0
	jal r31, in_next
.LBB22_2:
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB22_6
.LBB22_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB22_4:
	add r3, r11, r0
	jal r31, in_next
	ldw r1, r11+152
	bne r1, r0, .LBB22_21
.LBB22_5:
	stw r11+152, r14
	jal r0, .LBB22_2
.LBB22_6:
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
	jal r0, .LBB22_8
.LBB22_7:
	addi r24, r15, 1
	add r3, r3, r15
	stb r3+0, r1
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r24, r0
.LBB22_8:
	ble r1, r17, .LBB22_11
.LBB22_9:
	bne r1, r23, .LBB22_14
.LBB22_10:
	ldw r3, r11+156
	beq r3, r0, .LBB22_15
	jal r0, .LBB22_41
.LBB22_11:
	beq r1, r18, .LBB22_24
.LBB22_12:
	beq r1, r20, .LBB22_41
.LBB22_13:
	bne r1, r16, .LBB22_15
	jal r0, .LBB22_24
.LBB22_14:
	beq r1, r19, .LBB22_24
.LBB22_15:
	addi r5, r15, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r14+%lo(tokb)
	blt r5, r4, .LBB22_7
.LBB22_16:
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
	bne r3, r0, .LBB22_7
.LBB22_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB22_18:
	ldw r1, r11+152
	beq r1, r0, .LBB22_23
.LBB22_19:
	ldw r1, r11+148
	beq r1, r0, .LBB22_23
.LBB22_20:
	stw r11+152, r0
.LBB22_21:
	stw r13+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r12+0, r1
	add r14, r0, r0
	ldw r1, r11+156
	bne r1, r0, .LBB22_45
	jal r0, .LBB22_44
.LBB22_22:
	add r3, r11, r0
	jal r31, in_next
	addi r16, r0, -2
	addi r17, r0, 39
	lui r19, %hi(tokcap)
	lui r18, %hi(tokb)
	addi r20, r0, 0
	addi r15, r0, -1
	add r21, r0, r0
	jal r0, .LBB22_29
.LBB22_23:
	add r3, r11, r0
	jal r31, end_of_data
	addi r14, r0, -1
	jal r0, .LBB22_45
.LBB22_24:
	stw r11+152, r0
	beq r1, r16, .LBB22_42
.LBB22_25:
	bne r1, r19, .LBB22_43
.LBB22_26:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB22_43
.LBB22_27:
	add r22, r17, r0
.LBB22_28:
	add r1, r1, r21
	stb r1+0, r22
	addi r21, r21, 1
.LBB22_29:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB22_29
.LBB22_30:
	beq r1, r17, .LBB22_34
.LBB22_31:
	beq r1, r15, .LBB22_37
.LBB22_32:
	add r22, r1, r0
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB22_28
.LBB22_33:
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
	bne r1, r0, .LBB22_28
	jal r0, .LBB22_17
.LBB22_34:
	add r3, r11, r0
	jal r31, in_peek
	add r3, r11, r0
	bne r1, r17, .LBB22_46
.LBB22_35:
	jal r31, in_next
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB22_27
.LBB22_36:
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
	bne r1, r0, .LBB22_28
	jal r0, .LBB22_17
.LBB22_37:
	ldw r1, r18+%lo(tokb)
	add r1, r1, r21
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.141)
	addi r7, r7, %lo(.L.str.141)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB22_40
.LBB22_38:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB22_39:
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
	bgt r1, r11, .LBB22_39
.LBB22_40:
	add r14, r15, r0
	jal r0, .LBB22_45
.LBB22_41:
	stw r11+152, r0
	jal r0, .LBB22_43
.LBB22_42:
	add r3, r11, r0
	jal r31, in_next
.LBB22_43:
	ldw r1, r14+%lo(tokb)
	add r3, r1, r15
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r15
	addi r14, r0, 3
	ldw r1, r11+156
	bne r1, r0, .LBB22_45
.LBB22_44:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB22_45:
	add r1, r14, r0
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
.LBB22_46:
	jal r31, in_peek
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB22_51
.LBB22_47:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB22_52
.LBB22_48:
	addi r3, r0, 49
	beq r1, r3, .LBB22_53
.LBB22_49:
	addi r3, r0, 50
	bne r1, r3, .LBB22_54
.LBB22_50:
	addi r22, r0, 2
	jal r0, .LBB22_55
.LBB22_51:
	add r17, r21, r0
	jal r0, .LBB22_72
.LBB22_52:
	addi r22, r0, 1
	jal r0, .LBB22_56
.LBB22_53:
	addi r22, r0, 1
	jal r0, .LBB22_55
.LBB22_54:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r22, r1, 4
.LBB22_55:
	add r3, r11, r0
	jal r31, in_next
.LBB22_56:
	slli r1, r21, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB22_17
.LBB22_57:
	add r15, r1, r0
	beq r21, r0, .LBB22_70
.LBB22_58:
	addi r23, r0, 1
	sll r24, r23, r22
	addi r25, r22, -1
	lui r16, %hi(.L.str.143)
	addi r16, r16, %lo(.L.str.143)
	addi r14, r0, -1
	add r26, r15, r0
	add r17, r0, r0
	add r27, r0, r0
.LBB22_59:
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
	blt r1, r0, .LBB22_91
.LBB22_60:
	bge r1, r24, .LBB22_91
.LBB22_61:
	add r17, r28, r22
	add r3, r25, r0
	add r4, r26, r0
.LBB22_62:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r20
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r14, .LBB22_62
.LBB22_63:
	addi r27, r27, 1
	add r26, r26, r22
	bne r27, r21, .LBB22_59
.LBB22_64:
	blt r17, r23, .LBB22_70
.LBB22_65:
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	add r14, r22, r28
	add r16, r0, r0
	jal r0, .LBB22_67
.LBB22_66:
	addi r4, r16, 1
	add r5, r1, r16
	stb r5+0, r21
	add r16, r4, r0
	beq r14, r4, .LBB22_71
.LBB22_67:
	add r4, r15, r16
	ldbu r21, r4+0
	addi r4, r16, 2
	blt r4, r3, .LBB22_66
.LBB22_68:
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
	beq r1, r0, .LBB22_17
.LBB22_69:
	ldw r3, r19+%lo(tokcap)
	jal r0, .LBB22_66
.LBB22_70:
	add r17, r0, r0
.LBB22_71:
	add r3, r15, r0
	jal r31, free
	addi r14, r0, 2
.LBB22_72:
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	stw r11+152, r0
	addi r1, r0, 43
	bgt r15, r1, .LBB22_76
.LBB22_73:
	addi r1, r0, -1
	beq r15, r1, .LBB22_80
.LBB22_74:
	addi r1, r0, 32
	bne r15, r1, .LBB22_81
.LBB22_75:
	add r3, r11, r0
	jal r31, in_next
	jal r0, .LBB22_80
.LBB22_76:
	addi r1, r0, 59
	beq r15, r1, .LBB22_79
.LBB22_77:
	addi r1, r0, 44
	bne r15, r1, .LBB22_81
.LBB22_78:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB22_80
.LBB22_79:
	ldw r1, r11+156
	beq r1, r0, .LBB22_81
.LBB22_80:
	ldw r1, r18+%lo(tokb)
	add r3, r1, r17
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r17
	ldw r1, r11+156
	bne r1, r0, .LBB22_45
	jal r0, .LBB22_44
.LBB22_81:
	addi r14, r0, 3
	addi r16, r0, 58
	addi r21, r0, 2
	addi r22, r0, 32
	addi r23, r0, 44
	addi r24, r0, 59
	jal r0, .LBB22_83
.LBB22_82:
	addi r25, r17, 1
	add r1, r1, r17
	stb r1+0, r15
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	add r17, r25, r0
.LBB22_83:
	ble r15, r16, .LBB22_86
.LBB22_84:
	bne r15, r24, .LBB22_89
.LBB22_85:
	ldw r1, r11+156
	beq r1, r0, .LBB22_89
	jal r0, .LBB22_80
.LBB22_86:
	addi r1, r15, 2
	bltu r1, r21, .LBB22_80
.LBB22_87:
	beq r15, r22, .LBB22_80
.LBB22_88:
	beq r15, r23, .LBB22_80
.LBB22_89:
	addi r4, r17, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB22_82
.LBB22_90:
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
	bne r1, r0, .LBB22_82
	jal r0, .LBB22_17
.LBB22_91:
	add r3, r15, r0
	jal r31, free
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.142)
	addi r7, r7, %lo(.L.str.142)
	addi r3, r0, 1
	addi r4, r0, 615
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB22_45
.LBB22_92:
	lui r13, %hi(on_st)
	addi r15, r0, 52
.LBB22_93:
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
	bgt r1, r11, .LBB22_93
	jal r0, .LBB22_45
.Lfunc_end22:
	.size	pli_get_item, .Lfunc_end22-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI22_0,@object
.LJTI22_0:
	.word	.LBB22_1
	.word	.LBB22_18
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_1
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_22
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_6
	.word	.LBB22_4
	.size	.LJTI22_0, 188
                                        # -- End function
	.text
	.globl	pli_gd_noname                   # -- Begin function pli_gd_noname
	.p2align	2
	.type	pli_gd_noname,@function
pli_gd_noname:                          # @pli_gd_noname
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	add r11, r3, r0
	beq r4, r0, .LBB23_2
.LBB23_1:
	addi r1, r0, 1
	stw r11+160, r1
	addi r4, sp, 8
	addi r5, sp, 4
	add r3, r11, r0
	jal r31, pli_get_item
	stw r11+160, r0
.LBB23_2:
	add r3, r11, r0
	jal r31, in_peek
	lui r12, %hi(gd_raw)
	ldw r7, r12+%lo(gd_raw)
	addi r13, r0, 59
	bne r1, r13, .LBB23_7
.LBB23_3:
	lui r14, %hi(gd_rlen)
	ldw r1, r14+%lo(gd_rlen)
	addi r5, r1, 2
	lui r3, %hi(gd_rcap)
	ldw r4, r3+%lo(gd_rcap)
	blt r5, r4, .LBB23_6
.LBB23_4:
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
	beq r1, r0, .LBB23_18
.LBB23_5:
	add r7, r1, r0
	ldw r1, r14+%lo(gd_rlen)
.LBB23_6:
	addi r3, r1, 1
	stw r14+%lo(gd_rlen), r3
	add r1, r7, r1
	stb r1+0, r13
	add r1, r7, r3
	stb r1+0, r0
	jal r0, .LBB23_10
.LBB23_7:
	bne r7, r0, .LBB23_10
.LBB23_8:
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
	beq r1, r0, .LBB23_18
.LBB23_9:
	add r7, r1, r0
	lui r1, %hi(gd_rlen)
	ldw r3, r1+%lo(gd_rlen)
	add r3, r7, r3
	stb r3+0, r0
	stb r3+1, r0
	stw r1+%lo(gd_rlen), r0
.LBB23_10:
	ldw r1, r11+168
	lui r3, %hi(io_line)
	ldw r5, r3+%lo(io_line)
	addi r3, r0, 1
	bne r1, r3, .LBB23_14
.LBB23_11:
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
	ble r1, r11, .LBB23_17
.LBB23_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB23_13:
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
	bgt r1, r11, .LBB23_13
	jal r0, .LBB23_17
.LBB23_14:
	addi r3, r11, 243
	addi r6, r11, 88
	addi r4, r0, 10
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB23_17
.LBB23_15:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB23_16:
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
	bgt r1, r11, .LBB23_16
.LBB23_17:
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB23_18:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end23:
	.size	pli_gd_noname, .Lfunc_end23-pli_gd_noname
                                        # -- End function
	.p2align	2                               # -- Begin function in_peek
	.type	in_peek,@function
in_peek:                                # @in_peek
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	ldw r1, r3+144
	beq r1, r0, .LBB24_3
.LBB24_1:
	ldw r4, r3+140
	ldw r1, r3+132
	bge r4, r1, .LBB24_13
.LBB24_2:
	ldw r1, r3+128
	add r1, r1, r4
	ldbu r1, r1+0
	jal r0, .LBB24_14
.LBB24_3:
	ldw r1, r3+168
	addi r12, r0, 1
	bne r1, r12, .LBB24_5
.LBB24_4:
	addi r1, r0, -1
	jal r0, .LBB24_14
.LBB24_5:
	ldw r1, r3+136
	stw sp+4, r1
	addi r11, r3, 128
	ldw r5, r3+84
	addi r4, sp, 4
	add r13, r3, r0
	add r3, r11, r0
	jal r31, getline
	ldw r4, sp+4
	stw r13+136, r4
	stw r13+132, r0
	addi r4, r0, -1
	add r5, r4, r0
	ble r1, r4, .LBB24_10
.LBB24_6:
	add r3, r13, r0
	ldw r4, r11+0
	beq r1, r0, .LBB24_9
.LBB24_7:
	add r6, r4, r1
	ldbu r7, r6+-1
	addi r8, r0, 10
	bne r7, r8, .LBB24_12
.LBB24_8:
	bne r1, r12, .LBB24_11
.LBB24_9:
	add r1, r0, r0
	jal r0, .LBB24_12
.LBB24_10:
	add r1, r5, r0
	jal r0, .LBB24_14
.LBB24_11:
	ldbu r6, r6+-2
	addi r7, r0, 13
	seq r6, r6, r7
	xor r5, r6, r5
	add r1, r5, r1
.LBB24_12:
	add r4, r4, r1
	stb r4+0, r0
	stw r3+132, r1
	stw r3+144, r12
	stw r3+140, r0
	add r4, r0, r0
	blt r4, r1, .LBB24_2
.LBB24_13:
	ldw r1, r3+168
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB24_14:
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end24:
	.size	in_peek, .Lfunc_end24-in_peek
                                        # -- End function
	.globl	pli_raise                       # -- Begin function pli_raise
	.p2align	2
	.type	pli_raise,@function
pli_raise:                              # @pli_raise
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB25_3
.LBB25_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB25_2:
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
	bgt r1, r11, .LBB25_2
.LBB25_3:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end25:
	.size	pli_raise, .Lfunc_end25-pli_raise
                                        # -- End function
	.globl	pli_get_data_name               # -- Begin function pli_get_data_name
	.p2align	2
	.type	pli_get_data_name,@function
pli_get_data_name:                      # @pli_get_data_name
# %bb.0:
	addi sp, sp, -68
	stw sp+0, lr
	stw sp+64, r11
	stw sp+60, r12
	stw sp+56, r13
	stw sp+52, r14
	stw sp+48, r15
	stw sp+44, r16
	stw sp+40, r17
	stw sp+36, r18
	stw sp+32, r19
	stw sp+28, r20
	stw sp+24, r21
	stw sp+20, r22
	stw sp+16, r23
	stw sp+12, r24
	stw sp+8, r25
	stw sp+4, r26
	add r11, r3, r0
	addi r16, r0, 1
	stw r3+156, r16
	stw r3+152, r0
	addi r17, r0, 31
	addi r18, r0, -2
	addi r19, r0, 32
	addi r13, r0, 44
	jal r0, .LBB26_3
.LBB26_1:
	bne r1, r18, .LBB26_8
.LBB26_2:
	add r3, r11, r0
	jal r31, in_next
.LBB26_3:
	add r3, r11, r0
	jal r31, in_peek
	ble r1, r17, .LBB26_1
.LBB26_4:
	beq r1, r19, .LBB26_2
.LBB26_5:
	beq r1, r13, .LBB26_2
.LBB26_6:
	addi r3, r0, 59
	bne r1, r3, .LBB26_10
.LBB26_7:
	add r3, r11, r0
	jal r31, in_next
	stw r11+156, r0
	add r12, r0, r0
	jal r0, .LBB26_32
.LBB26_8:
	addi r12, r0, -1
	bne r1, r12, .LBB26_10
.LBB26_9:
	add r3, r11, r0
	jal r31, end_of_data
	stw r11+156, r0
	jal r0, .LBB26_32
.LBB26_10:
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
	jal r0, .LBB26_13
.LBB26_11:
	addi r5, r4, 1
	stw r14+%lo(gd_flen), r5
	add r3, r3, r4
	stb r3+0, r1
.LBB26_12:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
.LBB26_13:
	ble r1, r17, .LBB26_17
.LBB26_14:
	beq r1, r19, .LBB26_12
.LBB26_15:
	beq r1, r23, .LBB26_22
.LBB26_16:
	bne r1, r12, .LBB26_19
	jal r0, .LBB26_22
.LBB26_17:
	beq r1, r18, .LBB26_12
.LBB26_18:
	beq r1, r22, .LBB26_22
.LBB26_19:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB26_11
.LBB26_20:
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
	beq r1, r0, .LBB26_68
.LBB26_21:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r24, r0
	jal r0, .LBB26_11
.LBB26_22:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB26_25
.LBB26_23:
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
	beq r1, r0, .LBB26_68
.LBB26_24:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r17, r0
.LBB26_25:
	add r3, r3, r4
	stb r3+0, r0
	stw r14+%lo(gd_flen), r4
	bne r1, r12, .LBB26_30
.LBB26_26:
	add r3, r11, r0
	jal r31, in_next
	stw r11+160, r0
	lui r17, %hi(gd_nsub)
	stw r17+%lo(gd_nsub), r0
	ldw r1, r14+%lo(gd_flen)
	blt r1, r16, .LBB26_28
.LBB26_27:
	ldw r1, r15+%lo(gd_field)
	ldbu r3, r1+0
	addi r19, r0, 40
	bne r3, r19, .LBB26_33
.LBB26_28:
	lui r1, %hi(gd_name)
	stb r1+%lo(gd_name), r0
.LBB26_29:
	addi r4, r0, 1
	add r3, r11, r0
	jal r0, .LBB26_31
.LBB26_30:
	stw r11+160, r0
	add r3, r11, r0
	add r4, r0, r0
.LBB26_31:
	jal r31, pli_gd_noname
	addi r12, r0, 2
.LBB26_32:
	add r1, r12, r0
	ldw r26, sp+4
	ldw r25, sp+8
	ldw r24, sp+12
	ldw r23, sp+16
	ldw r22, sp+20
	ldw r21, sp+24
	ldw r20, sp+28
	ldw r19, sp+32
	ldw r18, sp+36
	ldw r17, sp+40
	ldw r16, sp+44
	ldw r15, sp+48
	ldw r14, sp+52
	ldw r13, sp+56
	ldw r12, sp+60
	ldw r11, sp+64
	ldw lr, sp+0
	addi sp, sp, 68
	jalr r0, r31, 0
.LBB26_33:
	addi r20, r0, 29
	addi r22, r0, 95
	lui r21, %hi(gd_name)
	addi r21, r21, %lo(gd_name)
	lui r1, 131073
	addi r23, r1, -2045
	addi r24, r0, 298
	add r4, r16, r0
	add r25, r0, r0
.LBB26_34:
	add r18, r4, r0
	andi r3, r3, 255
	jal r31, toupper
	add r12, r1, r0
	add r3, r1, r0
	jal r31, isalnum
	beq r1, r0, .LBB26_36
.LBB26_35:
	addi r1, r25, 1
	add r3, r25, r21
	stb r3+0, r12
	add r25, r1, r0
	jal r0, .LBB26_42
.LBB26_36:
	addi r1, r12, -35
	bgtu r1, r20, .LBB26_38
.LBB26_37:
	sll r3, r16, r1
	and r3, r3, r23
	bne r3, r0, .LBB26_39
.LBB26_38:
	bne r12, r22, .LBB26_40
.LBB26_39:
	addi r3, r25, 1
	add r4, r25, r21
	stb r4+0, r12
	add r25, r3, r0
.LBB26_40:
	bgtu r1, r20, .LBB26_45
.LBB26_41:
	sll r1, r16, r1
	and r1, r1, r23
	beq r1, r0, .LBB26_45
.LBB26_42:
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB26_46
.LBB26_43:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r19, .LBB26_46
.LBB26_44:
	addi r4, r18, 1
	ble r25, r24, .LBB26_34
	jal r0, .LBB26_46
.LBB26_45:
	beq r12, r22, .LBB26_42
	jal r0, .LBB26_29
.LBB26_46:
	add r3, r25, r21
	stb r3+0, r0
	beq r25, r0, .LBB26_29
.LBB26_47:
	bne r18, r1, .LBB26_49
.LBB26_48:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
	addi r12, r0, 1
	jal r0, .LBB26_32
.LBB26_49:
	addi r12, r0, 1
	addi r16, r0, 45
	addi r19, r0, 43
	addi r20, r0, 15
	lui r21, %hi(gd_subs)
	addi r21, r21, %lo(gd_subs)
	addi r22, r0, 10
.LBB26_50:
	addi r24, r18, 1
	bge r24, r1, .LBB26_54
.LBB26_51:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r24
	ldbu r3, r3+0
	beq r3, r16, .LBB26_53
.LBB26_52:
	add r23, r12, r0
	bne r3, r19, .LBB26_55
.LBB26_53:
	addi r24, r18, 2
	sne r23, r3, r16
	jal r0, .LBB26_55
.LBB26_54:
	add r23, r12, r0
.LBB26_55:
	bge r24, r1, .LBB26_29
.LBB26_56:
	ldw r1, r15+%lo(gd_field)
	add r26, r0, r0
	add r25, r0, r0
.LBB26_57:
	add r1, r1, r24
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB26_61
.LBB26_58:
	beq r26, r22, .LBB26_29
.LBB26_59:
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
	blt r18, r4, .LBB26_57
.LBB26_60:
	add r26, r12, r0
	jal r0, .LBB26_62
.LBB26_61:
	add r18, r24, r26
.LBB26_62:
	beq r26, r0, .LBB26_29
.LBB26_63:
	ldw r1, r17+%lo(gd_nsub)
	bgt r1, r20, .LBB26_29
.LBB26_64:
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
	bge r18, r1, .LBB26_29
.LBB26_65:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r13, .LBB26_50
.LBB26_66:
	addi r4, r0, 41
	bne r3, r4, .LBB26_29
.LBB26_67:
	addi r3, r18, 1
	bne r3, r1, .LBB26_29
	jal r0, .LBB26_48
.LBB26_68:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end26:
	.size	pli_get_data_name, .Lfunc_end26-pli_get_data_name
                                        # -- End function
	.globl	pli_gd_is                       # -- Begin function pli_gd_is
	.p2align	2
	.type	pli_gd_is,@function
pli_gd_is:                              # @pli_gd_is
# %bb.0:
	add r1, r3, r0
	lui r3, %hi(gd_nsub)
	ldw r3, r3+%lo(gd_nsub)
	bne r3, r4, .LBB27_2
.LBB27_1:
	addi sp, sp, -4
	stw sp+0, lr
	lui r3, %hi(gd_name)
	addi r3, r3, %lo(gd_name)
	add r4, r1, r0
	jal r31, strcmp
	addi r3, r0, 0
	seq r1, r1, r3
	ldw lr, sp+0
	addi sp, sp, 4
	jal r0, .LBB27_3
.LBB27_2:
	add r1, r0, r0
.LBB27_3:
	jalr r0, r31, 0
.Lfunc_end27:
	.size	pli_gd_is, .Lfunc_end27-pli_gd_is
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
.Lfunc_end28:
	.size	pli_gd_sub, .Lfunc_end28-pli_gd_sub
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
.Lfunc_end29:
	.size	pli_datafield, .Lfunc_end29-pli_datafield
                                        # -- End function
	.globl	pli_sfile_in                    # -- Begin function pli_sfile_in
	.p2align	2
	.type	pli_sfile_in,@function
pli_sfile_in:                           # @pli_sfile_in
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r12, r4, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	lui r14, %hi(sfile_in+128)
	ldw r3, r14+%lo(sfile_in+128)
	lui r13, %hi(sfile_in)
	addi r13, r13, %lo(sfile_in)
	jal r31, free
	addi r5, r0, 252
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
	beq r1, r0, .LBB30_2
.LBB30_1:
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
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB30_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end30:
	.size	pli_sfile_in, .Lfunc_end30-pli_sfile_in
                                        # -- End function
	.globl	pli_sfile_out                   # -- Begin function pli_sfile_out
	.p2align	2
	.type	pli_sfile_out,@function
pli_sfile_out:                          # @pli_sfile_out
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r4, r0
	add r12, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	lui r13, %hi(sfile_out)
	addi r13, r13, %lo(sfile_out)
	addi r5, r0, 252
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
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end31:
	.size	pli_sfile_out, .Lfunc_end31-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+176
	jalr r0, r31, 0
.Lfunc_end32:
	.size	pli_sfile_len, .Lfunc_end32-pli_sfile_len
                                        # -- End function
	.globl	pli_put_skip                    # -- Begin function pli_put_skip
	.p2align	2
	.type	pli_put_skip,@function
pli_put_skip:                           # @pli_put_skip
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	beq r4, r0, .LBB33_9
.LBB33_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB33_10
.LBB33_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB33_12
.LBB33_3:
	add r4, r1, r13
	bge r3, r4, .LBB33_12
.LBB33_4:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB33_5:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB33_5
.LBB33_6:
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
	ble r1, r11, .LBB33_14
.LBB33_7:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB33_8:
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
	bgt r1, r11, .LBB33_8
	jal r0, .LBB33_14
.LBB33_9:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	jal r0, .LBB33_14
.LBB33_10:
	addi r12, r0, 10
.LBB33_11:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB33_11
	jal r0, .LBB33_14
.LBB33_12:
	addi r12, r0, 10
.LBB33_13:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB33_13
.LBB33_14:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end33:
	.size	pli_put_skip, .Lfunc_end33-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+168
	addi r5, r0, 2
	bne r1, r5, .LBB34_3
.LBB34_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	ldw r1, r3+176
	ldw r5, r3+180
	bge r1, r5, .LBB34_4
.LBB34_2:
	ldw r5, r3+172
	addi r6, r1, 1
	stw r3+176, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB34_7
.LBB34_3:
	ldw r1, r3+84
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB34_4:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.145)
	addi r7, r7, %lo(.L.str.145)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB34_7
.LBB34_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB34_6:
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
	bgt r1, r11, .LBB34_6
.LBB34_7:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end34:
	.size	put_char, .Lfunc_end34-put_char
                                        # -- End function
	.globl	pli_put_page                    # -- Begin function pli_put_page
	.p2align	2
	.type	pli_put_page,@function
pli_put_page:                           # @pli_put_page
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r3, r0
	ldw r1, r3+168
	addi r3, r0, 2
	bne r1, r3, .LBB35_3
.LBB35_1:
	ldw r1, r11+176
	ldw r3, r11+180
	bge r1, r3, .LBB35_5
.LBB35_2:
	ldw r3, r11+172
	addi r4, r1, 1
	stw r11+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB35_4
.LBB35_3:
	ldw r4, r11+84
	addi r3, r0, 12
	jal r31, putc
.LBB35_4:
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
	stw r11+124, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB35_5:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.145)
	addi r7, r7, %lo(.L.str.145)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB35_4
.LBB35_6:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB35_7:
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
	bgt r1, r12, .LBB35_7
	jal r0, .LBB35_4
.Lfunc_end35:
	.size	pli_put_page, .Lfunc_end35-pli_put_page
                                        # -- End function
	.globl	pli_put_line                    # -- Begin function pli_put_line
	.p2align	2
	.type	pli_put_line,@function
pli_put_line:                           # @pli_put_line
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	ldw r3, r3+0
	ldw r1, r11+4
	bne r3, r0, .LBB36_3
.LBB36_1:
	bne r4, r1, .LBB36_3
.LBB36_2:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB36_3:
	ldw r3, r11+16
	ble r4, r1, .LBB36_6
.LBB36_4:
	bgt r4, r3, .LBB36_7
.LBB36_5:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, pli_put_skip
.LBB36_6:
	bgt r3, r1, .LBB36_9
.LBB36_7:
	ble r4, r3, .LBB36_14
.LBB36_8:
	blt r3, r1, .LBB36_14
.LBB36_9:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB36_10:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB36_10
.LBB36_11:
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
	ble r1, r11, .LBB36_2
.LBB36_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB36_13:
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
	bgt r1, r11, .LBB36_13
	jal r0, .LBB36_2
.LBB36_14:
	add r3, r11, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, pli_put_page
.Lfunc_end36:
	.size	pli_put_line, .Lfunc_end36-pli_put_line
                                        # -- End function
	.globl	pli_put_list_end                # -- Begin function pli_put_list_end
	.p2align	2
	.type	pli_put_list_end,@function
pli_put_list_end:                       # @pli_put_list_end
# %bb.0:
	addi r4, r0, 32
	jal r0, out_symbol
.Lfunc_end37:
	.size	pli_put_list_end, .Lfunc_end37-pli_put_list_end
                                        # -- End function
	.p2align	2                               # -- Begin function out_symbol
	.type	out_symbol,@function
out_symbol:                             # @out_symbol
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
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+168
	addi r3, r0, 2
	beq r1, r3, .LBB38_16
.LBB38_1:
	ldw r1, r11+20
	beq r1, r0, .LBB38_14
.LBB38_2:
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
	jal r0, .LBB38_4
.LBB38_3:
	ldw r1, r11+20
	beq r1, r0, .LBB38_14
.LBB38_4:
	ldw r1, r11+0
	bne r1, r0, .LBB38_7
.LBB38_5:
	ldw r3, r11+4
	bne r3, r20, .LBB38_7
.LBB38_6:
	ldw r3, r11+124
	beq r3, r0, .LBB38_12
.LBB38_7:
	ldw r3, r11+12
	blt r1, r3, .LBB38_16
.LBB38_8:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB38_15
.LBB38_9:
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
.LBB38_10:
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB38_3
.LBB38_11:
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
	jal r0, .LBB38_10
.LBB38_12:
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
	ble r1, r19, .LBB38_3
.LBB38_13:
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
	bgt r1, r19, .LBB38_13
	jal r0, .LBB38_3
.LBB38_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB38_16
.LBB38_15:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB38_16:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	ldw r1, r11+0
	addi r1, r1, 1
	stw r11+0, r1
	stw r11+124, r0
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
.Lfunc_end38:
	.size	out_symbol, .Lfunc_end38-out_symbol
                                        # -- End function
	.globl	pli_put_data                    # -- Begin function pli_put_data
	.p2align	2
	.type	pli_put_data,@function
pli_put_data:                           # @pli_put_data
# %bb.0:
	addi r1, r0, 1
	stw r3+60, r1
	ldw r4, r3+20
	beq r4, r0, .LBB39_5
.LBB39_1:
	ldw r4, r3+24
	blt r4, r1, .LBB39_8
.LBB39_2:
	ldw r5, r3+0
	addi r6, r3, 28
.LBB39_3:
	ldw r7, r6+0
	addi r7, r7, -1
	beq r5, r7, .LBB39_6
.LBB39_4:
	addi r6, r6, 4
	addi r4, r4, -1
	bne r4, r0, .LBB39_3
	jal r0, .LBB39_8
.LBB39_5:
	ldw r4, r3+0
	addi r5, r0, 0
	sgt r4, r4, r5
	jal r0, .LBB39_7
.LBB39_6:
	add r4, r0, r0
.LBB39_7:
	stw r3+60, r4
.LBB39_8:
	stw r3+64, r1
	jalr r0, r31, 0
.Lfunc_end39:
	.size	pli_put_data, .Lfunc_end39-pli_put_data
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB40_5
.LBB40_1:
	ldw r1, r3+24
	blt r1, r4, .LBB40_8
.LBB40_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB40_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB40_6
.LBB40_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB40_3
	jal r0, .LBB40_8
.LBB40_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB40_7
.LBB40_6:
	add r1, r0, r0
.LBB40_7:
	stw r3+60, r1
.LBB40_8:
	jalr r0, r31, 0
.Lfunc_end40:
	.size	pli_put_list, .Lfunc_end40-pli_put_list
                                        # -- End function
	.globl	pli_put_data_name               # -- Begin function pli_put_data_name
	.p2align	2
	.type	pli_put_data_name,@function
pli_put_data_name:                      # @pli_put_data_name
# %bb.0:
	addi sp, sp, -644
	stw sp+0, lr
	stw sp+640, r11
	stw sp+636, r12
	stw sp+632, r13
	stw sp+628, r14
	stw sp+624, r15
	stw sp+620, r16
	stw sp+616, r17
	stw sp+612, r18
	stw sp+608, r19
	stw sp+604, r20
	add r13, r6, r0
	add r12, r5, r0
	add r6, r4, r0
	add r11, r3, r0
	lui r5, %hi(.L.str.7)
	addi r5, r5, %lo(.L.str.7)
	addi r3, sp, 4
	addi r14, r0, 560
	add r4, r14, r0
	jal r31, snprintf
	xori r3, r1, 560
	slt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r14, r1, 560
	addi r15, r0, 1
	blt r12, r15, .LBB41_7
.LBB41_1:
	addi r1, sp, 4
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
	beq r12, r15, .LBB41_6
.LBB41_2:
	addi r1, r0, 583
	bgt r16, r1, .LBB41_6
.LBB41_3:
	addi r18, r13, 4
	addi r19, r0, 2
	lui r13, %hi(.L.str.8)
	addi r13, r13, %lo(.L.str.8)
	lui r14, %hi(.L.str.9)
	addi r14, r14, %lo(.L.str.9)
	addi r20, r0, 584
.LBB41_4:
	addi r1, sp, 4
	add r3, r1, r16
	sub r4, r17, r16
	ldw r7, r18+0
	add r5, r13, r0
	add r6, r14, r0
	jal r31, snprintf
	add r16, r1, r16
	bge r19, r12, .LBB41_6
.LBB41_5:
	addi r19, r19, 1
	addi r18, r18, 4
	blt r16, r20, .LBB41_4
.LBB41_6:
	addi r14, r16, 1
	addi r1, sp, 4
	add r1, r1, r16
	addi r3, r0, 41
	stb r1+0, r3
.LBB41_7:
	addi r5, r14, 1
	addi r4, sp, 4
	add r1, r4, r14
	addi r3, r0, 61
	stb r1+0, r3
	add r3, r11, r0
	jal r31, put_item
	stw r11+68, r15
	ldw r20, sp+604
	ldw r19, sp+608
	ldw r18, sp+612
	ldw r17, sp+616
	ldw r16, sp+620
	ldw r15, sp+624
	ldw r14, sp+628
	ldw r13, sp+632
	ldw r12, sp+636
	ldw r11, sp+640
	ldw lr, sp+0
	addi sp, sp, 644
	jalr r0, r31, 0
.Lfunc_end41:
	.size	pli_put_data_name, .Lfunc_end41-pli_put_data_name
                                        # -- End function
	.p2align	2                               # -- Begin function put_item
	.type	put_item,@function
put_item:                               # @put_item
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
	ldw r1, r3+68
	beq r1, r0, .LBB42_3
.LBB42_1:
	stw r13+68, r0
	addi r1, r0, 1
	blt r11, r1, .LBB42_12
.LBB42_2:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB42_2
	jal r0, .LBB42_12
.LBB42_3:
	ldw r1, r13+164
	addi r1, r1, 1
	stw r13+164, r1
	ldw r1, r13+20
	ldw r4, r13+60
	beq r1, r0, .LBB42_5
.LBB42_4:
	add r3, r13, r0
	jal r31, tab
	jal r0, .LBB42_7
.LBB42_5:
	beq r4, r0, .LBB42_7
.LBB42_6:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
.LBB42_7:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB42_10
.LBB42_8:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB42_10
.LBB42_9:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB42_10:
	blt r11, r14, .LBB42_12
.LBB42_11:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB42_11
.LBB42_12:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end42:
	.size	put_item, .Lfunc_end42-put_item
                                        # -- End function
	.globl	pli_put_data_pic                # -- Begin function pli_put_data_pic
	.p2align	2
	.type	pli_put_data_pic,@function
pli_put_data_pic:                       # @pli_put_data_pic
# %bb.0:
	jal r0, put_item
.Lfunc_end43:
	.size	pli_put_data_pic, .Lfunc_end43-pli_put_data_pic
                                        # -- End function
	.globl	pli_put_text                    # -- Begin function pli_put_text
	.p2align	2
	.type	pli_put_text,@function
pli_put_text:                           # @pli_put_text
# %bb.0:
	jal r0, put_item
.Lfunc_end44:
	.size	pli_put_text, .Lfunc_end44-pli_put_text
                                        # -- End function
	.globl	pli_put_data_end                # -- Begin function pli_put_data_end
	.p2align	2
	.type	pli_put_data_end,@function
pli_put_data_end:                       # @pli_put_data_end
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r3, r0
	addi r4, r0, 59
	jal r31, out_symbol
	stw r11+68, r0
	stw r11+64, r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end45:
	.size	pli_put_data_end, .Lfunc_end45-pli_put_data_end
                                        # -- End function
	.globl	pli_put_char                    # -- Begin function pli_put_char
	.p2align	2
	.type	pli_put_char,@function
pli_put_char:                           # @pli_put_char
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	addi r1, r0, 0
	sgt r1, r5, r1
	sub r1, r0, r1
	and r5, r5, r1
	ldw r1, r3+20
	beq r1, r0, .LBB46_2
.LBB46_1:
	ldw r1, r11+64
	beq r1, r0, .LBB46_9
.LBB46_2:
	slli r1, r5, 1
	addi r3, r1, 3
	jal r31, malloc
	add r14, r1, r0
	addi r1, r0, 39
	stb r14+0, r1
	addi r3, r0, 1
	blt r13, r3, .LBB46_8
.LBB46_3:
	addi r3, r0, 1
	jal r0, .LBB46_6
.LBB46_4:
	addi r3, r3, 2
	add r4, r14, r4
	stb r4+0, r1
.LBB46_5:
	addi r13, r13, -1
	addi r12, r12, 1
	beq r13, r0, .LBB46_8
.LBB46_6:
	ldbu r5, r12+0
	addi r4, r3, 1
	add r6, r14, r3
	stb r6+0, r5
	beq r5, r1, .LBB46_4
.LBB46_7:
	add r3, r4, r0
	jal r0, .LBB46_5
.LBB46_8:
	addi r5, r3, 1
	add r3, r14, r3
	stb r3+0, r1
	add r3, r11, r0
	add r4, r14, r0
	jal r31, put_item
	add r3, r14, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, free
.LBB46_9:
	add r3, r11, r0
	add r4, r12, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, put_item
.Lfunc_end46:
	.size	pli_put_char, .Lfunc_end46-pli_put_char
                                        # -- End function
	.globl	pli_put_bit1                    # -- Begin function pli_put_bit1
	.p2align	2
	.type	pli_put_bit1,@function
pli_put_bit1:                           # @pli_put_bit1
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	addi r1, r0, 39
	stb sp+4, r1
	addi r1, r0, 0
	seq r1, r4, r1
	xori r1, r1, 49
	addi r4, sp, 4
	addi r5, r4, 1
	stb r5+0, r1
	addi r1, r4, 2
	lui r5, 4
	addi r5, r5, 551
	sth r1+0, r5
	addi r5, r0, 4
	jal r31, put_item
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end47:
	.size	pli_put_bit1, .Lfunc_end47-pli_put_bit1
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
.Lfunc_end48:
	.size	pli_fix2char, .Lfunc_end48-pli_fix2char
                                        # -- End function
	.p2align	2                               # -- Begin function fix_chars
	.type	fix_chars,@function
fix_chars:                              # @fix_chars
# %bb.0:
	addi sp, sp, -88
	stw sp+0, lr
	stw sp+84, r11
	stw sp+80, r12
	stw sp+76, r13
	stw sp+72, r14
	stw sp+68, r15
	stw sp+64, r16
	stw sp+60, r17
	stw sp+56, r18
	stw sp+52, r19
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
	addi r8, sp, 12
	addi r10, r0, 9
	addi r9, r0, 0
	add r4, r0, r0
.LBB49_1:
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
	bne r14, r0, .LBB49_1
.LBB49_2:
	blt r7, r0, .LBB49_15
.LBB49_3:
	bgt r7, r6, .LBB49_15
.LBB49_4:
	addi r9, r4, -1
	bge r9, r7, .LBB49_8
.LBB49_5:
	add r10, r8, r4
	addi r1, r7, 1
	sub r4, r7, r4
	addi r4, r4, 1
	addi lr, r0, 48
.LBB49_6:
	stb r10+0, lr
	addi r4, r4, -1
	addi r10, r10, 1
	bne r4, r0, .LBB49_6
.LBB49_7:
	add r4, r1, r0
.LBB49_8:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB49_11
.LBB49_9:
	addi r10, r0, 32
	add lr, r3, r0
	add r11, r1, r0
.LBB49_10:
	stb lr+0, r10
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB49_10
.LBB49_11:
	beq r7, r0, .LBB49_27
.LBB49_12:
	addi r10, r3, 2
	add lr, r7, r0
.LBB49_13:
	ldbu r11, r8+0
	add r12, r10, r6
	stb r12+0, r11
	addi r6, r6, -1
	addi lr, lr, -1
	addi r8, r8, 1
	bne lr, r0, .LBB49_13
.LBB49_14:
	addi r8, r6, 1
	add r6, r3, r6
	addi r10, r0, 46
	stb r6+2, r10
	blt r7, r4, .LBB49_28
	jal r0, .LBB49_30
.LBB49_15:
	srai r8, r7, 31
	xor lr, r7, r8
	sub r13, lr, r8
	add lr, r3, r6
	addi r8, r0, 10
	addi r12, sp, 4
	add r11, r0, r0
.LBB49_16:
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
	bgtu r14, r10, .LBB49_16
.LBB49_17:
	add r1, r6, r11
	addi r1, r1, 3
	addi r8, r0, 1
	blt r1, r8, .LBB49_20
.LBB49_18:
	addi r10, r0, 32
	add r13, r0, r0
.LBB49_19:
	add r14, r3, r13
	stb r14+0, r10
	addi r13, r13, 1
	bne r1, r13, .LBB49_19
.LBB49_20:
	addi r10, r11, -1
	addi r3, r0, -1
.LBB49_21:
	ldbu r13, r12+0
	add r14, lr, r11
	stb r14+2, r13
	addi r11, r11, -1
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r3, .LBB49_21
.LBB49_22:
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
	addi r9, sp, 12
	add r10, r0, r0
.LBB49_23:
	add lr, r9, r10
	ldbu lr, lr+0
	stb r7+0, lr
	addi r10, r10, 1
	addi r6, r6, -1
	addi r7, r7, -1
	bne r4, r10, .LBB49_23
.LBB49_24:
	bgt r5, r3, .LBB49_33
.LBB49_25:
	blt r6, r8, .LBB49_33
.LBB49_26:
	addi r3, r0, 45
	stb r7+0, r3
	jal r0, .LBB49_33
.LBB49_27:
	addi r8, r6, 2
	bge r7, r4, .LBB49_30
.LBB49_28:
	xor r4, r7, r9
	sgt r6, r7, r9
	sub r6, r0, r6
	and r4, r4, r6
	xor r4, r9, r4
	sub r4, r4, r7
	addi r4, r4, 1
	addi r6, sp, 12
	add r6, r6, r7
.LBB49_29:
	add r7, r8, r0
	ldbu r9, r6+0
	addi r8, r8, -1
	add r7, r3, r7
	stb r7+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	bne r4, r0, .LBB49_29
.LBB49_30:
	addi r4, r0, -1
	bgt r5, r4, .LBB49_33
.LBB49_31:
	blt r8, r0, .LBB49_33
.LBB49_32:
	add r3, r3, r8
	addi r4, r0, 45
	stb r3+0, r4
.LBB49_33:
	ldw r19, sp+52
	ldw r18, sp+56
	ldw r17, sp+60
	ldw r16, sp+64
	ldw r15, sp+68
	ldw r14, sp+72
	ldw r13, sp+76
	ldw r12, sp+80
	ldw r11, sp+84
	ldw lr, sp+0
	addi sp, sp, 88
	jalr r0, r31, 0
.Lfunc_end49:
	.size	fix_chars, .Lfunc_end49-fix_chars
                                        # -- End function
	.globl	pli_put_fixed                   # -- Begin function pli_put_fixed
	.p2align	2
	.type	pli_put_fixed,@function
pli_put_fixed:                          # @pli_put_fixed
# %bb.0:
	addi sp, sp, -60
	stw sp+0, lr
	stw sp+56, r11
	stw sp+52, r12
	add r7, r6, r0
	add r6, r5, r0
	add r11, r3, r0
	srai r5, r4, 31
	addi r12, sp, 4
	add r3, r12, r0
	jal r31, fix_chars
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+52
	ldw r11, sp+56
	ldw lr, sp+0
	addi sp, sp, 60
	jalr r0, r31, 0
.Lfunc_end50:
	.size	pli_put_fixed, .Lfunc_end50-pli_put_fixed
                                        # -- End function
	.globl	pli_dec                         # -- Begin function pli_dec
	.p2align	2
	.type	pli_dec,@function
pli_dec:                                # @pli_dec
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, fp
	addi fp, sp, 8
	srli sp, sp, 3
	slli sp, sp, 3
	addi sp, sp, -2048
	addi sp, sp, -416
	stw fp+-12, r11
	stw fp+-16, r12
	stw fp+-20, r13
	stw fp+-24, r14
	stw fp+-28, r15
	stw fp+-32, r16
	stw fp+-36, r17
	stw fp+-40, r18
	stw fp+-44, r19
	stw fp+-48, r20
	stw fp+-52, r21
	stw fp+-56, r22
	stw fp+-60, r23
	add r13, r10, r0
	add r11, r5, r0
	add r12, r4, r0
	add r14, r3, r0
	andi r4, r7, 255
	srli r1, r4, 1
	slli r3, r7, 16
	srai r15, r3, 24
	stw sp+1028, r15
	add r3, r6, r1
	ldbu r5, r3+0
	andi r3, r5, 15
	addi r19, r0, 13
	seq r10, r3, r19
	addi r7, r0, 11
	seq r3, r3, r7
	or  r20, r10, r3
	stw sp+1020, r20
	addi r3, sp, 1020
	srli r5, r5, 4
	stb sp+1032, r5
	beq r1, r0, .LBB51_4
.LBB51_1:
	addi r5, r6, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB51_2:
	add lr, r1, r0
	addi r1, r1, -1
	add r16, r5, lr
	ldbu r16, r16+0
	andi r17, r16, 15
	add r18, r3, r6
	stb r18+13, r17
	srli r16, r16, 4
	stb r18+14, r16
	addi r6, r6, 2
	bgtu lr, r10, .LBB51_2
.LBB51_3:
	addi r5, r6, 1
	jal r0, .LBB51_5
.LBB51_4:
	addi r5, r0, 1
.LBB51_5:
	addi r1, r3, 12
	xor r6, r5, r4
	slt r5, r5, r4
	sub r5, r0, r5
	and r5, r6, r5
	xor r16, r4, r5
	stw sp+1024, r16
	beq r4, r0, .LBB51_11
.LBB51_6:
	addi r4, r0, 9
	add r5, r1, r0
	add r6, r16, r0
.LBB51_7:
	ldbu r10, r5+0
	sgtu lr, r10, r4
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r5+0, r10
	addi r6, r6, -1
	addi r5, r5, 1
	bne r6, r0, .LBB51_7
.LBB51_8:
	addi r3, r3, 11
	addi r4, r0, 1
.LBB51_9:
	add r5, r16, r0
	add r6, r3, r16
	ldbu r6, r6+0
	bne r6, r0, .LBB51_13
.LBB51_10:
	addi r16, r5, -1
	stw sp+1024, r16
	bgtu r5, r4, .LBB51_9
.LBB51_11:
	stw sp+1020, r0
	add r20, r0, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
                                        # implicit-def: $r3
                                        # implicit-def: $r5
	ble r14, r6, .LBB51_14
.LBB51_12:
	addi r6, r0, 12
	bleu r14, r6, .LBB51_27
	jal r0, .LBB51_103
.LBB51_13:
	add r16, r5, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
                                        # implicit-def: $r3
                                        # implicit-def: $r5
	bgt r14, r6, .LBB51_12
.LBB51_14:
	andi r10, r9, 255
	srli r5, r10, 1
	slli r3, r9, 16
	srai r3, r3, 24
	stw sp+936, r3
	add r4, r8, r5
	ldbu lr, r4+0
	andi r4, lr, 15
	seq r6, r4, r19
	seq r4, r4, r7
	or  r4, r6, r4
	stw sp+928, r4
	addi r6, sp, 928
	srli r7, lr, 4
	stb sp+940, r7
	beq r5, r0, .LBB51_18
.LBB51_15:
	addi r7, r8, -1
	addi lr, r0, 1
	add r8, r0, r0
.LBB51_16:
	add r17, r5, r0
	addi r5, r5, -1
	add r18, r7, r17
	ldbu r18, r18+0
	andi r21, r18, 15
	add r22, r6, r8
	stb r22+13, r21
	srli r18, r18, 4
	stb r22+14, r18
	addi r8, r8, 2
	bgtu r17, lr, .LBB51_16
.LBB51_17:
	addi r5, r8, 1
	jal r0, .LBB51_19
.LBB51_18:
	addi r5, r0, 1
.LBB51_19:
	xor r7, r5, r10
	slt r5, r5, r10
	sub r5, r0, r5
	and r5, r7, r5
	xor r5, r10, r5
	stw sp+932, r5
	beq r10, r0, .LBB51_25
.LBB51_20:
	addi r7, r6, 12
	addi r8, r0, 9
	add r10, r5, r0
.LBB51_21:
	ldbu lr, r7+0
	sgtu r17, lr, r8
	sub r17, r0, r17
	and r17, lr, r17
	xor lr, lr, r17
	stb r7+0, lr
	addi r10, r10, -1
	addi r7, r7, 1
	bne r10, r0, .LBB51_21
.LBB51_22:
	addi r6, r6, 11
	addi r7, r0, 1
.LBB51_23:
	add r8, r5, r0
	add r5, r6, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB51_26
.LBB51_24:
	addi r5, r8, -1
	stw sp+932, r5
	bgtu r8, r7, .LBB51_23
.LBB51_25:
	stw sp+928, r0
	add r4, r0, r0
	addi r6, r0, 12
	bleu r14, r6, .LBB51_27
	jal r0, .LBB51_103
.LBB51_26:
	add r5, r8, r0
	addi r6, r0, 12
	bgtu r14, r6, .LBB51_103
.LBB51_27:
	slli r6, r14, 2
	lui r7, %hi(.LJTI51_0)
	addi r7, r7, %lo(.LJTI51_0)
	add r6, r7, r6
	ldw r6, r6+0
	jalr r0, r6, 0
.LBB51_28:
	addi r1, sp, 2047
	addi r16, r1, 273
	addi r17, sp, 1020
	addi r18, r0, 92
	add r3, r16, r0
	add r4, r17, r0
	add r5, r18, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	addi r3, sp, 1944
	add r4, r16, r0
	add r5, r18, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+281, r0
	add r3, r16, r0
	add r4, r15, r0
	jal r31, dec_rescale
	addi r15, sp, 1112
	add r3, r15, r0
	add r4, r17, r0
	add r5, r18, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+281
	ldw r3, sp+1120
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
	ldw r1, r3+273
	ldw r3, sp+1112
	bne r1, r3, .LBB51_34
.LBB51_29:
	addi r1, r16, 4
	ldw r1, r1+0
	addi r3, r15, 4
	ldw r3, r3+0
	bne r1, r3, .LBB51_34
.LBB51_30:
	addi r3, r0, 1
	blt r1, r3, .LBB51_37
.LBB51_31:
	addi r3, r1, 11
	addi r1, r0, 2
.LBB51_32:
	add r4, r16, r3
	ldbu r4, r4+0
	add r5, r15, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB51_34
.LBB51_33:
	addi r4, r3, -1
	addi r5, r3, -11
	add r3, r4, r0
	bge r5, r1, .LBB51_32
	jal r0, .LBB51_37
.LBB51_34:
	addi r1, r0, 9
	sne r1, r14, r1
	addi r3, r0, 0
	sne r3, r20, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB51_36
.LBB51_35:
	addi r4, r0, 10
	seq r4, r14, r4
	and r3, r4, r3
	beq r3, r0, .LBB51_37
.LBB51_36:
	sub r3, r0, r20
	ori  r4, r3, 1
	stw sp+1112, r20
	srai r3, r3, 31
	xor r4, r4, r3
	sub r3, r4, r3
	stw sp+1116, r1
	stb sp+1124, r3
	stw sp+1120, r0
	addi r15, sp, 560
	addi r4, sp, 1112
	addi r16, r0, 92
	add r3, r15, r0
	add r5, r16, r0
	jal r31, memcpy
	addi r17, sp, 652
	addi r18, sp, 1944
	add r3, r17, r0
	add r4, r18, r0
	add r5, r16, r0
	jal r31, memcpy
	addi sp, sp, -184
	stw sp+0, r17
	stw sp+92, r15
	add r3, r18, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 184
.LBB51_37:
	bne r14, r19, .LBB51_105
	jal r0, .LBB51_114
.LBB51_38:
	addi r14, sp, 1848
	addi r4, sp, 928
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r3, sp, 1752
	addi r4, sp, 1020
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB51_42
.LBB51_39:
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
	ble r1, r14, .LBB51_42
.LBB51_40:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB51_41:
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
	bgt r1, r14, .LBB51_41
.LBB51_42:
	ldw r1, sp+1760
	ldw r3, sp+1856
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r14, r3, r1
	addi r15, sp, 1752
	add r3, r15, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r16, sp, 1848
	add r3, r16, r0
	add r4, r14, r0
	jal r31, dec_rescale
	addi r1, sp, 2047
	addi r14, r1, 81
	addi r17, r0, 92
	add r3, r14, r0
	add r4, r15, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r15, sp, 2036
	add r3, r15, r0
	add r4, r16, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 2047
	stw r1+89, r0
	stw sp+2044, r0
	addi r3, sp, 1112
	addi r1, sp, 2047
	addi r4, r1, 177
	add r5, r14, r0
	add r6, r15, r0
	jal r31, mag_divmod
	ldw r1, sp+1760
	addi r3, sp, 2047
	stw r3+185, r1
	ldw r1, sp+1752
	addi r3, r0, 0
	sne r1, r1, r3
	addi r5, sp, 2047
	ldw r4, r5+181
	sgt r3, r4, r3
	and r1, r1, r3
	addi r3, sp, 2047
	stw r3+177, r1
	addi r3, r0, 1
	blt r4, r3, .LBB51_45
.LBB51_43:
	ldw r3, sp+1848
	beq r3, r1, .LBB51_45
.LBB51_44:
	addi r14, sp, 376
	addi r4, sp, 1848
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 468
	addi r1, sp, 2047
	addi r17, r1, 177
	add r3, r16, r0
	add r4, r17, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -184
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r14, r1, 81
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 184
	add r3, r17, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, memcpy
.LBB51_45:
	addi r3, sp, 1944
	addi r1, sp, 2047
	addi r4, r1, 177
	addi r5, r0, 92
	jal r31, memcpy
	jal r0, .LBB51_105
.LBB51_46:
	addi r3, sp, 1944
	addi r4, sp, 1020
	addi r5, r0, 92
	add r16, r9, r0
	jal r31, memcpy
	ldw r1, sp+1952
	ble r1, r16, .LBB51_105
.LBB51_47:
	addi r1, r16, 1
	addi r3, r0, 1
	stw sp+1116, r3
	addi r3, r0, 5
	stb sp+1124, r3
	stw sp+1120, r1
	stw sp+1112, r20
	addi r14, sp, 744
	addi r4, sp, 1112
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r17, sp, 836
	addi r4, sp, 1020
	add r3, r17, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -184
	stw sp+0, r17
	stw sp+92, r14
	addi r1, sp, 2047
	addi r14, r1, 81
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_addsub
	addi sp, sp, 184
	add r3, r14, r0
	add r4, r16, r0
	jal r31, dec_rescale
	jal r0, .LBB51_105
.LBB51_48:
	add r8, r5, r16
	xori r6, r8, 80
	addi r7, r0, 80
	slt r7, r8, r7
	sub r7, r0, r7
	and r6, r6, r7
	xori r7, r6, 80
	addi r6, r0, 1
	blt r8, r6, .LBB51_51
.LBB51_49:
	addi r9, sp, 1112
	add r10, r7, r0
.LBB51_50:
	stw r9+0, r0
	addi r10, r10, -1
	addi r9, r9, 4
	bne r10, r0, .LBB51_50
.LBB51_51:
	blt r16, r6, .LBB51_58
.LBB51_52:
	blt r5, r6, .LBB51_58
.LBB51_53:
	addi r9, sp, 928
	addi r9, r9, 12
	addi r10, sp, 1112
	add lr, r0, r0
	jal r0, .LBB51_55
.LBB51_54:
	addi lr, lr, 1
	addi r10, r10, 4
	beq lr, r16, .LBB51_58
.LBB51_55:
	add r17, r1, lr
	add r18, r10, r0
	add r21, r0, r0
.LBB51_56:
	add r22, lr, r21
	bge r22, r7, .LBB51_54
.LBB51_57:
	ldbu r22, r17+0
	add r23, r9, r21
	ldbu r23, r23+0
	mul r22, r23, r22
	ldw r23, r18+0
	add r22, r22, r23
	stw r18+0, r22
	addi r21, r21, 1
	addi r18, r18, 4
	bne r5, r21, .LBB51_56
	jal r0, .LBB51_54
.LBB51_58:
	ble r8, r0, .LBB51_94
.LBB51_59:
	addi r1, sp, 1112
	addi r5, r1, 4
	lui r1, 419430
	addi r8, r1, 1639
	addi r9, r0, 10
	addi r1, sp, 1944
	add r10, r0, r0
	jal r0, .LBB51_61
.LBB51_60:
	srli r18, r17, 31
	srli r17, r17, 2
	add r17, r17, r18
	mul r17, r17, r9
	sub r16, r16, r17
	add r10, r1, r10
	stb r10+12, r16
	addi r5, r5, 4
	add r10, lr, r0
	beq r7, lr, .LBB51_88
.LBB51_61:
	addi lr, r10, 1
	ldw r16, r5+-4
	mulh r17, r16, r8
	bge lr, r7, .LBB51_60
.LBB51_62:
	srli r18, r17, 31
	srai r21, r17, 2
	add r18, r21, r18
	ldw r21, r5+0
	add r18, r21, r18
	stw r5+0, r18
	jal r0, .LBB51_60
.LBB51_63:
	slli r1, r11, 16
	srai r16, r1, 24
	addi r1, sp, 2047
	addi r14, r1, 177
	addi r4, sp, 928
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r3, r1, 81
	addi r4, sp, 1020
	add r5, r15, r0
	jal r31, memcpy
	addi r1, r14, 4
	ldw r1, r1+0
	bne r1, r0, .LBB51_67
.LBB51_64:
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
	ble r1, r14, .LBB51_67
.LBB51_65:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB51_66:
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
	bgt r1, r14, .LBB51_66
.LBB51_67:
	addi r3, sp, 2047
	ldw r1, r3+185
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+89
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+89, r0
	addi r1, sp, 2047
	stw r1+185, r0
	blt r4, r0, .LBB51_96
.LBB51_68:
	addi r1, sp, 2047
	addi r3, r1, 81
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+89, r0
	jal r0, .LBB51_97
.LBB51_69:
	addi r3, sp, 1944
	addi r4, sp, 1020
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r20, r1
	sgt r1, r16, r1
	and r1, r3, r1
	stw sp+1944, r1
	jal r0, .LBB51_105
.LBB51_70:
	addi r14, sp, 8
	addi r4, sp, 928
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 100
	addi r4, sp, 1020
	add r3, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -184
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r3, r1, 81
	add r4, r0, r0
	jal r0, .LBB51_72
.LBB51_71:
	addi r14, sp, 192
	addi r4, sp, 928
	addi r15, r0, 92
	add r3, r14, r0
	add r5, r15, r0
	jal r31, memcpy
	addi r16, sp, 284
	addi r4, sp, 1020
	add r3, r16, r0
	add r5, r15, r0
	jal r31, memcpy
	addi sp, sp, -184
	stw sp+0, r16
	stw sp+92, r14
	addi r1, sp, 2047
	addi r3, r1, 81
	addi r4, r0, 1
.LBB51_72:
	jal r31, dec_addsub
	addi sp, sp, 184
	jal r0, .LBB51_105
.LBB51_73:
	addi r15, sp, 1112
	addi r4, sp, 928
	addi r17, r0, 92
	add r3, r15, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r16, r1, 177
	addi r4, sp, 1020
	add r3, r16, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+185
	ldw r3, sp+1120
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
	ldw r1, r3+177
	ldw r3, sp+1112
	bne r1, r3, .LBB51_91
.LBB51_74:
	addi r3, r16, 4
	ldw r3, r3+0
	addi r4, r15, 4
	ldw r4, r4+0
	bne r3, r4, .LBB51_98
.LBB51_75:
	addi r4, r0, 1
	blt r3, r4, .LBB51_79
.LBB51_76:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB51_77:
	add r5, r16, r4
	ldbu r5, r5+0
	add r6, r15, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB51_100
.LBB51_78:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB51_77
.LBB51_79:
	add r3, r0, r0
	jal r0, .LBB51_102
.LBB51_80:
	addi r15, sp, 1112
	addi r4, sp, 928
	addi r17, r0, 92
	add r3, r15, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 2047
	addi r16, r1, 177
	addi r4, sp, 1020
	add r3, r16, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r3, sp, 2047
	ldw r1, r3+185
	ldw r3, sp+1120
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
	ldw r1, r3+177
	ldw r3, sp+1112
	bne r1, r3, .LBB51_93
.LBB51_81:
	addi r3, r16, 4
	ldw r3, r3+0
	addi r4, r15, 4
	ldw r4, r4+0
	bne r3, r4, .LBB51_99
.LBB51_82:
	addi r4, r0, 1
	blt r3, r4, .LBB51_86
.LBB51_83:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB51_84:
	add r5, r16, r4
	ldbu r5, r5+0
	add r6, r15, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB51_115
.LBB51_85:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB51_84
.LBB51_86:
	add r3, r0, r0
	jal r0, .LBB51_117
.LBB51_87:
	addi r3, sp, 1944
	addi r4, sp, 1020
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1944, r0
	jal r0, .LBB51_105
.LBB51_88:
	stw sp+1948, r7
	add r3, r3, r15
	stw sp+1952, r3
	sne r3, r20, r4
	stw sp+1944, r3
	addi r1, r1, 11
.LBB51_89:
	add r4, r1, r7
	ldbu r4, r4+0
	bne r4, r0, .LBB51_37
.LBB51_90:
	add r3, r7, r0
	addi r7, r7, -1
	stw sp+1948, r7
	bgtu r3, r6, .LBB51_89
	jal r0, .LBB51_95
.LBB51_91:
	beq r1, r0, .LBB51_103
.LBB51_92:
	addi r3, sp, 1944
	addi r4, sp, 928
	jal r0, .LBB51_104
.LBB51_93:
	bne r1, r0, .LBB51_103
	jal r0, .LBB51_92
.LBB51_94:
	stw sp+1948, r7
	add r1, r3, r15
	stw sp+1952, r1
	sne r1, r20, r4
	stw sp+1944, r1
	bne r8, r0, .LBB51_37
.LBB51_95:
	stw sp+1944, r0
	bne r14, r19, .LBB51_105
	jal r0, .LBB51_114
.LBB51_96:
	sub r4, r0, r4
	addi r1, sp, 2047
	addi r3, r1, 177
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+185, r0
.LBB51_97:
	addi r3, sp, 1944
	addi r4, sp, 1112
	addi r1, sp, 2047
	addi r5, r1, 81
	addi r1, sp, 2047
	addi r6, r1, 177
	jal r31, mag_divmod
	addi r3, sp, 2047
	ldw r1, r3+81
	addi r4, sp, 2047
	ldw r3, r4+177
	sne r1, r1, r3
	ldw r3, sp+1948
	addi r4, r0, 0
	sgt r3, r3, r4
	and r1, r1, r3
	stw sp+1944, r1
	stw sp+1952, r16
	jal r0, .LBB51_105
.LBB51_98:
	slt r3, r3, r4
	jal r0, .LBB51_101
.LBB51_99:
	slt r3, r3, r4
	jal r0, .LBB51_116
.LBB51_100:
	sltu r3, r5, r6
.LBB51_101:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB51_102:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB51_92
.LBB51_103:
	addi r3, sp, 1944
	addi r4, sp, 1020
.LBB51_104:
	addi r5, r0, 92
	jal r31, memcpy
	beq r14, r19, .LBB51_114
.LBB51_105:
	addi r14, sp, 1112
	addi r4, sp, 1944
	addi r5, r0, 92
	add r3, r14, r0
	jal r31, memcpy
	slli r1, r11, 16
	srai r4, r1, 24
	add r3, r14, r0
	jal r31, dec_rescale
	ldw r1, sp+1116
	addi r3, r0, 1
	blt r1, r3, .LBB51_109
.LBB51_106:
	addi r4, r14, 11
.LBB51_107:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB51_110
.LBB51_108:
	addi r1, r5, -1
	stw sp+1116, r1
	bgtu r5, r3, .LBB51_107
.LBB51_109:
	andi r3, r11, 255
	bgt r1, r3, .LBB51_111
	jal r0, .LBB51_114
.LBB51_110:
	add r1, r5, r0
	andi r3, r11, 255
	ble r1, r3, .LBB51_114
.LBB51_111:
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
	ble r1, r13, .LBB51_114
.LBB51_112:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB51_113:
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
	bgt r1, r13, .LBB51_113
.LBB51_114:
	addi r5, sp, 1944
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r23, fp+-60
	ldw r22, fp+-56
	ldw r21, fp+-52
	ldw r20, fp+-48
	ldw r19, fp+-44
	ldw r18, fp+-40
	ldw r17, fp+-36
	ldw r16, fp+-32
	ldw r15, fp+-28
	ldw r14, fp+-24
	ldw r13, fp+-20
	ldw r12, fp+-16
	ldw r11, fp+-12
	addi sp, fp, -8
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 8
	jalr r0, r31, 0
.LBB51_115:
	sltu r3, r5, r6
.LBB51_116:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB51_117:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB51_92
	jal r0, .LBB51_103
.Lfunc_end51:
	.size	pli_dec, .Lfunc_end51-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI51_0,@object
.LJTI51_0:
	.word	.LBB51_70
	.word	.LBB51_71
	.word	.LBB51_48
	.word	.LBB51_63
	.word	.LBB51_38
	.word	.LBB51_73
	.word	.LBB51_80
	.word	.LBB51_69
	.word	.LBB51_87
	.word	.LBB51_28
	.word	.LBB51_28
	.word	.LBB51_28
	.word	.LBB51_46
	.size	.LJTI51_0, 52
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function dec_addsub
	.type	dec_addsub,@function
dec_addsub:                             # @dec_addsub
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
	ldw r12, sp+120
	ldw r13, sp+28
	beq r4, r0, .LBB52_2
.LBB52_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB52_2:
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
	bne r3, r5, .LBB52_13
.LBB52_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB52_25
.LBB52_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB52_5:
	add r13, r14, r0
	bge r14, r4, .LBB52_8
.LBB52_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB52_9
.LBB52_7:
	add r15, r0, r0
	jal r0, .LBB52_10
.LBB52_8:
	add r14, r0, r0
	bge r13, r1, .LBB52_7
.LBB52_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB52_10:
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
	bne r15, r0, .LBB52_12
.LBB52_11:
	bleu r13, lr, .LBB52_5
.LBB52_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB52_44
.LBB52_13:
	bne r4, r1, .LBB52_18
.LBB52_14:
	addi r6, r0, 1
	blt r4, r6, .LBB52_31
.LBB52_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB52_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB52_30
.LBB52_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB52_16
	jal r0, .LBB52_31
.LBB52_18:
	bge r4, r1, .LBB52_31
.LBB52_19:
	addi r3, r0, 1
	blt r1, r3, .LBB52_42
.LBB52_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB52_23
.LBB52_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB52_22:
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
	beq r1, r10, .LBB52_26
.LBB52_23:
	blt r10, r4, .LBB52_21
.LBB52_24:
	add r12, r0, r0
	jal r0, .LBB52_22
.LBB52_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB52_44
.LBB52_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB52_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB52_43
.LBB52_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB52_27
.LBB52_29:
	add r3, r5, r0
	jal r0, .LBB52_44
.LBB52_30:
	bltu r8, r9, .LBB52_19
.LBB52_31:
	addi r5, r0, 1
	blt r4, r5, .LBB52_41
.LBB52_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB52_35
.LBB52_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB52_34:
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
	beq r4, r10, .LBB52_37
.LBB52_35:
	blt r10, r1, .LBB52_33
.LBB52_36:
	add r12, r0, r0
	jal r0, .LBB52_34
.LBB52_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB52_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB52_44
.LBB52_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB52_38
.LBB52_40:
	add r1, r4, r0
	jal r0, .LBB52_44
.LBB52_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB52_44
.LBB52_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB52_44
.LBB52_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB52_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB52_48
.LBB52_45:
	addi r4, r11, 11
.LBB52_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB52_50
.LBB52_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB52_46
	jal r0, .LBB52_49
.LBB52_48:
	bne r1, r0, .LBB52_50
.LBB52_49:
	stw r11+0, r0
.LBB52_50:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end52:
	.size	dec_addsub, .Lfunc_end52-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB53_5
.LBB53_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB53_4
.LBB53_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB53_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB53_3
.LBB53_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB53_14
.LBB53_5:
	bge r1, r4, .LBB53_15
.LBB53_6:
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
	blt r5, r6, .LBB53_9
.LBB53_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB53_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB53_8
.LBB53_9:
	blt r1, r6, .LBB53_12
.LBB53_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB53_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB53_11
.LBB53_12:
	ldw r5, r3+4
	ble r5, r0, .LBB53_20
.LBB53_13:
	add r5, r5, r1
.LBB53_14:
	stw r3+4, r5
	jal r0, .LBB53_16
.LBB53_15:
	ldw r5, r3+4
.LBB53_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB53_21
.LBB53_17:
	addi r4, r3, 11
.LBB53_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB53_23
.LBB53_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB53_18
	jal r0, .LBB53_22
.LBB53_20:
	stw r3+8, r4
.LBB53_21:
	bne r5, r0, .LBB53_23
.LBB53_22:
	stw r3+0, r0
.LBB53_23:
	jalr r0, r31, 0
.Lfunc_end53:
	.size	dec_rescale, .Lfunc_end53-dec_rescale
                                        # -- End function
	.p2align	2                               # -- Begin function dec_pack
	.type	dec_pack,@function
dec_pack:                               # @dec_pack
# %bb.0:
	addi sp, sp, -100
	stw sp+0, lr
	stw sp+96, r11
	stw sp+92, r12
	stw sp+88, r13
	stw sp+84, r14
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
	jal r0, .LBB54_3
.LBB54_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB54_2:
	addi r7, sp, 4
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB54_5
.LBB54_3:
	blt r5, r3, .LBB54_1
.LBB54_4:
	add r6, r0, r0
	jal r0, .LBB54_2
.LBB54_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB54_7
.LBB54_6:
	addi r8, sp, 4
	add r8, r8, r7
	ldbu r9, r8+0
	ldbu r8, r8+1
	slli r8, r8, 4
	or  r8, r8, r9
	add r9, r12, r6
	stb r9+0, r8
	addi r7, r7, 2
	addi r8, r6, -1
	ble r6, r0, .LBB54_15
.LBB54_7:
	add r6, r8, r0
	bne r8, r3, .LBB54_6
.LBB54_8:
	beq r14, r0, .LBB54_13
.LBB54_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB54_10:
	beq r8, r0, .LBB54_12
.LBB54_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB54_10
.LBB54_12:
	sne r8, r9, r5
	jal r0, .LBB54_14
.LBB54_13:
	add r8, r0, r0
.LBB54_14:
	addi r9, r7, 1
	addi r10, sp, 4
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
	bgt r6, r0, .LBB54_7
.LBB54_15:
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jalr r0, r31, 0
.Lfunc_end54:
	.size	dec_pack, .Lfunc_end54-dec_pack
                                        # -- End function
	.globl	pli_dec_cmp                     # -- Begin function pli_dec_cmp
	.p2align	2
	.type	pli_dec_cmp,@function
pli_dec_cmp:                            # @pli_dec_cmp
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, fp
	addi fp, sp, 8
	srli sp, sp, 3
	slli sp, sp, 3
	addi sp, sp, -208
	stw fp+-12, r11
	stw fp+-16, r12
	stw fp+-20, r13
	stw fp+-24, r14
	andi r8, r4, 255
	srli r9, r8, 1
	slli r1, r4, 16
	srai r1, r1, 24
	stw sp+8, r1
	add r1, r3, r9
	ldbu r10, r1+0
	andi r7, r10, 15
	addi r1, r0, 13
	seq lr, r7, r1
	addi r4, r0, 11
	seq r7, r7, r4
	or  r7, lr, r7
	stw sp+0, r7
	addi r7, sp, 0
	srli r10, r10, 4
	stb sp+12, r10
	beq r9, r0, .LBB55_4
.LBB55_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB55_2:
	add r11, r9, r0
	addi r9, r9, -1
	add r12, r3, r11
	ldbu r12, r12+0
	andi r13, r12, 15
	add r14, r7, r10
	stb r14+13, r13
	srli r12, r12, 4
	stb r14+14, r12
	addi r10, r10, 2
	bgtu r11, lr, .LBB55_2
.LBB55_3:
	addi r3, r10, 1
	jal r0, .LBB55_5
.LBB55_4:
	addi r3, r0, 1
.LBB55_5:
	xor r9, r3, r8
	slt r3, r3, r8
	sub r3, r0, r3
	and r3, r9, r3
	xor r9, r8, r3
	addi r3, r7, 4
	stw r3+0, r9
	beq r8, r0, .LBB55_11
.LBB55_6:
	addi r8, r7, 12
	addi r10, r0, 9
	add lr, r9, r0
.LBB55_7:
	ldbu r11, r8+0
	sgtu r12, r11, r10
	sub r12, r0, r12
	and r12, r11, r12
	xor r11, r11, r12
	stb r8+0, r11
	addi lr, lr, -1
	addi r8, r8, 1
	bne lr, r0, .LBB55_7
.LBB55_8:
	addi r7, r7, 11
	addi r8, r0, 1
.LBB55_9:
	add r10, r9, r0
	add r9, r7, r9
	ldbu r9, r9+0
	bne r9, r0, .LBB55_12
.LBB55_10:
	addi r9, r10, -1
	stw r3+0, r9
	bgtu r10, r8, .LBB55_9
.LBB55_11:
	stw sp+0, r0
.LBB55_12:
	andi r3, r6, 255
	srli r7, r3, 1
	slli r6, r6, 16
	srai r6, r6, 24
	stw sp+104, r6
	add r6, r5, r7
	ldbu r6, r6+0
	andi r8, r6, 15
	seq r1, r8, r1
	seq r4, r8, r4
	or  r1, r1, r4
	stw sp+96, r1
	addi r1, sp, 96
	srli r4, r6, 4
	stb sp+108, r4
	beq r7, r0, .LBB55_16
.LBB55_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB55_14:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r4, r8
	ldbu r9, r9+0
	andi r10, r9, 15
	add lr, r1, r5
	stb lr+13, r10
	srli r9, r9, 4
	stb lr+14, r9
	addi r5, r5, 2
	bgtu r8, r6, .LBB55_14
.LBB55_15:
	addi r4, r5, 1
	jal r0, .LBB55_17
.LBB55_16:
	addi r4, r0, 1
.LBB55_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r5, r3, r4
	addi r4, r1, 4
	stw r4+0, r5
	beq r3, r0, .LBB55_23
.LBB55_18:
	addi r3, r1, 12
	addi r6, r0, 9
	add r7, r5, r0
.LBB55_19:
	ldbu r8, r3+0
	sgtu r9, r8, r6
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r3+0, r8
	addi r7, r7, -1
	addi r3, r3, 1
	bne r7, r0, .LBB55_19
.LBB55_20:
	addi r1, r1, 11
	addi r3, r0, 1
.LBB55_21:
	add r6, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB55_24
.LBB55_22:
	addi r5, r6, -1
	stw r4+0, r5
	bgtu r6, r3, .LBB55_21
.LBB55_23:
	stw sp+96, r0
.LBB55_24:
	ldw r1, sp+8
	ldw r3, sp+104
	xor r4, r1, r3
	sgt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r13, r3, r1
	addi r11, sp, 0
	add r3, r11, r0
	add r4, r13, r0
	jal r31, dec_rescale
	addi r12, sp, 96
	add r3, r12, r0
	add r4, r13, r0
	jal r31, dec_rescale
	ldw r1, sp+0
	ldw r3, sp+96
	bne r1, r3, .LBB55_31
.LBB55_25:
	addi r3, r11, 4
	ldw r3, r3+0
	addi r4, r12, 4
	ldw r4, r4+0
	bne r3, r4, .LBB55_32
.LBB55_26:
	addi r4, r0, 1
	blt r3, r4, .LBB55_30
.LBB55_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB55_28:
	add r5, r11, r4
	ldbu r5, r5+0
	add r6, r12, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB55_33
.LBB55_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB55_28
.LBB55_30:
	add r3, r0, r0
	jal r0, .LBB55_35
.LBB55_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB55_36
.LBB55_32:
	slt r3, r3, r4
	jal r0, .LBB55_34
.LBB55_33:
	sltu r3, r5, r6
.LBB55_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB55_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB55_36:
	ldw r14, fp+-24
	ldw r13, fp+-20
	ldw r12, fp+-16
	ldw r11, fp+-12
	addi sp, fp, -8
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end55:
	.size	pli_dec_cmp, .Lfunc_end55-pli_dec_cmp
                                        # -- End function
	.globl	pli_dec2int                     # -- Begin function pli_dec2int
	.p2align	2
	.type	pli_dec2int,@function
pli_dec2int:                            # @pli_dec2int
# %bb.0:
	addi sp, sp, -96
	stw sp+0, lr
	andi r1, r4, 255
	srli r5, r1, 1
	slli r4, r4, 16
	srai r4, r4, 24
	stw sp+12, r4
	add r4, r3, r5
	ldbu r6, r4+0
	andi r4, r6, 15
	addi r7, r0, 13
	seq r7, r4, r7
	addi r8, r0, 11
	seq r4, r4, r8
	or  r4, r7, r4
	stw sp+4, r4
	addi r4, sp, 4
	srli r6, r6, 4
	stb sp+16, r6
	beq r5, r0, .LBB56_4
.LBB56_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB56_2:
	add r8, r5, r0
	addi r5, r5, -1
	add r9, r3, r8
	ldbu r9, r9+0
	andi r10, r9, 15
	addi lr, sp, 4
	add lr, lr, r6
	stb lr+13, r10
	srli r9, r9, 4
	stb lr+14, r9
	addi r6, r6, 2
	bgtu r8, r7, .LBB56_2
.LBB56_3:
	addi r3, r6, 1
	jal r0, .LBB56_5
.LBB56_4:
	addi r3, r0, 1
.LBB56_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+8, r3
	beq r1, r0, .LBB56_11
.LBB56_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB56_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB56_7
.LBB56_8:
	addi r1, sp, 4
	addi r1, r1, 11
	addi r4, r0, 1
.LBB56_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB56_12
.LBB56_10:
	addi r3, r5, -1
	stw sp+8, r3
	bgtu r5, r4, .LBB56_9
.LBB56_11:
	stw sp+4, r0
.LBB56_12:
	addi r3, sp, 4
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+8
	addi r1, r0, 1
	blt r3, r1, .LBB56_15
.LBB56_13:
	addi r4, sp, 4
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB56_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB56_14
	jal r0, .LBB56_16
.LBB56_15:
	add r4, r0, r0
.LBB56_16:
	ldw r1, sp+4
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end56:
	.size	pli_dec2int, .Lfunc_end56-pli_dec2int
                                        # -- End function
	.globl	pli_int2dec                     # -- Begin function pli_int2dec
	.p2align	2
	.type	pli_int2dec,@function
pli_int2dec:                            # @pli_int2dec
# %bb.0:
	addi sp, sp, -120
	stw sp+0, lr
	stw sp+116, r11
	stw sp+112, r12
	stw sp+108, r13
	stw sp+104, r14
	stw sp+100, r15
	stw sp+96, r16
	srli r1, r5, 31
	stw sp+4, r1
	stw sp+8, r0
	beq r5, r0, .LBB57_3
.LBB57_1:
	srai r1, r5, 31
	xor r5, r5, r1
	sub r6, r5, r1
	addi r1, sp, 4
	addi r1, r1, 12
	lui r8, 838861
	addi r5, r8, -819
	addi r7, r0, -4
	addi r8, r8, -820
	addi r9, r0, 9
	addi r10, r0, 0
	add lr, r0, r0
.LBB57_2:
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
	ldw r14, sp+8
	addi r15, r14, 1
	stw sp+8, r15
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
	bne r13, r0, .LBB57_2
.LBB57_3:
	stw sp+12, r0
	addi r5, sp, 4
	jal r31, dec_pack
	ldw r16, sp+96
	ldw r15, sp+100
	ldw r14, sp+104
	ldw r13, sp+108
	ldw r12, sp+112
	ldw r11, sp+116
	ldw lr, sp+0
	addi sp, sp, 120
	jalr r0, r31, 0
.Lfunc_end57:
	.size	pli_int2dec, .Lfunc_end57-pli_int2dec
                                        # -- End function
	.globl	pli_bin2dec                     # -- Begin function pli_bin2dec
	.p2align	2
	.type	pli_bin2dec,@function
pli_bin2dec:                            # @pli_bin2dec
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
	add r14, r6, r0
	add r13, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r3, sp, 36
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	srai r1, r13, 31
	xor r3, r13, r1
	sub r1, r3, r1
	addi r7, r0, -1
	ble r14, r7, .LBB58_13
.LBB58_1:
	addi r3, r0, 31
	sgtu r3, r14, r3
	sub r3, r0, r3
	beq r14, r0, .LBB58_6
.LBB58_2:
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
	addi r8, sp, 4
	addi r9, r0, 10
	add r10, r14, r0
	add lr, r1, r0
	add r15, r0, r0
.LBB58_3:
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
	bne r10, r0, .LBB58_3
.LBB58_4:
	addi r4, sp, 36
	addi r4, r4, 12
	addi r5, sp, 4
	addi r5, r5, -1
	addi r6, r0, 1
	add r7, r14, r0
.LBB58_5:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r5, r8
	ldbu r9, r9+0
	ldw r10, sp+40
	addi lr, r10, 1
	stw sp+40, lr
	add r10, r4, r10
	stb r10+0, r9
	bgtu r8, r6, .LBB58_5
.LBB58_6:
	srl r1, r1, r14
	and r3, r1, r3
	xor r1, r1, r3
	beq r1, r0, .LBB58_9
.LBB58_7:
	addi r3, sp, 36
	addi r3, r3, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB58_8:
	add r7, r1, r0
	mulhu r1, r1, r4
	srli r1, r1, 3
	mul r8, r1, r5
	sub r8, r7, r8
	ldw r9, sp+40
	addi r10, r9, 1
	stw sp+40, r10
	add r9, r3, r9
	stb r9+0, r8
	bgtu r7, r6, .LBB58_8
.LBB58_9:
	stw sp+44, r14
	srli r1, r13, 31
	stw sp+36, r1
	ldw r3, sp+40
	addi r1, r0, 1
	blt r3, r1, .LBB58_20
.LBB58_10:
	addi r4, sp, 36
	addi r4, r4, 11
.LBB58_11:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB58_22
.LBB58_12:
	addi r3, r5, -1
	stw sp+40, r3
	bgtu r5, r1, .LBB58_11
	jal r0, .LBB58_21
.LBB58_13:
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
	beq r4, r0, .LBB58_16
.LBB58_14:
	addi r4, sp, 36
	addi r4, r4, 12
	lui r7, 838861
	addi r5, r7, -819
	addi r6, r0, -4
	addi r7, r7, -820
	addi r8, r0, 9
	addi r9, r0, 0
.LBB58_15:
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
	ldw r15, sp+40
	addi r16, r15, 1
	stw sp+40, r16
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
	bne r14, r0, .LBB58_15
.LBB58_16:
	stw sp+44, r0
	srli r1, r13, 31
	stw sp+36, r1
	ldw r3, sp+40
	addi r1, r0, 1
	blt r3, r1, .LBB58_20
.LBB58_17:
	addi r4, sp, 36
	addi r4, r4, 11
.LBB58_18:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB58_22
.LBB58_19:
	addi r3, r5, -1
	stw sp+40, r3
	bgtu r5, r1, .LBB58_18
	jal r0, .LBB58_21
.LBB58_20:
	bne r3, r0, .LBB58_22
.LBB58_21:
	stw sp+36, r0
.LBB58_22:
	addi r5, sp, 36
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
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
	.size	pli_bin2dec, .Lfunc_end58-pli_bin2dec
                                        # -- End function
	.globl	pli_dec2bin                     # -- Begin function pli_dec2bin
	.p2align	2
	.type	pli_dec2bin,@function
pli_dec2bin:                            # @pli_dec2bin
# %bb.0:
	addi sp, sp, -116
	stw sp+0, lr
	stw sp+112, r11
	stw sp+108, r12
	stw sp+104, r13
	stw sp+100, r14
	stw sp+96, r15
	add r11, r5, r0
	andi r5, r4, 255
	srli r6, r5, 1
	slli r1, r4, 16
	srai r1, r1, 24
	stw sp+12, r1
	add r4, r3, r6
	ldbu r7, r4+0
	andi r4, r7, 15
	addi r8, r0, 13
	seq r8, r4, r8
	addi r9, r0, 11
	seq r4, r4, r9
	or  r4, r8, r4
	stw sp+4, r4
	addi r4, sp, 4
	srli r7, r7, 4
	stb sp+16, r7
	beq r6, r0, .LBB59_4
.LBB59_1:
	addi r3, r3, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB59_2:
	add r9, r6, r0
	addi r6, r6, -1
	add r10, r3, r9
	ldbu r10, r10+0
	andi lr, r10, 15
	addi r12, sp, 4
	add r12, r12, r7
	stb r12+13, lr
	srli r10, r10, 4
	stb r12+14, r10
	addi r7, r7, 2
	bgtu r9, r8, .LBB59_2
.LBB59_3:
	addi r3, r7, 1
	jal r0, .LBB59_5
.LBB59_4:
	addi r3, r0, 1
.LBB59_5:
	xor r6, r3, r5
	slt r3, r3, r5
	sub r3, r0, r3
	and r3, r6, r3
	xor r3, r5, r3
	stw sp+8, r3
	beq r5, r0, .LBB59_11
.LBB59_6:
	addi r4, r4, 12
	addi r5, r0, 9
	add r6, r3, r0
.LBB59_7:
	ldbu r7, r4+0
	sgtu r8, r7, r5
	sub r8, r0, r8
	and r8, r7, r8
	xor r7, r7, r8
	stb r4+0, r7
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB59_7
.LBB59_8:
	addi r4, sp, 4
	addi r4, r4, 11
	addi r5, r0, 1
.LBB59_9:
	add r6, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB59_21
.LBB59_10:
	addi r3, r6, -1
	stw sp+8, r3
	bgtu r6, r5, .LBB59_9
.LBB59_11:
	stw sp+4, r0
	addi r4, r0, -1
	ble r1, r4, .LBB59_22
.LBB59_12:
	ble r3, r1, .LBB59_23
.LBB59_13:
	addi r4, sp, 4
	addi r6, r4, 11
	addi r7, r0, 10
	add r8, r3, r0
	add r5, r0, r0
	add r4, r0, r0
.LBB59_14:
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
	bgt r9, r1, .LBB59_14
.LBB59_15:
	addi r10, r0, 1
	blt r1, r10, .LBB59_24
.LBB59_16:
	addi r6, sp, 4
	addi lr, r6, 11
	addi r12, r0, 1
	addi r13, r0, 10
	add r6, r12, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r0, .LBB59_19
.LBB59_17:
	add r1, lr, r14
	ldbu r1, r1+0
.LBB59_18:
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
	bleu r14, r12, .LBB59_25
.LBB59_19:
	add r14, r1, r0
	ble r1, r3, .LBB59_17
.LBB59_20:
	add r1, r0, r0
	jal r0, .LBB59_18
.LBB59_21:
	add r3, r6, r0
	addi r4, r0, -1
	bgt r1, r4, .LBB59_12
.LBB59_22:
	addi r3, sp, 4
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+8
	ldw r1, sp+12
	bgt r3, r1, .LBB59_13
.LBB59_23:
	add r5, r0, r0
	add r4, r0, r0
	addi r10, r0, 1
	bge r1, r10, .LBB59_16
.LBB59_24:
	add r8, r0, r0
	add r9, r0, r0
	add r6, r10, r0
	add r7, r0, r0
.LBB59_25:
	blt r11, r10, .LBB59_28
.LBB59_26:
	add r1, r11, r0
.LBB59_27:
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
	bne r1, r0, .LBB59_27
.LBB59_28:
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
	ldw r3, sp+4
	addi r4, r0, 0
	seq r3, r3, r4
	sub r4, r0, r1
	xor r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r4, r1
	ldw r15, sp+96
	ldw r14, sp+100
	ldw r13, sp+104
	ldw r12, sp+108
	ldw r11, sp+112
	ldw lr, sp+0
	addi sp, sp, 116
	jalr r0, r31, 0
.Lfunc_end59:
	.size	pli_dec2bin, .Lfunc_end59-pli_dec2bin
                                        # -- End function
	.globl	pli_dec2char                    # -- Begin function pli_dec2char
	.p2align	2
	.type	pli_dec2char,@function
pli_dec2char:                           # @pli_dec2char
# %bb.0:
	addi sp, sp, -108
	stw sp+0, lr
	stw sp+104, r11
	stw sp+100, r12
	stw sp+96, r13
	add r12, r3, r0
	slli r1, r5, 16
	srai r11, r1, 24
	andi r13, r5, 255
	srli r3, r13, 1
	stw sp+12, r11
	add r1, r4, r3
	ldbu r5, r1+0
	andi r1, r5, 15
	addi r6, r0, 13
	seq r6, r1, r6
	addi r7, r0, 11
	seq r1, r1, r7
	or  r1, r6, r1
	stw sp+4, r1
	addi r1, sp, 4
	srli r5, r5, 4
	stb sp+16, r5
	beq r3, r0, .LBB60_4
.LBB60_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB60_2:
	add r7, r3, r0
	addi r3, r3, -1
	add r8, r4, r7
	ldbu r8, r8+0
	andi r9, r8, 15
	addi r10, sp, 4
	add r10, r10, r5
	stb r10+13, r9
	srli r8, r8, 4
	stb r10+14, r8
	addi r5, r5, 2
	bgtu r7, r6, .LBB60_2
.LBB60_3:
	addi r3, r5, 1
	jal r0, .LBB60_5
.LBB60_4:
	addi r3, r0, 1
.LBB60_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+8, r3
	beq r13, r0, .LBB60_11
.LBB60_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB60_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB60_7
.LBB60_8:
	addi r1, sp, 4
	addi r1, r1, 11
	addi r4, r0, 1
.LBB60_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB60_12
.LBB60_10:
	addi r3, r5, -1
	stw sp+8, r3
	bgtu r5, r4, .LBB60_9
.LBB60_11:
	stw sp+4, r0
.LBB60_12:
	addi r3, sp, 4
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+8
	addi r4, r0, 1
	blt r5, r4, .LBB60_15
.LBB60_13:
	addi r1, sp, 4
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB60_14:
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
	bgtu r8, r4, .LBB60_14
	jal r0, .LBB60_16
.LBB60_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB60_16:
	ldw r4, sp+4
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
	ldw r13, sp+96
	ldw r12, sp+100
	ldw r11, sp+104
	ldw lr, sp+0
	addi sp, sp, 108
	jal r0, fix_chars
.Lfunc_end60:
	.size	pli_dec2char, .Lfunc_end60-pli_dec2char
                                        # -- End function
	.globl	pli_put_dec                     # -- Begin function pli_put_dec
	.p2align	2
	.type	pli_put_dec,@function
pli_put_dec:                            # @pli_put_dec
# %bb.0:
	addi sp, sp, -60
	stw sp+0, lr
	stw sp+56, r11
	stw sp+52, r12
	add r11, r3, r0
	addi r12, sp, 4
	add r3, r12, r0
	jal r31, pli_dec2char
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+52
	ldw r11, sp+56
	ldw lr, sp+0
	addi sp, sp, 60
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_put_dec, .Lfunc_end61-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI62_0,@object
.LCPI62_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI62_0, 8
	.type	.LCPI62_1,@object
.LCPI62_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI62_1, 8
	.type	.LCPI62_2,@object
.LCPI62_2:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI62_2, 8
	.text
	.globl	pli_dec2dbl
	.p2align	2
	.type	pli_dec2dbl,@function
pli_dec2dbl:                            # @pli_dec2dbl
# %bb.0:
	addi sp, sp, -208
	stw sp+0, lr
	stw sp+204, r11
	stw sp+200, r12
	stw sp+196, r14
	stw sp+192, r15
	andi r5, r4, 255
	srli r7, r5, 1
	slli r1, r4, 16
	srai r1, r1, 24
	stw sp+108, r1
	add r4, r3, r7
	ldbu r8, r4+0
	andi r4, r8, 15
	addi r6, r0, 13
	seq r6, r4, r6
	addi r9, r0, 11
	seq r4, r4, r9
	or  r4, r6, r4
	stw sp+100, r4
	addi r6, sp, 100
	srli r8, r8, 4
	stb sp+112, r8
	beq r7, r0, .LBB62_4
.LBB62_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB62_2:
	add r10, r7, r0
	addi r7, r7, -1
	add lr, r3, r10
	ldbu lr, lr+0
	andi r11, lr, 15
	addi r12, sp, 100
	add r12, r12, r8
	stb r12+13, r11
	srli lr, lr, 4
	stb r12+14, lr
	addi r8, r8, 2
	bgtu r10, r9, .LBB62_2
.LBB62_3:
	addi r3, r8, 1
	jal r0, .LBB62_5
.LBB62_4:
	addi r3, r0, 1
.LBB62_5:
	xor r7, r3, r5
	slt r3, r3, r5
	sub r3, r0, r3
	and r3, r7, r3
	xor r3, r5, r3
	stw sp+104, r3
	beq r5, r0, .LBB62_11
.LBB62_6:
	addi r5, r6, 12
	addi r6, r0, 9
	add r7, r3, r0
.LBB62_7:
	ldbu r8, r5+0
	sgtu r9, r8, r6
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r5+0, r8
	addi r7, r7, -1
	addi r5, r5, 1
	bne r7, r0, .LBB62_7
.LBB62_8:
	addi r5, sp, 100
	addi r5, r5, 11
	addi r6, r0, 1
.LBB62_9:
	add r7, r3, r0
	add r3, r5, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB62_12
.LBB62_10:
	addi r3, r7, -1
	stw sp+104, r3
	bgtu r7, r6, .LBB62_9
.LBB62_11:
	stw sp+100, r0
	addi r12, r0, 1
	addi r4, r0, 15
	ble r3, r4, .LBB62_13
	jal r0, .LBB62_22
.LBB62_12:
	xori r12, r4, 1
	add r3, r7, r0
	addi r4, r0, 15
	bgt r3, r4, .LBB62_22
.LBB62_13:
	addi r4, r1, 22
	addi r5, r0, 44
	bgtu r4, r5, .LBB62_22
.LBB62_14:
	lui r6, %hi(.LCPI62_0)
	addi r6, r6, %lo(.LCPI62_0)
	ldw r5, r6+4
	ldw r4, r6+0
	addi r7, r0, 1
	lui r6, %hi(.LCPI62_1)
	addi r6, r6, %lo(.LCPI62_1)
	blt r3, r7, .LBB62_17
.LBB62_15:
	addi r8, sp, 100
	addi r8, r8, 11
	ldw r11, r6+4
	ldw r10, r6+0
.LBB62_16:
	add r9, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r10
	add lr, r8, r9
	ldbu lr, lr+0
	fcvt.d.wu r14, lr
	fadd.d r4, r4, r14
	bgtu r9, r7, .LBB62_16
.LBB62_17:
	lui r3, %hi(.LCPI62_2)
	addi r3, r3, %lo(.LCPI62_2)
	ldw r9, r3+4
	ldw r8, r3+0
	beq r1, r0, .LBB62_21
.LBB62_18:
	srai r3, r1, 31
	xor r7, r1, r3
	sub r3, r7, r3
	ldw r11, r6+4
	ldw r10, r6+0
.LBB62_19:
	fmul.d r8, r8, r10
	addi r3, r3, -1
	bne r3, r0, .LBB62_19
.LBB62_20:
	addi r3, r0, -1
	ble r1, r3, .LBB62_29
.LBB62_21:
	fdiv.d r4, r4, r8
	jal r0, .LBB62_28
.LBB62_22:
	addi r5, r0, 1
	addi r4, sp, 4
	blt r3, r5, .LBB62_26
.LBB62_23:
	addi r5, sp, 100
	addi r5, r5, 11
	add r6, r3, r0
.LBB62_24:
	addi r7, r6, -1
	add r6, r5, r6
	ldbu r6, r6+0
	addi r6, r6, 48
	stb r4+0, r6
	addi r4, r4, 1
	add r6, r7, r0
	bne r7, r0, .LBB62_24
.LBB62_25:
	add r5, r3, r0
	jal r0, .LBB62_27
.LBB62_26:
	addi r3, r0, 48
	stb sp+4, r3
.LBB62_27:
	addi r11, sp, 4
	add r3, r11, r5
	addi r4, r0, 96
	sub r4, r4, r5
	sub r6, r0, r1
	lui r5, %hi(.L.str.12)
	addi r5, r5, %lo(.L.str.12)
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	add r4, r1, r0
	add r5, r2, r0
.LBB62_28:
	fneg.d r6, r4
	xor r1, r5, r7
	sub r3, r0, r12
	and r1, r1, r3
	xor r2, r7, r1
	xor r1, r4, r6
	and r1, r1, r3
	xor r1, r6, r1
	ldw r15, sp+192
	ldw r14, sp+196
	ldw r12, sp+200
	ldw r11, sp+204
	ldw lr, sp+0
	addi sp, sp, 208
	jalr r0, r31, 0
.LBB62_29:
	fmul.d r4, r4, r8
	jal r0, .LBB62_28
.Lfunc_end62:
	.size	pli_dec2dbl, .Lfunc_end62-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI63_0,@object
.LCPI63_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI63_0, 8
	.text
	.globl	pli_dbl2dec
	.p2align	2
	.type	pli_dbl2dec,@function
pli_dbl2dec:                            # @pli_dbl2dec
# %bb.0:
	addi sp, sp, -188
	stw sp+0, lr
	stw sp+184, r11
	stw sp+180, r12
	stw sp+176, r13
	stw sp+172, r14
	stw sp+168, r15
	stw sp+164, r16
	stw sp+160, r17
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
	lui r1, %hi(.LCPI63_0)
	addi r1, r1, %lo(.LCPI63_0)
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
	lui r5, %hi(.L.str.13)
	addi r5, r5, %lo(.L.str.13)
	addi r13, sp, 96
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	add r3, r13, r0
	jal r31, strlen
	stw sp+8, r0
	stw sp+4, r17
	stw sp+12, r16
	addi r4, r0, 2
	addi r3, sp, 4
	blt r1, r4, .LBB63_11
.LBB63_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	add r3, r0, r0
.LBB63_2:
	addi r7, sp, 96
	add r7, r7, r4
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r8, r7, 255
	bgtu r8, r6, .LBB63_4
.LBB63_3:
	addi r8, r3, 1
	stw sp+8, r8
	add r3, r5, r3
	stb r3+0, r7
	ldw r3, sp+8
.LBB63_4:
	blt r4, r1, .LBB63_6
.LBB63_5:
	addi r4, r4, -1
	addi r7, r0, 80
	blt r3, r7, .LBB63_2
.LBB63_6:
	blt r3, r1, .LBB63_10
.LBB63_7:
	addi r4, sp, 4
	addi r4, r4, 11
.LBB63_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB63_12
.LBB63_9:
	addi r3, r5, -1
	stw sp+8, r3
	bgtu r5, r1, .LBB63_8
	jal r0, .LBB63_11
.LBB63_10:
	bne r3, r0, .LBB63_12
.LBB63_11:
	stw sp+4, r0
.LBB63_12:
	addi r5, sp, 4
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r17, sp+160
	ldw r16, sp+164
	ldw r15, sp+168
	ldw r14, sp+172
	ldw r13, sp+176
	ldw r12, sp+180
	ldw r11, sp+184
	ldw lr, sp+0
	addi sp, sp, 188
	jalr r0, r31, 0
.Lfunc_end63:
	.size	pli_dbl2dec, .Lfunc_end63-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI64_0,@object
.LCPI64_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI64_0, 8
	.text
	.globl	pli_flt2char
	.p2align	2
	.type	pli_flt2char,@function
pli_flt2char:                           # @pli_flt2char
# %bb.0:
	addi sp, sp, -136
	stw sp+0, lr
	stw sp+132, r11
	stw sp+128, r12
	stw sp+124, r13
	stw sp+120, r14
	stw sp+116, r15
	stw sp+112, r16
	stw sp+108, r17
	stw sp+104, r18
	stw sp+100, r19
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
	lui r1, %hi(.LCPI64_0)
	addi r1, r1, %lo(.LCPI64_0)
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
	lui r5, %hi(.L.str.14)
	addi r5, r5, %lo(.L.str.14)
	addi r13, sp, 36
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r13, r0
	jal r31, strchr
	add r13, r1, r0
	beq r1, r0, .LBB64_2
.LBB64_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB64_3
.LBB64_2:
	add r1, r0, r0
.LBB64_3:
	xori r3, r19, 17
	addi r4, sp, 36
	bgeu r4, r13, .LBB64_9
.LBB64_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB64_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB64_7
.LBB64_6:
	addi r9, r7, 1
	addi r10, sp, 4
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB64_7:
	bgeu r4, r13, .LBB64_9
.LBB64_8:
	addi r4, r4, 1
	blt r7, r6, .LBB64_5
.LBB64_9:
	addi r4, sp, 4
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB64_18
.LBB64_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB64_11:
	addi r7, sp, 4
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB64_17
.LBB64_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB64_11
.LBB64_13:
	addi r4, r0, 2
	blt r12, r4, .LBB64_16
.LBB64_14:
	add r4, r3, r0
.LBB64_15:
	addi r5, sp, 4
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB64_15
.LBB64_16:
	addi r4, r0, 49
	stb sp+4, r4
	addi r1, r1, 1
	jal r0, .LBB64_18
.LBB64_17:
	addi r5, r8, 1
	addi r6, sp, 4
	add r4, r6, r4
	stb r4+-1, r5
.LBB64_18:
	flt.d r5, r14, r16
	feq.d r4, r14, r16
	sub r4, r0, r4
	and r4, r1, r4
	xor r4, r1, r4
	sub r1, r0, r5
	andi r1, r1, 13
	addi r1, r1, 32
	stb r11+0, r1
	ldbu r1, sp+4
	stb r11+1, r1
	addi r1, r0, 2
	blt r12, r1, .LBB64_21
.LBB64_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 4
	addi r6, r6, 1
.LBB64_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB64_20
.LBB64_21:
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
	bltu r3, r4, .LBB64_23
.LBB64_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB64_24
.LBB64_23:
	add r1, r5, r0
.LBB64_24:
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
	ldw r19, sp+100
	ldw r18, sp+104
	ldw r17, sp+108
	ldw r16, sp+112
	ldw r15, sp+116
	ldw r14, sp+120
	ldw r13, sp+124
	ldw r12, sp+128
	ldw r11, sp+132
	ldw lr, sp+0
	addi sp, sp, 136
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_flt2char, .Lfunc_end64-pli_flt2char
                                        # -- End function
	.globl	pli_put_flt                     # -- Begin function pli_put_flt
	.p2align	2
	.type	pli_put_flt,@function
pli_put_flt:                            # @pli_put_flt
# %bb.0:
	addi sp, sp, -60
	stw sp+0, lr
	stw sp+56, r11
	stw sp+52, r12
	add r11, r3, r0
	addi r12, sp, 4
	add r3, r12, r0
	jal r31, pli_flt2char
	add r3, r11, r0
	add r4, r12, r0
	add r5, r1, r0
	jal r31, put_item
	ldw r12, sp+52
	ldw r11, sp+56
	ldw lr, sp+0
	addi sp, sp, 60
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_put_flt, .Lfunc_end65-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_cmath
	.type	.LCPI66_0,@object
.LCPI66_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI66_0, 8
	.type	.LCPI66_1,@object
.LCPI66_1:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI66_1, 8
	.type	.LCPI66_2,@object
.LCPI66_2:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI66_2, 8
	.text
	.globl	pli_cmath
	.p2align	2
	.type	pli_cmath,@function
pli_cmath:                              # @pli_cmath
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
	add r11, r4, r0
	ldw r17, r4+4
	ldw r16, r4+0
	ldw r15, r4+12
	ldw r14, r4+8
	addi r1, r0, 22
	bgtu r3, r1, .LBB66_31
.LBB66_1:
	add r9, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI66_0)
	addi r3, r3, %lo(.LJTI66_0)
	add r1, r3, r1
	ldw r1, r1+0
	add r18, r14, r0
	add r19, r15, r0
	add r12, r16, r0
	add r13, r17, r0
	jalr r0, r1, 0
.LBB66_2:
	add r3, r16, r0
	add r4, r17, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, hypot
	add r20, r1, r0
	add r21, r2, r0
	lui r1, %hi(.LCPI66_0)
	addi r1, r1, %lo(.LCPI66_0)
	ldw r19, r1+4
	ldw r18, r1+0
	feq.d r1, r20, r18
	add r12, r18, r0
	add r13, r19, r0
	bne r1, r0, .LBB66_41
.LBB66_3:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r4, r20, r4
	lui r1, %hi(.LCPI66_2)
	addi r1, r1, %lo(.LCPI66_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, sqrt
	add r12, r1, r0
	add r13, r2, r0
	fle.d r1, r18, r16
	xori r1, r1, 1
	beq r1, r0, .LBB66_44
.LBB66_4:
	add r3, r14, r0
	add r4, r15, r0
	jal r31, fabs
	add r4, r1, r0
	add r5, r2, r0
	fadd.d r6, r12, r12
	fdiv.d r4, r4, r6
	flt.d r1, r14, r18
	fneg.d r6, r12
	xor r3, r7, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r19, r13, r3
	xor r3, r6, r12
	and r1, r3, r1
	xor r18, r12, r1
	add r12, r4, r0
	add r13, r5, r0
	jal r0, .LBB66_41
.LBB66_5:
	addi r7, sp, 12
	addi r8, sp, 4
	add r3, r16, r0
	add r4, r17, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, cx_atanh
	ldw r13, sp+16
	ldw r12, sp+12
	ldw r19, sp+8
	ldw r18, sp+4
	jal r0, .LBB66_41
.LBB66_6:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cos
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r12, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fneg.d r16, r4
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r18, r4, r16
	jal r0, .LBB66_41
.LBB66_7:
	ldw r5, r11+20
	ldw r4, r11+16
	fcvt.l.d r4, r4
	lui r1, %hi(.LCPI66_0)
	addi r1, r1, %lo(.LCPI66_0)
	ldw r19, r1+4
	ldw r18, r1+0
	feq.d r1, r16, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_32
.LBB66_8:
	feq.d r1, r14, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_32
.LBB66_9:
	addi r1, r0, 0
	sne r3, r4, r1
	sgt r6, r5, r1
	xor r3, r3, r6
	seq r1, r5, r1
	and r1, r3, r1
	xor r1, r6, r1
	bne r1, r0, .LBB66_18
.LBB66_10:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r4, r0, 1555
	jal r0, .LBB66_17
.LBB66_11:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sin
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r18, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cos
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sinh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r20, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cos
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r22, r12, r4
	add r3, r16, r0
	add r4, r17, r0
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
	jal r0, .LBB66_29
.LBB66_12:
	ldw r21, r11+20
	ldw r20, r11+16
	ldw r13, r11+28
	ldw r12, r11+24
	lui r1, %hi(.LCPI66_0)
	addi r1, r1, %lo(.LCPI66_0)
	ldw r19, r1+4
	ldw r18, r1+0
	feq.d r1, r16, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_37
.LBB66_13:
	feq.d r1, r14, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_37
.LBB66_14:
	flt.d r1, r18, r20
	xori r1, r1, 1
	bne r1, r0, .LBB66_16
.LBB66_15:
	feq.d r1, r12, r18
	bne r1, r0, .LBB66_18
.LBB66_16:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r4, r0, 1557
.LBB66_17:
	add r5, r9, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB66_18:
	add r12, r18, r0
	add r13, r19, r0
	jal r0, .LBB66_41
.LBB66_19:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sin
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cosh
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r12, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cos
	add r16, r1, r0
	add r17, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sinh
	jal r0, .LBB66_40
.LBB66_20:
	lui r1, %hi(.LCPI66_0)
	addi r1, r1, %lo(.LCPI66_0)
	ldw r19, r1+4
	ldw r18, r1+0
	feq.d r1, r16, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_25
.LBB66_21:
	feq.d r1, r14, r18
	xori r1, r1, 1
	bne r1, r0, .LBB66_25
.LBB66_22:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r4, r0, 1505
	add r5, r9, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB66_25
.LBB66_23:
	lui r20, %hi(on_st)
	addi r21, r0, 52
.LBB66_24:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r20+%lo(on_st)
	ldw r3, r13+%lo(on_n)
	mul r3, r3, r21
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB66_24
.LBB66_25:
	feq.d r20, r14, r18
	add r3, r16, r0
	add r4, r17, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, hypot
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	xor r1, r19, r15
	sub r3, r0, r20
	and r1, r1, r3
	xor r4, r15, r1
	xor r1, r18, r14
	and r1, r1, r3
	xor r3, r14, r1
	add r5, r16, r0
	add r6, r17, r0
	jal r31, atan2
	add r18, r1, r0
	add r19, r2, r0
	jal r0, .LBB66_41
.LBB66_26:
	fneg.d r4, r14
	addi r7, sp, 12
	addi r8, sp, 4
	add r3, r4, r0
	add r4, r5, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, cx_atanh
	ldw r13, sp+8
	ldw r12, sp+4
	ldw r5, sp+16
	ldw r4, sp+12
	fneg.d r18, r4
	jal r0, .LBB66_41
.LBB66_27:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sinh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r12, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cosh
	jal r0, .LBB66_39
.LBB66_28:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sinh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r18, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cosh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r20, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cosh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r22, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sinh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r12, r4
.LBB66_29:
	fmul.d r6, r22, r22
	fmul.d r8, r4, r4
	fadd.d r6, r6, r8
	fmul.d r8, r18, r22
	fmul.d r12, r20, r4
	fadd.d r8, r8, r12
	fdiv.d r12, r8, r6
	fmul.d r8, r20, r22
	fmul.d r4, r18, r4
	fsub.d r4, r8, r4
	fdiv.d r18, r4, r6
	jal r0, .LBB66_41
.LBB66_30:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, cosh
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r12, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, sinh
	jal r0, .LBB66_39
.LBB66_31:
	add r18, r14, r0
	add r19, r15, r0
	add r12, r16, r0
	add r13, r17, r0
	jal r0, .LBB66_41
.LBB66_32:
	or  r1, r4, r5
	lui r3, %hi(.LCPI66_1)
	addi r3, r3, %lo(.LCPI66_1)
	ldw r13, r3+4
	ldw r12, r3+0
	beq r1, r0, .LBB66_41
.LBB66_33:
	srai r3, r5, 31
	xor r6, r4, r3
	sltu r1, r6, r3
	xor r7, r5, r3
	sub r7, r7, r3
	sub r1, r7, r1
	sub r3, r6, r3
	add r6, r18, r0
	add r7, r19, r0
	jal r0, .LBB66_35
.LBB66_34:
	fmul.d r8, r16, r16
	fmul.d r20, r14, r14
	fsub.d r8, r8, r20
	fadd.d r16, r16, r16
	fmul.d r14, r14, r16
	srli r3, r3, 1
	slli r10, r1, 31
	or  r3, r3, r10
	srli r1, r1, 1
	or  r10, r3, r1
	add r16, r8, r0
	add r17, r9, r0
	beq r10, r0, .LBB66_42
.LBB66_35:
	andi r8, r3, 1
	beq r8, r0, .LBB66_34
.LBB66_36:
	fmul.d r8, r16, r12
	fmul.d r20, r14, r6
	fsub.d r8, r8, r20
	fmul.d r12, r14, r12
	fmul.d r6, r16, r6
	fadd.d r6, r6, r12
	add r12, r8, r0
	add r13, r9, r0
	jal r0, .LBB66_34
.LBB66_37:
	feq.d r24, r14, r18
	add r3, r16, r0
	add r4, r17, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, hypot
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	add r22, r1, r0
	add r23, r2, r0
	xor r1, r19, r15
	sub r3, r0, r24
	and r1, r1, r3
	xor r4, r15, r1
	xor r1, r18, r14
	and r1, r1, r3
	xor r3, r14, r1
	add r5, r16, r0
	add r6, r17, r0
	jal r31, atan2
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r6, r20, r22
	fmul.d r8, r12, r4
	fsub.d r16, r6, r8
	fmul.d r4, r20, r4
	fmul.d r6, r12, r22
	fadd.d r14, r6, r4
.LBB66_38:
	add r3, r16, r0
	add r4, r17, r0
	jal r31, exp
	add r12, r1, r0
	add r13, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, cos
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r12, r12, r4
	add r3, r16, r0
	add r4, r17, r0
	jal r31, exp
.LBB66_39:
	add r16, r1, r0
	add r17, r2, r0
	add r3, r14, r0
	add r4, r15, r0
	jal r31, sin
.LBB66_40:
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r18, r16, r4
.LBB66_41:
	stw r11+4, r13
	stw r11+0, r12
	stw r11+12, r19
	stw r11+8, r18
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
.LBB66_42:
	addi r1, r0, -1
	ble r5, r1, .LBB66_45
.LBB66_43:
	add r18, r6, r0
	add r19, r7, r0
	jal r0, .LBB66_41
.LBB66_44:
	fadd.d r4, r12, r12
	fdiv.d r18, r14, r4
	jal r0, .LBB66_41
.LBB66_45:
	fmul.d r4, r12, r12
	fmul.d r8, r6, r6
	fadd.d r4, r4, r8
	fmul.d r8, r6, r18
	fadd.d r8, r12, r8
	fdiv.d r8, r8, r4
	fmul.d r12, r12, r18
	fsub.d r6, r12, r6
	fdiv.d r18, r6, r4
	add r12, r8, r0
	add r13, r9, r0
	jal r0, .LBB66_41
.Lfunc_end66:
	.size	pli_cmath, .Lfunc_end66-pli_cmath
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI66_0,@object
.LJTI66_0:
	.word	.LBB66_2
	.word	.LBB66_38
	.word	.LBB66_20
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_19
	.word	.LBB66_6
	.word	.LBB66_11
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_26
	.word	.LBB66_27
	.word	.LBB66_30
	.word	.LBB66_28
	.word	.LBB66_5
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_41
	.word	.LBB66_12
	.word	.LBB66_7
	.size	.LJTI66_0, 92
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function cx_atanh
	.type	.LCPI67_0,@object
.LCPI67_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI67_0, 8
	.type	.LCPI67_1,@object
.LCPI67_1:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI67_1, 8
	.type	.LCPI67_2,@object
.LCPI67_2:
	.quad	0xbff0000000000000              # double -1
	.size	.LCPI67_2, 8
	.type	.LCPI67_3,@object
.LCPI67_3:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI67_3, 8
	.text
	.p2align	2
	.type	cx_atanh,@function
cx_atanh:                               # @cx_atanh
# %bb.0:
	addi sp, sp, -56
	stw sp+0, lr
	stw sp+52, r11
	stw sp+48, r12
	stw sp+44, r13
	stw sp+40, r14
	stw sp+36, r15
	stw sp+32, r16
	stw sp+28, r17
	stw sp+24, r18
	stw sp+20, r19
	stw sp+16, r20
	stw sp+12, r21
	stw sp+8, r22
	stw sp+4, r23
	add r11, r8, r0
	add r12, r7, r0
	add r17, r6, r0
	add r16, r5, r0
	add r19, r4, r0
	add r18, r3, r0
	lui r1, %hi(.LCPI67_0)
	addi r1, r1, %lo(.LCPI67_0)
	ldw r15, r1+4
	ldw r14, r1+0
	feq.d r1, r16, r14
	xori r1, r1, 1
	lui r20, %hi(.LCPI67_1)
	addi r20, r20, %lo(.LCPI67_1)
	bne r1, r0, .LBB67_6
.LBB67_1:
	ldw r5, r20+4
	ldw r4, r20+0
	feq.d r1, r18, r4
	bne r1, r0, .LBB67_3
.LBB67_2:
	lui r1, %hi(.LCPI67_2)
	addi r1, r1, %lo(.LCPI67_2)
	ldw r5, r1+4
	ldw r4, r1+0
	feq.d r1, r18, r4
	xori r1, r1, 1
	bne r1, r0, .LBB67_6
.LBB67_3:
	lui r7, %hi(.L.str.146)
	addi r7, r7, %lo(.L.str.146)
	addi r3, r0, 8
	addi r4, r0, 1559
	add r5, r9, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	lui r21, %hi(on_n)
	ldw r1, r21+%lo(on_n)
	ble r1, r13, .LBB67_6
.LBB67_4:
	lui r22, %hi(on_st)
	addi r23, r0, 52
.LBB67_5:
	addi r3, r1, -1
	stw r21+%lo(on_n), r3
	ldw r3, r22+%lo(on_st)
	mul r1, r1, r23
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r22+%lo(on_st)
	ldw r3, r21+%lo(on_n)
	mul r3, r3, r23
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r21+%lo(on_n)
	bgt r1, r13, .LBB67_5
.LBB67_6:
	ldw r5, r20+4
	ldw r4, r20+0
	fadd.d r6, r18, r4
	fsub.d r4, r4, r18
	fmul.d r8, r4, r4
	fmul.d r18, r16, r16
	fadd.d r8, r8, r18
	fmul.d r20, r6, r4
	fsub.d r18, r20, r18
	fdiv.d r18, r18, r8
	fmul.d r4, r16, r4
	fmul.d r6, r16, r6
	fadd.d r4, r4, r6
	fdiv.d r16, r4, r8
	add r3, r18, r0
	add r4, r19, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, hypot
	add r3, r1, r0
	add r4, r2, r0
	jal r31, log
	stw r12+4, r2
	stw r12+0, r1
	feq.d r1, r16, r14
	xor r3, r15, r17
	sub r1, r0, r1
	and r3, r3, r1
	xor r4, r17, r3
	xor r3, r14, r16
	and r1, r3, r1
	xor r3, r16, r1
	add r5, r18, r0
	add r6, r19, r0
	jal r31, atan2
	stw r11+4, r2
	stw r11+0, r1
	ldw r5, r12+4
	ldw r4, r12+0
	lui r1, %hi(.LCPI67_3)
	addi r1, r1, %lo(.LCPI67_3)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	stw r12+4, r5
	stw r12+0, r4
	ldw r5, r11+4
	ldw r4, r11+0
	fmul.d r4, r4, r6
	stw r11+4, r5
	stw r11+0, r4
	ldw r23, sp+4
	ldw r22, sp+8
	ldw r21, sp+12
	ldw r20, sp+16
	ldw r19, sp+20
	ldw r18, sp+24
	ldw r17, sp+28
	ldw r16, sp+32
	ldw r15, sp+36
	ldw r14, sp+40
	ldw r13, sp+44
	ldw r12, sp+48
	ldw r11, sp+52
	ldw lr, sp+0
	addi sp, sp, 56
	jalr r0, r31, 0
.Lfunc_end67:
	.size	cx_atanh, .Lfunc_end67-cx_atanh
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI68_0,@object
.LCPI68_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI68_0, 8
	.type	.LCPI68_1,@object
.LCPI68_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI68_1, 8
	.type	.LCPI68_2,@object
.LCPI68_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI68_2, 8
	.type	.LCPI68_3,@object
.LCPI68_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI68_3, 8
	.type	.LCPI68_4,@object
.LCPI68_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI68_4, 8
	.type	.LCPI68_5,@object
.LCPI68_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI68_5, 8
	.text
	.globl	pli_math
	.p2align	2
	.type	pli_math,@function
pli_math:                               # @pli_math
# %bb.0:
	addi sp, sp, -100
	stw sp+0, lr
	stw sp+96, r11
	stw sp+92, r12
	stw sp+88, r13
	stw sp+84, r14
	stw sp+80, r15
	stw sp+76, r16
	stw sp+72, r17
	lui r1, %hi(.LCPI68_0)
	addi r1, r1, %lo(.LCPI68_0)
	ldw r15, r1+4
	ldw r14, r1+0
	addi r1, r0, 35
	bgtu r3, r1, .LBB68_82
.LBB68_1:
	add r17, r8, r0
	add r16, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI68_0)
	addi r3, r3, %lo(.LJTI68_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB68_2:
	flt.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_4
.LBB68_3:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_4:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, sqrt
.LBB68_5:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB68_68
.LBB68_6:
	add r11, r4, r0
	flt.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_8
.LBB68_7:
	lui r7, %hi(.L.str.27)
	addi r7, r7, %lo(.L.str.27)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_8:
	feq.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_11
.LBB68_9:
	flt.d r1, r16, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_11
.LBB68_10:
	lui r7, %hi(.L.str.28)
	addi r7, r7, %lo(.L.str.28)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_11:
	feq.d r1, r12, r14
	bne r1, r0, .LBB68_82
	jal r0, .LBB68_23
.LBB68_12:
	flt.d r1, r12, r14
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r15, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r14, r12, r1
	jal r0, .LBB68_82
.LBB68_13:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, erf
.LBB68_14:
	feq.d r1, r16, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_16
.LBB68_15:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB68_16:
	fdiv.d r4, r12, r16
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r16, r4
	fsub.d r14, r12, r4
	jal r0, .LBB68_82
.LBB68_17:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, cosh
.LBB68_18:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, sinh
.LBB68_19:
	feq.d r11, r12, r14
	xori r1, r11, 1
	bne r1, r0, .LBB68_22
.LBB68_20:
	flt.d r1, r16, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_22
.LBB68_21:
	lui r7, %hi(.L.str.28)
	addi r7, r7, %lo(.L.str.28)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_22:
	bne r11, r0, .LBB68_82
.LBB68_23:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r16, r0
	add r6, r17, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, pow
.LBB68_24:
	feq.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_27
.LBB68_25:
	feq.d r1, r16, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_27
.LBB68_26:
	lui r7, %hi(.L.str.25)
	addi r7, r7, %lo(.L.str.25)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_27:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r16, r0
	add r6, r17, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, atan2
.LBB68_28:
	flt.d r1, r16, r12
	jal r0, .LBB68_54
.LBB68_29:
	feq.d r1, r12, r14
	bne r1, r0, .LBB68_82
.LBB68_30:
	addi r5, sp, 8
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+8
	fcvt.d.w r14, r1
	jal r0, .LBB68_82
.LBB68_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB68_62
.LBB68_32:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB68_58
.LBB68_33:
	fle.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_35
.LBB68_34:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_35:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI68_5)
	addi r1, r1, %lo(.LCPI68_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r14, r12, r4
	jal r0, .LBB68_82
.LBB68_36:
	fle.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_38
.LBB68_37:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_38:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, log10
.LBB68_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI68_3)
	addi r1, r1, %lo(.LCPI68_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB68_41
.LBB68_40:
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_41:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, acos
.LBB68_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI68_3)
	addi r1, r1, %lo(.LCPI68_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB68_44
.LBB68_43:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_44:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, asin
.LBB68_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI68_3)
	addi r1, r1, %lo(.LCPI68_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB68_47
.LBB68_46:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_47:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI68_4)
	addi r1, r1, %lo(.LCPI68_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r14, r4, r6
	jal r0, .LBB68_82
.LBB68_48:
	fle.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_50
.LBB68_49:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_50:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, log
.LBB68_51:
	lui r1, %hi(.LCPI68_2)
	addi r1, r1, %lo(.LCPI68_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI68_1)
	addi r1, r1, %lo(.LCPI68_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB68_56
.LBB68_52:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, exp
.LBB68_53:
	flt.d r1, r12, r16
.LBB68_54:
	xor r3, r13, r17
	sub r1, r0, r1
	and r3, r3, r1
	xor r15, r17, r3
	xor r3, r12, r16
	and r1, r3, r1
	xor r14, r16, r1
	jal r0, .LBB68_82
.LBB68_55:
	add r3, r12, r0
	add r4, r13, r0
.LBB68_56:
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, sin
.LBB68_57:
	lui r1, %hi(.LCPI68_2)
	addi r1, r1, %lo(.LCPI68_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI68_1)
	addi r1, r1, %lo(.LCPI68_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB68_58:
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, tan
.LBB68_59:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, erfc
.LBB68_60:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, atan
.LBB68_61:
	lui r1, %hi(.LCPI68_2)
	addi r1, r1, %lo(.LCPI68_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI68_1)
	addi r1, r1, %lo(.LCPI68_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB68_62:
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, cos
.LBB68_63:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, tanh
.LBB68_64:
	feq.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_67
.LBB68_65:
	feq.d r1, r16, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_67
.LBB68_66:
	lui r7, %hi(.L.str.26)
	addi r7, r7, %lo(.L.str.26)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB68_67:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, atan2
.LBB68_68:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI68_1)
	addi r1, r1, %lo(.LCPI68_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI68_2)
	addi r1, r1, %lo(.LCPI68_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r14, r4, r6
	jal r0, .LBB68_82
.LBB68_69:
	fcvt.w.d r16, r16
	addi r1, r0, -1
	ble r16, r1, .LBB68_76
.LBB68_70:
	addi r1, r0, 1
	sgtu r1, r16, r1
	sub r1, r0, r1
	xori r3, r16, 1
	and r1, r3, r1
	xori r3, r1, 1
	xori r1, r1, 16
	addi r4, r0, 17
	sltu r3, r3, r4
	sub r3, r0, r3
	and r1, r1, r3
	xori r1, r1, 17
	addi r6, r1, -1
	lui r5, %hi(.L.str.29)
	addi r5, r5, %lo(.L.str.29)
	addi r11, sp, 8
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	jal r0, .LBB68_81
.LBB68_71:
	flt.d r1, r12, r14
	xori r1, r1, 1
	bne r1, r0, .LBB68_73
.LBB68_72:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, ceil
.LBB68_73:
	add r3, r12, r0
	add r4, r13, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jal r0, floor
.LBB68_74:
	feq.d r1, r12, r14
	bne r1, r0, .LBB68_82
.LBB68_75:
	addi r5, sp, 8
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r16
	jal r0, .LBB68_80
.LBB68_76:
	feq.d r1, r12, r14
	bne r1, r0, .LBB68_83
.LBB68_77:
	addi r1, r0, -52
	bltu r16, r1, .LBB68_83
.LBB68_78:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, __fpclassify
	addi r3, r0, 2
	add r14, r12, r0
	add r15, r13, r0
	blt r1, r3, .LBB68_82
.LBB68_79:
	sub r11, r0, r16
	addi r5, sp, 4
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	add r3, r1, r0
	add r4, r2, r0
	add r5, r11, r0
	jal r31, ldexp
	add r3, r1, r0
	add r4, r2, r0
	jal r31, round
	ldw r3, sp+4
	add r5, r3, r16
.LBB68_80:
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB68_81:
	add r14, r1, r0
	add r15, r2, r0
.LBB68_82:
	add r1, r14, r0
	add r2, r15, r0
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jalr r0, r31, 0
.LBB68_83:
	add r14, r12, r0
	add r15, r13, r0
	jal r0, .LBB68_82
.Lfunc_end68:
	.size	pli_math, .Lfunc_end68-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI68_0,@object
.LJTI68_0:
	.word	.LBB68_2
	.word	.LBB68_52
	.word	.LBB68_48
	.word	.LBB68_33
	.word	.LBB68_36
	.word	.LBB68_55
	.word	.LBB68_31
	.word	.LBB68_32
	.word	.LBB68_42
	.word	.LBB68_39
	.word	.LBB68_60
	.word	.LBB68_18
	.word	.LBB68_17
	.word	.LBB68_63
	.word	.LBB68_45
	.word	.LBB68_51
	.word	.LBB68_61
	.word	.LBB68_57
	.word	.LBB68_5
	.word	.LBB68_24
	.word	.LBB68_64
	.word	.LBB68_6
	.word	.LBB68_19
	.word	.LBB68_12
	.word	.LBB68_72
	.word	.LBB68_73
	.word	.LBB68_71
	.word	.LBB68_69
	.word	.LBB68_14
	.word	.LBB68_28
	.word	.LBB68_53
	.word	.LBB68_82
	.word	.LBB68_29
	.word	.LBB68_74
	.word	.LBB68_13
	.word	.LBB68_59
	.size	.LJTI68_0, 144
                                        # -- End function
	.text
	.globl	pli_char2dec                    # -- Begin function pli_char2dec
	.p2align	2
	.type	pli_char2dec,@function
pli_char2dec:                           # @pli_char2dec
# %bb.0:
	addi sp, sp, -116
	stw sp+0, lr
	stw sp+112, r11
	stw sp+108, r12
	add r8, r7, r0
	add r9, r6, r0
	add r1, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r5, sp, 16
	addi r6, sp, 8
	addi r7, sp, 4
	add r3, r1, r0
	add r4, r9, r0
	jal r31, char_num
	ldw r1, sp+4
	beq r1, r0, .LBB69_2
.LBB69_1:
	ldw r6, sp+12
	ldw r5, sp+8
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+108
	ldw r11, sp+112
	ldw lr, sp+0
	addi sp, sp, 116
	jal r0, pli_dbl2dec
.LBB69_2:
	addi r5, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+108
	ldw r11, sp+112
	ldw lr, sp+0
	addi sp, sp, 116
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_char2dec, .Lfunc_end69-pli_char2dec
                                        # -- End function
	.p2align	2                               # -- Begin function char_num
	.type	char_num,@function
char_num:                               # @char_num
# %bb.0:
	addi sp, sp, -180
	stw sp+0, lr
	stw sp+176, r11
	stw sp+172, r12
	stw sp+168, r13
	stw sp+164, r14
	stw sp+160, r15
	stw sp+156, r16
	stw sp+152, r17
	stw sp+148, r18
	stw sp+144, r19
	stw sp+140, r20
	stw sp+136, r21
	stw sp+132, r22
	stw sp+128, r23
	stw sp+124, r24
	stw sp+120, r25
	stw sp+116, r26
	add r14, r8, r0
	add r11, r7, r0
	add r12, r6, r0
	add r13, r5, r0
	add r18, r4, r0
	add r16, r3, r0
	stw sp+8, r3
	stw sp+4, r4
	jal r31, num_parse
	beq r1, r0, .LBB70_2
.LBB70_1:
	ldw r26, sp+116
	ldw r25, sp+120
	ldw r24, sp+124
	ldw r23, sp+128
	ldw r22, sp+132
	ldw r21, sp+136
	ldw r20, sp+140
	ldw r19, sp+144
	ldw r18, sp+148
	ldw r17, sp+152
	ldw r16, sp+156
	ldw r15, sp+160
	ldw r14, sp+164
	ldw r13, sp+168
	ldw r12, sp+172
	ldw r11, sp+176
	ldw lr, sp+0
	addi sp, sp, 180
	jalr r0, r31, 0
.LBB70_2:
	addi r19, r0, 1
	addi r20, r0, 32
	addi r21, r0, 73
	addi r22, r0, 45
	addi r23, r0, 101
	addi r24, r0, 43
	addi r25, r0, 105
	addi r15, r0, 612
	jal r0, .LBB70_4
.LBB70_3:
	addi r3, sp, 8
	addi r4, sp, 4
	add r5, r15, r0
	add r6, r14, r0
	jal r31, conv_retry
	ldw r16, sp+8
	ldw r18, sp+4
	add r3, r16, r0
	add r4, r18, r0
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, num_parse
	bne r1, r0, .LBB70_1
.LBB70_4:
	blt r18, r19, .LBB70_3
.LBB70_5:
	add r26, r0, r0
.LBB70_6:
	add r17, r16, r26
	ldbu r1, r17+0
	bne r1, r20, .LBB70_8
.LBB70_7:
	addi r26, r26, 1
	bne r18, r26, .LBB70_6
	jal r0, .LBB70_3
.LBB70_8:
	addi r4, r18, -1
	addi r3, r18, -3
.LBB70_9:
	add r1, r4, r0
	add r4, r16, r4
	ldbu r4, r4+0
	bne r4, r20, .LBB70_11
.LBB70_10:
	addi r4, r1, -1
	addi r3, r3, -1
	bgt r1, r26, .LBB70_9
	jal r0, .LBB70_3
.LBB70_11:
	beq r4, r21, .LBB70_13
.LBB70_12:
	bne r4, r25, .LBB70_3
.LBB70_13:
	addi r4, r1, -1
	add r18, r26, r0
	bgt r4, r26, .LBB70_16
	jal r0, .LBB70_19
.LBB70_14:
	ldbu r3, r3+0
	ori  r3, r3, 32
	bne r3, r23, .LBB70_23
.LBB70_15:
	addi r3, r4, -1
	ble r4, r26, .LBB70_18
.LBB70_16:
	add r4, r3, r0
	add r3, r16, r3
	ldbu r5, r3+1
	beq r5, r22, .LBB70_14
.LBB70_17:
	beq r5, r24, .LBB70_14
	jal r0, .LBB70_15
.LBB70_18:
	add r18, r26, r0
.LBB70_19:
	sub r4, r1, r18
	beq r4, r0, .LBB70_3
.LBB70_20:
	add r3, r16, r18
	addi r5, sp, 24
	addi r6, sp, 16
	addi r7, sp, 12
	jal r31, num_parse
	beq r1, r0, .LBB70_3
.LBB70_21:
	beq r18, r26, .LBB70_24
.LBB70_22:
	sub r4, r18, r26
	add r3, r17, r0
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, num_parse
	beq r1, r0, .LBB70_3
	jal r0, .LBB70_1
.LBB70_23:
	addi r18, r4, 1
	sub r4, r1, r18
	bne r4, r0, .LBB70_20
	jal r0, .LBB70_3
.LBB70_24:
	lui r3, %hi(.L.str.147)
	addi r3, r3, %lo(.L.str.147)
	addi r4, r0, 1
	add r5, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, num_parse
	jal r0, .LBB70_1
.Lfunc_end70:
	.size	char_num, .Lfunc_end70-char_num
                                        # -- End function
	.globl	pli_char2int                    # -- Begin function pli_char2int
	.p2align	2
	.type	pli_char2int,@function
pli_char2int:                           # @pli_char2int
# %bb.0:
	addi sp, sp, -204
	stw sp+0, lr
	stw sp+200, r11
	add r8, r5, r0
	addi r5, sp, 16
	addi r6, sp, 8
	addi r7, sp, 4
	jal r31, char_num
	ldw r1, sp+4
	beq r1, r0, .LBB71_2
.LBB71_1:
	ldw r5, sp+12
	ldw r4, sp+8
	fcvt.w.d r1, r4
	jal r0, .LBB71_7
.LBB71_2:
	addi r11, sp, 108
	addi r4, sp, 16
	addi r5, r0, 92
	add r3, r11, r0
	jal r31, memcpy
	add r3, r11, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+112
	addi r1, r0, 1
	blt r3, r1, .LBB71_5
.LBB71_3:
	addi r4, sp, 108
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB71_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB71_4
	jal r0, .LBB71_6
.LBB71_5:
	add r4, r0, r0
.LBB71_6:
	ldw r1, sp+108
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB71_7:
	ldw r11, sp+200
	ldw lr, sp+0
	addi sp, sp, 204
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_char2int, .Lfunc_end71-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI72_0,@object
.LCPI72_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI72_0, 8
	.type	.LCPI72_1,@object
.LCPI72_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI72_1, 8
	.text
	.globl	pli_char2dbl
	.p2align	2
	.type	pli_char2dbl,@function
pli_char2dbl:                           # @pli_char2dbl
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	add r8, r5, r0
	addi r5, sp, 16
	addi r6, sp, 8
	addi r7, sp, 4
	jal r31, char_num
	ldw r1, sp+4
	beq r1, r0, .LBB72_2
.LBB72_1:
	ldw r7, sp+12
	ldw r6, sp+8
	jal r0, .LBB72_9
.LBB72_2:
	ldw r3, sp+20
	lui r1, %hi(.LCPI72_0)
	addi r1, r1, %lo(.LCPI72_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB72_5
.LBB72_3:
	addi r6, sp, 16
	addi r6, r6, 11
	lui r7, %hi(.LCPI72_1)
	addi r7, r7, %lo(.LCPI72_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB72_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB72_4
.LBB72_5:
	ldw r3, sp+24
	blt r3, r1, .LBB72_8
.LBB72_6:
	lui r1, %hi(.LCPI72_1)
	addi r1, r1, %lo(.LCPI72_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB72_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB72_7
.LBB72_8:
	ldw r1, sp+16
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
.LBB72_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_char2dbl, .Lfunc_end72-pli_char2dbl
                                        # -- End function
	.globl	pli_bitop                       # -- Begin function pli_bitop
	.p2align	2
	.type	pli_bitop,@function
pli_bitop:                              # @pli_bitop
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
	xor r1, r6, r8
	sgt r9, r6, r8
	sub r9, r0, r9
	and r1, r1, r9
	xor r1, r8, r1
	addi r9, r0, 1
	blt r1, r9, .LBB73_12
.LBB73_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB73_4
.LBB73_2:
	or  r15, r16, r15
.LBB73_3:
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
	beq r1, r13, .LBB73_12
.LBB73_4:
	srli r14, r13, 3
	bge r13, r6, .LBB73_7
.LBB73_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB73_8
.LBB73_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB73_9
	jal r0, .LBB73_2
.LBB73_7:
	add r15, r0, r0
	blt r13, r8, .LBB73_6
.LBB73_8:
	add r16, r0, r0
	beq r3, r9, .LBB73_2
.LBB73_9:
	bne r3, r0, .LBB73_11
.LBB73_10:
	and r15, r16, r15
	jal r0, .LBB73_3
.LBB73_11:
	xor r15, r16, r15
	jal r0, .LBB73_3
.LBB73_12:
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
.Lfunc_end73:
	.size	pli_bitop, .Lfunc_end73-pli_bitop
                                        # -- End function
	.globl	pli_bitnot                      # -- Begin function pli_bitnot
	.p2align	2
	.type	pli_bitnot,@function
pli_bitnot:                             # @pli_bitnot
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	addi r1, r0, 1
	blt r5, r1, .LBB74_3
.LBB74_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB74_2:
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
	bne r5, r8, .LBB74_2
.LBB74_3:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end74:
	.size	pli_bitnot, .Lfunc_end74-pli_bitnot
                                        # -- End function
	.globl	pli_bitcat                      # -- Begin function pli_bitcat
	.p2align	2
	.type	pli_bitcat,@function
pli_bitcat:                             # @pli_bitcat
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
	blt r16, r4, .LBB75_3
.LBB75_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB75_2:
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
	bne r16, r6, .LBB75_2
.LBB75_3:
	blt r13, r4, .LBB75_6
.LBB75_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB75_5:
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
	bne r13, r5, .LBB75_5
.LBB75_6:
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
.Lfunc_end75:
	.size	pli_bitcat, .Lfunc_end75-pli_bitcat
                                        # -- End function
	.globl	pli_bitcmp                      # -- Begin function pli_bitcmp
	.p2align	2
	.type	pli_bitcmp,@function
pli_bitcmp:                             # @pli_bitcmp
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	xor r1, r4, r6
	sgt r7, r4, r6
	sub r7, r0, r7
	and r1, r1, r7
	xor r1, r6, r1
	addi r7, r0, 1
	blt r1, r7, .LBB76_9
.LBB76_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB76_4
.LBB76_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB76_8
.LBB76_3:
	addi r8, r8, 1
	beq r1, r8, .LBB76_9
.LBB76_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB76_6
.LBB76_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB76_2
	jal r0, .LBB76_7
.LBB76_6:
	add r9, r0, r0
	blt r8, r6, .LBB76_2
.LBB76_7:
	add r10, r0, r0
	beq r9, r10, .LBB76_3
.LBB76_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB76_10
.LBB76_9:
	add r1, r0, r0
.LBB76_10:
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end76:
	.size	pli_bitcmp, .Lfunc_end76-pli_bitcmp
                                        # -- End function
	.globl	pli_bitmove                     # -- Begin function pli_bitmove
	.p2align	2
	.type	pli_bitmove,@function
pli_bitmove:                            # @pli_bitmove
# %bb.0:
	addi sp, sp, -536
	stw sp+0, lr
	stw sp+532, r11
	stw sp+528, r12
	stw sp+524, r13
	stw sp+520, r14
	stw sp+516, r15
	add r11, r6, r0
	add r14, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	lui r1, 1
	addi r3, sp, 4
	addi r15, r0, 1
	bge r6, r1, .LBB77_2
.LBB77_1:
	bge r11, r15, .LBB77_3
	jal r0, .LBB77_5
.LBB77_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB77_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB77_4:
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
	bne r11, r6, .LBB77_4
.LBB77_5:
	blt r12, r15, .LBB77_11
.LBB77_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB77_9
.LBB77_7:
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
.LBB77_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB77_11
.LBB77_9:
	srli r7, r6, 3
	blt r6, r11, .LBB77_7
.LBB77_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB77_8
.LBB77_11:
	addi r1, sp, 4
	beq r3, r1, .LBB77_13
.LBB77_12:
	jal r31, free
.LBB77_13:
	ldw r15, sp+516
	ldw r14, sp+520
	ldw r13, sp+524
	ldw r12, sp+528
	ldw r11, sp+532
	ldw lr, sp+0
	addi sp, sp, 536
	jalr r0, r31, 0
.Lfunc_end77:
	.size	pli_bitmove, .Lfunc_end77-pli_bitmove
                                        # -- End function
	.globl	pli_bitsub                      # -- Begin function pli_bitsub
	.p2align	2
	.type	pli_bitsub,@function
pli_bitsub:                             # @pli_bitsub
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	addi r1, r0, 1
	blt r6, r1, .LBB78_3
.LBB78_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB78_2:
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
	bne r6, r9, .LBB78_2
.LBB78_3:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end78:
	.size	pli_bitsub, .Lfunc_end78-pli_bitsub
                                        # -- End function
	.globl	pli_bitput                      # -- Begin function pli_bitput
	.p2align	2
	.type	pli_bitput,@function
pli_bitput:                             # @pli_bitput
# %bb.0:
	addi sp, sp, -540
	stw sp+0, lr
	stw sp+536, r11
	stw sp+532, r12
	stw sp+528, r13
	stw sp+524, r14
	stw sp+520, r15
	stw sp+516, r16
	add r11, r7, r0
	add r15, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	add r14, r3, r0
	lui r1, 1
	addi r3, sp, 4
	addi r16, r0, 1
	bge r7, r1, .LBB79_2
.LBB79_1:
	addi r1, r0, 1
	bge r11, r1, .LBB79_3
	jal r0, .LBB79_5
.LBB79_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB79_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB79_4:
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
	bne r11, r6, .LBB79_4
.LBB79_5:
	blt r12, r16, .LBB79_10
.LBB79_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB79_8
.LBB79_7:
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
	beq r12, r6, .LBB79_10
.LBB79_8:
	add r7, r16, r0
	bge r6, r11, .LBB79_7
.LBB79_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB79_7
.LBB79_10:
	addi r1, sp, 4
	beq r3, r1, .LBB79_12
.LBB79_11:
	jal r31, free
.LBB79_12:
	ldw r16, sp+516
	ldw r15, sp+520
	ldw r14, sp+524
	ldw r13, sp+528
	ldw r12, sp+532
	ldw r11, sp+536
	ldw lr, sp+0
	addi sp, sp, 540
	jalr r0, r31, 0
.Lfunc_end79:
	.size	pli_bitput, .Lfunc_end79-pli_bitput
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB80_3
.LBB80_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB80_2:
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
	bne r4, r6, .LBB80_2
	jal r0, .LBB80_4
.LBB80_3:
	add r1, r0, r0
.LBB80_4:
	jalr r0, r31, 0
.Lfunc_end80:
	.size	pli_bit2int, .Lfunc_end80-pli_bit2int
                                        # -- End function
	.globl	pli_int2bit                     # -- Begin function pli_int2bit
	.p2align	2
	.type	pli_int2bit,@function
pli_int2bit:                            # @pli_int2bit
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	addi r1, r0, 1
	blt r5, r1, .LBB81_3
.LBB81_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB81_2:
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
	bgtu r5, r1, .LBB81_2
.LBB81_3:
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_int2bit, .Lfunc_end81-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB82_3
.LBB82_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB82_2:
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
	bne r5, r6, .LBB82_2
.LBB82_3:
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_bit2char, .Lfunc_end82-pli_bit2char
                                        # -- End function
	.globl	pli_char2bit                    # -- Begin function pli_char2bit
	.p2align	2
	.type	pli_char2bit,@function
pli_char2bit:                           # @pli_char2bit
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
	add r13, r6, r0
	add r11, r5, r0
	add r12, r3, r0
	stw sp+8, r4
	stw sp+4, r5
	addi r15, r0, 1
	addi r16, r0, 48
	lui r17, %hi(conv_pos)
	addi r14, r0, 615
	add r1, r5, r0
	blt r1, r15, .LBB83_4
.LBB83_1:
	ldw r4, sp+8
	add r3, r0, r0
.LBB83_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB83_5
.LBB83_3:
	addi r3, r3, 1
	bne r1, r3, .LBB83_2
	jal r0, .LBB83_7
.LBB83_4:
	add r3, r0, r0
.LBB83_5:
	beq r3, r1, .LBB83_7
.LBB83_6:
	stw r17+%lo(conv_pos), r3
	addi r3, sp, 8
	addi r4, sp, 4
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+4
	bge r1, r15, .LBB83_1
	jal r0, .LBB83_4
.LBB83_7:
	blt r11, r15, .LBB83_12
.LBB83_8:
	ldw r3, sp+8
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB83_10
.LBB83_9:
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
	beq r11, r7, .LBB83_12
.LBB83_10:
	add r8, r15, r0
	bge r7, r1, .LBB83_9
.LBB83_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB83_9
.LBB83_12:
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
.Lfunc_end83:
	.size	pli_char2bit, .Lfunc_end83-pli_char2bit
                                        # -- End function
	.p2align	2                               # -- Begin function conv_retry
	.type	conv_retry,@function
conv_retry:                             # @conv_retry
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
	add r15, r6, r0
	add r16, r4, r0
	add r13, r3, r0
	ldw r8, r3+0
	ldw r9, r4+0
	lui r7, %hi(.L.str.159)
	addi r7, r7, %lo(.L.str.159)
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
	beq r1, r0, .LBB84_13
.LBB84_1:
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
	bne r5, r1, .LBB84_4
.LBB84_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB84_8
.LBB84_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB84_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB84_6
.LBB84_5:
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
	bgt r1, r11, .LBB84_5
.LBB84_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB84_7:
	add r1, r12, r0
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
.LBB84_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.160)
	addi r7, r7, %lo(.L.str.160)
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
	ble r1, r12, .LBB84_10
.LBB84_9:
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
	bgt r1, r12, .LBB84_9
.LBB84_10:
	ble r1, r11, .LBB84_12
.LBB84_11:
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
	bgt r1, r11, .LBB84_11
.LBB84_12:
	add r12, r0, r0
	jal r0, .LBB84_7
.LBB84_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end84:
	.size	conv_retry, .Lfunc_end84-conv_retry
                                        # -- End function
	.globl	pli_put_bits                    # -- Begin function pli_put_bits
	.p2align	2
	.type	pli_put_bits,@function
pli_put_bits:                           # @pli_put_bits
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r12, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r3, r5, 4
	jal r31, malloc
	add r13, r1, r0
	addi r1, r0, 39
	stb r13+0, r1
	addi r3, r0, 1
	blt r12, r3, .LBB85_3
.LBB85_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB85_2:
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
	bne r12, r7, .LBB85_2
.LBB85_3:
	add r3, r13, r12
	stb r3+1, r1
	addi r1, r0, 66
	stb r3+2, r1
	addi r5, r12, 3
	add r3, r11, r0
	add r4, r13, r0
	jal r31, put_item
	add r3, r13, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, free
.Lfunc_end85:
	.size	pli_put_bits, .Lfunc_end85-pli_put_bits
                                        # -- End function
	.globl	pli_bitindex                    # -- Begin function pli_bitindex
	.p2align	2
	.type	pli_bitindex,@function
pli_bitindex:                           # @pli_bitindex
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	add r1, r0, r0
	addi r7, r0, 1
	blt r6, r7, .LBB86_9
.LBB86_1:
	bgt r6, r4, .LBB86_9
.LBB86_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB86_3:
	add r1, r0, r0
.LBB86_4:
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
	bne r9, r0, .LBB86_6
.LBB86_5:
	addi r1, r1, 1
	bne r6, r1, .LBB86_4
	jal r0, .LBB86_8
.LBB86_6:
	beq r6, r1, .LBB86_8
.LBB86_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB86_3
	jal r0, .LBB86_9
.LBB86_8:
	addi r1, r7, 1
.LBB86_9:
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end86:
	.size	pli_bitindex, .Lfunc_end86-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB87_4
.LBB87_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB87_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB87_5
.LBB87_3:
	addi r6, r6, 1
	bne r4, r6, .LBB87_2
.LBB87_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB87_5:
	jalr r0, r31, 0
.Lfunc_end87:
	.size	pli_every, .Lfunc_end87-pli_every
                                        # -- End function
	.globl	pli_bool                        # -- Begin function pli_bool
	.p2align	2
	.type	pli_bool,@function
pli_bool:                               # @pli_bool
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
	xor r1, r5, r7
	sgt r9, r5, r7
	sub r9, r0, r9
	and r1, r1, r9
	xor r1, r7, r1
	addi r9, r0, 1
	blt r1, r9, .LBB88_8
.LBB88_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB88_4
.LBB88_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB88_3:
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
	beq r1, r12, .LBB88_8
.LBB88_4:
	srli r13, r12, 3
	bge r12, r5, .LBB88_6
.LBB88_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB88_2
	jal r0, .LBB88_7
.LBB88_6:
	add r14, r0, r0
	blt r12, r7, .LBB88_2
.LBB88_7:
	andi r15, r12, 7
	jal r0, .LBB88_3
.LBB88_8:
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
.Lfunc_end88:
	.size	pli_bool, .Lfunc_end88-pli_bool
                                        # -- End function
	.globl	pli_cmove                       # -- Begin function pli_cmove
	.p2align	2
	.type	pli_cmove,@function
pli_cmove:                              # @pli_cmove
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
	blt r14, r1, .LBB89_2
.LBB89_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB89_2:
	bge r13, r11, .LBB89_4
.LBB89_3:
	add r3, r12, r14
	sub r5, r11, r14
	addi r4, r0, 32
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, memset
.LBB89_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end89:
	.size	pli_cmove, .Lfunc_end89-pli_cmove
                                        # -- End function
	.globl	pli_vmove                       # -- Begin function pli_vmove
	.p2align	2
	.type	pli_vmove,@function
pli_vmove:                              # @pli_vmove
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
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
	blt r1, r4, .LBB90_2
.LBB90_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB90_2:
	sth sp+4, r11
	addi r4, sp, 4
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end90:
	.size	pli_vmove, .Lfunc_end90-pli_vmove
                                        # -- End function
	.globl	pli_cat                         # -- Begin function pli_cat
	.p2align	2
	.type	pli_cat,@function
pli_cat:                                # @pli_cat
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	add r14, r3, r0
	addi r15, r0, 1
	blt r5, r15, .LBB91_2
.LBB91_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB91_2:
	blt r11, r15, .LBB91_4
.LBB91_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB91_4:
	add r1, r11, r12
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end91:
	.size	pli_cat, .Lfunc_end91-pli_cat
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
	blt r1, r7, .LBB92_8
.LBB92_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB92_2:
	add r9, r7, r0
	bge r8, r4, .LBB92_5
.LBB92_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB92_6
.LBB92_4:
	beq r9, r10, .LBB92_7
	jal r0, .LBB92_9
.LBB92_5:
	add r10, r7, r0
	bge r8, r6, .LBB92_4
.LBB92_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB92_9
.LBB92_7:
	addi r8, r8, 1
	bne r1, r8, .LBB92_2
.LBB92_8:
	add r1, r0, r0
	jal r0, .LBB92_10
.LBB92_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB92_10:
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_ccmp, .Lfunc_end92-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB93_9
.LBB93_1:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r13, r4, r0
	add r14, r3, r0
	addi r3, r0, 1
	blt r4, r3, .LBB93_8
.LBB93_2:
	add r11, r6, r0
	blt r6, r3, .LBB93_8
.LBB93_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB93_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB93_7
.LBB93_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB93_4
.LBB93_6:
	add r1, r0, r0
	jal r0, .LBB93_8
.LBB93_7:
	addi r1, r15, 1
.LBB93_8:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
.LBB93_9:
	jalr r0, r31, 0
.Lfunc_end93:
	.size	pli_index, .Lfunc_end93-pli_index
                                        # -- End function
	.globl	pli_index_from                  # -- Begin function pli_index_from
	.p2align	2
	.type	pli_index_from,@function
pli_index_from:                         # @pli_index_from
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r6, r0
	add r12, r5, r0
	addi r1, r0, 1
	sgt r5, r7, r1
	sub r5, r0, r5
	xori r6, r7, 1
	and r5, r6, r5
	xori r13, r5, 1
	bge r4, r13, .LBB94_3
.LBB94_1:
	add r1, r0, r0
.LBB94_2:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB94_3:
	blt r11, r1, .LBB94_1
.LBB94_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB94_2
.LBB94_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB94_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB94_8
.LBB94_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB94_6
	jal r0, .LBB94_1
.LBB94_8:
	add r1, r13, r16
	jal r0, .LBB94_2
.Lfunc_end94:
	.size	pli_index_from, .Lfunc_end94-pli_index_from
                                        # -- End function
	.globl	pli_verify                      # -- Begin function pli_verify
	.p2align	2
	.type	pli_verify,@function
pli_verify:                             # @pli_verify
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
	add r13, r5, r0
	addi r1, r0, 1
	sgt r1, r7, r1
	sub r1, r0, r1
	xori r5, r7, 1
	and r1, r5, r1
	xori r12, r1, 1
	bgt r12, r4, .LBB95_4
.LBB95_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB95_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB95_5
.LBB95_3:
	addi r12, r12, 1
	bne r16, r12, .LBB95_2
.LBB95_4:
	add r12, r0, r0
.LBB95_5:
	add r1, r12, r0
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
.Lfunc_end95:
	.size	pli_verify, .Lfunc_end95-pli_verify
                                        # -- End function
	.globl	pli_tally                       # -- Begin function pli_tally
	.p2align	2
	.type	pli_tally,@function
pli_tally:                              # @pli_tally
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
	add r12, r0, r0
	addi r1, r0, 1
	blt r4, r1, .LBB96_5
.LBB96_1:
	add r11, r6, r0
	blt r6, r1, .LBB96_5
.LBB96_2:
	add r14, r4, r0
	bgt r11, r4, .LBB96_5
.LBB96_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB96_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB96_4
.LBB96_5:
	add r1, r12, r0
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
.Lfunc_end96:
	.size	pli_tally, .Lfunc_end96-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB97_10
.LBB97_1:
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
	add r11, r9, r0
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r16, r4, r0
	add r17, r3, r0
	addi r19, r0, 32
	jal r0, .LBB97_3
.LBB97_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB97_9
.LBB97_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB97_7
.LBB97_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB97_2
.LBB97_5:
	sub r1, r1, r12
	blt r1, r0, .LBB97_2
.LBB97_6:
	add r18, r19, r0
	bge r1, r13, .LBB97_2
	jal r0, .LBB97_8
.LBB97_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB97_2
.LBB97_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB97_2
.LBB97_9:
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
.LBB97_10:
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_translate, .Lfunc_end97-pli_translate
                                        # -- End function
	.globl	pli_copy                        # -- Begin function pli_copy
	.p2align	2
	.type	pli_copy,@function
pli_copy:                               # @pli_copy
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r6, r0
	add r12, r5, r0
	addi r1, r0, -1
	ble r6, r1, .LBB98_4
.LBB98_1:
	beq r11, r0, .LBB98_7
.LBB98_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB98_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB98_3
	jal r0, .LBB98_7
.LBB98_4:
	lui r1, %hi(.L.str.30)
	addi r1, r1, %lo(.L.str.30)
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
	ble r1, r13, .LBB98_7
.LBB98_5:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB98_6:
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
	bgt r1, r13, .LBB98_6
.LBB98_7:
	mul r1, r11, r12
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end98:
	.size	pli_copy, .Lfunc_end98-pli_copy
                                        # -- End function
	.globl	pli_bitrep                      # -- Begin function pli_bitrep
	.p2align	2
	.type	pli_bitrep,@function
pli_bitrep:                             # @pli_bitrep
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	addi r1, r0, 1
	blt r6, r1, .LBB99_6
.LBB99_1:
	blt r5, r1, .LBB99_6
.LBB99_2:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
	add r10, r0, r0
.LBB99_3:
	add lr, r0, r0
.LBB99_4:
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
	bne r5, lr, .LBB99_4
.LBB99_5:
	addi r10, r10, 1
	add r9, r9, lr
	bne r10, r6, .LBB99_3
.LBB99_6:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end99:
	.size	pli_bitrep, .Lfunc_end99-pli_bitrep
                                        # -- End function
	.globl	pli_reverse                     # -- Begin function pli_reverse
	.p2align	2
	.type	pli_reverse,@function
pli_reverse:                            # @pli_reverse
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	addi r3, r5, 1
	jal r31, malloc
	add r5, r12, r0
	add r12, r1, r0
	addi r1, r0, 1
	blt r5, r1, .LBB100_3
.LBB100_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB100_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB100_2
.LBB100_3:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, memcpy
	add r3, r12, r0
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jal r0, free
.Lfunc_end100:
	.size	pli_reverse, .Lfunc_end100-pli_reverse
                                        # -- End function
	.globl	pli_trim                        # -- Begin function pli_trim
	.p2align	2
	.type	pli_trim,@function
pli_trim:                               # @pli_trim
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
	add r14, r9, r0
	add r15, r8, r0
	add r12, r5, r0
	add r13, r4, r0
	add r11, r3, r0
	addi r1, r0, 1
	blt r5, r1, .LBB101_6
.LBB101_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB101_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB101_5
.LBB101_3:
	addi r18, r18, 1
	bne r12, r18, .LBB101_2
.LBB101_4:
	add r18, r12, r0
.LBB101_5:
	bgt r12, r18, .LBB101_7
	jal r0, .LBB101_10
.LBB101_6:
	add r18, r0, r0
	ble r12, r18, .LBB101_10
.LBB101_7:
	addi r16, r13, -1
.LBB101_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB101_10
.LBB101_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB101_8
.LBB101_10:
	add r4, r13, r18
	sub r12, r12, r18
	add r3, r11, r0
	add r5, r12, r0
	jal r31, memmove
	add r1, r12, r0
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
.Lfunc_end101:
	.size	pli_trim, .Lfunc_end101-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB102_2
.LBB102_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB102_2:
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_fill, .Lfunc_end102-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB103_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB103_1
.LBB103_2:
	jalr r0, r31, 0
.Lfunc_end103:
	.size	pli_collate, .Lfunc_end103-pli_collate
                                        # -- End function
	.globl	pli_datetime                    # -- Begin function pli_datetime
	.p2align	2
	.type	pli_datetime,@function
pli_datetime:                           # @pli_datetime
# %bb.0:
	addi sp, sp, -64
	stw sp+0, lr
	stw sp+60, r11
	stw sp+56, r12
	add r12, r4, r0
	add r11, r3, r0
	addi r3, sp, 44
	add r4, r0, r0
	jal r31, gettimeofday
	ldw r1, sp+44
	ldw r3, sp+48
	stw sp+40, r3
	stw sp+36, r1
	addi r3, sp, 36
	jal r31, localtime
	ldw r3, r1+20
	addi r6, r3, 1900
	ldw r3, r1+16
	addi r7, r3, 1
	ldw r8, r1+12
	ldw r9, r1+8
	ldw r10, r1+4
	ldw r1, r1+0
	ldw r3, sp+52
	lui r4, 67109
	addi r4, r4, -557
	mulh r3, r3, r4
	srli r4, r3, 31
	srai r3, r3, 6
	add r3, r3, r4
	addi sp, sp, -8
	stw sp+0, r1
	stw sp+4, r3
	lui r5, %hi(.L.str.31)
	addi r5, r5, %lo(.L.str.31)
	addi r3, sp, 12
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 8
	addi r1, r0, 1
	beq r12, r1, .LBB104_3
.LBB104_1:
	bne r12, r0, .LBB104_4
.LBB104_2:
	addi r1, sp, 4
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB104_5
.LBB104_3:
	addi r1, sp, 4
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB104_5
.LBB104_4:
	addi r4, sp, 4
	addi r5, r0, 17
.LBB104_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end104:
	.size	pli_datetime, .Lfunc_end104-pli_datetime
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
.Lfunc_end105:
	.size	pli_blk_enter, .Lfunc_end105-pli_blk_enter
                                        # -- End function
	.globl	pli_blk_exit                    # -- Begin function pli_blk_exit
	.p2align	2
	.type	pli_blk_exit,@function
pli_blk_exit:                           # @pli_blk_exit
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r3, r0, 1
	blt r1, r3, .LBB106_4
.LBB106_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB106_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	blt r5, r11, .LBB106_4
.LBB106_3:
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
	bgt r1, r0, .LBB106_2
.LBB106_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_blk_exit, .Lfunc_end106-pli_blk_exit
                                        # -- End function
	.globl	pli_blk_resume                  # -- Begin function pli_blk_resume
	.p2align	2
	.type	pli_blk_resume,@function
pli_blk_resume:                         # @pli_blk_resume
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	addi r3, r0, 1
	blt r1, r3, .LBB107_4
.LBB107_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB107_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	ble r5, r11, .LBB107_4
.LBB107_3:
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
	bgt r1, r0, .LBB107_2
.LBB107_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end107:
	.size	pli_blk_resume, .Lfunc_end107-pli_blk_resume
                                        # -- End function
	.globl	pli_on                          # -- Begin function pli_on
	.p2align	2
	.type	pli_on,@function
pli_on:                                 # @pli_on
# %bb.0:
	addi sp, sp, -92
	stw sp+0, lr
	stw sp+88, r11
	stw sp+84, r12
	stw sp+80, r13
	stw sp+76, r14
	stw sp+72, r15
	stw sp+68, r16
	stw sp+64, r17
	stw sp+60, r18
	stw sp+56, r19
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r16, r3, r0
	lui r17, %hi(on_n)
	ldw r1, r17+%lo(on_n)
	addi r19, r0, 1
	lui r18, %hi(on_st)
	blt r1, r19, .LBB108_7
.LBB108_1:
	addi r4, r0, 52
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -52
	jal r0, .LBB108_3
.LBB108_2:
	addi r3, r3, -1
	addi r1, r1, -52
	bleu r3, r19, .LBB108_7
.LBB108_3:
	ldw r4, r1+0
	bne r4, r15, .LBB108_7
.LBB108_4:
	ldw r4, r1+4
	bne r4, r19, .LBB108_2
.LBB108_5:
	ldw r4, r1+8
	bne r4, r16, .LBB108_2
.LBB108_6:
	stw r1+20, r14
	stw r1+24, r13
	stw r1+12, r11
	jal r0, .LBB108_11
.LBB108_7:
	addi r3, sp, 4
	addi r12, r0, 52
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	stw sp+4, r15
	stw sp+8, r19
	stw sp+12, r16
	stw sp+24, r14
	stw sp+28, r13
	stw sp+16, r11
	ldw r11, r17+%lo(on_n)
	lui r3, %hi(on_cap)
	ldw r4, r3+%lo(on_cap)
	ldw r1, r18+%lo(on_st)
	bne r11, r4, .LBB108_10
.LBB108_8:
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
	beq r1, r0, .LBB108_12
.LBB108_9:
	ldw r11, r17+%lo(on_n)
.LBB108_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 4
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB108_11:
	ldw r19, sp+56
	ldw r18, sp+60
	ldw r17, sp+64
	ldw r16, sp+68
	ldw r15, sp+72
	ldw r14, sp+76
	ldw r13, sp+80
	ldw r12, sp+84
	ldw r11, sp+88
	ldw lr, sp+0
	addi sp, sp, 92
	jalr r0, r31, 0
.LBB108_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.148)
	addi r4, r4, %lo(.L.str.148)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end108:
	.size	pli_on, .Lfunc_end108-pli_on
                                        # -- End function
	.globl	pli_revert                      # -- Begin function pli_revert
	.p2align	2
	.type	pli_revert,@function
pli_revert:                             # @pli_revert
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	lui r11, %hi(on_n)
	ldw r1, r11+%lo(on_n)
	addi r5, r0, 1
	blt r1, r5, .LBB109_7
.LBB109_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 52
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB109_3
.LBB109_2:
	addi r6, r6, -1
	addi r8, r8, -52
	bleu r6, r5, .LBB109_7
.LBB109_3:
	add r1, r7, r8
	ldw r9, r1+-52
	bne r9, r4, .LBB109_7
.LBB109_4:
	ldw r9, r1+-48
	bne r9, r5, .LBB109_2
.LBB109_5:
	ldw r9, r1+-44
	bne r9, r3, .LBB109_2
.LBB109_6:
	sub r5, r0, r8
	addi r3, r1, -52
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB109_7:
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_revert, .Lfunc_end109-pli_revert
                                        # -- End function
	.globl	pli_check                       # -- Begin function pli_check
	.p2align	2
	.type	pli_check,@function
pli_check:                              # @pli_check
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
	add r13, r5, r0
	add r12, r4, r0
	add r15, r3, r0
	addi r3, sp, 4
	addi r11, r0, 52
	add r4, r0, r0
	add r5, r11, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+4, r3
	addi r1, r0, 2
	stw sp+8, r1
	stw sp+12, r15
	stw sp+20, r12
	lui r17, %hi(on_n)
	ldw r19, r17+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r18, %hi(on_st)
	ldw r16, r18+%lo(on_st)
	bne r19, r3, .LBB110_3
.LBB110_1:
	addi r3, r0, 0
	seq r3, r19, r3
	slli r4, r19, 1
	sub r3, r0, r3
	xori r5, r4, 32
	and r3, r5, r3
	xor r3, r4, r3
	stw r1+%lo(on_cap), r3
	mul r4, r3, r11
	add r3, r16, r0
	jal r31, realloc
	stw r18+%lo(on_st), r1
	beq r1, r0, .LBB110_17
.LBB110_2:
	add r16, r1, r0
	ldw r19, r17+%lo(on_n)
.LBB110_3:
	mul r20, r19, r11
	add r3, r16, r20
	addi r4, sp, 4
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r19, 1
	stw r17+%lo(on_n), r1
	addi r14, r0, 1
	blt r19, r14, .LBB110_15
.LBB110_4:
	addi r20, r20, -48
	addi r14, r0, 1
	jal r0, .LBB110_6
.LBB110_5:
	addi r1, r1, -1
	addi r20, r20, -52
	bleu r1, r14, .LBB110_15
.LBB110_6:
	add r3, r16, r20
	ldw r4, r3+0
	bne r4, r14, .LBB110_5
.LBB110_7:
	ldw r4, r3+4
	bne r4, r15, .LBB110_5
.LBB110_8:
	ldw r1, r3+8
	andi r3, r1, 1
	beq r3, r0, .LBB110_12
.LBB110_9:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r15, %hi(stderr)
	blt r1, r3, .LBB110_11
.LBB110_10:
	ldw r4, r15+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB110_11:
	ldw r3, r15+%lo(stderr)
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	add r5, r13, r0
	add r6, r12, r0
	jal r31, fprintf
	ldw r16, r18+%lo(on_st)
	add r1, r16, r20
	ldw r1, r1+8
.LBB110_12:
	andi r1, r1, 2
	bne r1, r0, .LBB110_15
.LBB110_13:
	add r1, r16, r20
	ldw r4, r1+16
	ldw r3, r1+20
	jalr lr, r4, 0
	add r14, r0, r0
	jal r0, .LBB110_15
.LBB110_14:
	addi r3, r1, -1
	stw r17+%lo(on_n), r3
	ldw r3, r18+%lo(on_st)
	mul r1, r1, r11
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r18+%lo(on_st)
	ldw r3, r17+%lo(on_n)
	mul r3, r3, r11
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
.LBB110_15:
	ldw r1, r17+%lo(on_n)
	bgt r1, r19, .LBB110_14
.LBB110_16:
	add r1, r14, r0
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
.LBB110_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.148)
	addi r4, r4, %lo(.L.str.148)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end110:
	.size	pli_check, .Lfunc_end110-pli_check
                                        # -- End function
	.globl	pli_chk_note                    # -- Begin function pli_chk_note
	.p2align	2
	.type	pli_chk_note,@function
pli_chk_note:                           # @pli_chk_note
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r3, r0
	lui r12, %hi(chkq_n)
	ldw r3, r12+%lo(chkq_n)
	lui r4, %hi(chkq_cap)
	ldw r5, r4+%lo(chkq_cap)
	lui r13, %hi(chkq)
	ldw r1, r13+%lo(chkq)
	bne r3, r5, .LBB111_3
.LBB111_1:
	addi r5, r0, 0
	seq r5, r3, r5
	slli r3, r3, 1
	sub r5, r0, r5
	xori r6, r3, 16
	and r5, r6, r5
	xor r3, r3, r5
	stw r4+%lo(chkq_cap), r3
	slli r4, r3, 2
	add r3, r1, r0
	jal r31, realloc
	stw r13+%lo(chkq), r1
	beq r1, r0, .LBB111_4
.LBB111_2:
	ldw r3, r12+%lo(chkq_n)
.LBB111_3:
	addi r4, r3, 1
	stw r12+%lo(chkq_n), r4
	slli r3, r3, 2
	add r1, r1, r3
	stw r1+0, r11
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.LBB111_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.33)
	addi r4, r4, %lo(.L.str.33)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end111:
	.size	pli_chk_note, .Lfunc_end111-pli_chk_note
                                        # -- End function
	.globl	pli_chk_take                    # -- Begin function pli_chk_take
	.p2align	2
	.type	pli_chk_take,@function
pli_chk_take:                           # @pli_chk_take
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	lui r11, %hi(chkq_n)
	ldw r1, r11+%lo(chkq_n)
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	beq r1, r0, .LBB112_4
.LBB112_1:
	ldw r5, r11+%lo(chkq_n)
	stw r1+0, r5
	beq r5, r0, .LBB112_3
.LBB112_2:
	addi r3, r1, 4
	lui r4, %hi(chkq)
	ldw r4, r4+%lo(chkq)
	slli r5, r5, 2
	add r12, r1, r0
	jal r31, memcpy
	add r1, r12, r0
.LBB112_3:
	stw r11+%lo(chkq_n), r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.LBB112_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.33)
	addi r4, r4, %lo(.L.str.33)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end112:
	.size	pli_chk_take, .Lfunc_end112-pli_chk_take
                                        # -- End function
	.globl	pli_check_name                  # -- Begin function pli_check_name
	.p2align	2
	.type	pli_check_name,@function
pli_check_name:                         # @pli_check_name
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
	add r5, r4, r0
	add r11, r3, r0
	lui r12, %hi(pli_sysprint)
	addi r12, r12, %lo(pli_sysprint)
	addi r4, r0, 9
	add r3, r12, r0
	jal r31, io_begin
	lui r16, %hi(io_cur)
	stw r16+%lo(io_cur), r12
	lui r1, %hi(pli_sysprint+164)
	stw r1+%lo(pli_sysprint+164), r0
	ldw r1, r12+0
	addi r12, r0, 1
	blt r1, r12, .LBB113_2
.LBB113_1:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
.LBB113_2:
	lui r13, %hi(pli_sysprint)
	addi r13, r13, %lo(pli_sysprint)
	add r3, r13, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	add r3, r11, r0
	jal r31, strlen
	blt r1, r12, .LBB113_8
.LBB113_3:
	add r14, r1, r0
	lui r17, %hi(pli_sysprint+168)
	addi r18, r0, 2
	lui r19, %hi(pli_sysprint+12)
	lui r20, %hi(pli_sysprint+84)
	jal r0, .LBB113_5
.LBB113_4:
	ble r14, r0, .LBB113_8
.LBB113_5:
	ldbu r4, r11+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, 1
	addi r14, r14, -1
	ldw r1, r17+%lo(pli_sysprint+168)
	beq r1, r18, .LBB113_4
.LBB113_6:
	ldw r1, r19+%lo(pli_sysprint+12)
	ldw r3, r13+0
	sub r1, r1, r3
	xor r3, r1, r14
	slt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xor r15, r14, r1
	blt r15, r12, .LBB113_4
.LBB113_7:
	ldw r6, r20+%lo(pli_sysprint+84)
	add r3, r11, r0
	add r4, r12, r0
	add r5, r15, r0
	jal r31, fwrite
	ldw r1, r13+0
	add r1, r1, r15
	stw r13+0, r1
	add r11, r11, r15
	sub r14, r14, r15
	jal r0, .LBB113_4
.LBB113_8:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
	ldw r1, r16+%lo(io_cur)
	beq r1, r0, .LBB113_10
.LBB113_9:
	stw r1+160, r0
	stw r1+156, r0
	stw r1+68, r0
	stw r1+64, r0
.LBB113_10:
	stw r16+%lo(io_cur), r0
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
.Lfunc_end113:
	.size	pli_check_name, .Lfunc_end113-pli_check_name
                                        # -- End function
	.p2align	2                               # -- Begin function out_str
	.type	out_str,@function
out_str:                                # @out_str
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	addi r14, r0, 1
	blt r5, r14, .LBB114_6
.LBB114_1:
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r16, r0, 2
	jal r0, .LBB114_3
.LBB114_2:
	ble r11, r0, .LBB114_6
.LBB114_3:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r12, r12, 1
	addi r11, r11, -1
	ldw r1, r13+168
	beq r1, r16, .LBB114_2
.LBB114_4:
	ldw r1, r13+12
	ldw r3, r13+0
	sub r1, r1, r3
	xor r3, r1, r11
	slt r1, r1, r11
	sub r1, r0, r1
	and r1, r3, r1
	xor r15, r11, r1
	blt r15, r14, .LBB114_2
.LBB114_5:
	ldw r6, r13+84
	add r3, r12, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, fwrite
	ldw r1, r13+0
	add r1, r1, r15
	stw r13+0, r1
	add r12, r12, r15
	sub r11, r11, r15
	jal r0, .LBB114_2
.LBB114_6:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end114:
	.size	out_str, .Lfunc_end114-out_str
                                        # -- End function
	.globl	pli_check_data                  # -- Begin function pli_check_data
	.p2align	2
	.type	pli_check_data,@function
pli_check_data:                         # @pli_check_data
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r5, r3, r0
	lui r11, %hi(pli_sysprint)
	addi r11, r11, %lo(pli_sysprint)
	addi r4, r0, 9
	add r3, r11, r0
	jal r31, io_begin
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	lui r1, %hi(pli_sysprint+164)
	stw r1+%lo(pli_sysprint+164), r0
	ldw r1, r11+0
	addi r11, r0, 1
	blt r1, r11, .LBB115_2
.LBB115_1:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
.LBB115_2:
	lui r12, %hi(pli_sysprint)
	addi r12, r12, %lo(pli_sysprint)
	add r3, r12, r0
	add r4, r11, r0
	jal r31, pli_put_skip
	lui r1, %hi(pli_sysprint+60)
	stw r1+%lo(pli_sysprint+60), r11
	lui r3, %hi(pli_sysprint+20)
	ldw r3, r3+%lo(pli_sysprint+20)
	beq r3, r0, .LBB115_7
.LBB115_3:
	lui r3, %hi(pli_sysprint+24)
	ldw r3, r3+%lo(pli_sysprint+24)
	blt r3, r11, .LBB115_10
.LBB115_4:
	ldw r4, r12+0
	lui r5, %hi(pli_sysprint+28)
	addi r5, r5, %lo(pli_sysprint+28)
.LBB115_5:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB115_8
.LBB115_6:
	addi r5, r5, 4
	addi r3, r3, -1
	bne r3, r0, .LBB115_5
	jal r0, .LBB115_10
.LBB115_7:
	ldw r3, r12+0
	addi r4, r0, 0
	sgt r3, r3, r4
	jal r0, .LBB115_9
.LBB115_8:
	add r3, r0, r0
.LBB115_9:
	stw r1+%lo(pli_sysprint+60), r3
.LBB115_10:
	lui r1, %hi(pli_sysprint+64)
	stw r1+%lo(pli_sysprint+64), r11
	lui r1, %hi(pli_sysprint)
	addi r1, r1, %lo(pli_sysprint)
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
	jalr r0, r31, 0
.Lfunc_end115:
	.size	pli_check_data, .Lfunc_end115-pli_check_data
                                        # -- End function
	.globl	pli_check_data_end              # -- Begin function pli_check_data_end
	.p2align	2
	.type	pli_check_data_end,@function
pli_check_data_end:                     # @pli_check_data_end
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r3, r0
	addi r4, r0, 59
	jal r31, out_symbol
	stw r11+68, r0
	stw r11+64, r0
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	lui r1, %hi(io_cur)
	ldw r3, r1+%lo(io_cur)
	beq r3, r0, .LBB116_2
.LBB116_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB116_2:
	stw r1+%lo(io_cur), r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end116:
	.size	pli_check_data_end, .Lfunc_end116-pli_check_data_end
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
	addi r3, sp, 4
	addi r11, r0, 52
	add r4, r0, r0
	add r5, r11, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+4, r3
	addi r22, r0, 2
	stw sp+8, r22
	stw sp+12, r17
	stw sp+20, r13
	addi r23, r0, 15
	blt r17, r23, .LBB117_8
.LBB117_1:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB117_2:
	ldw r1, r3+0
	beq r1, r0, .LBB117_8
.LBB117_3:
	addi r4, r1, 236
	addi r3, r1, 244
	bgtu r4, r17, .LBB117_2
.LBB117_4:
	bleu r3, r17, .LBB117_2
.LBB117_5:
	addi r1, r1, 88
	stw sp+44, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB117_11
.LBB117_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+48, r1
	beq r1, r0, .LBB117_11
.LBB117_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+52, r1
	jal r0, .LBB117_11
.LBB117_8:
	addi r1, r0, 1
	bne r17, r1, .LBB117_11
.LBB117_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB117_11
.LBB117_10:
	addi r1, r1, 88
	stw sp+44, r1
.LBB117_11:
	lui r19, %hi(conv_pos)
	beq r18, r0, .LBB117_14
.LBB117_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+32, r1
	beq r1, r0, .LBB117_60
.LBB117_13:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+36, r14
	ldw r1, r19+%lo(conv_pos)
	slt r3, r1, r14
	addi r4, r0, 0
	sgt r4, r1, r4
	sub r4, r0, r4
	and r1, r1, r4
	sub r3, r0, r3
	and r1, r1, r3
	stw sp+40, r1
.LBB117_14:
	addi r1, r0, -1
	stw r19+%lo(conv_pos), r1
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB117_17
.LBB117_15:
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
	beq r1, r0, .LBB117_61
.LBB117_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB117_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 4
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB117_19
	jal r0, .LBB117_28
.LBB117_18:
	addi r1, r1, -1
	addi r24, r24, -52
	bleu r1, r21, .LBB117_28
.LBB117_19:
	add r3, r18, r24
	ldw r4, r3+-48
	bne r4, r21, .LBB117_18
.LBB117_20:
	ldw r4, r3+-44
	bne r4, r17, .LBB117_18
.LBB117_21:
	ldw r1, r3+-40
	andi r3, r1, 1
	beq r3, r0, .LBB117_23
.LBB117_22:
	lui r8, %hi(.L.str.150)
	addi r8, r8, %lo(.L.str.150)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-40
.LBB117_23:
	andi r1, r1, 2
	bne r1, r0, .LBB117_28
.LBB117_24:
	addi r1, r0, 8
	beq r17, r1, .LBB117_67
.LBB117_25:
	lui r22, %hi(err_quiet)
	stb r22+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
	addi r1, r0, 12
	beq r17, r1, .LBB117_50
.LBB117_26:
	addi r1, r17, -2
	addi r3, r0, 3
	bltu r1, r3, .LBB117_68
.LBB117_27:
	addi r1, r0, 6
	bne r17, r1, .LBB117_59
	jal r0, .LBB117_68
.LBB117_28:
	blt r17, r23, .LBB117_39
.LBB117_29:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB117_30:
	ldw r18, r1+0
	beq r18, r0, .LBB117_39
.LBB117_31:
	addi r3, r18, 236
	addi r1, r18, 244
	bgtu r3, r17, .LBB117_30
.LBB117_32:
	bleu r1, r17, .LBB117_30
.LBB117_33:
	sub r1, r17, r3
	addi r3, r0, 7
	beq r1, r3, .LBB117_41
.LBB117_34:
	addi r3, r0, 6
	beq r1, r3, .LBB117_59
.LBB117_35:
	bne r1, r21, .LBB117_48
.LBB117_36:
	ldw r1, r18+168
	bne r1, r22, .LBB117_56
.LBB117_37:
	ldw r1, r18+176
	ldw r3, r18+180
	bge r1, r3, .LBB117_57
.LBB117_38:
	ldw r3, r18+172
	addi r4, r1, 1
	stw r18+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB117_58
.LBB117_39:
	addi r1, r0, 14
	bgtu r17, r1, .LBB117_44
.LBB117_40:
	sll r1, r21, r17
	lui r3, 6
	addi r3, r3, 32
	and r3, r1, r3
	beq r3, r0, .LBB117_42
.LBB117_41:
	lui r8, %hi(.L.str.158)
	addi r8, r8, %lo(.L.str.158)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	jal r0, .LBB117_59
.LBB117_42:
	addi r3, r0, 9
	beq r17, r3, .LBB117_59
.LBB117_43:
	andi r1, r1, 1280
	bne r1, r0, .LBB117_63
.LBB117_44:
	lui r8, %hi(.L.str.158)
	addi r8, r8, %lo(.L.str.158)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, 11
	beq r17, r1, .LBB117_59
.LBB117_45:
	addi r1, r17, -15
	addi r3, r0, -14
	bltu r1, r3, .LBB117_59
.LBB117_46:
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
	ble r1, r12, .LBB117_59
.LBB117_47:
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
	bgt r1, r12, .LBB117_47
	jal r0, .LBB117_59
.LBB117_48:
	lui r8, %hi(.L.str.158)
	addi r8, r8, %lo(.L.str.158)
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
	ble r1, r12, .LBB117_59
.LBB117_49:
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
	bgt r1, r12, .LBB117_49
	jal r0, .LBB117_59
.LBB117_50:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB117_52
.LBB117_51:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB117_52:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.157)
	addi r4, r4, %lo(.L.str.157)
	lui r5, %hi(.L.str.180)
	addi r5, r5, %lo(.L.str.180)
	lui r6, %hi(.L.str.152)
	addi r6, r6, %lo(.L.str.152)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB117_54
.LBB117_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.154)
	addi r4, r4, %lo(.L.str.154)
	add r5, r15, r0
	jal r31, fprintf
.LBB117_54:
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
	ble r1, r12, .LBB117_59
.LBB117_55:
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
	bgt r1, r12, .LBB117_55
	jal r0, .LBB117_59
.LBB117_56:
	ldw r4, r18+84
	addi r3, r0, 12
	jal r31, putc
	jal r0, .LBB117_58
.LBB117_57:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.145)
	addi r7, r7, %lo(.L.str.145)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	jal r31, pli_raise
.LBB117_58:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+124, r0
.LBB117_59:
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
.LBB117_60:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	jal r0, .LBB117_62
.LBB117_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.148)
	addi r4, r4, %lo(.L.str.148)
.LBB117_62:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB117_63:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB117_65
.LBB117_64:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB117_66
.LBB117_65:
	lui r8, %hi(.L.str.158)
	addi r8, r8, %lo(.L.str.158)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB117_66:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB117_67:
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
.LBB117_68:
	lui r8, %hi(.L.str.151)
	addi r8, r8, %lo(.L.str.151)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB117_70
.LBB117_69:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB117_70:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end117:
	.size	interrupt, .Lfunc_end117-interrupt
                                        # -- End function
	.globl	pli_io_event                    # -- Begin function pli_io_event
	.p2align	2
	.type	pli_io_event,@function
pli_io_event:                           # @pli_io_event
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r11, %hi(evio_cur)
	stw r11+%lo(evio_cur), r0
	ldw r1, r3+72
	beq r1, r0, .LBB118_5
.LBB118_1:
	ldhu r1, r3+80
	andi r1, r1, 2176
	beq r1, r0, .LBB118_5
.LBB118_2:
	ldbu r1, r4+3
	andi r1, r1, 32
	bne r1, r0, .LBB118_8
.LBB118_3:
	add r12, r3, r0
	add r13, r4, r0
	addi r3, r0, 1
	addi r4, r0, 212
	jal r31, calloc
	beq r1, r0, .LBB118_12
.LBB118_4:
	stw r1+0, r13
	stw r1+8, r12
	lui r3, %hi(evio_all)
	ldw r4, r3+%lo(evio_all)
	stw r1+208, r4
	stw r3+%lo(evio_all), r1
	lui r3, 131072
	stw r13+0, r3
	stw r11+%lo(evio_cur), r1
	jal r0, .LBB118_11
.LBB118_5:
	lui r7, %hi(.L.str.34)
	addi r7, r7, %lo(.L.str.34)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB118_11
.LBB118_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB118_7:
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
	bgt r1, r11, .LBB118_7
	jal r0, .LBB118_11
.LBB118_8:
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
	addi r3, r0, 8
	addi r4, r0, 1015
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB118_11
.LBB118_9:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB118_10:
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
	bgt r1, r11, .LBB118_10
.LBB118_11:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB118_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end118:
	.size	pli_io_event, .Lfunc_end118-pli_io_event
                                        # -- End function
	.globl	pli_io_event_end                # -- Begin function pli_io_event_end
	.p2align	2
	.type	pli_io_event_end,@function
pli_io_event_end:                       # @pli_io_event_end
# %bb.0:
	lui r1, %hi(evio_cur)
	stw r1+%lo(evio_cur), r0
	jalr r0, r31, 0
.Lfunc_end119:
	.size	pli_io_event_end, .Lfunc_end119-pli_io_event_end
                                        # -- End function
	.globl	pli_wait_mark                   # -- Begin function pli_wait_mark
	.p2align	2
	.type	pli_wait_mark,@function
pli_wait_mark:                          # @pli_wait_mark
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	beq r1, r0, .LBB120_6
.LBB120_1:
	lui r1, %hi(evio_all)
	ldw r1, r1+%lo(evio_all)
	beq r1, r0, .LBB120_6
.LBB120_2:
	addi r4, r0, 1
	jal r0, .LBB120_4
.LBB120_3:
	ldw r1, r1+208
	beq r1, r0, .LBB120_6
.LBB120_4:
	ldw r5, r1+0
	bne r5, r3, .LBB120_3
.LBB120_5:
	stw r1+4, r4
	jal r0, .LBB120_3
.LBB120_6:
	jalr r0, r31, 0
.Lfunc_end120:
	.size	pli_wait_mark, .Lfunc_end120-pli_wait_mark
                                        # -- End function
	.globl	pli_wait_io                     # -- Begin function pli_wait_io
	.p2align	2
	.type	pli_wait_io,@function
pli_wait_io:                            # @pli_wait_io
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
	lui r13, %hi(evio_all)
	addi r13, r13, %lo(evio_all)
	ldw r1, r13+0
	beq r1, r0, .LBB121_15
.LBB121_1:
	addi r14, r0, 0
	lui r15, 262144
	addi r16, r0, 1
	addi r17, r0, 24
	lui r18, %hi(onkey_s)
	lui r19, %hi(onkey_n)
	lui r20, %hi(on_n)
	lui r21, %hi(on_st)
	addi r22, r0, 52
	add r4, r13, r0
	add r3, r0, r0
	jal r0, .LBB121_3
.LBB121_2:
	add r3, r11, r0
	jal r31, free
	ldw r1, r13+0
	add r4, r13, r0
	add r3, r0, r0
	beq r1, r0, .LBB121_15
.LBB121_3:
	ldw r5, r1+4
	seq r5, r5, r14
	xor r3, r3, r4
	sub r5, r0, r5
	and r3, r3, r5
	xor r3, r4, r3
	addi r4, r1, 208
	ldw r1, r1+208
	bne r1, r0, .LBB121_3
.LBB121_4:
	beq r3, r0, .LBB121_15
.LBB121_5:
	ldw r11, r3+0
	ldw r1, r11+208
	stw r3+0, r1
	ldw r1, r11+0
	stw r1+0, r15
	ldw r1, r11+204
	blt r1, r16, .LBB121_11
.LBB121_6:
	addi r23, r11, 12
	add r24, r0, r0
.LBB121_7:
	mul r1, r24, r17
	add r1, r23, r1
	ldw r3, r1+16
	stw r18+%lo(onkey_s), r3
	ldw r3, r1+20
	stw r19+%lo(onkey_n), r3
	ldw r6, r11+8
	ldw r3, r1+0
	add r3, r6, r3
	addi r3, r3, 236
	ldw r4, r1+4
	ldw r5, r1+8
	addi r6, r6, 88
	ldw r7, r1+12
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	jal r0, .LBB121_9
.LBB121_8:
	addi r3, r1, -1
	stw r20+%lo(on_n), r3
	ldw r3, r21+%lo(on_st)
	mul r1, r1, r22
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r21+%lo(on_st)
	ldw r3, r20+%lo(on_n)
	mul r3, r3, r22
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
.LBB121_9:
	ldw r1, r20+%lo(on_n)
	bgt r1, r12, .LBB121_8
.LBB121_10:
	stw r18+%lo(onkey_s), r0
	addi r24, r24, 1
	ldw r1, r11+204
	blt r24, r1, .LBB121_7
.LBB121_11:
	beq r1, r0, .LBB121_2
.LBB121_12:
	ldw r1, r11+0
	sth r1+0, r16
	ldw r1, r11+204
	blt r1, r16, .LBB121_2
.LBB121_13:
	addi r12, r11, 28
	add r23, r0, r0
.LBB121_14:
	ldw r3, r12+-4
	jal r31, free
	ldw r3, r12+0
	jal r31, free
	addi r23, r23, 1
	ldw r1, r11+204
	addi r12, r12, 24
	blt r23, r1, .LBB121_14
	jal r0, .LBB121_2
.LBB121_15:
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
.Lfunc_end121:
	.size	pli_wait_io, .Lfunc_end121-pli_wait_io
                                        # -- End function
	.globl	pli_wait_check                  # -- Begin function pli_wait_check
	.p2align	2
	.type	pli_wait_check,@function
pli_wait_check:                         # @pli_wait_check
# %bb.0:
	addi r1, r0, 0
	slt r1, r4, r1
	xor r7, r4, r5
	slt r4, r4, r5
	sub r4, r0, r4
	and r4, r7, r4
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r5, r1
	bge r3, r1, .LBB122_5
.LBB122_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
	lui r1, 1
	addi r4, r1, -196
	addi r3, r0, 8
	add r5, r6, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB122_4
.LBB122_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB122_3:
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
	bgt r1, r11, .LBB122_3
.LBB122_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB122_5:
	jalr r0, r31, 0
.Lfunc_end122:
	.size	pli_wait_check, .Lfunc_end122-pli_wait_check
                                        # -- End function
	.globl	pli_ev_completion               # -- Begin function pli_ev_completion
	.p2align	2
	.type	pli_ev_completion,@function
pli_ev_completion:                      # @pli_ev_completion
# %bb.0:
	ldw r1, r3+0
	srli r1, r1, 30
	andi r1, r1, 1
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_ev_completion, .Lfunc_end123-pli_ev_completion
                                        # -- End function
	.globl	pli_ev_status                   # -- Begin function pli_ev_status
	.p2align	2
	.type	pli_ev_status,@function
pli_ev_status:                          # @pli_ev_status
# %bb.0:
	ldh r1, r3+0
	jalr r0, r31, 0
.Lfunc_end124:
	.size	pli_ev_status, .Lfunc_end124-pli_ev_status
                                        # -- End function
	.globl	pli_ev_set_completion           # -- Begin function pli_ev_set_completion
	.p2align	2
	.type	pli_ev_set_completion,@function
pli_ev_set_completion:                  # @pli_ev_set_completion
# %bb.0:
	ldw r1, r3+0
	lui r6, 131072
	and r6, r1, r6
	bne r6, r0, .LBB125_2
.LBB125_1:
	lui r5, 655360
	addi r5, r5, -1
	and r1, r1, r5
	addi r5, r0, 0
	seq r4, r4, r5
	addi r4, r4, -1
	lui r5, 262144
	and r4, r4, r5
	or  r1, r1, r4
	stw r3+0, r1
	jal r0, .LBB125_6
.LBB125_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
	lui r1, 1
	addi r4, r1, -192
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB125_5
.LBB125_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB125_4:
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
	bgt r1, r11, .LBB125_4
.LBB125_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB125_6:
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_ev_set_completion, .Lfunc_end125-pli_ev_set_completion
                                        # -- End function
	.globl	pli_ev_set_status               # -- Begin function pli_ev_set_status
	.p2align	2
	.type	pli_ev_set_status,@function
pli_ev_set_status:                      # @pli_ev_set_status
# %bb.0:
	sth r3+0, r4
	jalr r0, r31, 0
.Lfunc_end126:
	.size	pli_ev_set_status, .Lfunc_end126-pli_ev_set_status
                                        # -- End function
	.globl	pli_ev_assign                   # -- Begin function pli_ev_assign
	.p2align	2
	.type	pli_ev_assign,@function
pli_ev_assign:                          # @pli_ev_assign
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	bne r1, r0, .LBB127_2
.LBB127_1:
	ldw r1, r4+0
	lui r4, 262160
	addi r4, r4, -1
	and r1, r1, r4
	stw r3+0, r1
	jal r0, .LBB127_6
.LBB127_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	lui r1, 1
	addi r4, r1, -190
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB127_5
.LBB127_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB127_4:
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
	bgt r1, r11, .LBB127_4
.LBB127_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB127_6:
	jalr r0, r31, 0
.Lfunc_end127:
	.size	pli_ev_assign, .Lfunc_end127-pli_ev_assign
                                        # -- End function
	.globl	pli_display_event               # -- Begin function pli_display_event
	.p2align	2
	.type	pli_display_event,@function
pli_display_event:                      # @pli_display_event
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	bne r1, r0, .LBB128_2
.LBB128_1:
	stw r3+0, r0
	addi r1, r0, 1
	jal r0, .LBB128_6
.LBB128_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
	addi r3, r0, 8
	addi r4, r0, 1015
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB128_5
.LBB128_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB128_4:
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
	bgt r1, r11, .LBB128_4
.LBB128_5:
	add r1, r0, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB128_6:
	jalr r0, r31, 0
.Lfunc_end128:
	.size	pli_display_event, .Lfunc_end128-pli_display_event
                                        # -- End function
	.globl	pli_display_event_end           # -- Begin function pli_display_event_end
	.p2align	2
	.type	pli_display_event_end,@function
pli_display_event_end:                  # @pli_display_event_end
# %bb.0:
	lui r1, 262144
	stw r3+0, r1
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_display_event_end, .Lfunc_end129-pli_display_event_end
                                        # -- End function
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 236
	jalr r0, r31, 0
.Lfunc_end130:
	.size	pli_iocond, .Lfunc_end130-pli_iocond
                                        # -- End function
	.globl	pli_onfile                      # -- Begin function pli_onfile
	.p2align	2
	.type	pli_onfile,@function
pli_onfile:                             # @pli_onfile
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	lui r1, %hi(on_n)
	ldw r4, r1+%lo(on_n)
	addi r1, r0, 1
	blt r4, r1, .LBB131_6
.LBB131_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 52
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB131_2:
	add r6, r1, r12
	ldw r7, r6+-36
	beq r7, r5, .LBB131_4
.LBB131_3:
	addi r12, r12, -52
	addi r4, r4, -1
	bge r4, r5, .LBB131_2
	jal r0, .LBB131_6
.LBB131_4:
	ldw r1, r6+0
	beq r1, r0, .LBB131_6
.LBB131_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB131_7
.LBB131_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
.LBB131_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end131:
	.size	pli_onfile, .Lfunc_end131-pli_onfile
                                        # -- End function
	.globl	pli_cx_split                    # -- Begin function pli_cx_split
	.p2align	2
	.type	pli_cx_split,@function
pli_cx_split:                           # @pli_cx_split
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB132_5
.LBB132_1:
	addi r6, r0, 32
	add r1, r0, r0
.LBB132_2:
	add r7, r3, r1
	ldbu r7, r7+0
	bne r7, r6, .LBB132_6
.LBB132_3:
	addi r1, r1, 1
	bne r4, r1, .LBB132_2
.LBB132_4:
	add r1, r4, r0
	jal r0, .LBB132_15
.LBB132_5:
	add r1, r0, r0
	jal r0, .LBB132_15
.LBB132_6:
	ble r4, r1, .LBB132_15
.LBB132_7:
	addi r7, r3, -1
.LBB132_8:
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r6, .LBB132_11
.LBB132_9:
	addi r4, r4, -1
	bgt r4, r1, .LBB132_8
.LBB132_10:
	add r4, r1, r0
	jal r0, .LBB132_15
.LBB132_11:
	addi r6, r0, 73
	beq r8, r6, .LBB132_13
.LBB132_12:
	addi r6, r0, 105
	bne r8, r6, .LBB132_15
.LBB132_13:
	addi r7, r4, -2
	add r6, r1, r0
	ble r7, r1, .LBB132_23
.LBB132_14:
	addi r10, r4, -3
	addi r6, r0, 45
	addi r7, r0, 101
	addi r8, r0, 43
	jal r0, .LBB132_19
.LBB132_15:
	stw r5+0, r1
	sub r1, r4, r1
	stw r5+4, r1
	stw r5+8, r0
	add r1, r0, r0
.LBB132_16:
	stw r5+12, r1
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.LBB132_17:
	ldbu r10, r10+0
	ori  r10, r10, 32
	bne r10, r7, .LBB132_22
.LBB132_18:
	addi r10, r9, -1
	ble r9, r1, .LBB132_21
.LBB132_19:
	add r9, r10, r0
	add r10, r3, r10
	ldbu lr, r10+1
	beq lr, r6, .LBB132_17
.LBB132_20:
	beq lr, r8, .LBB132_17
	jal r0, .LBB132_18
.LBB132_21:
	add r6, r1, r0
	jal r0, .LBB132_23
.LBB132_22:
	addi r6, r9, 1
.LBB132_23:
	stw r5+0, r1
	sub r1, r6, r1
	stw r5+4, r1
	stw r5+8, r6
	addi r1, r0, -1
	xor r1, r6, r1
	add r1, r1, r4
	jal r0, .LBB132_16
.Lfunc_end132:
	.size	pli_cx_split, .Lfunc_end132-pli_cx_split
                                        # -- End function
	.globl	pli_cx_char                     # -- Begin function pli_cx_char
	.p2align	2
	.type	pli_cx_char,@function
pli_cx_char:                            # @pli_cx_char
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
	add r15, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	add r11, r3, r0
	add r17, r7, r5
	jal r31, memcpy
	addi r1, r0, 1
	addi r16, r0, 32
	blt r15, r1, .LBB133_8
.LBB133_1:
	add r3, r13, r15
.LBB133_2:
	add r14, r15, r0
	ldbu r4, r13+0
	bne r4, r16, .LBB133_5
.LBB133_3:
	addi r13, r13, 1
	addi r15, r14, -1
	bgt r14, r1, .LBB133_2
.LBB133_4:
	add r13, r3, r0
	add r14, r0, r0
	jal r0, .LBB133_9
.LBB133_5:
	addi r1, r0, 43
	beq r4, r1, .LBB133_9
.LBB133_6:
	addi r3, r0, 45
	beq r4, r3, .LBB133_9
.LBB133_7:
	addi r3, r12, 1
	add r4, r11, r12
	stb r4+0, r1
	add r12, r3, r0
	jal r0, .LBB133_9
.LBB133_8:
	add r14, r15, r0
.LBB133_9:
	add r3, r11, r12
	add r4, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	add r4, r12, r14
	add r1, r11, r4
	addi r3, r0, 73
	stb r1+0, r3
	addi r1, r4, 1
	bge r4, r17, .LBB133_13
.LBB133_10:
	addi r3, r17, 1
	sub r4, r17, r4
	add r1, r11, r1
.LBB133_11:
	stb r1+0, r16
	addi r4, r4, -1
	addi r1, r1, 1
	bne r4, r0, .LBB133_11
.LBB133_12:
	add r1, r3, r0
.LBB133_13:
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
.Lfunc_end133:
	.size	pli_cx_char, .Lfunc_end133-pli_cx_char
                                        # -- End function
	.globl	pli_display                     # -- Begin function pli_display
	.p2align	2
	.type	pli_display,@function
pli_display:                            # @pli_display
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	ble r4, r0, .LBB134_2
.LBB134_1:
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
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, fflush
.LBB134_2:
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
	addi r3, r0, 8
	addi r4, r0, 1005
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB134_5
.LBB134_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB134_4:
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
	bgt r1, r11, .LBB134_4
.LBB134_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end134:
	.size	pli_display, .Lfunc_end134-pli_display
                                        # -- End function
	.globl	pli_display_reply               # -- Begin function pli_display_reply
	.p2align	2
	.type	pli_display_reply,@function
pli_display_reply:                      # @pli_display_reply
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
.LBB135_1:
	ldw r3, r15+%lo(stdin)
	jal r31, getc
	beq r1, r16, .LBB135_5
.LBB135_2:
	beq r1, r17, .LBB135_5
.LBB135_3:
	bge r13, r14, .LBB135_1
.LBB135_4:
	addi r3, r13, 1
	add r4, r11, r13
	stb r4+0, r1
	add r13, r3, r0
	jal r0, .LBB135_1
.LBB135_5:
	beq r13, r0, .LBB135_7
.LBB135_6:
	addi r1, r13, -1
	add r3, r11, r1
	ldbu r3, r3+0
	addi r4, r0, 13
	seq r3, r3, r4
	xor r1, r1, r13
	sub r3, r0, r3
	and r1, r1, r3
	xor r13, r13, r1
.LBB135_7:
	ble r12, r13, .LBB135_10
.LBB135_8:
	sub r1, r12, r13
	add r3, r11, r13
	addi r4, r0, 32
.LBB135_9:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB135_9
.LBB135_10:
	add r1, r13, r0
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
.Lfunc_end135:
	.size	pli_display_reply, .Lfunc_end135-pli_display_reply
                                        # -- End function
	.globl	pli_signal                      # -- Begin function pli_signal
	.p2align	2
	.type	pli_signal,@function
pli_signal:                             # @pli_signal
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r6, r5, r0
	add r5, r4, r0
	addi r1, r0, 15
	blt r3, r1, .LBB136_8
.LBB136_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB136_2:
	ldw r1, r1+0
	beq r1, r0, .LBB136_8
.LBB136_3:
	addi r4, r1, 236
	addi r1, r1, 244
	bgtu r4, r3, .LBB136_2
.LBB136_4:
	bleu r1, r3, .LBB136_2
.LBB136_5:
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
	ble r1, r11, .LBB136_18
.LBB136_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB136_7:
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
	bgt r1, r11, .LBB136_7
	jal r0, .LBB136_18
.LBB136_8:
	addi r1, r0, 1
	bne r3, r1, .LBB136_12
.LBB136_9:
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
	ble r1, r11, .LBB136_18
.LBB136_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB136_11:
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
	bgt r1, r11, .LBB136_11
	jal r0, .LBB136_18
.LBB136_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB136_15
.LBB136_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB136_15
.LBB136_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB136_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB136_18
.LBB136_16:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB136_17:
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
	bgt r1, r11, .LBB136_17
.LBB136_18:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end136:
	.size	pli_signal, .Lfunc_end136-pli_signal
                                        # -- End function
	.globl	pli_strg                        # -- Begin function pli_strg
	.p2align	2
	.type	pli_strg,@function
pli_strg:                               # @pli_strg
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
	add r11, r7, r0
	add r15, r6, r0
	add r13, r5, r0
	add r12, r4, r0
	add r14, r3, r0
	addi r17, r0, 1
	blt r3, r17, .LBB137_3
.LBB137_1:
	blt r12, r0, .LBB137_3
.LBB137_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB137_10
.LBB137_3:
	lui r7, %hi(.L.str.41)
	addi r7, r7, %lo(.L.str.41)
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
	ble r1, r16, .LBB137_6
.LBB137_4:
	lui r19, %hi(on_st)
	addi r20, r0, 52
.LBB137_5:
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
	bgt r1, r16, .LBB137_5
.LBB137_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB137_8
.LBB137_7:
	add r12, r0, r0
	jal r0, .LBB137_13
.LBB137_8:
	beq r15, r0, .LBB137_11
.LBB137_9:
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
	jal r0, .LBB137_12
.LBB137_10:
	add r1, r14, r0
	jal r0, .LBB137_13
.LBB137_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB137_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB137_13:
	stw r11+0, r12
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
.Lfunc_end137:
	.size	pli_strg, .Lfunc_end137-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI138_0,@object
.LCPI138_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI138_0, 16
	.text
	.globl	pli_fltchk
	.p2align	2
	.type	pli_fltchk,@function
pli_fltchk:                             # @pli_fltchk
# %bb.0:
	addi sp, sp, -40
	stw sp+0, lr
	stw sp+36, r11
	stw sp+32, r12
	stw sp+28, r13
	stw sp+24, r14
	stw sp+20, r15
	stw sp+16, r16
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	beq r4, r0, .LBB138_2
.LBB138_1:
	addi r3, sp, 8
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+12
	ldw r4, sp+8
	jal r0, .LBB138_3
.LBB138_2:
	addi r3, sp, 4
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+4
	fcvt.d.s r4, r1
	stw sp+12, r5
	stw sp+8, r4
.LBB138_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB138_11
.LBB138_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI138_0)
	addi r3, r3, %lo(.LCPI138_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB138_11
.LBB138_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB138_11
.LBB138_6:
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
	ble r1, r13, .LBB138_9
.LBB138_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB138_8:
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
	bgt r1, r13, .LBB138_8
.LBB138_9:
	beq r12, r0, .LBB138_14
.LBB138_10:
	stw sp+12, r0
	stw sp+8, r0
	addi r4, sp, 8
	addi r5, r0, 8
	jal r0, .LBB138_15
.LBB138_11:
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
	ble r1, r11, .LBB138_16
.LBB138_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB138_13:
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
	bgt r1, r11, .LBB138_13
	jal r0, .LBB138_16
.LBB138_14:
	stw sp+4, r0
	addi r4, sp, 4
	addi r5, r0, 4
.LBB138_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB138_16:
	ldw r16, sp+16
	ldw r15, sp+20
	ldw r14, sp+24
	ldw r13, sp+28
	ldw r12, sp+32
	ldw r11, sp+36
	ldw lr, sp+0
	addi sp, sp, 40
	jalr r0, r31, 0
.Lfunc_end138:
	.size	pli_fltchk, .Lfunc_end138-pli_fltchk
                                        # -- End function
	.globl	pli_size_dec                    # -- Begin function pli_size_dec
	.p2align	2
	.type	pli_size_dec,@function
pli_size_dec:                           # @pli_size_dec
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	andi r7, r4, 255
	srli r8, r7, 1
	slli r1, r4, 16
	srai r1, r1, 24
	stw sp+12, r1
	add r4, r3, r8
	ldbu r9, r4+0
	andi r4, r9, 15
	addi r10, r0, 13
	seq r10, r4, r10
	addi lr, r0, 11
	seq r4, r4, lr
	or  r4, r10, r4
	stw sp+4, r4
	addi r4, sp, 4
	srli r9, r9, 4
	stb sp+16, r9
	beq r8, r0, .LBB139_4
.LBB139_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB139_2:
	add lr, r8, r0
	addi r8, r8, -1
	add r11, r3, lr
	ldbu r11, r11+0
	andi r12, r11, 15
	addi r13, sp, 4
	add r13, r13, r9
	stb r13+13, r12
	srli r11, r11, 4
	stb r13+14, r11
	addi r9, r9, 2
	bgtu lr, r10, .LBB139_2
.LBB139_3:
	addi r3, r9, 1
	jal r0, .LBB139_5
.LBB139_4:
	addi r3, r0, 1
.LBB139_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+8, r3
	beq r7, r0, .LBB139_12
.LBB139_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB139_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB139_7
.LBB139_8:
	addi r4, sp, 4
	addi r4, r4, 11
	addi r7, r0, 1
.LBB139_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB139_11
.LBB139_10:
	addi r3, r8, -1
	stw sp+8, r3
	bgtu r8, r7, .LBB139_9
	jal r0, .LBB139_12
.LBB139_11:
	add r3, r8, r0
.LBB139_12:
	andi r4, r5, 255
	slli r5, r5, 16
	srai r5, r5, 24
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB139_16
.LBB139_13:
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
	ble r1, r11, .LBB139_16
.LBB139_14:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB139_15:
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
	bgt r1, r11, .LBB139_15
.LBB139_16:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end139:
	.size	pli_size_dec, .Lfunc_end139-pli_size_dec
                                        # -- End function
	.globl	pli_size_int                    # -- Begin function pli_size_int
	.p2align	2
	.type	pli_size_int,@function
pli_size_int:                           # @pli_size_int
# %bb.0:
	addi sp, sp, -112
	stw sp+0, lr
	stw sp+108, r11
	stw sp+104, r12
	stw sp+100, r13
	stw sp+96, r14
	add r11, r5, r0
	add r12, r4, r0
	add r13, r3, r0
	addi r3, sp, 4
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	beq r13, r0, .LBB140_3
.LBB140_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 4
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB140_2:
	add r7, r3, r0
	mulhu r3, r3, r4
	srli r3, r3, 3
	mul r8, r3, r5
	sub r8, r7, r8
	ldw r9, sp+8
	addi r10, r9, 1
	stw sp+8, r10
	add r9, r1, r9
	stb r9+0, r8
	bgtu r7, r6, .LBB140_2
.LBB140_3:
	andi r1, r12, 255
	slli r3, r12, 16
	srai r3, r3, 24
	ldw r4, sp+8
	ldw r5, sp+12
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB140_7
.LBB140_4:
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
	ble r1, r11, .LBB140_7
.LBB140_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB140_6:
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
	bgt r1, r11, .LBB140_6
.LBB140_7:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end140:
	.size	pli_size_int, .Lfunc_end140-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB141_4
.LBB141_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 52
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -48
	addi r3, r3, 1
	addi r4, r0, 2
.LBB141_2:
	ldw r5, r1+0
	beq r5, r4, .LBB141_5
.LBB141_3:
	addi r1, r1, -52
	addi r3, r3, -1
	bge r3, r4, .LBB141_2
.LBB141_4:
	add r1, r0, r0
	jal r0, .LBB141_6
.LBB141_5:
	ldw r1, r1+12
.LBB141_6:
	jalr r0, r31, 0
.Lfunc_end141:
	.size	pli_oncode, .Lfunc_end141-pli_oncode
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
	blt r5, r4, .LBB142_6
.LBB142_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -24
	addi r5, r5, 1
	addi r6, r0, 2
.LBB142_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB142_4
.LBB142_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB142_2
	jal r0, .LBB142_6
.LBB142_4:
	ldw r5, r4+0
	beq r5, r0, .LBB142_6
.LBB142_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB142_7
.LBB142_6:
	add r4, r0, r0
.LBB142_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end142:
	.size	pli_onsource, .Lfunc_end142-pli_onsource
                                        # -- End function
	.globl	pli_onchar                      # -- Begin function pli_onchar
	.p2align	2
	.type	pli_onchar,@function
pli_onchar:                             # @pli_onchar
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	addi r4, r0, 1
	blt r5, r4, .LBB143_4
.LBB143_1:
	lui r1, %hi(on_st)
	ldw r6, r1+%lo(on_st)
	addi r1, r5, 1
	addi r7, r0, 52
	mul r5, r5, r7
	add r5, r5, r6
	addi r5, r5, -24
	addi r6, r0, 2
.LBB143_2:
	ldw r7, r5+-24
	beq r7, r6, .LBB143_6
.LBB143_3:
	addi r1, r1, -1
	addi r5, r5, -52
	bgt r1, r4, .LBB143_2
.LBB143_4:
	stw r3+0, r4
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
.LBB143_5:
	jalr r0, r31, 0
.LBB143_6:
	stw r3+0, r4
	ldw r3, r5+0
	lui r1, %hi(.L.str.42)
	addi r1, r1, %lo(.L.str.42)
	beq r3, r0, .LBB143_5
.LBB143_7:
	ldw r6, r5+4
	blt r6, r4, .LBB143_5
.LBB143_8:
	ldw r1, r5+8
	add r1, r3, r1
	jal r0, .LBB143_5
.Lfunc_end143:
	.size	pli_onchar, .Lfunc_end143-pli_onchar
                                        # -- End function
	.globl	pli_onchar_set                  # -- Begin function pli_onchar_set
	.p2align	2
	.type	pli_onchar_set,@function
pli_onchar_set:                         # @pli_onchar_set
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	lui r13, %hi(on_st)
	addi r6, r0, 1
	addi r14, r0, 52
	blt r1, r6, .LBB144_8
.LBB144_1:
	ldw r8, r13+%lo(on_st)
	addi r7, r1, 1
	mul r1, r1, r14
	add r1, r1, r8
	addi r1, r1, -24
	addi r8, r0, 2
.LBB144_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB144_4
.LBB144_3:
	addi r7, r7, -1
	addi r1, r1, -52
	bge r7, r8, .LBB144_2
	jal r0, .LBB144_8
.LBB144_4:
	ldw r7, r1+0
	beq r7, r0, .LBB144_8
.LBB144_5:
	ldw r5, r1+4
	blt r5, r6, .LBB144_10
.LBB144_6:
	blt r4, r6, .LBB144_11
.LBB144_7:
	ldbu r3, r3+0
	jal r0, .LBB144_12
.LBB144_8:
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB144_10
.LBB144_9:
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
	bgt r1, r11, .LBB144_9
.LBB144_10:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB144_11:
	addi r3, r0, 32
.LBB144_12:
	ldw r1, r1+8
	add r1, r7, r1
	stb r1+0, r3
	jal r0, .LBB144_10
.Lfunc_end144:
	.size	pli_onchar_set, .Lfunc_end144-pli_onchar_set
                                        # -- End function
	.globl	pli_onsource_set                # -- Begin function pli_onsource_set
	.p2align	2
	.type	pli_onsource_set,@function
pli_onsource_set:                       # @pli_onsource_set
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r12, %hi(on_n)
	ldw r7, r12+%lo(on_n)
	lui r13, %hi(on_st)
	addi r6, r0, 1
	addi r14, r0, 52
	blt r7, r6, .LBB145_10
.LBB145_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -24
	addi r7, r7, 1
	addi r8, r0, 2
.LBB145_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB145_4
.LBB145_3:
	addi r1, r1, -52
	addi r7, r7, -1
	bge r7, r8, .LBB145_2
	jal r0, .LBB145_10
.LBB145_4:
	ldw r7, r1+0
	beq r7, r0, .LBB145_10
.LBB145_5:
	ldw r5, r1+4
	blt r5, r6, .LBB145_12
.LBB145_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB145_8
.LBB145_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB145_12
.LBB145_8:
	add r7, r5, r0
	bge r6, r4, .LBB145_7
.LBB145_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB145_7
.LBB145_10:
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB145_12
.LBB145_11:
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
	bgt r1, r11, .LBB145_11
.LBB145_12:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end145:
	.size	pli_onsource_set, .Lfunc_end145-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	lui r4, %hi(.L.str.45)
	addi r4, r4, %lo(.L.str.45)
	lui r3, %hi(pli_sysprint+88)
	addi r3, r3, %lo(pli_sysprint+88)
	jal r31, strcpy
	lui r4, %hi(.L.str.46)
	addi r4, r4, %lo(.L.str.46)
	lui r3, %hi(pli_sysin+88)
	addi r3, r3, %lo(pli_sysin+88)
	jal r31, strcpy
	lui r1, %hi(pli_files)
	ldw r3, r1+%lo(pli_files)
	beq r3, r0, .LBB146_4
.LBB146_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB146_5
.LBB146_2:
	ldw r5, r5+244
	beq r5, r0, .LBB146_4
.LBB146_3:
	bne r5, r4, .LBB146_2
	jal r0, .LBB146_5
.LBB146_4:
	lui r4, %hi(pli_sysin+244)
	stw r4+%lo(pli_sysin+244), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB146_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB146_9
.LBB146_6:
	ldw r5, r5+244
	beq r5, r0, .LBB146_8
.LBB146_7:
	bne r5, r4, .LBB146_6
	jal r0, .LBB146_9
.LBB146_8:
	lui r5, %hi(pli_sysprint+244)
	stw r5+%lo(pli_sysprint+244), r3
	stw r1+%lo(pli_files), r4
.LBB146_9:
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end146:
	.size	pli_start, .Lfunc_end146-pli_start
                                        # -- End function
	.globl	pli_main_parm                   # -- Begin function pli_main_parm
	.p2align	2
	.type	pli_main_parm,@function
pli_main_parm:                          # @pli_main_parm
# %bb.0:
	addi sp, sp, -56
	stw sp+0, lr
	stw sp+52, r11
	stw sp+48, r12
	stw sp+44, r13
	stw sp+40, r14
	stw sp+36, r15
	stw sp+32, r16
	stw sp+28, r17
	stw sp+24, r18
	stw sp+20, r19
	stw sp+16, r20
	stw sp+12, r21
	stw sp+8, r22
	stw sp+4, r23
	add r15, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	addi r17, r0, 2
	blt r3, r17, .LBB147_4
.LBB147_1:
	addi r13, r0, 1
	addi r14, r11, 4
	add r16, r13, r0
	add r1, r0, r0
.LBB147_2:
	sgtu r3, r16, r13
	add r18, r1, r3
	ldw r3, r14+0
	jal r31, strlen
	add r1, r18, r1
	addi r16, r16, 1
	addi r14, r14, 4
	bne r12, r16, .LBB147_2
.LBB147_3:
	lui r3, 8
	addi r3, r3, -1
	xor r4, r1, r3
	slt r1, r1, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r18, r1, r3
	jal r0, .LBB147_5
.LBB147_4:
	add r18, r0, r0
.LBB147_5:
	addi r1, r0, -1
	sgt r1, r15, r1
	xor r19, r15, r18
	sub r20, r0, r1
	and r1, r19, r20
	xor r1, r18, r1
	addi r4, r1, 2
	addi r14, r0, 1
	add r3, r14, r0
	jal r31, calloc
	add r13, r1, r0
	bne r1, r0, .LBB147_9
.LBB147_6:
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r0, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r16, r1, r0
	lui r21, %hi(on_n)
	ldw r1, r21+%lo(on_n)
	ble r1, r16, .LBB147_9
.LBB147_7:
	lui r22, %hi(on_st)
	addi r23, r0, 52
.LBB147_8:
	addi r3, r1, -1
	stw r21+%lo(on_n), r3
	ldw r3, r22+%lo(on_st)
	mul r1, r1, r23
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r22+%lo(on_st)
	ldw r3, r21+%lo(on_n)
	mul r3, r3, r23
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r21+%lo(on_n)
	bgt r1, r16, .LBB147_8
.LBB147_9:
	lui r1, %hi(main_parm_len)
	stw r1+%lo(main_parm_len), r0
	blt r12, r17, .LBB147_23
.LBB147_10:
	slt r3, r18, r15
	sub r3, r0, r3
	and r3, r19, r3
	xor r3, r19, r3
	and r3, r3, r20
	xor r3, r18, r3
	add r7, r0, r0
	blt r3, r14, .LBB147_24
.LBB147_11:
	addi r4, r13, 2
	addi r5, r0, 32
	add r7, r0, r0
	jal r0, .LBB147_14
.LBB147_12:
	add r7, r6, r0
	addi r14, r14, 1
	bge r14, r12, .LBB147_24
.LBB147_13:
	bge r7, r3, .LBB147_24
.LBB147_14:
	bltu r14, r17, .LBB147_16
.LBB147_15:
	addi r6, r7, 1
	stw r1+%lo(main_parm_len), r6
	add r7, r13, r7
	stb r7+2, r5
	jal r0, .LBB147_17
.LBB147_16:
	add r6, r7, r0
.LBB147_17:
	slli r7, r14, 2
	add r7, r11, r7
	ldw r8, r7+0
	ldbu r8, r8+0
	beq r8, r0, .LBB147_12
.LBB147_18:
	bge r6, r3, .LBB147_12
.LBB147_19:
	add r9, r4, r6
	add lr, r0, r0
.LBB147_20:
	addi r10, lr, 1
	add r15, r9, lr
	stb r15+0, r8
	ldw r8, r7+0
	add r8, r8, lr
	ldbu r8, r8+1
	beq r8, r0, .LBB147_22
.LBB147_21:
	add r15, r10, r6
	add lr, r10, r0
	blt r15, r3, .LBB147_20
.LBB147_22:
	add r7, r6, r10
	stw r1+%lo(main_parm_len), r7
	addi r14, r14, 1
	blt r14, r12, .LBB147_13
	jal r0, .LBB147_24
.LBB147_23:
	add r7, r0, r0
.LBB147_24:
	sth r13+0, r7
	add r1, r13, r0
	ldw r23, sp+4
	ldw r22, sp+8
	ldw r21, sp+12
	ldw r20, sp+16
	ldw r19, sp+20
	ldw r18, sp+24
	ldw r17, sp+28
	ldw r16, sp+32
	ldw r15, sp+36
	ldw r14, sp+40
	ldw r13, sp+44
	ldw r12, sp+48
	ldw r11, sp+52
	ldw lr, sp+0
	addi sp, sp, 56
	jalr r0, r31, 0
.Lfunc_end147:
	.size	pli_main_parm, .Lfunc_end147-pli_main_parm
                                        # -- End function
	.globl	pli_main_parm_len               # -- Begin function pli_main_parm_len
	.p2align	2
	.type	pli_main_parm_len,@function
pli_main_parm_len:                      # @pli_main_parm_len
# %bb.0:
	lui r1, %hi(main_parm_len)
	ldw r1, r1+%lo(main_parm_len)
	jalr r0, r31, 0
.Lfunc_end148:
	.size	pli_main_parm_len, .Lfunc_end148-pli_main_parm_len
                                        # -- End function
	.globl	pli_finish                      # -- Begin function pli_finish
	.p2align	2
	.type	pli_finish,@function
pli_finish:                             # @pli_finish
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	lui r1, %hi(pli_files)
	ldw r11, r1+%lo(pli_files)
	beq r11, r0, .LBB149_2
.LBB149_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB149_1
.LBB149_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jal r0, fflush
.Lfunc_end149:
	.size	pli_finish, .Lfunc_end149-pli_finish
                                        # -- End function
	.p2align	2                               # -- Begin function end_line
	.type	end_line,@function
end_line:                               # @end_line
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	lui r1, %hi(pli_files)
	ldw r11, r1+%lo(pli_files)
	beq r11, r0, .LBB150_2
.LBB150_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB150_1
.LBB150_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jal r0, fflush
.Lfunc_end150:
	.size	end_line, .Lfunc_end150-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB151_5
.LBB151_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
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
	ble r1, r11, .LBB151_4
.LBB151_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB151_3:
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
	bgt r1, r11, .LBB151_3
.LBB151_4:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB151_5:
	jalr r0, r31, 0
.Lfunc_end151:
	.size	pli_end_main, .Lfunc_end151-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end152:
	.size	pli_retc, .Lfunc_end152-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end153:
	.size	pli_retv, .Lfunc_end153-pli_retv
                                        # -- End function
	.globl	pli_dump                        # -- Begin function pli_dump
	.p2align	2
	.type	pli_dump,@function
pli_dump:                               # @pli_dump
# %bb.0:
	addi sp, sp, -188
	stw sp+0, lr
	stw sp+4, fp
	stw sp+184, r11
	stw sp+180, r12
	stw sp+176, r13
	stw sp+172, r14
	stw sp+168, r15
	stw sp+164, r16
	stw sp+160, r17
	stw sp+156, r18
	stw sp+152, r19
	stw sp+148, r20
	stw sp+144, r21
	stw sp+140, r22
	stw sp+136, r23
	stw sp+132, r24
	stw sp+128, r25
	stw sp+124, r26
	stw sp+120, r27
	stw sp+116, r28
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
	stw sp+12, r14
	stw sp+32, r1
	bne r14, r23, .LBB154_17
.LBB154_1:
	add r12, r6, r0
	lui r16, %hi(.L.str.51)
	addi r16, r16, %lo(.L.str.51)
	blt r6, r19, .LBB154_18
.LBB154_2:
	add r17, r5, r0
	stw sp+28, r20
	addi r22, r0, 78
	addi r24, r0, 70
	addi r25, r0, 84
	addi r26, r0, 69
	addi r27, r0, 83
	addi r28, r0, 67
	add r14, r0, r0
	add fp, r19, r0
	add r11, r19, r0
	jal r0, .LBB154_6
.LBB154_3:
	add r3, r0, r0
.LBB154_4:
	seq r1, r1, r28
	sub r1, r0, r1
	ldw r4, sp+32
	and r1, r4, r1
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r4, r1
	stw sp+32, r4
.LBB154_5:
	addi r14, r14, 1
	bge r14, r12, .LBB154_19
.LBB154_6:
	add r1, r17, r14
	ldbu r3, r1+0
	jal r31, toupper
	add r18, r1, r0
	beq r1, r22, .LBB154_10
.LBB154_7:
	add r1, r18, r0
	beq r1, r24, .LBB154_12
.LBB154_8:
	bne r1, r25, .LBB154_13
.LBB154_9:
	sne r11, r18, r22
	jal r0, .LBB154_5
.LBB154_10:
	addi r20, r14, 1
	add r1, r22, r0
	add r3, r19, r0
	bge r20, r12, .LBB154_4
.LBB154_11:
	add r1, r17, r20
	ldbu r3, r1+0
	jal r31, toupper
	add r14, r20, r0
	bne r1, r24, .LBB154_8
.LBB154_12:
	sne fp, r18, r22
	jal r0, .LBB154_5
.LBB154_13:
	beq r18, r22, .LBB154_3
.LBB154_14:
	beq r1, r26, .LBB154_16
.LBB154_15:
	add r3, r19, r0
	bne r1, r27, .LBB154_4
.LBB154_16:
	stw sp+32, r19
	jal r0, .LBB154_5
.LBB154_17:
	lui r16, %hi(.L.str.53)
	addi r16, r16, %lo(.L.str.53)
.LBB154_18:
	add r18, r0, r0
	add r17, r0, r0
	jal r0, .LBB154_20
.LBB154_19:
	addi r1, r0, 0
	seq r18, r11, r1
	seq r17, fp, r1
	ldw r14, sp+12
	ldw r20, sp+28
.LBB154_20:
	add r3, r16, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB154_23
.LBB154_21:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r12, sp, 36
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r16, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB154_23
.LBB154_22:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB154_24
.LBB154_23:
	add r3, r16, r0
.LBB154_24:
	seq r1, r14, r23
	slli r1, r1, 2
	lui r4, %hi(dump_used)
	addi r4, r4, %lo(dump_used)
	add r11, r1, r4
	ldw r1, r11+0
	addi r22, r0, 0
	seq r1, r1, r22
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	lui r5, %hi(.L.str.55)
	addi r5, r5, %lo(.L.str.55)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r31, fopen
	beq r1, r0, .LBB154_63
.LBB154_25:
	add r12, r1, r0
	stw r11+0, r19
	stw sp+16, r17
	bne r14, r23, .LBB154_28
.LBB154_26:
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	lui r5, %hi(.L.str.51)
	addi r5, r5, %lo(.L.str.51)
	add r3, r12, r0
	add r6, r21, r0
	jal r31, fprintf
	blt r13, r19, .LBB154_30
.LBB154_27:
	addi r4, r0, 1
	add r3, r20, r0
	add r5, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	stw sp+8, r21
	beq r18, r0, .LBB154_31
	jal r0, .LBB154_32
.LBB154_28:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r6, r1+0
	blt r15, r0, .LBB154_62
.LBB154_29:
	addi r1, r0, 127
	sltu r1, r15, r1
	sub r1, r0, r1
	xori r3, r15, 127
	and r1, r3, r1
	xori r5, r1, 127
	lui r4, %hi(.L.str.58)
	addi r4, r4, %lo(.L.str.58)
	add r3, r12, r0
	add r7, r21, r0
	jal r31, fprintf
.LBB154_30:
	stw sp+8, r21
	bne r18, r0, .LBB154_32
.LBB154_31:
	lui r4, %hi(.L.str.59)
	addi r4, r4, %lo(.L.str.59)
	add r3, r12, r0
	jal r31, fprintf
.LBB154_32:
	lui r4, %hi(.L.str.60)
	addi r4, r4, %lo(.L.str.60)
	add r3, r12, r0
	jal r31, fprintf
	lui r1, %hi(on_n)
	ldw r13, r1+%lo(on_n)
	lui r18, %hi(pli_files)
	addi r18, r18, %lo(pli_files)
	blt r13, r19, .LBB154_47
.LBB154_33:
	lui r23, %hi(on_st)
	ldw r1, r23+%lo(on_st)
	addi r24, r0, 52
	addi r25, r0, 15
	lui r3, %hi(io_names)
	addi r3, r3, %lo(io_names)
	stw sp+24, r3
	lui r3, %hi(.L.str.61)
	addi r3, r3, %lo(.L.str.61)
	stw sp+20, r3
	addi r27, r0, 11
	lui r3, %hi(.L.str.62)
	addi r3, r3, %lo(.L.str.62)
	stw sp+28, r3
	addi r20, r0, -15
	lui r28, %hi(cond_names)
	addi r28, r28, %lo(cond_names)
	lui r15, %hi(.L.str.63)
	addi r15, r15, %lo(.L.str.63)
	lui r21, %hi(.L.str.65)
	addi r21, r21, %lo(.L.str.65)
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	xor fp, r3, r21
	lui r17, %hi(.L.str.66)
	addi r17, r17, %lo(.L.str.66)
	xor r26, r3, r17
	lui r16, %hi(.L.str.64)
	addi r16, r16, %lo(.L.str.64)
	jal r0, .LBB154_37
.LBB154_34:
	add r3, r12, r0
	ldw r4, sp+28
.LBB154_35:
	jal r31, fprintf
	ldw r1, r23+%lo(on_st)
	add r1, r1, r14
	ldw r1, r1+12
	andi r3, r1, 2
	seq r3, r3, r22
	sub r3, r0, r3
	and r3, fp, r3
	xor r5, r21, r3
	andi r1, r1, 1
	seq r1, r1, r22
	sub r1, r0, r1
	and r1, r26, r1
	xor r6, r17, r1
	add r3, r12, r0
	add r4, r16, r0
	jal r31, fprintf
	ldw r1, r23+%lo(on_st)
.LBB154_36:
	ble r11, r19, .LBB154_47
.LBB154_37:
	add r11, r13, r0
	addi r13, r13, -1
	mul r14, r13, r24
	add r3, r1, r14
	ldw r4, r3+4
	bne r4, r19, .LBB154_36
.LBB154_38:
	ldw r1, r3+8
	blt r1, r25, .LBB154_44
.LBB154_39:
	add r4, r18, r0
.LBB154_40:
	ldw r3, r4+0
	beq r3, r0, .LBB154_44
.LBB154_41:
	addi r5, r3, 236
	addi r4, r3, 244
	bgtu r5, r1, .LBB154_40
.LBB154_42:
	bleu r4, r1, .LBB154_40
.LBB154_43:
	sub r1, r1, r5
	slli r1, r1, 2
	ldw r4, sp+24
	add r1, r1, r4
	ldw r5, r1+0
	addi r6, r3, 88
	add r3, r12, r0
	ldw r4, sp+20
	jal r0, .LBB154_35
.LBB154_44:
	beq r1, r27, .LBB154_34
.LBB154_45:
	addi r3, r1, -15
	bleu r3, r20, .LBB154_34
.LBB154_46:
	slli r1, r1, 2
	add r1, r1, r28
	ldw r5, r1+0
	add r3, r12, r0
	add r4, r15, r0
	jal r0, .LBB154_35
.LBB154_47:
	ldw r1, sp+16
	bne r1, r0, .LBB154_60
.LBB154_48:
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	add r3, r12, r0
	jal r31, fprintf
	ldw r23, r18+0
	beq r23, r0, .LBB154_60
.LBB154_49:
	lui r11, 2
	lui r24, %hi(.L.str.70)
	addi r24, r24, %lo(.L.str.70)
	lui r1, %hi(.L.str.71)
	addi r1, r1, %lo(.L.str.71)
	xor r25, r1, r24
	lui r26, %hi(.L.str.69)
	addi r26, r26, %lo(.L.str.69)
	lui r27, %hi(.L.str.73)
	addi r27, r27, %lo(.L.str.73)
	lui r1, %hi(.L.str.74)
	addi r1, r1, %lo(.L.str.74)
	xor r28, r1, r27
	lui fp, %hi(.L.str.72)
	addi fp, fp, %lo(.L.str.72)
	lui r13, %hi(.L.str.68)
	addi r13, r13, %lo(.L.str.68)
	addi r14, r0, 10
	lui r1, %hi(.L.str.80)
	addi r1, r1, %lo(.L.str.80)
	stw sp+16, r1
	lui r20, %hi(.L.str.77)
	addi r20, r20, %lo(.L.str.77)
	lui r1, %hi(.L.str.78)
	addi r1, r1, %lo(.L.str.78)
	xor r1, r1, r20
	stw sp+28, r1
	lui r21, %hi(.L.str.79)
	addi r21, r21, %lo(.L.str.79)
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	xor r1, r1, r21
	stw sp+24, r1
	lui r1, %hi(.L.str.76)
	addi r1, r1, %lo(.L.str.76)
	stw sp+20, r1
	lui r17, %hi(.L.str.75)
	addi r17, r17, %lo(.L.str.75)
	jal r0, .LBB154_52
.LBB154_50:
	add r3, r14, r0
	add r4, r12, r0
	jal r31, fputc
.LBB154_51:
	ldw r23, r23+244
	beq r23, r0, .LBB154_60
.LBB154_52:
	ldw r1, r23+72
	beq r1, r0, .LBB154_51
.LBB154_53:
	ldw r15, r23+80
	addi r18, r23, 88
	and r1, r15, r11
	seq r1, r1, r22
	andi r16, r15, 2
	seq r3, r16, r22
	sub r3, r0, r3
	and r3, r25, r3
	xor r3, r24, r3
	xor r3, r3, r26
	sub r1, r0, r1
	and r1, r3, r1
	xor r6, r26, r1
	andi r1, r15, 16
	seq r1, r1, r22
	andi r3, r15, 8
	seq r3, r3, r22
	sub r3, r0, r3
	and r3, r28, r3
	xor r3, r27, r3
	xor r3, r3, fp
	sub r1, r0, r1
	and r1, r3, r1
	xor r7, fp, r1
	add r3, r12, r0
	add r4, r13, r0
	add r5, r18, r0
	jal r31, fprintf
	andi r1, r15, 32
	bne r1, r0, .LBB154_56
.LBB154_54:
	bne r16, r0, .LBB154_57
.LBB154_55:
	ldw r3, r23+120
	bne r3, r0, .LBB154_58
	jal r0, .LBB154_50
.LBB154_56:
	ldw r5, r23+4
	ldw r6, r23+8
	add r3, r12, r0
	add r4, r17, r0
	jal r31, fprintf
	beq r16, r0, .LBB154_55
.LBB154_57:
	andi r1, r15, 128
	seq r1, r1, r22
	sub r1, r0, r1
	ldw r3, sp+28
	and r1, r3, r1
	xor r5, r20, r1
	andi r1, r15, 256
	seq r1, r1, r22
	sub r1, r0, r1
	ldw r3, sp+24
	and r1, r3, r1
	xor r6, r21, r1
	ldw r1, r23+188
	addi r7, r1, 1
	add r3, r12, r0
	ldw r4, sp+20
	jal r31, fprintf
	ldw r3, r23+120
	beq r3, r0, .LBB154_50
.LBB154_58:
	add r4, r18, r0
	jal r31, strcmp
	beq r1, r0, .LBB154_50
.LBB154_59:
	ldw r5, r23+120
	add r3, r12, r0
	ldw r4, sp+16
	jal r31, fprintf
	jal r0, .LBB154_50
.LBB154_60:
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	add r3, r12, r0
	jal r31, fclose
	ldw r1, sp+32
	bne r1, r0, .LBB154_66
.LBB154_61:
	ldw r28, sp+116
	ldw r27, sp+120
	ldw r26, sp+124
	ldw r25, sp+128
	ldw r24, sp+132
	ldw r23, sp+136
	ldw r22, sp+140
	ldw r21, sp+144
	ldw r20, sp+148
	ldw r19, sp+152
	ldw r18, sp+156
	ldw r17, sp+160
	ldw r16, sp+164
	ldw r15, sp+168
	ldw r14, sp+172
	ldw r13, sp+176
	ldw r12, sp+180
	ldw r11, sp+184
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 188
	jalr r0, r31, 0
.LBB154_62:
	lui r4, %hi(.L.str.57)
	addi r4, r4, %lo(.L.str.57)
	add r3, r12, r0
	add r5, r6, r0
	add r6, r21, r0
	jal r31, fprintf
	stw sp+8, r21
	beq r18, r0, .LBB154_31
	jal r0, .LBB154_32
.LBB154_63:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	addi r3, sp, 36
	add r6, r16, r0
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r19, .LBB154_65
.LBB154_64:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB154_65:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.162)
	addi r4, r4, %lo(.L.str.162)
	addi r5, sp, 36
	add r6, r21, r0
	jal r0, .LBB154_69
.LBB154_66:
	ldw r1, sp+12
	slli r1, r1, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
	addi r3, sp, 36
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r11, %hi(stderr)
	blt r1, r19, .LBB154_68
.LBB154_67:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB154_68:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.162)
	addi r4, r4, %lo(.L.str.162)
	addi r5, sp, 36
	ldw r6, sp+8
.LBB154_69:
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end154:
	.size	pli_dump, .Lfunc_end154-pli_dump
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
.Lfunc_end155:
	.size	pli_ckpt, .Lfunc_end155-pli_ckpt
                                        # -- End function
	.globl	pli_restart                     # -- Begin function pli_restart
	.p2align	2
	.type	pli_restart,@function
pli_restart:                            # @pli_restart
# %bb.0:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r11, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r12, %hi(stderr)
	blt r1, r3, .LBB156_2
.LBB156_1:
	ldw r4, r12+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB156_2:
	ldw r3, r12+%lo(stderr)
	lui r4, %hi(.L.str.162)
	addi r4, r4, %lo(.L.str.162)
	lui r5, %hi(.L.str.82)
	addi r5, r5, %lo(.L.str.82)
	add r6, r11, r0
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end156:
	.size	pli_restart, .Lfunc_end156-pli_restart
                                        # -- End function
	.globl	pli_stop                        # -- Begin function pli_stop
	.p2align	2
	.type	pli_stop,@function
pli_stop:                               # @pli_stop
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	add r4, r3, r0
	lui r1, %hi(pli_rc)
	ldw r3, r1+%lo(pli_rc)
	addi r5, r0, 4
	jal r31, terminate
.Lfunc_end157:
	.size	pli_stop, .Lfunc_end157-pli_stop
                                        # -- End function
	.p2align	2                               # -- Begin function terminate
	.type	terminate,@function
terminate:                              # @terminate
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r1, r4, r0
	add r11, r3, r0
	lui r3, %hi(finishing)
	ldbu r4, r3+%lo(finishing)
	bne r4, r0, .LBB158_4
.LBB158_1:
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
	ble r1, r12, .LBB158_4
.LBB158_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB158_3:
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
	bgt r1, r12, .LBB158_3
.LBB158_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end158:
	.size	terminate, .Lfunc_end158-terminate
                                        # -- End function
	.globl	pli_alloc                       # -- Begin function pli_alloc
	.p2align	2
	.type	pli_alloc,@function
pli_alloc:                              # @pli_alloc
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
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
	bne r1, r0, .LBB159_4
.LBB159_1:
	lui r7, %hi(.L.str.83)
	addi r7, r7, %lo(.L.str.83)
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
	ble r1, r12, .LBB159_4
.LBB159_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB159_3:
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
	bgt r1, r12, .LBB159_3
.LBB159_4:
	add r1, r11, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end159:
	.size	pli_alloc, .Lfunc_end159-pli_alloc
                                        # -- End function
	.globl	pli_free                        # -- Begin function pli_free
	.p2align	2
	.type	pli_free,@function
pli_free:                               # @pli_free
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r3, r0
	bne r3, r0, .LBB160_4
.LBB160_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.84)
	addi r7, r7, %lo(.L.str.84)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB160_4
.LBB160_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB160_3:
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
	bgt r1, r12, .LBB160_3
.LBB160_4:
	add r3, r11, r0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jal r0, free
.Lfunc_end160:
	.size	pli_free, .Lfunc_end160-pli_free
                                        # -- End function
	.globl	pli_ctl_alloc                   # -- Begin function pli_ctl_alloc
	.p2align	2
	.type	pli_ctl_alloc,@function
pli_ctl_alloc:                          # @pli_ctl_alloc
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
	add r12, r6, r0
	add r11, r3, r0
	add r13, r5, r4
	blt r5, r0, .LBB161_2
.LBB161_1:
	addi r1, r0, -1
	bgt r13, r1, .LBB161_5
.LBB161_2:
	lui r7, %hi(.L.str.85)
	addi r7, r7, %lo(.L.str.85)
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
	ble r1, r14, .LBB161_5
.LBB161_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB161_4:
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
	bgt r1, r14, .LBB161_4
.LBB161_5:
	add r3, r13, r0
	add r4, r12, r0
	jal r31, pli_alloc
	ldw r3, r11+0
	stw r1+0, r3
	stw r11+0, r1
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
.Lfunc_end161:
	.size	pli_ctl_alloc, .Lfunc_end161-pli_ctl_alloc
                                        # -- End function
	.globl	pli_ctl_cur                     # -- Begin function pli_ctl_cur
	.p2align	2
	.type	pli_ctl_cur,@function
pli_ctl_cur:                            # @pli_ctl_cur
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r3, r0
	ldw r1, r3+0
	bne r1, r0, .LBB162_4
.LBB162_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.86)
	addi r7, r7, %lo(.L.str.86)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB162_4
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
	bgt r1, r12, .LBB162_3
.LBB162_4:
	ldw r1, r11+0
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.Lfunc_end162:
	.size	pli_ctl_cur, .Lfunc_end162-pli_ctl_cur
                                        # -- End function
	.globl	pli_ctl_free                    # -- Begin function pli_ctl_free
	.p2align	2
	.type	pli_ctl_free,@function
pli_ctl_free:                           # @pli_ctl_free
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+0
	beq r3, r0, .LBB163_2
.LBB163_1:
	ldw r4, r3+0
	stw r1+0, r4
	jal r0, free
.LBB163_2:
	jalr r0, r31, 0
.Lfunc_end163:
	.size	pli_ctl_free, .Lfunc_end163-pli_ctl_free
                                        # -- End function
	.globl	pli_ctl_count                   # -- Begin function pli_ctl_count
	.p2align	2
	.type	pli_ctl_count,@function
pli_ctl_count:                          # @pli_ctl_count
# %bb.0:
	addi r1, r0, -1
.LBB164_1:
	ldw r3, r3+0
	addi r1, r1, 1
	bne r3, r0, .LBB164_1
.LBB164_2:
	jalr r0, r31, 0
.Lfunc_end164:
	.size	pli_ctl_count, .Lfunc_end164-pli_ctl_count
                                        # -- End function
	.globl	pli_area_alloc                  # -- Begin function pli_area_alloc
	.p2align	2
	.type	pli_area_alloc,@function
pli_area_alloc:                         # @pli_area_alloc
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
	ble r3, r4, .LBB165_5
.LBB165_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.87)
	addi r13, r13, %lo(.L.str.87)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 52
	jal r0, .LBB165_3
.LBB165_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB165_5
.LBB165_3:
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
	ble r1, r16, .LBB165_2
.LBB165_4:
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
	bgt r1, r16, .LBB165_4
	jal r0, .LBB165_2
.LBB165_5:
	stw r11+4, r3
	add r1, r11, r1
	addi r1, r1, 8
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
.Lfunc_end165:
	.size	pli_area_alloc, .Lfunc_end165-pli_area_alloc
                                        # -- End function
	.globl	pli_area_free                   # -- Begin function pli_area_free
	.p2align	2
	.type	pli_area_free,@function
pli_area_free:                          # @pli_area_free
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
	sub r1, r4, r3
	addi r14, r1, -8
	blt r14, r0, .LBB166_2
.LBB166_1:
	ldw r1, r11+0
	blt r14, r1, .LBB166_5
.LBB166_2:
	lui r7, %hi(.L.str.88)
	addi r7, r7, %lo(.L.str.88)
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
	ble r1, r13, .LBB166_5
.LBB166_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB166_4:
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
	bgt r1, r13, .LBB166_4
.LBB166_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB166_7
.LBB166_6:
	stw r11+4, r14
.LBB166_7:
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
.Lfunc_end166:
	.size	pli_area_free, .Lfunc_end166-pli_area_free
                                        # -- End function
	.globl	pli_replicate                   # -- Begin function pli_replicate
	.p2align	2
	.type	pli_replicate,@function
pli_replicate:                          # @pli_replicate
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	mul r14, r5, r4
	bge r4, r14, .LBB167_3
.LBB167_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB167_2:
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
	blt r11, r14, .LBB167_2
.LBB167_3:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end167:
	.size	pli_replicate, .Lfunc_end167-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end168:
	.size	pli_area_init, .Lfunc_end168-pli_area_init
                                        # -- End function
	.globl	pli_area_copy                   # -- Begin function pli_area_copy
	.p2align	2
	.type	pli_area_copy,@function
pli_area_copy:                          # @pli_area_copy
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
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	ldw r5, r4+4
	ldw r1, r3+0
	ble r5, r1, .LBB169_5
.LBB169_1:
	lui r14, %hi(.L.str.89)
	addi r14, r14, %lo(.L.str.89)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 52
	jal r0, .LBB169_3
.LBB169_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB169_5
.LBB169_3:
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
	ble r1, r17, .LBB169_2
.LBB169_4:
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
	bgt r1, r17, .LBB169_4
	jal r0, .LBB169_2
.LBB169_5:
	addi r3, r11, 8
	addi r4, r12, 8
	jal r31, memmove
	ldw r1, r12+4
	stw r11+4, r1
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
.Lfunc_end169:
	.size	pli_area_copy, .Lfunc_end169-pli_area_copy
                                        # -- End function
	.globl	pli_select_error                # -- Begin function pli_select_error
	.p2align	2
	.type	pli_select_error,@function
pli_select_error:                       # @pli_select_error
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r5, r3, r0
	lui r7, %hi(.L.str.90)
	addi r7, r7, %lo(.L.str.90)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB170_3
.LBB170_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB170_2:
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
	bgt r1, r11, .LBB170_2
.LBB170_3:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end170:
	.size	pli_select_error, .Lfunc_end170-pli_select_error
                                        # -- End function
	.globl	pli_no_return                   # -- Begin function pli_no_return
	.p2align	2
	.type	pli_no_return,@function
pli_no_return:                          # @pli_no_return
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(sort_e15)
	ldw r1, r1+%lo(sort_e15)
	beq r1, r0, .LBB171_2
.LBB171_1:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r3, r0, 12
	bne r1, r3, .LBB171_6
.LBB171_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r7, %hi(.L.str.91)
	addi r7, r7, %lo(.L.str.91)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB171_5
.LBB171_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB171_4:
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
	bgt r1, r11, .LBB171_4
.LBB171_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB171_6:
	jalr r0, r31, 0
.Lfunc_end171:
	.size	pli_no_return, .Lfunc_end171-pli_no_return
                                        # -- End function
	.globl	pli_eout_int                    # -- Begin function pli_eout_int
	.p2align	2
	.type	pli_eout_int,@function
pli_eout_int:                           # @pli_eout_int
# %bb.0:
	addi sp, sp, -340
	stw sp+0, lr
	stw sp+336, r11
	stw sp+332, r12
	stw sp+328, r13
	stw sp+324, r14
	stw sp+320, r15
	stw sp+316, r16
	stw sp+312, r17
	stw sp+308, r18
	stw sp+304, r19
	stw sp+300, r20
	add r14, r7, r0
	add r13, r6, r0
	add r1, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	ldw r3, r3+164
	addi r3, r3, 1
	stw r12+164, r3
	srli r3, r5, 31
	stw sp+116, r3
	stw sp+120, r0
	srai r5, r5, 31
	beq r1, r0, .LBB172_3
.LBB172_1:
	xor r3, r1, r5
	sub r6, r3, r5
	addi r3, sp, 116
	addi r3, r3, 12
	lui r8, 838861
	addi r4, r8, -819
	addi r7, r0, -4
	addi r8, r8, -820
	addi r9, r0, 9
	addi r10, r0, 0
	add lr, r0, r0
.LBB172_2:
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
	ldw r18, sp+120
	addi r19, r18, 1
	stw sp+120, r19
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
	bne r17, r0, .LBB172_2
.LBB172_3:
	stw sp+124, r0
	addi r3, sp, 68
	add r4, r1, r0
	add r6, r13, r0
	add r7, r0, r0
	jal r31, fix_chars
	add r15, r1, r0
	addi r16, sp, 208
	addi r4, sp, 116
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+212
	addi r4, r0, 1
	blt r5, r4, .LBB172_6
.LBB172_4:
	addi r1, sp, 208
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB172_5:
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
	bgtu r8, r4, .LBB172_5
	jal r0, .LBB172_7
.LBB172_6:
	add r1, r0, r0
	add r3, r0, r0
.LBB172_7:
	addi r5, r0, 64
	slt r5, r14, r5
	sub r5, r0, r5
	xori r6, r14, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 4
	blt r14, r4, .LBB172_10
.LBB172_8:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB172_9:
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
	bne r4, r10, .LBB172_9
.LBB172_10:
	addi sp, sp, -12
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r13
	addi r5, sp, 128
	addi r6, sp, 80
	addi r8, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r7, r15, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 12
	ldw r20, sp+300
	ldw r19, sp+304
	ldw r18, sp+308
	ldw r17, sp+312
	ldw r16, sp+316
	ldw r15, sp+320
	ldw r14, sp+324
	ldw r13, sp+328
	ldw r12, sp+332
	ldw r11, sp+336
	ldw lr, sp+0
	addi sp, sp, 340
	jalr r0, r31, 0
.Lfunc_end172:
	.size	pli_eout_int, .Lfunc_end172-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI173_0,@object
.LCPI173_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI173_0, 8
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
	addi sp, sp, -1596
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1600, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1596, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1592, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1588, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1584, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1580, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1576, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1572, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1568, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1564, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1560, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1556, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1552, r23
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1548, r24
	ldw r1, r4+0
	addi r1, r1, -1
	addi r22, r0, 5
	bleu r1, r22, .LBB173_1
	jal r0, .LBB173_251
.LBB173_1:
	add r16, r7, r0
	add r17, r6, r0
	add r13, r5, r0
	add r11, r3, r0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1608
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1604
	ldw r18, r4+4
	ldw r19, r4+8
	ldw r12, r4+20
	slli r1, r1, 2
	lui r3, %hi(.LJTI173_0)
	addi r3, r3, %lo(.LJTI173_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB173_2:
	addi r14, r0, 0
	sgt r16, r19, r14
	sub r1, r0, r16
	and r15, r19, r1
	ldw r1, r13+0
	beq r1, r0, .LBB173_78
.LBB173_3:
	ldw r3, r13+4
	addi r1, r0, 1
	blt r3, r1, .LBB173_94
.LBB173_4:
	addi r1, r13, 12
	addi r4, r3, -1
.LBB173_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r17, r4, r14
	bne r4, r0, .LBB173_7
.LBB173_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB173_5
.LBB173_7:
	ldw r1, r13+8
	ble r1, r15, .LBB173_101
	jal r0, .LBB173_95
.LBB173_8:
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
	slt r4, r1, r18
	sub r4, r0, r4
	xor r5, r1, r18
	and r4, r5, r4
	xor r4, r18, r4
	addi r6, r0, 0
	slt r6, r18, r6
	xor r1, r1, r4
	sub r6, r0, r6
	and r1, r1, r6
	xor r16, r4, r1
	and r1, r5, r6
	xor r13, r18, r1
	blt r16, r3, .LBB173_74
.LBB173_9:
	add r15, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.143)
	addi r18, r18, %lo(.L.str.143)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB173_11
.LBB173_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB173_75
.LBB173_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB173_13
.LBB173_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB173_10
.LBB173_13:
	slli r3, r3, 1
	bge r1, r14, .LBB173_12
.LBB173_14:
	add r5, r15, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB173_12
.LBB173_15:
	add r23, r10, r0
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	add r14, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB173_64
.LBB173_16:
	addi r3, r0, 87
	addi r18, r0, 57
	addi r19, r0, 65
	addi r22, r0, 88
	addi r4, r0, 97
	addi r5, r0, 120
	add r7, r0, r0
	add r6, r0, r0
	jal r0, .LBB173_18
.LBB173_17:
	addi r6, r6, 1
	beq r14, r6, .LBB173_46
.LBB173_18:
	add r8, r15, r6
	ldbu r8, r8+0
	ble r8, r3, .LBB173_22
.LBB173_19:
	add r7, r1, r0
	beq r8, r22, .LBB173_17
.LBB173_20:
	add r7, r1, r0
	beq r8, r4, .LBB173_17
.LBB173_21:
	add r7, r1, r0
	beq r8, r5, .LBB173_17
	jal r0, .LBB173_64
.LBB173_22:
	beq r8, r18, .LBB173_17
.LBB173_23:
	add r7, r1, r0
	beq r8, r19, .LBB173_17
	jal r0, .LBB173_64
.LBB173_24:
	addi r1, r0, 0
	slt r1, r18, r1
	xor r3, r16, r18
	sub r1, r0, r1
	and r1, r3, r1
	xor r14, r18, r1
	xor r1, r16, r14
	slt r3, r16, r14
	sub r3, r0, r3
	and r1, r1, r3
	xor r15, r14, r1
	addi r12, r0, 1
	blt r15, r12, .LBB173_30
.LBB173_25:
	addi r18, r0, 2
	jal r0, .LBB173_27
.LBB173_26:
	ble r15, r0, .LBB173_30
.LBB173_27:
	ldbu r4, r17+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r17, r17, 1
	addi r15, r15, -1
	ldw r1, r11+168
	beq r1, r18, .LBB173_26
.LBB173_28:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r15
	slt r1, r1, r15
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r15, r1
	blt r13, r12, .LBB173_26
.LBB173_29:
	ldw r6, r11+84
	add r3, r17, r0
	add r4, r12, r0
	add r5, r13, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r13
	stw r11+0, r1
	add r17, r17, r13
	sub r15, r15, r13
	jal r0, .LBB173_26
.LBB173_30:
	bgt r14, r16, .LBB173_31
	jal r0, .LBB173_251
.LBB173_31:
	sub r13, r14, r16
	addi r12, r0, 32
.LBB173_32:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB173_32
	jal r0, .LBB173_251
.LBB173_33:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1612
	lui r16, %hi(.LCPI173_0)
	addi r16, r16, %lo(.LCPI173_0)
	add r17, r10, r0
	beq r10, r0, .LBB173_79
.LBB173_34:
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
	lui r5, %hi(.L.str.184)
	addi r5, r5, %lo(.L.str.184)
	addi r14, sp, 48
	addi r4, r0, 64
	add r3, r14, r0
	jal r31, snprintf
	addi r3, r14, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB173_36
.LBB173_35:
	addi r3, r3, 1
.LBB173_36:
	ldbu r6, r3+-1
	beq r6, r1, .LBB173_35
.LBB173_37:
	beq r6, r0, .LBB173_44
.LBB173_38:
	beq r6, r4, .LBB173_44
.LBB173_39:
	addi r7, r5, 1
	addi r8, sp, 8
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB173_35
.LBB173_40:
	ldw r1, r11+168
	beq r1, r0, .LBB173_83
.LBB173_41:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.183)
	addi r7, r7, %lo(.L.str.183)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB173_42
	jal r0, .LBB173_251
.LBB173_42:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB173_43:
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
	bgt r1, r11, .LBB173_43
	jal r0, .LBB173_251
.LBB173_44:
	addi r1, sp, 8
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB173_126
.LBB173_45:
	jal r31, atoi
	add r14, r1, r0
	add r1, r17, r0
	jal r0, .LBB173_140
.LBB173_46:
	beq r7, r0, .LBB173_64
.LBB173_47:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1380, r16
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
	jal r0, .LBB173_50
.LBB173_48:
	ldbu r1, r16+0
	beq r1, r0, .LBB173_169
.LBB173_49:
	ldw r6, r20+%lo(io_line)
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1124
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1380
	add r5, r12, r0
	jal r31, conv_retry
	bne r1, r0, .LBB173_50
	jal r0, .LBB173_251
.LBB173_50:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r1, r3+1380
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	ldw r3, r4+1124
	add r4, r0, r0
	jal r0, .LBB173_52
.LBB173_51:
	addi r6, sp, 48
	add r6, r6, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r13, r4, .LBB173_54
.LBB173_52:
	add r5, r17, r0
	bge r4, r1, .LBB173_51
.LBB173_53:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB173_51
.LBB173_54:
	add r1, r0, r0
	jal r0, .LBB173_57
.LBB173_55:
	addi r3, r4, -91
	andi r3, r3, 255
	bltu r3, r21, .LBB173_49
.LBB173_56:
	addi r1, r1, 1
	beq r14, r1, .LBB173_48
.LBB173_57:
	add r3, r15, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB173_49
.LBB173_58:
	andi r5, r3, 223
	beq r5, r22, .LBB173_56
.LBB173_59:
	addi r4, sp, 48
	add r4, r4, r1
	ldbu r4, r4+0
	beq r4, r17, .LBB173_56
.LBB173_60:
	beq r5, r19, .LBB173_55
.LBB173_61:
	bne r3, r18, .LBB173_56
.LBB173_62:
	andi r3, r4, 254
	beq r3, r23, .LBB173_56
.LBB173_63:
	andi r3, r4, 248
	beq r3, r24, .LBB173_56
	jal r0, .LBB173_49
.LBB173_64:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB173_90
.LBB173_65:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB173_92
.LBB173_66:
	bne r23, r0, .LBB173_68
.LBB173_67:
	add r3, r13, r0
	jal r31, dec_to_dbl
	add r20, r1, r0
	add r21, r2, r0
.LBB173_68:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	addi r4, sp, 48
	add r5, r20, r0
	add r6, r21, r0
	jal r31, pic_fedit
	bne r1, r0, .LBB173_71
.LBB173_69:
	beq r12, r0, .LBB173_71
.LBB173_70:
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
	addi r4, sp, 48
	add r5, r20, r0
	add r6, r21, r0
	jal r31, pic_fedit
.LBB173_71:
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
	bgeu r4, r5, .LBB173_127
.LBB173_72:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB173_127
.LBB173_73:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB173_128
.LBB173_74:
	add r16, r0, r0
.LBB173_75:
	bgt r13, r16, .LBB173_76
	jal r0, .LBB173_251
.LBB173_76:
	sub r13, r13, r16
	addi r12, r0, 32
.LBB173_77:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB173_77
	jal r0, .LBB173_251
.LBB173_78:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r15, .LBB173_101
	jal r0, .LBB173_95
.LBB173_79:
	addi r3, sp, 48
	addi r5, r0, 92
	add r4, r13, r0
	jal r31, memcpy
	ldw r4, sp+52
	addi r5, r0, 1
	blt r4, r5, .LBB173_134
.LBB173_80:
	addi r1, sp, 48
	addi r6, r1, 11
	add r1, r17, r0
.LBB173_81:
	add r3, r4, r0
	addi r4, r4, -1
	add r7, r6, r3
	ldbu r7, r7+0
	bne r7, r0, .LBB173_136
.LBB173_82:
	stw sp+52, r4
	bgtu r3, r5, .LBB173_81
	jal r0, .LBB173_135
.LBB173_83:
	addi r12, r0, 1
	blt r16, r12, .LBB173_89
.LBB173_84:
	addi r14, r0, 2
	jal r0, .LBB173_86
.LBB173_85:
	ble r16, r0, .LBB173_89
.LBB173_86:
	ldbu r4, r17+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r17, r17, 1
	addi r16, r16, -1
	ldw r1, r11+168
	beq r1, r14, .LBB173_85
.LBB173_87:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r16
	slt r1, r1, r16
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r16, r1
	blt r13, r12, .LBB173_85
.LBB173_88:
	ldw r6, r11+84
	add r3, r17, r0
	add r4, r12, r0
	add r5, r13, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r13
	stw r11+0, r1
	add r17, r17, r13
	sub r16, r16, r13
	jal r0, .LBB173_85
.LBB173_89:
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
	ldw r24, r1+1548
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1552
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1556
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1560
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1564
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1600
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1604
	jal r0, pli_put_skip
.LBB173_90:
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 48
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1124
	add r3, r15, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB173_92
.LBB173_91:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r5, r1+1124
	addi r4, sp, 48
	jal r0, .LBB173_93
.LBB173_92:
	lui r4, %hi(.L.str.156)
	addi r4, r4, %lo(.L.str.156)
	addi r5, r0, 1
.LBB173_93:
	add r3, r11, r0
	jal r31, out_str
	jal r0, .LBB173_251
.LBB173_94:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r15, .LBB173_101
.LBB173_95:
	addi r3, r0, -1
	xor r3, r15, r3
	add r1, r1, r3
	ldw r3, r13+4
	bge r1, r3, .LBB173_101
.LBB173_96:
	addi r20, r13, 12
	add r1, r20, r1
	ldbu r21, r1+0
	add r3, r13, r0
	add r4, r15, r0
	jal r31, dec_rescale
	bltu r21, r22, .LBB173_102
.LBB173_97:
	ldw r1, r13+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r4, r0, 80
	add r5, r0, r0
.LBB173_98:
	beq r1, r5, .LBB173_197
.LBB173_99:
	add r6, r20, r5
	ldbu r7, r6+0
	bleu r7, r3, .LBB173_198
.LBB173_100:
	stb r6+0, r0
	addi r5, r5, 1
	bne r5, r4, .LBB173_98
	jal r0, .LBB173_102
.LBB173_101:
	add r3, r13, r0
	add r4, r15, r0
	jal r31, dec_rescale
.LBB173_102:
	ldw r1, r13+4
	addi r14, r0, 1
	blt r1, r14, .LBB173_106
.LBB173_103:
	addi r3, r13, 11
.LBB173_104:
	add r4, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB173_108
.LBB173_105:
	addi r1, r4, -1
	stw r13+4, r1
	bgtu r4, r14, .LBB173_104
	jal r0, .LBB173_107
.LBB173_106:
	bne r1, r0, .LBB173_108
.LBB173_107:
	stw r13+0, r0
.LBB173_108:
	addi r1, r18, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB173_112
.LBB173_109:
	blt r18, r14, .LBB173_251
.LBB173_110:
	addi r12, r0, 42
.LBB173_111:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_111
	jal r0, .LBB173_251
.LBB173_112:
	or  r1, r16, r17
	beq r1, r0, .LBB173_120
.LBB173_113:
	ble r19, r0, .LBB173_174
.LBB173_114:
	beq r17, r0, .LBB173_176
.LBB173_115:
	addi r1, r15, 2
	ble r18, r1, .LBB173_199
.LBB173_116:
	addi r1, r0, 17
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r4, r3, -2
	sub r1, r4, r15
	ble r1, r0, .LBB173_199
.LBB173_117:
	sub r4, r18, r4
	addi r5, r0, 3
	blt r4, r5, .LBB173_252
.LBB173_118:
	sub r3, r18, r3
	addi r5, r0, 66
	add r4, r0, r0
.LBB173_119:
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
	addi r7, r8, 1124
	add r6, r7, r6
	stb r6+0, r5
	bne r3, r4, .LBB173_119
	jal r0, .LBB173_253
.LBB173_120:
	addi r1, r0, 15
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r18, r3
	addi r4, r3, -1
	beq r1, r0, .LBB173_123
.LBB173_121:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1124
	addi r6, r0, 66
	add r7, r1, r0
.LBB173_122:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB173_122
.LBB173_123:
	beq r4, r0, .LBB173_187
.LBB173_124:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r1, r4, 1124
	add r4, r1, r18
	sub r1, r0, r3
	addi r3, r0, 90
	addi r5, r0, -1
.LBB173_125:
	add r6, r4, r1
	stb r6+0, r3
	addi r1, r1, 1
	bne r1, r5, .LBB173_125
	jal r0, .LBB173_186
.LBB173_126:
	add r14, r0, r0
	add r1, r17, r0
	jal r0, .LBB173_140
.LBB173_127:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB173_128:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r15, r1, r3
	addi r12, r0, 1
	blt r15, r12, .LBB173_251
.LBB173_129:
	addi r13, sp, 48
	addi r16, r0, 2
	jal r0, .LBB173_131
.LBB173_130:
	ble r15, r0, .LBB173_251
.LBB173_131:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, 1
	addi r15, r15, -1
	ldw r1, r11+168
	beq r1, r16, .LBB173_130
.LBB173_132:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r15
	slt r1, r1, r15
	sub r1, r0, r1
	and r1, r3, r1
	xor r14, r15, r1
	blt r14, r12, .LBB173_130
.LBB173_133:
	ldw r6, r11+84
	add r3, r13, r0
	add r4, r12, r0
	add r5, r14, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r14
	stw r11+0, r1
	add r13, r13, r14
	sub r15, r15, r14
	jal r0, .LBB173_130
.LBB173_134:
	add r5, r0, r0
	add r1, r17, r0
	bne r4, r0, .LBB173_139
.LBB173_135:
	lui r4, %hi(.L.str.147)
	addi r4, r4, %lo(.L.str.147)
	addi r3, sp, 8
	jal r31, strcpy
	add r1, r17, r0
	add r14, r0, r0
	jal r0, .LBB173_140
.LBB173_136:
	addi r5, r0, 37
	sltu r5, r4, r5
	sub r5, r0, r5
	xori r4, r4, 37
	and r4, r4, r5
	xori r4, r4, 37
	addi r5, r4, 1
	addi r6, sp, 48
	add r6, r6, r3
	addi r6, r6, 11
	addi r7, sp, 8
.LBB173_137:
	ldbu r8, r6+0
	addi r8, r8, 48
	stb r7+0, r8
	addi r5, r5, -1
	addi r7, r7, 1
	addi r6, r6, -1
	bne r5, r0, .LBB173_137
.LBB173_138:
	addi r5, r4, 1
	add r4, r3, r0
.LBB173_139:
	addi r3, sp, 8
	add r3, r3, r5
	stb r3+0, r0
	ldw r3, sp+56
	addi r5, r0, -1
	xor r3, r3, r5
	add r14, r4, r3
.LBB173_140:
	beq r1, r0, .LBB173_142
.LBB173_141:
	ldw r5, r16+4
	ldw r4, r16+0
	flt.d r17, r20, r4
	jal r0, .LBB173_148
.LBB173_142:
	ldw r1, r13+0
	beq r1, r0, .LBB173_147
.LBB173_143:
	ldw r1, r13+4
	addi r17, r0, 1
	blt r1, r17, .LBB173_147
.LBB173_144:
	addi r3, r13, 12
.LBB173_145:
	ldbu r4, r3+0
	bne r4, r0, .LBB173_148
.LBB173_146:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB173_145
.LBB173_147:
	add r17, r0, r0
.LBB173_148:
	addi r23, r0, 1
	addi r1, sp, 8
	addi r21, r0, 48
	jal r0, .LBB173_150
.LBB173_149:
	addi r1, r1, 1
.LBB173_150:
	ldbu r3, r1+0
	beq r3, r21, .LBB173_149
.LBB173_151:
	beq r3, r0, .LBB173_153
.LBB173_152:
	add r23, r0, r0
	jal r0, .LBB173_149
.LBB173_153:
	addi r1, r0, -1
	sgt r1, r19, r1
	addi r3, r19, 1
	addi r13, r0, 1
	sgt r4, r15, r13
	sub r4, r0, r4
	xori r5, r15, 1
	and r4, r5, r4
	xori r4, r4, 1
	addi r16, r4, -1
	xor r3, r3, r4
	sub r1, r0, r1
	and r3, r3, r1
	xor r22, r4, r3
	xor r3, r19, r16
	and r19, r3, r1
	xori r1, r22, 33
	addi r3, r0, 33
	slt r3, r22, r3
	sub r3, r0, r3
	and r1, r1, r3
	xori r15, r1, 33
	addi r3, sp, 8
	jal r31, strlen
	blt r22, r13, .LBB173_158
.LBB173_154:
	add r3, r0, r0
	jal r0, .LBB173_156
.LBB173_155:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1508
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r15, r3, .LBB173_158
.LBB173_156:
	add r4, r21, r0
	bge r3, r1, .LBB173_155
.LBB173_157:
	addi r4, sp, 8
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB173_155
.LBB173_158:
	xor r19, r16, r19
	add r16, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB173_206
.LBB173_159:
	addi r3, sp, 8
	jal r31, strlen
	ble r1, r15, .LBB173_204
.LBB173_160:
	addi r1, sp, 8
	add r1, r1, r15
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB173_204
.LBB173_161:
	blt r22, r13, .LBB173_168
.LBB173_162:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1508
	addi r3, r1, -1
	addi r4, r0, 56
	add r1, r15, r0
.LBB173_163:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB173_203
.LBB173_164:
	stb r5+0, r21
	addi r1, r1, -1
	bgt r1, r0, .LBB173_163
.LBB173_165:
	beq r22, r13, .LBB173_168
.LBB173_166:
	add r1, r15, r0
.LBB173_167:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1508
	add r3, r3, r1
	ldbu r4, r3+-2
	stb r3+-1, r4
	addi r1, r1, -1
	bgt r1, r13, .LBB173_167
.LBB173_168:
	addi r1, r0, 49
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	stb r3+1508, r1
	addi r16, r14, 1
	jal r0, .LBB173_205
.LBB173_169:
	addi r12, sp, 48
	addi r16, r0, 2
	addi r13, r0, 1
	jal r0, .LBB173_171
.LBB173_170:
	ble r14, r0, .LBB173_251
.LBB173_171:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, 1
	addi r14, r14, -1
	ldw r1, r11+168
	beq r1, r16, .LBB173_170
.LBB173_172:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r14
	slt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xor r15, r14, r1
	blt r15, r13, .LBB173_170
.LBB173_173:
	ldw r6, r11+84
	add r3, r12, r0
	add r4, r13, r0
	add r5, r15, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r15
	stw r11+0, r1
	add r12, r12, r15
	sub r14, r14, r15
	jal r0, .LBB173_170
.LBB173_174:
	bne r18, r14, .LBB173_181
.LBB173_175:
	addi r4, r0, 42
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB173_251
.LBB173_176:
	addi r1, r15, 1
	ble r18, r1, .LBB173_201
.LBB173_177:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r15
	ble r3, r14, .LBB173_201
.LBB173_178:
	addi r3, r3, -2
	sub r1, r18, r1
	blt r1, r14, .LBB173_258
.LBB173_179:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1124
	addi r5, r0, 66
	add r6, r1, r0
.LBB173_180:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB173_180
	jal r0, .LBB173_259
.LBB173_181:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r18, r1
	beq r3, r0, .LBB173_184
.LBB173_182:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1124
	addi r5, r0, 66
.LBB173_183:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB173_183
.LBB173_184:
	sub r1, r0, r1
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1124
	add r3, r3, r18
	addi r4, r0, 45
	addi r5, r0, -1
.LBB173_185:
	add r6, r3, r1
	stb r6+0, r4
	addi r1, r1, 1
	bne r1, r5, .LBB173_185
.LBB173_186:
	add r1, r18, r1
.LBB173_187:
	addi r4, r1, 1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1124
	add r1, r3, r1
	addi r3, r0, 57
	stb r1+0, r3
.LBB173_188:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r3, r1, 1124
	add r1, r3, r4
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r8, r1+%lo(io_line)
	addi r6, sp, 48
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1380
	add r4, r13, r0
	add r5, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB173_195
.LBB173_189:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1380
	blt r15, r14, .LBB173_251
.LBB173_190:
	addi r12, sp, 48
	addi r16, r0, 2
	jal r0, .LBB173_192
.LBB173_191:
	ble r15, r0, .LBB173_251
.LBB173_192:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, 1
	addi r15, r15, -1
	ldw r1, r11+168
	beq r1, r16, .LBB173_191
.LBB173_193:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r15
	slt r1, r1, r15
	sub r1, r0, r1
	and r1, r3, r1
	xor r13, r15, r1
	blt r13, r14, .LBB173_191
.LBB173_194:
	ldw r6, r11+84
	add r3, r12, r0
	add r4, r14, r0
	add r5, r13, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r13
	stw r11+0, r1
	add r12, r12, r13
	sub r15, r15, r13
	jal r0, .LBB173_191
.LBB173_195:
	addi r12, r0, 42
.LBB173_196:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_196
	jal r0, .LBB173_251
.LBB173_197:
	add r3, r20, r1
	addi r4, r0, 1
	stb r3+0, r4
	addi r1, r1, 1
	stw r13+4, r1
	jal r0, .LBB173_102
.LBB173_198:
	addi r1, r7, 1
	stb r6+0, r1
	jal r0, .LBB173_102
.LBB173_199:
	addi r12, r0, 42
.LBB173_200:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_200
	jal r0, .LBB173_251
.LBB173_201:
	addi r12, r0, 42
.LBB173_202:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_202
	jal r0, .LBB173_251
.LBB173_203:
	addi r3, r6, 1
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1508
	add r1, r4, r1
	stb r1+-1, r3
.LBB173_204:
	add r16, r14, r0
.LBB173_205:
	add r20, r17, r0
.LBB173_206:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r1, r3, 1508
	add r1, r1, r15
	stb r1+0, r0
	sub r1, r15, r19
	xori r3, r1, 1
	sgt r1, r1, r13
	sub r1, r0, r1
	and r1, r3, r1
	xori r1, r1, 1
	addi r17, r0, 0
	sne r3, r19, r17
	sub r3, r18, r3
	add r4, r19, r1
	add r4, r4, r20
	sub r3, r3, r4
	addi r4, r16, -100
	addi r5, r0, -200
	bgtu r4, r5, .LBB173_210
.LBB173_207:
	addi r4, r16, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB173_211
.LBB173_208:
	addi r4, r0, 4
	ble r3, r4, .LBB173_211
.LBB173_209:
	addi r3, r3, -5
	addi r15, r0, 3
	jal r0, .LBB173_219
.LBB173_210:
	addi r4, r0, 3
	bgt r3, r4, .LBB173_218
.LBB173_211:
	beq r12, r0, .LBB173_215
.LBB173_212:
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
	ble r1, r12, .LBB173_215
.LBB173_213:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB173_214:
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
	bgt r1, r12, .LBB173_214
.LBB173_215:
	blt r18, r13, .LBB173_251
.LBB173_216:
	addi r12, r0, 42
.LBB173_217:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_217
	jal r0, .LBB173_251
.LBB173_218:
	addi r3, r3, -4
	addi r15, r0, 2
.LBB173_219:
	beq r3, r0, .LBB173_222
.LBB173_220:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1380
	addi r5, r0, 66
	add r6, r3, r0
.LBB173_221:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB173_221
.LBB173_222:
	beq r20, r0, .LBB173_224
.LBB173_223:
	addi r4, r3, 1
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1380
	add r3, r5, r3
	addi r5, r0, 45
	stb r3+0, r5
	jal r0, .LBB173_225
.LBB173_224:
	add r4, r3, r0
.LBB173_225:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r3, r5, 1380
	add r6, r3, r4
	addi r3, r0, 57
	add r5, r0, r0
.LBB173_226:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB173_226
.LBB173_227:
	add r1, r4, r5
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1380
	add r6, r1, r6
	addi r7, r0, 86
	stb r6+0, r7
	beq r19, r0, .LBB173_233
.LBB173_228:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1380
	add r6, r1, r6
	addi r7, r0, 46
	stb r6+1, r7
	blt r19, r13, .LBB173_232
.LBB173_229:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1380
	add r4, r6, r4
	add r4, r4, r5
	add r5, r0, r0
.LBB173_230:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r19, r5, .LBB173_230
.LBB173_231:
	add r1, r1, r5
.LBB173_232:
	addi r1, r1, 2
	jal r0, .LBB173_234
.LBB173_233:
	addi r1, r1, 1
.LBB173_234:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r12, r3, 1380
	add r1, r12, r1
	stb r1+0, r0
	add r3, r12, r0
	jal r31, strlen
	addi r3, sp, 48
	add r4, r12, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB173_248
.LBB173_235:
	seq r1, r20, r17
	addi r1, r1, -1
	ori  r5, r1, 1
	addi r12, sp, 48
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1508
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1124
	add r3, r12, r0
	jal r31, pic_edit
	lui r1, 4
	addi r1, r1, 1036
	add r1, r12, r1
	ldw r18, r1+0
	blt r18, r13, .LBB173_241
.LBB173_236:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
	addi r19, r0, 2
	jal r0, .LBB173_238
.LBB173_237:
	ble r18, r0, .LBB173_241
.LBB173_238:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, 1
	addi r18, r18, -1
	ldw r1, r11+168
	beq r1, r19, .LBB173_237
.LBB173_239:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r18
	slt r1, r1, r18
	sub r1, r0, r1
	and r1, r3, r1
	xor r14, r18, r1
	blt r14, r13, .LBB173_237
.LBB173_240:
	ldw r6, r11+84
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r14
	stw r11+0, r1
	add r12, r12, r14
	sub r18, r18, r14
	jal r0, .LBB173_237
.LBB173_241:
	addi r4, r0, 69
	add r3, r11, r0
	jal r31, out_symbol
	slt r1, r16, r17
	sub r1, r0, r1
	andi r1, r1, 6
	xori r4, r1, 43
	add r3, r11, r0
	jal r31, out_symbol
	srai r1, r16, 31
	xor r3, r16, r1
	sub r5, r3, r1
	addi r1, r15, -1
	lui r3, 838861
	addi r3, r3, -819
	addi r4, r0, 10
.LBB173_242:
	mulhu r6, r5, r3
	srli r6, r6, 3
	mul r7, r6, r4
	sub r5, r5, r7
	ori  r5, r5, 48
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1116
	add r7, r7, r1
	stb r7+0, r5
	addi r5, r1, -1
	addi r7, r1, 1
	add r1, r5, r0
	add r5, r6, r0
	bgtu r7, r13, .LBB173_242
.LBB173_243:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1116
	addi r16, r0, 2
	jal r0, .LBB173_245
.LBB173_244:
	ble r15, r0, .LBB173_251
.LBB173_245:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, 1
	addi r15, r15, -1
	ldw r1, r11+168
	beq r1, r16, .LBB173_244
.LBB173_246:
	ldw r1, r11+12
	ldw r3, r11+0
	sub r1, r1, r3
	xor r3, r1, r15
	slt r1, r1, r15
	sub r1, r0, r1
	and r1, r3, r1
	xor r14, r15, r1
	blt r14, r13, .LBB173_244
.LBB173_247:
	ldw r6, r11+84
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, fwrite
	ldw r1, r11+0
	add r1, r1, r14
	stw r11+0, r1
	add r12, r12, r14
	sub r15, r15, r14
	jal r0, .LBB173_244
.LBB173_248:
	blt r18, r13, .LBB173_251
.LBB173_249:
	addi r12, r0, 42
.LBB173_250:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB173_250
.LBB173_251:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r24, r1+1548
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r23, r1+1552
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r22, r1+1556
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r21, r1+1560
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r20, r1+1564
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1568
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r18, r1+1572
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1576
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r16, r1+1580
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1584
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1588
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1592
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1596
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1600
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1604
	jalr r0, r31, 0
.LBB173_252:
	add r4, r0, r0
.LBB173_253:
	addi r5, r0, 45
.LBB173_254:
	addi r3, r4, 1
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r6, r7, 1124
	add r4, r6, r4
	stb r4+0, r5
	addi r1, r1, -1
	add r4, r3, r0
	bne r1, r0, .LBB173_254
.LBB173_255:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r1, r4, 1124
	add r1, r1, r3
	addi r4, r0, 57
	stb r1+0, r4
	addi r5, r0, 86
	stb r1+1, r5
	addi r5, r0, 46
	stb r1+2, r5
	add r5, r0, r0
.LBB173_256:
	add r6, r1, r5
	stb r6+3, r4
	addi r5, r5, 1
	bne r19, r5, .LBB173_256
.LBB173_257:
	add r1, r3, r5
	addi r4, r1, 3
	jal r0, .LBB173_188
.LBB173_258:
	add r1, r0, r0
.LBB173_259:
	beq r3, r0, .LBB173_262
.LBB173_260:
	addi r4, r0, 90
.LBB173_261:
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
	addi r6, r7, 1124
	add r5, r6, r5
	stb r5+0, r4
	addi r3, r3, -1
	bne r3, r0, .LBB173_261
.LBB173_262:
	addi r4, sp, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r4, r4, 2047
	addi r3, r4, 1124
	add r5, r3, r1
	addi r3, r0, 57
	stb r5+0, r3
	addi r4, r0, 86
	stb r5+1, r4
	addi r4, r1, 3
	addi r1, r0, 46
	stb r5+2, r1
.LBB173_263:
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
	addi r5, r6, 1124
	add r1, r5, r1
	stb r1+0, r3
	addi r19, r19, -1
	bne r19, r0, .LBB173_263
	jal r0, .LBB173_188
.Lfunc_end173:
	.size	eout, .Lfunc_end173-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI173_0,@object
.LJTI173_0:
	.word	.LBB173_2
	.word	.LBB173_33
	.word	.LBB173_15
	.word	.LBB173_24
	.word	.LBB173_8
	.word	.LBB173_40
	.size	.LJTI173_0, 24
                                        # -- End function
	.text
	.globl	pli_eout_dec                    # -- Begin function pli_eout_dec
	.p2align	2
	.type	pli_eout_dec,@function
pli_eout_dec:                           # @pli_eout_dec
# %bb.0:
	addi sp, sp, -324
	stw sp+0, lr
	stw sp+320, r11
	stw sp+316, r12
	stw sp+312, r13
	stw sp+308, r14
	stw sp+304, r15
	stw sp+300, r16
	add r11, r4, r0
	add r12, r3, r0
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
	andi r15, r6, 255
	srli r3, r15, 1
	slli r1, r6, 16
	srai r1, r1, 24
	stw sp+124, r1
	add r1, r5, r3
	ldbu r4, r1+0
	andi r1, r4, 15
	addi r7, r0, 13
	seq r7, r1, r7
	addi r8, r0, 11
	seq r1, r1, r8
	or  r1, r7, r1
	stw sp+116, r1
	addi r1, sp, 116
	srli r4, r4, 4
	stb sp+128, r4
	beq r3, r0, .LBB174_4
.LBB174_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB174_2:
	add r9, r3, r0
	addi r3, r3, -1
	add r10, r4, r9
	ldbu r10, r10+0
	andi lr, r10, 15
	addi r13, sp, 116
	add r13, r13, r7
	stb r13+13, lr
	srli r10, r10, 4
	stb r13+14, r10
	addi r7, r7, 2
	bgtu r9, r8, .LBB174_2
.LBB174_3:
	addi r3, r7, 1
	jal r0, .LBB174_5
.LBB174_4:
	addi r3, r0, 1
.LBB174_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+120, r3
	beq r15, r0, .LBB174_11
.LBB174_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB174_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB174_7
.LBB174_8:
	addi r1, sp, 116
	addi r1, r1, 11
	addi r4, r0, 1
.LBB174_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB174_12
.LBB174_10:
	addi r3, r7, -1
	stw sp+120, r3
	bgtu r7, r4, .LBB174_9
.LBB174_11:
	stw sp+116, r0
.LBB174_12:
	addi r3, sp, 68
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
	addi r14, sp, 208
	addi r4, sp, 116
	addi r5, r0, 92
	add r3, r14, r0
	jal r31, memcpy
	add r3, r14, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+212
	addi r4, r0, 1
	blt r5, r4, .LBB174_15
.LBB174_13:
	addi r1, sp, 208
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB174_14:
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
	bgtu r8, r4, .LBB174_14
	jal r0, .LBB174_16
.LBB174_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB174_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB174_19
.LBB174_17:
	addi r4, r9, -1
	addi r5, sp, 4
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB174_18:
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
	bne r4, r10, .LBB174_18
.LBB174_19:
	addi sp, sp, -12
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r15
	addi r5, sp, 128
	addi r6, sp, 80
	addi r8, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r7, r13, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 12
	ldw r16, sp+300
	ldw r15, sp+304
	ldw r14, sp+308
	ldw r13, sp+312
	ldw r12, sp+316
	ldw r11, sp+320
	ldw lr, sp+0
	addi sp, sp, 324
	jalr r0, r31, 0
.Lfunc_end174:
	.size	pli_eout_dec, .Lfunc_end174-pli_eout_dec
                                        # -- End function
	.globl	pli_eout_pic                    # -- Begin function pli_eout_pic
	.p2align	2
	.type	pli_eout_pic,@function
pli_eout_pic:                           # @pli_eout_pic
# %bb.0:
	addi sp, sp, -280
	stw sp+0, lr
	stw sp+276, r11
	stw sp+272, r12
	stw sp+268, r13
	stw sp+264, r14
	stw sp+260, r15
	stw sp+256, r16
	stw sp+252, r17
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
	stw sp+76, r1
	add r1, r5, r3
	ldbu r4, r1+0
	andi r1, r4, 15
	addi r6, r0, 13
	seq r6, r1, r6
	addi r7, r0, 11
	seq r1, r1, r7
	or  r1, r6, r1
	stw sp+68, r1
	addi r1, sp, 68
	srli r4, r4, 4
	stb sp+80, r4
	beq r3, r0, .LBB175_4
.LBB175_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB175_2:
	add r7, r3, r0
	addi r3, r3, -1
	add r8, r4, r7
	ldbu r8, r8+0
	andi r9, r8, 15
	addi r10, sp, 68
	add r10, r10, r5
	stb r10+13, r9
	srli r8, r8, 4
	stb r10+14, r8
	addi r5, r5, 2
	bgtu r7, r6, .LBB175_2
.LBB175_3:
	addi r3, r5, 1
	jal r0, .LBB175_5
.LBB175_4:
	addi r3, r0, 1
.LBB175_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+72, r3
	beq r16, r0, .LBB175_11
.LBB175_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB175_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB175_7
.LBB175_8:
	addi r1, sp, 68
	addi r1, r1, 11
	addi r4, r0, 1
.LBB175_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB175_12
.LBB175_10:
	addi r3, r5, -1
	stw sp+72, r3
	bgtu r5, r4, .LBB175_9
.LBB175_11:
	stw sp+68, r0
.LBB175_12:
	addi r1, r0, 332
	mul r1, r16, r1
	addi r1, r1, 96
	lui r3, 10486
	addi r3, r3, -983
	mulhu r17, r1, r3
	addi r15, sp, 160
	addi r4, sp, 68
	addi r5, r0, 92
	add r3, r15, r0
	jal r31, memcpy
	add r3, r15, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+164
	addi r4, r0, 1
	blt r5, r4, .LBB175_15
.LBB175_13:
	addi r1, sp, 160
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB175_14:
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
	bgtu r8, r4, .LBB175_14
	jal r0, .LBB175_16
.LBB175_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB175_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB175_19
.LBB175_17:
	addi r4, r9, -1
	addi r5, sp, 4
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB175_18:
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
	bne r4, r10, .LBB175_18
.LBB175_19:
	addi sp, sp, -12
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r16
	addi r5, sp, 80
	addi r8, sp, 16
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 12
	ldw r17, sp+252
	ldw r16, sp+256
	ldw r15, sp+260
	ldw r14, sp+264
	ldw r13, sp+268
	ldw r12, sp+272
	ldw r11, sp+276
	ldw lr, sp+0
	addi sp, sp, 280
	jalr r0, r31, 0
.Lfunc_end175:
	.size	pli_eout_pic, .Lfunc_end175-pli_eout_pic
                                        # -- End function
	.globl	pli_eout_flt                    # -- Begin function pli_eout_flt
	.p2align	2
	.type	pli_eout_flt,@function
pli_eout_flt:                           # @pli_eout_flt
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
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	ldw r1, r3+164
	addi r1, r1, 1
	stw r3+164, r1
	addi r17, sp, 132
	add r3, r17, r0
	jal r31, dec_from_dbl
	addi r3, sp, 68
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
	addi r18, sp, 224
	addi r5, r0, 92
	add r3, r18, r0
	add r4, r17, r0
	jal r31, memcpy
	add r3, r18, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+228
	addi r4, r0, 1
	blt r5, r4, .LBB176_3
.LBB176_1:
	addi r1, sp, 224
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB176_2:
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
	bgtu r8, r4, .LBB176_2
	jal r0, .LBB176_4
.LBB176_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB176_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 4
	blt r13, r4, .LBB176_7
.LBB176_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB176_6:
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
	bne r4, r10, .LBB176_6
.LBB176_7:
	addi sp, sp, -12
	stw sp+4, r15
	stw sp+0, r14
	stw sp+8, r13
	addi r5, sp, 144
	addi r6, sp, 80
	addi r8, sp, 16
	addi r10, r0, 1
	add r3, r12, r0
	add r4, r11, r0
	add r7, r16, r0
	jal r31, eout
	addi sp, sp, 12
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
.Lfunc_end176:
	.size	pli_eout_flt, .Lfunc_end176-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI177_0,@object
.LCPI177_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI177_0, 8
	.text
	.p2align	2
	.type	dec_from_dbl,@function
dec_from_dbl:                           # @dec_from_dbl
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
	add r15, r6, r0
	add r14, r5, r0
	add r11, r3, r0
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	lui r1, %hi(.LCPI177_0)
	addi r1, r1, %lo(.LCPI177_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB177_2
.LBB177_1:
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
.LBB177_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.184)
	addi r5, r5, %lo(.L.str.184)
	addi r12, sp, 36
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB177_4
.LBB177_3:
	addi r3, r3, 1
.LBB177_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB177_3
.LBB177_5:
	beq r6, r0, .LBB177_8
.LBB177_6:
	beq r6, r4, .LBB177_8
.LBB177_7:
	addi r7, r5, 1
	addi r8, sp, 4
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB177_3
.LBB177_8:
	addi r1, sp, 4
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB177_10
.LBB177_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB177_11
.LBB177_10:
	add r12, r0, r0
.LBB177_11:
	flt.d r13, r14, r16
	addi r3, sp, 4
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB177_14
.LBB177_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB177_18
.LBB177_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB177_1
.LBB177_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB177_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB177_17
.LBB177_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB177_15
.LBB177_17:
	stw r11+8, r0
.LBB177_18:
	blt r1, r3, .LBB177_22
.LBB177_19:
	addi r5, r11, 12
	addi r4, sp, 4
	addi r6, r4, -1
	addi r7, r0, 79
.LBB177_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB177_23
.LBB177_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB177_20
.LBB177_22:
	ldw r4, r11+4
	blt r4, r3, .LBB177_26
.LBB177_23:
	addi r1, r11, 11
.LBB177_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB177_1
.LBB177_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB177_24
	jal r0, .LBB177_27
.LBB177_26:
	bne r4, r0, .LBB177_1
.LBB177_27:
	stw r11+0, r0
	jal r0, .LBB177_1
.Lfunc_end177:
	.size	dec_from_dbl, .Lfunc_end177-dec_from_dbl
                                        # -- End function
	.globl	pli_eout_fltpic                 # -- Begin function pli_eout_fltpic
	.p2align	2
	.type	pli_eout_fltpic,@function
pli_eout_fltpic:                        # @pli_eout_fltpic
# %bb.0:
	addi sp, sp, -292
	stw sp+0, lr
	stw sp+288, r11
	stw sp+284, r12
	stw sp+280, r13
	stw sp+276, r14
	stw sp+272, r15
	stw sp+268, r16
	stw sp+264, r17
	stw sp+260, r18
	stw sp+256, r19
	stw sp+252, r20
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
	addi r18, sp, 68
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
	addi r19, sp, 160
	addi r5, r0, 92
	add r3, r19, r0
	add r4, r18, r0
	jal r31, memcpy
	add r3, r19, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r5, sp+164
	addi r4, r0, 1
	blt r5, r4, .LBB178_3
.LBB178_1:
	addi r1, sp, 160
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB178_2:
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
	bgtu r8, r4, .LBB178_2
	jal r0, .LBB178_4
.LBB178_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB178_4:
	addi r5, r0, 64
	slt r5, r20, r5
	sub r5, r0, r5
	xori r6, r20, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 4
	blt r15, r4, .LBB178_7
.LBB178_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB178_6:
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
	bne r4, r10, .LBB178_6
.LBB178_7:
	addi sp, sp, -12
	stw sp+4, r17
	stw sp+0, r16
	stw sp+8, r15
	addi r5, sp, 80
	addi r8, sp, 16
	addi r10, r0, 1
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	jal r31, eout
	addi sp, sp, 12
	ldw r20, sp+252
	ldw r19, sp+256
	ldw r18, sp+260
	ldw r17, sp+264
	ldw r16, sp+268
	ldw r15, sp+272
	ldw r14, sp+276
	ldw r13, sp+280
	ldw r12, sp+284
	ldw r11, sp+288
	ldw lr, sp+0
	addi sp, sp, 292
	jalr r0, r31, 0
.Lfunc_end178:
	.size	pli_eout_fltpic, .Lfunc_end178-pli_eout_fltpic
                                        # -- End function
	.globl	pli_eout_char                   # -- Begin function pli_eout_char
	.p2align	2
	.type	pli_eout_char,@function
pli_eout_char:                          # @pli_eout_char
# %bb.0:
	addi sp, sp, -132
	stw sp+0, lr
	stw sp+128, r11
	stw sp+124, r12
	stw sp+120, r13
	stw sp+116, r14
	stw sp+112, r15
	stw sp+108, r16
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
	addi r3, sp, 16
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	stw sp+12, r0
	stw sp+8, r0
	stw sp+4, r0
	ldw r1, r13+0
	addi r3, r1, -1
	addi r4, r0, 2
	bgeu r3, r4, .LBB179_3
.LBB179_1:
	addi r5, sp, 16
	addi r6, sp, 8
	addi r7, sp, 4
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+4
	beq r1, r0, .LBB179_15
.LBB179_2:
	ldw r6, sp+12
	ldw r5, sp+8
	addi r3, sp, 16
	jal r31, dec_from_dbl
	jal r0, .LBB179_15
.LBB179_3:
	addi r3, r0, 3
	bne r1, r3, .LBB179_15
.LBB179_4:
	ldw r16, r13+12
	beq r16, r0, .LBB179_1
.LBB179_5:
	add r3, r16, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r1, r3, .LBB179_1
.LBB179_6:
	addi r4, r0, 87
	addi r5, r0, 57
	addi r6, r0, 65
	addi r7, r0, 88
	addi r8, r0, 97
	addi r9, r0, 120
	add r10, r0, r0
	jal r0, .LBB179_8
.LBB179_7:
	addi r1, r1, -1
	addi r16, r16, 1
	beq r1, r0, .LBB179_14
.LBB179_8:
	ldbu lr, r16+0
	ble lr, r4, .LBB179_12
.LBB179_9:
	add r10, r3, r0
	beq lr, r7, .LBB179_7
.LBB179_10:
	add r10, r3, r0
	beq lr, r8, .LBB179_7
.LBB179_11:
	add r10, r3, r0
	beq lr, r9, .LBB179_7
	jal r0, .LBB179_1
.LBB179_12:
	beq lr, r5, .LBB179_7
.LBB179_13:
	add r10, r3, r0
	beq lr, r6, .LBB179_7
	jal r0, .LBB179_1
.LBB179_14:
	beq r10, r0, .LBB179_1
.LBB179_15:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB179_27
.LBB179_16:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB179_22
.LBB179_17:
	blt r11, r16, .LBB179_22
.LBB179_18:
	addi r3, r0, 48
	add r4, r0, r0
.LBB179_19:
	add r5, r12, r4
	ldbu r5, r5+0
	andi r6, r5, 254
	bne r6, r3, .LBB179_24
.LBB179_20:
	addi r6, r4, 1
	add r4, r1, r4
	stb r4+0, r5
	add r4, r6, r0
	bne r11, r6, .LBB179_19
.LBB179_21:
	add r9, r11, r0
.LBB179_22:
	ldw r10, sp+4
	ldw r3, sp+12
	ldw r4, sp+8
	addi sp, sp, -12
	stw sp+4, r3
	stw sp+0, r4
	addi r3, r0, 15
	stw sp+8, r3
	addi r5, sp, 28
	add r3, r14, r0
	add r4, r13, r0
	add r6, r12, r0
	add r7, r11, r0
	add r8, r1, r0
	add r11, r1, r0
	jal r31, eout
	addi sp, sp, 12
	add r3, r11, r0
	jal r31, free
.LBB179_23:
	ldw r16, sp+108
	ldw r15, sp+112
	ldw r14, sp+116
	ldw r13, sp+120
	ldw r12, sp+124
	ldw r11, sp+128
	ldw lr, sp+0
	addi sp, sp, 132
	jalr r0, r31, 0
.LBB179_24:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.93)
	addi r7, r7, %lo(.L.str.93)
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
	ble r1, r11, .LBB179_23
.LBB179_25:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB179_26:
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
	bgt r1, r11, .LBB179_26
	jal r0, .LBB179_23
.LBB179_27:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end179:
	.size	pli_eout_char, .Lfunc_end179-pli_eout_char
                                        # -- End function
	.globl	pli_eout_bits                   # -- Begin function pli_eout_bits
	.p2align	2
	.type	pli_eout_bits,@function
pli_eout_bits:                          # @pli_eout_bits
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
	beq r1, r0, .LBB180_9
.LBB180_1:
	add r14, r1, r0
	blt r11, r16, .LBB180_7
.LBB180_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB180_3:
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
	bne r11, r5, .LBB180_3
.LBB180_4:
	srli r5, r3, 31
	stw sp+4, r5
	stw sp+8, r0
	or  r5, r4, r3
	beq r5, r0, .LBB180_8
.LBB180_5:
	srai r5, r3, 31
	xor r6, r4, r5
	sltu r4, r6, r5
	xor r3, r3, r5
	sub r3, r3, r5
	sub r4, r3, r4
	sub r8, r6, r5
	addi r3, sp, 4
	addi r3, r3, 12
	lui r7, 838861
	addi r5, r7, -819
	addi r6, r0, -4
	addi r7, r7, -820
	addi r9, r0, 9
.LBB180_6:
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
	ldw r16, sp+8
	addi r17, r16, 1
	stw sp+8, r17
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
	bne r15, r0, .LBB180_6
	jal r0, .LBB180_8
.LBB180_7:
	stw sp+4, r0
	stw sp+8, r0
.LBB180_8:
	stw sp+12, r0
	addi r1, r0, 30
	mul r1, r11, r1
	addi r1, r1, 99
	lui r3, 335544
	addi r3, r3, 1311
	mulh r1, r1, r3
	srli r3, r1, 31
	srai r1, r1, 5
	add r1, r1, r3
	addi sp, sp, -12
	stw sp+4, r0
	stw sp+0, r0
	stw sp+8, r1
	addi r5, sp, 16
	add r3, r13, r0
	add r4, r12, r0
	add r6, r14, r0
	add r7, r11, r0
	add r8, r14, r0
	add r9, r11, r0
	add r10, r0, r0
	jal r31, eout
	addi sp, sp, 12
	add r3, r14, r0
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
	jal r0, free
.LBB180_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end180:
	.size	pli_eout_bits, .Lfunc_end180-pli_eout_bits
                                        # -- End function
	.globl	pli_fmt_ctl                     # -- Begin function pli_fmt_ctl
	.p2align	2
	.type	pli_fmt_ctl,@function
pli_fmt_ctl:                            # @pli_fmt_ctl
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r14, r6, r0
	add r13, r5, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r6
	ldw r5, r3+168
	addi r3, r0, 11
	beq r4, r3, .LBB181_7
.LBB181_1:
	beq r5, r0, .LBB181_7
.LBB181_2:
	lui r7, %hi(.L.str.94)
	addi r7, r7, %lo(.L.str.94)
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
	ble r1, r11, .LBB181_5
.LBB181_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB181_4:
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
	bgt r1, r11, .LBB181_4
.LBB181_5:
	add r12, r0, r0
.LBB181_6:
	add r1, r12, r0
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB181_7:
	addi r1, r0, 1
	beq r5, r1, .LBB181_14
.LBB181_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB181_14
.LBB181_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB181_5
.LBB181_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI181_0)
	addi r4, r4, %lo(.LJTI181_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB181_11:
	addi r1, r0, 1
	blt r13, r1, .LBB181_5
.LBB181_12:
	addi r14, r0, 32
.LBB181_13:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB181_13
	jal r0, .LBB181_6
.LBB181_14:
	addi r1, r0, 16
	beq r4, r1, .LBB181_31
.LBB181_15:
	addi r1, r0, 12
	beq r4, r1, .LBB181_25
.LBB181_16:
	bne r4, r3, .LBB181_43
.LBB181_17:
	addi r1, r0, 1
	blt r13, r1, .LBB181_5
.LBB181_18:
	addi r16, r0, -2
	addi r12, r0, -1
	add r15, r0, r0
	jal r0, .LBB181_21
.LBB181_19:
	addi r15, r15, -1
.LBB181_20:
	addi r15, r15, 1
	bge r15, r13, .LBB181_5
.LBB181_21:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB181_19
.LBB181_22:
	bne r1, r12, .LBB181_20
.LBB181_23:
	beq r15, r0, .LBB181_46
.LBB181_24:
	lui r7, %hi(.L.str.95)
	addi r7, r7, %lo(.L.str.95)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r14, r0
	add r6, r0, r0
	jal r31, pli_raise
	jal r0, .LBB181_6
.LBB181_25:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB181_28
.LBB181_26:
	addi r12, r12, -1
.LBB181_27:
	ble r12, r0, .LBB181_5
.LBB181_28:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB181_26
.LBB181_29:
	bne r1, r14, .LBB181_27
.LBB181_30:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB181_5
.LBB181_31:
	add r3, r11, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB181_46
.LBB181_32:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r13, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB181_38
.LBB181_33:
	ldw r1, r11+140
	blt r1, r13, .LBB181_39
.LBB181_34:
	addi r14, r0, -2
.LBB181_35:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r14, .LBB181_38
.LBB181_36:
	bne r1, r12, .LBB181_35
.LBB181_37:
	add r3, r11, r0
	jal r31, end_of_data
.LBB181_38:
	add r1, r0, r0
.LBB181_39:
	addi r3, r13, -1
	bge r1, r3, .LBB181_5
.LBB181_40:
	xor r1, r1, r12
	add r13, r1, r13
	addi r14, r0, -3
.LBB181_41:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r14, .LBB181_5
.LBB181_42:
	add r3, r11, r0
	jal r31, in_next
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB181_41
	jal r0, .LBB181_6
.LBB181_43:
	lui r7, %hi(.L.str.96)
	addi r7, r7, %lo(.L.str.96)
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
	ble r1, r11, .LBB181_5
.LBB181_44:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB181_45:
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
	bgt r1, r11, .LBB181_45
	jal r0, .LBB181_5
.LBB181_46:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB181_6
.LBB181_47:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB181_5
.LBB181_48:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, pli_put_line
	jal r0, .LBB181_5
.LBB181_49:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB181_5
.LBB181_50:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB181_5
.LBB181_51:
	blt r13, r1, .LBB181_53
.LBB181_52:
	ldw r3, r11+12
	ble r13, r3, .LBB181_54
.LBB181_53:
	add r13, r1, r0
.LBB181_54:
	ldw r1, r11+0
	addi r14, r13, -1
	bge r1, r14, .LBB181_57
.LBB181_55:
	addi r13, r0, 32
.LBB181_56:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB181_56
	jal r0, .LBB181_6
.LBB181_57:
	bltu r1, r13, .LBB181_5
.LBB181_58:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r14, .LBB181_5
.LBB181_59:
	addi r13, r0, 32
.LBB181_60:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB181_60
	jal r0, .LBB181_6
.Lfunc_end181:
	.size	pli_fmt_ctl, .Lfunc_end181-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI181_0,@object
.LJTI181_0:
	.word	.LBB181_11
	.word	.LBB181_50
	.word	.LBB181_48
	.word	.LBB181_49
	.word	.LBB181_47
	.word	.LBB181_51
	.size	.LJTI181_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB182_27
.LBB182_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	stw sp+12, r15
	stw sp+8, r16
	stw sp+4, r17
	add r13, r4, r0
	add r11, r3, r0
	ldw r1, r3+24
	addi r12, r0, 1
	blt r1, r12, .LBB182_6
.LBB182_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB182_4
.LBB182_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB182_7
.LBB182_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB182_3
.LBB182_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB182_3
.LBB182_6:
	add r5, r0, r0
.LBB182_7:
	bge r5, r13, .LBB182_13
.LBB182_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB182_26
.LBB182_9:
	ldw r3, r11+28
	beq r3, r12, .LBB182_26
.LBB182_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB182_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB182_23
.LBB182_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB182_11
	jal r0, .LBB182_26
.LBB182_13:
	blt r13, r12, .LBB182_26
.LBB182_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB182_16
.LBB182_15:
	addi r16, r16, 1
	beq r16, r13, .LBB182_26
.LBB182_16:
	ldw r1, r11+24
	blt r1, r12, .LBB182_15
.LBB182_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB182_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB182_20
.LBB182_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB182_18
	jal r0, .LBB182_15
.LBB182_20:
	blt r5, r0, .LBB182_15
.LBB182_21:
	addi r17, r5, -1
.LBB182_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB182_22
	jal r0, .LBB182_15
.LBB182_23:
	blt r5, r0, .LBB182_26
.LBB182_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB182_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB182_25
.LBB182_26:
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB182_27:
	jalr r0, r31, 0
.Lfunc_end182:
	.size	tab, .Lfunc_end182-tab
                                        # -- End function
	.globl	pli_ein_cx                      # -- Begin function pli_ein_cx
	.p2align	2
	.type	pli_ein_cx,@function
pli_ein_cx:                             # @pli_ein_cx
# %bb.0:
	addi sp, sp, -100
	stw sp+0, lr
	stw sp+4, fp
	stw sp+96, r11
	stw sp+92, r12
	stw sp+88, r13
	stw sp+84, r14
	stw sp+80, r15
	stw sp+76, r16
	stw sp+72, r17
	stw sp+68, r18
	stw sp+64, r19
	stw sp+60, r20
	stw sp+56, r21
	stw sp+52, r22
	stw sp+48, r23
	stw sp+44, r24
	stw sp+40, r25
	stw sp+36, r26
	stw sp+32, r27
	stw sp+28, r28
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r19, r4, r0
	add r11, r3, r0
	lui fp, %hi(ein_noretry)
	addi r23, r0, 1
	stb fp+%lo(ein_noretry), r23
	addi r5, sp, 24
	addi r6, sp, 20
	jal r31, ein
	addi r17, r0, -1
	beq r1, r17, .LBB183_5
.LBB183_1:
	add r16, r1, r0
	stw sp+8, r12
	lui r25, %hi(ein_code)
	ldw r24, r25+%lo(ein_code)
	lui r28, %hi(pli_ein_cx.r1)
	ldw r3, r28+%lo(pli_ein_cx.r1)
	lui r27, %hi(ein_raw)
	ldw r20, r27+%lo(ein_raw)
	lui r26, %hi(ein_rawn)
	ldw r18, r26+%lo(ein_rawn)
	addi r4, r18, 1
	jal r31, realloc
	beq r1, r0, .LBB183_42
.LBB183_2:
	add r21, r1, r0
	add r3, r1, r0
	add r4, r20, r0
	add r5, r18, r0
	jal r31, memcpy
	add r1, r21, r18
	stb r1+0, r0
	stw r28+%lo(pli_ein_cx.r1), r21
	ldw r18, r26+%lo(ein_rawn)
	blt r16, r23, .LBB183_6
.LBB183_3:
	lui r12, %hi(pli_ein_cx.v1)
	ldw r3, r12+%lo(pli_ein_cx.v1)
	ldw r21, sp+24
	ldw r20, sp+20
	addi r4, r20, 1
	jal r31, realloc
	beq r1, r0, .LBB183_42
.LBB183_4:
	add r22, r1, r0
	add r3, r1, r0
	add r4, r21, r0
	add r5, r20, r0
	jal r31, memcpy
	add r1, r22, r20
	stb r1+0, r0
	stw r12+%lo(pli_ein_cx.v1), r22
	jal r0, .LBB183_7
.LBB183_5:
	stb fp+%lo(ein_noretry), r0
	jal r0, .LBB183_26
.LBB183_6:
	add r20, r0, r0
.LBB183_7:
	addi r4, r19, 28
	addi r5, sp, 24
	addi r6, sp, 20
	add r3, r11, r0
	jal r31, ein
	stb fp+%lo(ein_noretry), r0
	beq r1, r17, .LBB183_26
.LBB183_8:
	blt r16, r23, .LBB183_12
.LBB183_9:
	blt r1, r23, .LBB183_12
.LBB183_10:
	lui r12, %hi(pli_ein_cx.v2)
	ldw r3, r12+%lo(pli_ein_cx.v2)
	ldw r18, sp+24
	ldw r16, sp+20
	addi r4, r16, 1
	jal r31, realloc
	beq r1, r0, .LBB183_42
.LBB183_11:
	add r17, r1, r0
	add r3, r1, r0
	add r4, r18, r0
	add r5, r16, r0
	jal r31, memcpy
	add r1, r17, r16
	stb r1+0, r0
	stw r12+%lo(pli_ein_cx.v2), r17
	lui r1, %hi(pli_ein_cx.v1)
	ldw r1, r1+%lo(pli_ein_cx.v1)
	stw r15+0, r1
	stw r14+0, r20
	stw r13+0, r17
	ldw r1, sp+8
	stw r1+0, r16
	jal r0, .LBB183_25
.LBB183_12:
	lui r17, %hi(pli_ein_cx.src)
	ldw r3, r17+%lo(pli_ein_cx.src)
	ldw r1, r26+%lo(ein_rawn)
	add r1, r18, r1
	addi r4, r1, 1
	jal r31, realloc
	stw r17+%lo(pli_ein_cx.src), r1
	beq r1, r0, .LBB183_42
.LBB183_13:
	ldw r4, r28+%lo(pli_ein_cx.r1)
	add r3, r1, r0
	add r5, r18, r0
	jal r31, memcpy
	ldw r1, r17+%lo(pli_ein_cx.src)
	add r3, r1, r18
	ldw r4, r27+%lo(ein_raw)
	ldw r5, r26+%lo(ein_rawn)
	jal r31, memcpy
	ldw r1, r17+%lo(pli_ein_cx.src)
	stw sp+16, r1
	ldw r1, r26+%lo(ein_rawn)
	add r1, r1, r18
	stw sp+12, r1
	addi r1, r0, 0
	slt r1, r16, r1
	ldw r3, r25+%lo(ein_code)
	xor r4, r24, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r3, r1
	lui r1, %hi(io_line)
	ldw r6, r1+%lo(io_line)
	addi r3, sp, 16
	addi r4, sp, 12
	jal r31, conv_retry
	beq r1, r0, .LBB183_19
.LBB183_14:
	ldw r19, sp+16
	ldw r1, sp+12
	blt r1, r23, .LBB183_20
.LBB183_15:
	addi r3, r0, 32
	add r20, r0, r0
.LBB183_16:
	add r4, r19, r20
	ldbu r4, r4+0
	bne r4, r3, .LBB183_27
.LBB183_17:
	addi r20, r20, 1
	bne r1, r20, .LBB183_16
.LBB183_18:
	add r20, r1, r0
	jal r0, .LBB183_21
.LBB183_19:
	addi r17, r0, -1
	jal r0, .LBB183_26
.LBB183_20:
	add r20, r0, r0
.LBB183_21:
	sub r16, r1, r20
	add r21, r0, r0
	add r17, r0, r0
.LBB183_22:
	lui r22, %hi(pli_ein_cx.v1)
	ldw r3, r22+%lo(pli_ein_cx.v1)
	addi r4, r16, 1
	jal r31, realloc
	beq r1, r0, .LBB183_42
.LBB183_23:
	add r18, r1, r0
	add r4, r19, r20
	add r3, r1, r0
	add r5, r16, r0
	jal r31, memcpy
	add r1, r18, r16
	stb r1+0, r0
	stw r22+%lo(pli_ein_cx.v1), r18
	lui r12, %hi(pli_ein_cx.v2)
	ldw r3, r12+%lo(pli_ein_cx.v2)
	addi r4, r17, 1
	jal r31, realloc
	beq r1, r0, .LBB183_42
.LBB183_24:
	add r18, r1, r0
	add r4, r19, r21
	add r3, r1, r0
	add r5, r17, r0
	jal r31, memcpy
	add r1, r18, r17
	stb r1+0, r0
	stw r12+%lo(pli_ein_cx.v2), r18
	ldw r1, r22+%lo(pli_ein_cx.v1)
	stw r15+0, r1
	stw r14+0, r16
	stw r13+0, r18
	ldw r1, sp+8
	stw r1+0, r17
.LBB183_25:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
	addi r17, r0, 3
.LBB183_26:
	add r1, r17, r0
	ldw r28, sp+28
	ldw r27, sp+32
	ldw r26, sp+36
	ldw r25, sp+40
	ldw r24, sp+44
	ldw r23, sp+48
	ldw r22, sp+52
	ldw r21, sp+56
	ldw r20, sp+60
	ldw r19, sp+64
	ldw r18, sp+68
	ldw r17, sp+72
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 100
	jalr r0, r31, 0
.LBB183_27:
	addi r4, r19, -1
.LBB183_28:
	add r5, r4, r1
	ldbu r5, r5+0
	bne r5, r3, .LBB183_31
.LBB183_29:
	addi r1, r1, -1
	bgt r1, r20, .LBB183_28
.LBB183_30:
	add r1, r20, r0
	jal r0, .LBB183_21
.LBB183_31:
	addi r3, r0, 73
	beq r5, r3, .LBB183_33
.LBB183_32:
	addi r3, r0, 105
	bne r5, r3, .LBB183_21
.LBB183_33:
	addi r3, r1, -2
	add r21, r20, r0
	ble r3, r20, .LBB183_41
.LBB183_34:
	addi r7, r1, -3
	addi r3, r0, 45
	addi r4, r0, 101
	addi r5, r0, 43
	jal r0, .LBB183_37
.LBB183_35:
	ldbu r7, r7+0
	ori  r7, r7, 32
	bne r7, r4, .LBB183_40
.LBB183_36:
	addi r7, r6, -1
	ble r6, r20, .LBB183_39
.LBB183_37:
	add r6, r7, r0
	add r7, r19, r7
	ldbu r8, r7+1
	beq r8, r3, .LBB183_35
.LBB183_38:
	beq r8, r5, .LBB183_35
	jal r0, .LBB183_36
.LBB183_39:
	add r21, r20, r0
	jal r0, .LBB183_41
.LBB183_40:
	addi r21, r6, 1
.LBB183_41:
	sub r16, r21, r20
	addi r3, r0, -1
	xor r3, r21, r3
	add r17, r3, r1
	jal r0, .LBB183_22
.LBB183_42:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end183:
	.size	pli_ein_cx, .Lfunc_end183-pli_ein_cx
                                        # -- End function
	.p2align	2                               # -- Begin function ein
	.type	ein,@function
ein:                                    # @ein
# %bb.0:
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -2048
	addi sp, sp, -1308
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
	stw r1+1312, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1308, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1304, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1300, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1296, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1292, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1288, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1284, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1280, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1276, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1272, r21
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1268, r22
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1264, r23
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1260, r24
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1256, r25
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1252, r26
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1248, r27
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1244, r28
	add r21, r6, r0
	add r22, r5, r0
	add r14, r3, r0
	ldw r23, r4+0
	addi r1, r0, 6
	bne r23, r1, .LBB184_5
.LBB184_1:
	ldw r1, r14+168
	beq r1, r0, .LBB184_20
.LBB184_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.183)
	addi r7, r7, %lo(.L.str.183)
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
	ble r1, r11, .LBB184_184
.LBB184_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB184_4:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-24
	jal r31, free
	ldw r1, r14+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r15
	add r1, r1, r3
	ldw r3, r1+44
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB184_4
	jal r0, .LBB184_184
.LBB184_5:
	ldw r28, r4+8
	ldw r15, r4+12
	ldw r11, r4+16
	addi r13, r0, 3
	bne r23, r13, .LBB184_15
.LBB184_6:
	add r3, r15, r0
	jal r31, strlen
	add r16, r1, r0
	addi r1, r0, 1
	blt r16, r1, .LBB184_28
.LBB184_7:
	addi r3, r0, 87
	addi r4, r0, 57
	addi r5, r0, 65
	addi r6, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r10, r0, r0
	add r9, r0, r0
	jal r0, .LBB184_9
.LBB184_8:
	addi r9, r9, 1
	beq r16, r9, .LBB184_27
.LBB184_9:
	add lr, r15, r9
	ldbu lr, lr+0
	ble lr, r3, .LBB184_13
.LBB184_10:
	add r10, r1, r0
	beq lr, r6, .LBB184_8
.LBB184_11:
	add r10, r1, r0
	beq lr, r7, .LBB184_8
.LBB184_12:
	add r10, r1, r0
	beq lr, r8, .LBB184_8
	jal r0, .LBB184_28
.LBB184_13:
	beq lr, r4, .LBB184_8
.LBB184_14:
	add r10, r1, r0
	beq lr, r5, .LBB184_8
	jal r0, .LBB184_28
.LBB184_15:
	ldw r16, r4+4
	addi r12, r0, -1
	bgt r16, r12, .LBB184_37
.LBB184_16:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.187)
	addi r7, r7, %lo(.L.str.187)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB184_19
.LBB184_17:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB184_18:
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
	bgt r1, r11, .LBB184_18
.LBB184_19:
	add r13, r12, r0
	jal r0, .LBB184_184
.LBB184_20:
	add r3, r14, r0
	jal r31, in_peek
	addi r13, r0, -1
	beq r1, r13, .LBB184_33
.LBB184_21:
	ldw r1, r14+160
	beq r1, r0, .LBB184_173
.LBB184_22:
	add r3, r14, r0
	jal r31, in_next
	add r13, r1, r0
	addi r1, r0, -3
	bleu r13, r1, .LBB184_174
.LBB184_23:
	add r11, r0, r0
.LBB184_24:
	addi r5, r11, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r12, %hi(tokb)
	ldw r1, r12+%lo(tokb)
	blt r5, r4, .LBB184_26
.LBB184_25:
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
	beq r1, r0, .LBB184_178
.LBB184_26:
	add r3, r1, r11
	stb r3+0, r0
	stw r22+0, r1
	stw r21+0, r11
	addi r13, r0, 1
	jal r0, .LBB184_184
.LBB184_27:
	bne r10, r0, .LBB184_36
.LBB184_28:
	add r3, r15, r0
	add r4, r16, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB184_34
.LBB184_29:
	add r3, r15, r0
	add r4, r16, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB184_166
.LBB184_30:
	add r3, r15, r0
	add r4, r16, r0
	jal r31, pic_fdelim
	lui r3, %hi(fpm+17420)
	ldw r3, r3+%lo(fpm+17420)
	add r1, r15, r1
	ldbu r1, r1+0
	addi r4, r1, -98
	andi r4, r4, 255
	addi r5, r0, 25
	bgeu r4, r5, .LBB184_171
.LBB184_31:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB184_171
.LBB184_32:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB184_172
.LBB184_33:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB184_184
.LBB184_34:
	addi r3, sp, 96
	add r4, r15, r0
	add r5, r16, r0
	jal r31, pic_parse
	beq r1, r0, .LBB184_166
.LBB184_35:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 96
	add r1, r3, r1
	ldw r16, r1+0
.LBB184_36:
	addi r12, r0, -1
	ble r16, r12, .LBB184_16
.LBB184_37:
	beq r16, r0, .LBB184_163
.LBB184_38:
	addi r26, r0, -2
	lui r18, %hi(tokcap)
	lui r17, %hi(tokb)
	addi r25, r0, 0
	add r27, r0, r0
	add r19, r0, r0
	jal r0, .LBB184_41
.LBB184_39:
	addi r4, r27, 1
	add r3, r3, r27
	stb r3+0, r1
	addi r19, r19, 1
	add r27, r4, r0
.LBB184_40:
	bge r19, r16, .LBB184_45
.LBB184_41:
	add r3, r14, r0
	jal r31, in_next
	beq r1, r26, .LBB184_40
.LBB184_42:
	beq r1, r12, .LBB184_167
.LBB184_43:
	addi r5, r27, 2
	ldw r4, r18+%lo(tokcap)
	ldw r3, r17+%lo(tokb)
	blt r5, r4, .LBB184_39
.LBB184_44:
	seq r5, r4, r25
	slli r4, r4, 1
	sub r5, r0, r5
	xori r6, r4, 256
	and r5, r6, r5
	xor r4, r4, r5
	stw r18+%lo(tokcap), r4
	add r20, r1, r0
	jal r31, realloc
	add r3, r1, r0
	add r1, r20, r0
	stw r17+%lo(tokb), r3
	bne r3, r0, .LBB184_39
	jal r0, .LBB184_178
.LBB184_45:
	ldw r1, r17+%lo(tokb)
	add r1, r1, r27
	stb r1+0, r0
	lui r12, %hi(ein.vcap)
	ldw r1, r12+%lo(ein.vcap)
	slli r3, r27, 2
	addi r4, r3, 80
	lui r24, %hi(ein.vb)
	bge r1, r4, .LBB184_47
.LBB184_46:
	stw r12+%lo(ein.vcap), r4
	ldw r3, r24+%lo(ein.vb)
	jal r31, realloc
	stw r24+%lo(ein.vb), r1
	beq r1, r0, .LBB184_178
.LBB184_47:
	stw sp+48, r12
	addi r18, r27, 1
	add r3, r18, r0
	jal r31, malloc
	beq r1, r0, .LBB184_178
.LBB184_48:
	add r19, r1, r0
	ldw r4, r17+%lo(tokb)
	add r3, r1, r0
	add r5, r18, r0
	jal r31, memcpy
	lui r1, %hi(ein_noretry)
	stw sp+80, r1
	ldbu r1, r1+%lo(ein_noretry)
	addi fp, r0, 1
	bne r1, fp, .LBB184_51
.LBB184_49:
	lui r12, %hi(ein_raw)
	ldw r3, r12+%lo(ein_raw)
	add r4, r18, r0
	jal r31, realloc
	beq r1, r0, .LBB184_178
.LBB184_50:
	add r18, r1, r0
	add r3, r1, r0
	add r4, r19, r0
	add r5, r27, r0
	jal r31, memcpy
	add r1, r18, r27
	stb r1+0, r0
	stw r12+%lo(ein_raw), r18
	lui r1, %hi(ein_rawn)
	stw r1+%lo(ein_rawn), r27
.LBB184_51:
	stw sp+12, r28
	stw sp+28, r22
	stw sp+32, r21
	sgt r1, r11, fp
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r1, r1, 1
	sll r3, fp, r1
	stw sp+64, r3
	stw sp+60, r1
	addi r1, r1, -1
	stw sp+56, r1
	addi r3, r23, -1
	addi r1, r0, 4
	stw sp+88, r1
	addi r1, r0, 607
	stw sp+76, r1
	addi r1, r0, 2
	stw sp+84, r1
	lui r1, %hi(io_line)
	stw sp+72, r1
	addi r1, r0, -1
	stw sp+16, r1
	addi r1, r0, 5
	stw sp+52, r1
	addi r1, r0, 610
	stw sp+44, r1
	addi r1, r0, 604
	stw sp+40, r1
	addi r1, r0, 622
	stw sp+24, r1
	addi r11, r0, 87
	addi r28, r0, 57
	addi r22, r0, 65
	addi r1, r0, 625
	stw sp+20, r1
	addi r12, r0, 88
	stw sp+92, r3
	slli r1, r3, 2
	stw sp+68, r1
	stw sp+36, r19
	add r17, r27, r0
	lui r21, %hi(.L.str.143)
	addi r21, r21, %lo(.L.str.143)
.LBB184_52:
	ldw r1, sp+92
	ldw r3, sp+88
	bgtu r1, r3, .LBB184_130
.LBB184_53:
	lui r1, %hi(.LJTI184_0)
	addi r1, r1, %lo(.LJTI184_0)
	ldw r3, sp+68
	add r1, r1, r3
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB184_54:
	ldw r5, sp+48
	ldw r1, r5+%lo(ein.vcap)
	slli r3, r17, 1
	addi r4, r3, 300
	ldw r3, r24+%lo(ein.vb)
	bge r1, r4, .LBB184_56
.LBB184_55:
	stw r5+%lo(ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r24+%lo(ein.vb), r1
.LBB184_56:
	add r6, r0, r0
	addi r4, r0, 1
	blt r17, r4, .LBB184_59
.LBB184_57:
	add r1, r19, r6
	ldbu r1, r1+0
	addi r5, r0, 32
	bne r1, r5, .LBB184_59
.LBB184_58:
	addi r6, r6, 1
	bne r17, r6, .LBB184_57
	jal r0, .LBB184_164
.LBB184_59:
	beq r6, r17, .LBB184_164
.LBB184_60:
	add r1, r19, r6
	ldbu r1, r1+0
	addi r5, r0, 45
	beq r1, r5, .LBB184_62
.LBB184_61:
	addi r7, r0, 43
	bne r1, r7, .LBB184_63
.LBB184_62:
	sne r4, r1, r5
	addi r6, r6, 1
.LBB184_63:
	bge r6, r17, .LBB184_130
.LBB184_64:
	add r1, r0, r0
	add r7, r0, r0
	add r10, r0, r0
	jal r0, .LBB184_67
.LBB184_65:
	addi r8, r1, 1
	addi r14, sp, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r9, r14, 1180
	add r1, r9, r1
	stb r1+0, lr
	add r1, r8, r0
.LBB184_66:
	addi r6, r6, 1
	beq r17, r6, .LBB184_105
.LBB184_67:
	add r14, r19, r6
	ldbu lr, r14+0
	andi r8, lr, 254
	addi r9, r0, 56
	beq r8, r9, .LBB184_71
.LBB184_68:
	andi r18, lr, 248
	addi r8, r0, 48
	beq r18, r8, .LBB184_71
.LBB184_69:
	bne r7, r0, .LBB184_117
.LBB184_70:
	addi r18, r0, 46
	beq lr, r18, .LBB184_72
	jal r0, .LBB184_117
.LBB184_71:
	addi r8, r0, 46
	bne lr, r8, .LBB184_73
.LBB184_72:
	addi r7, r0, 1
	addi r8, r0, 59
	bgt r1, r8, .LBB184_66
	jal r0, .LBB184_65
.LBB184_73:
	addi r10, r10, 1
	sne r7, r7, r25
	addi r8, r0, 59
	bgt r1, r8, .LBB184_66
	jal r0, .LBB184_65
.LBB184_74:
	add r3, r15, r0
	jal r31, strlen
	add r20, r1, r0
	addi r1, r0, 1
	blt r20, r1, .LBB184_99
.LBB184_75:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB184_77
.LBB184_76:
	addi r3, r3, 1
	beq r20, r3, .LBB184_96
.LBB184_77:
	add r5, r15, r3
	ldbu r5, r5+0
	ble r5, r11, .LBB184_81
.LBB184_78:
	add r4, r1, r0
	beq r5, r12, .LBB184_76
.LBB184_79:
	addi r6, r0, 97
	add r4, r1, r0
	beq r5, r6, .LBB184_76
.LBB184_80:
	addi r6, r0, 120
	add r4, r1, r0
	beq r5, r6, .LBB184_76
	jal r0, .LBB184_99
.LBB184_81:
	beq r5, r28, .LBB184_76
.LBB184_82:
	add r4, r1, r0
	beq r5, r22, .LBB184_76
	jal r0, .LBB184_99
.LBB184_83:
	add r18, r0, r0
	addi r1, r0, 1
	blt r17, r1, .LBB184_87
.LBB184_84:
	add r1, r19, r18
	ldbu r1, r1+0
	addi r3, r0, 32
	bne r1, r3, .LBB184_87
.LBB184_85:
	addi r18, r18, 1
	bne r17, r18, .LBB184_84
.LBB184_86:
	add r14, r0, r0
	jal r0, .LBB184_95
.LBB184_87:
	add r14, r0, r0
	bge r18, r17, .LBB184_101
.LBB184_88:
	add r1, r19, r18
	ldbu r3, r1+0
	addi r1, r0, 32
	beq r3, r1, .LBB184_101
.LBB184_89:
	jal r31, toupper
	add r20, r1, r0
	add r3, r21, r0
	add r4, r1, r0
	jal r31, strchr
	sne r3, r1, r25
	sne r4, r20, r25
	sub r5, r1, r21
	addi r1, r0, -1
	xor r5, r5, r1
	sub r3, r0, r3
	and r3, r5, r3
	sub r4, r0, r4
	and r3, r3, r4
	xor r3, r3, r1
	blt r3, r0, .LBB184_130
.LBB184_90:
	ldw r4, sp+64
	bge r3, r4, .LBB184_130
.LBB184_91:
	ldw r5, r24+%lo(ein.vb)
	ldw r4, sp+60
	add r4, r14, r4
	add r5, r5, r14
	ldw r6, sp+56
.LBB184_92:
	srl r7, r3, r6
	andi r7, r7, 1
	seq r7, r7, r25
	xori r7, r7, 49
	stb r5+0, r7
	addi r5, r5, 1
	addi r6, r6, -1
	bne r6, r1, .LBB184_92
.LBB184_93:
	addi r18, r18, 1
	add r14, r4, r0
	bne r18, r17, .LBB184_88
.LBB184_94:
	add r14, r4, r0
.LBB184_95:
	add r18, r17, r0
	jal r0, .LBB184_104
.LBB184_96:
	beq r4, r0, .LBB184_99
.LBB184_97:
	bne r17, r20, .LBB184_130
.LBB184_98:
	add r1, r0, r0
	jal r0, .LBB184_108
.LBB184_99:
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB184_115
.LBB184_100:
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fparse
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	ldw r6, r24+%lo(ein.vb)
	add r4, r19, r0
	add r5, r17, r0
	jal r31, pic_fvalid
	beq r1, r0, .LBB184_130
	jal r0, .LBB184_202
.LBB184_101:
	bge r18, r17, .LBB184_104
.LBB184_102:
	add r1, r19, r18
	ldbu r1, r1+0
	addi r3, r0, 32
	bne r1, r3, .LBB184_104
.LBB184_103:
	addi r18, r18, 1
	blt r18, r17, .LBB184_102
.LBB184_104:
	bne r18, r17, .LBB184_130
	jal r0, .LBB184_186
.LBB184_105:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r6, r8, 1180
	add r6, r6, r1
	stb r6+0, r0
	beq r10, r0, .LBB184_130
	jal r0, .LBB184_187
.LBB184_106:
	addi r3, r4, -91
	andi r3, r3, 255
	addi r4, r0, 230
	bltu r3, r4, .LBB184_130
.LBB184_107:
	addi r1, r1, 1
	beq r17, r1, .LBB184_129
.LBB184_108:
	add r3, r15, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB184_128
.LBB184_109:
	andi r5, r3, 223
	beq r5, r12, .LBB184_107
.LBB184_110:
	add r4, r19, r1
	ldbu r4, r4+0
	addi r6, r0, 32
	beq r4, r6, .LBB184_107
.LBB184_111:
	beq r5, r22, .LBB184_106
.LBB184_112:
	bne r3, r28, .LBB184_107
.LBB184_113:
	andi r3, r4, 254
	addi r5, r0, 56
	beq r3, r5, .LBB184_107
.LBB184_114:
	andi r3, r4, 248
	addi r4, r0, 48
	beq r3, r4, .LBB184_107
	jal r0, .LBB184_130
.LBB184_115:
	bne r17, r16, .LBB184_130
.LBB184_116:
	addi r3, sp, 96
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r6, r1, 1180
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r7, r1, 1164
	add r4, r19, r0
	add r5, r16, r0
	jal r31, pic_valid
	beq r1, r0, .LBB184_130
	jal r0, .LBB184_205
.LBB184_117:
	addi r18, sp, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi r18, r18, 2047
	addi lr, r18, 1180
	add lr, lr, r1
	stb lr+0, r0
	beq r10, r0, .LBB184_130
.LBB184_118:
	addi r10, r0, 2
	bne r23, r10, .LBB184_123
.LBB184_119:
	ldbu r10, r14+0
	addi lr, r0, 32
	beq r10, lr, .LBB184_123
.LBB184_120:
	addi lr, r0, 69
	beq r10, lr, .LBB184_122
.LBB184_121:
	addi lr, r0, 101
	bne r10, lr, .LBB184_148
.LBB184_122:
	addi r6, r6, 1
	add r10, r0, r0
	jal r0, .LBB184_149
.LBB184_123:
	add r20, r0, r0
.LBB184_124:
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r8, r9, 1164
	add r8, r8, r20
	stb r8+0, r0
	bge r6, r17, .LBB184_127
.LBB184_125:
	add r8, r19, r6
	ldbu r8, r8+0
	addi r9, r0, 32
	bne r8, r9, .LBB184_127
.LBB184_126:
	addi r6, r6, 1
	bne r17, r6, .LBB184_125
	jal r0, .LBB184_188
.LBB184_127:
	bne r6, r17, .LBB184_130
	jal r0, .LBB184_188
.LBB184_128:
	bne r17, r1, .LBB184_130
.LBB184_129:
	add r1, r15, r17
	ldbu r1, r1+0
	beq r1, r0, .LBB184_207
.LBB184_130:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1180, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1164, r17
	ldw r5, sp+76
	ldw r1, sp+84
	beq r23, r1, .LBB184_145
.LBB184_131:
	ldw r1, sp+52
	bne r23, r1, .LBB184_133
.LBB184_132:
	ldw r5, sp+44
	jal r0, .LBB184_145
.LBB184_133:
	ldw r5, sp+40
	bne r23, r13, .LBB184_145
.LBB184_134:
	add r3, r15, r0
	jal r31, strlen
	blt r1, fp, .LBB184_144
.LBB184_135:
	add r3, r15, r0
	add r4, r0, r0
	jal r0, .LBB184_137
.LBB184_136:
	addi r1, r1, -1
	addi r3, r3, 1
	beq r1, r0, .LBB184_143
.LBB184_137:
	ldbu r5, r3+0
	ble r5, r11, .LBB184_141
.LBB184_138:
	add r4, fp, r0
	beq r5, r12, .LBB184_136
.LBB184_139:
	addi r6, r0, 97
	add r4, fp, r0
	beq r5, r6, .LBB184_136
.LBB184_140:
	addi r6, r0, 120
	add r4, fp, r0
	beq r5, r6, .LBB184_136
	jal r0, .LBB184_144
.LBB184_141:
	beq r5, r28, .LBB184_136
.LBB184_142:
	add r4, fp, r0
	beq r5, r22, .LBB184_136
	jal r0, .LBB184_144
.LBB184_143:
	ldw r5, sp+20
	bne r4, r0, .LBB184_145
.LBB184_144:
	ldw r5, sp+24
.LBB184_145:
	ldw r1, sp+80
	ldbu r1, r1+%lo(ein_noretry)
	beq r1, fp, .LBB184_180
.LBB184_146:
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
	addi r3, r1, 1180
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r4, r1, 1164
	jal r31, conv_retry
	beq r1, r0, .LBB184_181
.LBB184_147:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r19, r1+1180
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r17, r1+1164
	jal r0, .LBB184_52
.LBB184_148:
	addi r10, r0, 1
.LBB184_149:
	bge r6, r17, .LBB184_153
.LBB184_150:
	add lr, r19, r6
	ldbu lr, lr+0
	beq lr, r5, .LBB184_152
.LBB184_151:
	addi r14, r0, 43
	bne lr, r14, .LBB184_153
.LBB184_152:
	addi r10, sp, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	addi r10, r10, 2047
	stb r10+1164, lr
	addi r6, r6, 1
	addi r20, r0, 1
	jal r0, .LBB184_154
.LBB184_153:
	add r20, r0, r0
	bne r10, r0, .LBB184_130
.LBB184_154:
	bge r6, r17, .LBB184_160
.LBB184_155:
	add r10, r20, r17
	sub r10, r10, r6
.LBB184_156:
	add lr, r19, r6
	ldbu lr, lr+0
	andi r14, lr, 248
	sne r14, r14, r8
	andi r18, lr, 254
	sne r18, r18, r9
	and r14, r18, r14
	bne r14, r0, .LBB184_160
.LBB184_157:
	addi r14, r0, 11
	bgtu r20, r14, .LBB184_160
.LBB184_158:
	addi r6, r6, 1
	addi r14, r20, 1
	stw sp+8, r1
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r18, r1, 1164
	ldw r1, sp+8
	add r18, r18, r20
	stb r18+0, lr
	add r20, r14, r0
	bne r17, r6, .LBB184_156
.LBB184_159:
	add r20, r10, r0
	add r6, r17, r0
	jal r0, .LBB184_161
.LBB184_160:
	beq r20, r0, .LBB184_130
.LBB184_161:
	addi r14, sp, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r14, r14, 2047
	addi r10, r14, 1164
	add r10, r10, r20
	ldbu r10, r10+-1
	andi lr, r10, 254
	beq lr, r9, .LBB184_124
.LBB184_162:
	andi r9, r10, 248
	bne r9, r8, .LBB184_130
	jal r0, .LBB184_124
.LBB184_163:
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r22+0, r1
	stw r21+0, r0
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
	jal r0, .LBB184_184
.LBB184_164:
	lui r4, %hi(.L.str.147)
	addi r4, r4, %lo(.L.str.147)
	jal r31, strcpy
	ldw r13, sp+32
	ldw r14, sp+28
	ldw r15, sp+36
.LBB184_165:
	ldw r3, r24+%lo(ein.vb)
	stw r14+0, r3
	jal r31, strlen
	stw r13+0, r1
	add r3, r15, r0
	jal r31, free
	addi r13, r0, 3
	jal r0, .LBB184_184
.LBB184_166:
	addi r13, r0, -1
	jal r0, .LBB184_184
.LBB184_167:
	beq r19, r0, .LBB184_179
.LBB184_168:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.188)
	addi r7, r7, %lo(.L.str.188)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB184_19
.LBB184_169:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB184_170:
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
	bgt r1, r11, .LBB184_170
	jal r0, .LBB184_19
.LBB184_171:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB184_172:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r16, r1, r3
	addi r12, r0, -1
	bgt r16, r12, .LBB184_37
	jal r0, .LBB184_16
.LBB184_173:
	ldw r1, r14+128
	ldw r3, r14+140
	add r1, r1, r3
	stw r22+0, r1
	ldw r1, r14+132
	sub r1, r1, r3
	stw r21+0, r1
	addi r13, r0, 1
	stw r14+148, r13
	stw r14+144, r0
	jal r0, .LBB184_184
.LBB184_174:
	lui r12, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r16, r0, -2
	addi r17, r0, 0
	add r18, r0, r0
	jal r0, .LBB184_176
.LBB184_175:
	addi r11, r18, 1
	add r1, r1, r18
	stb r1+0, r13
	add r3, r14, r0
	jal r31, in_next
	add r13, r1, r0
	add r18, r11, r0
	bgeu r1, r16, .LBB184_24
.LBB184_176:
	addi r4, r18, 2
	ldw r3, r12+%lo(tokcap)
	ldw r1, r15+%lo(tokb)
	blt r4, r3, .LBB184_175
.LBB184_177:
	seq r4, r3, r17
	slli r3, r3, 1
	sub r4, r0, r4
	xori r5, r3, 256
	and r4, r5, r4
	xor r4, r3, r4
	stw r12+%lo(tokcap), r4
	add r3, r1, r0
	jal r31, realloc
	stw r15+%lo(tokb), r1
	bne r1, r0, .LBB184_175
.LBB184_178:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB184_179:
	add r3, r14, r0
	jal r31, end_of_data
	add r13, r12, r0
	jal r0, .LBB184_184
.LBB184_180:
	lui r1, %hi(ein_code)
	stw r1+%lo(ein_code), r5
	add r13, r26, r0
	jal r0, .LBB184_182
.LBB184_181:
	ldw r13, sp+16
.LBB184_182:
	ldw r3, sp+36
.LBB184_183:
	jal r31, free
.LBB184_184:
	add r1, r13, r0
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r28, r3+1244
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r27, r3+1248
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r26, r3+1252
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r25, r3+1256
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r24, r3+1260
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r23, r3+1264
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r22, r3+1268
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1272
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1276
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1280
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1284
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1288
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1292
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1296
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1300
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1304
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1308
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1312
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
	addi sp, sp, 1316
	jalr r0, r31, 0
.LBB184_185:
	ldw r3, r24+%lo(ein.vb)
	ldw r11, sp+36
	add r4, r11, r0
	add r5, r27, r0
	jal r31, memcpy
	ldw r1, sp+32
	stw r1+0, r27
	ldw r1, r24+%lo(ein.vb)
	ldw r3, sp+28
	stw r3+0, r1
	add r3, r11, r0
	jal r31, free
	addi r13, r0, 1
	jal r0, .LBB184_184
.LBB184_186:
	ldw r1, r24+%lo(ein.vb)
	ldw r3, sp+28
	stw r3+0, r1
	ldw r1, sp+32
	stw r1+0, r14
	ldw r3, sp+36
	jal r31, free
	ldw r13, sp+84
	jal r0, .LBB184_184
.LBB184_187:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	stb r6+1164, r0
	add r20, r0, r0
.LBB184_188:
	add r6, r0, r0
	bne r4, r0, .LBB184_190
.LBB184_189:
	stb r3+0, r5
	addi r6, r0, 1
.LBB184_190:
	addi r4, r0, 1
	ldw r13, sp+32
	ldw r14, sp+28
	ldw r15, sp+36
	ldw r8, sp+12
	blt r8, r4, .LBB184_199
.LBB184_191:
	bne r7, r0, .LBB184_199
.LBB184_192:
	sgt r5, r8, r25
	sub r5, r0, r5
	and r5, r8, r5
	sub r7, r1, r5
	blt r7, r4, .LBB184_203
.LBB184_193:
	blt r1, r4, .LBB184_216
.LBB184_194:
	addi r7, sp, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r7, r7, 2047
	addi r4, r7, 1180
	addi r7, r0, 46
	jal r0, .LBB184_197
.LBB184_195:
	addi r8, r6, 1
	add r6, r3, r6
	stb r6+0, r7
.LBB184_196:
	ldbu r9, r4+0
	addi r6, r8, 1
	add r8, r3, r8
	stb r8+0, r9
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB184_216
.LBB184_197:
	beq r5, r1, .LBB184_195
.LBB184_198:
	add r8, r6, r0
	jal r0, .LBB184_196
.LBB184_199:
	blt r1, r4, .LBB184_216
.LBB184_200:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1180
.LBB184_201:
	add r5, r6, r0
	ldbu r7, r4+0
	addi r6, r6, 1
	add r5, r3, r5
	stb r5+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB184_201
	jal r0, .LBB184_216
.LBB184_202:
	ldw r3, r24+%lo(ein.vb)
	ldw r1, sp+28
	stw r1+0, r3
	jal r31, strlen
	add r17, r1, r0
	jal r0, .LBB184_208
.LBB184_203:
	add r5, r3, r6
	addi r8, r0, 46
	stb r5+0, r8
	addi r8, r6, 1
	addi r5, r0, -1
	ble r7, r5, .LBB184_210
.LBB184_204:
	add r6, r8, r0
	jal r0, .LBB184_213
.LBB184_205:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r3, r1+1164
	ldw r1, r24+%lo(ein.vb)
	addi r4, r0, -1
	ble r3, r4, .LBB184_219
.LBB184_206:
	add r17, r0, r0
	jal r0, .LBB184_220
.LBB184_207:
	ldw r3, r24+%lo(ein.vb)
	add r4, r19, r0
	add r5, r17, r0
	jal r31, memcpy
	ldw r1, r24+%lo(ein.vb)
	ldw r3, sp+28
	stw r3+0, r1
	addi r13, r0, 1
.LBB184_208:
	ldw lr, sp+32
	ldw r3, sp+36
.LBB184_209:
	stw lr+0, r17
	jal r0, .LBB184_183
.LBB184_210:
	sub r5, r0, r7
	sgt r7, r5, r4
	sub r7, r0, r7
	xori r5, r5, 1
	and r5, r5, r7
	xori r7, r5, 1
	add r5, r6, r7
	add r6, r3, r8
	addi r8, r0, 48
.LBB184_211:
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r7, r0, .LBB184_211
.LBB184_212:
	addi r6, r5, 1
.LBB184_213:
	blt r1, r4, .LBB184_216
.LBB184_214:
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1180
.LBB184_215:
	add r5, r6, r0
	ldbu r7, r4+0
	addi r6, r6, 1
	add r5, r3, r5
	stb r5+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB184_215
.LBB184_216:
	beq r20, r0, .LBB184_218
.LBB184_217:
	addi r12, r6, 1
	add r1, r3, r6
	addi r4, r0, 69
	stb r1+0, r4
	add r1, r3, r12
	addi r5, sp, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r5, r5, 2047
	addi r4, r5, 1164
	add r11, r3, r0
	add r3, r1, r0
	jal r31, strcpy
	add r3, r11, r0
	add r6, r12, r20
.LBB184_218:
	add r1, r3, r6
	stb r1+0, r0
	jal r0, .LBB184_165
.LBB184_219:
	addi r3, r0, 45
	stb r1+0, r3
	addi r17, r0, 1
.LBB184_220:
	ldw lr, sp+32
	ldw r3, sp+36
	lui r5, 4
	addi r7, r5, 1032
	addi r6, sp, 96
	add r7, r6, r7
	ldw r12, r7+0
	addi r5, r5, 1028
	add r5, r6, r5
	ldw r5, r5+0
	addi r6, r0, 46
	ldw r11, sp+28
	ble r12, r5, .LBB184_223
.LBB184_221:
	add r8, r1, r17
	stb r8+0, r6
	add r7, r17, r12
	sub r7, r7, r5
	addi r17, r7, 1
	sub r7, r12, r5
	addi r8, r8, 1
	addi r9, r0, 48
.LBB184_222:
	stb r8+0, r9
	addi r7, r7, -1
	addi r8, r8, 1
	bne r7, r0, .LBB184_222
.LBB184_223:
	addi r7, r0, 1
	blt r5, r7, .LBB184_229
.LBB184_224:
	addi r9, sp, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r9, r9, 2047
	addi r8, r9, 1180
	jal r0, .LBB184_227
.LBB184_225:
	addi r9, r17, 1
	add r10, r1, r17
	stb r10+0, r6
.LBB184_226:
	ldbu r10, r8+0
	addi r17, r9, 1
	add r9, r1, r9
	stb r9+0, r10
	addi r5, r5, -1
	addi r8, r8, 1
	beq r5, r0, .LBB184_229
.LBB184_227:
	beq r12, r5, .LBB184_225
.LBB184_228:
	add r9, r17, r0
	jal r0, .LBB184_226
.LBB184_229:
	bgt r12, r4, .LBB184_232
.LBB184_230:
	addi r4, r0, 48
.LBB184_231:
	add r5, r17, r0
	addi r17, r17, 1
	add r5, r1, r5
	stb r5+0, r4
	addi r5, r12, 1
	sltu r6, r5, r12
	add r12, r5, r0
	bne r6, r7, .LBB184_231
.LBB184_232:
	add r4, r1, r17
	stb r4+0, r0
	stw r11+0, r1
	jal r0, .LBB184_209
.Lfunc_end184:
	.size	ein, .Lfunc_end184-ein
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI184_0,@object
.LJTI184_0:
	.word	.LBB184_54
	.word	.LBB184_54
	.word	.LBB184_74
	.word	.LBB184_185
	.word	.LBB184_83
	.size	.LJTI184_0, 20
                                        # -- End function
	.text
	.globl	pli_ein                         # -- Begin function pli_ein
	.p2align	2
	.type	pli_ein,@function
pli_ein:                                # @pli_ein
# %bb.0:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	add r11, r3, r0
	jal r31, ein
	blt r1, r0, .LBB185_2
.LBB185_1:
	ldw r3, r11+164
	addi r3, r3, 1
	stw r11+164, r3
.LBB185_2:
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end185:
	.size	pli_ein, .Lfunc_end185-pli_ein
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
	addi sp, sp, -1224
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1228, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1224, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1220, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1216, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1212, r15
	add r13, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r11, r4, r0
	add r12, r3, r0
	add r3, r6, r0
	jal r31, strlen
	addi r3, sp, 144
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB186_4
.LBB186_1:
	stw sp+12, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 144
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+8, r1
	addi r14, r0, 618
.LBB186_2:
	ldw r4, sp+12
	ldw r5, sp+8
	addi r3, sp, 144
	addi r6, sp, 112
	addi r7, sp, 108
	jal r31, pic_valid
	bne r1, r0, .LBB186_7
.LBB186_3:
	addi r3, sp, 12
	addi r4, sp, 8
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB186_2
	jal r0, .LBB186_17
.LBB186_4:
	lui r7, %hi(.L.str.98)
	addi r7, r7, %lo(.L.str.98)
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
	ble r1, r11, .LBB186_17
.LBB186_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB186_6:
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
	bgt r1, r11, .LBB186_6
	jal r0, .LBB186_17
.LBB186_7:
	addi r3, sp, 16
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 144
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB186_10
.LBB186_8:
	addi r4, sp, 16
	addi r4, r4, 12
	addi r5, sp, 112
	addi r5, r5, -1
.LBB186_9:
	add r6, r3, r0
	addi r3, r3, -1
	add r7, r5, r6
	ldbu r7, r7+0
	addi r7, r7, -48
	ldw r8, sp+20
	addi r9, r8, 1
	stw sp+20, r9
	add r8, r4, r8
	stb r8+0, r7
	bgtu r6, r1, .LBB186_9
.LBB186_10:
	addi r3, r15, 1032
	addi r4, sp, 144
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+24, r3
	ldw r3, sp+108
	srli r3, r3, 31
	stw sp+16, r3
	ldw r3, sp+20
	blt r3, r1, .LBB186_14
.LBB186_11:
	addi r4, sp, 16
	addi r4, r4, 11
.LBB186_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB186_16
.LBB186_13:
	addi r3, r5, -1
	stw sp+20, r3
	bgtu r5, r1, .LBB186_12
	jal r0, .LBB186_15
.LBB186_14:
	bne r3, r0, .LBB186_16
.LBB186_15:
	stw sp+16, r0
.LBB186_16:
	addi r5, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB186_17:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1212
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r14, r1+1216
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r13, r1+1220
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1224
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r11, r1+1228
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1232
	jalr r0, r31, 0
.Lfunc_end186:
	.size	pli_pic_value, .Lfunc_end186-pli_pic_value
                                        # -- End function
	.p2align	2                               # -- Begin function pic_parse
	.type	pic_parse,@function
pic_parse:                              # @pic_parse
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
	add r13, r5, r0
	add r12, r4, r0
	add r11, r3, r0
	lui r18, 4
	addi r1, r18, 1024
	add r14, r3, r1
	addi r1, r18, 1028
	add r17, r3, r1
	addi r1, r18, 1032
	add r15, r3, r1
	addi r1, r18, 1052
	add r16, r3, r1
	stw r14+32, r0
	stw r14+28, r0
	stw r14+24, r0
	stw r14+20, r0
	stw r14+16, r0
	stw r14+12, r0
	stw r14+8, r0
	stw r14+4, r0
	stw r14+0, r0
	addi r3, sp, 8
	addi r5, r0, 256
	add r4, r0, r0
	jal r31, memset
	addi r3, r0, 1
	blt r13, r3, .LBB187_79
.LBB187_1:
	addi r1, r18, 1036
	add r6, r11, r1
	addi r1, r18, 1040
	add r7, r11, r1
	addi r1, r18, 1044
	add r8, r11, r1
	addi r1, r18, 1048
	add r9, r11, r1
	addi r1, r18, 1056
	add r4, r11, r1
	addi r10, r0, 102
	addi lr, r0, 127
	addi r18, r0, 136
	addi r19, r0, 67
	addi r20, r0, 1
	addi r21, r0, 90
	addi r22, r0, 62
	add r23, r0, r0
	add r5, r0, r0
	jal r0, .LBB187_5
.LBB187_2:
	addi r5, r5, 1
.LBB187_3:
	ldw r1, r24+132
	ldw r24, r6+0
	add r1, r24, r1
	stw r6+0, r1
.LBB187_4:
	bge r5, r13, .LBB187_79
.LBB187_5:
	add r25, r12, r5
	ldbu r1, r25+0
	ori  r1, r1, 32
	beq r1, r10, .LBB187_63
.LBB187_6:
	ldw r1, r14+0
	bgt r1, lr, .LBB187_96
.LBB187_7:
	addi r24, r1, 1
	stw r14+0, r24
	mul r1, r1, r18
	add r24, r11, r1
	stw r24+132, r0
	ldbu r28, r25+0
	addi r25, r28, -60
	bgtu r25, r22, .LBB187_34
.LBB187_8:
	add r1, r0, r0
	slli r25, r25, 2
	lui r26, %hi(.LJTI187_0)
	addi r26, r26, %lo(.LJTI187_0)
	add r25, r26, r25
	ldw fp, r25+0
	add r27, r20, r0
	add r26, r19, r0
	add r25, r21, r0
	jalr r0, fp, 0
.LBB187_9:
	addi r5, r5, 1
	addi r1, r0, 60
	stb r24+0, r1
	bge r5, r13, .LBB187_3
.LBB187_10:
	addi r25, r24, 1
.LBB187_11:
	add r26, r12, r5
	ldbu r26, r26+0
	beq r26, r1, .LBB187_13
.LBB187_12:
	bne r26, r22, .LBB187_19
	jal r0, .LBB187_2
.LBB187_13:
	addi r27, r5, 1
	bge r27, r13, .LBB187_19
.LBB187_14:
	add r27, r12, r27
	ldbu r28, r27+0
	bne r28, r1, .LBB187_16
.LBB187_15:
	ldw r26, r24+132
	addi r27, r26, 1
	stw r24+132, r27
	add r26, r25, r26
	stb r26+0, r1
	jal r0, .LBB187_18
.LBB187_16:
	ldbu r27, r27+0
	bne r27, r22, .LBB187_19
.LBB187_17:
	ldw r26, r24+132
	addi r27, r26, 1
	stw r24+132, r27
	add r26, r25, r26
	stb r26+0, r22
.LBB187_18:
	addi r5, r5, 2
	blt r5, r13, .LBB187_11
	jal r0, .LBB187_3
.LBB187_19:
	ldw r27, r24+132
	addi r28, r0, 126
	bgt r27, r28, .LBB187_96
.LBB187_20:
	addi r5, r5, 1
	addi r28, r27, 1
	stw r24+132, r28
	add r27, r25, r27
	stb r27+0, r26
	blt r5, r13, .LBB187_11
	jal r0, .LBB187_3
.LBB187_21:
	addi r26, r0, 68
	add r27, r0, r0
.LBB187_22:
	addi r1, r5, 1
	bge r1, r13, .LBB187_96
.LBB187_23:
	add r1, r12, r1
	ldbu r1, r1+0
	addi r25, r1, -98
	addi r28, r0, 24
	bgtu r25, r28, .LBB187_38
.LBB187_24:
	beq r25, r0, .LBB187_36
.LBB187_25:
	addi r28, r0, 16
	bne r25, r28, .LBB187_37
.LBB187_26:
	addi r1, r0, 82
	jal r0, .LBB187_38
.LBB187_27:
	addi r25, r0, 84
	jal r0, .LBB187_42
.LBB187_28:
	addi r25, r0, 73
	jal r0, .LBB187_42
.LBB187_29:
	addi r25, r0, 66
	jal r0, .LBB187_42
.LBB187_30:
	addi r25, r0, 89
	jal r0, .LBB187_42
.LBB187_31:
	addi r25, r0, 83
	jal r0, .LBB187_42
.LBB187_32:
	addi r25, r0, 82
	jal r0, .LBB187_42
.LBB187_33:
	addi r25, r0, 86
	jal r0, .LBB187_42
.LBB187_34:
	addi r1, r28, -67
	andi r1, r1, 255
	addi r25, r0, 1
	bgtu r1, r25, .LBB187_40
.LBB187_35:
	addi r1, r0, 67
	seq r27, r28, r1
	add r26, r28, r0
	addi r1, r5, 1
	blt r1, r13, .LBB187_23
	jal r0, .LBB187_96
.LBB187_36:
	addi r1, r0, 66
	jal r0, .LBB187_38
.LBB187_37:
	addi r28, r0, 1
	sll r25, r28, r25
	lui r28, 6496
	addi r28, r28, 158
	and r25, r25, r28
	bne r25, r0, .LBB187_96
.LBB187_38:
	sub r25, r0, r27
	andi r25, r25, 16
	addi r25, r25, 66
	bne r1, r25, .LBB187_96
.LBB187_39:
	stb r24+0, r26
	ldw r1, r6+0
	addi r1, r1, 2
	stw r6+0, r1
	addi r1, r0, 1
	stw r9+0, r1
	addi r5, r5, 2
	jal r0, .LBB187_4
.LBB187_40:
	addi r1, r28, -36
	addi r25, r0, 54
	bgtu r1, r25, .LBB187_96
.LBB187_41:
	slli r1, r1, 2
	lui r25, %hi(.LJTI187_1)
	addi r25, r25, %lo(.LJTI187_1)
	add r1, r25, r1
	ldw r26, r1+0
	add r25, r28, r0
	add r1, r0, r0
	jalr r0, r26, 0
.LBB187_42:
	stb r24+0, r25
	addi r5, r5, 1
	addi r1, r0, 86
	bne r25, r1, .LBB187_45
.LBB187_43:
	bne r23, r0, .LBB187_96
.LBB187_44:
	addi r23, r0, 1
	jal r0, .LBB187_4
.LBB187_45:
	ldw r1, r6+0
	addi r1, r1, 1
	stw r6+0, r1
	addi r1, r25, -36
	addi r24, r0, 54
	bgtu r1, r24, .LBB187_4
.LBB187_46:
	slli r24, r1, 2
	lui r26, %hi(.LJTI187_2)
	addi r26, r26, %lo(.LJTI187_2)
	add r26, r26, r24
	ldw r26, r26+0
	jalr r0, r26, 0
.LBB187_47:
	addi r26, r0, 1
	stw r9+0, r26
	addi r26, r25, -40
	addi r27, r0, 43
	bgtu r26, r27, .LBB187_4
.LBB187_48:
	slli r26, r26, 2
	lui r27, %hi(.LJTI187_3)
	addi r27, r27, %lo(.LJTI187_3)
	add r26, r27, r26
	ldw r26, r26+0
	jalr r0, r26, 0
.LBB187_49:
	addi r26, r0, 1
	stw r7+0, r26
	addi r27, r25, -57
	addi r28, r0, 27
	bgtu r27, r28, .LBB187_4
.LBB187_50:
	sll r28, r26, r27
	lui fp, 40976
	and fp, r28, fp
	bne fp, r0, .LBB187_53
.LBB187_51:
	andi r28, r28, 33
	bne r28, r0, .LBB187_58
.LBB187_52:
	addi r28, r0, 26
	beq r27, r28, .LBB187_55
	jal r0, .LBB187_4
.LBB187_53:
	stw r9+0, r26
	addi r27, r25, -73
	addi r28, r0, 11
	bgtu r27, r28, .LBB187_4
.LBB187_54:
	slli r27, r27, 2
	lui r28, %hi(.LJTI187_4)
	addi r28, r28, %lo(.LJTI187_4)
	add r27, r28, r27
	ldw r27, r27+0
	jalr r0, r27, 0
.LBB187_55:
	stw r9+0, r26
.LBB187_56:
	addi r26, sp, 8
	add r26, r26, r25
	ldbu r26, r26+0
	bne r26, r0, .LBB187_58
	jal r0, .LBB187_60
.LBB187_57:
	addi r26, r0, 1
	stw r8+0, r26
.LBB187_58:
	ldw r26, r17+0
	addi r26, r26, 1
	stw r17+0, r26
	beq r23, r0, .LBB187_60
.LBB187_59:
	ldw r26, r15+0
	addi r26, r26, 1
	stw r15+0, r26
.LBB187_60:
	addi r26, r0, 47
	bgtu r1, r26, .LBB187_4
.LBB187_61:
	lui r1, %hi(.LJTI187_5)
	addi r1, r1, %lo(.LJTI187_5)
	add r1, r1, r24
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB187_62:
	addi r1, sp, 8
	add r1, r1, r25
	addi r24, r0, 1
	stb r1+0, r24
	jal r0, .LBB187_4
.LBB187_63:
	addi r1, r5, 1
	bge r1, r13, .LBB187_96
.LBB187_64:
	add r1, r12, r1
	ldbu r1, r1+0
	addi r6, r0, 40
	bne r1, r6, .LBB187_96
.LBB187_65:
	addi r1, r5, 2
	addi r6, r0, 1
	bge r1, r13, .LBB187_69
.LBB187_66:
	add r7, r12, r1
	ldbu r7, r7+0
	addi r8, r0, 45
	beq r7, r8, .LBB187_68
.LBB187_67:
	addi r9, r0, 43
	bne r7, r9, .LBB187_69
.LBB187_68:
	sne r6, r7, r8
	addi r1, r5, 3
.LBB187_69:
	ble r13, r1, .LBB187_96
.LBB187_70:
	sub r5, r13, r1
	add r9, r12, r1
	addi r10, r0, 56
	addi lr, r0, 48
	addi r12, r0, 10
	addi r13, r0, 999
	add r8, r0, r0
	add r7, r0, r0
.LBB187_71:
	add r1, r9, r8
	ldbu r1, r1+0
	andi r18, r1, 254
	beq r18, r10, .LBB187_73
.LBB187_72:
	andi r18, r1, 248
	bne r18, lr, .LBB187_75
.LBB187_73:
	slli r1, r1, 24
	srai r1, r1, 24
	mul r7, r7, r12
	add r1, r7, r1
	addi r7, r1, -48
	bgt r7, r13, .LBB187_96
.LBB187_74:
	addi r8, r8, 1
	add r1, r0, r0
	bne r5, r8, .LBB187_71
	jal r0, .LBB187_97
.LBB187_75:
	beq r8, r0, .LBB187_96
.LBB187_76:
	addi r9, r0, 41
	bne r1, r9, .LBB187_96
.LBB187_77:
	addi r5, r5, -1
	add r1, r0, r0
	bne r5, r8, .LBB187_97
.LBB187_78:
	sub r1, r0, r7
	xor r5, r7, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r1, r1, r5
	stw r16+0, r1
	addi r1, r0, 1
	stw r4+0, r1
.LBB187_79:
	ldw r1, r17+0
	addi r1, r1, -16
	addi r4, r0, -15
	bltu r1, r4, .LBB187_96
.LBB187_80:
	ldw r1, r15+0
	ldw r4, r16+0
	sub r1, r1, r4
	stw r15+0, r1
	addi r1, r1, -128
	addi r4, r0, -256
	bltu r1, r4, .LBB187_96
.LBB187_81:
	ldw r4, r14+0
	blt r4, r3, .LBB187_87
.LBB187_82:
	addi r1, r0, 41
	add r6, r11, r0
	add r7, r4, r0
	add r5, r0, r0
.LBB187_83:
	ldbu r8, r6+0
	seq r8, r8, r1
	add r5, r5, r8
	addi r7, r7, -1
	addi r6, r6, 136
	bne r7, r0, .LBB187_83
.LBB187_84:
	bgtu r5, r3, .LBB187_96
.LBB187_85:
	ldb r6, sp+48
	bne r5, r3, .LBB187_88
.LBB187_86:
	addi r5, r0, 136
	mul r5, r4, r5
	add r5, r11, r5
	ldbu r5, r5+-136
	seq r1, r5, r1
	jal r0, .LBB187_89
.LBB187_87:
	ldbu r1, sp+48
	addi r3, r0, 0
	seq r1, r1, r3
	jal r0, .LBB187_97
.LBB187_88:
	add r1, r0, r0
.LBB187_89:
	bne r1, r6, .LBB187_96
.LBB187_90:
	addi r1, r0, 73
	addi r6, r0, 84
	addi r7, r0, 82
	add r8, r11, r0
	add r9, r4, r0
	add r5, r0, r0
	jal r0, .LBB187_92
.LBB187_91:
	add r5, r5, r10
	addi r9, r9, -1
	addi r8, r8, 136
	beq r9, r0, .LBB187_95
.LBB187_92:
	ldbu lr, r8+0
	add r10, r3, r0
	beq lr, r1, .LBB187_91
.LBB187_93:
	add r10, r3, r0
	beq lr, r6, .LBB187_91
.LBB187_94:
	seq r10, lr, r7
	jal r0, .LBB187_91
.LBB187_95:
	addi r3, r0, 1
	bleu r5, r3, .LBB187_98
.LBB187_96:
	add r1, r0, r0
.LBB187_97:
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
.LBB187_98:
	bne r5, r3, .LBB187_103
.LBB187_99:
	addi r5, r0, 43
	lui r6, %hi(.LJTI187_6)
	addi r6, r6, %lo(.LJTI187_6)
	jal r0, .LBB187_101
.LBB187_100:
	addi r4, r4, -1
	addi r11, r11, 136
	beq r4, r0, .LBB187_103
.LBB187_101:
	ldbu r1, r11+0
	addi r1, r1, -40
	bgtu r1, r5, .LBB187_100
.LBB187_102:
	slli r1, r1, 2
	add r1, r6, r1
	ldw r7, r1+0
	add r1, r0, r0
	jalr r0, r7, 0
.LBB187_103:
	add r1, r3, r0
	jal r0, .LBB187_97
.Lfunc_end187:
	.size	pic_parse, .Lfunc_end187-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI187_0,@object
.LJTI187_0:
	.word	.LBB187_9
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_29
	.word	.LBB187_22
	.word	.LBB187_21
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_28
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_32
	.word	.LBB187_31
	.word	.LBB187_27
	.word	.LBB187_34
	.word	.LBB187_33
	.word	.LBB187_34
	.word	.LBB187_34
	.word	.LBB187_30
	.word	.LBB187_42
	.size	.LJTI187_0, 252
	.type	.LJTI187_1,@object
.LJTI187_1:
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_42
	.word	.LBB187_42
	.size	.LJTI187_1, 220
	.type	.LJTI187_2,@object
.LJTI187_2:
	.word	.LBB187_56
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_47
	.word	.LBB187_4
	.word	.LBB187_57
	.word	.LBB187_47
	.word	.LBB187_4
	.word	.LBB187_47
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_49
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_49
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_49
	.word	.LBB187_47
	.word	.LBB187_49
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_58
	.size	.LJTI187_2, 220
	.type	.LJTI187_3,@object
.LJTI187_3:
	.word	.LBB187_56
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_56
	.word	.LBB187_4
	.word	.LBB187_56
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_56
	.size	.LJTI187_3, 176
	.type	.LJTI187_4,@object
.LJTI187_4:
	.word	.LBB187_58
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_58
	.word	.LBB187_55
	.word	.LBB187_58
	.size	.LJTI187_4, 48
	.type	.LJTI187_5,@object
.LJTI187_5:
	.word	.LBB187_62
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_62
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_62
	.word	.LBB187_4
	.word	.LBB187_62
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_4
	.word	.LBB187_62
	.size	.LJTI187_5, 192
	.type	.LJTI187_6,@object
.LJTI187_6:
	.word	.LBB187_97
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_97
	.word	.LBB187_100
	.word	.LBB187_97
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_97
	.word	.LBB187_97
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_100
	.word	.LBB187_97
	.size	.LJTI187_6, 176
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_valid
	.type	pic_valid,@function
pic_valid:                              # @pic_valid
# %bb.0:
	addi sp, sp, -332
	stw sp+0, lr
	stw sp+328, r11
	stw sp+324, r12
	stw sp+320, r13
	stw sp+316, r14
	stw sp+312, r15
	stw sp+308, r16
	stw sp+304, r17
	stw sp+300, r18
	stw sp+296, r19
	stw sp+292, r20
	stw sp+288, r21
	stw sp+284, r22
	stw sp+280, r23
	stw sp+276, r24
	stw sp+272, r25
	stw sp+268, r26
	stw sp+264, r27
	stw sp+260, r28
	add r14, r4, r0
	lui r1, 4
	addi r4, r1, 1036
	add r4, r3, r4
	ldw r4, r4+0
	add r12, r0, r0
	bne r5, r4, .LBB188_55
.LBB188_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB188_55
.LBB188_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r4, r1+0
	addi r12, r0, 1
	lui r17, 6512
	lui r18, %hi(.Lswitch.table.pic_expand)
	addi r18, r18, %lo(.Lswitch.table.pic_expand)
	blt r4, r12, .LBB188_34
.LBB188_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI188_0)
	addi r9, r9, %lo(.LJTI188_0)
	addi r10, r0, 48
	addi lr, r0, 56
	addi r16, r0, 24
	addi r19, r17, 159
	lui r20, %hi(.LJTI188_1)
	addi r20, r20, %lo(.LJTI188_1)
	addi r21, r0, 49
	add r22, r0, r0
	add r23, r0, r0
	add r24, r0, r0
	jal r0, .LBB188_6
.LBB188_4:
	ldw r25, r26+132
	add r22, r25, r22
.LBB188_5:
	addi r24, r24, 1
	ldw r25, r1+0
	bge r24, r25, .LBB188_34
.LBB188_6:
	mul r25, r24, r4
	add r26, r3, r25
	ldbu r25, r26+0
	beq r25, r5, .LBB188_5
.LBB188_7:
	beq r25, r6, .LBB188_4
.LBB188_8:
	addi r26, r25, -67
	andi r26, r26, 255
	bgtu r26, r7, .LBB188_10
.LBB188_9:
	addi r22, r22, 2
	jal r0, .LBB188_5
.LBB188_10:
	addi r26, r25, -36
	bgtu r26, r8, .LBB188_33
.LBB188_11:
	slli r26, r26, 2
	add r26, r9, r26
	ldw r26, r26+0
	jalr r0, r26, 0
.LBB188_12:
	add r26, r24, r0
	add r27, r3, r0
	beq r24, r0, .LBB188_33
.LBB188_13:
	ldbu r28, r27+0
	beq r28, r25, .LBB188_15
.LBB188_14:
	addi r27, r27, 136
	addi r26, r26, -1
	bne r26, r0, .LBB188_13
	jal r0, .LBB188_33
.LBB188_15:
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
	jal r0, .LBB188_33
.LBB188_16:
	add r25, r14, r22
	ldbu r25, r25+0
	addi r26, r25, -98
	andi r26, r26, 255
	bgtu r26, r16, .LBB188_19
.LBB188_17:
	srl r27, r19, r26
	andi r27, r27, 1
	beq r27, r0, .LBB188_19
.LBB188_18:
	add r25, r26, r18
	ldbu r25, r25+0
.LBB188_19:
	andi r26, r25, 254
	beq r26, lr, .LBB188_32
.LBB188_20:
	andi r26, r25, 248
	beq r26, r10, .LBB188_32
.LBB188_21:
	andi r25, r25, 255
	addi r25, r25, -65
	bgtu r25, r6, .LBB188_56
.LBB188_22:
	slli r25, r25, 2
	add r25, r20, r25
	ldw r26, r25+0
	add r25, r10, r0
	jalr r0, r26, 0
.LBB188_23:
	add r25, r21, r0
	jal r0, .LBB188_32
.LBB188_24:
	addi r25, r0, 52
	jal r0, .LBB188_32
.LBB188_25:
	add r25, r8, r0
	jal r0, .LBB188_32
.LBB188_26:
	addi r25, r0, 53
	jal r0, .LBB188_32
.LBB188_27:
	addi r25, r0, 51
	jal r0, .LBB188_32
.LBB188_28:
	add r25, lr, r0
	jal r0, .LBB188_32
.LBB188_29:
	addi r25, r0, 50
	jal r0, .LBB188_32
.LBB188_30:
	addi r25, r0, 55
	jal r0, .LBB188_32
.LBB188_31:
	addi r25, r0, 57
.LBB188_32:
	add r26, r15, r23
	stb r26+0, r25
	addi r23, r23, 1
.LBB188_33:
	addi r22, r22, 1
	jal r0, .LBB188_5
.LBB188_34:
	addi r6, sp, 4
	add r21, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB188_54
.LBB188_35:
	addi r19, r0, 24
	addi r20, r17, 159
	add r1, r0, r0
	add r3, r21, r0
.LBB188_36:
	addi r4, sp, 4
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r19, .LBB188_39
.LBB188_37:
	srl r6, r20, r5
	andi r6, r6, 1
	beq r6, r0, .LBB188_39
.LBB188_38:
	add r4, r5, r18
	ldbu r4, r4+0
.LBB188_39:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r19, .LBB188_42
.LBB188_40:
	srl r7, r20, r6
	andi r7, r7, 1
	beq r7, r0, .LBB188_42
.LBB188_41:
	add r5, r6, r18
	ldbu r5, r5+0
.LBB188_42:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB188_45
.LBB188_43:
	addi r1, r1, 1
	bne r13, r1, .LBB188_36
.LBB188_44:
	add r16, r12, r0
	jal r0, .LBB188_54
.LBB188_45:
	addi r16, r0, -1
	addi r17, sp, 4
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB188_46:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r19, .LBB188_49
.LBB188_47:
	srl r4, r20, r3
	andi r4, r4, 1
	beq r4, r0, .LBB188_49
.LBB188_48:
	add r1, r3, r18
	ldbu r1, r1+0
.LBB188_49:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r19, .LBB188_52
.LBB188_50:
	srl r5, r20, r4
	andi r5, r5, 1
	beq r5, r0, .LBB188_52
.LBB188_51:
	add r3, r4, r18
	ldbu r3, r3+0
.LBB188_52:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB188_57
.LBB188_53:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB188_46
.LBB188_54:
	stw r11+0, r16
.LBB188_55:
	add r1, r12, r0
	ldw r28, sp+260
	ldw r27, sp+264
	ldw r26, sp+268
	ldw r25, sp+272
	ldw r24, sp+276
	ldw r23, sp+280
	ldw r22, sp+284
	ldw r21, sp+288
	ldw r20, sp+292
	ldw r19, sp+296
	ldw r18, sp+300
	ldw r17, sp+304
	ldw r16, sp+308
	ldw r15, sp+312
	ldw r14, sp+316
	ldw r13, sp+320
	ldw r12, sp+324
	ldw r11, sp+328
	ldw lr, sp+0
	addi sp, sp, 332
	jalr r0, r31, 0
.LBB188_56:
	add r1, r15, r23
	stb r1+0, r0
.LBB188_57:
	add r12, r0, r0
	jal r0, .LBB188_55
.Lfunc_end188:
	.size	pic_valid, .Lfunc_end188-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI188_0,@object
.LJTI188_0:
	.word	.LBB188_12
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_12
	.word	.LBB188_33
	.word	.LBB188_15
	.word	.LBB188_12
	.word	.LBB188_33
	.word	.LBB188_12
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_15
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_15
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_16
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_16
	.word	.LBB188_12
	.word	.LBB188_16
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_33
	.word	.LBB188_15
	.word	.LBB188_15
	.size	.LJTI188_0, 220
	.type	.LJTI188_1,@object
.LJTI188_1:
	.word	.LBB188_23
	.word	.LBB188_29
	.word	.LBB188_27
	.word	.LBB188_24
	.word	.LBB188_26
	.word	.LBB188_25
	.word	.LBB188_30
	.word	.LBB188_28
	.word	.LBB188_31
	.word	.LBB188_23
	.word	.LBB188_29
	.word	.LBB188_27
	.word	.LBB188_24
	.word	.LBB188_26
	.word	.LBB188_25
	.word	.LBB188_30
	.word	.LBB188_28
	.word	.LBB188_31
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_56
	.word	.LBB188_32
	.word	.LBB188_56
	.word	.LBB188_32
	.size	.LJTI188_1, 244
                                        # -- End function
	.text
	.globl	pli_pic_store                   # -- Begin function pli_pic_store
	.p2align	2
	.type	pli_pic_store,@function
pli_pic_store:                          # @pli_pic_store
# %bb.0:
	addi sp, sp, -372
	stw sp+0, lr
	stw sp+368, r11
	stw sp+364, r12
	stw sp+360, r13
	stw sp+356, r14
	add r9, r7, r0
	add r1, r4, r0
	add r11, r3, r0
	andi r3, r6, 255
	srli r7, r3, 1
	slli r4, r6, 16
	srai r4, r4, 24
	stw sp+272, r4
	add r4, r5, r7
	ldbu r6, r4+0
	andi r4, r6, 15
	addi r10, r0, 13
	seq r10, r4, r10
	addi lr, r0, 11
	seq r4, r4, lr
	or  r4, r10, r4
	stw sp+264, r4
	addi r4, sp, 264
	srli r6, r6, 4
	stb sp+276, r6
	beq r7, r0, .LBB189_4
.LBB189_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB189_2:
	add lr, r7, r0
	addi r7, r7, -1
	add r12, r5, lr
	ldbu r12, r12+0
	andi r13, r12, 15
	addi r14, sp, 264
	add r14, r14, r6
	stb r14+13, r13
	srli r12, r12, 4
	stb r14+14, r12
	addi r6, r6, 2
	bgtu lr, r10, .LBB189_2
.LBB189_3:
	addi r5, r6, 1
	jal r0, .LBB189_5
.LBB189_4:
	addi r5, r0, 1
.LBB189_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+268, r5
	beq r3, r0, .LBB189_11
.LBB189_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB189_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB189_7
.LBB189_8:
	addi r3, sp, 264
	addi r3, r3, 11
	addi r4, r0, 1
.LBB189_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB189_12
.LBB189_10:
	addi r5, r6, -1
	stw sp+268, r5
	bgtu r6, r4, .LBB189_9
.LBB189_11:
	stw sp+264, r0
.LBB189_12:
	addi r4, sp, 264
	addi r6, sp, 8
	addi r7, sp, 4
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB189_14
.LBB189_13:
	ldw r5, sp+4
	addi r4, sp, 8
	add r3, r11, r0
	jal r31, memcpy
.LBB189_14:
	ldw r14, sp+356
	ldw r13, sp+360
	ldw r12, sp+364
	ldw r11, sp+368
	ldw lr, sp+0
	addi sp, sp, 372
	jalr r0, r31, 0
.Lfunc_end189:
	.size	pli_pic_store, .Lfunc_end189-pli_pic_store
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
	addi sp, sp, -1144
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1148, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1144, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1140, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1136, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1132, r15
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1128, r16
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r17
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r18
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1116, r19
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1112, r20
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1108, r21
	add r12, r8, r0
	add r11, r7, r0
	add r14, r6, r0
	add r13, r5, r0
	add r16, r4, r0
	add r15, r3, r0
	jal r31, strlen
	addi r3, sp, 40
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB190_5
.LBB190_1:
	lui r18, 4
	addi r1, r18, 1032
	addi r3, sp, 40
	add r1, r3, r1
	ldw r4, r1+0
	add r3, r16, r0
	jal r31, dec_rescale
	ldw r3, r16+4
	addi r15, r0, 1
	addi r1, r16, 11
	blt r3, r15, .LBB190_6
.LBB190_2:
	addi r4, r0, 1
.LBB190_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB190_9
.LBB190_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB190_3
	jal r0, .LBB190_8
.LBB190_5:
	add r1, r0, r0
	jal r0, .LBB190_32
.LBB190_6:
	bne r3, r0, .LBB190_10
.LBB190_7:
	add r3, r0, r0
.LBB190_8:
	stw r16+0, r0
	jal r0, .LBB190_10
.LBB190_9:
	add r3, r5, r0
.LBB190_10:
	addi r4, r18, 1028
	addi r5, sp, 40
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 8
	blt r4, r15, .LBB190_15
.LBB190_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB190_13
.LBB190_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB190_15
.LBB190_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB190_12
.LBB190_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB190_12
.LBB190_15:
	addi r1, sp, 8
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB190_20
.LBB190_16:
	ble r3, r4, .LBB190_20
.LBB190_17:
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
	ble r1, r17, .LBB190_20
.LBB190_18:
	lui r20, %hi(on_st)
	addi r21, r0, 52
.LBB190_19:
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
	bgt r1, r17, .LBB190_19
.LBB190_20:
	ldw r1, r16+0
	beq r1, r0, .LBB190_26
.LBB190_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB190_26
.LBB190_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB190_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB190_25
.LBB190_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB190_23
	jal r0, .LBB190_26
.LBB190_25:
	add r15, r3, r0
.LBB190_26:
	addi r3, sp, 40
	addi r4, sp, 8
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB190_31
.LBB190_27:
	bne r1, r0, .LBB190_31
.LBB190_28:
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
	ble r1, r12, .LBB190_31
.LBB190_29:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB190_30:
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
	bgt r1, r12, .LBB190_30
.LBB190_31:
	addi r1, r18, 1036
	addi r3, sp, 40
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB190_32:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r21, r3+1108
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r20, r3+1112
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r19, r3+1116
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r18, r3+1120
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r17, r3+1124
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r16, r3+1128
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1132
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1136
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1140
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1144
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1148
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1152
	jalr r0, r31, 0
.Lfunc_end190:
	.size	edit_pic, .Lfunc_end190-edit_pic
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
	addi sp, sp, -1124
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1128, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1124, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1120, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1116, r14
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1112, r15
	add r12, r4, r0
	add r11, r3, r0
	add r3, r4, r0
	jal r31, strlen
	add r13, r1, r0
	addi r5, r0, 1
	blt r1, r5, .LBB191_11
.LBB191_1:
	addi r6, r0, 87
	addi r1, r0, 57
	addi r3, r0, 65
	addi r4, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r9, r12, r0
	add r10, r13, r0
	add lr, r0, r0
	jal r0, .LBB191_3
.LBB191_2:
	addi r10, r10, -1
	addi r9, r9, 1
	beq r10, r0, .LBB191_9
.LBB191_3:
	ldbu r14, r9+0
	ble r14, r6, .LBB191_7
.LBB191_4:
	add lr, r5, r0
	beq r14, r4, .LBB191_2
.LBB191_5:
	add lr, r5, r0
	beq r14, r7, .LBB191_2
.LBB191_6:
	add lr, r5, r0
	beq r14, r8, .LBB191_2
	jal r0, .LBB191_11
.LBB191_7:
	beq r14, r1, .LBB191_2
.LBB191_8:
	add lr, r5, r0
	beq r14, r3, .LBB191_2
	jal r0, .LBB191_11
.LBB191_9:
	beq lr, r0, .LBB191_11
.LBB191_10:
	addi r5, r0, 32
	addi r6, r0, 230
	addi r7, r0, 56
	addi r8, r0, 48
	add r9, r12, r0
	add r10, r13, r0
	jal r0, .LBB191_18
.LBB191_11:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB191_25
.LBB191_12:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB191_27
.LBB191_13:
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
	bgeu r4, r5, .LBB191_28
.LBB191_14:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB191_28
.LBB191_15:
	lui r5, %hi(.Lswitch.table.pli_fpic_store)
	addi r5, r5, %lo(.Lswitch.table.pli_fpic_store)
	add r4, r4, r5
	ldbu r4, r4+0
	jal r0, .LBB191_29
.LBB191_16:
	addi lr, lr, -91
	andi lr, lr, 255
	bltu lr, r6, .LBB191_27
.LBB191_17:
	addi r10, r10, -1
	addi r11, r11, 1
	addi r9, r9, 1
	beq r10, r0, .LBB191_30
.LBB191_18:
	ldbu r14, r9+0
	beq r14, r0, .LBB191_27
.LBB191_19:
	andi r15, r14, 223
	beq r15, r4, .LBB191_17
.LBB191_20:
	ldbu lr, r11+0
	beq lr, r5, .LBB191_17
.LBB191_21:
	beq r15, r3, .LBB191_16
.LBB191_22:
	bne r14, r1, .LBB191_17
.LBB191_23:
	andi r14, lr, 254
	beq r14, r7, .LBB191_17
.LBB191_24:
	andi lr, lr, 248
	beq lr, r8, .LBB191_17
	jal r0, .LBB191_27
.LBB191_25:
	addi r3, sp, 44
	add r4, r12, r0
	add r5, r13, r0
	jal r31, pic_parse
	beq r1, r0, .LBB191_27
.LBB191_26:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 44
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 12
	addi r7, sp, 8
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB191_31
.LBB191_27:
	add r1, r0, r0
	jal r0, .LBB191_31
.LBB191_28:
	addi r4, r0, 69
	seq r4, r3, r4
.LBB191_29:
	add r1, r4, r1
	lui r4, %hi(fpe+17420)
	ldw r4, r4+%lo(fpe+17420)
	add r5, r1, r4
	addi r6, sp, 44
	add r4, r11, r0
	jal r31, pic_fvalid
	jal r0, .LBB191_31
.LBB191_30:
	add r1, r12, r13
	ldbu r1, r1+0
	addi r3, r0, 0
	seq r1, r1, r3
.LBB191_31:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r15, r3+1112
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1116
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1120
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1124
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1128
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1132
	jalr r0, r31, 0
.Lfunc_end191:
	.size	pli_pic_valid, .Lfunc_end191-pli_pic_valid
                                        # -- End function
	.p2align	2                               # -- Begin function pic_fdelim
	.type	pic_fdelim,@function
pic_fdelim:                             # @pic_fdelim
# %bb.0:
	addi sp, sp, -4
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB192_8
.LBB192_1:
	addi r5, r0, -1
	addi r6, r0, 47
	lui r7, %hi(.LJTI192_0)
	addi r7, r7, %lo(.LJTI192_0)
	add r9, r5, r0
	add r8, r0, r0
	jal r0, .LBB192_4
.LBB192_2:
	add r9, r10, r0
.LBB192_3:
	addi r8, r8, 1
	add r1, r9, r0
	beq r4, r8, .LBB192_9
.LBB192_4:
	add r10, r9, r0
	add r1, r3, r8
	ldbu r1, r1+0
	addi r1, r1, -60
	bgtu r1, r6, .LBB192_2
.LBB192_5:
	slli r1, r1, 2
	add r1, r7, r1
	ldw lr, r1+0
	add r9, r10, r0
	add r1, r5, r0
	jalr r0, lr, 0
.LBB192_6:
	add r9, r8, r0
	ble r10, r5, .LBB192_3
.LBB192_7:
	add r1, r5, r0
	jal r0, .LBB192_9
.LBB192_8:
	addi r1, r0, -1
.LBB192_9:
	ldw lr, sp+0
	addi sp, sp, 4
	jalr r0, r31, 0
.Lfunc_end192:
	.size	pic_fdelim, .Lfunc_end192-pic_fdelim
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI192_0,@object
.LJTI192_0:
	.word	.LBB192_9
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_6
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_6
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_6
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_3
	.word	.LBB192_6
	.size	.LJTI192_0, 192
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_fparse
	.type	pic_fparse,@function
pic_fparse:                             # @pic_fparse
# %bb.0:
	addi sp, sp, -24
	stw sp+0, lr
	stw sp+20, r11
	stw sp+16, r12
	stw sp+12, r13
	stw sp+8, r14
	stw sp+4, r15
	add r11, r4, r0
	add r13, r3, r0
	jal r31, pic_fdelim
	add r14, r1, r0
	add r1, r0, r0
	addi r15, r0, 1
	blt r14, r15, .LBB193_11
.LBB193_1:
	addi r3, r11, -1
	beq r14, r3, .LBB193_11
.LBB193_2:
	lui r12, %hi(fpm)
	addi r12, r12, %lo(fpm)
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, pic_parse
	beq r1, r0, .LBB193_10
.LBB193_3:
	add r1, r13, r14
	addi r4, r1, 1
	addi r1, r0, -1
	xor r1, r14, r1
	add r5, r11, r1
	lui r11, %hi(fpe)
	addi r11, r11, %lo(fpe)
	add r3, r11, r0
	jal r31, pic_parse
	beq r1, r0, .LBB193_10
.LBB193_4:
	lui r1, %hi(fpm+17440)
	ldw r1, r1+%lo(fpm+17440)
	lui r3, %hi(fpe+17440)
	ldw r3, r3+%lo(fpe+17440)
	or  r1, r1, r3
	bne r1, r0, .LBB193_10
.LBB193_5:
	lui r1, %hi(fpm+17408)
	ldw r1, r1+%lo(fpm+17408)
	blt r1, r15, .LBB193_12
.LBB193_6:
	addi r3, r0, 29
	lui r4, 99328
	addi r4, r4, 3
	jal r0, .LBB193_8
.LBB193_7:
	addi r1, r1, -1
	addi r12, r12, 136
	beq r1, r0, .LBB193_12
.LBB193_8:
	ldbu r5, r12+0
	addi r5, r5, -40
	andi r5, r5, 255
	bgeu r5, r3, .LBB193_7
.LBB193_9:
	srl r5, r4, r5
	andi r5, r5, 1
	beq r5, r0, .LBB193_7
.LBB193_10:
	add r1, r0, r0
.LBB193_11:
	ldw r15, sp+4
	ldw r14, sp+8
	ldw r13, sp+12
	ldw r12, sp+16
	ldw r11, sp+20
	ldw lr, sp+0
	addi sp, sp, 24
	jalr r0, r31, 0
.LBB193_12:
	lui r1, %hi(fpe+17408)
	ldw r1, r1+%lo(fpe+17408)
	blt r1, r15, .LBB193_17
.LBB193_13:
	addi r3, r0, 47
	lui r4, %hi(.LJTI193_0)
	addi r4, r4, %lo(.LJTI193_0)
.LBB193_14:
	ldbu r5, r11+0
	addi r5, r5, -43
	bgtu r5, r3, .LBB193_10
.LBB193_15:
	slli r5, r5, 2
	add r5, r4, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB193_16:
	addi r1, r1, -1
	addi r11, r11, 136
	bne r1, r0, .LBB193_14
.LBB193_17:
	lui r1, %hi(fpe+17412)
	ldw r1, r1+%lo(fpe+17412)
	addi r3, r0, 4
	slt r1, r1, r3
	jal r0, .LBB193_11
.Lfunc_end193:
	.size	pic_fparse, .Lfunc_end193-pic_fparse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI193_0,@object
.LJTI193_0:
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_16
	.word	.LBB193_16
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_10
	.word	.LBB193_16
	.word	.LBB193_16
	.size	.LJTI193_0, 192
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function pic_fvalid
	.type	pic_fvalid,@function
pic_fvalid:                             # @pic_fvalid
# %bb.0:
	addi sp, sp, -72
	stw sp+0, lr
	stw sp+68, r11
	stw sp+64, r12
	stw sp+60, r13
	stw sp+56, r14
	stw sp+52, r15
	add r11, r4, r0
	add r13, r3, r0
	lui r1, %hi(fpm+17420)
	ldw r12, r1+%lo(fpm+17420)
	addi r1, r3, -98
	andi r1, r1, 255
	addi r3, r0, 25
	bgeu r1, r3, .LBB194_3
.LBB194_1:
	lui r3, 6512
	addi r3, r3, 159
	srl r3, r3, r1
	andi r3, r3, 1
	beq r3, r0, .LBB194_3
.LBB194_2:
	lui r3, %hi(.Lswitch.table.pli_fpic_store)
	addi r3, r3, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r1, r3
	ldbu r1, r1+0
	jal r0, .LBB194_4
.LBB194_3:
	addi r1, r0, 69
	seq r1, r13, r1
.LBB194_4:
	add r1, r1, r12
	lui r3, %hi(fpe+17420)
	ldw r14, r3+%lo(fpe+17420)
	add r1, r1, r14
	bne r5, r1, .LBB194_13
.LBB194_5:
	add r15, r6, r0
	lui r3, %hi(fpm)
	addi r3, r3, %lo(fpm)
	addi r6, sp, 20
	addi r7, sp, 8
	add r4, r11, r0
	add r5, r12, r0
	jal r31, pic_valid
	beq r1, r0, .LBB194_13
.LBB194_6:
	ori  r3, r13, 32
	addi r1, r0, 101
	bne r3, r1, .LBB194_9
.LBB194_7:
	add r3, r11, r12
	ldbu r3, r3+0
	ori  r3, r3, 32
	bne r3, r1, .LBB194_13
.LBB194_8:
	addi r12, r12, 1
.LBB194_9:
	add r4, r11, r12
	lui r3, %hi(fpe)
	addi r3, r3, %lo(fpe)
	addi r6, sp, 12
	addi r7, sp, 4
	add r5, r14, r0
	jal r31, pic_valid
	beq r1, r0, .LBB194_13
.LBB194_10:
	lui r1, %hi(fpe+17412)
	ldw r4, r1+%lo(fpe+17412)
	addi r1, r0, 1
	blt r4, r1, .LBB194_15
.LBB194_11:
	addi r5, sp, 12
	addi r6, r0, 10
	add r7, r0, r0
	add r3, r15, r0
.LBB194_12:
	mul r7, r7, r6
	ldb r8, r5+0
	add r7, r7, r8
	addi r7, r7, -48
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r0, .LBB194_12
	jal r0, .LBB194_16
.LBB194_13:
	add r1, r0, r0
.LBB194_14:
	ldw r15, sp+52
	ldw r14, sp+56
	ldw r13, sp+60
	ldw r12, sp+64
	ldw r11, sp+68
	ldw lr, sp+0
	addi sp, sp, 72
	jalr r0, r31, 0
.LBB194_15:
	add r7, r0, r0
	add r3, r15, r0
.LBB194_16:
	ldw r4, sp+4
	mul r5, r4, r7
	lui r4, %hi(fpm+17416)
	ldw r6, r4+%lo(fpm+17416)
	ldw r4, sp+8
	addi r7, r0, -1
	ble r4, r7, .LBB194_18
.LBB194_17:
	add r4, r0, r0
	jal r0, .LBB194_19
.LBB194_18:
	addi r4, r0, 45
	stb r3+0, r4
	addi r4, r0, 1
.LBB194_19:
	sub r5, r5, r6
	lui r6, %hi(fpm+17412)
	ldw r7, r6+%lo(fpm+17412)
	blt r7, r1, .LBB194_23
.LBB194_20:
	add r7, r3, r4
	add r8, r0, r0
.LBB194_21:
	addi r9, sp, 20
	add r9, r9, r8
	ldbu r9, r9+0
	add r10, r7, r8
	stb r10+0, r9
	addi r8, r8, 1
	ldw r9, r6+%lo(fpm+17412)
	blt r8, r9, .LBB194_21
.LBB194_22:
	add r11, r1, r0
	add r4, r4, r8
	jal r0, .LBB194_24
.LBB194_23:
	add r11, r1, r0
.LBB194_24:
	add r3, r3, r4
	lui r4, %hi(.L.str.12)
	addi r4, r4, %lo(.L.str.12)
	jal r31, sprintf
	add r1, r11, r0
	jal r0, .LBB194_14
.Lfunc_end194:
	.size	pic_fvalid, .Lfunc_end194-pic_fvalid
                                        # -- End function
	.globl	pli_fpic_value                  # -- Begin function pli_fpic_value
	.p2align	2
	.type	pli_fpic_value,@function
pli_fpic_value:                         # @pli_fpic_value
# %bb.0:
	addi sp, sp, -100
	stw sp+0, lr
	stw sp+96, r11
	stw sp+92, r12
	stw sp+88, r13
	stw sp+84, r14
	stw sp+80, r15
	stw sp+76, r16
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
	beq r1, r0, .LBB195_10
.LBB195_1:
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
	bgeu r4, r5, .LBB195_4
.LBB195_2:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB195_4
.LBB195_3:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB195_5
.LBB195_4:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB195_5:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r16, r1, r3
	stw sp+8, r15
	stw sp+4, r16
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r13, r1
	ldb r3, r1+0
	addi r6, sp, 12
	add r4, r15, r0
	add r5, r16, r0
	jal r31, pic_fvalid
	bne r1, r0, .LBB195_9
.LBB195_6:
	addi r15, r0, 618
.LBB195_7:
	addi r3, sp, 8
	addi r4, sp, 4
	add r5, r15, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB195_13
.LBB195_8:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fparse
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r13, r1
	ldb r3, r1+0
	ldw r4, sp+8
	ldw r5, sp+4
	addi r6, sp, 12
	jal r31, pic_fvalid
	beq r1, r0, .LBB195_7
.LBB195_9:
	addi r3, sp, 12
	add r4, r0, r0
	jal r31, strtod
	stw r11+4, r2
	stw r11+0, r1
	jal r0, .LBB195_13
.LBB195_10:
	lui r7, %hi(.L.str.98)
	addi r7, r7, %lo(.L.str.98)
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
	ble r1, r11, .LBB195_13
.LBB195_11:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB195_12:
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
	bgt r1, r11, .LBB195_12
.LBB195_13:
	ldw r16, sp+76
	ldw r15, sp+80
	ldw r14, sp+84
	ldw r13, sp+88
	ldw r12, sp+92
	ldw r11, sp+96
	ldw lr, sp+0
	addi sp, sp, 100
	jalr r0, r31, 0
.Lfunc_end195:
	.size	pli_fpic_value, .Lfunc_end195-pli_fpic_value
                                        # -- End function
	.globl	pli_fpic_store                  # -- Begin function pli_fpic_store
	.p2align	2
	.type	pli_fpic_store,@function
pli_fpic_store:                         # @pli_fpic_store
# %bb.0:
	addi sp, sp, -292
	stw sp+0, lr
	stw sp+288, r11
	stw sp+284, r12
	stw sp+280, r13
	stw sp+276, r14
	stw sp+272, r15
	stw sp+268, r16
	stw sp+264, r17
	stw sp+260, r18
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
	beq r1, r0, .LBB196_12
.LBB196_1:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	add r1, r12, r1
	ldb r3, r1+0
	ldw r6, r14+4
	ldw r5, r14+0
	addi r4, sp, 4
	jal r31, pic_fedit
	beq r16, r0, .LBB196_7
.LBB196_2:
	bne r1, r0, .LBB196_7
.LBB196_3:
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
	ble r1, r15, .LBB196_6
.LBB196_4:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB196_5:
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
	bgt r1, r15, .LBB196_5
.LBB196_6:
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
	addi r4, sp, 4
	jal r31, pic_fedit
.LBB196_7:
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
	bgeu r4, r5, .LBB196_10
.LBB196_8:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB196_10
.LBB196_9:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB196_11
.LBB196_10:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB196_11:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r5, r1, r3
	addi r4, sp, 4
	add r3, r11, r0
	jal r31, memcpy
	jal r0, .LBB196_15
.LBB196_12:
	lui r7, %hi(.L.str.98)
	addi r7, r7, %lo(.L.str.98)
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
	ble r1, r11, .LBB196_15
.LBB196_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB196_14:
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
	bgt r1, r11, .LBB196_14
.LBB196_15:
	ldw r18, sp+260
	ldw r17, sp+264
	ldw r16, sp+268
	ldw r15, sp+272
	ldw r14, sp+276
	ldw r13, sp+280
	ldw r12, sp+284
	ldw r11, sp+288
	ldw lr, sp+0
	addi sp, sp, 292
	jalr r0, r31, 0
.Lfunc_end196:
	.size	pli_fpic_store, .Lfunc_end196-pli_fpic_store
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pic_fedit
	.type	.LCPI197_0,@object
.LCPI197_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI197_0, 8
	.text
	.p2align	2
	.type	pic_fedit,@function
pic_fedit:                              # @pic_fedit
# %bb.0:
	addi sp, sp, -120
	stw sp+0, lr
	stw sp+116, r11
	stw sp+112, r12
	stw sp+108, r13
	stw sp+104, r14
	stw sp+100, r15
	add r11, r4, r0
	add r9, r6, r0
	add r8, r5, r0
	add r12, r3, r0
	lui r1, %hi(.LCPI197_0)
	addi r1, r1, %lo(.LCPI197_0)
	ldw r5, r1+4
	ldw r4, r1+0
	flt.d r1, r8, r4
	sub r1, r0, r1
	ori  r13, r1, 1
	feq.d r3, r8, r4
	xori r3, r3, 1
	bne r3, r0, .LBB197_5
.LBB197_1:
	lui r1, %hi(fpm+17412)
	ldw r1, r1+%lo(fpm+17412)
	addi r3, r0, 1
	blt r1, r3, .LBB197_4
.LBB197_2:
	addi r3, sp, 4
	addi r4, r0, 48
.LBB197_3:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB197_3
.LBB197_4:
	add r14, r0, r0
	jal r0, .LBB197_22
.LBB197_5:
	fneg.d r4, r8
	xor r3, r5, r9
	and r3, r3, r1
	xor r6, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r5, r8, r1
	lui r4, %hi(.L.str.190)
	addi r4, r4, %lo(.L.str.190)
	addi r14, sp, 36
	add r3, r14, r0
	jal r31, sprintf
	lui r15, %hi(fpm+17412)
	ldw r1, r15+%lo(fpm+17412)
	add r3, r0, r0
	jal r0, .LBB197_8
.LBB197_6:
	addi r5, r3, 1
	addi r6, sp, 4
	add r3, r6, r3
	stb r3+0, r4
	add r3, r5, r0
.LBB197_7:
	addi r14, r14, 1
.LBB197_8:
	ldbu r4, r14+0
	beq r4, r0, .LBB197_13
.LBB197_9:
	addi r5, r0, 101
	beq r4, r5, .LBB197_13
.LBB197_10:
	ble r1, r3, .LBB197_13
.LBB197_11:
	andi r5, r4, 254
	addi r6, r0, 56
	beq r5, r6, .LBB197_6
.LBB197_12:
	andi r5, r4, 248
	addi r6, r0, 48
	bne r5, r6, .LBB197_7
	jal r0, .LBB197_6
.LBB197_13:
	ble r1, r3, .LBB197_16
.LBB197_14:
	addi r4, sp, 4
	add r4, r4, r3
	sub r3, r1, r3
	addi r5, r0, 48
.LBB197_15:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB197_15
.LBB197_16:
	addi r3, sp, 36
	addi r3, r3, 1
	addi r4, r0, 101
	ldbu r5, r3+-1
	beq r5, r0, .LBB197_19
.LBB197_17:
	beq r5, r4, .LBB197_20
.LBB197_18:
	addi r3, r3, 1
	ldbu r5, r3+-1
	bne r5, r0, .LBB197_17
.LBB197_19:
	addi r3, r0, 1
	jal r0, .LBB197_21
.LBB197_20:
	jal r31, atoi
	addi r3, r1, 1
	ldw r1, r15+%lo(fpm+17412)
.LBB197_21:
	lui r4, %hi(fpm+17416)
	ldw r4, r4+%lo(fpm+17416)
	sub r1, r3, r1
	add r14, r1, r4
.LBB197_22:
	lui r3, %hi(fpm)
	addi r3, r3, %lo(fpm)
	addi r4, sp, 4
	add r5, r13, r0
	add r6, r11, r0
	jal r31, pic_edit
	add r13, r1, r0
	lui r1, %hi(fpm+17420)
	ldw r3, r1+%lo(fpm+17420)
	ori  r1, r12, 32
	addi r4, r0, 101
	bne r1, r4, .LBB197_24
.LBB197_23:
	addi r1, r3, 1
	add r3, r11, r3
	addi r4, r0, 69
	stb r3+0, r4
	jal r0, .LBB197_25
.LBB197_24:
	add r1, r3, r0
.LBB197_25:
	srai r3, r14, 31
	xor r4, r14, r3
	sub r4, r4, r3
	lui r5, %hi(fpe+17412)
	ldw r6, r5+%lo(fpe+17412)
	addi r5, r0, 1
	blt r6, r5, .LBB197_28
.LBB197_26:
	addi r7, sp, 36
	addi r7, r7, -1
	lui r8, 838861
	addi r8, r8, -819
	addi r9, r0, 10
.LBB197_27:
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
	bgtu r10, r5, .LBB197_27
.LBB197_28:
	addi r12, r0, 0
	sne r14, r4, r12
	ori  r5, r3, 1
	add r6, r11, r1
	lui r3, %hi(fpe)
	addi r3, r3, %lo(fpe)
	addi r4, sp, 36
	jal r31, pic_edit
	seq r1, r1, r12
	sub r3, r0, r14
	and r3, r13, r3
	xor r3, r13, r3
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r3, r1
	ldw r15, sp+100
	ldw r14, sp+104
	ldw r13, sp+108
	ldw r12, sp+112
	ldw r11, sp+116
	ldw lr, sp+0
	addi sp, sp, 120
	jalr r0, r31, 0
.Lfunc_end197:
	.size	pic_fedit, .Lfunc_end197-pic_fedit
                                        # -- End function
	.globl	pli_cpic_move                   # -- Begin function pli_cpic_move
	.p2align	2
	.type	pli_cpic_move,@function
pli_cpic_move:                          # @pli_cpic_move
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
	stw sp+28, r21
	stw sp+24, r22
	stw sp+20, r23
	stw sp+16, r24
	stw sp+12, r25
	add r12, r8, r0
	add r13, r7, r0
	add r11, r4, r0
	add r14, r3, r0
	stw sp+8, r5
	stw sp+4, r6
	addi r3, r4, 1
	jal r31, malloc
	beq r1, r0, .LBB198_23
.LBB198_1:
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
	jal r0, .LBB198_4
.LBB198_2:
	ldbu r1, r17+0
	beq r1, r0, .LBB198_21
.LBB198_3:
	addi r3, sp, 8
	addi r4, sp, 4
	add r5, r16, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB198_22
.LBB198_4:
	blt r11, r18, .LBB198_19
.LBB198_5:
	ldw r1, sp+4
	ldw r3, sp+8
	add r4, r0, r0
	jal r0, .LBB198_7
.LBB198_6:
	add r6, r15, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r11, r4, .LBB198_9
.LBB198_7:
	add r5, r19, r0
	bge r4, r1, .LBB198_6
.LBB198_8:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB198_6
.LBB198_9:
	add r1, r0, r0
	jal r0, .LBB198_12
.LBB198_10:
	addi r3, r4, -91
	andi r3, r3, 255
	bltu r3, r22, .LBB198_3
.LBB198_11:
	addi r1, r1, 1
	beq r11, r1, .LBB198_2
.LBB198_12:
	add r3, r13, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB198_20
.LBB198_13:
	andi r5, r3, 223
	beq r5, r20, .LBB198_11
.LBB198_14:
	add r4, r15, r1
	ldbu r4, r4+0
	beq r4, r19, .LBB198_11
.LBB198_15:
	beq r5, r21, .LBB198_10
.LBB198_16:
	bne r3, r23, .LBB198_11
.LBB198_17:
	andi r3, r4, 254
	beq r3, r24, .LBB198_11
.LBB198_18:
	andi r3, r4, 248
	beq r3, r25, .LBB198_11
	jal r0, .LBB198_3
.LBB198_19:
	add r1, r0, r0
.LBB198_20:
	beq r1, r11, .LBB198_2
	jal r0, .LBB198_3
.LBB198_21:
	add r3, r14, r0
	add r4, r15, r0
	add r5, r11, r0
	jal r31, memcpy
.LBB198_22:
	add r3, r15, r0
	ldw r25, sp+12
	ldw r24, sp+16
	ldw r23, sp+20
	ldw r22, sp+24
	ldw r21, sp+28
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
	jal r0, free
.LBB198_23:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end198:
	.size	pli_cpic_move, .Lfunc_end198-pli_cpic_move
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
	addi sp, sp, -1084
	stw sp+0, lr
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1088, r11
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1084, r12
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1080, r13
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	stw r1+1076, r14
	add r11, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB199_3
.LBB199_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 8
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB199_3
.LBB199_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 8
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB199_7
.LBB199_3:
	lui r7, %hi(.L.str.99)
	addi r7, r7, %lo(.L.str.99)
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
	ble r1, r11, .LBB199_6
.LBB199_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB199_5:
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
	bgt r1, r11, .LBB199_5
.LBB199_6:
	add r1, r0, r0
.LBB199_7:
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r14, r3+1076
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r13, r3+1080
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r12, r3+1084
	addi r3, sp, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	addi r3, r3, 2047
	ldw r11, r3+1088
	ldw lr, sp+0
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 2047
	addi sp, sp, 1092
	jalr r0, r31, 0
.Lfunc_end199:
	.size	pli_pic_len, .Lfunc_end199-pli_pic_len
                                        # -- End function
	.p2align	2                               # -- Begin function pic_expand
	.type	pic_expand,@function
pic_expand:                             # @pic_expand
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+4, fp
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
	stw sp+12, r27
	stw sp+8, r28
	addi r7, r0, 1
	lui r5, %hi(eb)
	addi r5, r5, %lo(eb)
	blt r4, r7, .LBB200_61
.LBB200_1:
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
	jal r0, .LBB200_3
.LBB200_2:
	bge r19, r4, .LBB200_62
.LBB200_3:
	add r20, r3, r19
	ldbu r23, r20+0
	bne r23, r11, .LBB200_15
.LBB200_4:
	addi r21, r19, 1
	bge r21, r4, .LBB200_25
.LBB200_5:
	add r21, r3, r21
	ldbu r21, r21+0
	andi r22, r21, 254
	beq r22, r12, .LBB200_7
.LBB200_6:
	andi r21, r21, 248
	bne r21, r13, .LBB200_25
.LBB200_7:
	add r22, r19, r0
	add r21, r0, r0
	jal r0, .LBB200_9
.LBB200_8:
	slli r23, r24, 24
	srai r23, r23, 24
	mul r21, r21, r16
	add r21, r21, r23
	addi r21, r21, -48
	addi r22, r22, 1
	beq r8, r22, .LBB200_25
.LBB200_9:
	add r23, r3, r22
	ldbu r24, r23+1
	andi r25, r24, 254
	beq r25, r12, .LBB200_8
.LBB200_10:
	andi r25, r24, 248
	beq r25, r13, .LBB200_8
.LBB200_11:
	bne r24, r14, .LBB200_25
.LBB200_12:
	beq r21, r0, .LBB200_60
.LBB200_13:
	addi r19, r22, 2
	bge r19, r4, .LBB200_60
.LBB200_14:
	ldbu r23, r23+2
	bne r23, r15, .LBB200_16
	jal r0, .LBB200_60
.LBB200_15:
	add r21, r7, r0
.LBB200_16:
	add r20, r3, r19
	addi r22, r23, -60
	bgtu r22, r18, .LBB200_26
.LBB200_17:
	slli r22, r22, 2
	lui r24, %hi(.LJTI200_0)
	addi r24, r24, %lo(.LJTI200_0)
	add r22, r24, r22
	ldw r24, r22+0
	add r22, r17, r0
	jalr r0, r24, 0
.LBB200_18:
	addi r22, r19, 1
	bge r22, r4, .LBB200_37
.LBB200_19:
	add r22, r3, r22
	ldbu r22, r22+0
	bne r22, r11, .LBB200_37
.LBB200_20:
	addi r20, r0, 254
	bgt r1, r20, .LBB200_60
.LBB200_21:
	add r20, r1, r5
	addi r21, r0, 70
	stb r20+0, r21
	add r21, r9, r19
	add r22, r10, r19
	add r23, r0, r0
.LBB200_22:
	add r20, r1, r23
	add r24, r21, r23
	ldbu r24, r24+0
	beq r24, r14, .LBB200_57
.LBB200_23:
	addi r25, r0, 253
	bgt r20, r25, .LBB200_60
.LBB200_24:
	lui r25, %hi(eb+1)
	addi r25, r25, %lo(eb+1)
	add r20, r20, r25
	stb r20+0, r24
	addi r23, r23, 1
	add r20, r22, r23
	bne r20, r0, .LBB200_22
	jal r0, .LBB200_60
.LBB200_25:
	add r21, r7, r0
.LBB200_26:
	add r22, r7, r0
.LBB200_27:
	add r19, r22, r19
	bgt r19, r4, .LBB200_60
.LBB200_28:
	addi r23, r0, 1
	blt r21, r23, .LBB200_2
.LBB200_29:
	addi r23, r0, 256
	sub r23, r23, r22
	add r24, r0, r0
	jal r0, .LBB200_31
.LBB200_30:
	addi r24, r24, 1
	beq r24, r21, .LBB200_2
.LBB200_31:
	bge r1, r23, .LBB200_60
.LBB200_32:
	add r25, r20, r0
	add r26, r22, r0
	jal r0, .LBB200_34
.LBB200_33:
	addi r1, r27, 1
	add r27, r27, r5
	stb r27+0, r28
	addi r26, r26, -1
	addi r25, r25, 1
	beq r26, r0, .LBB200_30
.LBB200_34:
	add r27, r1, r0
	ldbu r28, r25+0
	addi r1, r28, -98
	andi r1, r1, 255
	addi fp, r0, 24
	bgtu r1, fp, .LBB200_33
.LBB200_35:
	lui fp, 6512
	addi fp, fp, 159
	srl fp, fp, r1
	andi fp, fp, 1
	beq fp, r0, .LBB200_33
.LBB200_36:
	lui r28, %hi(.Lswitch.table.pic_expand)
	addi r28, r28, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r28
	ldbu r28, r1+0
	jal r0, .LBB200_33
.LBB200_37:
	addi r22, r23, -99
	andi r23, r22, 255
	addi r22, r0, 2
	bgeu r23, r22, .LBB200_26
	jal r0, .LBB200_27
.LBB200_38:
	addi r21, r19, 1
	bge r21, r4, .LBB200_60
.LBB200_39:
	add r20, r3, r21
	ldbu r22, r20+0
	addi r20, r0, 62
	beq r22, r20, .LBB200_52
.LBB200_40:
	addi r21, r19, 2
	beq r21, r4, .LBB200_60
.LBB200_41:
	add r23, r3, r21
	ldbu r23, r23+0
	bne r23, r20, .LBB200_43
.LBB200_42:
	bne r22, r15, .LBB200_52
.LBB200_43:
	addi r21, r19, 3
	beq r21, r4, .LBB200_60
.LBB200_44:
	add r21, lr, r19
	add r22, r3, r19
	add r23, r0, r0
	jal r0, .LBB200_46
.LBB200_45:
	addi r23, r23, 1
	add r24, r21, r23
	beq r24, r0, .LBB200_60
.LBB200_46:
	add r24, r22, r23
	ldbu r25, r24+3
	bne r25, r20, .LBB200_45
.LBB200_47:
	add r25, r19, r23
	addi r26, r25, 2
	ble r26, r19, .LBB200_51
.LBB200_48:
	ldbu r26, r24+2
	andi r26, r26, 255
	bne r26, r15, .LBB200_51
.LBB200_49:
	addi r26, r0, -1
	beq r23, r26, .LBB200_45
.LBB200_50:
	ldbu r24, r24+1
	bne r24, r15, .LBB200_45
.LBB200_51:
	addi r21, r25, 3
.LBB200_52:
	sub r20, r1, r19
	add r20, r20, r21
	addi r20, r20, 1
	addi r22, r0, 255
	bgt r20, r22, .LBB200_60
.LBB200_53:
	bgt r19, r21, .LBB200_2
.LBB200_54:
	addi r20, r21, 1
	sub r21, r20, r19
	add r19, r3, r19
.LBB200_55:
	add r22, r1, r0
	ldbu r23, r19+0
	addi r1, r1, 1
	add r22, r22, r5
	stb r22+0, r23
	addi r21, r21, -1
	addi r19, r19, 1
	bne r21, r0, .LBB200_55
.LBB200_56:
	add r19, r20, r0
	jal r0, .LBB200_2
.LBB200_57:
	add r21, r19, r23
	addi r1, r21, 1
	bge r1, r4, .LBB200_60
.LBB200_58:
	addi r1, r0, 253
	bgt r20, r1, .LBB200_60
.LBB200_59:
	addi r1, r20, 2
	addi r19, r21, 2
	add r21, r21, r9
	ldbu r21, r21+0
	lui r22, %hi(eb+1)
	addi r22, r22, %lo(eb+1)
	add r20, r20, r22
	stb r20+0, r21
	jal r0, .LBB200_2
.LBB200_60:
	add r1, r6, r0
	jal r0, .LBB200_63
.LBB200_61:
	add r1, r0, r0
.LBB200_62:
	add r3, r1, r5
	stb r3+0, r0
.LBB200_63:
	ldw r28, sp+8
	ldw r27, sp+12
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
	ldw fp, sp+4
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end200:
	.size	pic_expand, .Lfunc_end200-pic_expand
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI200_0,@object
.LJTI200_0:
	.word	.LBB200_38
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_27
	.word	.LBB200_27
	.word	.LBB200_26
	.word	.LBB200_18
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_26
	.word	.LBB200_27
	.word	.LBB200_27
	.word	.LBB200_26
	.word	.LBB200_18
	.size	.LJTI200_0, 172
                                        # -- End function
	.text
	.globl	pli_edit_dec                    # -- Begin function pli_edit_dec
	.p2align	2
	.type	pli_edit_dec,@function
pli_edit_dec:                           # @pli_edit_dec
# %bb.0:
	addi sp, sp, -372
	stw sp+0, lr
	stw sp+368, r11
	stw sp+364, r12
	stw sp+360, r13
	stw sp+356, r14
	add r12, r8, r0
	add r11, r3, r0
	andi r1, r7, 255
	srli r8, r1, 1
	slli r3, r7, 16
	srai r3, r3, 24
	stw sp+12, r3
	add r3, r6, r8
	ldbu r7, r3+0
	andi r3, r7, 15
	addi r9, r0, 13
	seq r9, r3, r9
	addi r10, r0, 11
	seq r3, r3, r10
	or  r3, r9, r3
	stw sp+4, r3
	addi r3, sp, 4
	srli r7, r7, 4
	stb sp+16, r7
	beq r8, r0, .LBB201_4
.LBB201_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB201_2:
	add r10, r8, r0
	addi r8, r8, -1
	add lr, r6, r10
	ldbu lr, lr+0
	andi r13, lr, 15
	addi r14, sp, 4
	add r14, r14, r7
	stb r14+13, r13
	srli lr, lr, 4
	stb r14+14, lr
	addi r7, r7, 2
	bgtu r10, r9, .LBB201_2
.LBB201_3:
	addi r6, r7, 1
	jal r0, .LBB201_5
.LBB201_4:
	addi r6, r0, 1
.LBB201_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+8, r6
	beq r1, r0, .LBB201_11
.LBB201_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB201_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB201_7
.LBB201_8:
	addi r1, sp, 4
	addi r1, r1, 11
	addi r3, r0, 1
.LBB201_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB201_12
.LBB201_10:
	addi r6, r7, -1
	stw sp+8, r6
	bgtu r7, r3, .LBB201_9
.LBB201_11:
	stw sp+4, r0
.LBB201_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB201_15
.LBB201_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 4
	addi r6, sp, 100
	addi r7, sp, 96
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB201_15
.LBB201_14:
	ldw r5, sp+96
	addi r4, sp, 100
	add r3, r11, r0
	jal r31, memcpy
.LBB201_15:
	ldw r14, sp+356
	ldw r13, sp+360
	ldw r12, sp+364
	ldw r11, sp+368
	ldw lr, sp+0
	addi sp, sp, 372
	jalr r0, r31, 0
.Lfunc_end201:
	.size	pli_edit_dec, .Lfunc_end201-pli_edit_dec
                                        # -- End function
	.globl	pli_edit_dbl                    # -- Begin function pli_edit_dbl
	.p2align	2
	.type	pli_edit_dbl,@function
pli_edit_dbl:                           # @pli_edit_dbl
# %bb.0:
	addi sp, sp, -372
	stw sp+0, lr
	stw sp+368, r11
	stw sp+364, r12
	stw sp+360, r13
	stw sp+356, r14
	add r12, r6, r0
	add r6, r8, r0
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r3, sp, 4
	add r5, r7, r0
	jal r31, dec_from_dbl
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB202_3
.LBB202_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 4
	addi r6, sp, 100
	addi r7, sp, 96
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB202_3
.LBB202_2:
	ldw r5, sp+96
	addi r4, sp, 100
	add r3, r11, r0
	jal r31, memcpy
.LBB202_3:
	ldw r14, sp+356
	ldw r13, sp+360
	ldw r12, sp+364
	ldw r11, sp+368
	ldw lr, sp+0
	addi sp, sp, 372
	jalr r0, r31, 0
.Lfunc_end202:
	.size	pli_edit_dbl, .Lfunc_end202-pli_edit_dbl
                                        # -- End function
	.globl	pli_edit_char                   # -- Begin function pli_edit_char
	.p2align	2
	.type	pli_edit_char,@function
pli_edit_char:                          # @pli_edit_char
# %bb.0:
	addi sp, sp, -384
	stw sp+0, lr
	stw sp+380, r11
	stw sp+376, r12
	stw sp+372, r13
	stw sp+368, r14
	add r12, r8, r0
	add r8, r7, r0
	add r1, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r11, r3, r0
	addi r5, sp, 16
	addi r6, sp, 8
	addi r7, sp, 4
	add r3, r1, r0
	add r4, r8, r0
	add r8, r12, r0
	jal r31, char_num
	ldw r1, sp+4
	beq r1, r0, .LBB203_2
.LBB203_1:
	ldw r6, sp+12
	ldw r5, sp+8
	addi r3, sp, 16
	jal r31, dec_from_dbl
.LBB203_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB203_5
.LBB203_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB203_5
.LBB203_4:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB203_5:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end203:
	.size	pli_edit_char, .Lfunc_end203-pli_edit_char
                                        # -- End function
	.globl	pli_sort_open                   # -- Begin function pli_sort_open
	.p2align	2
	.type	pli_sort_open,@function
pli_sort_open:                          # @pli_sort_open
# %bb.0:
	addi sp, sp, -104
	stw sp+0, lr
	stw sp+4, fp
	stw sp+100, r11
	stw sp+96, r12
	stw sp+92, r13
	stw sp+88, r14
	stw sp+84, r15
	stw sp+80, r16
	stw sp+76, r17
	stw sp+72, r18
	stw sp+68, r19
	stw sp+64, r20
	stw sp+60, r21
	stw sp+56, r22
	stw sp+52, r23
	stw sp+48, r24
	stw sp+44, r25
	stw sp+40, r26
	stw sp+36, r27
	stw sp+32, r28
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
	beq r1, r0, .LBB204_221
.LBB204_1:
	add r11, r1, r0
	stw r1+0, r20
	addi r1, r0, -1
	stw r11+1048, r1
	stw r11+1104, r19
	addi r3, r11, 1060
	lui r4, %hi(.L.str.191)
	addi r4, r4, %lo(.L.str.191)
	jal r31, strcpy
	addi r19, r11, 1069
	lui r4, %hi(.L.str.192)
	addi r4, r4, %lo(.L.str.192)
	add r3, r19, r0
	jal r31, strcpy
	blt r18, r12, .LBB204_4
.LBB204_2:
	addi r1, r0, 4
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 4
	and r1, r3, r1
	xori r1, r1, 4
.LBB204_3:
	ldbu r3, r15+0
	stb r19+-9, r3
	stb r19+0, r3
	addi r1, r1, -1
	addi r19, r19, 1
	addi r15, r15, 1
	bne r1, r0, .LBB204_3
.LBB204_4:
	addi r3, r16, 1
	jal r31, malloc
	beq r1, r0, .LBB204_221
.LBB204_5:
	add r15, r1, r0
	add r3, r1, r0
	add r4, r17, r0
	add r5, r16, r0
	jal r31, memcpy
	add r1, r15, r16
	stb r1+0, r0
	stb sp+24, r0
	addi r16, r15, -1
	addi r21, r0, 32
.LBB204_6:
	add r1, r16, r0
	addi r16, r16, 1
	ldbu r1, r1+1
	beq r1, r21, .LBB204_6
.LBB204_7:
	lui r18, %hi(.L.str.193)
	addi r18, r18, %lo(.L.str.193)
	add r3, r18, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r16, r0
	add r4, r18, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_12
.LBB204_8:
	ldw r1, r11+4
	bne r1, r0, .LBB204_20
.LBB204_9:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r16, %hi(stderr)
	blt r1, r12, .LBB204_11
.LBB204_10:
	ldw r4, r16+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_11:
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.194)
	addi r6, r6, %lo(.L.str.194)
	jal r0, .LBB204_19
.LBB204_12:
	add r20, r16, r17
.LBB204_13:
	ldbu r1, r20+0
	addi r20, r20, 1
	beq r1, r21, .LBB204_13
.LBB204_14:
	lui r17, %hi(.L.str.195)
	addi r17, r17, %lo(.L.str.195)
	add r3, r17, r0
	jal r31, strlen
	add r16, r1, r0
	addi r3, r20, -1
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_30
.LBB204_15:
	ldw r1, r11+4
	bne r1, r0, .LBB204_20
.LBB204_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB204_18
.LBB204_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_18:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.196)
	addi r6, r6, %lo(.L.str.196)
.LBB204_19:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB204_20:
	stw r11+4, r12
	stw r11+8, r12
.LBB204_21:
	add r3, r15, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB204_89
.LBB204_22:
	addi r3, r13, 1
	jal r31, malloc
	beq r1, r0, .LBB204_221
.LBB204_23:
	add r15, r1, r0
	add r3, r1, r0
	add r4, r14, r0
	add r5, r13, r0
	jal r31, memcpy
	add r1, r15, r13
	stb r1+0, r0
	add r16, r15, r0
.LBB204_24:
	ldbu r1, r16+0
	addi r16, r16, 1
	beq r1, r21, .LBB204_24
.LBB204_25:
	lui r14, %hi(.L.str.225)
	addi r14, r14, %lo(.L.str.225)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -1
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_83
.LBB204_26:
	ldw r1, r11+4
	bne r1, r0, .LBB204_87
.LBB204_27:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.226)
	addi r13, r13, %lo(.L.str.226)
	ble r1, r0, .LBB204_29
.LBB204_28:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_29:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	add r6, r13, r0
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
	jal r0, .LBB204_87
.LBB204_30:
	add r26, r20, r16
	addi r18, r26, -1
	lui r19, %hi(.L.str.197)
	addi r19, r19, %lo(.L.str.197)
	add r3, r19, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r18, r0
	add r4, r19, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_90
.LBB204_31:
	ldbu r1, r26+-1
	addi r3, r0, 40
	bne r1, r3, .LBB204_167
.LBB204_32:
	addi r16, r11, 16
	ldw r1, r11+12
	addi r17, r0, 64
	addi r18, r0, 56
	addi r19, r0, 48
	addi r20, r0, 46
	addi r23, r0, 10
	add r22, r12, r0
	jal r0, .LBB204_34
.LBB204_33:
	addi r1, r3, 1
	stw r11+12, r1
	ldbu r3, r27+1
	addi r26, r27, 2
	stw sp+28, r26
	bne r3, r25, .LBB204_183
.LBB204_34:
	beq r1, r17, .LBB204_194
.LBB204_35:
	ldbu r24, r26+0
	andi r3, r24, 254
	beq r3, r18, .LBB204_39
.LBB204_36:
	andi r3, r24, 248
	beq r3, r19, .LBB204_39
.LBB204_37:
	add r22, r0, r0
	add r3, r0, r0
	beq r24, r20, .LBB204_43
.LBB204_38:
	add r4, r26, r0
	jal r0, .LBB204_51
.LBB204_39:
	add r3, r0, r0
.LBB204_40:
	add r4, r26, r0
	mul r3, r3, r23
	slli r5, r24, 24
	srai r5, r5, 24
	add r3, r5, r3
	addi r3, r3, -48
	addi r26, r26, 1
	ldbu r24, r4+1
	andi r4, r24, 254
	beq r4, r18, .LBB204_40
.LBB204_41:
	andi r4, r24, 248
	beq r4, r19, .LBB204_40
.LBB204_42:
	slli r3, r3, 3
	bne r24, r20, .LBB204_38
.LBB204_43:
	addi r4, r26, 1
	stw sp+28, r4
	ldbu r6, r26+1
	andi r5, r6, 254
	beq r5, r18, .LBB204_46
.LBB204_44:
	andi r5, r6, 248
	beq r5, r19, .LBB204_46
.LBB204_45:
	add r22, r0, r0
	add r5, r0, r0
	jal r0, .LBB204_50
.LBB204_46:
	addi r4, r26, 2
	add r5, r0, r0
.LBB204_47:
	mul r5, r5, r23
	slli r6, r6, 24
	srai r6, r6, 24
	add r5, r6, r5
	addi r5, r5, -48
	stw sp+28, r4
	ldbu r6, r4+0
	andi r7, r6, 254
	addi r4, r4, 1
	beq r7, r18, .LBB204_47
.LBB204_48:
	andi r7, r6, 248
	beq r7, r19, .LBB204_47
.LBB204_49:
	addi r6, r0, 7
	sgt r6, r5, r6
	sub r6, r0, r6
	and r6, r22, r6
	xor r22, r22, r6
	addi r4, r4, -1
.LBB204_50:
	add r3, r5, r3
.LBB204_51:
	addi r3, r3, -8
	slli r1, r1, 4
	add r1, r16, r1
	stw r1+0, r3
	addi r5, r4, 1
	stw sp+28, r5
	ldbu r3, r4+0
	addi r25, r0, 44
	ldbu r6, r4+1
	andi r4, r6, 254
	beq r4, r18, .LBB204_55
.LBB204_52:
	andi r4, r6, 248
	beq r4, r19, .LBB204_55
.LBB204_53:
	add r3, r0, r0
	add r4, r0, r0
	andi r26, r6, 255
	beq r26, r20, .LBB204_59
.LBB204_54:
	add r6, r5, r0
	jal r0, .LBB204_67
.LBB204_55:
	seq r3, r3, r25
	sub r3, r0, r3
	and r3, r22, r3
	add r4, r0, r0
.LBB204_56:
	add r7, r5, r0
	mul r4, r4, r23
	slli r5, r6, 24
	srai r5, r5, 24
	add r4, r5, r4
	addi r4, r4, -48
	addi r5, r7, 1
	ldbu r6, r7+1
	andi r7, r6, 254
	beq r7, r18, .LBB204_56
.LBB204_57:
	andi r7, r6, 248
	beq r7, r19, .LBB204_56
.LBB204_58:
	stw sp+28, r5
	slli r4, r4, 3
	ldbu r6, r5+0
	andi r26, r6, 255
	bne r26, r20, .LBB204_54
.LBB204_59:
	addi r6, r5, 1
	stw sp+28, r6
	ldbu r7, r5+1
	andi r8, r7, 254
	beq r8, r18, .LBB204_62
.LBB204_60:
	andi r8, r7, 248
	beq r8, r19, .LBB204_62
.LBB204_61:
	add r3, r0, r0
	add r5, r0, r0
	jal r0, .LBB204_66
.LBB204_62:
	addi r6, r5, 2
	add r5, r0, r0
.LBB204_63:
	mul r5, r5, r23
	slli r7, r7, 24
	srai r7, r7, 24
	add r5, r7, r5
	addi r5, r5, -48
	stw sp+28, r6
	ldbu r7, r6+0
	andi r8, r7, 254
	addi r6, r6, 1
	beq r8, r18, .LBB204_63
.LBB204_64:
	andi r8, r7, 248
	beq r8, r19, .LBB204_63
.LBB204_65:
	addi r7, r0, 7
	sgt r7, r5, r7
	sub r7, r0, r7
	and r7, r3, r7
	xor r3, r3, r7
	addi r6, r6, -1
.LBB204_66:
	add r4, r5, r4
.LBB204_67:
	stw r1+4, r4
	addi r4, r6, 1
	stw sp+28, r4
	ldbu r4, r6+0
	seq r4, r4, r25
	sub r4, r0, r4
	and r22, r3, r4
	addi r4, r1, 8
	stb r1+8, r0
	addi r3, sp, 28
	jal r31, sort_fmt
	ldw r3, sp+28
	beq r1, r0, .LBB204_69
.LBB204_68:
	addi r27, r3, 1
	ldbu r1, r3+0
	seq r1, r1, r25
	sub r1, r0, r1
	and r22, r22, r1
	jal r0, .LBB204_70
.LBB204_69:
	add r27, r3, r0
.LBB204_70:
	ldbu r1, r27+0
	addi r3, r0, 65
	beq r1, r3, .LBB204_72
.LBB204_71:
	addi r3, r0, 68
	bne r1, r3, .LBB204_198
.LBB204_72:
	addi r3, r0, 68
	seq r4, r1, r3
	ldw r3, r11+12
	slli r1, r3, 4
	add r1, r16, r1
	stw r1+12, r4
	beq r22, r0, .LBB204_201
.LBB204_73:
	ldw r4, r1+0
	blt r4, r0, .LBB204_201
.LBB204_74:
	ldw r4, r1+4
	ble r4, r0, .LBB204_201
.LBB204_75:
	beq r24, r20, .LBB204_77
.LBB204_76:
	bne r26, r20, .LBB204_33
.LBB204_77:
	addi r3, r1, 8
	lui r4, %hi(.L.str.202)
	addi r4, r4, %lo(.L.str.202)
	jal r31, strcmp
	ldw r3, r11+12
	beq r1, r0, .LBB204_33
.LBB204_78:
	slli r1, r3, 4
	add r1, r16, r1
	ldbu r1, r1+8
	beq r1, r0, .LBB204_33
.LBB204_79:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_80:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_82
.LBB204_81:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_82:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.203)
	addi r6, r6, %lo(.L.str.203)
	jal r0, .LBB204_209
.LBB204_83:
	add r16, r16, r13
.LBB204_84:
	ldbu r1, r16+-1
	addi r16, r16, 1
	beq r1, r21, .LBB204_84
.LBB204_85:
	lui r14, %hi(.L.str.227)
	addi r14, r14, %lo(.L.str.227)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -2
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_148
.LBB204_86:
	ldw r1, r11+4
	beq r1, r0, .LBB204_171
.LBB204_87:
	stw r11+4, r12
	stw r11+8, r12
.LBB204_88:
	add r3, r15, r0
	jal r31, free
.LBB204_89:
	add r1, r11, r0
	ldw r28, sp+32
	ldw r27, sp+36
	ldw r26, sp+40
	ldw r25, sp+44
	ldw r24, sp+48
	ldw r23, sp+52
	ldw r22, sp+56
	ldw r21, sp+60
	ldw r20, sp+64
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
	ldw fp, sp+4
	addi sp, sp, 104
	jalr r0, r31, 0
.LBB204_90:
	add r1, r17, r16
	add r1, r20, r1
	addi r1, r1, -1
	stw sp+28, r1
	addi r22, r0, 1
	stw r11+1040, r22
.LBB204_91:
	addi r23, r0, 44
	lui r16, %hi(.L.str.205)
	addi r16, r16, %lo(.L.str.205)
	lui r17, %hi(.L.str.206)
	addi r17, r17, %lo(.L.str.206)
	addi r24, r0, 69
	addi r25, r0, 56
	addi r26, r0, 48
	addi r27, r0, 10
	jal r0, .LBB204_94
.LBB204_92:
	add r1, r18, r19
	stw sp+28, r1
	addi r3, sp, 28
	addi r4, sp, 24
	jal r31, sort_fmt
	beq r1, r0, .LBB204_205
.LBB204_93:
	beq r22, r0, .LBB204_172
.LBB204_94:
	ldw r28, sp+28
	ldbu r1, r28+0
	bne r1, r23, .LBB204_127
.LBB204_95:
	addi r18, r28, 1
	stw sp+28, r18
	add r3, r16, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r16, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_92
.LBB204_96:
	add r3, r17, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_103
.LBB204_97:
	lui r20, %hi(.L.str.207)
	addi r20, r20, %lo(.L.str.207)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_103
.LBB204_98:
	lui r20, %hi(.L.str.208)
	addi r20, r20, %lo(.L.str.208)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_118
.LBB204_99:
	lui r20, %hi(.L.str.209)
	addi r20, r20, %lo(.L.str.209)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_113
.LBB204_100:
	lui r20, %hi(.L.str.210)
	addi r20, r20, %lo(.L.str.210)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_113
.LBB204_101:
	lui r20, %hi(.L.str.211)
	addi r20, r20, %lo(.L.str.211)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB204_113
.LBB204_102:
	lui r4, %hi(.L.str.212)
	addi r4, r4, %lo(.L.str.212)
	addi r3, sp, 28
	jal r31, sort_kw
	bne r1, r0, .LBB204_93
	jal r0, .LBB204_218
.LBB204_103:
	add r3, r18, r19
	stw sp+28, r3
	ldbu r1, r3+0
	bne r1, r24, .LBB204_110
.LBB204_104:
	ldbu r1, r3+1
	andi r3, r1, 254
	beq r3, r25, .LBB204_106
.LBB204_105:
	andi r1, r1, 248
	bne r1, r26, .LBB204_172
.LBB204_106:
	add r1, r28, r19
	addi r1, r1, 3
.LBB204_107:
	ldbu r3, r1+0
	andi r4, r3, 254
	addi r1, r1, 1
	beq r4, r25, .LBB204_107
.LBB204_108:
	andi r3, r3, 248
	beq r3, r26, .LBB204_107
.LBB204_109:
	addi r1, r1, -1
	stw sp+28, r1
	jal r0, .LBB204_93
.LBB204_110:
	andi r3, r1, 254
	beq r3, r25, .LBB204_114
.LBB204_111:
	andi r3, r1, 248
	beq r3, r26, .LBB204_114
.LBB204_112:
	add r22, r0, r0
	stw r11+1048, r0
	jal r0, .LBB204_93
.LBB204_113:
	add r1, r18, r19
	stw sp+28, r1
	jal r0, .LBB204_93
.LBB204_114:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB204_115:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB204_115
.LBB204_116:
	andi r5, r1, 248
	beq r5, r26, .LBB204_115
.LBB204_117:
	addi r1, r4, -1
	stw sp+28, r1
	stw r11+1048, r3
	jal r0, .LBB204_93
.LBB204_118:
	add r1, r18, r19
	stw sp+28, r1
	ldbu r1, r1+0
	andi r3, r1, 254
	beq r3, r25, .LBB204_121
.LBB204_119:
	andi r3, r1, 248
	beq r3, r26, .LBB204_121
.LBB204_120:
	add r22, r0, r0
	add r3, r0, r0
	jal r0, .LBB204_125
.LBB204_121:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB204_122:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB204_122
.LBB204_123:
	andi r5, r1, 248
	beq r5, r26, .LBB204_122
.LBB204_124:
	addi r1, r4, -1
	stw sp+28, r1
.LBB204_125:
	stw r11+1044, r3
	jal r0, .LBB204_93
.LBB204_126:
	addi r3, r28, 1
	ldbu r1, r28+1
	add r28, r3, r0
.LBB204_127:
	andi r1, r1, 255
	beq r1, r21, .LBB204_126
.LBB204_128:
	bne r1, r0, .LBB204_190
.LBB204_129:
	stw sp+28, r28
	ldw r1, r11+12
	addi r3, r0, 1
	stw sp+12, r3
	blt r1, r3, .LBB204_21
.LBB204_130:
	addi r19, r11, 20
	lui r16, %hi(.L.str.202)
	addi r16, r16, %lo(.L.str.202)
	addi r20, r0, 70
	addi r22, r0, 73
	addi r1, r0, 71
	stw sp+20, r1
	addi r24, r0, 76
	addi r1, r0, -8
	stw sp+16, r1
	addi r1, r0, 64
	stw sp+8, r1
	addi r27, r0, 90
	addi r28, r0, 263
	lui r1, 1
	addi fp, r1, -2040
	addi r26, r0, 80
	addi r25, r0, 135
	add r23, r0, r0
.LBB204_131:
	addi r17, r19, 4
	ldbu r3, r19+4
	ldbu r1, sp+24
	andi r1, r1, 255
	beq r3, r0, .LBB204_133
.LBB204_132:
	beq r1, r0, .LBB204_135
	jal r0, .LBB204_216
.LBB204_133:
	beq r1, r0, .LBB204_219
.LBB204_134:
	addi r4, sp, 24
	add r3, r17, r0
	jal r31, strcpy
.LBB204_135:
	ldw r18, r19+0
	add r3, r17, r0
	add r4, r16, r0
	jal r31, strcmp
	beq r1, r0, .LBB204_137
.LBB204_136:
	ldbu r1, r19+0
	andi r1, r1, 7
	bne r1, r0, .LBB204_217
.LBB204_137:
	ldbu r1, r17+0
	bne r1, r20, .LBB204_143
.LBB204_138:
	ldbu r3, r19+5
	bne r3, r22, .LBB204_140
.LBB204_139:
	ldw r4, sp+20
	bgt r18, r4, .LBB204_211
.LBB204_140:
	andi r3, r3, 255
	bne r3, r24, .LBB204_145
.LBB204_141:
	ldw r3, sp+16
	and r3, r18, r3
	beq r3, r21, .LBB204_145
.LBB204_142:
	ldw r4, sp+8
	beq r3, r4, .LBB204_145
	jal r0, .LBB204_211
.LBB204_143:
	bne r1, r26, .LBB204_145
.LBB204_144:
	bgt r18, r25, .LBB204_211
.LBB204_145:
	seq r1, r1, r27
	sgt r3, r18, r28
	and r1, r1, r3
	bne r1, r0, .LBB204_211
.LBB204_146:
	bge r18, fp, .LBB204_211
.LBB204_147:
	addi r23, r23, 1
	ldw r1, r11+12
	addi r19, r19, 16
	blt r23, r1, .LBB204_131
	jal r0, .LBB204_21
.LBB204_148:
	add r1, r16, r13
	ldbu r3, r1+-2
	ori  r5, r3, 16
	addi r4, r0, 86
	bne r5, r4, .LBB204_176
.LBB204_149:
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
	lui r13, %hi(.L.str.230)
	addi r13, r13, %lo(.L.str.230)
	addi r18, r0, 41
	addi r19, r0, 48
	addi r20, r0, 56
	jal r0, .LBB204_151
.LBB204_150:
	add r22, r3, r0
	bne r1, r0, .LBB204_165
.LBB204_151:
	ldbu r3, r22+0
	bne r3, r17, .LBB204_178
.LBB204_152:
	addi r16, r22, 1
	add r3, r13, r0
	jal r31, strlen
	add r14, r1, r0
	add r3, r16, r0
	add r4, r13, r0
	add r5, r1, r0
	jal r31, strncmp
	bne r1, r0, .LBB204_188
.LBB204_153:
	add r3, r16, r14
	ldbu r4, r3+0
	bne r4, r17, .LBB204_155
.LBB204_154:
	add r1, r0, r0
	jal r0, .LBB204_162
.LBB204_155:
	andi r1, r4, 248
	sne r1, r1, r19
	andi r5, r4, 254
	sne r5, r5, r20
	and r1, r5, r1
	add r5, r0, r0
	bne r1, r0, .LBB204_160
.LBB204_156:
	add r3, r22, r14
	addi r3, r3, 2
	add r5, r0, r0
.LBB204_157:
	addi r6, r0, 10
	mul r5, r5, r6
	slli r4, r4, 24
	srai r4, r4, 24
	add r4, r4, r5
	addi r5, r4, -48
	ldbu r4, r3+0
	andi r6, r4, 254
	addi r3, r3, 1
	beq r6, r20, .LBB204_157
.LBB204_158:
	andi r6, r4, 248
	beq r6, r19, .LBB204_157
.LBB204_159:
	addi r3, r3, -1
.LBB204_160:
	stw r11+1056, r5
	jal r0, .LBB204_162
.LBB204_161:
	addi r3, r3, 1
.LBB204_162:
	ldbu r4, r3+0
	beq r4, r0, .LBB204_150
.LBB204_163:
	bne r4, r18, .LBB204_161
.LBB204_164:
	addi r22, r3, 1
	beq r1, r0, .LBB204_151
.LBB204_165:
	ldw r1, r11+4
	bne r1, r0, .LBB204_87
.LBB204_166:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.232)
	addi r13, r13, %lo(.L.str.232)
	bgt r1, r0, .LBB204_28
	jal r0, .LBB204_29
.LBB204_167:
	ldw r1, r11+4
	bne r1, r0, .LBB204_20
.LBB204_168:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB204_170
.LBB204_169:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_170:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.198)
	addi r6, r6, %lo(.L.str.198)
	jal r0, .LBB204_19
.LBB204_171:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.228)
	addi r13, r13, %lo(.L.str.228)
	bgt r1, r0, .LBB204_28
	jal r0, .LBB204_29
.LBB204_172:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_173:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_175
.LBB204_174:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_175:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.214)
	addi r6, r6, %lo(.L.str.214)
	jal r0, .LBB204_209
.LBB204_176:
	ldw r1, r11+4
	bne r1, r0, .LBB204_87
.LBB204_177:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.229)
	addi r13, r13, %lo(.L.str.229)
	bgt r1, r0, .LBB204_28
	jal r0, .LBB204_29
.LBB204_178:
	addi r1, r22, 1
	andi r3, r3, 255
	bne r3, r21, .LBB204_180
.LBB204_179:
	ldbu r3, r1+0
	addi r1, r1, 1
	andi r3, r3, 255
	beq r3, r21, .LBB204_179
.LBB204_180:
	beq r3, r0, .LBB204_88
.LBB204_181:
	ldw r1, r11+4
	bne r1, r0, .LBB204_87
.LBB204_182:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.233)
	addi r13, r13, %lo(.L.str.233)
	bge r1, r12, .LBB204_28
	jal r0, .LBB204_29
.LBB204_183:
	addi r1, r0, 41
	beq r3, r1, .LBB204_91
.LBB204_184:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_185:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_187
.LBB204_186:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_187:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.204)
	addi r6, r6, %lo(.L.str.204)
	jal r0, .LBB204_209
.LBB204_188:
	ldw r1, r11+4
	bne r1, r0, .LBB204_87
.LBB204_189:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.231)
	addi r13, r13, %lo(.L.str.231)
	bgt r1, r0, .LBB204_28
	jal r0, .LBB204_29
.LBB204_190:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_191:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_193
.LBB204_192:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_193:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.215)
	addi r6, r6, %lo(.L.str.215)
	jal r0, .LBB204_209
.LBB204_194:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_195:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_197
.LBB204_196:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_197:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.199)
	addi r6, r6, %lo(.L.str.199)
	jal r0, .LBB204_209
.LBB204_198:
	beq r22, r0, .LBB204_201
.LBB204_199:
	addi r3, r0, 41
	beq r1, r3, .LBB204_201
.LBB204_200:
	bne r1, r25, .LBB204_205
.LBB204_201:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_202:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_204
.LBB204_203:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_204:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.201)
	addi r6, r6, %lo(.L.str.201)
	jal r0, .LBB204_209
.LBB204_205:
	ldw r1, r11+4
	bne r1, r0, .LBB204_210
.LBB204_206:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB204_208
.LBB204_207:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_208:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.200)
	addi r6, r6, %lo(.L.str.200)
.LBB204_209:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB204_210:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB204_21
.LBB204_211:
	ldw r1, r11+4
	ldw r17, sp+12
	bne r1, r0, .LBB204_215
.LBB204_212:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r17, .LBB204_214
.LBB204_213:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB204_214:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.219)
	addi r6, r6, %lo(.L.str.219)
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB204_215:
	stw r11+4, r17
	stw r11+8, r17
	jal r0, .LBB204_21
.LBB204_216:
	lui r4, %hi(.L.str.217)
	addi r4, r4, %lo(.L.str.217)
	jal r0, .LBB204_220
.LBB204_217:
	lui r4, %hi(.L.str.218)
	addi r4, r4, %lo(.L.str.218)
	jal r0, .LBB204_220
.LBB204_218:
	lui r4, %hi(.L.str.213)
	addi r4, r4, %lo(.L.str.213)
	jal r0, .LBB204_220
.LBB204_219:
	lui r4, %hi(.L.str.216)
	addi r4, r4, %lo(.L.str.216)
.LBB204_220:
	add r3, r11, r0
	jal r31, sort_fail
	jal r0, .LBB204_21
.LBB204_221:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end204:
	.size	pli_sort_open, .Lfunc_end204-pli_sort_open
                                        # -- End function
	.globl	pli_sort_more                   # -- Begin function pli_sort_more
	.p2align	2
	.type	pli_sort_more,@function
pli_sort_more:                          # @pli_sort_more
# %bb.0:
	ldw r4, r3+8
	add r1, r0, r0
	bne r4, r0, .LBB205_2
.LBB205_1:
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r3
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
.LBB205_2:
	jalr r0, r31, 0
.Lfunc_end205:
	.size	pli_sort_more, .Lfunc_end205-pli_sort_more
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
	beq r1, r6, .LBB206_3
.LBB206_1:
	addi r6, r0, 12
	bne r1, r6, .LBB206_8
.LBB206_2:
	jal r0, sort_add
.LBB206_3:
	ldw r1, r3+4
	bne r1, r0, .LBB206_7
.LBB206_4:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stderr)
	blt r1, r3, .LBB206_6
.LBB206_5:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB206_6:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.101)
	addi r6, r6, %lo(.L.str.101)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB206_7:
	addi r1, r0, 1
	stw r3+4, r1
	jal r0, .LBB206_9
.LBB206_8:
	addi r1, r0, 1
.LBB206_9:
	stw r3+8, r1
	jalr r0, r31, 0
.Lfunc_end206:
	.size	pli_sort_put, .Lfunc_end206-pli_sort_put
                                        # -- End function
	.p2align	2                               # -- Begin function sort_add
	.type	sort_add,@function
sort_add:                               # @sort_add
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	ldw r1, r3+4
	bne r1, r0, .LBB207_14
.LBB207_1:
	ldw r1, r3+1044
	addi r6, r0, 1
	blt r1, r6, .LBB207_3
.LBB207_2:
	addi r1, r1, -1
	stw r3+1044, r1
	jal r0, .LBB207_14
.LBB207_3:
	ldw r6, r3+1052
	ldw r1, r3+1056
	beq r6, r0, .LBB207_6
.LBB207_4:
	addi r6, r0, 5
	add r14, r5, r0
	blt r1, r6, .LBB207_7
.LBB207_5:
	addi r1, r1, -4
	xor r6, r5, r1
	slt r7, r5, r1
	sub r7, r0, r7
	and r6, r6, r7
	xor r14, r1, r6
	jal r0, .LBB207_7
.LBB207_6:
	addi r6, r0, 0
	sgt r6, r1, r6
	xor r1, r1, r5
	sub r6, r0, r6
	and r1, r1, r6
	xor r14, r5, r1
.LBB207_7:
	add r11, r4, r0
	add r13, r5, r0
	ldw r1, r3+1088
	ldw r4, r3+1092
	bne r1, r4, .LBB207_10
.LBB207_8:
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
	beq r4, r0, .LBB207_15
.LBB207_9:
	add r3, r12, r0
	beq r1, r0, .LBB207_15
.LBB207_10:
	add r15, r3, r0
	addi r3, r14, 1
	jal r31, malloc
	beq r1, r0, .LBB207_15
.LBB207_11:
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
	bge r16, r14, .LBB207_13
.LBB207_12:
	add r3, r12, r13
	sub r5, r14, r13
	addi r4, r0, 32
	jal r31, memset
.LBB207_13:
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
.LBB207_14:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.LBB207_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end207:
	.size	sort_add, .Lfunc_end207-sort_add
                                        # -- End function
	.p2align	2                               # -- Begin function sort_fail
	.type	sort_fail,@function
sort_fail:                              # @sort_fail
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r11, r3, r0
	ldw r1, r3+4
	bne r1, r0, .LBB208_4
.LBB208_1:
	add r12, r4, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r13, %hi(stderr)
	blt r1, r3, .LBB208_3
.LBB208_2:
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB208_3:
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	add r6, r12, r0
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
.LBB208_4:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end208:
	.size	sort_fail, .Lfunc_end208-sort_fail
                                        # -- End function
	.globl	pli_sort_run                    # -- Begin function pli_sort_run
	.p2align	2
	.type	pli_sort_run,@function
pli_sort_run:                           # @pli_sort_run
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
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r0
	ldw r1, r3+4
	beq r1, r0, .LBB209_2
.LBB209_1:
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
.LBB209_2:
	add r11, r3, r0
	ldw r1, r3+0
	ori  r1, r1, 2
	addi r3, r0, 3
	bne r1, r3, .LBB209_10
.LBB209_3:
	addi r13, r11, 1060
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB209_6
.LBB209_4:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r12, sp, 4
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB209_6
.LBB209_5:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB209_7
.LBB209_6:
	add r3, r13, r0
.LBB209_7:
	lui r4, %hi(.L.str.102)
	addi r4, r4, %lo(.L.str.102)
	jal r31, fopen
	beq r1, r0, .LBB209_15
.LBB209_8:
	add r12, r1, r0
	ldw r1, r11+4
	beq r1, r0, .LBB209_38
.LBB209_9:
	add r3, r12, r0
	jal r31, fclose
	ldw r1, r11+4
	bne r1, r0, .LBB209_1
.LBB209_10:
	ldw r1, r11+1048
	ldw r3, r11+1088
	blt r1, r0, .LBB209_20
.LBB209_11:
	beq r3, r1, .LBB209_21
.LBB209_12:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r12, r0, 1
	blt r1, r12, .LBB209_14
.LBB209_13:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB209_14:
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.105)
	addi r6, r6, %lo(.L.str.105)
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
	stw r11+4, r12
	stw r11+8, r12
	jal r0, .LBB209_1
.LBB209_15:
	lui r4, %hi(.L.str.103)
	addi r4, r4, %lo(.L.str.103)
	addi r3, sp, 4
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB209_19
.LBB209_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB209_18
.LBB209_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB209_18:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	addi r6, sp, 4
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB209_19:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB209_1
.LBB209_20:
	add r1, r3, r0
.LBB209_21:
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	stw r11+1096, r1
	ldw r1, r11+1088
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	ldw r4, r11+1096
	beq r4, r0, .LBB209_56
.LBB209_22:
	beq r1, r0, .LBB209_56
.LBB209_23:
	ldw r6, r11+1088
	addi r14, r0, 1
	blt r6, r14, .LBB209_26
.LBB209_24:
	add r3, r4, r0
	add r5, r0, r0
.LBB209_25:
	stw r3+0, r5
	addi r5, r5, 1
	ldw r6, r11+1088
	addi r3, r3, 4
	blt r5, r6, .LBB209_25
.LBB209_26:
	ldw r3, r11+1040
	bne r3, r0, .LBB209_28
.LBB209_27:
	add r3, r11, r0
	add r5, r1, r0
	add r12, r1, r0
	jal r31, sort_merge
	add r1, r12, r0
.LBB209_28:
	add r3, r1, r0
	jal r31, free
	stw r11+8, r0
	ldw r1, r11+0
	addi r1, r1, -1
	bgtu r1, r14, .LBB209_1
.LBB209_29:
	addi r13, r11, 1069
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB209_32
.LBB209_30:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r12, sp, 4
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB209_32
.LBB209_31:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB209_33
.LBB209_32:
	add r3, r13, r0
.LBB209_33:
	lui r4, %hi(.L.str.106)
	addi r4, r4, %lo(.L.str.106)
	jal r31, fopen
	beq r1, r0, .LBB209_46
.LBB209_34:
	add r12, r1, r0
	ldw r1, r11+1088
	blt r1, r14, .LBB209_37
.LBB209_35:
	addi r13, r0, 1
	add r14, r0, r0
	add r15, r0, r0
.LBB209_36:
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
	blt r15, r1, .LBB209_36
.LBB209_37:
	add r3, r12, r0
	jal r31, fclose
	jal r0, .LBB209_1
.LBB209_38:
	addi r17, r0, -1
	addi r13, r0, 1
.LBB209_39:
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB209_9
.LBB209_40:
	add r14, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB209_9
.LBB209_41:
	add r15, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB209_9
.LBB209_42:
	add r16, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB209_9
.LBB209_43:
	slli r3, r14, 16
	slli r4, r15, 8
	add r3, r3, r4
	add r3, r16, r3
	slli r3, r3, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	beq r1, r0, .LBB209_56
.LBB209_44:
	add r14, r1, r0
	add r3, r1, r0
	add r4, r13, r0
	add r5, r15, r0
	add r6, r12, r0
	jal r31, fread
	bne r1, r15, .LBB209_51
.LBB209_45:
	add r3, r11, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, sort_add
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	beq r1, r0, .LBB209_39
	jal r0, .LBB209_9
.LBB209_46:
	lui r4, %hi(.L.str.103)
	addi r4, r4, %lo(.L.str.103)
	addi r3, sp, 4
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB209_50
.LBB209_47:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r14, .LBB209_49
.LBB209_48:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB209_49:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	addi r6, sp, 4
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB209_50:
	stw r11+4, r14
	stw r11+8, r14
	jal r0, .LBB209_1
.LBB209_51:
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB209_55
.LBB209_52:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r13, .LBB209_54
.LBB209_53:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB209_54:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.104)
	addi r6, r6, %lo(.L.str.104)
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
.LBB209_55:
	stw r11+4, r13
	stw r11+8, r13
	jal r0, .LBB209_9
.LBB209_56:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end209:
	.size	pli_sort_run, .Lfunc_end209-pli_sort_run
                                        # -- End function
	.p2align	2                               # -- Begin function sort_merge
	.type	sort_merge,@function
sort_merge:                             # @sort_merge
# %bb.0:
	addi sp, sp, -180
	stw sp+0, lr
	stw sp+4, fp
	stw sp+176, r11
	stw sp+172, r12
	stw sp+168, r13
	stw sp+164, r14
	stw sp+160, r15
	stw sp+156, r16
	stw sp+152, r17
	stw sp+148, r18
	stw sp+144, r19
	stw sp+140, r20
	stw sp+136, r21
	stw sp+132, r22
	stw sp+128, r23
	stw sp+124, r24
	stw sp+120, r25
	stw sp+116, r26
	stw sp+112, r27
	stw sp+108, r28
	addi r1, r0, 2
	blt r6, r1, .LBB210_103
.LBB210_1:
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
	addi r3, sp, 76
	addi r27, r3, -1
	addi r3, r0, 1
	addi fp, r0, 70
	stw sp+12, r3
	add r4, r0, r0
	stw sp+16, r11
	add r28, r11, r0
	add r5, r0, r0
.LBB210_2:
	stw sp+28, r4
	stw sp+36, r3
	stw sp+32, r1
	stw sp+40, r5
	slli r1, r5, 2
	add r22, r13, r1
	ldw r6, r15+12
	ldw r1, sp+12
	blt r6, r1, .LBB210_90
.LBB210_3:
	slli r1, r28, 2
	add r1, r13, r1
	stw sp+8, r1
	ldw r16, r1+0
	ldw r17, r22+0
	add r14, r0, r0
	stw sp+24, r22
	stw sp+20, r28
	jal r0, .LBB210_5
.LBB210_4:
	addi r14, r14, 1
	bge r14, r6, .LBB210_90
.LBB210_5:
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
	beq r5, fp, .LBB210_31
.LBB210_6:
	addi r7, r0, 67
	beq r5, r7, .LBB210_20
.LBB210_7:
	addi r7, r0, 66
	bne r5, r7, .LBB210_39
.LBB210_8:
	addi r5, r0, 1
	blt r1, r5, .LBB210_4
.LBB210_9:
	ldw r6, r15+1052
.LBB210_10:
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
	blt r8, r0, .LBB210_13
.LBB210_11:
	ldw r10, r15+1084
	add lr, r10, r3
	ldw lr, lr+0
	bge r8, lr, .LBB210_14
.LBB210_12:
	ldw lr, r15+1080
	add lr, lr, r3
	ldw lr, lr+0
	add lr, lr, r8
	ldbu lr, lr+0
	jal r0, .LBB210_15
.LBB210_13:
	addi r8, r0, -8
	and r8, r10, r8
	sub r7, r8, r7
	addi r7, r7, 7
	add r9, r0, r0
	jal r0, .LBB210_17
.LBB210_14:
	add lr, r0, r0
.LBB210_15:
	slli r9, r9, 3
	sub r7, r9, r7
	addi r7, r7, 7
	srl r9, lr, r7
	andi r9, r9, 1
	add r10, r10, r20
	ldw r10, r10+0
	bge r8, r10, .LBB210_17
.LBB210_16:
	ldw r10, r15+1080
	add r10, r10, r20
	ldw r10, r10+0
	add r8, r10, r8
	ldbu r8, r8+0
	jal r0, .LBB210_18
.LBB210_17:
	add r8, r0, r0
.LBB210_18:
	srl r7, r8, r7
	andi r7, r7, 1
	sub r7, r9, r7
	bge r5, r1, .LBB210_76
.LBB210_19:
	addi r5, r5, 1
	beq r7, r0, .LBB210_10
	jal r0, .LBB210_76
.LBB210_20:
	addi r4, r0, 8
	blt r1, r4, .LBB210_4
.LBB210_21:
	ldw r1, r15+1052
	addi r4, r0, 1
	jal r0, .LBB210_24
.LBB210_22:
	ldw r7, r15+1080
	add r7, r7, r20
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	sub r7, r5, r6
	bge r4, r18, .LBB210_76
.LBB210_23:
	addi r4, r4, 1
	bne r7, r0, .LBB210_76
.LBB210_24:
	addi r5, r0, 0
	seq r5, r1, r5
	add r6, r19, r4
	sub r5, r0, r5
	addi r7, r0, -5
	or  r5, r5, r7
	add r6, r6, r5
	blt r6, r0, .LBB210_27
.LBB210_25:
	ldw r7, r15+1084
	add r5, r7, r3
	ldw r5, r5+0
	bge r6, r5, .LBB210_28
.LBB210_26:
	ldw r5, r15+1080
	add r5, r5, r3
	ldw r5, r5+0
	add r5, r5, r6
	ldbu r5, r5+0
	jal r0, .LBB210_29
.LBB210_27:
	add r5, r0, r0
	jal r0, .LBB210_30
.LBB210_28:
	add r5, r0, r0
.LBB210_29:
	add r7, r7, r20
	ldw r7, r7+0
	blt r6, r7, .LBB210_22
.LBB210_30:
	add r6, r0, r0
	sub r7, r5, r6
	blt r4, r18, .LBB210_23
	jal r0, .LBB210_76
.LBB210_31:
	ldbu r4, r12+9
	addi r5, r0, 73
	bne r4, r5, .LBB210_44
.LBB210_32:
	addi r6, r0, 8
	slli r4, r18, 3
	blt r1, r6, .LBB210_52
.LBB210_33:
	ldw r5, r15+1052
	add r7, r0, r0
	jal r0, .LBB210_36
.LBB210_34:
	add r8, r0, r0
.LBB210_35:
	addi r9, sp, 76
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB210_53
.LBB210_36:
	addi r8, r0, 0
	seq r8, r5, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB210_34
.LBB210_37:
	ldw r9, r15+1084
	add r9, r9, r3
	ldw r9, r9+0
	bge r8, r9, .LBB210_34
.LBB210_38:
	ldw r9, r15+1080
	add r9, r9, r3
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB210_35
.LBB210_39:
	addi r1, r0, 80
	seq r21, r5, r1
	addi r8, sp, 76
	add r3, r15, r0
	add r4, r16, r0
	add r5, r19, r0
	add r6, r18, r0
	add r7, r21, r0
	jal r31, sort_dec
	add r20, r1, r0
	addi r8, sp, 44
	add r3, r15, r0
	add r4, r17, r0
	add r5, r19, r0
	add r6, r18, r0
	add r7, r21, r0
	jal r31, sort_dec
	bne r20, r1, .LBB210_51
.LBB210_40:
	add r1, r0, r0
.LBB210_41:
	addi r3, sp, 76
	add r3, r3, r1
	ldb r3, r3+0
	addi r4, sp, 44
	add r4, r4, r1
	ldb r4, r4+0
	addi r5, r0, 30
	bgtu r1, r5, .LBB210_43
.LBB210_42:
	addi r1, r1, 1
	beq r3, r4, .LBB210_41
.LBB210_43:
	sub r1, r3, r4
	addi r3, r0, 0
	slt r3, r20, r3
	sub r4, r0, r1
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r7, r1, r3
	beq r7, r0, .LBB210_77
	jal r0, .LBB210_93
.LBB210_44:
	addi r4, r0, 7
	ble r1, r4, .LBB210_65
.LBB210_45:
	ldw r4, r15+1052
	add r5, r0, r0
	jal r0, .LBB210_48
.LBB210_46:
	add r6, r0, r0
.LBB210_47:
	addi r7, sp, 76
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r18, r5, .LBB210_66
.LBB210_48:
	addi r21, r0, 0
	seq r6, r4, r21
	add r7, r19, r5
	addi r8, r7, -4
	xor r7, r7, r8
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r8, r6
	blt r6, r0, .LBB210_46
.LBB210_49:
	ldw r7, r15+1084
	add r7, r7, r3
	ldw r7, r7+0
	bge r6, r7, .LBB210_46
.LBB210_50:
	ldw r7, r15+1080
	add r7, r7, r3
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	jal r0, .LBB210_47
.LBB210_51:
	slt r1, r20, r1
	sub r1, r0, r1
	ori  r7, r1, 1
	beq r7, r0, .LBB210_77
	jal r0, .LBB210_93
.LBB210_52:
	add r5, r0, r0
	add r3, r0, r0
	jal r0, .LBB210_56
.LBB210_53:
	add r7, r18, r0
	add r5, r0, r0
	add r3, r0, r0
.LBB210_54:
	srli r8, r5, 24
	slli r3, r3, 8
	or  r3, r3, r8
	slli r5, r5, 8
	add r8, r27, r7
	ldbu r8, r8+0
	or  r5, r5, r8
	addi r7, r7, -1
	bne r7, r0, .LBB210_54
.LBB210_55:
	addi r7, r0, 63
	bgtu r1, r7, .LBB210_58
.LBB210_56:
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
	beq r8, r0, .LBB210_58
.LBB210_57:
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
.LBB210_58:
	blt r1, r6, .LBB210_68
.LBB210_59:
	ldw r6, r15+1052
	add r7, r0, r0
	jal r0, .LBB210_62
.LBB210_60:
	add r8, r0, r0
.LBB210_61:
	addi r9, sp, 76
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB210_69
.LBB210_62:
	addi r8, r0, 0
	seq r8, r6, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB210_60
.LBB210_63:
	ldw r9, r15+1084
	add r9, r9, r20
	ldw r9, r9+0
	bge r8, r9, .LBB210_60
.LBB210_64:
	ldw r9, r15+1080
	add r9, r9, r20
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB210_61
.LBB210_65:
	addi r3, sp, 44
	addi r4, sp, 76
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+48
	ldw r22, sp+44
	jal r0, .LBB210_88
.LBB210_66:
	add r28, r25, r0
	add r25, r13, r0
	add r13, r24, r0
	lui r3, 524288
	addi r3, r3, -8
	and r24, r1, r3
	addi r3, sp, 44
	addi r4, sp, 76
	addi r11, r0, 32
	bne r24, r11, .LBB210_78
.LBB210_67:
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+44
	fcvt.d.s r22, r1
	jal r0, .LBB210_79
.LBB210_68:
	add r7, r0, r0
	add r6, r0, r0
	jal r0, .LBB210_72
.LBB210_69:
	add r7, r0, r0
	add r6, r0, r0
.LBB210_70:
	srli r8, r7, 24
	slli r6, r6, 8
	or  r6, r6, r8
	slli r7, r7, 8
	add r8, r27, r18
	ldbu r8, r8+0
	or  r7, r7, r8
	addi r18, r18, -1
	bne r18, r0, .LBB210_70
.LBB210_71:
	addi r8, r0, 63
	bgtu r1, r8, .LBB210_74
.LBB210_72:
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
	beq r8, r0, .LBB210_74
.LBB210_73:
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
.LBB210_74:
	sltu r1, r5, r7
	slt r4, r3, r6
	xor r8, r1, r4
	seq r1, r3, r6
	sub r1, r0, r1
	and r8, r8, r1
	xor r4, r4, r8
	bne r4, r0, .LBB210_92
.LBB210_75:
	sgtu r4, r5, r7
	sgt r3, r3, r6
	xor r4, r4, r3
	and r1, r4, r1
	xor r7, r3, r1
.LBB210_76:
	bne r7, r0, .LBB210_93
.LBB210_77:
	ldw r6, r15+12
	jal r0, .LBB210_4
.LBB210_78:
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+48
	ldw r22, sp+44
.LBB210_79:
	ldw r1, r15+1052
	add r3, r0, r0
	jal r0, .LBB210_82
.LBB210_80:
	add r4, r0, r0
.LBB210_81:
	addi r5, sp, 76
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r18, r3, .LBB210_85
.LBB210_82:
	seq r4, r1, r21
	add r5, r19, r3
	addi r6, r5, -4
	xor r5, r5, r6
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r6, r4
	blt r4, r0, .LBB210_80
.LBB210_83:
	ldw r5, r15+1084
	add r5, r5, r20
	ldw r5, r5+0
	bge r4, r5, .LBB210_80
.LBB210_84:
	ldw r5, r15+1080
	add r5, r5, r20
	ldw r5, r5+0
	add r4, r5, r4
	ldbu r4, r4+0
	jal r0, .LBB210_81
.LBB210_85:
	bne r24, r11, .LBB210_87
.LBB210_86:
	addi r3, sp, 44
	addi r4, sp, 76
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+44
	fcvt.d.s r4, r1
	add r24, r13, r0
	add r13, r25, r0
	add r25, r28, r0
	ldw r28, sp+20
	flt.d r1, r22, r4
	beq r1, r0, .LBB210_89
	jal r0, .LBB210_91
.LBB210_87:
	add r24, r13, r0
	add r13, r25, r0
	add r25, r28, r0
	ldw r28, sp+20
.LBB210_88:
	addi r3, sp, 44
	addi r4, sp, 76
	addi r5, r0, 8
	jal r31, memcpy
	ldw r5, sp+48
	ldw r4, sp+44
	flt.d r1, r22, r4
	bne r1, r0, .LBB210_91
.LBB210_89:
	flt.d r7, r4, r22
	ldw r22, sp+24
	beq r7, r0, .LBB210_77
	jal r0, .LBB210_93
.LBB210_90:
	ldw r5, sp+40
	addi r5, r5, 1
	jal r0, .LBB210_94
.LBB210_91:
	addi r7, r0, -1
	ldw r22, sp+24
	jal r0, .LBB210_93
.LBB210_92:
	addi r7, r0, -1
.LBB210_93:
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
	ldw r5, sp+40
	add r5, r5, r3
	srli r1, r1, 31
	add r28, r28, r1
	sub r1, r0, r3
	ldw r4, sp+8
	xor r3, r22, r4
	and r1, r3, r1
	xor r22, r4, r1
.LBB210_94:
	ldw r1, r22+0
	ldw r4, sp+28
	slli r3, r4, 2
	add r3, r24, r3
	stw r3+0, r1
	ldw r1, sp+16
	ldw r6, sp+32
	bleu r1, r5, .LBB210_96
.LBB210_95:
	addi r4, r4, 1
	ldw r1, sp+36
	addi r3, r1, 1
	addi r1, r6, 4
	bgt r25, r28, .LBB210_2
.LBB210_96:
	ldw r1, sp+16
	bleu r1, r5, .LBB210_99
.LBB210_97:
	ldw r1, sp+16
	sub r1, r1, r5
	slli r3, r5, 2
	add r3, r13, r3
.LBB210_98:
	ldw r4, r3+0
	stw r6+0, r4
	addi r6, r6, 4
	addi r1, r1, -1
	addi r3, r3, 4
	bne r1, r0, .LBB210_98
.LBB210_99:
	ble r25, r28, .LBB210_102
.LBB210_100:
	ldw r4, sp+16
	xor r1, r5, r4
	sgtu r3, r5, r4
	sub r3, r0, r3
	and r1, r1, r3
	xor r1, r4, r1
	ldw r3, sp+36
	add r1, r1, r3
	sub r1, r1, r5
	slli r1, r1, 2
	add r1, r24, r1
	sub r3, r25, r28
	slli r4, r28, 2
	add r4, r13, r4
.LBB210_101:
	ldw r5, r4+0
	stw r1+0, r5
	addi r1, r1, 4
	addi r3, r3, -1
	addi r4, r4, 4
	bne r3, r0, .LBB210_101
.LBB210_102:
	slli r5, r25, 2
	add r3, r13, r0
	add r4, r24, r0
	jal r31, memcpy
.LBB210_103:
	ldw r28, sp+108
	ldw r27, sp+112
	ldw r26, sp+116
	ldw r25, sp+120
	ldw r24, sp+124
	ldw r23, sp+128
	ldw r22, sp+132
	ldw r21, sp+136
	ldw r20, sp+140
	ldw r19, sp+144
	ldw r18, sp+148
	ldw r17, sp+152
	ldw r16, sp+156
	ldw r15, sp+160
	ldw r14, sp+164
	ldw r13, sp+168
	ldw r12, sp+172
	ldw r11, sp+176
	ldw lr, sp+0
	ldw fp, sp+4
	addi sp, sp, 180
	jalr r0, r31, 0
.Lfunc_end210:
	.size	sort_merge, .Lfunc_end210-sort_merge
                                        # -- End function
	.globl	pli_sort_next                   # -- Begin function pli_sort_next
	.p2align	2
	.type	pli_sort_next,@function
pli_sort_next:                          # @pli_sort_next
# %bb.0:
	ldw r1, r3+4
	bne r1, r0, .LBB211_2
.LBB211_1:
	ldw r1, r3+8
	beq r1, r0, .LBB211_4
.LBB211_2:
	add r1, r0, r0
.LBB211_3:
	jalr r0, r31, 0
.LBB211_4:
	ldw r1, r3+1096
	beq r1, r0, .LBB211_2
.LBB211_5:
	ldw r1, r3+1100
	ldw r4, r3+1088
	bge r1, r4, .LBB211_2
.LBB211_6:
	addi r1, r1, 1
	stw r3+1100, r1
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
	jal r0, .LBB211_3
.Lfunc_end211:
	.size	pli_sort_next, .Lfunc_end211-pli_sort_next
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
.Lfunc_end212:
	.size	pli_sort_rec, .Lfunc_end212-pli_sort_rec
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
.Lfunc_end213:
	.size	pli_sort_len, .Lfunc_end213-pli_sort_len
                                        # -- End function
	.globl	pli_sort_got                    # -- Begin function pli_sort_got
	.p2align	2
	.type	pli_sort_got,@function
pli_sort_got:                           # @pli_sort_got
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r4, r0, 8
	beq r1, r4, .LBB214_7
.LBB214_1:
	addi r4, r0, 16
	bne r1, r4, .LBB214_8
.LBB214_2:
	ldw r1, r3+4
	bne r1, r0, .LBB214_6
.LBB214_3:
	addi sp, sp, -12
	stw sp+0, lr
	stw sp+8, r11
	stw sp+4, r12
	add r12, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stderr)
	blt r1, r3, .LBB214_5
.LBB214_4:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB214_5:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.234)
	addi r4, r4, %lo(.L.str.234)
	lui r6, %hi(.L.str.107)
	addi r6, r6, %lo(.L.str.107)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+4
	ldw r11, sp+8
	ldw lr, sp+0
	addi sp, sp, 12
.LBB214_6:
	addi r1, r0, 1
	stw r3+4, r1
.LBB214_7:
	addi r1, r0, 1
	stw r3+8, r1
.LBB214_8:
	jalr r0, r31, 0
.Lfunc_end214:
	.size	pli_sort_got, .Lfunc_end214-pli_sort_got
                                        # -- End function
	.globl	pli_sort_close                  # -- Begin function pli_sort_close
	.p2align	2
	.type	pli_sort_close,@function
pli_sort_close:                         # @pli_sort_close
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r11, r3, r0
	ldw r12, r3+4
	ldw r1, r3+1088
	addi r3, r0, 1
	blt r1, r3, .LBB215_3
.LBB215_1:
	add r13, r0, r0
	add r14, r0, r0
.LBB215_2:
	ldw r1, r11+1080
	add r1, r1, r13
	ldw r3, r1+0
	jal r31, free
	addi r14, r14, 1
	ldw r1, r11+1088
	addi r13, r13, 4
	blt r14, r1, .LBB215_2
.LBB215_3:
	ldw r3, r11+1080
	jal r31, free
	ldw r3, r11+1084
	jal r31, free
	ldw r3, r11+1096
	jal r31, free
	lui r1, %hi(sort_e15)
	ldw r3, r1+%lo(sort_e15)
	bne r3, r11, .LBB215_5
.LBB215_4:
	stw r1+%lo(sort_e15), r0
.LBB215_5:
	addi r1, r0, 0
	seq r1, r12, r1
	addi r1, r1, -1
	andi r12, r1, 16
	add r3, r11, r0
	jal r31, free
	add r1, r12, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end215:
	.size	pli_sort_close, .Lfunc_end215-pli_sort_close
                                        # -- End function
	.globl	pli_rec_begin                   # -- Begin function pli_rec_begin
	.p2align	2
	.type	pli_rec_begin,@function
pli_rec_begin:                          # @pli_rec_begin
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r12, r5, r0
	add r11, r3, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+72
	bne r1, r0, .LBB216_9
.LBB216_1:
	addi r1, r0, 4
	seq r1, r4, r1
	addi r3, r0, 1
	sgt r5, r4, r3
	ldw r6, r11+76
	lui r7, 1
	addi r8, r7, 16
	and r6, r6, r8
	addi r8, r0, 0
	seq r6, r6, r8
	seq r8, r4, r8
	seq r3, r4, r3
	sub r3, r0, r3
	andi r3, r3, 8
	sub r4, r0, r8
	addi r8, r3, 4
	and r4, r8, r4
	xor r3, r3, r4
	sub r4, r0, r6
	and r3, r3, r4
	ori  r4, r3, 2
	ori  r3, r3, 18
	xor r3, r3, r4
	sub r5, r0, r5
	and r3, r3, r5
	xor r3, r4, r3
	or  r4, r3, r7
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r3, r1
	addi r7, r0, -1
	add r3, r11, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB216_9
.LBB216_2:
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
	ble r1, r13, .LBB216_5
.LBB216_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB216_4:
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
	bgt r1, r13, .LBB216_4
.LBB216_5:
	ldw r1, r11+72
	bne r1, r0, .LBB216_9
.LBB216_6:
	lui r7, %hi(.L.str.108)
	addi r7, r7, %lo(.L.str.108)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB216_9
.LBB216_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB216_8:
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
	bgt r1, r13, .LBB216_8
.LBB216_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB216_13
.LBB216_10:
	lui r7, %hi(.L.str.109)
	addi r7, r7, %lo(.L.str.109)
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
	ble r1, r12, .LBB216_13
.LBB216_11:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB216_12:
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
	bgt r1, r12, .LBB216_12
.LBB216_13:
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r11
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end216:
	.size	pli_rec_begin, .Lfunc_end216-pli_rec_begin
                                        # -- End function
	.globl	pli_nolock                      # -- Begin function pli_nolock
	.p2align	2
	.type	pli_nolock,@function
pli_nolock:                             # @pli_nolock
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB217_6
.LBB217_1:
	ldbu r1, r3+81
	andi r1, r1, 16
	bne r1, r0, .LBB217_6
.LBB217_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.110)
	addi r7, r7, %lo(.L.str.110)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB217_5
.LBB217_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB217_4:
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
	bgt r1, r11, .LBB217_4
.LBB217_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB217_6:
	jalr r0, r31, 0
.Lfunc_end217:
	.size	pli_nolock, .Lfunc_end217-pli_nolock
                                        # -- End function
	.globl	pli_delay                       # -- Begin function pli_delay
	.p2align	2
	.type	pli_delay,@function
pli_delay:                              # @pli_delay
# %bb.0:
	addi r1, r0, 1
	blt r3, r1, .LBB218_2
.LBB218_1:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	add r11, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, 67109
	addi r1, r1, -557
	mulhu r1, r11, r1
	srli r1, r1, 6
	stw sp+8, r0
	stw sp+4, r1
	addi r3, r0, 1000
	mul r1, r1, r3
	sub r1, r11, r1
	lui r3, 244
	addi r3, r3, 576
	mul r1, r1, r3
	stw sp+12, r1
	addi r3, sp, 4
	add r4, r0, r0
	jal r31, nanosleep
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB218_2:
	jalr r0, r31, 0
.Lfunc_end218:
	.size	pli_delay, .Lfunc_end218-pli_delay
                                        # -- End function
	.globl	pli_unlock                      # -- Begin function pli_unlock
	.p2align	2
	.type	pli_unlock,@function
pli_unlock:                             # @pli_unlock
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB219_6
.LBB219_1:
	ldbu r1, r3+81
	andi r1, r1, 16
	bne r1, r0, .LBB219_6
.LBB219_2:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.111)
	addi r7, r7, %lo(.L.str.111)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB219_5
.LBB219_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB219_4:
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
	bgt r1, r11, .LBB219_4
.LBB219_5:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
.LBB219_6:
	jalr r0, r31, 0
.Lfunc_end219:
	.size	pli_unlock, .Lfunc_end219-pli_unlock
                                        # -- End function
	.globl	pli_read                        # -- Begin function pli_read
	.p2align	2
	.type	pli_read,@function
pli_read:                               # @pli_read
# %bb.0:
	addi sp, sp, -28
	stw sp+0, lr
	stw sp+24, r11
	stw sp+20, r12
	stw sp+16, r13
	stw sp+12, r14
	stw sp+8, r15
	stw sp+4, r16
	add r11, r7, r0
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r7
	ldbu r1, r3+80
	andi r1, r1, 20
	beq r1, r0, .LBB220_8
.LBB220_1:
	add r14, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	ldw r15, r3+184
	ldw r1, r3+196
	beq r1, r0, .LBB220_3
.LBB220_2:
	add r16, r3, r0
	add r3, r1, r0
	jal r31, free
	add r3, r16, r0
	stw r16+196, r0
.LBB220_3:
	ldw r1, r3+80
	beq r14, r0, .LBB220_11
.LBB220_4:
	andi r1, r1, 256
	bne r1, r0, .LBB220_16
.LBB220_5:
	lui r7, %hi(.L.str.113)
	addi r7, r7, %lo(.L.str.113)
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
	ble r3, r11, .LBB220_34
.LBB220_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB220_7:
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
	bgt r3, r11, .LBB220_7
	jal r0, .LBB220_15
.LBB220_8:
	lui r7, %hi(.L.str.112)
	addi r7, r7, %lo(.L.str.112)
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
	ble r3, r11, .LBB220_34
.LBB220_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB220_10:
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
	bgt r3, r11, .LBB220_10
	jal r0, .LBB220_15
.LBB220_11:
	andi r1, r1, 64
	bne r1, r0, .LBB220_29
.LBB220_12:
	lui r7, %hi(.L.str.115)
	addi r7, r7, %lo(.L.str.115)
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
	ble r3, r11, .LBB220_34
.LBB220_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB220_14:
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
	bgt r3, r11, .LBB220_14
.LBB220_15:
	add r1, r13, r0
	jal r0, .LBB220_34
.LBB220_16:
	ldw r5, r15+4
	addi r4, r0, 1
	blt r5, r4, .LBB220_27
.LBB220_17:
	ldw r1, r15+0
	addi r7, r0, 32
	add r8, r0, r0
.LBB220_18:
	add r6, r8, r5
	srli r6, r6, 1
	slli r9, r6, 4
	add lr, r1, r9
	ldw r9, lr+4
	xor r10, r9, r12
	sgt r14, r9, r12
	sub r14, r0, r14
	and r10, r10, r14
	xor r10, r12, r10
	blt r10, r4, .LBB220_28
.LBB220_19:
	ldw lr, lr+0
	add r14, r0, r0
.LBB220_20:
	add r15, r7, r0
	bge r14, r9, .LBB220_23
.LBB220_21:
	add r15, lr, r14
	ldbu r15, r15+0
	add r16, r7, r0
	blt r14, r12, .LBB220_24
.LBB220_22:
	beq r15, r16, .LBB220_25
	jal r0, .LBB220_26
.LBB220_23:
	add r16, r7, r0
	bge r14, r12, .LBB220_22
.LBB220_24:
	add r16, r13, r14
	ldbu r16, r16+0
	bne r15, r16, .LBB220_26
.LBB220_25:
	addi r14, r14, 1
	bne r10, r14, .LBB220_20
	jal r0, .LBB220_28
.LBB220_26:
	sltu r9, r15, r16
	addi r10, r6, 1
	xor r10, r10, r8
	sub r9, r0, r9
	and r10, r10, r9
	xor r8, r8, r10
	xor r5, r5, r6
	and r5, r5, r9
	xor r5, r6, r5
	blt r8, r5, .LBB220_18
.LBB220_27:
	lui r14, %hi(onkey_s)
	stw r14+%lo(onkey_s), r13
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r12
	lui r7, %hi(.L.str.114)
	addi r7, r7, %lo(.L.str.114)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r11, r0
	jal r31, raise_io
	stw r14+%lo(onkey_s), r0
	jal r0, .LBB220_33
.LBB220_28:
	stw r3+188, r6
	jal r0, .LBB220_31
.LBB220_29:
	ldw r1, r3+188
	addi r6, r1, 1
	ldw r1, r15+4
	bge r6, r1, .LBB220_32
.LBB220_30:
	stw r3+188, r6
	ldw r1, r15+0
.LBB220_31:
	slli r3, r6, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB220_34
.LBB220_32:
	stw r3+188, r1
	addi r5, r0, 70
	add r4, r0, r0
	add r6, r11, r0
	add r7, r0, r0
	jal r31, raise_io
.LBB220_33:
	addi r1, r0, -1
.LBB220_34:
	ldw r16, sp+4
	ldw r15, sp+8
	ldw r14, sp+12
	ldw r13, sp+16
	ldw r12, sp+20
	ldw r11, sp+24
	ldw lr, sp+0
	addi sp, sp, 28
	jalr r0, r31, 0
.Lfunc_end220:
	.size	pli_read, .Lfunc_end220-pli_read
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
	add r7, r1, r7
	ldw r8, r7+12
	bne r8, r5, .LBB221_2
.LBB221_1:
	ldw r1, r7+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB221_2:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r11
	sgt r1, r8, r5
	sub r1, r0, r1
	andi r1, r1, 3
	xori r1, r1, 22
	ldw r4, r7+0
	ldw r9, r7+4
	slt r5, r8, r5
	lui r7, %hi(.L.str.117)
	addi r7, r7, %lo(.L.str.117)
	lui r8, %hi(.L.str.116)
	addi r8, r8, %lo(.L.str.116)
	xor r8, r8, r7
	sub r5, r0, r5
	and r5, r8, r5
	xor r7, r7, r5
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r4
	lui r4, %hi(onkey_n)
	stw r4+%lo(onkey_n), r9
	addi r4, r0, 5
	add r5, r1, r0
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
.Lfunc_end221:
	.size	pli_read_into, .Lfunc_end221-pli_read_into
                                        # -- End function
	.globl	pli_read_into_var               # -- Begin function pli_read_into_var
	.p2align	2
	.type	pli_read_into_var,@function
pli_read_into_var:                      # @pli_read_into_var
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r7, r3+188
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB222_2
.LBB222_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	lui r7, %hi(.L.str.118)
	addi r7, r7, %lo(.L.str.118)
	addi r4, r0, 5
	addi r5, r0, 21
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB222_3
.LBB222_2:
	sth sp+4, r1
	addi r1, sp, 4
	addi r5, r0, 2
	add r3, r4, r0
	add r12, r4, r0
	add r4, r1, r0
	jal r31, memcpy
	addi r3, r12, 2
	ldw r4, r11+8
	ldw r5, r11+12
	jal r31, memcpy
.LBB222_3:
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end222:
	.size	pli_read_into_var, .Lfunc_end222-pli_read_into_var
                                        # -- End function
	.globl	pli_read_set                    # -- Begin function pli_read_set
	.p2align	2
	.type	pli_read_set,@function
pli_read_set:                           # @pli_read_set
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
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
	beq r1, r0, .LBB223_2
.LBB223_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+196
	jal r0, .LBB223_6
.LBB223_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.119)
	addi r7, r7, %lo(.L.str.119)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB223_5
.LBB223_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB223_4:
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
	bgt r1, r11, .LBB223_4
.LBB223_5:
	add r1, r0, r0
.LBB223_6:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end223:
	.size	pli_read_set, .Lfunc_end223-pli_read_set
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
.Lfunc_end224:
	.size	pli_read_keyto, .Lfunc_end224-pli_read_keyto
                                        # -- End function
	.globl	pli_write                       # -- Begin function pli_write
	.p2align	2
	.type	pli_write,@function
pli_write:                              # @pli_write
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
	beq r3, r0, .LBB225_2
.LBB225_1:
	jal r31, free
	stw r17+196, r0
.LBB225_2:
	lui r6, %hi(.L.str.120)
	addi r6, r6, %lo(.L.str.120)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB225_6
.LBB225_3:
	ldw r18, r17+200
	beq r18, r0, .LBB225_5
.LBB225_4:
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
.LBB225_5:
	stw r20+%lo(io_line), r11
	add r3, r17, r0
	add r4, r16, r0
	add r5, r15, r0
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	add r9, r11, r0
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
	jal r0, rec_put
.LBB225_6:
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
.Lfunc_end225:
	.size	pli_write, .Lfunc_end225-pli_write
                                        # -- End function
	.p2align	2                               # -- Begin function rec_out_check
	.type	rec_out_check,@function
rec_out_check:                          # @rec_out_check
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	ldw r1, r3+80
	andi r3, r1, 24
	beq r3, r0, .LBB226_3
.LBB226_1:
	addi r3, r0, 0
	sne r7, r4, r3
	andi r1, r1, 256
	seq r1, r1, r3
	xor r1, r7, r1
	beq r1, r0, .LBB226_6
.LBB226_2:
	addi r1, r0, 1
	jal r0, .LBB226_13
.LBB226_3:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.236)
	addi r3, r3, %lo(.L.str.236)
	lui r4, %hi(.L.str.235)
	addi r4, r4, %lo(.L.str.235)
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
	ble r1, r11, .LBB226_12
.LBB226_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB226_5:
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
	bgt r1, r11, .LBB226_5
	jal r0, .LBB226_12
.LBB226_6:
	beq r4, r0, .LBB226_8
.LBB226_7:
	lui r7, %hi(.L.str.237)
	addi r7, r7, %lo(.L.str.237)
	jal r0, .LBB226_9
.LBB226_8:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.239)
	addi r3, r3, %lo(.L.str.239)
	lui r4, %hi(.L.str.238)
	addi r4, r4, %lo(.L.str.238)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r7, r3, r1
.LBB226_9:
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB226_12
.LBB226_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB226_11:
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
	bgt r1, r11, .LBB226_11
.LBB226_12:
	add r1, r0, r0
.LBB226_13:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.Lfunc_end226:
	.size	rec_out_check, .Lfunc_end226-rec_out_check
                                        # -- End function
	.p2align	2                               # -- Begin function rec_put
	.type	rec_put,@function
rec_put:                                # @rec_put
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
	add r10, r5, r0
	add r1, r4, r0
	add r11, r3, r0
	ldw r12, r3+184
	ldw r4, r12+4
	beq r8, r0, .LBB227_13
.LBB227_1:
	addi r3, r0, 1
	blt r4, r3, .LBB227_14
.LBB227_2:
	ldw r5, r12+0
	addi r8, r0, 32
	add r13, r0, r0
.LBB227_3:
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
	blt r15, r3, .LBB227_12
.LBB227_4:
	ldw r16, r16+0
	add r17, r0, r0
.LBB227_5:
	add r18, r8, r0
	blt r17, r14, .LBB227_8
.LBB227_6:
	add r19, r8, r0
	blt r17, r7, .LBB227_9
.LBB227_7:
	beq r18, r19, .LBB227_10
	jal r0, .LBB227_11
.LBB227_8:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r8, r0
	bge r17, r7, .LBB227_7
.LBB227_9:
	add r19, r6, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB227_11
.LBB227_10:
	addi r17, r17, 1
	bne r15, r17, .LBB227_5
	jal r0, .LBB227_12
.LBB227_11:
	sltu r14, r18, r19
	addi r15, lr, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor r4, r4, lr
	and r4, r4, r14
	xor r4, lr, r4
	blt r13, r4, .LBB227_3
	jal r0, .LBB227_15
.LBB227_12:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r6
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r7
	lui r7, %hi(.L.str.240)
	addi r7, r7, %lo(.L.str.240)
	addi r4, r0, 4
	addi r5, r0, 52
	add r3, r11, r0
	add r6, r9, r0
	jal r31, raise_io
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB227_17
.LBB227_13:
	add r3, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
	ldw r1, r12+4
	addi r13, r1, -1
	jal r0, .LBB227_16
.LBB227_14:
	add r13, r0, r0
.LBB227_15:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
.LBB227_16:
	stw r11+188, r13
	addi r1, r0, 1
	stw r11+192, r1
.LBB227_17:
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
.Lfunc_end227:
	.size	rec_put, .Lfunc_end227-rec_put
                                        # -- End function
	.globl	pli_locate                      # -- Begin function pli_locate
	.p2align	2
	.type	pli_locate,@function
pli_locate:                             # @pli_locate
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
	add r11, r9, r0
	add r12, r8, r0
	add r14, r7, r0
	add r16, r6, r0
	add r13, r5, r0
	add r17, r4, r0
	add r15, r3, r0
	lui r20, %hi(io_line)
	stw r20+%lo(io_line), r9
	lui r6, %hi(.L.str.121)
	addi r6, r6, %lo(.L.str.121)
	add r4, r8, r0
	add r5, r9, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB228_18
.LBB228_1:
	ldw r1, r15+80
	andi r1, r1, 80
	addi r3, r0, 64
	bne r1, r3, .LBB228_9
.LBB228_2:
	ldw r18, r15+200
	beq r18, r0, .LBB228_4
.LBB228_3:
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
.LBB228_4:
	stw r20+%lo(io_line), r11
	addi r1, r0, 0
	sgt r1, r17, r1
	sub r1, r0, r1
	and r18, r17, r1
	add r1, r13, r18
	addi r3, r1, 1
	addi r4, r0, 1
	jal r31, calloc
	beq r1, r0, .LBB228_12
.LBB228_5:
	add r17, r1, r0
	stw r15+212, r0
	beq r12, r0, .LBB228_8
.LBB228_6:
	addi r3, r14, 1
	jal r31, malloc
	stw r15+212, r1
	beq r1, r0, .LBB228_15
.LBB228_7:
	add r3, r1, r0
	add r4, r16, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB228_8:
	stw r15+200, r17
	stw r15+204, r13
	stw r15+208, r18
	stw r15+216, r14
	stw r15+220, r12
	stw r15+224, r11
	add r1, r17, r13
	jal r0, .LBB228_19
.LBB228_9:
	lui r7, %hi(.L.str.122)
	addi r7, r7, %lo(.L.str.122)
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
	ble r1, r11, .LBB228_18
.LBB228_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB228_11:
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
	bgt r1, r11, .LBB228_11
	jal r0, .LBB228_18
.LBB228_12:
	lui r7, %hi(.L.str.123)
	addi r7, r7, %lo(.L.str.123)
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
	ble r1, r11, .LBB228_18
.LBB228_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB228_14:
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
	bgt r1, r11, .LBB228_14
	jal r0, .LBB228_18
.LBB228_15:
	add r3, r17, r0
	jal r31, free
	lui r7, %hi(.L.str.123)
	addi r7, r7, %lo(.L.str.123)
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	ble r3, r1, .LBB228_18
.LBB228_16:
	add r11, r1, r0
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB228_17:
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
	bgt r3, r11, .LBB228_17
	jal r0, .LBB228_19
.LBB228_18:
	add r1, r0, r0
.LBB228_19:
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
.Lfunc_end228:
	.size	pli_locate, .Lfunc_end228-pli_locate
                                        # -- End function
	.globl	pli_read_ignore                 # -- Begin function pli_read_ignore
	.p2align	2
	.type	pli_read_ignore,@function
pli_read_ignore:                        # @pli_read_ignore
# %bb.0:
	addi sp, sp, -20
	stw sp+0, lr
	stw sp+16, r11
	stw sp+12, r12
	stw sp+8, r13
	stw sp+4, r14
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r5
	ldw r1, r3+80
	andi r6, r1, 20
	beq r6, r0, .LBB229_5
.LBB229_1:
	andi r1, r1, 64
	bne r1, r0, .LBB229_8
.LBB229_2:
	lui r7, %hi(.L.str.124)
	addi r7, r7, %lo(.L.str.124)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB229_14
.LBB229_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB229_4:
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
	bgt r1, r11, .LBB229_4
	jal r0, .LBB229_14
.LBB229_5:
	lui r7, %hi(.L.str.112)
	addi r7, r7, %lo(.L.str.112)
	addi r3, r0, 8
	addi r4, r0, 1001
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB229_14
.LBB229_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB229_7:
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
	bgt r1, r11, .LBB229_7
	jal r0, .LBB229_14
.LBB229_8:
	ldw r1, r3+196
	beq r1, r0, .LBB229_10
.LBB229_9:
	add r11, r3, r0
	add r3, r1, r0
	add r12, r5, r0
	add r13, r4, r0
	jal r31, free
	add r4, r13, r0
	add r3, r11, r0
	add r5, r12, r0
	stw r11+196, r0
.LBB229_10:
	addi r1, r0, 1
	blt r4, r1, .LBB229_14
.LBB229_11:
	ldw r6, r3+184
	ldw r6, r6+4
	ldw r7, r3+188
	addi r7, r7, 1
	addi r4, r4, 1
.LBB229_12:
	bge r7, r6, .LBB229_15
.LBB229_13:
	stw r3+188, r7
	addi r7, r7, 1
	addi r4, r4, -1
	bgt r4, r1, .LBB229_12
.LBB229_14:
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jalr r0, r31, 0
.LBB229_15:
	stw r3+188, r6
	addi r1, r0, 70
	add r4, r0, r0
	add r6, r5, r0
	add r5, r1, r0
	add r7, r0, r0
	ldw r14, sp+4
	ldw r13, sp+8
	ldw r12, sp+12
	ldw r11, sp+16
	ldw lr, sp+0
	addi sp, sp, 20
	jal r0, raise_io
.Lfunc_end229:
	.size	pli_read_ignore, .Lfunc_end229-pli_read_ignore
                                        # -- End function
	.globl	pli_rewrite                     # -- Begin function pli_rewrite
	.p2align	2
	.type	pli_rewrite,@function
pli_rewrite:                            # @pli_rewrite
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
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r10
	ldbu r1, r3+80
	andi r1, r1, 16
	bne r1, r0, .LBB230_4
.LBB230_1:
	lui r7, %hi(.L.str.125)
	addi r7, r7, %lo(.L.str.125)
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
	ble r1, r11, .LBB230_29
.LBB230_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB230_3:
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
	bgt r1, r11, .LBB230_3
	jal r0, .LBB230_29
.LBB230_4:
	add r11, r5, r0
	beq r9, r0, .LBB230_17
.LBB230_5:
	ldw r1, r3+184
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB230_16
.LBB230_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB230_7:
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
	blt r15, r9, .LBB230_20
.LBB230_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB230_9:
	add r18, r12, r0
	blt r17, r14, .LBB230_12
.LBB230_10:
	add r19, r12, r0
	blt r17, r8, .LBB230_13
.LBB230_11:
	beq r18, r19, .LBB230_14
	jal r0, .LBB230_15
.LBB230_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB230_11
.LBB230_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB230_15
.LBB230_14:
	addi r17, r17, 1
	bne r15, r17, .LBB230_9
	jal r0, .LBB230_20
.LBB230_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB230_7
.LBB230_16:
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	lui r7, %hi(.L.str.114)
	addi r7, r7, %lo(.L.str.114)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r10, r0
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB230_29
.LBB230_17:
	ldw r5, r3+188
	blt r5, r0, .LBB230_23
.LBB230_18:
	ldw r1, r3+184
	ldw r7, r1+4
	bge r5, r7, .LBB230_23
.LBB230_19:
	ldw r1, r1+0
.LBB230_20:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB230_26
.LBB230_21:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB230_30
.LBB230_22:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB230_28
.LBB230_23:
	lui r7, %hi(.L.str.126)
	addi r7, r7, %lo(.L.str.126)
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
	ble r1, r11, .LBB230_29
.LBB230_24:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB230_25:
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
	bgt r1, r11, .LBB230_25
	jal r0, .LBB230_29
.LBB230_26:
	ldw r4, r3+196
	beq r4, r0, .LBB230_28
.LBB230_27:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB230_28:
	addi r1, r0, 1
	stw r3+192, r1
.LBB230_29:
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
.LBB230_30:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.92)
	addi r4, r4, %lo(.L.str.92)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end230:
	.size	pli_rewrite, .Lfunc_end230-pli_rewrite
                                        # -- End function
	.globl	pli_delete                      # -- Begin function pli_delete
	.p2align	2
	.type	pli_delete,@function
pli_delete:                             # @pli_delete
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
	lui r1, %hi(io_line)
	stw r1+%lo(io_line), r7
	ldbu r1, r3+80
	andi r1, r1, 16
	bne r1, r0, .LBB231_4
.LBB231_1:
	lui r1, %hi(.L.str.127)
	addi r1, r1, %lo(.L.str.127)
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
	ble r1, r11, .LBB231_27
.LBB231_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB231_3:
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
	bgt r1, r11, .LBB231_3
	jal r0, .LBB231_27
.LBB231_4:
	ldw r11, r3+184
	beq r6, r0, .LBB231_18
.LBB231_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB231_16
.LBB231_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB231_7:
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
	blt r14, r6, .LBB231_17
.LBB231_8:
	add r15, r0, r0
.LBB231_9:
	add r16, r10, r0
	bge r15, r13, .LBB231_12
.LBB231_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB231_13
.LBB231_11:
	beq r16, r17, .LBB231_14
	jal r0, .LBB231_15
.LBB231_12:
	add r17, r10, r0
	bge r15, r5, .LBB231_11
.LBB231_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB231_15
.LBB231_14:
	addi r15, r15, 1
	bne r14, r15, .LBB231_9
	jal r0, .LBB231_17
.LBB231_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB231_7
.LBB231_16:
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	lui r1, %hi(.L.str.114)
	addi r1, r1, %lo(.L.str.114)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r7, r0
	add r7, r1, r0
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB231_27
.LBB231_17:
	add r13, r3, r0
	jal r0, .LBB231_21
.LBB231_18:
	ldw r12, r3+188
	blt r12, r0, .LBB231_24
.LBB231_19:
	ldw r1, r11+4
	bge r12, r1, .LBB231_24
.LBB231_20:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB231_21:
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
	blt r1, r12, .LBB231_23
.LBB231_22:
	addi r1, r1, -1
	stw r13+188, r1
.LBB231_23:
	addi r1, r0, 1
	stw r13+192, r1
	jal r0, .LBB231_27
.LBB231_24:
	lui r1, %hi(.L.str.128)
	addi r1, r1, %lo(.L.str.128)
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
	ble r1, r11, .LBB231_27
.LBB231_25:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB231_26:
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
	bgt r1, r11, .LBB231_26
.LBB231_27:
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
.Lfunc_end231:
	.size	pli_delete, .Lfunc_end231-pli_delete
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
	blt r5, r4, .LBB232_6
.LBB232_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB232_2:
	ldw r7, r4+-40
	beq r7, r6, .LBB232_4
.LBB232_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB232_2
	jal r0, .LBB232_6
.LBB232_4:
	ldw r5, r4+0
	beq r5, r0, .LBB232_6
.LBB232_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB232_7
.LBB232_6:
	add r4, r0, r0
.LBB232_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end232:
	.size	pli_onkey, .Lfunc_end232-pli_onkey
                                        # -- End function
	.p2align	2                               # -- Begin function open_dataset
	.type	open_dataset,@function
open_dataset:                           # @open_dataset
# %bb.0:
	addi sp, sp, -80
	stw sp+0, lr
	stw sp+76, r11
	stw sp+72, r12
	stw sp+68, r13
	add r11, r4, r0
	add r12, r3, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB233_3
.LBB233_1:
	lui r4, %hi(.L.str.161)
	addi r4, r4, %lo(.L.str.161)
	addi r13, sp, 4
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB233_3
.LBB233_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB233_4
.LBB233_3:
	add r3, r12, r0
.LBB233_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB233_6
.LBB233_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	lui r5, %hi(.L.str.55)
	addi r5, r5, %lo(.L.str.55)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB233_7
.LBB233_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.130)
	addi r5, r5, %lo(.L.str.130)
	lui r6, %hi(.L.str.106)
	addi r6, r6, %lo(.L.str.106)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.102)
	addi r5, r5, %lo(.L.str.102)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB233_7:
	jal r31, fopen
	ldw r13, sp+68
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end233:
	.size	open_dataset, .Lfunc_end233-open_dataset
                                        # -- End function
	.p2align	2                               # -- Begin function card_load
	.type	card_load,@function
card_load:                              # @card_load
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
	add r12, r3, r0
	ldw r13, r3+84
	addi r14, r0, 128
	add r3, r14, r0
	jal r31, malloc
	beq r1, r0, .LBB234_18
.LBB234_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB234_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB234_17
.LBB234_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB234_6
.LBB234_4:
	add r17, r15, r0
.LBB234_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB234_6:
	beq r16, r18, .LBB234_10
.LBB234_7:
	beq r16, r23, .LBB234_10
.LBB234_8:
	addi r25, r24, 1
	blt r25, r14, .LBB234_4
.LBB234_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB234_5
	jal r0, .LBB234_16
.LBB234_10:
	beq r24, r0, .LBB234_12
.LBB234_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB234_13
	jal r0, .LBB234_15
.LBB234_12:
	add r8, r0, r0
.LBB234_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB234_13
.LBB234_14:
	add r8, r20, r0
.LBB234_15:
	ldw r3, r12+184
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB234_2
	jal r0, .LBB234_17
.LBB234_16:
	add r11, r0, r0
.LBB234_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB234_19
.LBB234_18:
	add r11, r0, r0
.LBB234_19:
	add r1, r11, r0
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
.Lfunc_end234:
	.size	card_load, .Lfunc_end234-card_load
                                        # -- End function
	.p2align	2                               # -- Begin function rec_load
	.type	rec_load,@function
rec_load:                               # @rec_load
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
	add r12, r3, r0
	ldw r13, r3+84
	ldw r1, r3+80
	andi r19, r1, 256
	addi r11, r0, 1
	addi r20, r0, -1
.LBB235_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB235_7
.LBB235_2:
	beq r16, r20, .LBB235_21
.LBB235_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_21
.LBB235_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_21
.LBB235_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_21
.LBB235_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB235_15
.LBB235_7:
	beq r16, r20, .LBB235_21
.LBB235_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_21
.LBB235_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB235_18
.LBB235_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB235_18
.LBB235_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_18
.LBB235_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_18
.LBB235_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_18
.LBB235_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB235_18
.LBB235_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB235_19
.LBB235_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB235_19
.LBB235_17:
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
	jal r0, .LBB235_1
.LBB235_18:
	add r16, r14, r0
	jal r0, .LBB235_20
.LBB235_19:
	add r3, r14, r0
	jal r31, free
.LBB235_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB235_21:
	add r1, r11, r0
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
.Lfunc_end235:
	.size	rec_load, .Lfunc_end235-rec_load
                                        # -- End function
	.p2align	2                               # -- Begin function rec_add
	.type	rec_add,@function
rec_add:                                # @rec_add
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
	add r12, r8, r0
	add r13, r7, r0
	add r14, r6, r0
	add r15, r5, r0
	add r16, r4, r0
	add r11, r3, r0
	ldw r5, r3+4
	ldw r3, r3+8
	ldw r1, r11+0
	bne r5, r3, .LBB236_3
.LBB236_1:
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
	beq r1, r0, .LBB236_8
.LBB236_2:
	ldw r5, r11+4
.LBB236_3:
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
	beq r15, r0, .LBB236_6
.LBB236_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB236_8
.LBB236_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB236_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB236_8
.LBB236_7:
	add r3, r1, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memcpy
	ldw r1, r11+4
	addi r1, r1, 1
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
.LBB236_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.129)
	addi r4, r4, %lo(.L.str.129)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end236:
	.size	rec_add, .Lfunc_end236-rec_add
                                        # -- End function
	.p2align	2                               # -- Begin function mag_divmod
	.type	mag_divmod,@function
mag_divmod:                             # @mag_divmod
# %bb.0:
	addi sp, sp, -248
	stw sp+0, lr
	stw sp+244, r11
	stw sp+240, r12
	stw sp+236, r13
	stw sp+232, r14
	stw sp+228, r15
	stw sp+224, r16
	stw sp+220, r17
	stw sp+216, r18
	stw sp+212, r19
	stw sp+208, r20
	stw sp+204, r21
	stw sp+200, r22
	stw sp+196, r23
	stw sp+192, r24
	stw sp+188, r25
	add r11, r4, r0
	add r12, r3, r0
	stw sp+100, r0
	stw sp+96, r0
	stw sp+104, r0
	ldw r14, r5+4
	stw r3+4, r14
	stw r3+0, r0
	stw r3+8, r0
	addi r15, r0, 1
	addi r1, sp, 96
	blt r14, r15, .LBB237_38
.LBB237_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 4
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB237_3
.LBB237_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB237_34
.LBB237_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB237_6
.LBB237_4:
	add r4, r1, r0
	addi r1, sp, 96
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB237_4
.LBB237_5:
	ldw r1, sp+100
	jal r0, .LBB237_7
.LBB237_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB237_15
.LBB237_7:
	ldbu r3, r3+0
	stb sp+108, r3
	addi r3, r1, 1
	stw sp+100, r3
	blt r1, r0, .LBB237_12
.LBB237_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB237_11
.LBB237_9:
	stw sp+100, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB237_8
.LBB237_10:
	addi r1, r3, 1
	jal r0, .LBB237_14
.LBB237_11:
	addi r1, r1, 1
	jal r0, .LBB237_15
.LBB237_12:
	add r1, r3, r0
	bne r3, r0, .LBB237_15
.LBB237_13:
	add r1, r0, r0
.LBB237_14:
	stw sp+96, r0
.LBB237_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB237_18
.LBB237_16:
	stw sp+4, r0
.LBB237_17:
	addi r3, sp, 96
	addi r4, sp, 4
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+104, r0
	addi r25, r25, 1
	ldw r1, sp+100
.LBB237_18:
	bne r1, r23, .LBB237_22
.LBB237_19:
	add r3, r24, r0
	blt r23, r15, .LBB237_24
.LBB237_20:
	addi r4, sp, 96
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB237_23
.LBB237_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB237_20
	jal r0, .LBB237_24
.LBB237_22:
	bge r1, r23, .LBB237_24
	jal r0, .LBB237_2
.LBB237_23:
	bltu r4, r5, .LBB237_2
.LBB237_24:
	blt r1, r15, .LBB237_33
.LBB237_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB237_28
.LBB237_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB237_27:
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
	beq r1, r3, .LBB237_30
.LBB237_28:
	blt r3, r23, .LBB237_26
.LBB237_29:
	add r5, r0, r0
	jal r0, .LBB237_27
.LBB237_30:
	stw sp+8, r1
.LBB237_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB237_17
.LBB237_32:
	addi r1, r3, -1
	stw sp+8, r1
	bgtu r3, r15, .LBB237_31
	jal r0, .LBB237_16
.LBB237_33:
	stw sp+8, r1
	bne r1, r0, .LBB237_17
	jal r0, .LBB237_16
.LBB237_34:
	ldw r14, r12+4
	blt r14, r15, .LBB237_38
.LBB237_35:
	addi r1, r12, 11
.LBB237_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB237_40
.LBB237_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB237_36
	jal r0, .LBB237_39
.LBB237_38:
	bne r14, r0, .LBB237_40
.LBB237_39:
	stw r12+0, r0
.LBB237_40:
	addi r4, sp, 96
	addi r5, r0, 92
	add r3, r11, r0
	jal r31, memcpy
	ldw r25, sp+188
	ldw r24, sp+192
	ldw r23, sp+196
	ldw r22, sp+200
	ldw r21, sp+204
	ldw r20, sp+208
	ldw r19, sp+212
	ldw r18, sp+216
	ldw r17, sp+220
	ldw r16, sp+224
	ldw r15, sp+228
	ldw r14, sp+232
	ldw r13, sp+236
	ldw r12, sp+240
	ldw r11, sp+244
	ldw lr, sp+0
	addi sp, sp, 248
	jalr r0, r31, 0
.Lfunc_end237:
	.size	mag_divmod, .Lfunc_end237-mag_divmod
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function num_parse
	.type	.LCPI238_0,@object
.LCPI238_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI238_0, 8
	.type	.LCPI238_1,@object
.LCPI238_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI238_1, 8
	.text
	.p2align	2
	.type	num_parse,@function
num_parse:                              # @num_parse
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
	stw r7+0, r0
	stw r5+4, r0
	stw r5+8, r0
	stw r5+0, r0
	addi lr, r0, 1
	blt r4, lr, .LBB238_4
.LBB238_1:
	addi r1, r0, 32
	add r11, r0, r0
.LBB238_2:
	add r8, r3, r11
	ldbu r8, r8+0
	bne r8, r1, .LBB238_5
.LBB238_3:
	addi r11, r11, 1
	bne r4, r11, .LBB238_2
	jal r0, .LBB238_6
.LBB238_4:
	add r11, r0, r0
.LBB238_5:
	bne r11, r4, .LBB238_7
.LBB238_6:
	stw r6+4, r0
	stw r6+0, r0
	addi r1, r0, 1
	jal r0, .LBB238_62
.LBB238_7:
	add r1, r3, r11
	ldbu r1, r1+0
	addi r10, r0, 45
	beq r1, r10, .LBB238_9
.LBB238_8:
	addi r8, r0, 43
	bne r1, r8, .LBB238_10
.LBB238_9:
	seq r8, r1, r10
	addi r11, r11, 1
	blt r11, r4, .LBB238_11
	jal r0, .LBB238_61
.LBB238_10:
	add r8, r0, r0
	bge r11, r4, .LBB238_61
.LBB238_11:
	addi r9, r0, 9
	addi r1, r0, 48
	addi r13, r0, 79
	addi r14, r0, 46
	add r15, r0, r0
	add r12, r0, r0
	add r17, r0, r0
	add r16, r0, r0
	jal r0, .LBB238_16
.LBB238_12:
	addi r18, r12, 1
	addi r16, sp, 4
	add r12, r16, r12
	stb r12+0, r19
	beq r17, r0, .LBB238_20
.LBB238_13:
	addi r15, r15, 1
	stw r5+8, r15
	add r16, lr, r0
	add r17, lr, r0
.LBB238_14:
	add r12, r18, r0
.LBB238_15:
	addi r11, r11, 1
	beq r4, r11, .LBB238_26
.LBB238_16:
	add r18, r3, r11
	ldbu r18, r18+0
	addi r19, r18, -48
	andi r20, r19, 255
	bgtu r20, r9, .LBB238_21
.LBB238_17:
	beq r12, r0, .LBB238_23
.LBB238_18:
	ble r12, r13, .LBB238_12
.LBB238_19:
	add r18, r12, r0
	bne r17, r0, .LBB238_13
.LBB238_20:
	add r16, lr, r0
	add r17, r0, r0
	jal r0, .LBB238_14
.LBB238_21:
	bne r17, r0, .LBB238_27
.LBB238_22:
	andi r18, r18, 255
	add r17, lr, r0
	beq r18, r14, .LBB238_15
	jal r0, .LBB238_27
.LBB238_23:
	bne r17, r0, .LBB238_12
.LBB238_24:
	andi r16, r18, 255
	bne r16, r1, .LBB238_12
.LBB238_25:
	add r16, lr, r0
	add r17, r0, r0
	add r12, r0, r0
	jal r0, .LBB238_15
.LBB238_26:
	add r11, r4, r0
	add lr, r0, r0
.LBB238_27:
	beq r16, r0, .LBB238_61
.LBB238_28:
	addi r1, r0, 1
	blt r12, r1, .LBB238_34
.LBB238_29:
	addi r13, sp, 4
	addi r13, r13, -1
	add r14, r0, r0
.LBB238_30:
	add r15, r13, r12
	ldbu r15, r15+0
	add r16, r5, r14
	stb r16+12, r15
	addi r14, r14, 1
	addi r13, r13, -1
	bne r12, r14, .LBB238_30
.LBB238_31:
	stw r5+4, r12
	stw r5+0, r8
	addi r13, r5, 11
	addi r14, r0, 1
.LBB238_32:
	add r15, r12, r0
	add r12, r13, r12
	ldbu r12, r12+0
	bne r12, r0, .LBB238_36
.LBB238_33:
	addi r12, r15, -1
	stw r5+4, r12
	bgtu r15, r14, .LBB238_32
	jal r0, .LBB238_35
.LBB238_34:
	stw r5+4, r12
	stw r5+0, r8
	bne r12, r0, .LBB238_36
.LBB238_35:
	stw r5+0, r0
.LBB238_36:
	beq lr, r0, .LBB238_56
.LBB238_37:
	add lr, r3, r11
	ldbu lr, lr+0
	ori  lr, lr, 32
	addi r12, r0, 101
	bne lr, r12, .LBB238_56
.LBB238_38:
	addi r12, r11, 1
	addi lr, r0, 1
	bge r12, r4, .LBB238_42
.LBB238_39:
	add r13, r3, r12
	ldbu r13, r13+0
	beq r13, r10, .LBB238_41
.LBB238_40:
	addi r14, r0, 43
	bne r13, r14, .LBB238_42
.LBB238_41:
	seq r10, r13, r10
	sub r10, r0, r10
	ori  lr, r10, 1
	addi r12, r11, 2
.LBB238_42:
	bge r12, r4, .LBB238_44
.LBB238_43:
	add r10, r3, r12
	ldbu r10, r10+0
	addi r10, r10, -48
	andi r10, r10, 255
	bleu r10, r9, .LBB238_45
.LBB238_44:
	add r11, r12, r0
	jal r0, .LBB238_61
.LBB238_45:
	addi r11, r12, 1
	bne r11, r4, .LBB238_47
.LBB238_46:
	mul r9, lr, r10
	add r11, r4, r0
	jal r0, .LBB238_52
.LBB238_47:
	addi r12, r0, 10
.LBB238_48:
	add r13, r3, r11
	ldbu r13, r13+0
	addi r13, r13, -48
	andi r13, r13, 255
	bgtu r13, r9, .LBB238_51
.LBB238_49:
	mul r10, r10, r12
	add r10, r10, r13
	addi r11, r11, 1
	bne r4, r11, .LBB238_48
.LBB238_50:
	add r11, r4, r0
.LBB238_51:
	mul r9, r10, lr
.LBB238_52:
	addi r10, r0, 1
	stw r7+0, r10
	ldw lr, r5+4
	lui r7, %hi(.LCPI238_0)
	addi r7, r7, %lo(.LCPI238_0)
	ldw r17, r7+4
	ldw r16, r7+0
	lui r7, %hi(.LCPI238_1)
	addi r7, r7, %lo(.LCPI238_1)
	add r12, r1, r0
	add r15, r6, r0
	add r13, r3, r0
	add r14, r4, r0
	blt lr, r10, .LBB238_55
.LBB238_53:
	addi r1, r5, 11
	ldw r19, r7+4
	ldw r18, r7+0
.LBB238_54:
	add r3, lr, r0
	addi lr, lr, -1
	fmul.d r16, r16, r18
	add r4, r1, r3
	ldbu r4, r4+0
	fcvt.d.wu r20, r4
	fadd.d r16, r16, r20
	bgtu r3, r10, .LBB238_54
.LBB238_55:
	addi r1, r0, 0
	seq r1, r8, r1
	fneg.d r20, r16
	xor r3, r17, r21
	sub r1, r0, r1
	and r3, r3, r1
	xor r19, r21, r3
	xor r3, r16, r20
	and r1, r3, r1
	xor r18, r20, r1
	ldw r1, r5+8
	sub r1, r9, r1
	fcvt.d.w r8, r1
	ldw r4, r7+4
	ldw r3, r7+0
	add r5, r8, r0
	add r6, r9, r0
	jal r31, pow
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r18, r4
	stw r15+4, r5
	stw r15+0, r4
	add r4, r14, r0
	add r3, r13, r0
	add r1, r12, r0
.LBB238_56:
	bge r11, r4, .LBB238_60
.LBB238_57:
	addi r5, r0, 32
.LBB238_58:
	add r6, r3, r11
	ldbu r6, r6+0
	bne r6, r5, .LBB238_60
.LBB238_59:
	addi r11, r11, 1
	bne r4, r11, .LBB238_58
	jal r0, .LBB238_62
.LBB238_60:
	beq r11, r4, .LBB238_62
.LBB238_61:
	lui r1, %hi(conv_pos)
	stw r1+%lo(conv_pos), r11
	add r1, r0, r0
.LBB238_62:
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
.Lfunc_end238:
	.size	num_parse, .Lfunc_end238-num_parse
                                        # -- End function
	.p2align	2                               # -- Begin function comment
	.type	comment,@function
comment:                                # @comment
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
	blt r1, r3, .LBB239_2
.LBB239_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB239_2:
	addi r1, r0, 15
	blt r16, r1, .LBB239_8
.LBB239_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB239_4:
	ldw r1, r3+0
	beq r1, r0, .LBB239_8
.LBB239_5:
	addi r4, r1, 236
	addi r3, r1, 244
	bgtu r4, r16, .LBB239_4
.LBB239_6:
	bleu r3, r16, .LBB239_4
.LBB239_7:
	sub r4, r16, r4
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 88
	lui r4, %hi(.L.str.153)
	addi r4, r4, %lo(.L.str.153)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB239_13
	jal r0, .LBB239_14
.LBB239_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB239_11
.LBB239_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB239_11
.LBB239_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.157)
	addi r4, r4, %lo(.L.str.157)
	jal r0, .LBB239_12
.LBB239_11:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.156)
	addi r4, r4, %lo(.L.str.156)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.155)
	addi r4, r4, %lo(.L.str.155)
.LBB239_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB239_14
.LBB239_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.154)
	addi r4, r4, %lo(.L.str.154)
	add r5, r11, r0
	jal r31, fprintf
.LBB239_14:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	ldw r17, sp+4
	ldw r16, sp+8
	ldw r15, sp+12
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fputc
.Lfunc_end239:
	.size	comment, .Lfunc_end239-comment
                                        # -- End function
	.p2align	2                               # -- Begin function dec_to_dbl
	.type	dec_to_dbl,@function
dec_to_dbl:                             # @dec_to_dbl
# %bb.0:
	addi sp, sp, -104
	stw sp+0, lr
	stw sp+100, r11
	ldw r1, r3+0
	beq r1, r0, .LBB240_5
.LBB240_1:
	addi r1, r0, 45
	stb sp+4, r1
	addi r5, r0, 1
	ldw r4, r3+4
	beq r4, r0, .LBB240_6
.LBB240_2:
	addi r1, r0, 1
	blt r4, r1, .LBB240_7
.LBB240_3:
	add r1, r5, r4
	addi r6, sp, 4
	or  r5, r6, r5
	addi r6, r3, 11
.LBB240_4:
	addi r7, r4, -1
	add r4, r6, r4
	ldbu r4, r4+0
	addi r4, r4, 48
	stb r5+0, r4
	addi r5, r5, 1
	add r4, r7, r0
	bne r7, r0, .LBB240_4
	jal r0, .LBB240_8
.LBB240_5:
	add r5, r0, r0
	ldw r4, r3+4
	bne r4, r0, .LBB240_2
.LBB240_6:
	addi r1, r5, 1
	addi r4, sp, 4
	or  r4, r4, r5
	addi r5, r0, 48
	stb r4+0, r5
	jal r0, .LBB240_8
.LBB240_7:
	add r1, r5, r0
.LBB240_8:
	addi r11, sp, 4
	add r1, r11, r1
	ldw r3, r3+8
	sub r5, r0, r3
	lui r4, %hi(.L.str.12)
	addi r4, r4, %lo(.L.str.12)
	add r3, r1, r0
	jal r31, sprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	ldw r11, sp+100
	ldw lr, sp+0
	addi sp, sp, 104
	jalr r0, r31, 0
.Lfunc_end240:
	.size	dec_to_dbl, .Lfunc_end240-dec_to_dbl
                                        # -- End function
	.p2align	2                               # -- Begin function pic_edit
	.type	pic_edit,@function
pic_edit:                               # @pic_edit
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
	addi r7, r0, -1
	lui r8, 4
	ble r5, r7, .LBB241_2
.LBB241_1:
	addi r1, r0, 1
	jal r0, .LBB241_3
.LBB241_2:
	addi r1, r8, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r9, r0, 0
	sne r1, r1, r9
.LBB241_3:
	stw sp+32, r1
	addi r9, r8, 1040
	add r9, r3, r9
	ldw r9, r9+0
	beq r9, r0, .LBB241_119
.LBB241_4:
	addi r8, r8, 1024
	add r8, r3, r8
	ldw r12, r8+0
	addi r14, r0, 1
	blt r12, r14, .LBB241_126
.LBB241_5:
	addi r10, r0, 0
	slt r1, r5, r10
	stw sp+24, r1
	sub r9, r0, r1
	andi lr, r9, 8
	addi r1, lr, 32
	stw sp+20, r1
	andi lr, r9, 13
	addi r1, lr, 32
	stw sp+28, r1
	andi lr, r9, 11
	xori r1, lr, 43
	stw sp+16, r1
	andi lr, r9, 6
	xori r1, lr, 43
	stw sp+12, r1
	lui lr, %hi(.L.str.185)
	addi lr, lr, %lo(.L.str.185)
	lui r11, %hi(.L.str.186)
	addi r11, r11, %lo(.L.str.186)
	xor r11, r11, lr
	and r11, r11, r9
	xor r1, lr, r11
	andi r9, r9, 9
	addi r9, r9, 32
	stw sp+8, r9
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
	jal r0, .LBB241_9
.LBB241_6:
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
.LBB241_7:
	addi r23, r23, 1
.LBB241_8:
	ldw r12, r8+0
	addi r21, r21, -1
	addi r17, r17, 136
	addi r18, r18, 136
	bge r25, r12, .LBB241_126
.LBB241_9:
	add fp, r25, r0
	mul lr, r25, r19
	add r28, r3, lr
	ldbu r27, r28+0
	addi r11, r27, -36
	addi r25, r25, 1
	bgtu r11, r20, .LBB241_69
.LBB241_10:
	slli r13, r11, 2
	lui lr, %hi(.LJTI241_0)
	addi lr, lr, %lo(.LJTI241_0)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB241_11:
	add r26, r3, r0
	add r16, r12, r0
	add lr, r0, r0
.LBB241_12:
	ldbu r15, r26+0
	seq r15, r15, r27
	add lr, lr, r15
	addi r16, r16, -1
	addi r26, r26, 136
	bne r16, r0, .LBB241_12
.LBB241_13:
	addi r26, r0, 1
	bne lr, r26, .LBB241_22
.LBB241_14:
	addi r11, r0, 36
	addi lr, r0, 44
	bgt r27, lr, .LBB241_29
.LBB241_15:
	addi lr, r0, 40
	beq r27, lr, .LBB241_32
.LBB241_16:
	addi r12, r0, 43
	add lr, r11, r0
	bne r27, r12, .LBB241_33
.LBB241_17:
	ldw lr, sp+16
	jal r0, .LBB241_33
.LBB241_18:
	beq r9, r0, .LBB241_38
.LBB241_19:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB241_38
.LBB241_20:
	slli r9, r9, 2
	lui lr, %hi(.LJTI241_5)
	addi lr, lr, %lo(.LJTI241_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB241_21:
	ldw r9, sp+20
	jal r0, .LBB241_37
.LBB241_22:
	addi lr, r0, 47
	bgtu r11, lr, .LBB241_69
.LBB241_23:
	lui lr, %hi(.LJTI241_1)
	addi lr, lr, %lo(.LJTI241_1)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB241_24:
	add lr, fp, r0
	add r16, r3, r0
	beq fp, r0, .LBB241_27
.LBB241_25:
	ldbu r15, r16+0
	beq r15, r27, .LBB241_55
.LBB241_26:
	addi r16, r16, 136
	addi lr, lr, -1
	bne lr, r0, .LBB241_25
.LBB241_27:
	addi r9, r23, 1
	add lr, r6, r23
	addi r11, r0, 32
	stb lr+0, r11
	add r23, r9, r0
	add r9, r26, r0
	add r24, r27, r0
	jal r0, .LBB241_8
.LBB241_28:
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
	jal r0, .LBB241_111
.LBB241_29:
	addi r12, r0, 45
	ldw lr, sp+28
	beq r27, r12, .LBB241_33
.LBB241_30:
	addi r12, r0, 83
	add lr, r11, r0
	bne r27, r12, .LBB241_33
.LBB241_31:
	ldw lr, sp+12
	jal r0, .LBB241_33
.LBB241_32:
	ldw lr, sp+20
.LBB241_33:
	addi r11, r23, 1
	add r12, r6, r23
	stb r12+0, lr
	add r23, r11, r0
	jal r0, .LBB241_8
.LBB241_34:
	ldw r9, sp+16
	jal r0, .LBB241_37
.LBB241_35:
	ldw r9, sp+12
	jal r0, .LBB241_37
.LBB241_36:
	ldw r9, sp+28
.LBB241_37:
	add lr, r6, r23
	stb lr+-1, r9
.LBB241_38:
	add r9, r4, r22
	ldb r13, r9+0
	add r11, r6, r23
	stb r11+0, r13
	addi r23, r23, 1
	addi r22, r22, 1
	addi r9, r27, -73
	addi lr, r0, 16
	bgtu r9, lr, .LBB241_47
.LBB241_39:
	slli r9, r9, 2
	lui lr, %hi(.LJTI241_6)
	addi lr, lr, %lo(.LJTI241_6)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r0, r0
	jalr r0, lr, 0
.LBB241_40:
	addi r9, r0, 84
	bne r27, r9, .LBB241_42
.LBB241_41:
	add r9, r1, r13
	ldbu r13, r9+-48
	jal r0, .LBB241_44
.LBB241_42:
	addi r9, r0, -1
	sgt r9, r5, r9
	addi lr, r0, 73
	seq lr, r27, lr
	and r9, r9, lr
	bne r9, r0, .LBB241_41
.LBB241_43:
	addi r9, r0, 82
	seq r9, r27, r9
	ldw lr, sp+24
	and r9, lr, r9
	bne r9, r0, .LBB241_41
.LBB241_44:
	stb r11+0, r13
	add r9, r0, r0
	jal r0, .LBB241_8
.LBB241_45:
	addi r9, r0, 48
	bne r13, r9, .LBB241_47
.LBB241_46:
	addi r9, r0, 32
	stb r11+0, r9
.LBB241_47:
	add r9, r0, r0
	jal r0, .LBB241_8
.LBB241_48:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB241_38
.LBB241_49:
	add r9, r6, r23
	add lr, r0, r0
.LBB241_50:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB241_50
.LBB241_51:
	blt r12, r14, .LBB241_38
.LBB241_52:
	addi lr, r11, 1
	add r12, r0, r0
.LBB241_53:
	add r13, lr, r12
	ldbu r13, r13+0
	add r16, r9, r12
	stb r16+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB241_53
.LBB241_54:
	add r23, r23, r12
	jal r0, .LBB241_38
.LBB241_55:
	addi lr, r0, 50
	bgtu r11, lr, .LBB241_69
.LBB241_56:
	lui lr, %hi(.LJTI241_2)
	addi lr, lr, %lo(.LJTI241_2)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB241_57:
	add r16, r4, r22
	ldbu r11, r16+0
	beq r9, r0, .LBB241_109
.LBB241_58:
	andi r9, r11, 255
	addi lr, r0, 48
	bne r9, lr, .LBB241_85
.LBB241_59:
	addi r9, r0, 1
	addi r11, r0, 32
	jal r0, .LBB241_110
.LBB241_60:
	bge r25, r12, .LBB241_76
.LBB241_61:
	add r11, r12, r21
	add r16, r17, r0
	add r13, r0, r0
.LBB241_62:
	ldbu lr, r16+0
	addi r12, r0, 62
	seq lr, lr, r12
	sub lr, r0, lr
	xori r12, r13, 1
	and lr, r12, lr
	xor r13, r13, lr
	addi r11, r11, -1
	addi r16, r16, 136
	bne r11, r0, .LBB241_62
.LBB241_63:
	beq r13, r0, .LBB241_76
.LBB241_64:
	ldw r7, r28+132
	addi r24, r0, 60
	blt r7, r14, .LBB241_68
.LBB241_65:
	add r7, r6, r23
	add r9, r0, r0
.LBB241_66:
	add lr, r7, r9
	addi r11, r0, 32
	stb lr+0, r11
	addi r9, r9, 1
	ldw lr, r28+132
	blt r9, lr, .LBB241_66
.LBB241_67:
	add r23, r23, r9
.LBB241_68:
	add r9, r14, r0
	add r7, fp, r0
	jal r0, .LBB241_8
.LBB241_69:
	addi lr, r27, -67
	andi lr, lr, 255
	addi r11, r0, 1
	bgtu lr, r11, .LBB241_82
.LBB241_70:
	add lr, r6, r23
	blt r5, r11, .LBB241_88
.LBB241_71:
	addi r11, r0, 32
	stb lr+0, r11
	jal r0, .LBB241_91
.LBB241_72:
	beq r9, r0, .LBB241_96
.LBB241_73:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB241_96
.LBB241_74:
	slli r9, r9, 2
	lui lr, %hi(.LJTI241_3)
	addi lr, lr, %lo(.LJTI241_3)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB241_75:
	ldw r9, sp+20
	jal r0, .LBB241_95
.LBB241_76:
	ldw lr, r28+132
	blt lr, r14, .LBB241_8
.LBB241_77:
	add r11, r6, r23
	add r13, r0, r0
	jal r0, .LBB241_80
.LBB241_78:
	add lr, r18, r13
	ldbu lr, lr+0
.LBB241_79:
	add r12, r11, r13
	stb r12+0, lr
	addi r13, r13, 1
	ldw lr, r28+132
	bge r13, lr, .LBB241_84
.LBB241_80:
	beq r9, r0, .LBB241_78
.LBB241_81:
	addi lr, r0, 32
	jal r0, .LBB241_79
.LBB241_82:
	addi lr, r0, 41
	bne r27, lr, .LBB241_8
.LBB241_83:
	addi lr, r23, 1
	add r11, r6, r23
	ldw r12, sp+8
	stb r11+0, r12
	add r23, lr, r0
	jal r0, .LBB241_8
.LBB241_84:
	add r23, r23, r13
	jal r0, .LBB241_8
.LBB241_85:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB241_108
.LBB241_86:
	slli r9, r9, 2
	lui lr, %hi(.LJTI241_4)
	addi lr, lr, %lo(.LJTI241_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB241_87:
	ldw r9, sp+20
	jal r0, .LBB241_107
.LBB241_88:
	addi r11, r0, 67
	bne r27, r11, .LBB241_90
.LBB241_89:
	stb lr+0, r11
	addi r11, r0, 82
	jal r0, .LBB241_91
.LBB241_90:
	addi r11, r0, 68
	stb lr+0, r11
	addi r11, r0, 66
.LBB241_91:
	stb lr+1, r11
	addi r23, r23, 2
	jal r0, .LBB241_8
.LBB241_92:
	ldw r9, sp+16
	jal r0, .LBB241_95
.LBB241_93:
	ldw r9, sp+12
	jal r0, .LBB241_95
.LBB241_94:
	ldw r9, sp+28
.LBB241_95:
	add lr, r6, r23
	stb lr+-1, r9
.LBB241_96:
	andi r9, r24, 255
	sgtu lr, r9, r14
	sub lr, r0, lr
	xori r9, r9, 1
	and r9, r9, lr
	xori r24, r9, 1
	add r9, r0, r0
	jal r0, .LBB241_8
.LBB241_97:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB241_96
.LBB241_98:
	add r9, r6, r23
	add lr, r0, r0
.LBB241_99:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB241_99
.LBB241_100:
	blt r12, r14, .LBB241_96
.LBB241_101:
	addi lr, r11, 1
	add r12, r0, r0
.LBB241_102:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB241_102
.LBB241_103:
	add r23, r23, r12
	jal r0, .LBB241_96
.LBB241_104:
	ldw r9, sp+16
	jal r0, .LBB241_107
.LBB241_105:
	ldw r9, sp+12
	jal r0, .LBB241_107
.LBB241_106:
	ldw r9, sp+28
.LBB241_107:
	add lr, r6, r23
	stb lr+-1, r9
.LBB241_108:
	ldbu r11, r16+0
.LBB241_109:
	add r9, r0, r0
.LBB241_110:
	add lr, r6, r23
	stb lr+0, r11
.LBB241_111:
	addi r22, r22, 1
	jal r0, .LBB241_7
.LBB241_112:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	addi r13, r0, 1
	blt r9, r13, .LBB241_108
.LBB241_113:
	add r9, r6, r23
	add lr, r0, r0
.LBB241_114:
	add r12, r9, lr
	addi r15, r0, 32
	stb r12+0, r15
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB241_114
.LBB241_115:
	blt r12, r13, .LBB241_108
.LBB241_116:
	addi lr, r11, 1
	add r12, r0, r0
.LBB241_117:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB241_117
.LBB241_118:
	add r23, r23, r12
	jal r0, .LBB241_108
.LBB241_119:
	addi r9, r8, 1028
	add r9, r3, r9
	ldw r10, r9+0
	addi r9, r0, 1
	blt r10, r9, .LBB241_123
.LBB241_120:
	addi lr, r0, 48
	add r12, r4, r0
	add r11, r9, r0
.LBB241_121:
	ldbu r13, r12+0
	seq r13, r13, lr
	sub r13, r0, r13
	and r11, r11, r13
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r0, .LBB241_121
.LBB241_122:
	beq r11, r0, .LBB241_4
.LBB241_123:
	addi r4, r8, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r9, .LBB241_126
.LBB241_124:
	addi r5, r8, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB241_125:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB241_125
.LBB241_126:
	ldw r1, sp+32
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
.Lfunc_end241:
	.size	pic_edit, .Lfunc_end241-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI241_0,@object
.LJTI241_0:
	.word	.LBB241_11
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_11
	.word	.LBB241_69
	.word	.LBB241_28
	.word	.LBB241_11
	.word	.LBB241_6
	.word	.LBB241_11
	.word	.LBB241_6
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_18
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_60
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_18
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_18
	.word	.LBB241_11
	.word	.LBB241_18
	.word	.LBB241_69
	.word	.LBB241_72
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_18
	.word	.LBB241_28
	.size	.LJTI241_0, 220
	.type	.LJTI241_1,@object
.LJTI241_1:
	.word	.LBB241_24
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_24
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_24
	.word	.LBB241_6
	.word	.LBB241_24
	.word	.LBB241_6
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_60
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_24
	.size	.LJTI241_1, 192
	.type	.LJTI241_2,@object
.LJTI241_2:
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_6
	.word	.LBB241_57
	.word	.LBB241_6
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_60
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_6
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_57
	.word	.LBB241_69
	.word	.LBB241_69
	.word	.LBB241_72
	.size	.LJTI241_2, 204
	.type	.LJTI241_3,@object
.LJTI241_3:
	.word	.LBB241_95
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_75
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_92
	.word	.LBB241_96
	.word	.LBB241_94
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_97
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_96
	.word	.LBB241_93
	.size	.LJTI241_3, 192
	.type	.LJTI241_4,@object
.LJTI241_4:
	.word	.LBB241_107
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_87
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_104
	.word	.LBB241_108
	.word	.LBB241_106
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_112
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_108
	.word	.LBB241_105
	.size	.LJTI241_4, 192
	.type	.LJTI241_5,@object
.LJTI241_5:
	.word	.LBB241_37
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_21
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_34
	.word	.LBB241_38
	.word	.LBB241_36
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_48
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_38
	.word	.LBB241_35
	.size	.LJTI241_5, 192
	.type	.LJTI241_6,@object
.LJTI241_6:
	.word	.LBB241_40
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_40
	.word	.LBB241_8
	.word	.LBB241_40
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_8
	.word	.LBB241_45
	.size	.LJTI241_6, 68
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function sort_kw
	.type	sort_kw,@function
sort_kw:                                # @sort_kw
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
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
	bne r3, r0, .LBB242_2
.LBB242_1:
	ldw r1, r11+0
	add r1, r1, r12
	stw r11+0, r1
	addi r1, r0, 1
.LBB242_2:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end242:
	.size	sort_kw, .Lfunc_end242-sort_kw
                                        # -- End function
	.p2align	2                               # -- Begin function sort_fmt
	.type	sort_fmt,@function
sort_fmt:                               # @sort_fmt
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+12, r11
	stw sp+8, r12
	stw sp+4, r13
	add r12, r4, r0
	add r11, r3, r0
	ldw r3, r3+0
	lui r13, %hi(.L.str.220)
	addi r13, r13, %lo(.L.str.220)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB243_6
.LBB243_1:
	ldw r3, r11+0
	lui r13, %hi(.L.str.202)
	addi r13, r13, %lo(.L.str.202)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB243_6
.LBB243_2:
	ldw r3, r11+0
	lui r13, %hi(.L.str.221)
	addi r13, r13, %lo(.L.str.221)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB243_6
.LBB243_3:
	ldw r3, r11+0
	lui r13, %hi(.L.str.222)
	addi r13, r13, %lo(.L.str.222)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB243_6
.LBB243_4:
	ldw r3, r11+0
	lui r13, %hi(.L.str.223)
	addi r13, r13, %lo(.L.str.223)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB243_6
.LBB243_5:
	ldw r3, r11+0
	lui r13, %hi(.L.str.224)
	addi r13, r13, %lo(.L.str.224)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	add r3, r1, r0
	add r1, r0, r0
	bne r3, r0, .LBB243_7
.LBB243_6:
	ldbu r1, r13+0
	stb r12+0, r1
	ldbu r1, r13+1
	stb r12+1, r1
	stb r12+2, r0
	ldw r1, r11+0
	addi r1, r1, 2
	stw r11+0, r1
	addi r1, r0, 1
.LBB243_7:
	ldw r13, sp+4
	ldw r12, sp+8
	ldw r11, sp+12
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end243:
	.size	sort_fmt, .Lfunc_end243-sort_fmt
                                        # -- End function
	.p2align	2                               # -- Begin function sort_dec
	.type	sort_dec,@function
sort_dec:                               # @sort_dec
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
	add r11, r8, r0
	beq r7, r0, .LBB244_10
.LBB244_1:
	addi r1, r0, 1
	blt r6, r1, .LBB244_19
.LBB244_2:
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
	jal r0, .LBB244_4
.LBB244_3:
	seq r13, r12, r8
	seq r12, r12, r9
	or  r13, r13, r12
	add r14, lr, r0
	addi r10, r10, 1
	beq r6, r10, .LBB244_32
.LBB244_4:
	add lr, r5, r10
	addi r12, lr, -4
	xor lr, lr, r12
	and lr, lr, r7
	xor lr, r12, lr
	blt lr, r0, .LBB244_7
.LBB244_5:
	ldw r12, r3+1084
	add r12, r12, r4
	ldw r12, r12+0
	bge lr, r12, .LBB244_7
.LBB244_6:
	ldw r12, r3+1080
	add r12, r12, r4
	ldw r12, r12+0
	add lr, r12, lr
	ldbu r12, lr+0
	jal r0, .LBB244_8
.LBB244_7:
	add r12, r0, r0
.LBB244_8:
	srli r15, r12, 4
	addi lr, r14, 1
	addi r16, sp, 4
	add r16, r16, r14
	stb r16+0, r15
	andi r12, r12, 15
	bge r10, r1, .LBB244_3
.LBB244_9:
	addi r14, r14, 2
	addi r15, sp, 4
	add lr, r15, lr
	stb lr+0, r12
	addi r10, r10, 1
	bne r6, r10, .LBB244_4
	jal r0, .LBB244_32
.LBB244_10:
	addi r7, r0, 1
	blt r6, r7, .LBB244_19
.LBB244_11:
	ldw r9, r3+1052
	addi r6, r6, -1
	beq r6, r0, .LBB244_20
.LBB244_12:
	addi r1, r0, 0
	seq r1, r9, r1
	sub r10, r0, r1
	slli lr, r4, 2
	addi r12, r0, 9
	addi r14, r0, 45
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
	jal r0, .LBB244_15
.LBB244_13:
	andi r15, r16, 255
	seq r15, r15, r14
	sub r15, r0, r15
	xori r16, r13, 1
	and r15, r16, r15
	xor r13, r13, r15
.LBB244_14:
	addi r8, r8, 1
	beq r6, r8, .LBB244_21
.LBB244_15:
	add r15, r5, r8
	addi r16, r15, -4
	xor r15, r15, r16
	and r15, r15, r10
	xor r15, r16, r15
	blt r15, r0, .LBB244_14
.LBB244_16:
	ldw r16, r3+1084
	add r16, r16, lr
	ldw r16, r16+0
	bge r15, r16, .LBB244_14
.LBB244_17:
	ldw r16, r3+1080
	add r16, r16, lr
	ldw r16, r16+0
	add r15, r16, r15
	ldbu r16, r15+0
	addi r15, r16, -48
	andi r17, r15, 255
	bgtu r17, r12, .LBB244_13
.LBB244_18:
	addi r16, r1, 1
	addi r17, sp, 4
	add r1, r17, r1
	stb r1+0, r15
	add r1, r16, r0
	jal r0, .LBB244_14
.LBB244_19:
	add r14, r0, r0
	add r13, r0, r0
	jal r0, .LBB244_32
.LBB244_20:
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
.LBB244_21:
	addi r10, r0, 0
	seq r9, r9, r10
	add r5, r8, r5
	addi r10, r5, -4
	xor r5, r5, r10
	sub r9, r0, r9
	and r5, r5, r9
	xor r5, r10, r5
	blt r5, r0, .LBB244_31
.LBB244_22:
	ldw r9, r3+1084
	slli r4, r4, 2
	add r9, r9, r4
	ldw r9, r9+0
	bge r5, r9, .LBB244_31
.LBB244_23:
	ldw r3, r3+1080
	add r3, r3, r4
	ldw r3, r3+0
	add r3, r3, r5
	ldbu r4, r3+0
	addi r3, r4, -48
	andi r5, r3, 255
	addi r9, r0, 10
	bgeu r5, r9, .LBB244_25
.LBB244_24:
	addi r14, r1, 1
	addi r4, sp, 4
	add r1, r4, r1
	stb r1+0, r3
	jal r0, .LBB244_32
.LBB244_25:
	addi r3, r0, 45
	bne r4, r3, .LBB244_27
.LBB244_26:
	add r14, r1, r0
	add r13, r7, r0
	jal r0, .LBB244_32
.LBB244_27:
	bne r8, r6, .LBB244_31
.LBB244_28:
	andi r3, r4, 240
	addi r5, r0, 208
	bne r3, r5, .LBB244_31
.LBB244_29:
	andi r3, r4, 15
	addi r4, r0, 9
	bgtu r3, r4, .LBB244_31
.LBB244_30:
	addi r13, r0, 1
	jal r0, .LBB244_24
.LBB244_31:
	add r14, r1, r0
.LBB244_32:
	addi r12, r0, 32
	add r3, r11, r0
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	addi r1, r0, 1
	blt r14, r1, .LBB244_35
.LBB244_33:
	sltu r1, r14, r12
	sub r1, r0, r1
	xori r3, r14, 32
	and r1, r3, r1
	xori r1, r1, 32
	addi r3, r11, 31
	addi r4, sp, 4
	add r4, r14, r4
	addi r4, r4, -1
	addi r5, r0, 9
.LBB244_34:
	ldb r6, r4+0
	sgt r7, r6, r5
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r3+0, r6
	addi r1, r1, -1
	addi r3, r3, -1
	addi r4, r4, -1
	bne r1, r0, .LBB244_34
.LBB244_35:
	add r1, r0, r0
.LBB244_36:
	add r3, r11, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB244_39
.LBB244_37:
	addi r1, r1, 1
	bne r1, r12, .LBB244_36
.LBB244_38:
	add r1, r0, r0
	jal r0, .LBB244_40
.LBB244_39:
	addi r1, r0, 0
	seq r1, r13, r1
	addi r1, r1, -1
	ori  r1, r1, 1
.LBB244_40:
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
.Lfunc_end244:
	.size	sort_dec, .Lfunc_end244-sort_dec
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
	.word	0                               # 0x0
	.size	pli_sysprint, 252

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
	.comm	sfile_in,252,4
	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.6, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,252,4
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
	.asciz	"E%d"
	.size	.L.str.12, 4

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"%.*f"
	.size	.L.str.13, 5

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"%.20e"
	.size	.L.str.14, 6

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"LOG of 0+0I"
	.size	.L.str.15, 12

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"complex zero to a power not positive"
	.size	.L.str.16, 37

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"complex zero to a power whose real part is not positive or with an imaginary part"
	.size	.L.str.17, 82

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"SQRT of a negative value"
	.size	.L.str.18, 25

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"LOG of a value not positive"
	.size	.L.str.19, 28

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.20, 29

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.21, 30

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.22, 21

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.23, 21

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.24, 22

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"ATAN(0,0)"
	.size	.L.str.25, 10

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"ATAND(0,0)"
	.size	.L.str.26, 11

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.27, 56

	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"zero to a negative power (G 9.4.2.15)"
	.size	.L.str.28, 38

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"%.*e"
	.size	.L.str.29, 5

	.type	conv_pos,@object                # @conv_pos
	.data
	.p2align	2, 0x0
conv_pos:
	.word	4294967295                      # 0xffffffff
	.size	conv_pos, 4

	.type	.L.str.30,@object               # @.str.30
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.30:
	.asciz	"COPY with a negative count"
	.size	.L.str.30, 27

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.31, 29

	.type	on_serial,@object               # @on_serial
	.local	on_serial
	.comm	on_serial,4,4
	.type	on_n,@object                    # @on_n
	.local	on_n
	.comm	on_n,4,4
	.type	on_st,@object                   # @on_st
	.local	on_st
	.comm	on_st,4,4
	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"pli: CHECK SNAP at line %d (ONCODE %d)\n"
	.size	.L.str.32, 40

	.type	chkq_n,@object                  # @chkq_n
	.local	chkq_n
	.comm	chkq_n,4,4
	.type	chkq_cap,@object                # @chkq_cap
	.local	chkq_cap
	.comm	chkq_cap,4,4
	.type	chkq,@object                    # @chkq
	.local	chkq
	.comm	chkq,4,4
	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"pli: no storage for CHECK\n"
	.size	.L.str.33, 27

	.type	evio_cur,@object                # @evio_cur
	.local	evio_cur
	.comm	evio_cur,4,4
	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"EVENT on a file neither UNBUFFERED nor DIRECT"
	.size	.L.str.34, 46

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"the EVENT variable is already in use"
	.size	.L.str.35, 37

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"pli: no storage for an EVENT\n"
	.size	.L.str.36, 30

	.type	evio_all,@object                # @evio_all
	.local	evio_all
	.comm	evio_all,4,4
	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"WAIT on an inactive and incomplete event: nothing will complete it"
	.size	.L.str.37, 67

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"COMPLETION of an active EVENT"
	.size	.L.str.38, 30

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"assignment to an active EVENT"
	.size	.L.str.39, 30

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"DISPLAY's message is empty"
	.size	.L.str.40, 27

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

	.type	.L.str.41,@object               # @.str.41
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.41:
	.asciz	"SUBSTR outside its string"
	.size	.L.str.41, 26

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	" "
	.size	.L.str.42, 2

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"ONCHAR assigned outside an ON-unit for CONVERSION"
	.size	.L.str.43, 50

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.44, 52

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"SYSPRINT"
	.size	.L.str.45, 9

	.type	pli_sysin,@object               # @pli_sysin
	.section	.bss,"aw",@nobits
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	252
	.size	pli_sysin, 252

	.type	.L.str.46,@object               # @.str.46
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.46:
	.asciz	"SYSIN"
	.size	.L.str.46, 6

	.type	main_parm_len,@object           # @main_parm_len
	.local	main_parm_len
	.comm	main_parm_len,4,4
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
	.word	.L.str.47
	.word	.L.str.48
	.word	.L.str.49
	.word	.L.str.50
	.word	.L.str.51
	.size	pli_dump.names, 24

	.type	.L.str.47,@object               # @.str.47
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.47:
	.asciz	"IHEDUMC"
	.size	.L.str.47, 8

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"IHEDUMJ"
	.size	.L.str.48, 8

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"IHEDUMP"
	.size	.L.str.49, 8

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"IHEDUMT"
	.size	.L.str.50, 8

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"PLIDUMP"
	.size	.L.str.51, 8

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"PL1DUMP"
	.size	.L.str.53, 8

	.type	dump_used,@object               # @dump_used
	.local	dump_used
	.comm	dump_used,8,4
	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"a"
	.size	.L.str.54, 2

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"w"
	.size	.L.str.55, 2

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"%s: no %s data set; the program ends"
	.size	.L.str.56, 37

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"PL/I DUMP, %s at line %d\n"
	.size	.L.str.57, 26

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"PL/I DUMP %d, %s at line %d\n"
	.size	.L.str.58, 29

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"  calling trace: none kept\n"
	.size	.L.str.59, 28

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"  ON-units established, the latest first:\n"
	.size	.L.str.60, 43

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"    %s(%s)"
	.size	.L.str.61, 11

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.163
	.word	.L.str.164
	.word	.L.str.165
	.word	.L.str.166
	.word	.L.str.167
	.word	.L.str.70
	.word	.L.str.168
	.word	.L.str.169
	.size	io_names, 32

	.type	.L.str.62,@object               # @.str.62
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.62:
	.asciz	"    CONDITION"
	.size	.L.str.62, 14

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"    %s"
	.size	.L.str.63, 7

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.156
	.word	.L.str.170
	.word	.L.str.171
	.word	.L.str.172
	.word	.L.str.173
	.word	.L.str.174
	.word	.L.str.175
	.word	.L.str.176
	.word	.L.str.177
	.word	.L.str.178
	.word	.L.str.179
	.word	.L.str.156
	.word	.L.str.180
	.word	.L.str.181
	.word	.L.str.182
	.size	cond_names, 60

	.type	.L.str.64,@object               # @.str.64
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.64:
	.asciz	"%s%s\n"
	.size	.L.str.64, 6

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	" SYSTEM"
	.size	.L.str.65, 8

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	" SNAP"
	.size	.L.str.66, 6

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"  files open:\n"
	.size	.L.str.67, 15

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"    %s %s %s"
	.size	.L.str.68, 13

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"TYPE(U)"
	.size	.L.str.69, 8

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"RECORD"
	.size	.L.str.70, 7

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"STREAM"
	.size	.L.str.71, 7

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"UPDATE"
	.size	.L.str.72, 7

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"OUTPUT"
	.size	.L.str.73, 7

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"INPUT"
	.size	.L.str.74, 6

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	" PRINT, line %d of page %d"
	.size	.L.str.75, 27

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	" %s%s, record %d"
	.size	.L.str.76, 17

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"DIRECT"
	.size	.L.str.77, 7

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"SEQUENTIAL"
	.size	.L.str.78, 11

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	" KEYED"
	.size	.L.str.79, 7

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	", TITLE('%s')"
	.size	.L.str.80, 14

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"%s ends the program"
	.size	.L.str.81, 20

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"IHEREST: no restart can be made; the program ends"
	.size	.L.str.82, 50

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.83, 24

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"FREE of the null pointer"
	.size	.L.str.84, 25

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"ALLOCATE: more storage than there can be"
	.size	.L.str.85, 41

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"ALLOCATE: an asterisk takes the current generation's extent, and there is none"
	.size	.L.str.86, 79

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"the area is full"
	.size	.L.str.87, 17

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.88, 41

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"the target area is too small"
	.size	.L.str.89, 29

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.90, 54

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.91, 44

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"pli: no storage\n"
	.size	.L.str.92, 17

	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.93, 31

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.94, 66

	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.95, 37

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.96, 45

	.type	pli_ein_cx.v1,@object           # @pli_ein_cx.v1
	.local	pli_ein_cx.v1
	.comm	pli_ein_cx.v1,4,4
	.type	pli_ein_cx.v2,@object           # @pli_ein_cx.v2
	.local	pli_ein_cx.v2
	.comm	pli_ein_cx.v2,4,4
	.type	pli_ein_cx.r1,@object           # @pli_ein_cx.r1
	.local	pli_ein_cx.r1
	.comm	pli_ein_cx.r1,4,4
	.type	pli_ein_cx.src,@object          # @pli_ein_cx.src
	.local	pli_ein_cx.src
	.comm	pli_ein_cx.src,4,4
	.type	ein_noretry,@object             # @ein_noretry
	.local	ein_noretry
	.comm	ein_noretry,1,4
	.type	ein_code,@object                # @ein_code
	.local	ein_code
	.comm	ein_code,4,4
	.type	ein_raw,@object                 # @ein_raw
	.local	ein_raw
	.comm	ein_raw,4,4
	.type	ein_rawn,@object                # @ein_rawn
	.local	ein_rawn
	.comm	ein_rawn,4,4
	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"pli: no storage for input\n"
	.size	.L.str.97, 27

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.98, 35

	.type	fpm,@object                     # @fpm
	.local	fpm
	.comm	fpm,17444,4
	.type	fpe,@object                     # @fpe
	.local	fpe
	.comm	fpe,17444,4
	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.99, 50

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"pli: no storage for the sort\n"
	.size	.L.str.100, 30

	.type	sort_e15,@object                # @sort_e15
	.local	sort_e15
	.comm	sort_e15,4,4
	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"the E15 exit's return code is 16"
	.size	.L.str.101, 33

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"rb"
	.size	.L.str.102, 3

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"%s cannot be opened"
	.size	.L.str.103, 20

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"a record of SORTIN is cut short"
	.size	.L.str.104, 32

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"not the number of records SIZE or FILSZ gives"
	.size	.L.str.105, 46

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"wb"
	.size	.L.str.106, 3

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"the E35 exit's return code is 16"
	.size	.L.str.107, 33

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.108, 41

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.109, 49

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"READ NOLOCK on a file not EXCLUSIVE"
	.size	.L.str.110, 36

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"UNLOCK on a file not EXCLUSIVE"
	.size	.L.str.111, 31

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.112, 46

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.113, 29

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"no record has the key"
	.size	.L.str.114, 22

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.115, 34

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.116, 40

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"the record is larger than the variable"
	.size	.L.str.117, 39

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.118, 55

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"no storage for READ SET"
	.size	.L.str.119, 24

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"WRITE"
	.size	.L.str.120, 6

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"LOCATE"
	.size	.L.str.121, 7

	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"LOCATE is for a SEQUENTIAL OUTPUT file"
	.size	.L.str.122, 39

	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"no storage for LOCATE"
	.size	.L.str.123, 22

	.type	.L.str.124,@object              # @.str.124
.L.str.124:
	.asciz	"READ IGNORE on a DIRECT file"
	.size	.L.str.124, 29

	.type	.L.str.125,@object              # @.str.125
.L.str.125:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.125, 38

	.type	.L.str.126,@object              # @.str.126
.L.str.126:
	.asciz	"REWRITE without a record read"
	.size	.L.str.126, 30

	.type	.L.str.127,@object              # @.str.127
.L.str.127:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.127, 37

	.type	.L.str.128,@object              # @.str.128
.L.str.128:
	.asciz	"DELETE without a record read"
	.size	.L.str.128, 29

	.type	.L.str.129,@object              # @.str.129
.L.str.129:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.129, 31

	.type	.L.str.130,@object              # @.str.130
.L.str.130:
	.asciz	"r+b"
	.size	.L.str.130, 4

	.type	.L.str.131,@object              # @.str.131
.L.str.131:
	.asciz	"r"
	.size	.L.str.131, 2

	.type	.L.str.132,@object              # @.str.132
.L.str.132:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.132, 35

	.type	.L.str.133,@object              # @.str.133
.L.str.133:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.133, 42

	.type	.L.str.134,@object              # @.str.134
.L.str.134:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.134, 41

	.type	.L.str.135,@object              # @.str.135
.L.str.135:
	.asciz	"FILEREAD or FILEWRITE of a file not open"
	.size	.L.str.135, 41

	.type	.L.str.136,@object              # @.str.136
.L.str.136:
	.asciz	"FILEREAD or FILEWRITE of a file not ENVIRONMENT(TYPE(U))"
	.size	.L.str.136, 57

	.type	.L.str.137,@object              # @.str.137
.L.str.137:
	.asciz	"FILEREAD of a file open for OUTPUT"
	.size	.L.str.137, 35

	.type	.L.str.138,@object              # @.str.138
.L.str.138:
	.asciz	"FILEWRITE to a file open for INPUT"
	.size	.L.str.138, 35

	.type	.L.str.139,@object              # @.str.139
.L.str.139:
	.asciz	"FILEREAD or FILEWRITE of a negative number of bytes"
	.size	.L.str.139, 52

	.type	.L.str.140,@object              # @.str.140
.L.str.140:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.140, 33

	.type	tokb,@object                    # @tokb
	.local	tokb
	.comm	tokb,4,4
	.type	.L.str.141,@object              # @.str.141
.L.str.141:
	.asciz	"the end of the data inside a quoted string"
	.size	.L.str.141, 43

	.type	.L.str.142,@object              # @.str.142
.L.str.142:
	.asciz	"a bit string with a digit its radix lacks"
	.size	.L.str.142, 42

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.143,@object              # @.str.143
.L.str.143:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.143, 17

	.type	gd_rcap,@object                 # @gd_rcap
	.local	gd_rcap
	.comm	gd_rcap,4,4
	.type	.L.str.144,@object              # @.str.144
.L.str.144:
	.asciz	"pli: no storage for GET DATA\n"
	.size	.L.str.144, 30

	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
	.type	gd_fcap,@object                 # @gd_fcap
	.local	gd_fcap
	.comm	gd_fcap,4,4
	.type	gd_field,@object                # @gd_field
	.local	gd_field
	.comm	gd_field,4,4
	.type	.L.str.145,@object              # @.str.145
.L.str.145:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.145, 36

	.type	.L.str.146,@object              # @.str.146
.L.str.146:
	.asciz	"complex ATANH of 1 or -1, ATAN of 1I or -1I"
	.size	.L.str.146, 44

	.type	.L.str.147,@object              # @.str.147
.L.str.147:
	.asciz	"0"
	.size	.L.str.147, 2

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.148,@object              # @.str.148
.L.str.148:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.148, 30

	.type	.L.str.149,@object              # @.str.149
.L.str.149:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.149, 30

	.type	.L.str.150,@object              # @.str.150
.L.str.150:
	.asciz	"SNAP"
	.size	.L.str.150, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.151,@object              # @.str.151
.L.str.151:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.151, 43

	.type	.L.str.152,@object              # @.str.152
.L.str.152:
	.asciz	"ON-unit returned normally"
	.size	.L.str.152, 26

	.type	.L.str.153,@object              # @.str.153
.L.str.153:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.153, 38

	.type	.L.str.154,@object              # @.str.154
.L.str.154:
	.asciz	": %s"
	.size	.L.str.154, 5

	.type	.L.str.155,@object              # @.str.155
.L.str.155:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.155, 45

	.type	.L.str.156,@object              # @.str.156
.L.str.156:
	.asciz	"?"
	.size	.L.str.156, 2

	.type	.L.str.157,@object              # @.str.157
.L.str.157:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.157, 34

	.type	.L.str.158,@object              # @.str.158
.L.str.158:
	.asciz	"condition raised"
	.size	.L.str.158, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.159,@object              # @.str.159
.L.str.159:
	.asciz	"a character string that is not a number"
	.size	.L.str.159, 40

	.type	.L.str.160,@object              # @.str.160
.L.str.160:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.160, 60

	.type	.L.str.161,@object              # @.str.161
.L.str.161:
	.asciz	"DD_"
	.size	.L.str.161, 4

	.type	.L.str.162,@object              # @.str.162
.L.str.162:
	.asciz	"pli: %s at line %d\n"
	.size	.L.str.162, 20

	.type	.L.str.163,@object              # @.str.163
.L.str.163:
	.asciz	"ENDFILE"
	.size	.L.str.163, 8

	.type	.L.str.164,@object              # @.str.164
.L.str.164:
	.asciz	"ENDPAGE"
	.size	.L.str.164, 8

	.type	.L.str.165,@object              # @.str.165
.L.str.165:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.165, 14

	.type	.L.str.166,@object              # @.str.166
.L.str.166:
	.asciz	"TRANSMIT"
	.size	.L.str.166, 9

	.type	.L.str.167,@object              # @.str.167
.L.str.167:
	.asciz	"KEY"
	.size	.L.str.167, 4

	.type	.L.str.168,@object              # @.str.168
.L.str.168:
	.asciz	"BEGINPAGE"
	.size	.L.str.168, 10

	.type	.L.str.169,@object              # @.str.169
.L.str.169:
	.asciz	"NAME"
	.size	.L.str.169, 5

	.type	.L.str.170,@object              # @.str.170
.L.str.170:
	.asciz	"CONVERSION"
	.size	.L.str.170, 11

	.type	.L.str.171,@object              # @.str.171
.L.str.171:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.171, 14

	.type	.L.str.172,@object              # @.str.172
.L.str.172:
	.asciz	"OVERFLOW"
	.size	.L.str.172, 9

	.type	.L.str.173,@object              # @.str.173
.L.str.173:
	.asciz	"SIZE"
	.size	.L.str.173, 5

	.type	.L.str.174,@object              # @.str.174
.L.str.174:
	.asciz	"UNDERFLOW"
	.size	.L.str.174, 10

	.type	.L.str.175,@object              # @.str.175
.L.str.175:
	.asciz	"ZERODIVIDE"
	.size	.L.str.175, 11

	.type	.L.str.176,@object              # @.str.176
.L.str.176:
	.asciz	"AREA"
	.size	.L.str.176, 5

	.type	.L.str.177,@object              # @.str.177
.L.str.177:
	.asciz	"ERROR"
	.size	.L.str.177, 6

	.type	.L.str.178,@object              # @.str.178
.L.str.178:
	.asciz	"FINISH"
	.size	.L.str.178, 7

	.type	.L.str.179,@object              # @.str.179
.L.str.179:
	.asciz	"STORAGE"
	.size	.L.str.179, 8

	.type	.L.str.180,@object              # @.str.180
.L.str.180:
	.asciz	"SUBSCRIPTRANGE"
	.size	.L.str.180, 15

	.type	.L.str.181,@object              # @.str.181
.L.str.181:
	.asciz	"STRINGRANGE"
	.size	.L.str.181, 12

	.type	.L.str.182,@object              # @.str.182
.L.str.182:
	.asciz	"STRINGSIZE"
	.size	.L.str.182, 11

	.type	.L.str.183,@object              # @.str.183
.L.str.183:
	.asciz	"the L format is for a file"
	.size	.L.str.183, 27

	.type	.L.str.184,@object              # @.str.184
.L.str.184:
	.asciz	"%.17e"
	.size	.L.str.184, 6

	.type	.L.str.185,@object              # @.str.185
.L.str.185:
	.asciz	"{ABCDEFGHI"
	.size	.L.str.185, 11

	.type	.L.str.186,@object              # @.str.186
.L.str.186:
	.asciz	"}JKLMNOPQR"
	.size	.L.str.186, 11

	.type	ein.vb,@object                  # @ein.vb
	.local	ein.vb
	.comm	ein.vb,4,4
	.type	ein.vcap,@object                # @ein.vcap
	.local	ein.vcap
	.comm	ein.vcap,4,4
	.type	.L.str.187,@object              # @.str.187
.L.str.187:
	.asciz	"an input format item needs its width"
	.size	.L.str.187, 37

	.type	.L.str.188,@object              # @.str.188
.L.str.188:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.188, 39

	.type	.L.str.190,@object              # @.str.190
.L.str.190:
	.asciz	"%.14e"
	.size	.L.str.190, 6

	.type	.L.str.191,@object              # @.str.191
.L.str.191:
	.asciz	"SORTIN"
	.size	.L.str.191, 7

	.type	.L.str.192,@object              # @.str.192
.L.str.192:
	.asciz	"SORTOUT"
	.size	.L.str.192, 8

	.type	.L.str.193,@object              # @.str.193
.L.str.193:
	.asciz	"SORT "
	.size	.L.str.193, 6

	.type	.L.str.194,@object              # @.str.194
.L.str.194:
	.asciz	"the SORT statement does not begin with SORT"
	.size	.L.str.194, 44

	.type	.L.str.195,@object              # @.str.195
.L.str.195:
	.asciz	"FIELDS="
	.size	.L.str.195, 8

	.type	.L.str.196,@object              # @.str.196
.L.str.196:
	.asciz	"the SORT statement has no FIELDS"
	.size	.L.str.196, 33

	.type	.L.str.197,@object              # @.str.197
.L.str.197:
	.asciz	"COPY"
	.size	.L.str.197, 5

	.type	.L.str.198,@object              # @.str.198
.L.str.198:
	.asciz	"FIELDS is not a list in parentheses"
	.size	.L.str.198, 36

	.type	.L.str.199,@object              # @.str.199
.L.str.199:
	.asciz	"more than 64 control fields"
	.size	.L.str.199, 28

	.type	.L.str.200,@object              # @.str.200
.L.str.200:
	.asciz	"a control field type that is not CH, BI, FI, PD, ZD or FL"
	.size	.L.str.200, 58

	.type	.L.str.201,@object              # @.str.201
.L.str.201:
	.asciz	"a control field is not b,l,f,s"
	.size	.L.str.201, 31

	.type	.L.str.202,@object              # @.str.202
.L.str.202:
	.asciz	"BI"
	.size	.L.str.202, 3

	.type	.L.str.203,@object              # @.str.203
.L.str.203:
	.asciz	"a control field starts or ends within a byte, and is not BI"
	.size	.L.str.203, 60

	.type	.L.str.204,@object              # @.str.204
.L.str.204:
	.asciz	"FIELDS is not b,l,f,s, ..."
	.size	.L.str.204, 27

	.type	.L.str.205,@object              # @.str.205
.L.str.205:
	.asciz	"FORMAT="
	.size	.L.str.205, 8

	.type	.L.str.206,@object              # @.str.206
.L.str.206:
	.asciz	"SIZE="
	.size	.L.str.206, 6

	.type	.L.str.207,@object              # @.str.207
.L.str.207:
	.asciz	"FILSZ="
	.size	.L.str.207, 7

	.type	.L.str.208,@object              # @.str.208
.L.str.208:
	.asciz	"SKIPREC="
	.size	.L.str.208, 9

	.type	.L.str.209,@object              # @.str.209
.L.str.209:
	.asciz	"CKPT"
	.size	.L.str.209, 5

	.type	.L.str.210,@object              # @.str.210
.L.str.210:
	.asciz	"CHKPT"
	.size	.L.str.210, 6

	.type	.L.str.211,@object              # @.str.211
.L.str.211:
	.asciz	"NOEQUALS"
	.size	.L.str.211, 9

	.type	.L.str.212,@object              # @.str.212
.L.str.212:
	.asciz	"EQUALS"
	.size	.L.str.212, 7

	.type	.L.str.213,@object              # @.str.213
.L.str.213:
	.asciz	"an option of the SORT statement this sort does not know"
	.size	.L.str.213, 56

	.type	.L.str.214,@object              # @.str.214
.L.str.214:
	.asciz	"an option of the SORT statement without its number"
	.size	.L.str.214, 51

	.type	.L.str.215,@object              # @.str.215
.L.str.215:
	.asciz	"the SORT statement goes on past its options"
	.size	.L.str.215, 44

	.type	.L.str.216,@object              # @.str.216
.L.str.216:
	.asciz	"a control field without a type, and no FORMAT"
	.size	.L.str.216, 46

	.type	.L.str.217,@object              # @.str.217
.L.str.217:
	.asciz	"control field types and FORMAT both"
	.size	.L.str.217, 36

	.type	.L.str.218,@object              # @.str.218
.L.str.218:
	.asciz	"a control field's length is in bytes"
	.size	.L.str.218, 37

	.type	.L.str.219,@object              # @.str.219
.L.str.219:
	.asciz	"a control field too long for its type"
	.size	.L.str.219, 38

	.type	.L.str.220,@object              # @.str.220
.L.str.220:
	.asciz	"CH"
	.size	.L.str.220, 3

	.type	.L.str.221,@object              # @.str.221
.L.str.221:
	.asciz	"FI"
	.size	.L.str.221, 3

	.type	.L.str.222,@object              # @.str.222
.L.str.222:
	.asciz	"PD"
	.size	.L.str.222, 3

	.type	.L.str.223,@object              # @.str.223
.L.str.223:
	.asciz	"ZD"
	.size	.L.str.223, 3

	.type	.L.str.224,@object              # @.str.224
.L.str.224:
	.asciz	"FL"
	.size	.L.str.224, 3

	.type	.L.str.225,@object              # @.str.225
.L.str.225:
	.asciz	"RECORD "
	.size	.L.str.225, 8

	.type	.L.str.226,@object              # @.str.226
.L.str.226:
	.asciz	"the RECORD statement does not begin with RECORD"
	.size	.L.str.226, 48

	.type	.L.str.227,@object              # @.str.227
.L.str.227:
	.asciz	"TYPE="
	.size	.L.str.227, 6

	.type	.L.str.228,@object              # @.str.228
.L.str.228:
	.asciz	"the RECORD statement has no TYPE"
	.size	.L.str.228, 33

	.type	.L.str.229,@object              # @.str.229
.L.str.229:
	.asciz	"a record TYPE that is not F or V"
	.size	.L.str.229, 33

	.type	.L.str.230,@object              # @.str.230
.L.str.230:
	.asciz	"LENGTH=("
	.size	.L.str.230, 9

	.type	.L.str.231,@object              # @.str.231
.L.str.231:
	.asciz	"an option of the RECORD statement this sort does not know"
	.size	.L.str.231, 58

	.type	.L.str.232,@object              # @.str.232
.L.str.232:
	.asciz	"the RECORD statement's LENGTH is not a number"
	.size	.L.str.232, 46

	.type	.L.str.233,@object              # @.str.233
.L.str.233:
	.asciz	"the RECORD statement goes on past its options"
	.size	.L.str.233, 46

	.type	.L.str.234,@object              # @.str.234
.L.str.234:
	.asciz	"pli: sort at line %d: %s\n"
	.size	.L.str.234, 26

	.type	.L.str.235,@object              # @.str.235
.L.str.235:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.235, 46

	.type	.L.str.236,@object              # @.str.236
.L.str.236:
	.asciz	"LOCATE on a file not open for OUTPUT"
	.size	.L.str.236, 37

	.type	.L.str.237,@object              # @.str.237
.L.str.237:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.237, 28

	.type	.L.str.238,@object              # @.str.238
.L.str.238:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.238, 36

	.type	.L.str.239,@object              # @.str.239
.L.str.239:
	.asciz	"LOCATE on a KEYED file needs KEYFROM"
	.size	.L.str.239, 37

	.type	.L.str.240,@object              # @.str.240
.L.str.240:
	.asciz	"a record has the key already"
	.size	.L.str.240, 29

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

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git ff21dcaf16033c08d9d404c51fe5a1e1b353237f)"
	.section	".note.GNU-stack","",@progbits
