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
	jal r0, .LBB3_8
.LBB3_2:
	ldw r1, r3+76
	or  r4, r1, r4
	lui r1, 1
	and r9, r4, r1
	addi r15, r0, 0
	seq r9, r9, r15
	ori  r10, r4, 402
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 128
	seq r9, r9, r15
	ori  r10, r4, 258
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3408
	seq r9, r9, r15
	ori  r10, r4, 2
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3072
	sne r9, r9, r15
	andi r10, r4, 128
	seq r10, r10, r15
	ori  lr, r4, 64
	xor lr, lr, r4
	sub r10, r0, r10
	and r10, lr, r10
	sub r9, r0, r9
	and r9, r10, r9
	xor r4, r4, r9
	andi r9, r4, 544
	seq r9, r9, r15
	ori  r10, r4, 9
	xor r4, r4, r10
	sub r9, r0, r9
	and r4, r4, r9
	xor r4, r10, r4
	andi r9, r4, 3
	seq r9, r9, r15
	or  r9, r4, r9
	andi r4, r4, 28
	seq r4, r4, r15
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
	beq r4, r1, .LBB3_7
.LBB3_3:
	beq r4, r0, .LBB3_5
.LBB3_4:
	andi r1, r9, 128
	bne r1, r0, .LBB3_7
.LBB3_5:
	lui r22, %hi(pli_sysprint)
	addi r22, r22, %lo(pli_sysprint)
	sne r1, r3, r22
	andi r10, r9, 521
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
	xor r11, r10, r1
	andi r1, r11, 544
	addi r9, r0, 544
	beq r1, r9, .LBB3_7
.LBB3_6:
	andi r1, r11, 3
	addi r9, r0, 3
	bne r1, r9, .LBB3_9
.LBB3_7:
	add r1, r0, r0
.LBB3_8:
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
.LBB3_9:
	andi r1, r11, 192
	addi r9, r0, 192
	beq r1, r9, .LBB3_7
.LBB3_10:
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
	bgtu r9, r16, .LBB3_8
.LBB3_11:
	andi r1, r11, 464
	beq r1, r0, .LBB3_13
.LBB3_12:
	andi r1, r11, 1
	bne r1, r0, .LBB3_7
.LBB3_13:
	blt r7, r16, .LBB3_15
.LBB3_14:
	andi r1, r11, 9
	bne r1, r4, .LBB3_7
.LBB3_15:
	andi r17, r11, 32
	blt r8, r16, .LBB3_17
.LBB3_16:
	beq r17, r0, .LBB3_7
.LBB3_17:
	add r20, r7, r0
	add r21, r8, r0
	add r12, r3, r0
	beq r5, r0, .LBB3_19
.LBB3_18:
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
	jal r0, .LBB3_20
.LBB3_19:
	add r23, r5, r0
	addi r4, r3, 88
	addi r3, sp, 28
	jal r31, strcpy
.LBB3_20:
	addi r3, sp, 28
	jal r31, strlen
	blt r1, r16, .LBB3_25
.LBB3_21:
	addi r3, sp, 28
	addi r5, r3, -1
	addi r6, r0, 32
	addi r7, r0, 1
	add r3, r12, r0
	add r4, r23, r0
.LBB3_22:
	add r8, r1, r0
	add r9, r5, r1
	ldbu r1, r9+0
	bne r1, r6, .LBB3_26
.LBB3_23:
	addi r1, r8, -1
	stb r9+0, r0
	bgt r8, r7, .LBB3_22
.LBB3_24:
	add r1, r0, r0
	jal r0, .LBB3_27
.LBB3_25:
	add r3, r12, r0
	add r4, r23, r0
	jal r0, .LBB3_27
.LBB3_26:
	add r1, r8, r0
.LBB3_27:
	bne r3, r22, .LBB3_30
.LBB3_28:
	bne r4, r0, .LBB3_30
.LBB3_29:
	lui r1, %hi(stdout)
	addi r1, r1, %lo(stdout)
	jal r0, .LBB3_33
.LBB3_30:
	lui r5, %hi(pli_sysin)
	addi r5, r5, %lo(pli_sysin)
	bne r3, r5, .LBB3_41
.LBB3_31:
	bne r4, r0, .LBB3_41
.LBB3_32:
	lui r1, %hi(stdin)
	addi r1, r1, %lo(stdin)
.LBB3_33:
	ldw r1, r1+0
	stw r3+84, r1
.LBB3_34:
	andi r13, r11, 2
	ldw r3, r3+120
	jal r31, free
	addi r3, sp, 28
	jal r31, strlen
	addi r3, r1, 1
	jal r31, malloc
	add r4, r12, r0
	stw r12+120, r1
	beq r1, r0, .LBB3_36
.LBB3_35:
	addi r4, sp, 28
	add r3, r1, r0
	jal r31, strcpy
	add r4, r12, r0
.LBB3_36:
	stw r4+80, r11
	beq r13, r0, .LBB3_45
.LBB3_37:
	addi r3, r0, 1
	addi r4, r0, 12
	jal r31, calloc
	stw r12+184, r1
	beq r1, r0, .LBB3_47
.LBB3_38:
	add r4, r12, r0
	addi r1, r0, -1
	stw r12+188, r1
	stw r12+192, r19
	bne r18, r0, .LBB3_45
.LBB3_39:
	ldw r1, r4+84
	lui r3, %hi(stdin)
	ldw r3, r3+%lo(stdin)
	beq r1, r3, .LBB3_43
.LBB3_40:
	add r3, r12, r0
	jal r31, rec_load
	jal r0, .LBB3_44
.LBB3_41:
	beq r1, r0, .LBB3_7
.LBB3_42:
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, open_dataset
	add r3, r12, r0
	stw r12+84, r1
	bne r1, r0, .LBB3_34
	jal r0, .LBB3_7
.LBB3_43:
	add r3, r12, r0
	jal r31, card_load
.LBB3_44:
	add r4, r12, r0
	beq r1, r0, .LBB3_46
.LBB3_45:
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
	jal r0, .LBB3_8
.LBB3_46:
	ldw r3, r4+84
	add r11, r4, r0
	jal r31, fclose
	stw r11+84, r0
	jal r0, .LBB3_7
.LBB3_47:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.123)
	addi r4, r4, %lo(.L.str.123)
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
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	stw sp+24, r16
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
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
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
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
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
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r13, sp, 16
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
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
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
	lui r7, %hi(.L.str.126)
	addi r7, r7, %lo(.L.str.126)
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
.Lfunc_end7:
	.size	pli_put_begin, .Lfunc_end7-pli_put_begin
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
	lui r7, %hi(.L.str.102)
	addi r7, r7, %lo(.L.str.102)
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
	lui r3, %hi(.L.str.127)
	addi r3, r3, %lo(.L.str.127)
	lui r5, %hi(.L.str.128)
	addi r5, r5, %lo(.L.str.128)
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
.Lfunc_end8:
	.size	io_begin, .Lfunc_end8-io_begin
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
.Lfunc_end9:
	.size	pli_get_begin, .Lfunc_end9-pli_get_begin
                                        # -- End function
	.globl	pli_count                       # -- Begin function pli_count
	.p2align	2
	.type	pli_count,@function
pli_count:                              # @pli_count
# %bb.0:
	ldw r1, r3+164
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_count, .Lfunc_end10-pli_count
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
	beq r1, r0, .LBB11_2
.LBB11_1:
	ldw r1, r11+20
	bne r1, r0, .LBB11_5
.LBB11_2:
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
	ldw r1, r11+8
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end11:
	.size	pli_pageno, .Lfunc_end11-pli_pageno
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
	beq r1, r0, .LBB12_2
.LBB12_1:
	ldw r1, r11+20
	bne r1, r0, .LBB12_5
.LBB12_2:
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
	ble r1, r12, .LBB12_5
.LBB12_3:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB12_4:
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
	bgt r1, r12, .LBB12_4
.LBB12_5:
	ldw r1, r11+4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end12:
	.size	pli_lineno, .Lfunc_end12-pli_lineno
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
.Lfunc_end13:
	.size	pli_fileopen, .Lfunc_end13-pli_fileopen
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
	beq r1, r0, .LBB14_2
.LBB14_1:
	ldw r1, r12+20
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
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB14_5
.LBB14_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB14_4:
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
	bgt r1, r13, .LBB14_4
.LBB14_5:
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
.Lfunc_end14:
	.size	pli_set_pageno, .Lfunc_end14-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	ldw r3, r1+%lo(io_cur)
	beq r3, r0, .LBB15_2
.LBB15_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB15_2:
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end15:
	.size	pli_io_end, .Lfunc_end15-pli_io_end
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
	jal r0, .LBB16_3
.LBB16_1:
	addi r12, r12, -1
.LBB16_2:
	ble r12, r0, .LBB16_6
.LBB16_3:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB16_1
.LBB16_4:
	bne r1, r14, .LBB16_2
.LBB16_5:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, end_of_data
.LBB16_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end16:
	.size	pli_get_skip, .Lfunc_end16-pli_get_skip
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
	beq r1, r3, .LBB17_8
.LBB17_1:
	addi r3, r0, 1
	stw r11+148, r3
	addi r3, r0, -2
	bne r1, r3, .LBB17_3
.LBB17_2:
	stw r11+144, r0
	jal r0, .LBB17_8
.LBB17_3:
	ldw r3, r11+140
	addi r3, r3, 1
	stw r11+140, r3
	ldw r3, r11+160
	beq r3, r0, .LBB17_8
.LBB17_4:
	lui r11, %hi(gd_rlen)
	ldw r4, r11+%lo(gd_rlen)
	addi r7, r4, 2
	lui r5, %hi(gd_rcap)
	ldw r6, r5+%lo(gd_rcap)
	lui r13, %hi(gd_raw)
	ldw r3, r13+%lo(gd_raw)
	blt r7, r6, .LBB17_7
.LBB17_5:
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
	beq r1, r0, .LBB17_9
.LBB17_6:
	add r3, r1, r0
	ldw r4, r11+%lo(gd_rlen)
	add r1, r12, r0
.LBB17_7:
	addi r5, r4, 1
	stw r11+%lo(gd_rlen), r5
	add r4, r3, r4
	stb r4+0, r1
	add r3, r3, r5
	stb r3+0, r0
.LBB17_8:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB17_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end17:
	.size	in_next, .Lfunc_end17-in_next
                                        # -- End function
	.p2align	2                               # -- Begin function end_of_data
	.type	end_of_data,@function
end_of_data:                            # @end_of_data
# %bb.0:
	ldw r1, r3+168
	lui r4, %hi(io_line)
	ldw r6, r4+%lo(io_line)
	addi r4, r0, 1
	bne r1, r4, .LBB18_5
.LBB18_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.129)
	addi r7, r7, %lo(.L.str.129)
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
	ble r1, r11, .LBB18_4
.LBB18_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB18_3:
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
	bgt r1, r11, .LBB18_3
.LBB18_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB18_5:
	addi r5, r0, 70
	add r4, r0, r0
	add r7, r0, r0
	jal r0, raise_io
.Lfunc_end18:
	.size	end_of_data, .Lfunc_end18-end_of_data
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
	lui r16, %hi(.LJTI19_0)
	addi r16, r16, %lo(.LJTI19_0)
	addi r14, r0, 1
	jal r0, .LBB19_2
.LBB19_1:
	add r3, r11, r0
	jal r31, in_next
.LBB19_2:
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB19_6
.LBB19_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB19_4:
	add r3, r11, r0
	jal r31, in_next
	ldw r1, r11+152
	bne r1, r0, .LBB19_21
.LBB19_5:
	stw r11+152, r14
	jal r0, .LBB19_2
.LBB19_6:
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
	jal r0, .LBB19_8
.LBB19_7:
	addi r24, r15, 1
	add r3, r3, r15
	stb r3+0, r1
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r24, r0
.LBB19_8:
	ble r1, r17, .LBB19_11
.LBB19_9:
	bne r1, r23, .LBB19_14
.LBB19_10:
	ldw r3, r11+156
	beq r3, r0, .LBB19_15
	jal r0, .LBB19_41
.LBB19_11:
	beq r1, r18, .LBB19_24
.LBB19_12:
	beq r1, r20, .LBB19_41
.LBB19_13:
	bne r1, r16, .LBB19_15
	jal r0, .LBB19_24
.LBB19_14:
	beq r1, r19, .LBB19_24
.LBB19_15:
	addi r5, r15, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r14+%lo(tokb)
	blt r5, r4, .LBB19_7
.LBB19_16:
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
	bne r3, r0, .LBB19_7
.LBB19_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB19_18:
	ldw r1, r11+152
	beq r1, r0, .LBB19_23
.LBB19_19:
	ldw r1, r11+148
	beq r1, r0, .LBB19_23
.LBB19_20:
	stw r11+152, r0
.LBB19_21:
	stw r13+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	stw r12+0, r1
	add r14, r0, r0
	ldw r1, r11+156
	bne r1, r0, .LBB19_45
	jal r0, .LBB19_44
.LBB19_22:
	add r3, r11, r0
	jal r31, in_next
	addi r16, r0, -2
	addi r17, r0, 39
	lui r19, %hi(tokcap)
	lui r18, %hi(tokb)
	addi r20, r0, 0
	addi r15, r0, -1
	add r21, r0, r0
	jal r0, .LBB19_29
.LBB19_23:
	add r3, r11, r0
	jal r31, end_of_data
	addi r14, r0, -1
	jal r0, .LBB19_45
.LBB19_24:
	stw r11+152, r0
	beq r1, r16, .LBB19_42
.LBB19_25:
	bne r1, r19, .LBB19_43
.LBB19_26:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB19_43
.LBB19_27:
	add r22, r17, r0
.LBB19_28:
	add r1, r1, r21
	stb r1+0, r22
	addi r21, r21, 1
.LBB19_29:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB19_29
.LBB19_30:
	beq r1, r17, .LBB19_34
.LBB19_31:
	beq r1, r15, .LBB19_37
.LBB19_32:
	add r22, r1, r0
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB19_28
.LBB19_33:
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
	bne r1, r0, .LBB19_28
	jal r0, .LBB19_17
.LBB19_34:
	add r3, r11, r0
	jal r31, in_peek
	add r3, r11, r0
	bne r1, r17, .LBB19_46
.LBB19_35:
	jal r31, in_next
	addi r4, r21, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB19_27
.LBB19_36:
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
	bne r1, r0, .LBB19_28
	jal r0, .LBB19_17
.LBB19_37:
	ldw r1, r18+%lo(tokb)
	add r1, r1, r21
	stb r1+0, r0
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.130)
	addi r7, r7, %lo(.L.str.130)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB19_40
.LBB19_38:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB19_39:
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
	bgt r1, r11, .LBB19_39
.LBB19_40:
	add r14, r15, r0
	jal r0, .LBB19_45
.LBB19_41:
	stw r11+152, r0
	jal r0, .LBB19_43
.LBB19_42:
	add r3, r11, r0
	jal r31, in_next
.LBB19_43:
	ldw r1, r14+%lo(tokb)
	add r3, r1, r15
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r15
	addi r14, r0, 3
	ldw r1, r11+156
	bne r1, r0, .LBB19_45
.LBB19_44:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB19_45:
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
.LBB19_46:
	jal r31, in_peek
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB19_51
.LBB19_47:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB19_52
.LBB19_48:
	addi r3, r0, 49
	beq r1, r3, .LBB19_53
.LBB19_49:
	addi r3, r0, 50
	bne r1, r3, .LBB19_54
.LBB19_50:
	addi r22, r0, 2
	jal r0, .LBB19_55
.LBB19_51:
	add r17, r21, r0
	jal r0, .LBB19_72
.LBB19_52:
	addi r22, r0, 1
	jal r0, .LBB19_56
.LBB19_53:
	addi r22, r0, 1
	jal r0, .LBB19_55
.LBB19_54:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r22, r1, 4
.LBB19_55:
	add r3, r11, r0
	jal r31, in_next
.LBB19_56:
	slli r1, r21, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB19_17
.LBB19_57:
	add r15, r1, r0
	beq r21, r0, .LBB19_70
.LBB19_58:
	addi r23, r0, 1
	sll r24, r23, r22
	addi r25, r22, -1
	lui r16, %hi(.L.str.133)
	addi r16, r16, %lo(.L.str.133)
	addi r14, r0, -1
	add r26, r15, r0
	add r17, r0, r0
	add r27, r0, r0
.LBB19_59:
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
	blt r1, r0, .LBB19_91
.LBB19_60:
	bge r1, r24, .LBB19_91
.LBB19_61:
	add r17, r28, r22
	add r3, r25, r0
	add r4, r26, r0
.LBB19_62:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r20
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r14, .LBB19_62
.LBB19_63:
	addi r27, r27, 1
	add r26, r26, r22
	bne r27, r21, .LBB19_59
.LBB19_64:
	blt r17, r23, .LBB19_70
.LBB19_65:
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	add r14, r22, r28
	add r16, r0, r0
	jal r0, .LBB19_67
.LBB19_66:
	addi r4, r16, 1
	add r5, r1, r16
	stb r5+0, r21
	add r16, r4, r0
	beq r14, r4, .LBB19_71
.LBB19_67:
	add r4, r15, r16
	ldbu r21, r4+0
	addi r4, r16, 2
	blt r4, r3, .LBB19_66
.LBB19_68:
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
	beq r1, r0, .LBB19_17
.LBB19_69:
	ldw r3, r19+%lo(tokcap)
	jal r0, .LBB19_66
.LBB19_70:
	add r17, r0, r0
.LBB19_71:
	add r3, r15, r0
	jal r31, free
	addi r14, r0, 2
.LBB19_72:
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	stw r11+152, r0
	addi r1, r0, 43
	bgt r15, r1, .LBB19_76
.LBB19_73:
	addi r1, r0, -1
	beq r15, r1, .LBB19_80
.LBB19_74:
	addi r1, r0, 32
	bne r15, r1, .LBB19_81
.LBB19_75:
	add r3, r11, r0
	jal r31, in_next
	jal r0, .LBB19_80
.LBB19_76:
	addi r1, r0, 59
	beq r15, r1, .LBB19_79
.LBB19_77:
	addi r1, r0, 44
	bne r15, r1, .LBB19_81
.LBB19_78:
	add r3, r11, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r11+152, r1
	jal r0, .LBB19_80
.LBB19_79:
	ldw r1, r11+156
	beq r1, r0, .LBB19_81
.LBB19_80:
	ldw r1, r18+%lo(tokb)
	add r3, r1, r17
	stb r3+0, r0
	stw r12+0, r1
	stw r13+0, r17
	ldw r1, r11+156
	bne r1, r0, .LBB19_45
	jal r0, .LBB19_44
.LBB19_81:
	addi r14, r0, 3
	addi r16, r0, 58
	addi r21, r0, 2
	addi r22, r0, 32
	addi r23, r0, 44
	addi r24, r0, 59
	jal r0, .LBB19_83
.LBB19_82:
	addi r25, r17, 1
	add r1, r1, r17
	stb r1+0, r15
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
	add r15, r1, r0
	add r17, r25, r0
.LBB19_83:
	ble r15, r16, .LBB19_86
.LBB19_84:
	bne r15, r24, .LBB19_89
.LBB19_85:
	ldw r1, r11+156
	beq r1, r0, .LBB19_89
	jal r0, .LBB19_80
.LBB19_86:
	addi r1, r15, 2
	bltu r1, r21, .LBB19_80
.LBB19_87:
	beq r15, r22, .LBB19_80
.LBB19_88:
	beq r15, r23, .LBB19_80
.LBB19_89:
	addi r4, r17, 2
	ldw r3, r19+%lo(tokcap)
	ldw r1, r18+%lo(tokb)
	blt r4, r3, .LBB19_82
.LBB19_90:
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
	bne r1, r0, .LBB19_82
	jal r0, .LBB19_17
.LBB19_91:
	add r3, r15, r0
	jal r31, free
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.132)
	addi r7, r7, %lo(.L.str.132)
	addi r3, r0, 1
	addi r4, r0, 615
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB19_45
.LBB19_92:
	lui r13, %hi(on_st)
	addi r15, r0, 52
.LBB19_93:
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
	bgt r1, r11, .LBB19_93
	jal r0, .LBB19_45
.Lfunc_end19:
	.size	pli_get_item, .Lfunc_end19-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI19_0,@object
.LJTI19_0:
	.word	.LBB19_1
	.word	.LBB19_18
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_1
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_22
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_6
	.word	.LBB19_4
	.size	.LJTI19_0, 188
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
	ldw r1, r11+168
	lui r3, %hi(io_line)
	ldw r5, r3+%lo(io_line)
	addi r3, r0, 1
	bne r1, r3, .LBB20_14
.LBB20_11:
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
	ble r1, r11, .LBB20_17
.LBB20_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB20_13:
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
	bgt r1, r11, .LBB20_13
	jal r0, .LBB20_17
.LBB20_14:
	addi r3, r11, 243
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
	addi r14, r0, 52
.LBB20_16:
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
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end20:
	.size	pli_gd_noname, .Lfunc_end20-pli_gd_noname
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
	beq r1, r0, .LBB21_3
.LBB21_1:
	ldw r1, r11+140
	ldw r3, r11+132
	bge r1, r3, .LBB21_15
.LBB21_2:
	ldw r3, r11+128
	add r1, r3, r1
	ldbu r1, r1+0
	jal r0, .LBB21_16
.LBB21_3:
	ldw r1, r11+168
	addi r13, r0, 1
	bne r1, r13, .LBB21_5
.LBB21_4:
	addi r1, r0, -1
	jal r0, .LBB21_16
.LBB21_5:
	stw r11+132, r0
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
	addi r1, r0, -1
	beq r12, r1, .LBB21_16
.LBB21_6:
	addi r14, r0, -1
	addi r15, r0, 10
	addi r16, r0, 13
	addi r17, r0, 0
	jal r0, .LBB21_8
.LBB21_7:
	ldw r3, r11+84
	jal r31, getc
	add r12, r1, r0
.LBB21_8:
	beq r12, r14, .LBB21_14
.LBB21_9:
	beq r12, r15, .LBB21_14
.LBB21_10:
	ldw r1, r11+132
	addi r3, r1, 1
	ldw r1, r11+136
	blt r3, r1, .LBB21_12
.LBB21_11:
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
	beq r1, r0, .LBB21_17
.LBB21_12:
	beq r12, r16, .LBB21_7
.LBB21_13:
	ldw r1, r11+128
	ldw r3, r11+132
	addi r4, r3, 1
	stw r11+132, r4
	add r1, r1, r3
	stb r1+0, r12
	jal r0, .LBB21_7
.LBB21_14:
	stw r11+144, r13
	stw r11+140, r0
	add r1, r0, r0
	ldw r3, r11+132
	blt r1, r3, .LBB21_2
.LBB21_15:
	ldw r1, r11+168
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB21_16:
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
.LBB21_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end21:
	.size	in_peek, .Lfunc_end21-in_peek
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
	ble r1, r11, .LBB22_3
.LBB22_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB22_2:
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
	bgt r1, r11, .LBB22_2
.LBB22_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end22:
	.size	pli_raise, .Lfunc_end22-pli_raise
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
	jal r0, .LBB23_3
.LBB23_1:
	bne r1, r18, .LBB23_8
.LBB23_2:
	add r3, r11, r0
	jal r31, in_next
.LBB23_3:
	add r3, r11, r0
	jal r31, in_peek
	ble r1, r17, .LBB23_1
.LBB23_4:
	beq r1, r19, .LBB23_2
.LBB23_5:
	beq r1, r13, .LBB23_2
.LBB23_6:
	addi r3, r0, 59
	bne r1, r3, .LBB23_10
.LBB23_7:
	add r3, r11, r0
	jal r31, in_next
	stw r11+156, r0
	add r12, r0, r0
	jal r0, .LBB23_32
.LBB23_8:
	addi r12, r0, -1
	bne r1, r12, .LBB23_10
.LBB23_9:
	add r3, r11, r0
	jal r31, end_of_data
	stw r11+156, r0
	jal r0, .LBB23_32
.LBB23_10:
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
	jal r0, .LBB23_13
.LBB23_11:
	addi r5, r4, 1
	stw r14+%lo(gd_flen), r5
	add r3, r3, r4
	stb r3+0, r1
.LBB23_12:
	add r3, r11, r0
	jal r31, in_next
	add r3, r11, r0
	jal r31, in_peek
.LBB23_13:
	ble r1, r17, .LBB23_17
.LBB23_14:
	beq r1, r19, .LBB23_12
.LBB23_15:
	beq r1, r23, .LBB23_22
.LBB23_16:
	bne r1, r12, .LBB23_19
	jal r0, .LBB23_22
.LBB23_17:
	beq r1, r18, .LBB23_12
.LBB23_18:
	beq r1, r22, .LBB23_22
.LBB23_19:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB23_11
.LBB23_20:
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
	beq r1, r0, .LBB23_68
.LBB23_21:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r24, r0
	jal r0, .LBB23_11
.LBB23_22:
	ldw r4, r14+%lo(gd_flen)
	addi r6, r4, 2
	ldw r5, r20+%lo(gd_fcap)
	ldw r3, r15+%lo(gd_field)
	blt r6, r5, .LBB23_25
.LBB23_23:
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
	beq r1, r0, .LBB23_68
.LBB23_24:
	add r3, r1, r0
	ldw r4, r14+%lo(gd_flen)
	add r1, r17, r0
.LBB23_25:
	add r3, r3, r4
	stb r3+0, r0
	stw r14+%lo(gd_flen), r4
	bne r1, r12, .LBB23_30
.LBB23_26:
	add r3, r11, r0
	jal r31, in_next
	stw r11+160, r0
	lui r17, %hi(gd_nsub)
	stw r17+%lo(gd_nsub), r0
	ldw r1, r14+%lo(gd_flen)
	blt r1, r16, .LBB23_28
.LBB23_27:
	ldw r1, r15+%lo(gd_field)
	ldbu r3, r1+0
	addi r19, r0, 40
	bne r3, r19, .LBB23_33
.LBB23_28:
	lui r1, %hi(gd_name)
	stb r1+%lo(gd_name), r0
.LBB23_29:
	addi r4, r0, 1
	add r3, r11, r0
	jal r0, .LBB23_31
.LBB23_30:
	stw r11+160, r0
	add r3, r11, r0
	add r4, r0, r0
.LBB23_31:
	jal r31, pli_gd_noname
	addi r12, r0, 2
.LBB23_32:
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
.LBB23_33:
	addi r20, r0, 29
	addi r22, r0, 95
	lui r21, %hi(gd_name)
	addi r21, r21, %lo(gd_name)
	lui r1, 131073
	addi r23, r1, -2045
	addi r24, r0, 298
	add r4, r16, r0
	add r25, r0, r0
.LBB23_34:
	add r18, r4, r0
	andi r3, r3, 255
	jal r31, toupper
	add r12, r1, r0
	add r3, r1, r0
	jal r31, isalnum
	beq r1, r0, .LBB23_36
.LBB23_35:
	addi r1, r25, 1
	add r3, r25, r21
	stb r3+0, r12
	add r25, r1, r0
	jal r0, .LBB23_42
.LBB23_36:
	addi r1, r12, -35
	bgtu r1, r20, .LBB23_38
.LBB23_37:
	sll r3, r16, r1
	and r3, r3, r23
	bne r3, r0, .LBB23_39
.LBB23_38:
	bne r12, r22, .LBB23_40
.LBB23_39:
	addi r3, r25, 1
	add r4, r25, r21
	stb r4+0, r12
	add r25, r3, r0
.LBB23_40:
	bgtu r1, r20, .LBB23_45
.LBB23_41:
	sll r1, r16, r1
	and r1, r1, r23
	beq r1, r0, .LBB23_45
.LBB23_42:
	ldw r1, r14+%lo(gd_flen)
	bge r18, r1, .LBB23_46
.LBB23_43:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r19, .LBB23_46
.LBB23_44:
	addi r4, r18, 1
	ble r25, r24, .LBB23_34
	jal r0, .LBB23_46
.LBB23_45:
	beq r12, r22, .LBB23_42
	jal r0, .LBB23_29
.LBB23_46:
	add r3, r25, r21
	stb r3+0, r0
	beq r25, r0, .LBB23_29
.LBB23_47:
	bne r18, r1, .LBB23_49
.LBB23_48:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
	addi r12, r0, 1
	jal r0, .LBB23_32
.LBB23_49:
	addi r12, r0, 1
	addi r16, r0, 45
	addi r19, r0, 43
	addi r20, r0, 15
	lui r21, %hi(gd_subs)
	addi r21, r21, %lo(gd_subs)
	addi r22, r0, 10
.LBB23_50:
	addi r24, r18, 1
	bge r24, r1, .LBB23_54
.LBB23_51:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r24
	ldbu r3, r3+0
	beq r3, r16, .LBB23_53
.LBB23_52:
	add r23, r12, r0
	bne r3, r19, .LBB23_55
.LBB23_53:
	addi r24, r18, 2
	sne r23, r3, r16
	jal r0, .LBB23_55
.LBB23_54:
	add r23, r12, r0
.LBB23_55:
	bge r24, r1, .LBB23_29
.LBB23_56:
	ldw r1, r15+%lo(gd_field)
	add r26, r0, r0
	add r25, r0, r0
.LBB23_57:
	add r1, r1, r24
	add r1, r1, r26
	ldbu r3, r1+0
	jal r31, isdigit
	beq r1, r0, .LBB23_61
.LBB23_58:
	beq r26, r22, .LBB23_29
.LBB23_59:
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
	blt r18, r4, .LBB23_57
.LBB23_60:
	add r26, r12, r0
	jal r0, .LBB23_62
.LBB23_61:
	add r18, r24, r26
.LBB23_62:
	beq r26, r0, .LBB23_29
.LBB23_63:
	ldw r1, r17+%lo(gd_nsub)
	bgt r1, r20, .LBB23_29
.LBB23_64:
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
	bge r18, r1, .LBB23_29
.LBB23_65:
	ldw r3, r15+%lo(gd_field)
	add r3, r3, r18
	ldbu r3, r3+0
	beq r3, r13, .LBB23_50
.LBB23_66:
	addi r4, r0, 41
	bne r3, r4, .LBB23_29
.LBB23_67:
	addi r3, r18, 1
	bne r3, r1, .LBB23_29
	jal r0, .LBB23_48
.LBB23_68:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.134)
	addi r4, r4, %lo(.L.str.134)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end23:
	.size	pli_get_data_name, .Lfunc_end23-pli_get_data_name
                                        # -- End function
	.globl	pli_gd_is                       # -- Begin function pli_gd_is
	.p2align	2
	.type	pli_gd_is,@function
pli_gd_is:                              # @pli_gd_is
# %bb.0:
	add r1, r3, r0
	lui r3, %hi(gd_nsub)
	ldw r3, r3+%lo(gd_nsub)
	bne r3, r4, .LBB24_2
.LBB24_1:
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
	jal r0, .LBB24_3
.LBB24_2:
	add r1, r0, r0
.LBB24_3:
	jalr r0, r31, 0
.Lfunc_end24:
	.size	pli_gd_is, .Lfunc_end24-pli_gd_is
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
.Lfunc_end25:
	.size	pli_gd_sub, .Lfunc_end25-pli_gd_sub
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
.Lfunc_end26:
	.size	pli_datafield, .Lfunc_end26-pli_datafield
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
	beq r1, r0, .LBB27_2
.LBB27_1:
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
.LBB27_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end27:
	.size	pli_sfile_in, .Lfunc_end27-pli_sfile_in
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
.Lfunc_end28:
	.size	pli_sfile_out, .Lfunc_end28-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+176
	jalr r0, r31, 0
.Lfunc_end29:
	.size	pli_sfile_len, .Lfunc_end29-pli_sfile_len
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
	beq r4, r0, .LBB30_9
.LBB30_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB30_10
.LBB30_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB30_12
.LBB30_3:
	add r4, r1, r13
	bge r3, r4, .LBB30_12
.LBB30_4:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB30_5:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB30_5
.LBB30_6:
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
	ble r1, r11, .LBB30_14
.LBB30_7:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB30_8:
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
	bgt r1, r11, .LBB30_8
	jal r0, .LBB30_14
.LBB30_9:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	jal r0, .LBB30_14
.LBB30_10:
	addi r12, r0, 10
.LBB30_11:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB30_11
	jal r0, .LBB30_14
.LBB30_12:
	addi r12, r0, 10
.LBB30_13:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB30_13
.LBB30_14:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end30:
	.size	pli_put_skip, .Lfunc_end30-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+168
	addi r5, r0, 2
	bne r1, r5, .LBB31_3
.LBB31_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+176
	ldw r5, r3+180
	bge r1, r5, .LBB31_4
.LBB31_2:
	ldw r5, r3+172
	addi r6, r1, 1
	stw r3+176, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB31_7
.LBB31_3:
	ldw r1, r3+84
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB31_4:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.135)
	addi r7, r7, %lo(.L.str.135)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB31_7
.LBB31_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB31_6:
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
	bgt r1, r11, .LBB31_6
.LBB31_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end31:
	.size	put_char, .Lfunc_end31-put_char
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
	bne r1, r3, .LBB32_3
.LBB32_1:
	ldw r1, r11+176
	ldw r3, r11+180
	bge r1, r3, .LBB32_5
.LBB32_2:
	ldw r3, r11+172
	addi r4, r1, 1
	stw r11+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB32_4
.LBB32_3:
	ldw r4, r11+84
	addi r3, r0, 12
	jal r31, putc
.LBB32_4:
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
.LBB32_5:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.135)
	addi r7, r7, %lo(.L.str.135)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB32_4
.LBB32_6:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB32_7:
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
	bgt r1, r12, .LBB32_7
	jal r0, .LBB32_4
.Lfunc_end32:
	.size	pli_put_page, .Lfunc_end32-pli_put_page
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
	bne r3, r0, .LBB33_3
.LBB33_1:
	bne r4, r1, .LBB33_3
.LBB33_2:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB33_3:
	ldw r3, r11+16
	ble r4, r1, .LBB33_6
.LBB33_4:
	bgt r4, r3, .LBB33_7
.LBB33_5:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_skip
.LBB33_6:
	bgt r3, r1, .LBB33_9
.LBB33_7:
	ble r4, r3, .LBB33_14
.LBB33_8:
	blt r3, r1, .LBB33_14
.LBB33_9:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB33_10:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB33_10
.LBB33_11:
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
	ble r1, r11, .LBB33_2
.LBB33_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB33_13:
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
	bgt r1, r11, .LBB33_13
	jal r0, .LBB33_2
.LBB33_14:
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_page
.Lfunc_end33:
	.size	pli_put_line, .Lfunc_end33-pli_put_line
                                        # -- End function
	.globl	pli_put_list_end                # -- Begin function pli_put_list_end
	.p2align	2
	.type	pli_put_list_end,@function
pli_put_list_end:                       # @pli_put_list_end
# %bb.0:
	addi r4, r0, 32
	jal r0, out_symbol
.Lfunc_end34:
	.size	pli_put_list_end, .Lfunc_end34-pli_put_list_end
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
	beq r1, r3, .LBB35_16
.LBB35_1:
	ldw r1, r11+20
	beq r1, r0, .LBB35_14
.LBB35_2:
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
	jal r0, .LBB35_4
.LBB35_3:
	ldw r1, r11+20
	beq r1, r0, .LBB35_14
.LBB35_4:
	ldw r1, r11+0
	bne r1, r0, .LBB35_7
.LBB35_5:
	ldw r3, r11+4
	bne r3, r20, .LBB35_7
.LBB35_6:
	ldw r3, r11+124
	beq r3, r0, .LBB35_12
.LBB35_7:
	ldw r3, r11+12
	blt r1, r3, .LBB35_16
.LBB35_8:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB35_15
.LBB35_9:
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
.LBB35_10:
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB35_3
.LBB35_11:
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
	jal r0, .LBB35_10
.LBB35_12:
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
	ble r1, r19, .LBB35_3
.LBB35_13:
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
	bgt r1, r19, .LBB35_13
	jal r0, .LBB35_3
.LBB35_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB35_16
.LBB35_15:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB35_16:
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
.Lfunc_end35:
	.size	out_symbol, .Lfunc_end35-out_symbol
                                        # -- End function
	.globl	pli_put_data                    # -- Begin function pli_put_data
	.p2align	2
	.type	pli_put_data,@function
pli_put_data:                           # @pli_put_data
# %bb.0:
	addi r1, r0, 1
	stw r3+60, r1
	ldw r4, r3+20
	beq r4, r0, .LBB36_5
.LBB36_1:
	ldw r4, r3+24
	blt r4, r1, .LBB36_8
.LBB36_2:
	ldw r5, r3+0
	addi r6, r3, 28
.LBB36_3:
	ldw r7, r6+0
	addi r7, r7, -1
	beq r5, r7, .LBB36_6
.LBB36_4:
	addi r6, r6, 4
	addi r4, r4, -1
	bne r4, r0, .LBB36_3
	jal r0, .LBB36_8
.LBB36_5:
	ldw r4, r3+0
	addi r5, r0, 0
	sgt r4, r4, r5
	jal r0, .LBB36_7
.LBB36_6:
	add r4, r0, r0
.LBB36_7:
	stw r3+60, r4
.LBB36_8:
	stw r3+64, r1
	jalr r0, r31, 0
.Lfunc_end36:
	.size	pli_put_data, .Lfunc_end36-pli_put_data
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB37_5
.LBB37_1:
	ldw r1, r3+24
	blt r1, r4, .LBB37_8
.LBB37_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB37_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB37_6
.LBB37_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB37_3
	jal r0, .LBB37_8
.LBB37_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB37_7
.LBB37_6:
	add r1, r0, r0
.LBB37_7:
	stw r3+60, r1
.LBB37_8:
	jalr r0, r31, 0
.Lfunc_end37:
	.size	pli_put_list, .Lfunc_end37-pli_put_list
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
	blt r12, r15, .LBB38_7
.LBB38_1:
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
	beq r12, r15, .LBB38_6
.LBB38_2:
	addi r1, r0, 583
	bgt r16, r1, .LBB38_6
.LBB38_3:
	addi r18, r13, 4
	addi r19, r0, 2
	lui r13, %hi(.L.str.8)
	addi r13, r13, %lo(.L.str.8)
	lui r14, %hi(.L.str.9)
	addi r14, r14, %lo(.L.str.9)
	addi r20, r0, 584
.LBB38_4:
	addi r1, sp, 16
	add r3, r1, r16
	sub r4, r17, r16
	ldw r7, r18+0
	add r5, r13, r0
	add r6, r14, r0
	jal r31, snprintf
	add r16, r1, r16
	bge r19, r12, .LBB38_6
.LBB38_5:
	addi r19, r19, 1
	addi r18, r18, 4
	blt r16, r20, .LBB38_4
.LBB38_6:
	addi r14, r16, 1
	addi r1, sp, 16
	add r1, r1, r16
	addi r3, r0, 41
	stb r1+0, r3
.LBB38_7:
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
.Lfunc_end38:
	.size	pli_put_data_name, .Lfunc_end38-pli_put_data_name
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
	beq r1, r0, .LBB39_3
.LBB39_1:
	stw r13+68, r0
	addi r1, r0, 1
	blt r11, r1, .LBB39_12
.LBB39_2:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB39_2
	jal r0, .LBB39_12
.LBB39_3:
	ldw r1, r13+164
	addi r1, r1, 1
	stw r13+164, r1
	ldw r1, r13+20
	ldw r4, r13+60
	beq r1, r0, .LBB39_5
.LBB39_4:
	add r3, r13, r0
	jal r31, tab
	jal r0, .LBB39_7
.LBB39_5:
	beq r4, r0, .LBB39_7
.LBB39_6:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
.LBB39_7:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB39_10
.LBB39_8:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB39_10
.LBB39_9:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB39_10:
	blt r11, r14, .LBB39_12
.LBB39_11:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB39_11
.LBB39_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end39:
	.size	put_item, .Lfunc_end39-put_item
                                        # -- End function
	.globl	pli_put_data_pic                # -- Begin function pli_put_data_pic
	.p2align	2
	.type	pli_put_data_pic,@function
pli_put_data_pic:                       # @pli_put_data_pic
# %bb.0:
	jal r0, put_item
.Lfunc_end40:
	.size	pli_put_data_pic, .Lfunc_end40-pli_put_data_pic
                                        # -- End function
	.globl	pli_put_text                    # -- Begin function pli_put_text
	.p2align	2
	.type	pli_put_text,@function
pli_put_text:                           # @pli_put_text
# %bb.0:
	jal r0, put_item
.Lfunc_end41:
	.size	pli_put_text, .Lfunc_end41-pli_put_text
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
.Lfunc_end42:
	.size	pli_put_data_end, .Lfunc_end42-pli_put_data_end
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
	beq r1, r0, .LBB43_2
.LBB43_1:
	ldw r1, r11+64
	beq r1, r0, .LBB43_9
.LBB43_2:
	slli r1, r5, 1
	addi r3, r1, 3
	jal r31, malloc
	add r14, r1, r0
	addi r1, r0, 39
	stb r14+0, r1
	addi r3, r0, 1
	blt r13, r3, .LBB43_8
.LBB43_3:
	addi r3, r0, 1
	jal r0, .LBB43_6
.LBB43_4:
	addi r3, r3, 2
	add r4, r14, r4
	stb r4+0, r1
.LBB43_5:
	addi r13, r13, -1
	addi r12, r12, 1
	beq r13, r0, .LBB43_8
.LBB43_6:
	ldbu r5, r12+0
	addi r4, r3, 1
	add r6, r14, r3
	stb r6+0, r5
	beq r5, r1, .LBB43_4
.LBB43_7:
	add r3, r4, r0
	jal r0, .LBB43_5
.LBB43_8:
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
.LBB43_9:
	add r3, r11, r0
	add r4, r12, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, put_item
.Lfunc_end43:
	.size	pli_put_char, .Lfunc_end43-pli_put_char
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
.Lfunc_end44:
	.size	pli_put_bit1, .Lfunc_end44-pli_put_bit1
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
.Lfunc_end45:
	.size	pli_fix2char, .Lfunc_end45-pli_fix2char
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
.LBB46_1:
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
	bne r14, r0, .LBB46_1
.LBB46_2:
	blt r7, r0, .LBB46_15
.LBB46_3:
	bgt r7, r6, .LBB46_15
.LBB46_4:
	addi r9, r4, -1
	bge r9, r7, .LBB46_8
.LBB46_5:
	add r10, r8, r4
	addi r1, r7, 1
	sub r4, r7, r4
	addi r4, r4, 1
	addi lr, r0, 48
.LBB46_6:
	stb r10+0, lr
	addi r4, r4, -1
	addi r10, r10, 1
	bne r4, r0, .LBB46_6
.LBB46_7:
	add r4, r1, r0
.LBB46_8:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB46_11
.LBB46_9:
	addi r10, r0, 32
	add lr, r3, r0
	add r11, r1, r0
.LBB46_10:
	stb lr+0, r10
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB46_10
.LBB46_11:
	beq r7, r0, .LBB46_27
.LBB46_12:
	addi r10, r3, 2
	add lr, r7, r0
.LBB46_13:
	ldbu r11, r8+0
	add r12, r10, r6
	stb r12+0, r11
	addi r6, r6, -1
	addi lr, lr, -1
	addi r8, r8, 1
	bne lr, r0, .LBB46_13
.LBB46_14:
	addi r8, r6, 1
	add r6, r3, r6
	addi r10, r0, 46
	stb r6+2, r10
	blt r7, r4, .LBB46_28
	jal r0, .LBB46_30
.LBB46_15:
	srai r8, r7, 31
	xor lr, r7, r8
	sub r13, lr, r8
	add lr, r3, r6
	addi r8, r0, 10
	addi r12, sp, 28
	add r11, r0, r0
.LBB46_16:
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
	bgtu r14, r10, .LBB46_16
.LBB46_17:
	add r1, r6, r11
	addi r1, r1, 3
	addi r8, r0, 1
	blt r1, r8, .LBB46_20
.LBB46_18:
	addi r10, r0, 32
	add r13, r0, r0
.LBB46_19:
	add r14, r3, r13
	stb r14+0, r10
	addi r13, r13, 1
	bne r1, r13, .LBB46_19
.LBB46_20:
	addi r10, r11, -1
	addi r3, r0, -1
.LBB46_21:
	ldbu r13, r12+0
	add r14, lr, r11
	stb r14+2, r13
	addi r11, r11, -1
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r3, .LBB46_21
.LBB46_22:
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
.LBB46_23:
	add lr, r9, r10
	ldbu lr, lr+0
	stb r7+0, lr
	addi r10, r10, 1
	addi r6, r6, -1
	addi r7, r7, -1
	bne r4, r10, .LBB46_23
.LBB46_24:
	bgt r5, r3, .LBB46_33
.LBB46_25:
	blt r6, r8, .LBB46_33
.LBB46_26:
	addi r3, r0, 45
	stb r7+0, r3
	jal r0, .LBB46_33
.LBB46_27:
	addi r8, r6, 2
	bge r7, r4, .LBB46_30
.LBB46_28:
	xor r4, r7, r9
	sgt r6, r7, r9
	sub r6, r0, r6
	and r4, r4, r6
	xor r4, r9, r4
	sub r4, r4, r7
	addi r4, r4, 1
	addi r6, sp, 36
	add r6, r6, r7
.LBB46_29:
	add r7, r8, r0
	ldbu r9, r6+0
	addi r8, r8, -1
	add r7, r3, r7
	stb r7+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	bne r4, r0, .LBB46_29
.LBB46_30:
	addi r4, r0, -1
	bgt r5, r4, .LBB46_33
.LBB46_31:
	blt r8, r0, .LBB46_33
.LBB46_32:
	add r3, r3, r8
	addi r4, r0, 45
	stb r3+0, r4
.LBB46_33:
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
.Lfunc_end46:
	.size	fix_chars, .Lfunc_end46-fix_chars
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
.Lfunc_end47:
	.size	pli_put_fixed, .Lfunc_end47-pli_put_fixed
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
	beq r5, r0, .LBB48_4
.LBB48_1:
	addi r6, r6, -1
	addi r10, r0, 1
	add r7, r0, r0
.LBB48_2:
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
	bgtu lr, r10, .LBB48_2
.LBB48_3:
	addi r5, r7, 1
	jal r0, .LBB48_5
.LBB48_4:
	addi r5, r0, 1
.LBB48_5:
	addi r1, r1, 12
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r16, r3, r5
	stw sp+1040, r16
	beq r3, r0, .LBB48_11
.LBB48_6:
	addi r3, r0, 9
	add r5, r1, r0
	add r6, r16, r0
.LBB48_7:
	ldbu r7, r5+0
	sgtu r10, r7, r3
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r5+0, r7
	addi r6, r6, -1
	addi r5, r5, 1
	bne r6, r0, .LBB48_7
.LBB48_8:
	addi r3, sp, 1036
	addi r3, r3, 11
	addi r5, r0, 1
.LBB48_9:
	add r6, r16, r0
	add r7, r3, r16
	ldbu r7, r7+0
	bne r7, r0, .LBB48_12
.LBB48_10:
	addi r16, r6, -1
	stw sp+1040, r16
	bgtu r6, r5, .LBB48_9
.LBB48_11:
	stw sp+1036, r0
	add r20, r0, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB48_25
	jal r0, .LBB48_13
.LBB48_12:
	add r16, r6, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB48_25
.LBB48_13:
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
	beq r6, r0, .LBB48_17
.LBB48_14:
	addi r7, r8, -1
	addi r10, r0, 1
	add r8, r0, r0
.LBB48_15:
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
	bgtu lr, r10, .LBB48_15
.LBB48_16:
	addi r6, r8, 1
	jal r0, .LBB48_18
.LBB48_17:
	addi r6, r0, 1
.LBB48_18:
	xor r7, r6, r5
	slt r6, r6, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r5, r6
	stw sp+948, r6
	beq r5, r0, .LBB48_24
.LBB48_19:
	addi r4, r4, 12
	addi r5, r0, 9
	add r7, r6, r0
.LBB48_20:
	ldbu r8, r4+0
	sgtu r10, r8, r5
	sub r10, r0, r10
	and r10, r8, r10
	xor r8, r8, r10
	stb r4+0, r8
	addi r7, r7, -1
	addi r4, r4, 1
	bne r7, r0, .LBB48_20
.LBB48_21:
	addi r4, sp, 944
	addi r4, r4, 11
	addi r5, r0, 1
.LBB48_22:
	add r7, r6, r0
	add r6, r4, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB48_25
.LBB48_23:
	addi r6, r7, -1
	stw sp+948, r6
	bgtu r7, r5, .LBB48_22
.LBB48_24:
	stw sp+944, r0
	add r3, r0, r0
.LBB48_25:
	addi r4, r0, 12
	bgtu r14, r4, .LBB48_107
.LBB48_26:
	slli r4, r14, 2
	lui r5, %hi(.LJTI48_0)
	addi r5, r5, %lo(.LJTI48_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB48_27:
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
	bne r1, r3, .LBB48_100
.LBB48_28:
	addi r4, sp, 2047
	addi r3, r4, 289
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB48_84
.LBB48_29:
	addi r4, r0, 1
	blt r3, r4, .LBB48_33
.LBB48_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB48_31:
	addi r6, sp, 2047
	addi r5, r6, 289
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB48_97
.LBB48_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB48_31
.LBB48_33:
	add r3, r0, r0
	jal r0, .LBB48_99
.LBB48_34:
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
	bne r1, r0, .LBB48_38
.LBB48_35:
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
	ble r1, r14, .LBB48_38
.LBB48_36:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB48_37:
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
	bgt r1, r14, .LBB48_37
.LBB48_38:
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
	blt r4, r3, .LBB48_41
.LBB48_39:
	ldw r3, sp+1864
	beq r3, r1, .LBB48_41
.LBB48_40:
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
.LBB48_41:
	addi r3, sp, 1960
	addi r1, sp, 2047
	addi r4, r1, 193
	addi r5, r0, 92
	jal r31, memcpy
	jal r0, .LBB48_109
.LBB48_42:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	add r16, r9, r0
	jal r31, memcpy
	ldw r1, sp+1968
	ble r1, r16, .LBB48_109
.LBB48_43:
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
	jal r0, .LBB48_109
.LBB48_44:
	ldw r7, sp+948
	add r6, r7, r16
	xori r4, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r5, r4, 80
	addi r4, r0, 1
	blt r6, r4, .LBB48_47
.LBB48_45:
	addi r8, sp, 1128
	add r9, r5, r0
.LBB48_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB48_46
.LBB48_47:
	blt r16, r4, .LBB48_54
.LBB48_48:
	addi r8, sp, 944
	blt r7, r4, .LBB48_54
.LBB48_49:
	addi r8, r8, 12
	addi r9, sp, 1128
	add r10, r0, r0
	jal r0, .LBB48_51
.LBB48_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r16, .LBB48_54
.LBB48_51:
	add lr, r1, r10
	add r17, r9, r0
	add r18, r0, r0
.LBB48_52:
	add r21, r10, r18
	bge r21, r5, .LBB48_50
.LBB48_53:
	ldbu r21, lr+0
	add r22, r8, r18
	ldbu r22, r22+0
	mul r21, r22, r21
	ldw r22, r17+0
	add r21, r21, r22
	stw r17+0, r21
	addi r18, r18, 1
	addi r17, r17, 4
	bne r7, r18, .LBB48_52
	jal r0, .LBB48_50
.LBB48_54:
	blt r6, r4, .LBB48_91
.LBB48_55:
	addi r1, sp, 1128
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB48_57
.LBB48_56:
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
	beq r5, r9, .LBB48_85
.LBB48_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB48_56
.LBB48_58:
	srli r16, lr, 31
	srai r17, lr, 2
	add r16, r17, r16
	ldw r17, r1+0
	add r16, r17, r16
	stw r1+0, r16
	jal r0, .LBB48_56
.LBB48_59:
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
	bne r1, r0, .LBB48_63
.LBB48_60:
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
	ble r1, r14, .LBB48_63
.LBB48_61:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB48_62:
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
	bgt r1, r14, .LBB48_62
.LBB48_63:
	addi r3, sp, 2047
	ldw r1, r3+201
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+105
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+105, r0
	stw r1+201, r0
	blt r4, r0, .LBB48_93
.LBB48_64:
	addi r3, r1, 97
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+105, r0
	jal r0, .LBB48_94
.LBB48_65:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r20, r1
	sgt r1, r16, r1
	and r1, r3, r1
	stw sp+1960, r1
	jal r0, .LBB48_109
.LBB48_66:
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
	jal r0, .LBB48_68
.LBB48_67:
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
.LBB48_68:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB48_109
.LBB48_69:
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
	bne r1, r3, .LBB48_88
.LBB48_70:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB48_95
.LBB48_71:
	addi r4, r0, 1
	blt r3, r4, .LBB48_75
.LBB48_72:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB48_73:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB48_104
.LBB48_74:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB48_73
.LBB48_75:
	add r3, r0, r0
	jal r0, .LBB48_106
.LBB48_76:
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
	bne r1, r3, .LBB48_90
.LBB48_77:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB48_96
.LBB48_78:
	addi r4, r0, 1
	blt r3, r4, .LBB48_82
.LBB48_79:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB48_80:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB48_119
.LBB48_81:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB48_80
.LBB48_82:
	add r3, r0, r0
	jal r0, .LBB48_121
.LBB48_83:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1960, r0
	jal r0, .LBB48_109
.LBB48_84:
	slt r3, r3, r4
	jal r0, .LBB48_98
.LBB48_85:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	addi r1, sp, 1960
	addi r1, r1, 11
.LBB48_86:
	add r3, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB48_103
.LBB48_87:
	addi r5, r3, -1
	stw sp+1964, r5
	bgtu r3, r4, .LBB48_86
	jal r0, .LBB48_92
.LBB48_88:
	beq r1, r0, .LBB48_107
.LBB48_89:
	addi r3, sp, 1960
	addi r4, sp, 944
	jal r0, .LBB48_108
.LBB48_90:
	bne r1, r0, .LBB48_107
	jal r0, .LBB48_89
.LBB48_91:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	bne r6, r0, .LBB48_103
.LBB48_92:
	stw sp+1960, r0
	bne r14, r19, .LBB48_109
	jal r0, .LBB48_118
.LBB48_93:
	sub r4, r0, r4
	addi r3, r1, 193
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+201, r0
.LBB48_94:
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
	jal r0, .LBB48_109
.LBB48_95:
	slt r3, r3, r4
	jal r0, .LBB48_105
.LBB48_96:
	slt r3, r3, r4
	jal r0, .LBB48_120
.LBB48_97:
	sltu r3, r5, r6
.LBB48_98:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB48_99:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB48_103
.LBB48_100:
	addi r1, r0, 9
	sne r1, r14, r1
	addi r3, r0, 0
	sne r3, r20, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB48_102
.LBB48_101:
	addi r4, r0, 10
	seq r4, r14, r4
	and r3, r4, r3
	beq r3, r0, .LBB48_103
.LBB48_102:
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
.LBB48_103:
	bne r14, r19, .LBB48_109
	jal r0, .LBB48_118
.LBB48_104:
	sltu r3, r5, r6
.LBB48_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB48_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB48_89
.LBB48_107:
	addi r3, sp, 1960
	addi r4, sp, 1036
.LBB48_108:
	addi r5, r0, 92
	jal r31, memcpy
	beq r14, r19, .LBB48_118
.LBB48_109:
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
	blt r1, r3, .LBB48_113
.LBB48_110:
	addi r4, sp, 1128
	addi r4, r4, 11
.LBB48_111:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB48_114
.LBB48_112:
	addi r1, r5, -1
	stw sp+1132, r1
	bgtu r5, r3, .LBB48_111
.LBB48_113:
	andi r3, r11, 255
	bgt r1, r3, .LBB48_115
	jal r0, .LBB48_118
.LBB48_114:
	add r1, r5, r0
	andi r3, r11, 255
	ble r1, r3, .LBB48_118
.LBB48_115:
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
	ble r1, r13, .LBB48_118
.LBB48_116:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB48_117:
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
	bgt r1, r13, .LBB48_117
.LBB48_118:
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
.LBB48_119:
	sltu r3, r5, r6
.LBB48_120:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB48_121:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB48_89
	jal r0, .LBB48_107
.Lfunc_end48:
	.size	pli_dec, .Lfunc_end48-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI48_0,@object
.LJTI48_0:
	.word	.LBB48_66
	.word	.LBB48_67
	.word	.LBB48_44
	.word	.LBB48_59
	.word	.LBB48_34
	.word	.LBB48_69
	.word	.LBB48_76
	.word	.LBB48_65
	.word	.LBB48_83
	.word	.LBB48_27
	.word	.LBB48_27
	.word	.LBB48_27
	.word	.LBB48_42
	.size	.LJTI48_0, 52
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
	beq r4, r0, .LBB49_2
.LBB49_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB49_2:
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
	bne r3, r5, .LBB49_13
.LBB49_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB49_25
.LBB49_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB49_5:
	add r13, r14, r0
	bge r14, r4, .LBB49_8
.LBB49_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB49_9
.LBB49_7:
	add r15, r0, r0
	jal r0, .LBB49_10
.LBB49_8:
	add r14, r0, r0
	bge r13, r1, .LBB49_7
.LBB49_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB49_10:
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
	bne r15, r0, .LBB49_12
.LBB49_11:
	bleu r13, lr, .LBB49_5
.LBB49_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB49_44
.LBB49_13:
	bne r4, r1, .LBB49_18
.LBB49_14:
	addi r6, r0, 1
	blt r4, r6, .LBB49_31
.LBB49_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB49_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB49_30
.LBB49_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB49_16
	jal r0, .LBB49_31
.LBB49_18:
	bge r4, r1, .LBB49_31
.LBB49_19:
	addi r3, r0, 1
	blt r1, r3, .LBB49_42
.LBB49_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB49_23
.LBB49_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB49_22:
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
	beq r1, r10, .LBB49_26
.LBB49_23:
	blt r10, r4, .LBB49_21
.LBB49_24:
	add r12, r0, r0
	jal r0, .LBB49_22
.LBB49_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB49_44
.LBB49_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB49_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB49_43
.LBB49_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB49_27
.LBB49_29:
	add r3, r5, r0
	jal r0, .LBB49_44
.LBB49_30:
	bltu r8, r9, .LBB49_19
.LBB49_31:
	addi r5, r0, 1
	blt r4, r5, .LBB49_41
.LBB49_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB49_35
.LBB49_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB49_34:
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
	beq r4, r10, .LBB49_37
.LBB49_35:
	blt r10, r1, .LBB49_33
.LBB49_36:
	add r12, r0, r0
	jal r0, .LBB49_34
.LBB49_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB49_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB49_44
.LBB49_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB49_38
.LBB49_40:
	add r1, r4, r0
	jal r0, .LBB49_44
.LBB49_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB49_44
.LBB49_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB49_44
.LBB49_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB49_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB49_48
.LBB49_45:
	addi r4, r11, 11
.LBB49_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB49_50
.LBB49_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB49_46
	jal r0, .LBB49_49
.LBB49_48:
	bne r1, r0, .LBB49_50
.LBB49_49:
	stw r11+0, r0
.LBB49_50:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end49:
	.size	dec_addsub, .Lfunc_end49-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB50_5
.LBB50_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB50_4
.LBB50_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB50_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB50_3
.LBB50_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB50_14
.LBB50_5:
	bge r1, r4, .LBB50_15
.LBB50_6:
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
	blt r5, r6, .LBB50_9
.LBB50_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB50_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB50_8
.LBB50_9:
	blt r1, r6, .LBB50_12
.LBB50_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB50_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB50_11
.LBB50_12:
	ldw r5, r3+4
	ble r5, r0, .LBB50_20
.LBB50_13:
	add r5, r5, r1
.LBB50_14:
	stw r3+4, r5
	jal r0, .LBB50_16
.LBB50_15:
	ldw r5, r3+4
.LBB50_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB50_21
.LBB50_17:
	addi r4, r3, 11
.LBB50_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB50_23
.LBB50_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB50_18
	jal r0, .LBB50_22
.LBB50_20:
	stw r3+8, r4
.LBB50_21:
	bne r5, r0, .LBB50_23
.LBB50_22:
	stw r3+0, r0
.LBB50_23:
	jalr r0, r31, 0
.Lfunc_end50:
	.size	dec_rescale, .Lfunc_end50-dec_rescale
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
	jal r0, .LBB51_3
.LBB51_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB51_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB51_5
.LBB51_3:
	blt r5, r3, .LBB51_1
.LBB51_4:
	add r6, r0, r0
	jal r0, .LBB51_2
.LBB51_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB51_7
.LBB51_6:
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
	ble r6, r0, .LBB51_15
.LBB51_7:
	add r6, r8, r0
	bne r8, r3, .LBB51_6
.LBB51_8:
	beq r14, r0, .LBB51_13
.LBB51_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB51_10:
	beq r8, r0, .LBB51_12
.LBB51_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB51_10
.LBB51_12:
	sne r8, r9, r5
	jal r0, .LBB51_14
.LBB51_13:
	add r8, r0, r0
.LBB51_14:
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
	bgt r6, r0, .LBB51_7
.LBB51_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end51:
	.size	dec_pack, .Lfunc_end51-dec_pack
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
	beq r9, r0, .LBB52_4
.LBB52_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB52_2:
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
	bgtu r11, lr, .LBB52_2
.LBB52_3:
	addi r3, r10, 1
	jal r0, .LBB52_5
.LBB52_4:
	addi r3, r0, 1
.LBB52_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB52_11
.LBB52_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB52_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB52_7
.LBB52_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB52_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB52_12
.LBB52_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB52_9
.LBB52_11:
	stw sp+16, r0
.LBB52_12:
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
	beq r7, r0, .LBB52_16
.LBB52_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB52_14:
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
	bgtu r8, r6, .LBB52_14
.LBB52_15:
	addi r4, r5, 1
	jal r0, .LBB52_17
.LBB52_16:
	addi r4, r0, 1
.LBB52_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB52_23
.LBB52_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB52_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB52_19
.LBB52_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB52_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB52_24
.LBB52_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB52_21
.LBB52_23:
	stw sp+112, r0
.LBB52_24:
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
	bne r1, r3, .LBB52_31
.LBB52_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB52_32
.LBB52_26:
	addi r4, r0, 1
	blt r3, r4, .LBB52_30
.LBB52_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB52_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB52_33
.LBB52_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB52_28
.LBB52_30:
	add r3, r0, r0
	jal r0, .LBB52_35
.LBB52_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB52_36
.LBB52_32:
	slt r3, r3, r4
	jal r0, .LBB52_34
.LBB52_33:
	sltu r3, r5, r6
.LBB52_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB52_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB52_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end52:
	.size	pli_dec_cmp, .Lfunc_end52-pli_dec_cmp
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
	beq r5, r0, .LBB53_4
.LBB53_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB53_2:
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
	bgtu r8, r7, .LBB53_2
.LBB53_3:
	addi r3, r6, 1
	jal r0, .LBB53_5
.LBB53_4:
	addi r3, r0, 1
.LBB53_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB53_11
.LBB53_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB53_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB53_7
.LBB53_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB53_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB53_12
.LBB53_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB53_9
.LBB53_11:
	stw sp+20, r0
.LBB53_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB53_15
.LBB53_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB53_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB53_14
	jal r0, .LBB53_16
.LBB53_15:
	add r4, r0, r0
.LBB53_16:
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
.Lfunc_end53:
	.size	pli_dec2int, .Lfunc_end53-pli_dec2int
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
	beq r5, r0, .LBB54_3
.LBB54_1:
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
.LBB54_2:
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
	bne r13, r0, .LBB54_2
.LBB54_3:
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
.Lfunc_end54:
	.size	pli_int2dec, .Lfunc_end54-pli_int2dec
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
	ble r14, r7, .LBB55_13
.LBB55_1:
	addi r3, r0, 31
	sgtu r3, r14, r3
	sub r3, r0, r3
	beq r14, r0, .LBB55_6
.LBB55_2:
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
.LBB55_3:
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
	bne r10, r0, .LBB55_3
.LBB55_4:
	addi r4, sp, 52
	addi r4, r4, 12
	addi r5, sp, 20
	addi r5, r5, -1
	addi r6, r0, 1
	add r7, r14, r0
.LBB55_5:
	add r8, r7, r0
	addi r7, r7, -1
	add r9, r5, r8
	ldbu r9, r9+0
	ldw r10, sp+56
	addi lr, r10, 1
	stw sp+56, lr
	add r10, r4, r10
	stb r10+0, r9
	bgtu r8, r6, .LBB55_5
.LBB55_6:
	srl r1, r1, r14
	and r3, r1, r3
	xor r1, r1, r3
	beq r1, r0, .LBB55_9
.LBB55_7:
	addi r3, sp, 52
	addi r3, r3, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB55_8:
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
	bgtu r7, r6, .LBB55_8
.LBB55_9:
	stw sp+60, r14
	srli r1, r13, 31
	stw sp+52, r1
	ldw r3, sp+56
	addi r1, r0, 1
	blt r3, r1, .LBB55_20
.LBB55_10:
	addi r4, sp, 52
	addi r4, r4, 11
.LBB55_11:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB55_22
.LBB55_12:
	addi r3, r5, -1
	stw sp+56, r3
	bgtu r5, r1, .LBB55_11
	jal r0, .LBB55_21
.LBB55_13:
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
	beq r4, r0, .LBB55_16
.LBB55_14:
	addi r4, sp, 52
	addi r4, r4, 12
	lui r7, 838861
	addi r5, r7, -819
	addi r6, r0, -4
	addi r7, r7, -820
	addi r8, r0, 9
	addi r9, r0, 0
.LBB55_15:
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
	bne r14, r0, .LBB55_15
.LBB55_16:
	stw sp+60, r0
	srli r1, r13, 31
	stw sp+52, r1
	ldw r3, sp+56
	addi r1, r0, 1
	blt r3, r1, .LBB55_20
.LBB55_17:
	addi r4, sp, 52
	addi r4, r4, 11
.LBB55_18:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB55_22
.LBB55_19:
	addi r3, r5, -1
	stw sp+56, r3
	bgtu r5, r1, .LBB55_18
	jal r0, .LBB55_21
.LBB55_20:
	bne r3, r0, .LBB55_22
.LBB55_21:
	stw sp+52, r0
.LBB55_22:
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
.Lfunc_end55:
	.size	pli_bin2dec, .Lfunc_end55-pli_bin2dec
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
	beq r6, r0, .LBB56_4
.LBB56_1:
	addi r3, r3, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB56_2:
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
	bgtu r9, r8, .LBB56_2
.LBB56_3:
	addi r3, r7, 1
	jal r0, .LBB56_5
.LBB56_4:
	addi r3, r0, 1
.LBB56_5:
	xor r6, r3, r5
	slt r3, r3, r5
	sub r3, r0, r3
	and r3, r6, r3
	xor r3, r5, r3
	stw sp+20, r3
	beq r5, r0, .LBB56_11
.LBB56_6:
	addi r4, r4, 12
	addi r5, r0, 9
	add r6, r3, r0
.LBB56_7:
	ldbu r7, r4+0
	sgtu r8, r7, r5
	sub r8, r0, r8
	and r8, r7, r8
	xor r7, r7, r8
	stb r4+0, r7
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB56_7
.LBB56_8:
	addi r4, sp, 16
	addi r4, r4, 11
	addi r5, r0, 1
.LBB56_9:
	add r6, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB56_21
.LBB56_10:
	addi r3, r6, -1
	stw sp+20, r3
	bgtu r6, r5, .LBB56_9
.LBB56_11:
	stw sp+16, r0
	addi r4, r0, -1
	ble r1, r4, .LBB56_22
.LBB56_12:
	ble r3, r1, .LBB56_23
.LBB56_13:
	addi r4, sp, 16
	addi r6, r4, 11
	addi r7, r0, 10
	add r8, r3, r0
	add r5, r0, r0
	add r4, r0, r0
.LBB56_14:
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
	bgt r9, r1, .LBB56_14
.LBB56_15:
	addi r10, r0, 1
	blt r1, r10, .LBB56_24
.LBB56_16:
	addi r6, sp, 16
	addi lr, r6, 11
	addi r12, r0, 1
	addi r13, r0, 10
	add r6, r12, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r0, .LBB56_19
.LBB56_17:
	add r1, lr, r14
	ldbu r1, r1+0
.LBB56_18:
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
	bleu r14, r12, .LBB56_25
.LBB56_19:
	add r14, r1, r0
	ble r1, r3, .LBB56_17
.LBB56_20:
	add r1, r0, r0
	jal r0, .LBB56_18
.LBB56_21:
	add r3, r6, r0
	addi r4, r0, -1
	bgt r1, r4, .LBB56_12
.LBB56_22:
	addi r3, sp, 16
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+20
	ldw r1, sp+24
	bgt r3, r1, .LBB56_13
.LBB56_23:
	add r5, r0, r0
	add r4, r0, r0
	addi r10, r0, 1
	bge r1, r10, .LBB56_16
.LBB56_24:
	add r8, r0, r0
	add r9, r0, r0
	add r6, r10, r0
	add r7, r0, r0
.LBB56_25:
	blt r11, r10, .LBB56_28
.LBB56_26:
	add r1, r11, r0
.LBB56_27:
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
	bne r1, r0, .LBB56_27
.LBB56_28:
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
.Lfunc_end56:
	.size	pli_dec2bin, .Lfunc_end56-pli_dec2bin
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
	beq r3, r0, .LBB57_4
.LBB57_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB57_2:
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
	bgtu r7, r6, .LBB57_2
.LBB57_3:
	addi r3, r5, 1
	jal r0, .LBB57_5
.LBB57_4:
	addi r3, r0, 1
.LBB57_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB57_11
.LBB57_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB57_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB57_7
.LBB57_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB57_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB57_12
.LBB57_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB57_9
.LBB57_11:
	stw sp+24, r0
.LBB57_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB57_15
.LBB57_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB57_14:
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
	bgtu r8, r4, .LBB57_14
	jal r0, .LBB57_16
.LBB57_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB57_16:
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
.Lfunc_end57:
	.size	pli_dec2char, .Lfunc_end57-pli_dec2char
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
.Lfunc_end58:
	.size	pli_put_dec, .Lfunc_end58-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI59_0,@object
.LCPI59_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI59_0, 8
	.type	.LCPI59_1,@object
.LCPI59_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI59_1, 8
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
	beq r5, r0, .LBB59_4
.LBB59_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB59_2:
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
	bgtu r10, r9, .LBB59_2
.LBB59_3:
	addi r3, r8, 1
	jal r0, .LBB59_5
.LBB59_4:
	addi r3, r0, 1
.LBB59_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB59_11
.LBB59_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB59_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB59_7
.LBB59_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB59_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB59_12
.LBB59_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB59_9
.LBB59_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB59_13
.LBB59_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB59_13:
	lui r8, %hi(.LCPI59_0)
	addi r8, r8, %lo(.LCPI59_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB59_16
.LBB59_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI59_1)
	addi r9, r9, %lo(.LCPI59_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB59_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB59_15
.LBB59_16:
	blt r1, r8, .LBB59_19
.LBB59_17:
	lui r8, %hi(.LCPI59_1)
	addi r8, r8, %lo(.LCPI59_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB59_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB59_18
	jal r0, .LBB59_22
.LBB59_19:
	addi r4, r0, -1
	bgt r1, r4, .LBB59_22
.LBB59_20:
	lui r9, %hi(.LCPI59_1)
	addi r9, r9, %lo(.LCPI59_1)
	ldw r5, r9+4
	ldw r4, r9+0
.LBB59_21:
	fmul.d r6, r6, r4
	addi r9, r1, 1
	sltu r10, r9, r1
	add r1, r9, r0
	bne r10, r8, .LBB59_21
.LBB59_22:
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
.Lfunc_end59:
	.size	pli_dec2dbl, .Lfunc_end59-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI60_0,@object
.LCPI60_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI60_0, 8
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
	lui r1, %hi(.LCPI60_0)
	addi r1, r1, %lo(.LCPI60_0)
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
	blt r1, r4, .LBB60_11
.LBB60_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	add r3, r0, r0
.LBB60_2:
	addi r7, sp, 116
	add r7, r7, r4
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r8, r7, 255
	bgtu r8, r6, .LBB60_4
.LBB60_3:
	addi r8, r3, 1
	stw sp+28, r8
	add r3, r5, r3
	stb r3+0, r7
	ldw r3, sp+28
.LBB60_4:
	blt r4, r1, .LBB60_6
.LBB60_5:
	addi r4, r4, -1
	addi r7, r0, 80
	blt r3, r7, .LBB60_2
.LBB60_6:
	blt r3, r1, .LBB60_10
.LBB60_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB60_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB60_12
.LBB60_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB60_8
	jal r0, .LBB60_11
.LBB60_10:
	bne r3, r0, .LBB60_12
.LBB60_11:
	stw sp+24, r0
.LBB60_12:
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
.Lfunc_end60:
	.size	pli_dbl2dec, .Lfunc_end60-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI61_0,@object
.LCPI61_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI61_0, 8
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
	lui r1, %hi(.LCPI61_0)
	addi r1, r1, %lo(.LCPI61_0)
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
	beq r1, r0, .LBB61_2
.LBB61_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB61_3
.LBB61_2:
	add r1, r0, r0
.LBB61_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB61_9
.LBB61_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB61_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB61_7
.LBB61_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB61_7:
	bgeu r4, r13, .LBB61_9
.LBB61_8:
	addi r4, r4, 1
	blt r7, r6, .LBB61_5
.LBB61_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB61_18
.LBB61_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB61_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB61_17
.LBB61_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB61_11
.LBB61_13:
	addi r4, r0, 2
	blt r12, r4, .LBB61_16
.LBB61_14:
	add r4, r3, r0
.LBB61_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB61_15
.LBB61_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB61_18
.LBB61_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB61_18:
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
	blt r12, r1, .LBB61_21
.LBB61_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB61_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB61_20
.LBB61_21:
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
	bltu r3, r4, .LBB61_23
.LBB61_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB61_24
.LBB61_23:
	add r1, r5, r0
.LBB61_24:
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
.Lfunc_end61:
	.size	pli_flt2char, .Lfunc_end61-pli_flt2char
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
.Lfunc_end62:
	.size	pli_put_flt, .Lfunc_end62-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI63_0,@object
.LCPI63_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI63_0, 8
	.type	.LCPI63_1,@object
.LCPI63_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI63_1, 8
	.type	.LCPI63_2,@object
.LCPI63_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI63_2, 8
	.type	.LCPI63_3,@object
.LCPI63_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI63_3, 8
	.type	.LCPI63_4,@object
.LCPI63_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI63_4, 8
	.type	.LCPI63_5,@object
.LCPI63_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI63_5, 8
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
	lui r1, %hi(.LCPI63_0)
	addi r1, r1, %lo(.LCPI63_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 35
	bgtu r3, r1, .LBB63_76
.LBB63_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI63_0)
	addi r3, r3, %lo(.LJTI63_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB63_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_4
.LBB63_3:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_4:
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
.LBB63_5:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB63_68
.LBB63_6:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_8
.LBB63_7:
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_8:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_11
.LBB63_9:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_11
.LBB63_10:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_11:
	feq.d r1, r12, r16
	bne r1, r0, .LBB63_76
	jal r0, .LBB63_23
.LBB63_12:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB63_76
.LBB63_13:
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
.LBB63_14:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_16
.LBB63_15:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB63_16:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB63_76
.LBB63_17:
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
.LBB63_18:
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
.LBB63_19:
	feq.d r11, r12, r16
	xori r1, r11, 1
	bne r1, r0, .LBB63_22
.LBB63_20:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_22
.LBB63_21:
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_22:
	bne r11, r0, .LBB63_76
.LBB63_23:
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
.LBB63_24:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_27
.LBB63_25:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_27
.LBB63_26:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_27:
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
.LBB63_28:
	flt.d r1, r14, r12
	jal r0, .LBB63_54
.LBB63_29:
	feq.d r1, r12, r16
	bne r1, r0, .LBB63_76
.LBB63_30:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+20
	fcvt.d.w r16, r1
	jal r0, .LBB63_76
.LBB63_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB63_62
.LBB63_32:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB63_58
.LBB63_33:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_35
.LBB63_34:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_35:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI63_5)
	addi r1, r1, %lo(.LCPI63_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r16, r12, r4
	jal r0, .LBB63_76
.LBB63_36:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_38
.LBB63_37:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_38:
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
.LBB63_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI63_3)
	addi r1, r1, %lo(.LCPI63_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB63_41
.LBB63_40:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_41:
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
.LBB63_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI63_3)
	addi r1, r1, %lo(.LCPI63_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB63_44
.LBB63_43:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_44:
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
.LBB63_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI63_3)
	addi r1, r1, %lo(.LCPI63_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB63_47
.LBB63_46:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_47:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI63_4)
	addi r1, r1, %lo(.LCPI63_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r16, r4, r6
	jal r0, .LBB63_76
.LBB63_48:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_50
.LBB63_49:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_50:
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
.LBB63_51:
	lui r1, %hi(.LCPI63_2)
	addi r1, r1, %lo(.LCPI63_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI63_1)
	addi r1, r1, %lo(.LCPI63_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB63_56
.LBB63_52:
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
.LBB63_53:
	flt.d r1, r12, r14
.LBB63_54:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB63_76
.LBB63_55:
	add r3, r12, r0
	add r4, r13, r0
.LBB63_56:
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
.LBB63_57:
	lui r1, %hi(.LCPI63_2)
	addi r1, r1, %lo(.LCPI63_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI63_1)
	addi r1, r1, %lo(.LCPI63_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB63_58:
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
.LBB63_59:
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
.LBB63_60:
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
.LBB63_61:
	lui r1, %hi(.LCPI63_2)
	addi r1, r1, %lo(.LCPI63_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI63_1)
	addi r1, r1, %lo(.LCPI63_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB63_62:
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
.LBB63_63:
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
.LBB63_64:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_67
.LBB63_65:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_67
.LBB63_66:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB63_67:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
.LBB63_68:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI63_1)
	addi r1, r1, %lo(.LCPI63_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI63_2)
	addi r1, r1, %lo(.LCPI63_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r16, r4, r6
	jal r0, .LBB63_76
.LBB63_69:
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
	jal r0, .LBB63_75
.LBB63_70:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB63_72
.LBB63_71:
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
.LBB63_72:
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
.LBB63_73:
	feq.d r1, r12, r16
	bne r1, r0, .LBB63_76
.LBB63_74:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r14
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB63_75:
	add r16, r1, r0
	add r17, r2, r0
.LBB63_76:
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
.Lfunc_end63:
	.size	pli_math, .Lfunc_end63-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI63_0,@object
.LJTI63_0:
	.word	.LBB63_2
	.word	.LBB63_52
	.word	.LBB63_48
	.word	.LBB63_33
	.word	.LBB63_36
	.word	.LBB63_55
	.word	.LBB63_31
	.word	.LBB63_32
	.word	.LBB63_42
	.word	.LBB63_39
	.word	.LBB63_60
	.word	.LBB63_18
	.word	.LBB63_17
	.word	.LBB63_63
	.word	.LBB63_45
	.word	.LBB63_51
	.word	.LBB63_61
	.word	.LBB63_57
	.word	.LBB63_5
	.word	.LBB63_24
	.word	.LBB63_64
	.word	.LBB63_6
	.word	.LBB63_19
	.word	.LBB63_12
	.word	.LBB63_71
	.word	.LBB63_72
	.word	.LBB63_70
	.word	.LBB63_69
	.word	.LBB63_14
	.word	.LBB63_28
	.word	.LBB63_53
	.word	.LBB63_76
	.word	.LBB63_29
	.word	.LBB63_73
	.word	.LBB63_13
	.word	.LBB63_59
	.size	.LJTI63_0, 144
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
	beq r1, r0, .LBB64_2
.LBB64_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB64_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end64:
	.size	pli_char2dec, .Lfunc_end64-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI65_0,@object
.LCPI65_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI65_0, 8
	.type	.LCPI65_1,@object
.LCPI65_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI65_1, 8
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
	jal r0, .LBB65_3
.LBB65_1:
	beq r21, r4, .LBB65_58
.LBB65_2:
	lui r1, %hi(conv_pos)
	stw r1+%lo(conv_pos), r21
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB65_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB65_6
.LBB65_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB65_6
.LBB65_5:
	addi r21, r21, 1
	bne r4, r21, .LBB65_4
	jal r0, .LBB65_57
.LBB65_6:
	beq r21, r4, .LBB65_57
.LBB65_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB65_9
.LBB65_8:
	addi r5, r0, 43
	bne r1, r5, .LBB65_10
.LBB65_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB65_2
	jal r0, .LBB65_11
.LBB65_10:
	add r1, r0, r0
	bge r21, r4, .LBB65_2
.LBB65_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB65_16
.LBB65_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB65_20
.LBB65_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB65_14:
	add r5, r10, r0
.LBB65_15:
	addi r21, r21, 1
	beq r4, r21, .LBB65_26
.LBB65_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB65_21
.LBB65_17:
	beq r5, r0, .LBB65_23
.LBB65_18:
	addi r7, r0, 79
	ble r5, r7, .LBB65_12
.LBB65_19:
	add r10, r5, r0
	bne r8, r0, .LBB65_13
.LBB65_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB65_14
.LBB65_21:
	bne r8, r0, .LBB65_27
.LBB65_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB65_15
	jal r0, .LBB65_27
.LBB65_23:
	bne r8, r0, .LBB65_12
.LBB65_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB65_12
.LBB65_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB65_15
.LBB65_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB65_28
	jal r0, .LBB65_2
.LBB65_27:
	add r8, r17, r0
	beq r7, r0, .LBB65_2
.LBB65_28:
	addi r6, r0, 1
	blt r5, r6, .LBB65_34
.LBB65_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB65_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB65_30
.LBB65_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB65_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB65_35
.LBB65_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB65_32
	jal r0, .LBB65_36
.LBB65_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB65_36
.LBB65_35:
	beq r8, r0, .LBB65_54
	jal r0, .LBB65_37
.LBB65_36:
	stw r14+0, r0
	beq r8, r0, .LBB65_54
.LBB65_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB65_54
.LBB65_38:
	addi r7, r21, 1
	bge r7, r4, .LBB65_42
.LBB65_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB65_41
.LBB65_40:
	addi r8, r0, 43
	bne r5, r8, .LBB65_42
.LBB65_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB65_42:
	bge r7, r4, .LBB65_44
.LBB65_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bleu r5, r20, .LBB65_45
.LBB65_44:
	add r21, r7, r0
	jal r0, .LBB65_2
.LBB65_45:
	addi r21, r7, 1
	bne r21, r4, .LBB65_47
.LBB65_46:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB65_51
.LBB65_47:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB65_50
.LBB65_48:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB65_47
.LBB65_49:
	add r21, r4, r0
.LBB65_50:
	mul r5, r5, r6
.LBB65_51:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI65_0)
	addi r6, r6, %lo(.LCPI65_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI65_1)
	addi r6, r6, %lo(.LCPI65_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB65_53
.LBB65_52:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB65_52
.LBB65_53:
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
.LBB65_54:
	bge r21, r4, .LBB65_1
.LBB65_55:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB65_1
.LBB65_56:
	addi r21, r21, 1
	bne r4, r21, .LBB65_55
	jal r0, .LBB65_58
.LBB65_57:
	stw r11+4, r0
	stw r11+0, r0
.LBB65_58:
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
.Lfunc_end65:
	.size	char_num, .Lfunc_end65-char_num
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
	beq r1, r0, .LBB66_2
.LBB66_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB66_7
.LBB66_2:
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
	blt r3, r1, .LBB66_5
.LBB66_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB66_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB66_4
	jal r0, .LBB66_6
.LBB66_5:
	add r4, r0, r0
.LBB66_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB66_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end66:
	.size	pli_char2int, .Lfunc_end66-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI67_0,@object
.LCPI67_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI67_0, 8
	.type	.LCPI67_1,@object
.LCPI67_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI67_1, 8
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
	beq r1, r0, .LBB67_2
.LBB67_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB67_9
.LBB67_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI67_0)
	addi r1, r1, %lo(.LCPI67_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB67_5
.LBB67_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI67_1)
	addi r7, r7, %lo(.LCPI67_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB67_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB67_4
.LBB67_5:
	ldw r3, sp+40
	blt r3, r1, .LBB67_8
.LBB67_6:
	lui r1, %hi(.LCPI67_1)
	addi r1, r1, %lo(.LCPI67_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB67_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB67_7
.LBB67_8:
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
.LBB67_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end67:
	.size	pli_char2dbl, .Lfunc_end67-pli_char2dbl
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
	blt r1, r9, .LBB68_12
.LBB68_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB68_4
.LBB68_2:
	or  r15, r16, r15
.LBB68_3:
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
	beq r1, r13, .LBB68_12
.LBB68_4:
	srli r14, r13, 3
	bge r13, r6, .LBB68_7
.LBB68_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB68_8
.LBB68_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB68_9
	jal r0, .LBB68_2
.LBB68_7:
	add r15, r0, r0
	blt r13, r8, .LBB68_6
.LBB68_8:
	add r16, r0, r0
	beq r3, r9, .LBB68_2
.LBB68_9:
	bne r3, r0, .LBB68_11
.LBB68_10:
	and r15, r16, r15
	jal r0, .LBB68_3
.LBB68_11:
	xor r15, r16, r15
	jal r0, .LBB68_3
.LBB68_12:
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
.Lfunc_end68:
	.size	pli_bitop, .Lfunc_end68-pli_bitop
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
	blt r5, r1, .LBB69_3
.LBB69_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB69_2:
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
	bne r5, r8, .LBB69_2
.LBB69_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_bitnot, .Lfunc_end69-pli_bitnot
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
	blt r16, r4, .LBB70_3
.LBB70_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB70_2:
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
	bne r16, r6, .LBB70_2
.LBB70_3:
	blt r13, r4, .LBB70_6
.LBB70_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB70_5:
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
	bne r13, r5, .LBB70_5
.LBB70_6:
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
.Lfunc_end70:
	.size	pli_bitcat, .Lfunc_end70-pli_bitcat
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
	blt r1, r7, .LBB71_9
.LBB71_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB71_4
.LBB71_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB71_8
.LBB71_3:
	addi r8, r8, 1
	beq r1, r8, .LBB71_9
.LBB71_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB71_6
.LBB71_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB71_2
	jal r0, .LBB71_7
.LBB71_6:
	add r9, r0, r0
	blt r8, r6, .LBB71_2
.LBB71_7:
	add r10, r0, r0
	beq r9, r10, .LBB71_3
.LBB71_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB71_10
.LBB71_9:
	add r1, r0, r0
.LBB71_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_bitcmp, .Lfunc_end71-pli_bitcmp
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
	bge r6, r1, .LBB72_2
.LBB72_1:
	bge r11, r15, .LBB72_3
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
	bne r11, r6, .LBB72_4
.LBB72_5:
	blt r12, r15, .LBB72_11
.LBB72_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB72_9
.LBB72_7:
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
.LBB72_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB72_11
.LBB72_9:
	srli r7, r6, 3
	blt r6, r11, .LBB72_7
.LBB72_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB72_8
.LBB72_11:
	addi r1, sp, 28
	beq r3, r1, .LBB72_13
.LBB72_12:
	jal r31, free
.LBB72_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_bitmove, .Lfunc_end72-pli_bitmove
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
	blt r6, r1, .LBB73_3
.LBB73_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB73_2:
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
	bne r6, r9, .LBB73_2
.LBB73_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end73:
	.size	pli_bitsub, .Lfunc_end73-pli_bitsub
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
	bge r7, r1, .LBB74_2
.LBB74_1:
	addi r1, r0, 1
	bge r11, r1, .LBB74_3
	jal r0, .LBB74_5
.LBB74_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB74_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB74_4:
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
	bne r11, r6, .LBB74_4
.LBB74_5:
	blt r12, r16, .LBB74_10
.LBB74_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB74_8
.LBB74_7:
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
	beq r12, r6, .LBB74_10
.LBB74_8:
	add r7, r16, r0
	bge r6, r11, .LBB74_7
.LBB74_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB74_7
.LBB74_10:
	addi r1, sp, 24
	beq r3, r1, .LBB74_12
.LBB74_11:
	jal r31, free
.LBB74_12:
	ldw r16, sp+536
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end74:
	.size	pli_bitput, .Lfunc_end74-pli_bitput
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB75_3
.LBB75_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB75_2:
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
	bne r4, r6, .LBB75_2
	jal r0, .LBB75_4
.LBB75_3:
	add r1, r0, r0
.LBB75_4:
	jalr r0, r31, 0
.Lfunc_end75:
	.size	pli_bit2int, .Lfunc_end75-pli_bit2int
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
	blt r5, r1, .LBB76_3
.LBB76_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB76_2:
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
	bgtu r5, r1, .LBB76_2
.LBB76_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end76:
	.size	pli_int2bit, .Lfunc_end76-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB77_3
.LBB77_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB77_2:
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
	bne r5, r6, .LBB77_2
.LBB77_3:
	jalr r0, r31, 0
.Lfunc_end77:
	.size	pli_bit2char, .Lfunc_end77-pli_bit2char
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
	blt r1, r15, .LBB78_4
.LBB78_1:
	ldw r4, sp+32
	add r3, r0, r0
.LBB78_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB78_5
.LBB78_3:
	addi r3, r3, 1
	bne r1, r3, .LBB78_2
	jal r0, .LBB78_7
.LBB78_4:
	add r3, r0, r0
.LBB78_5:
	beq r3, r1, .LBB78_7
.LBB78_6:
	stw r17+%lo(conv_pos), r3
	addi r3, sp, 32
	addi r4, sp, 28
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+28
	bge r1, r15, .LBB78_1
	jal r0, .LBB78_4
.LBB78_7:
	blt r11, r15, .LBB78_12
.LBB78_8:
	ldw r3, sp+32
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB78_10
.LBB78_9:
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
	beq r11, r7, .LBB78_12
.LBB78_10:
	add r8, r15, r0
	bge r7, r1, .LBB78_9
.LBB78_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB78_9
.LBB78_12:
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
.Lfunc_end78:
	.size	pli_char2bit, .Lfunc_end78-pli_char2bit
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
	lui r7, %hi(.L.str.147)
	addi r7, r7, %lo(.L.str.147)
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
	beq r1, r0, .LBB79_13
.LBB79_1:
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
	bne r5, r1, .LBB79_4
.LBB79_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB79_8
.LBB79_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB79_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB79_6
.LBB79_5:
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
	bgt r1, r11, .LBB79_5
.LBB79_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB79_7:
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
.LBB79_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.148)
	addi r7, r7, %lo(.L.str.148)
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
	ble r1, r12, .LBB79_10
.LBB79_9:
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
	bgt r1, r12, .LBB79_9
.LBB79_10:
	ble r1, r11, .LBB79_12
.LBB79_11:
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
	bgt r1, r11, .LBB79_11
.LBB79_12:
	add r12, r0, r0
	jal r0, .LBB79_7
.LBB79_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.137)
	addi r4, r4, %lo(.L.str.137)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end79:
	.size	conv_retry, .Lfunc_end79-conv_retry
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
	blt r12, r3, .LBB80_3
.LBB80_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB80_2:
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
	bne r12, r7, .LBB80_2
.LBB80_3:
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
.Lfunc_end80:
	.size	pli_put_bits, .Lfunc_end80-pli_put_bits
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
	blt r6, r7, .LBB81_9
.LBB81_1:
	bgt r6, r4, .LBB81_9
.LBB81_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB81_3:
	add r1, r0, r0
.LBB81_4:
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
	bne r9, r0, .LBB81_6
.LBB81_5:
	addi r1, r1, 1
	bne r6, r1, .LBB81_4
	jal r0, .LBB81_8
.LBB81_6:
	beq r6, r1, .LBB81_8
.LBB81_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB81_3
	jal r0, .LBB81_9
.LBB81_8:
	addi r1, r7, 1
.LBB81_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_bitindex, .Lfunc_end81-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB82_4
.LBB82_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB82_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB82_5
.LBB82_3:
	addi r6, r6, 1
	bne r4, r6, .LBB82_2
.LBB82_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB82_5:
	jalr r0, r31, 0
.Lfunc_end82:
	.size	pli_every, .Lfunc_end82-pli_every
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
	blt r1, r9, .LBB83_8
.LBB83_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB83_4
.LBB83_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB83_3:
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
	beq r1, r12, .LBB83_8
.LBB83_4:
	srli r13, r12, 3
	bge r12, r5, .LBB83_6
.LBB83_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB83_2
	jal r0, .LBB83_7
.LBB83_6:
	add r14, r0, r0
	blt r12, r7, .LBB83_2
.LBB83_7:
	andi r15, r12, 7
	jal r0, .LBB83_3
.LBB83_8:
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
.Lfunc_end83:
	.size	pli_bool, .Lfunc_end83-pli_bool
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
	blt r14, r1, .LBB84_2
.LBB84_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB84_2:
	bge r13, r11, .LBB84_4
.LBB84_3:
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
.LBB84_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end84:
	.size	pli_cmove, .Lfunc_end84-pli_cmove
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
	blt r1, r4, .LBB85_2
.LBB85_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB85_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end85:
	.size	pli_vmove, .Lfunc_end85-pli_vmove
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
	blt r5, r15, .LBB86_2
.LBB86_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB86_2:
	blt r11, r15, .LBB86_4
.LBB86_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB86_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end86:
	.size	pli_cat, .Lfunc_end86-pli_cat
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
	blt r1, r7, .LBB87_8
.LBB87_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB87_2:
	add r9, r7, r0
	bge r8, r4, .LBB87_5
.LBB87_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB87_6
.LBB87_4:
	beq r9, r10, .LBB87_7
	jal r0, .LBB87_9
.LBB87_5:
	add r10, r7, r0
	bge r8, r6, .LBB87_4
.LBB87_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB87_9
.LBB87_7:
	addi r8, r8, 1
	bne r1, r8, .LBB87_2
.LBB87_8:
	add r1, r0, r0
	jal r0, .LBB87_10
.LBB87_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB87_10:
	jalr r0, r31, 0
.Lfunc_end87:
	.size	pli_ccmp, .Lfunc_end87-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB88_9
.LBB88_1:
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
	blt r4, r3, .LBB88_8
.LBB88_2:
	add r11, r6, r0
	blt r6, r3, .LBB88_8
.LBB88_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB88_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB88_7
.LBB88_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB88_4
.LBB88_6:
	add r1, r0, r0
	jal r0, .LBB88_8
.LBB88_7:
	addi r1, r15, 1
.LBB88_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB88_9:
	jalr r0, r31, 0
.Lfunc_end88:
	.size	pli_index, .Lfunc_end88-pli_index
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
	bge r4, r13, .LBB89_3
.LBB89_1:
	add r1, r0, r0
.LBB89_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB89_3:
	blt r11, r1, .LBB89_1
.LBB89_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB89_2
.LBB89_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB89_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB89_8
.LBB89_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB89_6
	jal r0, .LBB89_1
.LBB89_8:
	add r1, r13, r16
	jal r0, .LBB89_2
.Lfunc_end89:
	.size	pli_index_from, .Lfunc_end89-pli_index_from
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
	bgt r12, r4, .LBB90_4
.LBB90_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB90_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB90_5
.LBB90_3:
	addi r12, r12, 1
	bne r16, r12, .LBB90_2
.LBB90_4:
	add r12, r0, r0
.LBB90_5:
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
.Lfunc_end90:
	.size	pli_verify, .Lfunc_end90-pli_verify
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
	blt r4, r1, .LBB91_5
.LBB91_1:
	add r11, r6, r0
	blt r6, r1, .LBB91_5
.LBB91_2:
	add r14, r4, r0
	bgt r11, r4, .LBB91_5
.LBB91_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB91_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB91_4
.LBB91_5:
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
.Lfunc_end91:
	.size	pli_tally, .Lfunc_end91-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB92_10
.LBB92_1:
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
	jal r0, .LBB92_3
.LBB92_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB92_9
.LBB92_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB92_7
.LBB92_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB92_2
.LBB92_5:
	sub r1, r1, r12
	blt r1, r0, .LBB92_2
.LBB92_6:
	add r18, r19, r0
	bge r1, r13, .LBB92_2
	jal r0, .LBB92_8
.LBB92_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB92_2
.LBB92_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB92_2
.LBB92_9:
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
.LBB92_10:
	jalr r0, r31, 0
.Lfunc_end92:
	.size	pli_translate, .Lfunc_end92-pli_translate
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
	ble r6, r1, .LBB93_4
.LBB93_1:
	beq r11, r0, .LBB93_7
.LBB93_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB93_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB93_3
	jal r0, .LBB93_7
.LBB93_4:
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
	ble r1, r13, .LBB93_7
.LBB93_5:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB93_6:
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
	bgt r1, r13, .LBB93_6
.LBB93_7:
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
.Lfunc_end93:
	.size	pli_copy, .Lfunc_end93-pli_copy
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
	blt r6, r1, .LBB94_6
.LBB94_1:
	blt r5, r1, .LBB94_6
.LBB94_2:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
	add r10, r0, r0
.LBB94_3:
	add lr, r0, r0
.LBB94_4:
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
	bne r5, lr, .LBB94_4
.LBB94_5:
	addi r10, r10, 1
	add r9, r9, lr
	bne r10, r6, .LBB94_3
.LBB94_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end94:
	.size	pli_bitrep, .Lfunc_end94-pli_bitrep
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
	blt r5, r1, .LBB95_3
.LBB95_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB95_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB95_2
.LBB95_3:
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
.Lfunc_end95:
	.size	pli_reverse, .Lfunc_end95-pli_reverse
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
	blt r5, r1, .LBB96_6
.LBB96_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB96_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB96_5
.LBB96_3:
	addi r18, r18, 1
	bne r12, r18, .LBB96_2
.LBB96_4:
	add r18, r12, r0
.LBB96_5:
	bgt r12, r18, .LBB96_7
	jal r0, .LBB96_10
.LBB96_6:
	add r18, r0, r0
	ble r12, r18, .LBB96_10
.LBB96_7:
	addi r16, r13, -1
.LBB96_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB96_10
.LBB96_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB96_8
.LBB96_10:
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
.Lfunc_end96:
	.size	pli_trim, .Lfunc_end96-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB97_2
.LBB97_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB97_2:
	jalr r0, r31, 0
.Lfunc_end97:
	.size	pli_fill, .Lfunc_end97-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB98_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB98_1
.LBB98_2:
	jalr r0, r31, 0
.Lfunc_end98:
	.size	pli_collate, .Lfunc_end98-pli_collate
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
	beq r12, r1, .LBB99_3
.LBB99_1:
	bne r12, r0, .LBB99_4
.LBB99_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB99_5
.LBB99_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB99_5
.LBB99_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB99_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end99:
	.size	pli_datetime, .Lfunc_end99-pli_datetime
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
.Lfunc_end100:
	.size	pli_blk_enter, .Lfunc_end100-pli_blk_enter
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
	blt r1, r3, .LBB101_4
.LBB101_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB101_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	blt r5, r11, .LBB101_4
.LBB101_3:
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
	bgt r1, r0, .LBB101_2
.LBB101_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end101:
	.size	pli_blk_exit, .Lfunc_end101-pli_blk_exit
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
	blt r1, r3, .LBB102_4
.LBB102_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB102_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-52
	ble r5, r11, .LBB102_4
.LBB102_3:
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
	bgt r1, r0, .LBB102_2
.LBB102_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_blk_resume, .Lfunc_end102-pli_blk_resume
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
	blt r1, r19, .LBB103_7
.LBB103_1:
	addi r4, r0, 52
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -52
	jal r0, .LBB103_3
.LBB103_2:
	addi r3, r3, -1
	addi r1, r1, -52
	bleu r3, r19, .LBB103_7
.LBB103_3:
	ldw r4, r1+0
	bne r4, r15, .LBB103_7
.LBB103_4:
	ldw r4, r1+4
	bne r4, r19, .LBB103_2
.LBB103_5:
	ldw r4, r1+8
	bne r4, r16, .LBB103_2
.LBB103_6:
	stw r1+20, r14
	stw r1+24, r13
	stw r1+12, r11
	jal r0, .LBB103_11
.LBB103_7:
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
	bne r11, r4, .LBB103_10
.LBB103_8:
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
	beq r1, r0, .LBB103_12
.LBB103_9:
	ldw r11, r17+%lo(on_n)
.LBB103_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 24
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB103_11:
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
.LBB103_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end103:
	.size	pli_on, .Lfunc_end103-pli_on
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
	blt r1, r5, .LBB104_7
.LBB104_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 52
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB104_3
.LBB104_2:
	addi r6, r6, -1
	addi r8, r8, -52
	bleu r6, r5, .LBB104_7
.LBB104_3:
	add r1, r7, r8
	ldw r9, r1+-52
	bne r9, r4, .LBB104_7
.LBB104_4:
	ldw r9, r1+-48
	bne r9, r5, .LBB104_2
.LBB104_5:
	ldw r9, r1+-44
	bne r9, r3, .LBB104_2
.LBB104_6:
	sub r5, r0, r8
	addi r3, r1, -52
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB104_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end104:
	.size	pli_revert, .Lfunc_end104-pli_revert
                                        # -- End function
	.globl	pli_check                       # -- Begin function pli_check
	.p2align	2
	.type	pli_check,@function
pli_check:                              # @pli_check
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
	add r13, r5, r0
	add r12, r4, r0
	add r15, r3, r0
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
	addi r1, r0, 2
	stw sp+24, r1
	stw sp+28, r15
	stw sp+36, r12
	lui r17, %hi(on_n)
	ldw r19, r17+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r18, %hi(on_st)
	ldw r16, r18+%lo(on_st)
	bne r19, r3, .LBB105_3
.LBB105_1:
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
	beq r1, r0, .LBB105_17
.LBB105_2:
	add r16, r1, r0
	ldw r19, r17+%lo(on_n)
.LBB105_3:
	mul r20, r19, r11
	add r3, r16, r20
	addi r4, sp, 20
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r19, 1
	stw r17+%lo(on_n), r1
	addi r14, r0, 1
	blt r19, r14, .LBB105_15
.LBB105_4:
	addi r20, r20, -48
	addi r14, r0, 1
	jal r0, .LBB105_6
.LBB105_5:
	addi r1, r1, -1
	addi r20, r20, -52
	bleu r1, r14, .LBB105_15
.LBB105_6:
	add r3, r16, r20
	ldw r4, r3+0
	bne r4, r14, .LBB105_5
.LBB105_7:
	ldw r4, r3+4
	bne r4, r15, .LBB105_5
.LBB105_8:
	ldw r1, r3+8
	andi r3, r1, 1
	beq r3, r0, .LBB105_12
.LBB105_9:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r15, %hi(stderr)
	blt r1, r3, .LBB105_11
.LBB105_10:
	ldw r4, r15+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB105_11:
	ldw r3, r15+%lo(stderr)
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
	add r5, r13, r0
	add r6, r12, r0
	jal r31, fprintf
	ldw r16, r18+%lo(on_st)
	add r1, r16, r20
	ldw r1, r1+8
.LBB105_12:
	andi r1, r1, 2
	bne r1, r0, .LBB105_15
.LBB105_13:
	add r1, r16, r20
	ldw r4, r1+16
	ldw r3, r1+20
	jalr lr, r4, 0
	add r14, r0, r0
	jal r0, .LBB105_15
.LBB105_14:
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
.LBB105_15:
	ldw r1, r17+%lo(on_n)
	bgt r1, r19, .LBB105_14
.LBB105_16:
	add r1, r14, r0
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
.LBB105_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end105:
	.size	pli_check, .Lfunc_end105-pli_check
                                        # -- End function
	.globl	pli_chk_note                    # -- Begin function pli_chk_note
	.p2align	2
	.type	pli_chk_note,@function
pli_chk_note:                           # @pli_chk_note
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r11, r3, r0
	lui r12, %hi(chkq_n)
	ldw r3, r12+%lo(chkq_n)
	lui r4, %hi(chkq_cap)
	ldw r5, r4+%lo(chkq_cap)
	lui r13, %hi(chkq)
	ldw r1, r13+%lo(chkq)
	bne r3, r5, .LBB106_3
.LBB106_1:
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
	beq r1, r0, .LBB106_4
.LBB106_2:
	ldw r3, r12+%lo(chkq_n)
.LBB106_3:
	addi r4, r3, 1
	stw r12+%lo(chkq_n), r4
	slli r3, r3, 2
	add r1, r1, r3
	stw r1+0, r11
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB106_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.29)
	addi r4, r4, %lo(.L.str.29)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end106:
	.size	pli_chk_note, .Lfunc_end106-pli_chk_note
                                        # -- End function
	.globl	pli_chk_take                    # -- Begin function pli_chk_take
	.p2align	2
	.type	pli_chk_take,@function
pli_chk_take:                           # @pli_chk_take
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	lui r11, %hi(chkq_n)
	ldw r1, r11+%lo(chkq_n)
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	beq r1, r0, .LBB107_4
.LBB107_1:
	ldw r5, r11+%lo(chkq_n)
	stw r1+0, r5
	beq r5, r0, .LBB107_3
.LBB107_2:
	addi r3, r1, 4
	lui r4, %hi(chkq)
	ldw r4, r4+%lo(chkq)
	slli r5, r5, 2
	add r12, r1, r0
	jal r31, memcpy
	add r1, r12, r0
.LBB107_3:
	stw r11+%lo(chkq_n), r0
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB107_4:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.29)
	addi r4, r4, %lo(.L.str.29)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end107:
	.size	pli_chk_take, .Lfunc_end107-pli_chk_take
                                        # -- End function
	.globl	pli_check_name                  # -- Begin function pli_check_name
	.p2align	2
	.type	pli_check_name,@function
pli_check_name:                         # @pli_check_name
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r4, r0
	add r11, r3, r0
	lui r12, %hi(pli_sysprint)
	addi r12, r12, %lo(pli_sysprint)
	addi r4, r0, 9
	add r3, r12, r0
	jal r31, io_begin
	lui r14, %hi(io_cur)
	stw r14+%lo(io_cur), r12
	lui r1, %hi(pli_sysprint+164)
	stw r1+%lo(pli_sysprint+164), r0
	ldw r1, r12+0
	addi r13, r0, 1
	blt r1, r13, .LBB108_2
.LBB108_1:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
.LBB108_2:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	add r4, r13, r0
	jal r31, pli_put_skip
	add r3, r11, r0
	jal r31, strlen
	blt r1, r13, .LBB108_5
.LBB108_3:
	add r12, r1, r0
	lui r13, %hi(pli_sysprint)
	addi r13, r13, %lo(pli_sysprint)
.LBB108_4:
	ldbu r4, r11+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB108_4
.LBB108_5:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
	ldw r1, r14+%lo(io_cur)
	beq r1, r0, .LBB108_7
.LBB108_6:
	stw r1+160, r0
	stw r1+156, r0
	stw r1+68, r0
	stw r1+64, r0
.LBB108_7:
	stw r14+%lo(io_cur), r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end108:
	.size	pli_check_name, .Lfunc_end108-pli_check_name
                                        # -- End function
	.globl	pli_check_data                  # -- Begin function pli_check_data
	.p2align	2
	.type	pli_check_data,@function
pli_check_data:                         # @pli_check_data
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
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
	blt r1, r11, .LBB109_2
.LBB109_1:
	lui r3, %hi(pli_sysprint)
	addi r3, r3, %lo(pli_sysprint)
	addi r4, r0, 1
	jal r31, pli_put_skip
.LBB109_2:
	lui r12, %hi(pli_sysprint)
	addi r12, r12, %lo(pli_sysprint)
	add r3, r12, r0
	add r4, r11, r0
	jal r31, pli_put_skip
	lui r1, %hi(pli_sysprint+60)
	stw r1+%lo(pli_sysprint+60), r11
	lui r3, %hi(pli_sysprint+20)
	ldw r3, r3+%lo(pli_sysprint+20)
	beq r3, r0, .LBB109_7
.LBB109_3:
	lui r3, %hi(pli_sysprint+24)
	ldw r3, r3+%lo(pli_sysprint+24)
	blt r3, r11, .LBB109_10
.LBB109_4:
	ldw r4, r12+0
	lui r5, %hi(pli_sysprint+28)
	addi r5, r5, %lo(pli_sysprint+28)
.LBB109_5:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB109_8
.LBB109_6:
	addi r5, r5, 4
	addi r3, r3, -1
	bne r3, r0, .LBB109_5
	jal r0, .LBB109_10
.LBB109_7:
	ldw r3, r12+0
	addi r4, r0, 0
	sgt r3, r3, r4
	jal r0, .LBB109_9
.LBB109_8:
	add r3, r0, r0
.LBB109_9:
	stw r1+%lo(pli_sysprint+60), r3
.LBB109_10:
	lui r1, %hi(pli_sysprint+64)
	stw r1+%lo(pli_sysprint+64), r11
	lui r1, %hi(pli_sysprint)
	addi r1, r1, %lo(pli_sysprint)
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end109:
	.size	pli_check_data, .Lfunc_end109-pli_check_data
                                        # -- End function
	.globl	pli_check_data_end              # -- Begin function pli_check_data_end
	.p2align	2
	.type	pli_check_data_end,@function
pli_check_data_end:                     # @pli_check_data_end
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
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
	beq r3, r0, .LBB110_2
.LBB110_1:
	stw r3+160, r0
	stw r3+156, r0
	stw r3+68, r0
	stw r3+64, r0
.LBB110_2:
	stw r1+%lo(io_cur), r0
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_check_data_end, .Lfunc_end110-pli_check_data_end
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
	blt r17, r23, .LBB111_8
.LBB111_1:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB111_2:
	ldw r1, r3+0
	beq r1, r0, .LBB111_8
.LBB111_3:
	addi r4, r1, 236
	addi r3, r1, 244
	bgtu r4, r17, .LBB111_2
.LBB111_4:
	bleu r3, r17, .LBB111_2
.LBB111_5:
	addi r1, r1, 88
	stw sp+60, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB111_11
.LBB111_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+64, r1
	beq r1, r0, .LBB111_11
.LBB111_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+68, r1
	jal r0, .LBB111_11
.LBB111_8:
	addi r1, r0, 1
	bne r17, r1, .LBB111_11
.LBB111_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB111_11
.LBB111_10:
	addi r1, r1, 88
	stw sp+60, r1
.LBB111_11:
	lui r19, %hi(conv_pos)
	beq r18, r0, .LBB111_14
.LBB111_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+48, r1
	beq r1, r0, .LBB111_60
.LBB111_13:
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
.LBB111_14:
	addi r1, r0, -1
	stw r19+%lo(conv_pos), r1
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB111_17
.LBB111_15:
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
	beq r1, r0, .LBB111_61
.LBB111_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB111_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 20
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB111_19
	jal r0, .LBB111_28
.LBB111_18:
	addi r1, r1, -1
	addi r24, r24, -52
	bleu r1, r21, .LBB111_28
.LBB111_19:
	add r3, r18, r24
	ldw r4, r3+-48
	bne r4, r21, .LBB111_18
.LBB111_20:
	ldw r4, r3+-44
	bne r4, r17, .LBB111_18
.LBB111_21:
	ldw r1, r3+-40
	andi r3, r1, 1
	beq r3, r0, .LBB111_23
.LBB111_22:
	lui r8, %hi(.L.str.138)
	addi r8, r8, %lo(.L.str.138)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-40
.LBB111_23:
	andi r1, r1, 2
	bne r1, r0, .LBB111_28
.LBB111_24:
	addi r1, r0, 8
	beq r17, r1, .LBB111_67
.LBB111_25:
	lui r22, %hi(err_quiet)
	stb r22+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
	addi r1, r0, 12
	beq r17, r1, .LBB111_50
.LBB111_26:
	addi r1, r17, -2
	addi r3, r0, 3
	bltu r1, r3, .LBB111_68
.LBB111_27:
	addi r1, r0, 6
	bne r17, r1, .LBB111_59
	jal r0, .LBB111_68
.LBB111_28:
	blt r17, r23, .LBB111_39
.LBB111_29:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB111_30:
	ldw r18, r1+0
	beq r18, r0, .LBB111_39
.LBB111_31:
	addi r3, r18, 236
	addi r1, r18, 244
	bgtu r3, r17, .LBB111_30
.LBB111_32:
	bleu r1, r17, .LBB111_30
.LBB111_33:
	sub r1, r17, r3
	addi r3, r0, 7
	beq r1, r3, .LBB111_41
.LBB111_34:
	addi r3, r0, 6
	beq r1, r3, .LBB111_59
.LBB111_35:
	bne r1, r21, .LBB111_48
.LBB111_36:
	ldw r1, r18+168
	bne r1, r22, .LBB111_56
.LBB111_37:
	ldw r1, r18+176
	ldw r3, r18+180
	bge r1, r3, .LBB111_57
.LBB111_38:
	ldw r3, r18+172
	addi r4, r1, 1
	stw r18+176, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB111_58
.LBB111_39:
	addi r1, r0, 14
	bgtu r17, r1, .LBB111_44
.LBB111_40:
	sll r1, r21, r17
	lui r3, 6
	addi r3, r3, 32
	and r3, r1, r3
	beq r3, r0, .LBB111_42
.LBB111_41:
	lui r8, %hi(.L.str.146)
	addi r8, r8, %lo(.L.str.146)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	jal r0, .LBB111_59
.LBB111_42:
	addi r3, r0, 9
	beq r17, r3, .LBB111_59
.LBB111_43:
	andi r1, r1, 1280
	bne r1, r0, .LBB111_63
.LBB111_44:
	lui r8, %hi(.L.str.146)
	addi r8, r8, %lo(.L.str.146)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, 11
	beq r17, r1, .LBB111_59
.LBB111_45:
	addi r1, r17, -15
	addi r3, r0, -14
	bltu r1, r3, .LBB111_59
.LBB111_46:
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
	ble r1, r12, .LBB111_59
.LBB111_47:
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
	bgt r1, r12, .LBB111_47
	jal r0, .LBB111_59
.LBB111_48:
	lui r8, %hi(.L.str.146)
	addi r8, r8, %lo(.L.str.146)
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
	ble r1, r12, .LBB111_59
.LBB111_49:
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
	bgt r1, r12, .LBB111_49
	jal r0, .LBB111_59
.LBB111_50:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB111_52
.LBB111_51:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB111_52:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	lui r5, %hi(.L.str.168)
	addi r5, r5, %lo(.L.str.168)
	lui r6, %hi(.L.str.140)
	addi r6, r6, %lo(.L.str.140)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB111_54
.LBB111_53:
	ldw r3, r16+%lo(stderr)
	lui r4, %hi(.L.str.142)
	addi r4, r4, %lo(.L.str.142)
	add r5, r15, r0
	jal r31, fprintf
.LBB111_54:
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
	ble r1, r12, .LBB111_59
.LBB111_55:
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
	bgt r1, r12, .LBB111_55
	jal r0, .LBB111_59
.LBB111_56:
	ldw r4, r18+84
	addi r3, r0, 12
	jal r31, putc
	jal r0, .LBB111_58
.LBB111_57:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.135)
	addi r7, r7, %lo(.L.str.135)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	jal r31, pli_raise
.LBB111_58:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+124, r0
.LBB111_59:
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
.LBB111_60:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.137)
	addi r4, r4, %lo(.L.str.137)
	jal r0, .LBB111_62
.LBB111_61:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.136)
	addi r4, r4, %lo(.L.str.136)
.LBB111_62:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB111_63:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB111_65
.LBB111_64:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB111_66
.LBB111_65:
	lui r8, %hi(.L.str.146)
	addi r8, r8, %lo(.L.str.146)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB111_66:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB111_67:
	add r1, r18, r24
	ldw r4, r1+-32
	ldw r3, r1+-28
	jalr lr, r4, 0
.LBB111_68:
	lui r8, %hi(.L.str.139)
	addi r8, r8, %lo(.L.str.139)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB111_70
.LBB111_69:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB111_70:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end111:
	.size	interrupt, .Lfunc_end111-interrupt
                                        # -- End function
	.globl	pli_io_event                    # -- Begin function pli_io_event
	.p2align	2
	.type	pli_io_event,@function
pli_io_event:                           # @pli_io_event
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r11, %hi(evio_cur)
	stw r11+%lo(evio_cur), r0
	ldw r1, r3+72
	beq r1, r0, .LBB112_5
.LBB112_1:
	ldhu r1, r3+80
	andi r1, r1, 2176
	beq r1, r0, .LBB112_5
.LBB112_2:
	ldbu r1, r4+3
	andi r1, r1, 32
	bne r1, r0, .LBB112_8
.LBB112_3:
	add r12, r3, r0
	add r13, r4, r0
	addi r3, r0, 1
	addi r4, r0, 212
	jal r31, calloc
	beq r1, r0, .LBB112_12
.LBB112_4:
	stw r1+0, r13
	stw r1+8, r12
	lui r3, %hi(evio_all)
	ldw r4, r3+%lo(evio_all)
	stw r1+208, r4
	stw r3+%lo(evio_all), r1
	lui r3, 131072
	stw r13+0, r3
	stw r11+%lo(evio_cur), r1
	jal r0, .LBB112_11
.LBB112_5:
	lui r7, %hi(.L.str.30)
	addi r7, r7, %lo(.L.str.30)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB112_11
.LBB112_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB112_7:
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
	bgt r1, r11, .LBB112_7
	jal r0, .LBB112_11
.LBB112_8:
	lui r7, %hi(.L.str.31)
	addi r7, r7, %lo(.L.str.31)
	addi r3, r0, 8
	addi r4, r0, 1015
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB112_11
.LBB112_9:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB112_10:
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
	bgt r1, r11, .LBB112_10
.LBB112_11:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB112_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end112:
	.size	pli_io_event, .Lfunc_end112-pli_io_event
                                        # -- End function
	.globl	pli_io_event_end                # -- Begin function pli_io_event_end
	.p2align	2
	.type	pli_io_event_end,@function
pli_io_event_end:                       # @pli_io_event_end
# %bb.0:
	lui r1, %hi(evio_cur)
	stw r1+%lo(evio_cur), r0
	jalr r0, r31, 0
.Lfunc_end113:
	.size	pli_io_event_end, .Lfunc_end113-pli_io_event_end
                                        # -- End function
	.globl	pli_wait_mark                   # -- Begin function pli_wait_mark
	.p2align	2
	.type	pli_wait_mark,@function
pli_wait_mark:                          # @pli_wait_mark
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	beq r1, r0, .LBB114_6
.LBB114_1:
	lui r1, %hi(evio_all)
	ldw r1, r1+%lo(evio_all)
	beq r1, r0, .LBB114_6
.LBB114_2:
	addi r4, r0, 1
	jal r0, .LBB114_4
.LBB114_3:
	ldw r1, r1+208
	beq r1, r0, .LBB114_6
.LBB114_4:
	ldw r5, r1+0
	bne r5, r3, .LBB114_3
.LBB114_5:
	stw r1+4, r4
	jal r0, .LBB114_3
.LBB114_6:
	jalr r0, r31, 0
.Lfunc_end114:
	.size	pli_wait_mark, .Lfunc_end114-pli_wait_mark
                                        # -- End function
	.globl	pli_wait_io                     # -- Begin function pli_wait_io
	.p2align	2
	.type	pli_wait_io,@function
pli_wait_io:                            # @pli_wait_io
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
	lui r13, %hi(evio_all)
	addi r13, r13, %lo(evio_all)
	ldw r1, r13+0
	beq r1, r0, .LBB115_15
.LBB115_1:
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
	jal r0, .LBB115_3
.LBB115_2:
	add r3, r11, r0
	jal r31, free
	ldw r1, r13+0
	add r4, r13, r0
	add r3, r0, r0
	beq r1, r0, .LBB115_15
.LBB115_3:
	ldw r5, r1+4
	seq r5, r5, r14
	xor r3, r3, r4
	sub r5, r0, r5
	and r3, r3, r5
	xor r3, r4, r3
	addi r4, r1, 208
	ldw r1, r1+208
	bne r1, r0, .LBB115_3
.LBB115_4:
	beq r3, r0, .LBB115_15
.LBB115_5:
	ldw r11, r3+0
	ldw r1, r11+208
	stw r3+0, r1
	ldw r1, r11+0
	stw r1+0, r15
	ldw r1, r11+204
	blt r1, r16, .LBB115_11
.LBB115_6:
	addi r23, r11, 12
	add r24, r0, r0
.LBB115_7:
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
	jal r0, .LBB115_9
.LBB115_8:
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
.LBB115_9:
	ldw r1, r20+%lo(on_n)
	bgt r1, r12, .LBB115_8
.LBB115_10:
	stw r18+%lo(onkey_s), r0
	addi r24, r24, 1
	ldw r1, r11+204
	blt r24, r1, .LBB115_7
.LBB115_11:
	beq r1, r0, .LBB115_2
.LBB115_12:
	ldw r1, r11+0
	sth r1+0, r16
	ldw r1, r11+204
	blt r1, r16, .LBB115_2
.LBB115_13:
	addi r12, r11, 28
	add r23, r0, r0
.LBB115_14:
	ldw r3, r12+-4
	jal r31, free
	ldw r3, r12+0
	jal r31, free
	addi r23, r23, 1
	ldw r1, r11+204
	addi r12, r12, 24
	blt r23, r1, .LBB115_14
	jal r0, .LBB115_2
.LBB115_15:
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
.Lfunc_end115:
	.size	pli_wait_io, .Lfunc_end115-pli_wait_io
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
	bge r3, r1, .LBB116_5
.LBB116_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.33)
	addi r7, r7, %lo(.L.str.33)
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
	ble r1, r11, .LBB116_4
.LBB116_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB116_3:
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
	bgt r1, r11, .LBB116_3
.LBB116_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB116_5:
	jalr r0, r31, 0
.Lfunc_end116:
	.size	pli_wait_check, .Lfunc_end116-pli_wait_check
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
.Lfunc_end117:
	.size	pli_ev_completion, .Lfunc_end117-pli_ev_completion
                                        # -- End function
	.globl	pli_ev_status                   # -- Begin function pli_ev_status
	.p2align	2
	.type	pli_ev_status,@function
pli_ev_status:                          # @pli_ev_status
# %bb.0:
	ldh r1, r3+0
	jalr r0, r31, 0
.Lfunc_end118:
	.size	pli_ev_status, .Lfunc_end118-pli_ev_status
                                        # -- End function
	.globl	pli_ev_set_completion           # -- Begin function pli_ev_set_completion
	.p2align	2
	.type	pli_ev_set_completion,@function
pli_ev_set_completion:                  # @pli_ev_set_completion
# %bb.0:
	ldw r1, r3+0
	lui r6, 131072
	and r6, r1, r6
	bne r6, r0, .LBB119_2
.LBB119_1:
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
	jal r0, .LBB119_6
.LBB119_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.34)
	addi r7, r7, %lo(.L.str.34)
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
	ble r1, r11, .LBB119_5
.LBB119_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB119_4:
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
	bgt r1, r11, .LBB119_4
.LBB119_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB119_6:
	jalr r0, r31, 0
.Lfunc_end119:
	.size	pli_ev_set_completion, .Lfunc_end119-pli_ev_set_completion
                                        # -- End function
	.globl	pli_ev_set_status               # -- Begin function pli_ev_set_status
	.p2align	2
	.type	pli_ev_set_status,@function
pli_ev_set_status:                      # @pli_ev_set_status
# %bb.0:
	sth r3+0, r4
	jalr r0, r31, 0
.Lfunc_end120:
	.size	pli_ev_set_status, .Lfunc_end120-pli_ev_set_status
                                        # -- End function
	.globl	pli_ev_assign                   # -- Begin function pli_ev_assign
	.p2align	2
	.type	pli_ev_assign,@function
pli_ev_assign:                          # @pli_ev_assign
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	bne r1, r0, .LBB121_2
.LBB121_1:
	ldw r1, r4+0
	lui r4, 262160
	addi r4, r4, -1
	and r1, r1, r4
	stw r3+0, r1
	jal r0, .LBB121_6
.LBB121_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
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
	ble r1, r11, .LBB121_5
.LBB121_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB121_4:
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
	bgt r1, r11, .LBB121_4
.LBB121_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB121_6:
	jalr r0, r31, 0
.Lfunc_end121:
	.size	pli_ev_assign, .Lfunc_end121-pli_ev_assign
                                        # -- End function
	.globl	pli_display_event               # -- Begin function pli_display_event
	.p2align	2
	.type	pli_display_event,@function
pli_display_event:                      # @pli_display_event
# %bb.0:
	ldbu r1, r3+3
	andi r1, r1, 32
	bne r1, r0, .LBB122_2
.LBB122_1:
	stw r3+0, r0
	addi r1, r0, 1
	jal r0, .LBB122_6
.LBB122_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.31)
	addi r7, r7, %lo(.L.str.31)
	addi r3, r0, 8
	addi r4, r0, 1015
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB122_5
.LBB122_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB122_4:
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
	bgt r1, r11, .LBB122_4
.LBB122_5:
	add r1, r0, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB122_6:
	jalr r0, r31, 0
.Lfunc_end122:
	.size	pli_display_event, .Lfunc_end122-pli_display_event
                                        # -- End function
	.globl	pli_display_event_end           # -- Begin function pli_display_event_end
	.p2align	2
	.type	pli_display_event_end,@function
pli_display_event_end:                  # @pli_display_event_end
# %bb.0:
	lui r1, 262144
	stw r3+0, r1
	jalr r0, r31, 0
.Lfunc_end123:
	.size	pli_display_event_end, .Lfunc_end123-pli_display_event_end
                                        # -- End function
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 236
	jalr r0, r31, 0
.Lfunc_end124:
	.size	pli_iocond, .Lfunc_end124-pli_iocond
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
	blt r4, r1, .LBB125_6
.LBB125_1:
	lui r11, %hi(on_st)
	ldw r1, r11+%lo(on_st)
	addi r5, r0, 52
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB125_2:
	add r6, r1, r12
	ldw r7, r6+-36
	beq r7, r5, .LBB125_4
.LBB125_3:
	addi r12, r12, -52
	addi r4, r4, -1
	bge r4, r5, .LBB125_2
	jal r0, .LBB125_6
.LBB125_4:
	ldw r1, r6+0
	beq r1, r0, .LBB125_6
.LBB125_5:
	add r13, r3, r0
	add r3, r1, r0
	jal r31, strlen
	stw r13+0, r1
	ldw r1, r11+%lo(on_st)
	add r1, r1, r12
	ldw r1, r1+0
	jal r0, .LBB125_7
.LBB125_6:
	stw r3+0, r0
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
.LBB125_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end125:
	.size	pli_onfile, .Lfunc_end125-pli_onfile
                                        # -- End function
	.globl	pli_cx_char                     # -- Begin function pli_cx_char
	.p2align	2
	.type	pli_cx_char,@function
pli_cx_char:                            # @pli_cx_char
# %bb.0:
	addi sp, sp, -48
	stw sp+0, lr
	stw sp+44, r11
	stw sp+40, r12
	stw sp+36, r13
	stw sp+32, r14
	stw sp+28, r15
	add r15, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	add r11, r3, r0
	jal r31, memcpy
	addi r1, r0, 1
	blt r15, r1, .LBB126_8
.LBB126_1:
	add r3, r13, r15
	addi r4, r0, 32
.LBB126_2:
	add r14, r15, r0
	ldbu r5, r13+0
	bne r5, r4, .LBB126_5
.LBB126_3:
	addi r13, r13, 1
	addi r15, r14, -1
	bgt r14, r1, .LBB126_2
.LBB126_4:
	add r13, r3, r0
	add r14, r0, r0
	jal r0, .LBB126_9
.LBB126_5:
	addi r1, r0, 43
	beq r5, r1, .LBB126_9
.LBB126_6:
	addi r3, r0, 45
	beq r5, r3, .LBB126_9
.LBB126_7:
	addi r3, r12, 1
	add r4, r11, r12
	stb r4+0, r1
	add r12, r3, r0
	jal r0, .LBB126_9
.LBB126_8:
	add r14, r15, r0
.LBB126_9:
	add r3, r11, r12
	add r4, r13, r0
	add r5, r14, r0
	jal r31, memcpy
	add r3, r12, r14
	addi r1, r3, 1
	add r3, r11, r3
	addi r4, r0, 73
	stb r3+0, r4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end126:
	.size	pli_cx_char, .Lfunc_end126-pli_cx_char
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
	ble r4, r0, .LBB127_2
.LBB127_1:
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
.LBB127_2:
	lui r7, %hi(.L.str.36)
	addi r7, r7, %lo(.L.str.36)
	addi r3, r0, 8
	addi r4, r0, 1005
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
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end127:
	.size	pli_display, .Lfunc_end127-pli_display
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
.LBB128_1:
	ldw r3, r15+%lo(stdin)
	jal r31, getc
	beq r1, r16, .LBB128_5
.LBB128_2:
	beq r1, r17, .LBB128_5
.LBB128_3:
	bge r13, r14, .LBB128_1
.LBB128_4:
	addi r3, r13, 1
	add r4, r11, r13
	stb r4+0, r1
	add r13, r3, r0
	jal r0, .LBB128_1
.LBB128_5:
	beq r13, r0, .LBB128_7
.LBB128_6:
	addi r1, r13, -1
	add r3, r11, r1
	ldbu r3, r3+0
	addi r4, r0, 13
	seq r3, r3, r4
	xor r1, r1, r13
	sub r3, r0, r3
	and r1, r1, r3
	xor r13, r13, r1
.LBB128_7:
	ble r12, r13, .LBB128_10
.LBB128_8:
	sub r1, r12, r13
	add r3, r11, r13
	addi r4, r0, 32
.LBB128_9:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB128_9
.LBB128_10:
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
.Lfunc_end128:
	.size	pli_display_reply, .Lfunc_end128-pli_display_reply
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
	blt r3, r1, .LBB129_8
.LBB129_1:
	lui r1, %hi(pli_files)
	addi r1, r1, %lo(pli_files)
.LBB129_2:
	ldw r1, r1+0
	beq r1, r0, .LBB129_8
.LBB129_3:
	addi r4, r1, 236
	addi r1, r1, 244
	bgtu r4, r3, .LBB129_2
.LBB129_4:
	bleu r1, r3, .LBB129_2
.LBB129_5:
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
	ble r1, r11, .LBB129_18
.LBB129_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB129_7:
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
	bgt r1, r11, .LBB129_7
	jal r0, .LBB129_18
.LBB129_8:
	addi r1, r0, 1
	bne r3, r1, .LBB129_12
.LBB129_9:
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
	ble r1, r11, .LBB129_18
.LBB129_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB129_11:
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
	bgt r1, r11, .LBB129_11
	jal r0, .LBB129_18
.LBB129_12:
	addi r4, r0, 500
	addi r1, r0, 11
	beq r3, r1, .LBB129_15
.LBB129_13:
	addi r1, r3, -1
	addi r7, r0, 13
	bgtu r1, r7, .LBB129_15
.LBB129_14:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
.LBB129_15:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB129_18
.LBB129_16:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB129_17:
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
	bgt r1, r11, .LBB129_17
.LBB129_18:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end129:
	.size	pli_signal, .Lfunc_end129-pli_signal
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
	blt r3, r17, .LBB130_3
.LBB130_1:
	blt r12, r0, .LBB130_3
.LBB130_2:
	addi r1, r14, -1
	sub r3, r13, r12
	ble r1, r3, .LBB130_10
.LBB130_3:
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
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
	ble r1, r16, .LBB130_6
.LBB130_4:
	lui r19, %hi(on_st)
	addi r20, r0, 52
.LBB130_5:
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
	bgt r1, r16, .LBB130_5
.LBB130_6:
	sgt r1, r14, r17
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r1, r1, 1
	ble r14, r13, .LBB130_8
.LBB130_7:
	add r12, r0, r0
	jal r0, .LBB130_13
.LBB130_8:
	beq r15, r0, .LBB130_11
.LBB130_9:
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
	jal r0, .LBB130_12
.LBB130_10:
	add r1, r14, r0
	jal r0, .LBB130_13
.LBB130_11:
	sub r3, r13, r1
	addi r3, r3, 1
.LBB130_12:
	addi r4, r0, 0
	sgt r4, r3, r4
	sub r4, r0, r4
	and r12, r3, r4
.LBB130_13:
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
.Lfunc_end130:
	.size	pli_strg, .Lfunc_end130-pli_strg
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI131_0,@object
.LCPI131_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI131_0, 16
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
	beq r4, r0, .LBB131_2
.LBB131_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB131_3
.LBB131_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB131_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB131_11
.LBB131_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI131_0)
	addi r3, r3, %lo(.LCPI131_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB131_11
.LBB131_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB131_11
.LBB131_6:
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
	ble r1, r13, .LBB131_9
.LBB131_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB131_8:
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
	bgt r1, r13, .LBB131_8
.LBB131_9:
	beq r12, r0, .LBB131_14
.LBB131_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB131_15
.LBB131_11:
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
	ble r1, r11, .LBB131_16
.LBB131_12:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB131_13:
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
	bgt r1, r11, .LBB131_13
	jal r0, .LBB131_16
.LBB131_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB131_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB131_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end131:
	.size	pli_fltchk, .Lfunc_end131-pli_fltchk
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
	beq r8, r0, .LBB132_4
.LBB132_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB132_2:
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
	bgtu lr, r10, .LBB132_2
.LBB132_3:
	addi r3, r9, 1
	jal r0, .LBB132_5
.LBB132_4:
	addi r3, r0, 1
.LBB132_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB132_12
.LBB132_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB132_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB132_7
.LBB132_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB132_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB132_11
.LBB132_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB132_9
	jal r0, .LBB132_12
.LBB132_11:
	add r3, r8, r0
.LBB132_12:
	andi r4, r5, 255
	slli r5, r5, 16
	srai r5, r5, 24
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB132_16
.LBB132_13:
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
	ble r1, r11, .LBB132_16
.LBB132_14:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB132_15:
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
	bgt r1, r11, .LBB132_15
.LBB132_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end132:
	.size	pli_size_dec, .Lfunc_end132-pli_size_dec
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
	beq r13, r0, .LBB133_3
.LBB133_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB133_2:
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
	bgtu r7, r6, .LBB133_2
.LBB133_3:
	andi r1, r12, 255
	slli r3, r12, 16
	srai r3, r3, 24
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB133_7
.LBB133_4:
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
	ble r1, r11, .LBB133_7
.LBB133_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB133_6:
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
	bgt r1, r11, .LBB133_6
.LBB133_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end133:
	.size	pli_size_int, .Lfunc_end133-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB134_4
.LBB134_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 52
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -48
	addi r3, r3, 1
	addi r4, r0, 2
.LBB134_2:
	ldw r5, r1+0
	beq r5, r4, .LBB134_5
.LBB134_3:
	addi r1, r1, -52
	addi r3, r3, -1
	bge r3, r4, .LBB134_2
.LBB134_4:
	add r1, r0, r0
	jal r0, .LBB134_6
.LBB134_5:
	ldw r1, r1+12
.LBB134_6:
	jalr r0, r31, 0
.Lfunc_end134:
	.size	pli_oncode, .Lfunc_end134-pli_oncode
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
	blt r5, r4, .LBB135_6
.LBB135_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -24
	addi r5, r5, 1
	addi r6, r0, 2
.LBB135_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB135_4
.LBB135_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB135_2
	jal r0, .LBB135_6
.LBB135_4:
	ldw r5, r4+0
	beq r5, r0, .LBB135_6
.LBB135_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB135_7
.LBB135_6:
	add r4, r0, r0
.LBB135_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end135:
	.size	pli_onsource, .Lfunc_end135-pli_onsource
                                        # -- End function
	.globl	pli_onchar                      # -- Begin function pli_onchar
	.p2align	2
	.type	pli_onchar,@function
pli_onchar:                             # @pli_onchar
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	addi r4, r0, 1
	blt r5, r4, .LBB136_4
.LBB136_1:
	lui r1, %hi(on_st)
	ldw r6, r1+%lo(on_st)
	addi r1, r5, 1
	addi r7, r0, 52
	mul r5, r5, r7
	add r5, r5, r6
	addi r5, r5, -24
	addi r6, r0, 2
.LBB136_2:
	ldw r7, r5+-24
	beq r7, r6, .LBB136_6
.LBB136_3:
	addi r1, r1, -1
	addi r5, r5, -52
	bgt r1, r4, .LBB136_2
.LBB136_4:
	stw r3+0, r4
	lui r1, %hi(.L.str.38)
	addi r1, r1, %lo(.L.str.38)
.LBB136_5:
	jalr r0, r31, 0
.LBB136_6:
	stw r3+0, r4
	ldw r3, r5+0
	lui r1, %hi(.L.str.38)
	addi r1, r1, %lo(.L.str.38)
	beq r3, r0, .LBB136_5
.LBB136_7:
	ldw r6, r5+4
	blt r6, r4, .LBB136_5
.LBB136_8:
	ldw r1, r5+8
	add r1, r3, r1
	jal r0, .LBB136_5
.Lfunc_end136:
	.size	pli_onchar, .Lfunc_end136-pli_onchar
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
	blt r1, r6, .LBB137_8
.LBB137_1:
	ldw r8, r13+%lo(on_st)
	addi r7, r1, 1
	mul r1, r1, r14
	add r1, r1, r8
	addi r1, r1, -24
	addi r8, r0, 2
.LBB137_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB137_4
.LBB137_3:
	addi r7, r7, -1
	addi r1, r1, -52
	bge r7, r8, .LBB137_2
	jal r0, .LBB137_8
.LBB137_4:
	ldw r7, r1+0
	beq r7, r0, .LBB137_8
.LBB137_5:
	ldw r5, r1+4
	blt r5, r6, .LBB137_10
.LBB137_6:
	blt r4, r6, .LBB137_11
.LBB137_7:
	ldbu r3, r3+0
	jal r0, .LBB137_12
.LBB137_8:
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB137_10
.LBB137_9:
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
	bgt r1, r11, .LBB137_9
.LBB137_10:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB137_11:
	addi r3, r0, 32
.LBB137_12:
	ldw r1, r1+8
	add r1, r7, r1
	stb r1+0, r3
	jal r0, .LBB137_10
.Lfunc_end137:
	.size	pli_onchar_set, .Lfunc_end137-pli_onchar_set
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
	blt r7, r6, .LBB138_10
.LBB138_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -24
	addi r7, r7, 1
	addi r8, r0, 2
.LBB138_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB138_4
.LBB138_3:
	addi r1, r1, -52
	addi r7, r7, -1
	bge r7, r8, .LBB138_2
	jal r0, .LBB138_10
.LBB138_4:
	ldw r7, r1+0
	beq r7, r0, .LBB138_10
.LBB138_5:
	ldw r5, r1+4
	blt r5, r6, .LBB138_12
.LBB138_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB138_8
.LBB138_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB138_12
.LBB138_8:
	add r7, r5, r0
	bge r6, r4, .LBB138_7
.LBB138_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB138_7
.LBB138_10:
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB138_12
.LBB138_11:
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
	bgt r1, r11, .LBB138_11
.LBB138_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end138:
	.size	pli_onsource_set, .Lfunc_end138-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	lui r4, %hi(.L.str.41)
	addi r4, r4, %lo(.L.str.41)
	lui r3, %hi(pli_sysprint+88)
	addi r3, r3, %lo(pli_sysprint+88)
	jal r31, strcpy
	lui r4, %hi(.L.str.42)
	addi r4, r4, %lo(.L.str.42)
	lui r3, %hi(pli_sysin+88)
	addi r3, r3, %lo(pli_sysin+88)
	jal r31, strcpy
	lui r1, %hi(pli_files)
	ldw r3, r1+%lo(pli_files)
	beq r3, r0, .LBB139_4
.LBB139_1:
	lui r4, %hi(pli_sysin)
	addi r4, r4, %lo(pli_sysin)
	add r5, r3, r0
	beq r3, r4, .LBB139_5
.LBB139_2:
	ldw r5, r5+244
	beq r5, r0, .LBB139_4
.LBB139_3:
	bne r5, r4, .LBB139_2
	jal r0, .LBB139_5
.LBB139_4:
	lui r4, %hi(pli_sysin+244)
	stw r4+%lo(pli_sysin+244), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB139_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB139_9
.LBB139_6:
	ldw r5, r5+244
	beq r5, r0, .LBB139_8
.LBB139_7:
	bne r5, r4, .LBB139_6
	jal r0, .LBB139_9
.LBB139_8:
	lui r5, %hi(pli_sysprint+244)
	stw r5+%lo(pli_sysprint+244), r3
	stw r1+%lo(pli_files), r4
.LBB139_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end139:
	.size	pli_start, .Lfunc_end139-pli_start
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
	beq r11, r0, .LBB140_2
.LBB140_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB140_1
.LBB140_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end140:
	.size	pli_finish, .Lfunc_end140-pli_finish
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
	beq r11, r0, .LBB141_2
.LBB141_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+244
	bne r11, r0, .LBB141_1
.LBB141_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end141:
	.size	end_line, .Lfunc_end141-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB142_5
.LBB142_1:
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
	ble r1, r11, .LBB142_4
.LBB142_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB142_3:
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
	bgt r1, r11, .LBB142_3
.LBB142_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB142_5:
	jalr r0, r31, 0
.Lfunc_end142:
	.size	pli_end_main, .Lfunc_end142-pli_end_main
                                        # -- End function
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end143:
	.size	pli_retc, .Lfunc_end143-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end144:
	.size	pli_retv, .Lfunc_end144-pli_retv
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
	bne r14, r23, .LBB145_17
.LBB145_1:
	add r12, r6, r0
	lui r16, %hi(.L.str.47)
	addi r16, r16, %lo(.L.str.47)
	blt r6, r19, .LBB145_18
.LBB145_2:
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
	jal r0, .LBB145_6
.LBB145_3:
	add r3, r0, r0
.LBB145_4:
	seq r1, r1, r28
	sub r1, r0, r1
	ldw r4, sp+52
	and r1, r4, r1
	sub r3, r0, r3
	and r1, r1, r3
	xor r4, r4, r1
	stw sp+52, r4
.LBB145_5:
	addi r14, r14, 1
	bge r14, r12, .LBB145_19
.LBB145_6:
	add r1, r17, r14
	ldbu r3, r1+0
	jal r31, toupper
	add r18, r1, r0
	beq r1, r22, .LBB145_10
.LBB145_7:
	add r1, r18, r0
	beq r1, r24, .LBB145_12
.LBB145_8:
	bne r1, r25, .LBB145_13
.LBB145_9:
	sne r11, r18, r22
	jal r0, .LBB145_5
.LBB145_10:
	addi r20, r14, 1
	add r1, r22, r0
	add r3, r19, r0
	bge r20, r12, .LBB145_4
.LBB145_11:
	add r1, r17, r20
	ldbu r3, r1+0
	jal r31, toupper
	add r14, r20, r0
	bne r1, r24, .LBB145_8
.LBB145_12:
	sne fp, r18, r22
	jal r0, .LBB145_5
.LBB145_13:
	beq r18, r22, .LBB145_3
.LBB145_14:
	beq r1, r26, .LBB145_16
.LBB145_15:
	add r3, r19, r0
	bne r1, r27, .LBB145_4
.LBB145_16:
	stw sp+52, r19
	jal r0, .LBB145_5
.LBB145_17:
	lui r16, %hi(.L.str.49)
	addi r16, r16, %lo(.L.str.49)
.LBB145_18:
	add r18, r0, r0
	add r17, r0, r0
	jal r0, .LBB145_20
.LBB145_19:
	addi r1, r0, 0
	seq r18, r11, r1
	seq r17, fp, r1
	ldw r14, sp+32
	ldw r20, sp+48
.LBB145_20:
	add r3, r16, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB145_23
.LBB145_21:
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r12, sp, 56
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r16, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB145_23
.LBB145_22:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB145_24
.LBB145_23:
	add r3, r16, r0
.LBB145_24:
	seq r1, r14, r23
	slli r1, r1, 2
	lui r4, %hi(dump_used)
	addi r4, r4, %lo(dump_used)
	add r11, r1, r4
	ldw r1, r11+0
	addi r22, r0, 0
	seq r1, r1, r22
	lui r4, %hi(.L.str.50)
	addi r4, r4, %lo(.L.str.50)
	lui r5, %hi(.L.str.51)
	addi r5, r5, %lo(.L.str.51)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r31, fopen
	beq r1, r0, .LBB145_63
.LBB145_25:
	add r12, r1, r0
	stw r11+0, r19
	stw sp+36, r17
	bne r14, r23, .LBB145_28
.LBB145_26:
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	lui r5, %hi(.L.str.47)
	addi r5, r5, %lo(.L.str.47)
	add r3, r12, r0
	add r6, r21, r0
	jal r31, fprintf
	blt r13, r19, .LBB145_30
.LBB145_27:
	addi r4, r0, 1
	add r3, r20, r0
	add r5, r13, r0
	add r6, r12, r0
	jal r31, fwrite
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	stw sp+28, r21
	beq r18, r0, .LBB145_31
	jal r0, .LBB145_32
.LBB145_28:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r6, r1+0
	blt r15, r0, .LBB145_62
.LBB145_29:
	addi r1, r0, 127
	sltu r1, r15, r1
	sub r1, r0, r1
	xori r3, r15, 127
	and r1, r3, r1
	xori r5, r1, 127
	lui r4, %hi(.L.str.54)
	addi r4, r4, %lo(.L.str.54)
	add r3, r12, r0
	add r7, r21, r0
	jal r31, fprintf
.LBB145_30:
	stw sp+28, r21
	bne r18, r0, .LBB145_32
.LBB145_31:
	lui r4, %hi(.L.str.55)
	addi r4, r4, %lo(.L.str.55)
	add r3, r12, r0
	jal r31, fprintf
.LBB145_32:
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
	add r3, r12, r0
	jal r31, fprintf
	lui r1, %hi(on_n)
	ldw r21, r1+%lo(on_n)
	lui r18, %hi(pli_files)
	addi r18, r18, %lo(pli_files)
	blt r21, r19, .LBB145_47
.LBB145_33:
	lui r23, %hi(on_st)
	ldw r1, r23+%lo(on_st)
	addi r24, r0, 52
	addi r25, r0, 15
	lui r3, %hi(io_names)
	addi r3, r3, %lo(io_names)
	stw sp+44, r3
	lui r3, %hi(.L.str.57)
	addi r3, r3, %lo(.L.str.57)
	stw sp+40, r3
	addi r27, r0, 11
	lui r3, %hi(.L.str.58)
	addi r3, r3, %lo(.L.str.58)
	stw sp+48, r3
	addi r28, r0, -15
	lui fp, %hi(cond_names)
	addi fp, fp, %lo(cond_names)
	lui r15, %hi(.L.str.59)
	addi r15, r15, %lo(.L.str.59)
	lui r17, %hi(.L.str.61)
	addi r17, r17, %lo(.L.str.61)
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	xor r20, r3, r17
	lui r26, %hi(.L.str.62)
	addi r26, r26, %lo(.L.str.62)
	xor r13, r3, r26
	lui r16, %hi(.L.str.60)
	addi r16, r16, %lo(.L.str.60)
	jal r0, .LBB145_37
.LBB145_34:
	add r3, r12, r0
	ldw r4, sp+48
.LBB145_35:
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
.LBB145_36:
	ble r11, r19, .LBB145_47
.LBB145_37:
	add r11, r21, r0
	addi r21, r21, -1
	mul r14, r21, r24
	add r3, r1, r14
	ldw r4, r3+4
	bne r4, r19, .LBB145_36
.LBB145_38:
	ldw r1, r3+8
	blt r1, r25, .LBB145_44
.LBB145_39:
	add r4, r18, r0
.LBB145_40:
	ldw r3, r4+0
	beq r3, r0, .LBB145_44
.LBB145_41:
	addi r5, r3, 236
	addi r4, r3, 244
	bgtu r5, r1, .LBB145_40
.LBB145_42:
	bleu r4, r1, .LBB145_40
.LBB145_43:
	sub r1, r1, r5
	slli r1, r1, 2
	ldw r4, sp+44
	add r1, r1, r4
	ldw r5, r1+0
	addi r6, r3, 88
	add r3, r12, r0
	ldw r4, sp+40
	jal r0, .LBB145_35
.LBB145_44:
	beq r1, r27, .LBB145_34
.LBB145_45:
	addi r3, r1, -15
	bleu r3, r28, .LBB145_34
.LBB145_46:
	slli r1, r1, 2
	add r1, r1, fp
	ldw r5, r1+0
	add r3, r12, r0
	add r4, r15, r0
	jal r0, .LBB145_35
.LBB145_47:
	ldw r1, sp+36
	bne r1, r0, .LBB145_60
.LBB145_48:
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	add r3, r12, r0
	jal r31, fprintf
	ldw r11, r18+0
	beq r11, r0, .LBB145_60
.LBB145_49:
	lui r23, %hi(.L.str.65)
	addi r23, r23, %lo(.L.str.65)
	lui r1, %hi(.L.str.66)
	addi r1, r1, %lo(.L.str.66)
	xor r24, r1, r23
	lui r25, %hi(.L.str.68)
	addi r25, r25, %lo(.L.str.68)
	lui r1, %hi(.L.str.69)
	addi r1, r1, %lo(.L.str.69)
	xor r26, r1, r25
	lui r27, %hi(.L.str.67)
	addi r27, r27, %lo(.L.str.67)
	lui r13, %hi(.L.str.64)
	addi r13, r13, %lo(.L.str.64)
	addi r14, r0, 10
	lui r1, %hi(.L.str.75)
	addi r1, r1, %lo(.L.str.75)
	stw sp+44, r1
	lui r28, %hi(.L.str.72)
	addi r28, r28, %lo(.L.str.72)
	lui r1, %hi(.L.str.73)
	addi r1, r1, %lo(.L.str.73)
	xor r1, r1, r28
	stw sp+48, r1
	lui fp, %hi(.L.str.74)
	addi fp, fp, %lo(.L.str.74)
	lui r1, %hi(.L.str.5)
	addi r1, r1, %lo(.L.str.5)
	xor r15, r1, fp
	lui r16, %hi(.L.str.71)
	addi r16, r16, %lo(.L.str.71)
	lui r17, %hi(.L.str.70)
	addi r17, r17, %lo(.L.str.70)
	jal r0, .LBB145_52
.LBB145_50:
	add r3, r14, r0
	add r4, r12, r0
	jal r31, fputc
.LBB145_51:
	ldw r11, r11+244
	beq r11, r0, .LBB145_60
.LBB145_52:
	ldw r1, r11+72
	beq r1, r0, .LBB145_51
.LBB145_53:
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
	bne r1, r0, .LBB145_56
.LBB145_54:
	bne r20, r0, .LBB145_57
.LBB145_55:
	ldw r3, r11+120
	bne r3, r0, .LBB145_58
	jal r0, .LBB145_50
.LBB145_56:
	ldw r5, r11+4
	ldw r6, r11+8
	add r3, r12, r0
	add r4, r17, r0
	jal r31, fprintf
	beq r20, r0, .LBB145_55
.LBB145_57:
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
	beq r3, r0, .LBB145_50
.LBB145_58:
	add r4, r18, r0
	jal r31, strcmp
	beq r1, r0, .LBB145_50
.LBB145_59:
	ldw r5, r11+120
	add r3, r12, r0
	ldw r4, sp+44
	jal r31, fprintf
	jal r0, .LBB145_50
.LBB145_60:
	addi r3, r0, 10
	add r4, r12, r0
	jal r31, fputc
	add r3, r12, r0
	jal r31, fclose
	ldw r1, sp+52
	bne r1, r0, .LBB145_66
.LBB145_61:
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
.LBB145_62:
	lui r4, %hi(.L.str.53)
	addi r4, r4, %lo(.L.str.53)
	add r3, r12, r0
	add r5, r6, r0
	add r6, r21, r0
	jal r31, fprintf
	stw sp+28, r21
	beq r18, r0, .LBB145_31
	jal r0, .LBB145_32
.LBB145_63:
	slli r1, r14, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.52)
	addi r4, r4, %lo(.L.str.52)
	addi r3, sp, 56
	add r6, r16, r0
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r19, .LBB145_65
.LBB145_64:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB145_65:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.150)
	addi r4, r4, %lo(.L.str.150)
	addi r5, sp, 56
	add r6, r21, r0
	jal r0, .LBB145_69
.LBB145_66:
	ldw r1, sp+32
	slli r1, r1, 2
	lui r3, %hi(pli_dump.names)
	addi r3, r3, %lo(pli_dump.names)
	add r1, r1, r3
	ldw r5, r1+0
	lui r4, %hi(.L.str.76)
	addi r4, r4, %lo(.L.str.76)
	addi r3, sp, 56
	jal r31, sprintf
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r11, %hi(stderr)
	blt r1, r19, .LBB145_68
.LBB145_67:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB145_68:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.150)
	addi r4, r4, %lo(.L.str.150)
	addi r5, sp, 56
	ldw r6, sp+28
.LBB145_69:
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end145:
	.size	pli_dump, .Lfunc_end145-pli_dump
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
.Lfunc_end146:
	.size	pli_ckpt, .Lfunc_end146-pli_ckpt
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
	blt r1, r3, .LBB147_2
.LBB147_1:
	ldw r4, r12+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB147_2:
	ldw r3, r12+%lo(stderr)
	lui r4, %hi(.L.str.150)
	addi r4, r4, %lo(.L.str.150)
	lui r5, %hi(.L.str.77)
	addi r5, r5, %lo(.L.str.77)
	add r6, r11, r0
	jal r31, fprintf
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end147:
	.size	pli_restart, .Lfunc_end147-pli_restart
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
.Lfunc_end148:
	.size	pli_stop, .Lfunc_end148-pli_stop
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
	bne r4, r0, .LBB149_4
.LBB149_1:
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
	ble r1, r12, .LBB149_4
.LBB149_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB149_3:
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
	bgt r1, r12, .LBB149_3
.LBB149_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end149:
	.size	terminate, .Lfunc_end149-terminate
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
	bne r1, r0, .LBB150_4
.LBB150_1:
	lui r7, %hi(.L.str.78)
	addi r7, r7, %lo(.L.str.78)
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
	ble r1, r12, .LBB150_4
.LBB150_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB150_3:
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
	bgt r1, r12, .LBB150_3
.LBB150_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end150:
	.size	pli_alloc, .Lfunc_end150-pli_alloc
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
	bne r3, r0, .LBB151_4
.LBB151_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.79)
	addi r7, r7, %lo(.L.str.79)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB151_4
.LBB151_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB151_3:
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
	bgt r1, r12, .LBB151_3
.LBB151_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end151:
	.size	pli_free, .Lfunc_end151-pli_free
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
	blt r5, r0, .LBB152_2
.LBB152_1:
	addi r1, r0, -1
	bgt r13, r1, .LBB152_5
.LBB152_2:
	lui r7, %hi(.L.str.80)
	addi r7, r7, %lo(.L.str.80)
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
	ble r1, r14, .LBB152_5
.LBB152_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB152_4:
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
	bgt r1, r14, .LBB152_4
.LBB152_5:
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
.Lfunc_end152:
	.size	pli_ctl_alloc, .Lfunc_end152-pli_ctl_alloc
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
	bne r1, r0, .LBB153_4
.LBB153_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.81)
	addi r7, r7, %lo(.L.str.81)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB153_4
.LBB153_2:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB153_3:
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
	bgt r1, r12, .LBB153_3
.LBB153_4:
	ldw r1, r11+0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end153:
	.size	pli_ctl_cur, .Lfunc_end153-pli_ctl_cur
                                        # -- End function
	.globl	pli_ctl_free                    # -- Begin function pli_ctl_free
	.p2align	2
	.type	pli_ctl_free,@function
pli_ctl_free:                           # @pli_ctl_free
# %bb.0:
	add r1, r3, r0
	ldw r3, r3+0
	beq r3, r0, .LBB154_2
.LBB154_1:
	ldw r4, r3+0
	stw r1+0, r4
	jal r0, free
.LBB154_2:
	jalr r0, r31, 0
.Lfunc_end154:
	.size	pli_ctl_free, .Lfunc_end154-pli_ctl_free
                                        # -- End function
	.globl	pli_ctl_count                   # -- Begin function pli_ctl_count
	.p2align	2
	.type	pli_ctl_count,@function
pli_ctl_count:                          # @pli_ctl_count
# %bb.0:
	addi r1, r0, -1
.LBB155_1:
	ldw r3, r3+0
	addi r1, r1, 1
	bne r3, r0, .LBB155_1
.LBB155_2:
	jalr r0, r31, 0
.Lfunc_end155:
	.size	pli_ctl_count, .Lfunc_end155-pli_ctl_count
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
	ble r3, r4, .LBB156_5
.LBB156_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.82)
	addi r13, r13, %lo(.L.str.82)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 52
	jal r0, .LBB156_3
.LBB156_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB156_5
.LBB156_3:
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
	ble r1, r16, .LBB156_2
.LBB156_4:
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
	bgt r1, r16, .LBB156_4
	jal r0, .LBB156_2
.LBB156_5:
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
.Lfunc_end156:
	.size	pli_area_alloc, .Lfunc_end156-pli_area_alloc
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
	blt r14, r0, .LBB157_2
.LBB157_1:
	ldw r1, r11+0
	blt r14, r1, .LBB157_5
.LBB157_2:
	lui r7, %hi(.L.str.83)
	addi r7, r7, %lo(.L.str.83)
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
	ble r1, r13, .LBB157_5
.LBB157_3:
	lui r16, %hi(on_st)
	addi r17, r0, 52
.LBB157_4:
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
	bgt r1, r13, .LBB157_4
.LBB157_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB157_7
.LBB157_6:
	stw r11+4, r14
.LBB157_7:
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
.Lfunc_end157:
	.size	pli_area_free, .Lfunc_end157-pli_area_free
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
	bge r4, r14, .LBB158_3
.LBB158_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB158_2:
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
	blt r11, r14, .LBB158_2
.LBB158_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end158:
	.size	pli_replicate, .Lfunc_end158-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end159:
	.size	pli_area_init, .Lfunc_end159-pli_area_init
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
	ble r5, r1, .LBB160_5
.LBB160_1:
	lui r14, %hi(.L.str.84)
	addi r14, r14, %lo(.L.str.84)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 52
	jal r0, .LBB160_3
.LBB160_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB160_5
.LBB160_3:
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
	ble r1, r17, .LBB160_2
.LBB160_4:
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
	bgt r1, r17, .LBB160_4
	jal r0, .LBB160_2
.LBB160_5:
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
.Lfunc_end160:
	.size	pli_area_copy, .Lfunc_end160-pli_area_copy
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
	lui r7, %hi(.L.str.85)
	addi r7, r7, %lo(.L.str.85)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB161_3
.LBB161_1:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB161_2:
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
	bgt r1, r11, .LBB161_2
.LBB161_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end161:
	.size	pli_select_error, .Lfunc_end161-pli_select_error
                                        # -- End function
	.globl	pli_no_return                   # -- Begin function pli_no_return
	.p2align	2
	.type	pli_no_return,@function
pli_no_return:                          # @pli_no_return
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(sort_e15)
	ldw r1, r1+%lo(sort_e15)
	beq r1, r0, .LBB162_2
.LBB162_1:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r3, r0, 12
	bne r1, r3, .LBB162_6
.LBB162_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	lui r7, %hi(.L.str.86)
	addi r7, r7, %lo(.L.str.86)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB162_5
.LBB162_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB162_4:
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
	bgt r1, r11, .LBB162_4
.LBB162_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB162_6:
	jalr r0, r31, 0
.Lfunc_end162:
	.size	pli_no_return, .Lfunc_end162-pli_no_return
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
	beq r1, r0, .LBB163_3
.LBB163_1:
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
.LBB163_2:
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
	bne r17, r0, .LBB163_2
.LBB163_3:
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
	blt r5, r4, .LBB163_6
.LBB163_4:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB163_5:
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
	bgtu r8, r4, .LBB163_5
	jal r0, .LBB163_7
.LBB163_6:
	add r1, r0, r0
	add r3, r0, r0
.LBB163_7:
	addi r5, r0, 64
	slt r5, r14, r5
	sub r5, r0, r5
	xori r6, r14, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 16
	blt r14, r4, .LBB163_10
.LBB163_8:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB163_9:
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
	bne r4, r10, .LBB163_9
.LBB163_10:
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
.Lfunc_end163:
	.size	pli_eout_int, .Lfunc_end163-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI164_0,@object
.LCPI164_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI164_0, 8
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
	bleu r1, r22, .LBB164_1
	jal r0, .LBB164_230
.LBB164_1:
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
	lui r3, %hi(.LJTI164_0)
	addi r3, r3, %lo(.LJTI164_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB164_2:
	addi r15, r0, 0
	sgt r16, r19, r15
	sub r1, r0, r16
	and r14, r19, r1
	ldw r1, r13+0
	beq r1, r0, .LBB164_74
.LBB164_3:
	ldw r3, r13+4
	addi r1, r0, 1
	blt r3, r1, .LBB164_88
.LBB164_4:
	addi r1, r13, 12
	addi r4, r3, -1
.LBB164_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r17, r4, r15
	bne r4, r0, .LBB164_7
.LBB164_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB164_5
.LBB164_7:
	ldw r1, r13+8
	ble r1, r14, .LBB164_95
	jal r0, .LBB164_89
.LBB164_8:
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
	blt r16, r3, .LBB164_70
.LBB164_9:
	add r15, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.133)
	addi r18, r18, %lo(.L.str.133)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB164_11
.LBB164_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB164_71
.LBB164_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB164_13
.LBB164_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB164_10
.LBB164_13:
	slli r3, r3, 1
	bge r1, r14, .LBB164_12
.LBB164_14:
	add r5, r15, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB164_12
.LBB164_15:
	add r23, r10, r0
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	add r14, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB164_60
.LBB164_16:
	addi r3, r0, 87
	addi r18, r0, 57
	addi r19, r0, 65
	addi r22, r0, 88
	addi r4, r0, 97
	addi r5, r0, 120
	add r6, r15, r0
	add r7, r14, r0
	add r8, r0, r0
	jal r0, .LBB164_18
.LBB164_17:
	addi r7, r7, -1
	addi r6, r6, 1
	beq r7, r0, .LBB164_42
.LBB164_18:
	ldbu r9, r6+0
	ble r9, r3, .LBB164_22
.LBB164_19:
	add r8, r1, r0
	beq r9, r22, .LBB164_17
.LBB164_20:
	add r8, r1, r0
	beq r9, r4, .LBB164_17
.LBB164_21:
	add r8, r1, r0
	beq r9, r5, .LBB164_17
	jal r0, .LBB164_60
.LBB164_22:
	beq r9, r18, .LBB164_17
.LBB164_23:
	add r8, r1, r0
	beq r9, r19, .LBB164_17
	jal r0, .LBB164_60
.LBB164_24:
	addi r1, r0, 0
	slt r1, r18, r1
	xor r3, r16, r18
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r18, r1
	addi r1, r0, 1
	bge r12, r1, .LBB164_25
	jal r0, .LBB164_230
.LBB164_25:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB164_27
.LBB164_26:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB164_27
	jal r0, .LBB164_230
.LBB164_27:
	add r4, r13, r0
	bge r14, r16, .LBB164_26
.LBB164_28:
	add r1, r17, r14
	ldbu r4, r1+0
	jal r0, .LBB164_26
.LBB164_29:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r15, r1+1632
	lui r16, %hi(.LCPI164_0)
	addi r16, r16, %lo(.LCPI164_0)
	add r17, r10, r0
	beq r10, r0, .LBB164_75
.LBB164_30:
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
	lui r5, %hi(.L.str.172)
	addi r5, r5, %lo(.L.str.172)
	addi r14, sp, 68
	addi r4, r0, 64
	add r3, r14, r0
	jal r31, snprintf
	addi r3, r14, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB164_32
.LBB164_31:
	addi r3, r3, 1
.LBB164_32:
	ldbu r6, r3+-1
	beq r6, r1, .LBB164_31
.LBB164_33:
	beq r6, r0, .LBB164_40
.LBB164_34:
	beq r6, r4, .LBB164_40
.LBB164_35:
	addi r7, r5, 1
	addi r8, sp, 28
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB164_31
.LBB164_36:
	ldw r1, r11+168
	beq r1, r0, .LBB164_79
.LBB164_37:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.171)
	addi r7, r7, %lo(.L.str.171)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB164_38
	jal r0, .LBB164_230
.LBB164_38:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB164_39:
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
	bgt r1, r11, .LBB164_39
	jal r0, .LBB164_230
.LBB164_40:
	addi r1, sp, 28
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB164_120
.LBB164_41:
	jal r31, atoi
	add r14, r1, r0
	add r1, r17, r0
	jal r0, .LBB164_131
.LBB164_42:
	beq r8, r0, .LBB164_60
.LBB164_43:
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
	jal r0, .LBB164_46
.LBB164_44:
	ldbu r1, r16+0
	beq r1, r0, .LBB164_160
.LBB164_45:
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
	bne r1, r0, .LBB164_46
	jal r0, .LBB164_230
.LBB164_46:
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
	jal r0, .LBB164_48
.LBB164_47:
	addi r6, sp, 68
	add r6, r6, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r13, r4, .LBB164_50
.LBB164_48:
	add r5, r17, r0
	bge r4, r1, .LBB164_47
.LBB164_49:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB164_47
.LBB164_50:
	addi r1, sp, 68
	add r3, r15, r0
	add r4, r14, r0
	jal r0, .LBB164_53
.LBB164_51:
	addi r5, r5, -91
	andi r5, r5, 255
	bltu r5, r21, .LBB164_45
.LBB164_52:
	addi r4, r4, -1
	addi r1, r1, 1
	addi r3, r3, 1
	beq r4, r0, .LBB164_44
.LBB164_53:
	ldbu r6, r3+0
	beq r6, r0, .LBB164_45
.LBB164_54:
	andi r7, r6, 223
	beq r7, r22, .LBB164_52
.LBB164_55:
	ldbu r5, r1+0
	beq r5, r17, .LBB164_52
.LBB164_56:
	beq r7, r19, .LBB164_51
.LBB164_57:
	bne r6, r18, .LBB164_52
.LBB164_58:
	andi r6, r5, 254
	beq r6, r23, .LBB164_52
.LBB164_59:
	andi r5, r5, 248
	beq r5, r24, .LBB164_52
	jal r0, .LBB164_45
.LBB164_60:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB164_82
.LBB164_61:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB164_86
.LBB164_62:
	bne r23, r0, .LBB164_64
.LBB164_63:
	add r3, r13, r0
	jal r31, dec_to_dbl
	add r20, r1, r0
	add r21, r2, r0
.LBB164_64:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	add r1, r15, r1
	ldb r3, r1+0
	addi r4, sp, 68
	add r5, r20, r0
	add r6, r21, r0
	jal r31, pic_fedit
	bne r1, r0, .LBB164_67
.LBB164_65:
	beq r12, r0, .LBB164_67
.LBB164_66:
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
.LBB164_67:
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
	bgeu r4, r5, .LBB164_121
.LBB164_68:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB164_121
.LBB164_69:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB164_122
.LBB164_70:
	add r16, r0, r0
.LBB164_71:
	ble r13, r16, .LBB164_230
.LBB164_72:
	sub r13, r13, r16
	addi r12, r0, 32
.LBB164_73:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB164_73
	jal r0, .LBB164_230
.LBB164_74:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r14, .LBB164_95
	jal r0, .LBB164_89
.LBB164_75:
	addi r3, sp, 68
	addi r5, r0, 92
	add r4, r13, r0
	jal r31, memcpy
	ldw r4, sp+72
	addi r5, r0, 1
	blt r4, r5, .LBB164_125
.LBB164_76:
	addi r1, sp, 68
	addi r6, r1, 11
	add r1, r17, r0
.LBB164_77:
	add r3, r4, r0
	addi r4, r4, -1
	add r7, r6, r3
	ldbu r7, r7+0
	bne r7, r0, .LBB164_127
.LBB164_78:
	stw sp+72, r4
	bgtu r3, r5, .LBB164_77
	jal r0, .LBB164_126
.LBB164_79:
	addi r1, r0, 1
	blt r16, r1, .LBB164_81
.LBB164_80:
	ldbu r4, r17+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r16, r16, -1
	addi r17, r17, 1
	bne r16, r0, .LBB164_80
.LBB164_81:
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
.LBB164_82:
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
	beq r1, r0, .LBB164_86
.LBB164_83:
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
	blt r12, r1, .LBB164_230
.LBB164_84:
	addi r13, sp, 68
.LBB164_85:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB164_85
	jal r0, .LBB164_230
.LBB164_86:
	addi r4, r0, 63
.LBB164_87:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB164_230
.LBB164_88:
	add r17, r0, r0
	ldw r1, r13+8
	ble r1, r14, .LBB164_95
.LBB164_89:
	addi r3, r0, -1
	xor r3, r14, r3
	add r1, r1, r3
	ldw r3, r13+4
	bge r1, r3, .LBB164_95
.LBB164_90:
	addi r20, r13, 12
	add r1, r20, r1
	ldbu r21, r1+0
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
	bltu r21, r22, .LBB164_96
.LBB164_91:
	ldw r1, r13+4
	sgt r3, r1, r15
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r4, r0, 80
	add r5, r0, r0
.LBB164_92:
	beq r1, r5, .LBB164_182
.LBB164_93:
	add r6, r20, r5
	ldbu r7, r6+0
	bleu r7, r3, .LBB164_183
.LBB164_94:
	stb r6+0, r0
	addi r5, r5, 1
	bne r5, r4, .LBB164_92
	jal r0, .LBB164_96
.LBB164_95:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, dec_rescale
.LBB164_96:
	ldw r1, r13+4
	addi r15, r0, 1
	blt r1, r15, .LBB164_100
.LBB164_97:
	addi r3, r13, 11
.LBB164_98:
	add r4, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB164_102
.LBB164_99:
	addi r1, r4, -1
	stw r13+4, r1
	bgtu r4, r15, .LBB164_98
	jal r0, .LBB164_101
.LBB164_100:
	bne r1, r0, .LBB164_102
.LBB164_101:
	stw r13+0, r0
.LBB164_102:
	addi r1, r18, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB164_106
.LBB164_103:
	blt r18, r15, .LBB164_230
.LBB164_104:
	addi r12, r0, 42
.LBB164_105:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_105
	jal r0, .LBB164_230
.LBB164_106:
	or  r1, r16, r17
	beq r1, r0, .LBB164_114
.LBB164_107:
	ble r19, r0, .LBB164_162
.LBB164_108:
	beq r17, r0, .LBB164_164
.LBB164_109:
	addi r1, r14, 2
	ble r18, r1, .LBB164_184
.LBB164_110:
	addi r1, r0, 17
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r4, r3, -2
	sub r1, r4, r14
	ble r1, r0, .LBB164_184
.LBB164_111:
	sub r4, r18, r4
	addi r5, r0, 3
	blt r4, r5, .LBB164_231
.LBB164_112:
	sub r3, r18, r3
	addi r5, r0, 66
	add r4, r0, r0
.LBB164_113:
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
	bne r3, r4, .LBB164_113
	jal r0, .LBB164_232
.LBB164_114:
	addi r1, r0, 15
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r18, r3
	addi r4, r3, -1
	beq r1, r0, .LBB164_117
.LBB164_115:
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
.LBB164_116:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB164_116
.LBB164_117:
	beq r4, r0, .LBB164_175
.LBB164_118:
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
.LBB164_119:
	add r6, r4, r1
	stb r6+0, r3
	addi r1, r1, 1
	bne r1, r5, .LBB164_119
	jal r0, .LBB164_174
.LBB164_120:
	add r14, r0, r0
	add r1, r17, r0
	jal r0, .LBB164_131
.LBB164_121:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB164_122:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r12, r1, r3
	addi r1, r0, 1
	blt r12, r1, .LBB164_230
.LBB164_123:
	addi r13, sp, 68
.LBB164_124:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB164_124
	jal r0, .LBB164_230
.LBB164_125:
	add r5, r0, r0
	add r1, r17, r0
	bne r4, r0, .LBB164_130
.LBB164_126:
	lui r4, %hi(.L.str.173)
	addi r4, r4, %lo(.L.str.173)
	addi r3, sp, 28
	jal r31, strcpy
	add r1, r17, r0
	add r14, r0, r0
	jal r0, .LBB164_131
.LBB164_127:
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
.LBB164_128:
	ldbu r8, r6+0
	addi r8, r8, 48
	stb r7+0, r8
	addi r5, r5, -1
	addi r7, r7, 1
	addi r6, r6, -1
	bne r5, r0, .LBB164_128
.LBB164_129:
	addi r5, r4, 1
	add r4, r3, r0
.LBB164_130:
	addi r3, sp, 28
	add r3, r3, r5
	stb r3+0, r0
	ldw r3, sp+76
	addi r5, r0, -1
	xor r3, r3, r5
	add r14, r4, r3
.LBB164_131:
	beq r1, r0, .LBB164_133
.LBB164_132:
	ldw r5, r16+4
	ldw r4, r16+0
	flt.d r17, r20, r4
	jal r0, .LBB164_139
.LBB164_133:
	ldw r1, r13+0
	beq r1, r0, .LBB164_138
.LBB164_134:
	ldw r1, r13+4
	addi r17, r0, 1
	blt r1, r17, .LBB164_138
.LBB164_135:
	addi r3, r13, 12
.LBB164_136:
	ldbu r4, r3+0
	bne r4, r0, .LBB164_139
.LBB164_137:
	addi r3, r3, 1
	addi r1, r1, -1
	bne r1, r0, .LBB164_136
.LBB164_138:
	add r17, r0, r0
.LBB164_139:
	addi r23, r0, 1
	addi r1, sp, 28
	addi r20, r0, 48
	jal r0, .LBB164_141
.LBB164_140:
	addi r1, r1, 1
.LBB164_141:
	ldbu r3, r1+0
	beq r3, r20, .LBB164_140
.LBB164_142:
	beq r3, r0, .LBB164_144
.LBB164_143:
	add r23, r0, r0
	jal r0, .LBB164_140
.LBB164_144:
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
	blt r22, r13, .LBB164_149
.LBB164_145:
	add r3, r0, r0
	jal r0, .LBB164_147
.LBB164_146:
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
	beq r21, r3, .LBB164_149
.LBB164_147:
	add r4, r20, r0
	bge r3, r1, .LBB164_146
.LBB164_148:
	addi r4, sp, 28
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB164_146
.LBB164_149:
	xor r16, r15, r16
	add r15, r0, r0
	add r19, r0, r0
	bne r23, r0, .LBB164_191
.LBB164_150:
	addi r3, sp, 28
	jal r31, strlen
	ble r1, r21, .LBB164_189
.LBB164_151:
	addi r1, sp, 28
	add r1, r1, r21
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB164_189
.LBB164_152:
	blt r22, r13, .LBB164_159
.LBB164_153:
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
.LBB164_154:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB164_188
.LBB164_155:
	stb r5+0, r20
	addi r1, r1, -1
	bgt r1, r0, .LBB164_154
.LBB164_156:
	beq r22, r13, .LBB164_159
.LBB164_157:
	add r1, r21, r0
.LBB164_158:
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
	bgt r1, r13, .LBB164_158
.LBB164_159:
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
	jal r0, .LBB164_190
.LBB164_160:
	addi r12, sp, 68
.LBB164_161:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r12, r12, 1
	bne r14, r0, .LBB164_161
	jal r0, .LBB164_230
.LBB164_162:
	bne r18, r15, .LBB164_169
.LBB164_163:
	addi r4, r0, 42
	jal r0, .LBB164_87
.LBB164_164:
	addi r1, r14, 1
	ble r18, r1, .LBB164_186
.LBB164_165:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r14
	ble r3, r15, .LBB164_186
.LBB164_166:
	addi r3, r3, -2
	sub r1, r18, r1
	blt r1, r15, .LBB164_237
.LBB164_167:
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
.LBB164_168:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB164_168
	jal r0, .LBB164_238
.LBB164_169:
	addi r1, r0, 16
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r18, r1
	beq r3, r0, .LBB164_172
.LBB164_170:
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
.LBB164_171:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB164_171
.LBB164_172:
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
.LBB164_173:
	add r6, r3, r1
	stb r6+0, r4
	addi r1, r1, 1
	bne r1, r5, .LBB164_173
.LBB164_174:
	add r1, r18, r1
.LBB164_175:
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
.LBB164_176:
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
	beq r1, r0, .LBB164_180
.LBB164_177:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1400
	blt r12, r15, .LBB164_230
.LBB164_178:
	addi r13, sp, 68
.LBB164_179:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB164_179
	jal r0, .LBB164_230
.LBB164_180:
	addi r12, r0, 42
.LBB164_181:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_181
	jal r0, .LBB164_230
.LBB164_182:
	add r3, r20, r1
	addi r4, r0, 1
	stb r3+0, r4
	addi r1, r1, 1
	stw r13+4, r1
	jal r0, .LBB164_96
.LBB164_183:
	addi r1, r7, 1
	stb r6+0, r1
	jal r0, .LBB164_96
.LBB164_184:
	addi r12, r0, 42
.LBB164_185:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_185
	jal r0, .LBB164_230
.LBB164_186:
	addi r12, r0, 42
.LBB164_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_187
	jal r0, .LBB164_230
.LBB164_188:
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
.LBB164_189:
	add r15, r14, r0
.LBB164_190:
	add r19, r17, r0
.LBB164_191:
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
	bgtu r4, r5, .LBB164_195
.LBB164_192:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB164_196
.LBB164_193:
	addi r4, r0, 4
	ble r3, r4, .LBB164_196
.LBB164_194:
	addi r3, r3, -5
	addi r14, r0, 3
	jal r0, .LBB164_204
.LBB164_195:
	addi r4, r0, 3
	bgt r3, r4, .LBB164_203
.LBB164_196:
	beq r12, r0, .LBB164_200
.LBB164_197:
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
	ble r1, r12, .LBB164_200
.LBB164_198:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB164_199:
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
	bgt r1, r12, .LBB164_199
.LBB164_200:
	blt r18, r13, .LBB164_230
.LBB164_201:
	addi r12, r0, 42
.LBB164_202:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_202
	jal r0, .LBB164_230
.LBB164_203:
	addi r3, r3, -4
	addi r14, r0, 2
.LBB164_204:
	beq r3, r0, .LBB164_207
.LBB164_205:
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
.LBB164_206:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB164_206
.LBB164_207:
	beq r19, r0, .LBB164_209
.LBB164_208:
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
	jal r0, .LBB164_210
.LBB164_209:
	add r4, r3, r0
.LBB164_210:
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
.LBB164_211:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB164_211
.LBB164_212:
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
	beq r16, r0, .LBB164_218
.LBB164_213:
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
	blt r16, r13, .LBB164_217
.LBB164_214:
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
.LBB164_215:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r16, r5, .LBB164_215
.LBB164_216:
	add r1, r1, r5
.LBB164_217:
	addi r1, r1, 2
	jal r0, .LBB164_219
.LBB164_218:
	addi r1, r1, 1
.LBB164_219:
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
	beq r1, r0, .LBB164_227
.LBB164_220:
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
	blt r12, r13, .LBB164_223
.LBB164_221:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1144
.LBB164_222:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB164_222
.LBB164_223:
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
.LBB164_224:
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
	bgtu r7, r13, .LBB164_224
.LBB164_225:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1136
.LBB164_226:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r12, r12, 1
	bne r14, r0, .LBB164_226
	jal r0, .LBB164_230
.LBB164_227:
	blt r18, r13, .LBB164_230
.LBB164_228:
	addi r12, r0, 42
.LBB164_229:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r18, r18, -1
	bne r18, r0, .LBB164_229
.LBB164_230:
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
.LBB164_231:
	add r4, r0, r0
.LBB164_232:
	addi r5, r0, 45
.LBB164_233:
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
	bne r1, r0, .LBB164_233
.LBB164_234:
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
.LBB164_235:
	add r6, r1, r5
	stb r6+3, r4
	addi r5, r5, 1
	bne r19, r5, .LBB164_235
.LBB164_236:
	add r1, r3, r5
	addi r4, r1, 3
	jal r0, .LBB164_176
.LBB164_237:
	add r1, r0, r0
.LBB164_238:
	beq r3, r0, .LBB164_241
.LBB164_239:
	addi r4, r0, 90
.LBB164_240:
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
	bne r3, r0, .LBB164_240
.LBB164_241:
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
.LBB164_242:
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
	bne r19, r0, .LBB164_242
	jal r0, .LBB164_176
.Lfunc_end164:
	.size	eout, .Lfunc_end164-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI164_0,@object
.LJTI164_0:
	.word	.LBB164_2
	.word	.LBB164_29
	.word	.LBB164_15
	.word	.LBB164_24
	.word	.LBB164_8
	.word	.LBB164_36
	.size	.LJTI164_0, 24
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
	beq r3, r0, .LBB165_4
.LBB165_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB165_2:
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
	bgtu r9, r8, .LBB165_2
.LBB165_3:
	addi r3, r7, 1
	jal r0, .LBB165_5
.LBB165_4:
	addi r3, r0, 1
.LBB165_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB165_11
.LBB165_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB165_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB165_7
.LBB165_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB165_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB165_12
.LBB165_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB165_9
.LBB165_11:
	stw sp+128, r0
.LBB165_12:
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
	blt r5, r4, .LBB165_15
.LBB165_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB165_14:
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
	bgtu r8, r4, .LBB165_14
	jal r0, .LBB165_16
.LBB165_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB165_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB165_19
.LBB165_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB165_18:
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
	bne r4, r10, .LBB165_18
.LBB165_19:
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
.Lfunc_end165:
	.size	pli_eout_dec, .Lfunc_end165-pli_eout_dec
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
	beq r3, r0, .LBB166_4
.LBB166_1:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB166_2:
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
	bgtu r7, r6, .LBB166_2
.LBB166_3:
	addi r3, r5, 1
	jal r0, .LBB166_5
.LBB166_4:
	addi r3, r0, 1
.LBB166_5:
	xor r4, r3, r16
	slt r3, r3, r16
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r16, r3
	stw sp+96, r3
	beq r16, r0, .LBB166_11
.LBB166_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB166_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB166_7
.LBB166_8:
	addi r1, sp, 92
	addi r1, r1, 11
	addi r4, r0, 1
.LBB166_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB166_12
.LBB166_10:
	addi r3, r5, -1
	stw sp+96, r3
	bgtu r5, r4, .LBB166_9
.LBB166_11:
	stw sp+92, r0
.LBB166_12:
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
	blt r5, r4, .LBB166_15
.LBB166_13:
	addi r1, sp, 184
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB166_14:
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
	bgtu r8, r4, .LBB166_14
	jal r0, .LBB166_16
.LBB166_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB166_16:
	addi r4, r0, 64
	sltu r4, r17, r4
	sub r4, r0, r4
	xori r5, r17, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r16, r0, .LBB166_19
.LBB166_17:
	addi r4, r9, -1
	addi r5, sp, 28
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB166_18:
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
	bne r4, r10, .LBB166_18
.LBB166_19:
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
.Lfunc_end166:
	.size	pli_eout_pic, .Lfunc_end166-pli_eout_pic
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
	blt r5, r4, .LBB167_3
.LBB167_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB167_2:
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
	bgtu r8, r4, .LBB167_2
	jal r0, .LBB167_4
.LBB167_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB167_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB167_7
.LBB167_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB167_6:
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
	bne r4, r10, .LBB167_6
.LBB167_7:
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
.Lfunc_end167:
	.size	pli_eout_flt, .Lfunc_end167-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI168_0,@object
.LCPI168_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI168_0, 8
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
	lui r1, %hi(.LCPI168_0)
	addi r1, r1, %lo(.LCPI168_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB168_2
.LBB168_1:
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
.LBB168_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.172)
	addi r5, r5, %lo(.L.str.172)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB168_4
.LBB168_3:
	addi r3, r3, 1
.LBB168_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB168_3
.LBB168_5:
	beq r6, r0, .LBB168_8
.LBB168_6:
	beq r6, r4, .LBB168_8
.LBB168_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB168_3
.LBB168_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB168_10
.LBB168_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB168_11
.LBB168_10:
	add r12, r0, r0
.LBB168_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB168_14
.LBB168_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB168_18
.LBB168_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB168_1
.LBB168_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB168_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB168_17
.LBB168_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB168_15
.LBB168_17:
	stw r11+8, r0
.LBB168_18:
	blt r1, r3, .LBB168_22
.LBB168_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB168_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB168_23
.LBB168_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB168_20
.LBB168_22:
	ldw r4, r11+4
	blt r4, r3, .LBB168_26
.LBB168_23:
	addi r1, r11, 11
.LBB168_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB168_1
.LBB168_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB168_24
	jal r0, .LBB168_27
.LBB168_26:
	bne r4, r0, .LBB168_1
.LBB168_27:
	stw r11+0, r0
	jal r0, .LBB168_1
.Lfunc_end168:
	.size	dec_from_dbl, .Lfunc_end168-dec_from_dbl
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
	blt r5, r4, .LBB169_3
.LBB169_1:
	addi r1, sp, 172
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB169_2:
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
	bgtu r8, r4, .LBB169_2
	jal r0, .LBB169_4
.LBB169_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB169_4:
	addi r5, r0, 64
	slt r5, r20, r5
	sub r5, r0, r5
	xori r6, r20, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 16
	blt r15, r4, .LBB169_7
.LBB169_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB169_6:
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
	bne r4, r10, .LBB169_6
.LBB169_7:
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
.Lfunc_end169:
	.size	pli_eout_fltpic, .Lfunc_end169-pli_eout_fltpic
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
	bgeu r3, r4, .LBB170_3
.LBB170_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB170_15
.LBB170_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
	jal r0, .LBB170_15
.LBB170_3:
	addi r3, r0, 3
	bne r1, r3, .LBB170_15
.LBB170_4:
	ldw r16, r13+12
	beq r16, r0, .LBB170_1
.LBB170_5:
	add r3, r16, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r1, r3, .LBB170_1
.LBB170_6:
	addi r4, r0, 87
	addi r5, r0, 57
	addi r6, r0, 65
	addi r7, r0, 88
	addi r8, r0, 97
	addi r9, r0, 120
	add r10, r0, r0
	jal r0, .LBB170_8
.LBB170_7:
	addi r1, r1, -1
	addi r16, r16, 1
	beq r1, r0, .LBB170_14
.LBB170_8:
	ldbu lr, r16+0
	ble lr, r4, .LBB170_12
.LBB170_9:
	add r10, r3, r0
	beq lr, r7, .LBB170_7
.LBB170_10:
	add r10, r3, r0
	beq lr, r8, .LBB170_7
.LBB170_11:
	add r10, r3, r0
	beq lr, r9, .LBB170_7
	jal r0, .LBB170_1
.LBB170_12:
	beq lr, r5, .LBB170_7
.LBB170_13:
	add r10, r3, r0
	beq lr, r6, .LBB170_7
	jal r0, .LBB170_1
.LBB170_14:
	beq r10, r0, .LBB170_1
.LBB170_15:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB170_27
.LBB170_16:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB170_22
.LBB170_17:
	blt r11, r16, .LBB170_22
.LBB170_18:
	addi r3, r0, 48
	add r4, r0, r0
.LBB170_19:
	add r5, r12, r4
	ldbu r5, r5+0
	andi r6, r5, 254
	bne r6, r3, .LBB170_24
.LBB170_20:
	addi r6, r4, 1
	add r4, r1, r4
	stb r4+0, r5
	add r4, r6, r0
	bne r11, r6, .LBB170_19
.LBB170_21:
	add r9, r11, r0
.LBB170_22:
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
.LBB170_23:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB170_24:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.88)
	addi r7, r7, %lo(.L.str.88)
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
	ble r1, r11, .LBB170_23
.LBB170_25:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB170_26:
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
	bgt r1, r11, .LBB170_26
	jal r0, .LBB170_23
.LBB170_27:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.87)
	addi r4, r4, %lo(.L.str.87)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end170:
	.size	pli_eout_char, .Lfunc_end170-pli_eout_char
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
	beq r1, r0, .LBB171_9
.LBB171_1:
	add r14, r1, r0
	blt r11, r16, .LBB171_7
.LBB171_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB171_3:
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
	bne r11, r5, .LBB171_3
.LBB171_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB171_8
.LBB171_5:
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
.LBB171_6:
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
	bne r15, r0, .LBB171_6
	jal r0, .LBB171_8
.LBB171_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB171_8:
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
.LBB171_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.87)
	addi r4, r4, %lo(.L.str.87)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end171:
	.size	pli_eout_bits, .Lfunc_end171-pli_eout_bits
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
	beq r4, r3, .LBB172_7
.LBB172_1:
	beq r5, r0, .LBB172_7
.LBB172_2:
	lui r7, %hi(.L.str.89)
	addi r7, r7, %lo(.L.str.89)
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
	ble r1, r11, .LBB172_5
.LBB172_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB172_4:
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
	bgt r1, r11, .LBB172_4
.LBB172_5:
	add r12, r0, r0
.LBB172_6:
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
.LBB172_7:
	addi r1, r0, 1
	beq r5, r1, .LBB172_14
.LBB172_8:
	ldbu r5, r11+80
	andi r5, r5, 4
	bne r5, r0, .LBB172_14
.LBB172_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB172_5
.LBB172_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI172_0)
	addi r4, r4, %lo(.LJTI172_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB172_11:
	addi r1, r0, 1
	blt r13, r1, .LBB172_5
.LBB172_12:
	addi r14, r0, 32
.LBB172_13:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB172_13
	jal r0, .LBB172_6
.LBB172_14:
	addi r1, r0, 16
	beq r4, r1, .LBB172_31
.LBB172_15:
	addi r1, r0, 12
	beq r4, r1, .LBB172_25
.LBB172_16:
	bne r4, r3, .LBB172_43
.LBB172_17:
	addi r1, r0, 1
	blt r13, r1, .LBB172_5
.LBB172_18:
	addi r16, r0, -2
	addi r12, r0, -1
	add r15, r0, r0
	jal r0, .LBB172_21
.LBB172_19:
	addi r15, r15, -1
.LBB172_20:
	addi r15, r15, 1
	bge r15, r13, .LBB172_5
.LBB172_21:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r16, .LBB172_19
.LBB172_22:
	bne r1, r12, .LBB172_20
.LBB172_23:
	beq r15, r0, .LBB172_46
.LBB172_24:
	lui r7, %hi(.L.str.90)
	addi r7, r7, %lo(.L.str.90)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r5, r14, r0
	add r6, r0, r0
	jal r31, pli_raise
	jal r0, .LBB172_6
.LBB172_25:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r13, r0, -2
	addi r14, r0, -1
	jal r0, .LBB172_28
.LBB172_26:
	addi r12, r12, -1
.LBB172_27:
	ble r12, r0, .LBB172_5
.LBB172_28:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r13, .LBB172_26
.LBB172_29:
	bne r1, r14, .LBB172_27
.LBB172_30:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB172_5
.LBB172_31:
	add r3, r11, r0
	jal r31, in_peek
	addi r12, r0, -1
	beq r1, r12, .LBB172_46
.LBB172_32:
	addi r1, r0, 1
	sgt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xori r13, r1, 1
	ldw r1, r11+144
	beq r1, r0, .LBB172_38
.LBB172_33:
	ldw r1, r11+140
	blt r1, r13, .LBB172_39
.LBB172_34:
	addi r14, r0, -2
.LBB172_35:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r14, .LBB172_38
.LBB172_36:
	bne r1, r12, .LBB172_35
.LBB172_37:
	add r3, r11, r0
	jal r31, end_of_data
.LBB172_38:
	add r1, r0, r0
.LBB172_39:
	addi r3, r13, -1
	bge r1, r3, .LBB172_5
.LBB172_40:
	xor r1, r1, r12
	add r13, r1, r13
	addi r14, r0, -3
.LBB172_41:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r14, .LBB172_5
.LBB172_42:
	add r3, r11, r0
	jal r31, in_next
	addi r13, r13, -1
	add r12, r0, r0
	bne r13, r0, .LBB172_41
	jal r0, .LBB172_6
.LBB172_43:
	lui r7, %hi(.L.str.91)
	addi r7, r7, %lo(.L.str.91)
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
	ble r1, r11, .LBB172_5
.LBB172_44:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB172_45:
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
	bgt r1, r11, .LBB172_45
	jal r0, .LBB172_5
.LBB172_46:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB172_6
.LBB172_47:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB172_5
.LBB172_48:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, pli_put_line
	jal r0, .LBB172_5
.LBB172_49:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB172_5
.LBB172_50:
	addi r1, r0, 0
	slt r1, r13, r1
	sub r1, r0, r1
	xori r3, r13, 1
	and r1, r3, r1
	xor r4, r13, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB172_5
.LBB172_51:
	blt r13, r1, .LBB172_53
.LBB172_52:
	ldw r3, r11+12
	ble r13, r3, .LBB172_54
.LBB172_53:
	add r13, r1, r0
.LBB172_54:
	ldw r1, r11+0
	addi r14, r13, -1
	bge r1, r14, .LBB172_57
.LBB172_55:
	addi r13, r0, 32
.LBB172_56:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB172_56
	jal r0, .LBB172_6
.LBB172_57:
	bltu r1, r13, .LBB172_5
.LBB172_58:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r14, .LBB172_5
.LBB172_59:
	addi r13, r0, 32
.LBB172_60:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	ldw r1, r11+0
	add r12, r0, r0
	blt r1, r14, .LBB172_60
	jal r0, .LBB172_6
.Lfunc_end172:
	.size	pli_fmt_ctl, .Lfunc_end172-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI172_0,@object
.LJTI172_0:
	.word	.LBB172_11
	.word	.LBB172_50
	.word	.LBB172_48
	.word	.LBB172_49
	.word	.LBB172_47
	.word	.LBB172_51
	.size	.LJTI172_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB173_27
.LBB173_1:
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
	blt r1, r12, .LBB173_6
.LBB173_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB173_4
.LBB173_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB173_7
.LBB173_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB173_3
.LBB173_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB173_3
.LBB173_6:
	add r5, r0, r0
.LBB173_7:
	bge r5, r13, .LBB173_13
.LBB173_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB173_26
.LBB173_9:
	ldw r3, r11+28
	beq r3, r12, .LBB173_26
.LBB173_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB173_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB173_23
.LBB173_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB173_11
	jal r0, .LBB173_26
.LBB173_13:
	blt r13, r12, .LBB173_26
.LBB173_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB173_16
.LBB173_15:
	addi r16, r16, 1
	beq r16, r13, .LBB173_26
.LBB173_16:
	ldw r1, r11+24
	blt r1, r12, .LBB173_15
.LBB173_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB173_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB173_20
.LBB173_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB173_18
	jal r0, .LBB173_15
.LBB173_20:
	blt r5, r0, .LBB173_15
.LBB173_21:
	addi r17, r5, -1
.LBB173_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB173_22
	jal r0, .LBB173_15
.LBB173_23:
	blt r5, r0, .LBB173_26
.LBB173_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB173_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB173_25
.LBB173_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB173_27:
	jalr r0, r31, 0
.Lfunc_end173:
	.size	tab, .Lfunc_end173-tab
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
	bne r24, r1, .LBB174_5
.LBB174_1:
	ldw r1, r11+168
	beq r1, r0, .LBB174_19
.LBB174_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.171)
	addi r7, r7, %lo(.L.str.171)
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
	ble r1, r11, .LBB174_185
.LBB174_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB174_4:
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
	bgt r1, r11, .LBB174_4
	jal r0, .LBB174_185
.LBB174_5:
	ldw fp, r4+8
	ldw r15, r4+12
	ldw r18, r4+16
	addi r22, r0, 3
	bne r24, r22, .LBB174_15
.LBB174_6:
	add r3, r15, r0
	jal r31, strlen
	add r14, r1, r0
	addi r1, r0, 1
	blt r14, r1, .LBB174_26
.LBB174_7:
	addi r3, r0, 87
	addi r4, r0, 57
	addi r5, r0, 65
	addi r6, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r10, r0, r0
	add r9, r0, r0
	jal r0, .LBB174_9
.LBB174_8:
	addi r9, r9, 1
	beq r14, r9, .LBB174_25
.LBB174_9:
	add lr, r15, r9
	ldbu lr, lr+0
	ble lr, r3, .LBB174_13
.LBB174_10:
	add r10, r1, r0
	beq lr, r6, .LBB174_8
.LBB174_11:
	add r10, r1, r0
	beq lr, r7, .LBB174_8
.LBB174_12:
	add r10, r1, r0
	beq lr, r8, .LBB174_8
	jal r0, .LBB174_26
.LBB174_13:
	beq lr, r4, .LBB174_8
.LBB174_14:
	add r10, r1, r0
	beq lr, r5, .LBB174_8
	jal r0, .LBB174_26
.LBB174_15:
	ldw r14, r4+4
	addi r26, r0, -1
	bgt r14, r26, .LBB174_35
.LBB174_16:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.177)
	addi r7, r7, %lo(.L.str.177)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB174_180
.LBB174_17:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB174_18:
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
	bgt r1, r11, .LBB174_18
	jal r0, .LBB174_180
.LBB174_19:
	add r3, r11, r0
	jal r31, in_peek
	addi r17, r0, -1
	beq r1, r17, .LBB174_31
.LBB174_20:
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	addi r1, r0, -3
	bleu r14, r1, .LBB174_50
.LBB174_21:
	add r15, r0, r0
.LBB174_22:
	addi r5, r15, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r14, %hi(tokb)
	ldw r1, r14+%lo(tokb)
	blt r5, r4, .LBB174_24
.LBB174_23:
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
	beq r1, r0, .LBB174_54
.LBB174_24:
	add r3, r1, r15
	stb r3+0, r0
	stw r13+0, r1
	stw r12+0, r15
	jal r0, .LBB174_48
.LBB174_25:
	bne r10, r0, .LBB174_34
.LBB174_26:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB174_32
.LBB174_27:
	add r3, r15, r0
	add r4, r14, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB174_180
.LBB174_28:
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
	bgeu r4, r5, .LBB174_175
.LBB174_29:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB174_175
.LBB174_30:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB174_176
.LBB174_31:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB174_185
.LBB174_32:
	addi r3, sp, 68
	add r4, r15, r0
	add r5, r14, r0
	jal r31, pic_parse
	beq r1, r0, .LBB174_180
.LBB174_33:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 68
	add r1, r3, r1
	ldw r14, r1+0
.LBB174_34:
	addi r26, r0, -1
	ble r14, r26, .LBB174_16
.LBB174_35:
	beq r14, r0, .LBB174_49
.LBB174_36:
	addi r17, r0, -2
	lui r20, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r27, r0, 0
	add r16, r0, r0
	add r21, r0, r0
	jal r0, .LBB174_39
.LBB174_37:
	addi r4, r16, 1
	add r3, r3, r16
	stb r3+0, r1
	addi r21, r21, 1
	add r16, r4, r0
.LBB174_38:
	bge r21, r14, .LBB174_43
.LBB174_39:
	add r3, r11, r0
	jal r31, in_next
	beq r1, r17, .LBB174_38
.LBB174_40:
	beq r1, r26, .LBB174_55
.LBB174_41:
	addi r5, r16, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB174_37
.LBB174_42:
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
	bne r3, r0, .LBB174_37
	jal r0, .LBB174_54
.LBB174_43:
	ldw r1, r19+%lo(tokb)
	add r1, r1, r16
	stb r1+0, r0
	lui r28, %hi(ein.vcap)
	ldw r1, r28+%lo(ein.vcap)
	slli r3, r16, 2
	addi r4, r3, 80
	lui r25, %hi(ein.vb)
	bge r1, r4, .LBB174_45
.LBB174_44:
	stw r28+%lo(ein.vcap), r4
	ldw r3, r25+%lo(ein.vb)
	jal r31, realloc
	stw r25+%lo(ein.vb), r1
	beq r1, r0, .LBB174_54
.LBB174_45:
	addi r17, r16, 1
	add r3, r17, r0
	jal r31, malloc
	beq r1, r0, .LBB174_54
.LBB174_46:
	add r14, r1, r0
	ldw r4, r19+%lo(tokb)
	add r3, r1, r0
	add r5, r17, r0
	jal r31, memcpy
	addi r1, sp, 68
	addi r3, r0, 4
	bne r24, r3, .LBB174_59
.LBB174_47:
	ldw r3, r25+%lo(ein.vb)
	add r4, r14, r0
	add r5, r16, r0
	jal r31, memcpy
	stw r12+0, r16
	ldw r1, r25+%lo(ein.vb)
	stw r13+0, r1
	add r3, r14, r0
	jal r31, free
.LBB174_48:
	addi r17, r0, 1
	jal r0, .LBB174_184
.LBB174_49:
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
	jal r0, .LBB174_184
.LBB174_50:
	lui r16, %hi(tokcap)
	lui r17, %hi(tokb)
	addi r18, r0, -2
	addi r19, r0, 0
	add r20, r0, r0
	jal r0, .LBB174_52
.LBB174_51:
	addi r15, r20, 1
	add r1, r1, r20
	stb r1+0, r14
	add r3, r11, r0
	jal r31, in_next
	add r14, r1, r0
	add r20, r15, r0
	bgeu r1, r18, .LBB174_22
.LBB174_52:
	addi r4, r20, 2
	ldw r3, r16+%lo(tokcap)
	ldw r1, r17+%lo(tokb)
	blt r4, r3, .LBB174_51
.LBB174_53:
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
	bne r1, r0, .LBB174_51
.LBB174_54:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.131)
	addi r4, r4, %lo(.L.str.131)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB174_55:
	beq r21, r0, .LBB174_179
.LBB174_56:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.178)
	addi r7, r7, %lo(.L.str.178)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB174_180
.LBB174_57:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB174_58:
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
	bgt r1, r11, .LBB174_58
	jal r0, .LBB174_180
.LBB174_59:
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
	lui r21, %hi(.L.str.133)
	addi r21, r21, %lo(.L.str.133)
	ldw r1, sp+64
	bltu r1, r17, .LBB174_106
.LBB174_60:
	beq r24, r22, .LBB174_65
.LBB174_61:
	addi r1, r0, 5
	bne r24, r1, .LBB174_129
.LBB174_62:
	add r18, r0, r0
	addi r1, r0, 1
	blt r16, r1, .LBB174_75
.LBB174_63:
	add r1, r19, r18
	ldbu r1, r1+0
	bne r1, fp, .LBB174_75
.LBB174_64:
	addi r18, r18, 1
	bne r16, r18, .LBB174_63
	jal r0, .LBB174_181
.LBB174_65:
	add r3, r15, r0
	jal r31, strlen
	add r20, r1, r0
	addi r1, r0, 1
	blt r20, r1, .LBB174_86
.LBB174_66:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB174_69
.LBB174_67:
	add r4, r1, r0
	bne r5, r6, .LBB174_86
.LBB174_68:
	addi r3, r3, 1
	beq r20, r3, .LBB174_83
.LBB174_69:
	add r5, r15, r3
	ldbu r5, r5+0
	addi r6, r0, 87
	ble r5, r6, .LBB174_73
.LBB174_70:
	addi r6, r0, 88
	add r4, r1, r0
	beq r5, r6, .LBB174_68
.LBB174_71:
	addi r6, r0, 97
	add r4, r1, r0
	beq r5, r6, .LBB174_68
.LBB174_72:
	addi r6, r0, 120
	jal r0, .LBB174_67
.LBB174_73:
	addi r6, r0, 57
	beq r5, r6, .LBB174_68
.LBB174_74:
	addi r6, r0, 65
	jal r0, .LBB174_67
.LBB174_75:
	bge r18, r16, .LBB174_88
.LBB174_76:
	add r23, r0, r0
.LBB174_77:
	add r1, r19, r18
	ldbu r3, r1+0
	beq r3, fp, .LBB174_100
.LBB174_78:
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
	blt r3, r0, .LBB174_129
.LBB174_79:
	ldw r1, sp+60
	bge r3, r1, .LBB174_129
.LBB174_80:
	ldw r4, r25+%lo(ein.vb)
	ldw r1, sp+56
	add r1, r23, r1
	add r4, r4, r23
	ldw r5, sp+52
.LBB174_81:
	srl r6, r3, r5
	andi r6, r6, 1
	seq r6, r6, r27
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r26, .LBB174_81
.LBB174_82:
	addi r18, r18, 1
	add r23, r1, r0
	bne r18, r16, .LBB174_77
	jal r0, .LBB174_182
.LBB174_83:
	beq r4, r0, .LBB174_86
.LBB174_84:
	bne r16, r20, .LBB174_129
.LBB174_85:
	add r1, r0, r0
	jal r0, .LBB174_91
.LBB174_86:
	add r3, r15, r0
	add r4, r20, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB174_98
.LBB174_87:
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
	beq r1, r0, .LBB174_129
	jal r0, .LBB174_201
.LBB174_88:
	add r1, r0, r0
	jal r0, .LBB174_101
.LBB174_89:
	addi r3, r4, -91
	andi r3, r3, 255
	addi r4, r0, 230
	bltu r3, r4, .LBB174_129
.LBB174_90:
	addi r1, r1, 1
	beq r16, r1, .LBB174_105
.LBB174_91:
	add r3, r15, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB174_129
.LBB174_92:
	andi r5, r3, 223
	addi r4, r0, 88
	beq r5, r4, .LBB174_90
.LBB174_93:
	add r4, r19, r1
	ldbu r4, r4+0
	beq r4, fp, .LBB174_90
.LBB174_94:
	addi r6, r0, 65
	beq r5, r6, .LBB174_89
.LBB174_95:
	addi r5, r0, 57
	bne r3, r5, .LBB174_90
.LBB174_96:
	andi r3, r4, 254
	addi r5, r0, 56
	beq r3, r5, .LBB174_90
.LBB174_97:
	andi r3, r4, 248
	addi r4, r0, 48
	beq r3, r4, .LBB174_90
	jal r0, .LBB174_129
.LBB174_98:
	ldw r1, sp+40
	bne r16, r1, .LBB174_129
.LBB174_99:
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
	beq r1, r0, .LBB174_129
	jal r0, .LBB174_204
.LBB174_100:
	add r1, r23, r0
.LBB174_101:
	bge r18, r16, .LBB174_104
.LBB174_102:
	add r3, r19, r18
	ldbu r3, r3+0
	bne r3, fp, .LBB174_104
.LBB174_103:
	addi r18, r18, 1
	bne r16, r18, .LBB174_102
	jal r0, .LBB174_182
.LBB174_104:
	bne r18, r16, .LBB174_129
	jal r0, .LBB174_182
.LBB174_105:
	add r1, r15, r16
	ldbu r1, r1+0
	bne r1, r0, .LBB174_129
	jal r0, .LBB174_215
.LBB174_106:
	ldw r1, r28+%lo(ein.vcap)
	slli r3, r16, 1
	addi r4, r3, 300
	ldw r3, r25+%lo(ein.vb)
	bge r1, r4, .LBB174_108
.LBB174_107:
	stw r28+%lo(ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r25+%lo(ein.vb), r1
.LBB174_108:
	ldw r1, sp+48
	blt r16, r1, .LBB174_112
.LBB174_109:
	add r4, r0, r0
.LBB174_110:
	add r1, r19, r4
	ldbu r1, r1+0
	bne r1, fp, .LBB174_113
.LBB174_111:
	addi r4, r4, 1
	bne r16, r4, .LBB174_110
	jal r0, .LBB174_177
.LBB174_112:
	add r4, r0, r0
.LBB174_113:
	beq r4, r16, .LBB174_177
.LBB174_114:
	add r1, r19, r4
	ldbu r1, r1+0
	ldw r5, sp+44
	beq r1, r5, .LBB174_116
.LBB174_115:
	addi r5, r0, 43
	bne r1, r5, .LBB174_117
.LBB174_116:
	ldw r5, sp+44
	sne r5, r1, r5
	addi r4, r4, 1
	blt r4, r16, .LBB174_118
	jal r0, .LBB174_129
.LBB174_117:
	ldw r5, sp+48
	bge r4, r16, .LBB174_129
.LBB174_118:
	add r1, r0, r0
	add r6, r0, r0
	add r9, r0, r0
	jal r0, .LBB174_121
.LBB174_119:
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
.LBB174_120:
	addi r4, r4, 1
	beq r16, r4, .LBB174_128
.LBB174_121:
	add r7, r19, r4
	ldbu r10, r7+0
	andi r7, r10, 254
	addi r8, r0, 56
	beq r7, r8, .LBB174_125
.LBB174_122:
	andi lr, r10, 248
	addi r7, r0, 48
	beq lr, r7, .LBB174_125
.LBB174_123:
	bne r6, r0, .LBB174_149
.LBB174_124:
	addi lr, r0, 46
	beq r10, lr, .LBB174_126
	jal r0, .LBB174_149
.LBB174_125:
	addi r7, r0, 46
	bne r10, r7, .LBB174_127
.LBB174_126:
	addi r6, r0, 1
	addi r7, r0, 59
	bgt r1, r7, .LBB174_120
	jal r0, .LBB174_119
.LBB174_127:
	addi r9, r9, 1
	sne r6, r6, r27
	addi r7, r0, 59
	bgt r1, r7, .LBB174_120
	jal r0, .LBB174_119
.LBB174_128:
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
	bne r9, r0, .LBB174_187
.LBB174_129:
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
	beq r24, r1, .LBB174_132
.LBB174_130:
	addi r1, r0, 5
	bne r24, r1, .LBB174_133
.LBB174_131:
	addi r5, r0, 610
	jal r0, .LBB174_147
.LBB174_132:
	addi r5, r0, 607
	jal r0, .LBB174_147
.LBB174_133:
	addi r1, r0, 3
	bne r24, r1, .LBB174_143
.LBB174_134:
	add r3, r15, r0
	jal r31, strlen
	addi r3, r0, 1
	blt r1, r3, .LBB174_146
.LBB174_135:
	add r4, r15, r0
	add r5, r0, r0
	jal r0, .LBB174_137
.LBB174_136:
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB174_144
.LBB174_137:
	ldbu r6, r4+0
	addi r7, r0, 87
	ble r6, r7, .LBB174_141
.LBB174_138:
	addi r7, r0, 88
	add r5, r3, r0
	beq r6, r7, .LBB174_136
.LBB174_139:
	addi r7, r0, 97
	add r5, r3, r0
	beq r6, r7, .LBB174_136
.LBB174_140:
	addi r7, r0, 120
	add r5, r3, r0
	beq r6, r7, .LBB174_136
	jal r0, .LBB174_146
.LBB174_141:
	addi r7, r0, 57
	beq r6, r7, .LBB174_136
.LBB174_142:
	addi r7, r0, 65
	add r5, r3, r0
	beq r6, r7, .LBB174_136
	jal r0, .LBB174_146
.LBB174_143:
	addi r5, r0, 604
	jal r0, .LBB174_147
.LBB174_144:
	beq r5, r0, .LBB174_146
.LBB174_145:
	addi r5, r0, 625
	jal r0, .LBB174_147
.LBB174_146:
	addi r5, r0, 622
.LBB174_147:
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
	beq r1, r0, .LBB174_186
.LBB174_148:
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
	bgeu r1, r17, .LBB174_60
	jal r0, .LBB174_106
.LBB174_149:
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
	beq r9, r0, .LBB174_129
.LBB174_150:
	addi r9, r0, 2
	bne r24, r9, .LBB174_155
.LBB174_151:
	beq r10, fp, .LBB174_155
.LBB174_152:
	addi r9, r0, 69
	beq r10, r9, .LBB174_154
.LBB174_153:
	addi r9, r0, 101
	bne r10, r9, .LBB174_160
.LBB174_154:
	addi r4, r4, 1
	add r9, r0, r0
	jal r0, .LBB174_161
.LBB174_155:
	add r20, r0, r0
.LBB174_156:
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
	bge r4, r16, .LBB174_159
.LBB174_157:
	add r7, r19, r4
	ldbu r7, r7+0
	bne r7, fp, .LBB174_159
.LBB174_158:
	addi r4, r4, 1
	bne r16, r4, .LBB174_157
	jal r0, .LBB174_188
.LBB174_159:
	bne r4, r16, .LBB174_129
	jal r0, .LBB174_188
.LBB174_160:
	addi r9, r0, 1
.LBB174_161:
	bge r4, r16, .LBB174_165
.LBB174_162:
	add r10, r19, r4
	ldbu r10, r10+0
	ldw lr, sp+44
	beq r10, lr, .LBB174_164
.LBB174_163:
	addi lr, r0, 43
	bne r10, lr, .LBB174_165
.LBB174_164:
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
	jal r0, .LBB174_166
.LBB174_165:
	add r20, r0, r0
	bne r9, r0, .LBB174_129
.LBB174_166:
	bge r4, r16, .LBB174_172
.LBB174_167:
	add r9, r20, r16
	sub r9, r9, r4
.LBB174_168:
	add r10, r19, r4
	ldbu r10, r10+0
	andi lr, r10, 248
	sne lr, lr, r7
	andi r18, r10, 254
	sne r18, r18, r8
	and lr, r18, lr
	bne lr, r0, .LBB174_172
.LBB174_169:
	addi lr, r0, 11
	bgtu r20, lr, .LBB174_172
.LBB174_170:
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
	bne r16, r4, .LBB174_168
.LBB174_171:
	add r20, r9, r0
	add r4, r16, r0
	jal r0, .LBB174_173
.LBB174_172:
	beq r20, r0, .LBB174_129
.LBB174_173:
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
	beq r10, r8, .LBB174_156
.LBB174_174:
	andi r8, r9, 248
	bne r8, r7, .LBB174_129
	jal r0, .LBB174_156
.LBB174_175:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB174_176:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r14, r1, r3
	addi r26, r0, -1
	bgt r14, r26, .LBB174_35
	jal r0, .LBB174_16
.LBB174_177:
	lui r4, %hi(.L.str.173)
	addi r4, r4, %lo(.L.str.173)
	jal r31, strcpy
.LBB174_178:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r12+0, r1
	add r3, r14, r0
	jal r31, free
	addi r17, r0, 3
	jal r0, .LBB174_184
.LBB174_179:
	add r3, r11, r0
	jal r31, end_of_data
.LBB174_180:
	addi r17, r0, -1
	jal r0, .LBB174_185
.LBB174_181:
	add r1, r0, r0
.LBB174_182:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	stw r12+0, r1
.LBB174_183:
	add r3, r14, r0
	jal r31, free
.LBB174_184:
	ldw r1, r11+164
	addi r1, r1, 1
	stw r11+164, r1
.LBB174_185:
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
.LBB174_186:
	add r3, r14, r0
	jal r31, free
	jal r0, .LBB174_180
.LBB174_187:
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
.LBB174_188:
	add r4, r0, r0
	bne r5, r0, .LBB174_190
.LBB174_189:
	ldw r4, sp+44
	stb r3+0, r4
	addi r4, r0, 1
.LBB174_190:
	addi r5, r0, 1
	ldw r9, sp+36
	blt r9, r5, .LBB174_198
.LBB174_191:
	bne r6, r0, .LBB174_198
.LBB174_192:
	sub r6, r1, r9
	blt r6, r5, .LBB174_202
.LBB174_193:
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
	jal r0, .LBB174_196
.LBB174_194:
	addi r7, r4, 1
	add r4, r3, r4
	stb r4+0, r6
.LBB174_195:
	ldbu r8, r5+0
	addi r4, r7, 1
	add r7, r3, r7
	stb r7+0, r8
	addi r1, r1, -1
	addi r5, r5, 1
	beq r1, r0, .LBB174_212
.LBB174_196:
	beq r9, r1, .LBB174_194
.LBB174_197:
	add r7, r4, r0
	jal r0, .LBB174_195
.LBB174_198:
	blt r1, r5, .LBB174_212
.LBB174_199:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1152
.LBB174_200:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB174_200
	jal r0, .LBB174_212
.LBB174_201:
	ldw r3, r25+%lo(ein.vb)
	stw r13+0, r3
	jal r31, strlen
	add r16, r1, r0
	jal r0, .LBB174_230
.LBB174_202:
	add r7, r3, r4
	addi r8, r0, 46
	stb r7+0, r8
	addi r7, r4, 1
	ble r6, r26, .LBB174_206
.LBB174_203:
	add r4, r7, r0
	jal r0, .LBB174_209
.LBB174_204:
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
	ble r3, r26, .LBB174_216
.LBB174_205:
	add r16, r0, r0
	jal r0, .LBB174_217
.LBB174_206:
	sub r6, r0, r6
	sgt r8, r6, r5
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r4, r4, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB174_207:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB174_207
.LBB174_208:
	addi r4, r4, 1
.LBB174_209:
	blt r1, r5, .LBB174_212
.LBB174_210:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r5, r6, 1152
.LBB174_211:
	add r6, r4, r0
	ldbu r7, r5+0
	addi r4, r4, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r5, r5, 1
	bne r1, r0, .LBB174_211
.LBB174_212:
	beq r20, r0, .LBB174_214
.LBB174_213:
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
.LBB174_214:
	add r1, r3, r4
	stb r1+0, r0
	jal r0, .LBB174_178
.LBB174_215:
	ldw r3, r25+%lo(ein.vb)
	add r4, r19, r0
	add r5, r16, r0
	jal r31, memcpy
	ldw r1, r25+%lo(ein.vb)
	stw r13+0, r1
	addi r17, r0, 1
	jal r0, .LBB174_231
.LBB174_216:
	ldw r3, sp+44
	stb r1+0, r3
	addi r16, r0, 1
.LBB174_217:
	ldw r5, sp+32
	addi r3, r5, 1032
	addi r4, sp, 68
	add r3, r4, r3
	ldw r3, r3+0
	addi r5, r5, 1028
	add r4, r4, r5
	ldw r4, r4+0
	addi r5, r0, 46
	ble r3, r4, .LBB174_220
.LBB174_218:
	add r6, r1, r16
	stb r6+0, r5
	addi r7, r16, 1
	add r6, r7, r3
	sub r16, r6, r4
	sub r6, r3, r4
	add r7, r1, r7
	addi r8, r0, 48
.LBB174_219:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB174_219
.LBB174_220:
	addi r6, r0, 1
	blt r4, r6, .LBB174_226
.LBB174_221:
	addi r8, sp, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r8, r8, 2047
	addi r7, r8, 1152
	jal r0, .LBB174_224
.LBB174_222:
	addi r8, r16, 1
	add r9, r1, r16
	stb r9+0, r5
.LBB174_223:
	ldbu r9, r7+0
	addi r16, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r7, r7, 1
	beq r4, r0, .LBB174_226
.LBB174_224:
	beq r3, r4, .LBB174_222
.LBB174_225:
	add r8, r16, r0
	jal r0, .LBB174_223
.LBB174_226:
	bgt r3, r26, .LBB174_229
.LBB174_227:
	addi r4, r0, 48
.LBB174_228:
	add r5, r16, r0
	addi r16, r16, 1
	add r5, r1, r5
	stb r5+0, r4
	addi r5, r3, 1
	sltu r7, r5, r3
	add r3, r5, r0
	bne r7, r6, .LBB174_228
.LBB174_229:
	add r3, r1, r16
	stb r3+0, r0
	stw r13+0, r1
.LBB174_230:
	add r17, r22, r0
.LBB174_231:
	stw r12+0, r16
	jal r0, .LBB174_183
.Lfunc_end174:
	.size	pli_ein, .Lfunc_end174-pli_ein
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
	beq r1, r0, .LBB175_4
.LBB175_1:
	stw sp+36, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 168
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+32, r1
	addi r14, r0, 618
.LBB175_2:
	ldw r4, sp+36
	ldw r5, sp+32
	addi r3, sp, 168
	addi r6, sp, 136
	addi r7, sp, 132
	jal r31, pic_valid
	bne r1, r0, .LBB175_7
.LBB175_3:
	addi r3, sp, 36
	addi r4, sp, 32
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB175_2
	jal r0, .LBB175_17
.LBB175_4:
	lui r7, %hi(.L.str.92)
	addi r7, r7, %lo(.L.str.92)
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
	ble r1, r11, .LBB175_17
.LBB175_5:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB175_6:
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
	bgt r1, r11, .LBB175_6
	jal r0, .LBB175_17
.LBB175_7:
	addi r3, sp, 40
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 168
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB175_10
.LBB175_8:
	addi r4, sp, 40
	addi r4, r4, 12
	addi r5, sp, 136
	addi r5, r5, -1
.LBB175_9:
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
	bgtu r6, r1, .LBB175_9
.LBB175_10:
	addi r3, r15, 1032
	addi r4, sp, 168
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+48, r3
	ldw r3, sp+132
	srli r3, r3, 31
	stw sp+40, r3
	ldw r3, sp+44
	blt r3, r1, .LBB175_14
.LBB175_11:
	addi r4, sp, 40
	addi r4, r4, 11
.LBB175_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB175_16
.LBB175_13:
	addi r3, r5, -1
	stw sp+44, r3
	bgtu r5, r1, .LBB175_12
	jal r0, .LBB175_15
.LBB175_14:
	bne r3, r0, .LBB175_16
.LBB175_15:
	stw sp+40, r0
.LBB175_16:
	addi r5, sp, 40
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB175_17:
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
.Lfunc_end175:
	.size	pli_pic_value, .Lfunc_end175-pli_pic_value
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
.LBB176_1:
	add r10, r15, r9
	stw r10+0, r0
	addi r9, r9, 4
	bne r9, r1, .LBB176_1
.LBB176_2:
	addi r10, r0, 1
	blt r5, r10, .LBB176_98
.LBB176_3:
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
	lui r1, %hi(.LJTI176_1)
	addi r1, r1, %lo(.LJTI176_1)
	stw sp+32, r1
	addi r1, r0, 66
	stw sp+36, r1
	addi r26, r0, 24
	add r28, r0, r0
	add r27, r0, r0
	add r16, r0, r0
	jal r0, .LBB176_7
.LBB176_4:
	addi r16, r16, 1
.LBB176_5:
	ldw r1, fp+132
	ldw lr, r11+0
	add r28, lr, r1
	stw r11+0, r28
.LBB176_6:
	bge r16, r5, .LBB176_81
.LBB176_7:
	add lr, r4, r16
	ldbu r1, lr+0
	ori  r1, r1, 32
	beq r1, r18, .LBB176_65
.LBB176_8:
	ldw r1, r6+0
	bgt r1, r19, .LBB176_98
.LBB176_9:
	addi r17, r1, 1
	stw r6+0, r17
	mul r1, r1, r9
	add fp, r3, r1
	stw fp+132, r0
	ldbu r21, lr+0
	addi lr, r21, -60
	bgtu lr, r22, .LBB176_36
.LBB176_10:
	add r1, r0, r0
	slli lr, lr, 2
	lui r17, %hi(.LJTI176_0)
	addi r17, r17, %lo(.LJTI176_0)
	add lr, r17, lr
	ldw r25, lr+0
	add r17, r10, r0
	add r20, r24, r0
	add lr, r13, r0
	jalr r0, r25, 0
.LBB176_11:
	addi r16, r16, 1
	addi r1, r0, 60
	stb fp+0, r1
	bge r16, r5, .LBB176_5
.LBB176_12:
	addi r21, fp, 1
.LBB176_13:
	add lr, r4, r16
	ldbu lr, lr+0
	beq lr, r1, .LBB176_15
.LBB176_14:
	bne lr, r22, .LBB176_21
	jal r0, .LBB176_4
.LBB176_15:
	addi r17, r16, 1
	bge r17, r5, .LBB176_21
.LBB176_16:
	add r17, r4, r17
	ldbu r20, r17+0
	bne r20, r1, .LBB176_18
.LBB176_17:
	ldw lr, fp+132
	addi r17, lr, 1
	stw fp+132, r17
	add lr, r21, lr
	stb lr+0, r1
	jal r0, .LBB176_20
.LBB176_18:
	ldbu r17, r17+0
	bne r17, r22, .LBB176_21
.LBB176_19:
	ldw lr, fp+132
	addi r17, lr, 1
	stw fp+132, r17
	add lr, r21, lr
	stb lr+0, r22
.LBB176_20:
	addi r16, r16, 2
	blt r16, r5, .LBB176_13
	jal r0, .LBB176_5
.LBB176_21:
	ldw r17, fp+132
	addi r20, r0, 126
	bgt r17, r20, .LBB176_98
.LBB176_22:
	addi r16, r16, 1
	addi r20, r17, 1
	stw fp+132, r20
	add r17, r21, r17
	stb r17+0, lr
	blt r16, r5, .LBB176_13
	jal r0, .LBB176_5
.LBB176_23:
	addi r20, r0, 68
	add r17, r0, r0
.LBB176_24:
	addi r1, r16, 1
	bge r1, r5, .LBB176_98
.LBB176_25:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r21, r1, -98
	bgtu r21, r26, .LBB176_39
.LBB176_26:
	ldw lr, sp+36
	beq r21, r0, .LBB176_40
.LBB176_27:
	addi lr, r0, 16
	bne r21, lr, .LBB176_38
.LBB176_28:
	addi lr, r0, 82
	jal r0, .LBB176_40
.LBB176_29:
	addi lr, r0, 84
	jal r0, .LBB176_44
.LBB176_30:
	addi lr, r0, 73
	jal r0, .LBB176_44
.LBB176_31:
	addi lr, r0, 66
	jal r0, .LBB176_44
.LBB176_32:
	addi lr, r0, 89
	jal r0, .LBB176_44
.LBB176_33:
	addi lr, r0, 83
	jal r0, .LBB176_44
.LBB176_34:
	addi lr, r0, 82
	jal r0, .LBB176_44
.LBB176_35:
	addi lr, r0, 86
	jal r0, .LBB176_44
.LBB176_36:
	addi r1, r21, -67
	andi r1, r1, 255
	bgtu r1, r10, .LBB176_42
.LBB176_37:
	seq r17, r21, r24
	add r20, r21, r0
	addi r1, r16, 1
	blt r1, r5, .LBB176_25
	jal r0, .LBB176_98
.LBB176_38:
	addi lr, r0, 1
	sll lr, lr, r21
	lui r21, 6496
	addi r21, r21, 158
	and lr, lr, r21
	bne lr, r0, .LBB176_98
.LBB176_39:
	add lr, r1, r0
.LBB176_40:
	sub r1, r0, r17
	andi r1, r1, 16
	addi r1, r1, 66
	bne lr, r1, .LBB176_98
.LBB176_41:
	stb fp+0, r20
	addi r28, r28, 2
	stw r11+0, r28
	addi r1, r0, 1
	stw r14+0, r1
	addi r16, r16, 2
	jal r0, .LBB176_6
.LBB176_42:
	addi r1, r21, -36
	bgtu r1, r23, .LBB176_98
.LBB176_43:
	slli r1, r1, 2
	ldw lr, sp+32
	add r1, lr, r1
	ldw r17, r1+0
	add lr, r21, r0
	add r1, r0, r0
	jalr r0, r17, 0
.LBB176_44:
	stb fp+0, lr
	addi r16, r16, 1
	addi r1, r0, 86
	bne lr, r1, .LBB176_47
.LBB176_45:
	bne r27, r0, .LBB176_98
.LBB176_46:
	addi r27, r0, 1
	jal r0, .LBB176_6
.LBB176_47:
	addi r28, r28, 1
	stw r11+0, r28
	addi r1, lr, -36
	bgtu r1, r23, .LBB176_6
.LBB176_48:
	slli fp, r1, 2
	lui r17, %hi(.LJTI176_2)
	addi r17, r17, %lo(.LJTI176_2)
	add r17, r17, fp
	ldw r17, r17+0
	jalr r0, r17, 0
.LBB176_49:
	addi r17, r0, 1
	stw r14+0, r17
	addi r17, lr, -40
	addi r20, r0, 43
	bgtu r17, r20, .LBB176_6
.LBB176_50:
	slli r17, r17, 2
	lui r20, %hi(.LJTI176_3)
	addi r20, r20, %lo(.LJTI176_3)
	add r17, r20, r17
	ldw r17, r17+0
	jalr r0, r17, 0
.LBB176_51:
	addi r17, r0, 1
	stw r12+0, r17
	addi r20, lr, -57
	addi r21, r0, 27
	bgtu r20, r21, .LBB176_6
.LBB176_52:
	sll r21, r17, r20
	lui r25, 40976
	and r25, r21, r25
	bne r25, r0, .LBB176_55
.LBB176_53:
	andi r21, r21, 33
	bne r21, r0, .LBB176_60
.LBB176_54:
	addi r21, r0, 26
	beq r20, r21, .LBB176_57
	jal r0, .LBB176_6
.LBB176_55:
	stw r14+0, r17
	addi r20, lr, -73
	addi r21, r0, 11
	bgtu r20, r21, .LBB176_6
.LBB176_56:
	slli r20, r20, 2
	lui r21, %hi(.LJTI176_4)
	addi r21, r21, %lo(.LJTI176_4)
	add r20, r21, r20
	ldw r20, r20+0
	jalr r0, r20, 0
.LBB176_57:
	stw r14+0, r17
.LBB176_58:
	slli r17, lr, 2
	add r17, r15, r17
	ldw r17, r17+0
	bne r17, r0, .LBB176_60
	jal r0, .LBB176_62
.LBB176_59:
	addi r17, r0, 1
	ldw r20, sp+28
	stw r20+0, r17
.LBB176_60:
	ldw r17, r8+0
	addi r17, r17, 1
	stw r8+0, r17
	beq r27, r0, .LBB176_62
.LBB176_61:
	ldw r17, r7+0
	addi r17, r17, 1
	stw r7+0, r17
.LBB176_62:
	addi r17, r0, 47
	bgtu r1, r17, .LBB176_6
.LBB176_63:
	lui r1, %hi(.LJTI176_5)
	addi r1, r1, %lo(.LJTI176_5)
	add r1, r1, fp
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB176_64:
	slli r1, lr, 2
	add r1, r15, r1
	addi lr, r0, 1
	stw r1+0, lr
	jal r0, .LBB176_6
.LBB176_65:
	addi r1, r16, 1
	bge r1, r5, .LBB176_98
.LBB176_66:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r10, r0, 40
	bne r1, r10, .LBB176_98
.LBB176_67:
	addi r1, r16, 2
	addi lr, r0, 1
	bge r1, r5, .LBB176_71
.LBB176_68:
	add r10, r4, r1
	ldbu r10, r10+0
	addi r11, r0, 45
	beq r10, r11, .LBB176_70
.LBB176_69:
	addi r12, r0, 43
	bne r10, r12, .LBB176_71
.LBB176_70:
	sne lr, r10, r11
	addi r1, r16, 3
.LBB176_71:
	ble r5, r1, .LBB176_98
.LBB176_72:
	sub r5, r5, r1
	add r11, r4, r1
	addi r12, r0, 56
	addi r13, r0, 48
	addi r14, r0, 10
	addi r15, r0, 999
	add r10, r0, r0
	add r4, r0, r0
.LBB176_73:
	add r1, r11, r10
	ldbu r1, r1+0
	andi r16, r1, 254
	beq r16, r12, .LBB176_75
.LBB176_74:
	andi r16, r1, 248
	bne r16, r13, .LBB176_77
.LBB176_75:
	slli r1, r1, 24
	srai r1, r1, 24
	mul r4, r4, r14
	add r1, r4, r1
	addi r4, r1, -48
	bgt r4, r15, .LBB176_98
.LBB176_76:
	addi r10, r10, 1
	add r1, r0, r0
	bne r5, r10, .LBB176_73
	jal r0, .LBB176_99
.LBB176_77:
	beq r10, r0, .LBB176_98
.LBB176_78:
	addi r11, r0, 41
	bne r1, r11, .LBB176_98
.LBB176_79:
	addi r5, r5, -1
	add r1, r0, r0
	bne r5, r10, .LBB176_99
.LBB176_80:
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
.LBB176_81:
	ldw r1, r8+0
	addi r1, r1, -16
	addi r4, r0, -15
	bltu r1, r4, .LBB176_98
.LBB176_82:
	ldw r1, r7+0
	ldw r4, sp+24
	ldw r4, r4+0
	sub r1, r1, r4
	stw r7+0, r1
	addi r1, r1, -128
	addi r4, r0, -256
	bltu r1, r4, .LBB176_98
.LBB176_83:
	ldw r4, r6+0
	addi r1, r0, 1
	blt r4, r1, .LBB176_89
.LBB176_84:
	addi r5, r0, 41
	add r7, r3, r0
	add r8, r4, r0
	add r6, r0, r0
.LBB176_85:
	ldbu r10, r7+0
	seq r10, r10, r5
	add r6, r6, r10
	addi r8, r8, -1
	addi r7, r7, 136
	bne r8, r0, .LBB176_85
.LBB176_86:
	bgtu r6, r1, .LBB176_98
.LBB176_87:
	ldw r7, sp+200
	bne r6, r1, .LBB176_90
.LBB176_88:
	mul r6, r4, r9
	add r6, r3, r6
	ldbu r6, r6+-136
	seq r5, r6, r5
	jal r0, .LBB176_91
.LBB176_89:
	ldw r1, sp+200
	addi r3, r0, 0
	seq r1, r1, r3
	jal r0, .LBB176_99
.LBB176_90:
	add r5, r0, r0
.LBB176_91:
	bne r7, r5, .LBB176_98
.LBB176_92:
	addi r5, r0, 73
	addi r7, r0, 84
	addi r8, r0, 82
	add r9, r3, r0
	add r10, r4, r0
	add r6, r0, r0
	jal r0, .LBB176_94
.LBB176_93:
	add r6, r6, lr
	addi r10, r10, -1
	addi r9, r9, 136
	beq r10, r0, .LBB176_97
.LBB176_94:
	ldbu r11, r9+0
	add lr, r1, r0
	beq r11, r5, .LBB176_93
.LBB176_95:
	add lr, r1, r0
	beq r11, r7, .LBB176_93
.LBB176_96:
	seq lr, r11, r8
	jal r0, .LBB176_93
.LBB176_97:
	addi r5, r0, 1
	bleu r6, r5, .LBB176_100
.LBB176_98:
	add r1, r0, r0
.LBB176_99:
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
.LBB176_100:
	bne r6, r5, .LBB176_105
.LBB176_101:
	addi r6, r0, 43
	lui r7, %hi(.LJTI176_6)
	addi r7, r7, %lo(.LJTI176_6)
	jal r0, .LBB176_103
.LBB176_102:
	addi r4, r4, -1
	addi r3, r3, 136
	beq r4, r0, .LBB176_105
.LBB176_103:
	ldbu r1, r3+0
	addi r1, r1, -40
	bgtu r1, r6, .LBB176_102
.LBB176_104:
	slli r1, r1, 2
	add r1, r7, r1
	ldw r8, r1+0
	add r1, r0, r0
	jalr r0, r8, 0
.LBB176_105:
	add r1, r5, r0
	jal r0, .LBB176_99
.Lfunc_end176:
	.size	pic_parse, .Lfunc_end176-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI176_0,@object
.LJTI176_0:
	.word	.LBB176_11
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_31
	.word	.LBB176_24
	.word	.LBB176_23
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_30
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_34
	.word	.LBB176_33
	.word	.LBB176_29
	.word	.LBB176_36
	.word	.LBB176_35
	.word	.LBB176_36
	.word	.LBB176_36
	.word	.LBB176_32
	.word	.LBB176_44
	.size	.LJTI176_0, 252
	.type	.LJTI176_1,@object
.LJTI176_1:
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_44
	.word	.LBB176_44
	.size	.LJTI176_1, 220
	.type	.LJTI176_2,@object
.LJTI176_2:
	.word	.LBB176_58
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_49
	.word	.LBB176_6
	.word	.LBB176_59
	.word	.LBB176_49
	.word	.LBB176_6
	.word	.LBB176_49
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_51
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_51
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_51
	.word	.LBB176_49
	.word	.LBB176_51
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_60
	.size	.LJTI176_2, 220
	.type	.LJTI176_3,@object
.LJTI176_3:
	.word	.LBB176_58
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_58
	.word	.LBB176_6
	.word	.LBB176_58
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_58
	.size	.LJTI176_3, 176
	.type	.LJTI176_4,@object
.LJTI176_4:
	.word	.LBB176_60
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_60
	.word	.LBB176_57
	.word	.LBB176_60
	.size	.LJTI176_4, 48
	.type	.LJTI176_5,@object
.LJTI176_5:
	.word	.LBB176_64
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_64
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_64
	.word	.LBB176_6
	.word	.LBB176_64
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_6
	.word	.LBB176_64
	.size	.LJTI176_5, 192
	.type	.LJTI176_6,@object
.LJTI176_6:
	.word	.LBB176_99
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_99
	.word	.LBB176_102
	.word	.LBB176_99
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_99
	.word	.LBB176_99
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_102
	.word	.LBB176_99
	.size	.LJTI176_6, 176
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
	bne r5, r4, .LBB177_55
.LBB177_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB177_55
.LBB177_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r4, r1+0
	addi r12, r0, 1
	lui r17, 6512
	lui r18, %hi(.Lswitch.table.pic_expand)
	addi r18, r18, %lo(.Lswitch.table.pic_expand)
	blt r4, r12, .LBB177_34
.LBB177_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI177_0)
	addi r9, r9, %lo(.LJTI177_0)
	addi r10, r0, 48
	addi lr, r0, 56
	addi r16, r0, 24
	addi r19, r17, 159
	lui r20, %hi(.LJTI177_1)
	addi r20, r20, %lo(.LJTI177_1)
	addi r21, r0, 49
	add r22, r0, r0
	add r23, r0, r0
	add r24, r0, r0
	jal r0, .LBB177_6
.LBB177_4:
	ldw r25, r26+132
	add r22, r25, r22
.LBB177_5:
	addi r24, r24, 1
	ldw r25, r1+0
	bge r24, r25, .LBB177_34
.LBB177_6:
	mul r25, r24, r4
	add r26, r3, r25
	ldbu r25, r26+0
	beq r25, r5, .LBB177_5
.LBB177_7:
	beq r25, r6, .LBB177_4
.LBB177_8:
	addi r26, r25, -67
	andi r26, r26, 255
	bgtu r26, r7, .LBB177_10
.LBB177_9:
	addi r22, r22, 2
	jal r0, .LBB177_5
.LBB177_10:
	addi r26, r25, -36
	bgtu r26, r8, .LBB177_33
.LBB177_11:
	slli r26, r26, 2
	add r26, r9, r26
	ldw r26, r26+0
	jalr r0, r26, 0
.LBB177_12:
	add r26, r24, r0
	add r27, r3, r0
	beq r24, r0, .LBB177_33
.LBB177_13:
	ldbu r28, r27+0
	beq r28, r25, .LBB177_15
.LBB177_14:
	addi r27, r27, 136
	addi r26, r26, -1
	bne r26, r0, .LBB177_13
	jal r0, .LBB177_33
.LBB177_15:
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
	jal r0, .LBB177_33
.LBB177_16:
	add r25, r14, r22
	ldbu r25, r25+0
	addi r26, r25, -98
	andi r26, r26, 255
	bgtu r26, r16, .LBB177_19
.LBB177_17:
	srl r27, r19, r26
	andi r27, r27, 1
	beq r27, r0, .LBB177_19
.LBB177_18:
	add r25, r26, r18
	ldbu r25, r25+0
.LBB177_19:
	andi r26, r25, 254
	beq r26, lr, .LBB177_32
.LBB177_20:
	andi r26, r25, 248
	beq r26, r10, .LBB177_32
.LBB177_21:
	andi r25, r25, 255
	addi r25, r25, -65
	bgtu r25, r6, .LBB177_56
.LBB177_22:
	slli r25, r25, 2
	add r25, r20, r25
	ldw r26, r25+0
	add r25, r10, r0
	jalr r0, r26, 0
.LBB177_23:
	add r25, r21, r0
	jal r0, .LBB177_32
.LBB177_24:
	addi r25, r0, 52
	jal r0, .LBB177_32
.LBB177_25:
	add r25, r8, r0
	jal r0, .LBB177_32
.LBB177_26:
	addi r25, r0, 53
	jal r0, .LBB177_32
.LBB177_27:
	addi r25, r0, 51
	jal r0, .LBB177_32
.LBB177_28:
	add r25, lr, r0
	jal r0, .LBB177_32
.LBB177_29:
	addi r25, r0, 50
	jal r0, .LBB177_32
.LBB177_30:
	addi r25, r0, 55
	jal r0, .LBB177_32
.LBB177_31:
	addi r25, r0, 57
.LBB177_32:
	add r26, r15, r23
	stb r26+0, r25
	addi r23, r23, 1
.LBB177_33:
	addi r22, r22, 1
	jal r0, .LBB177_5
.LBB177_34:
	addi r6, sp, 24
	add r21, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB177_54
.LBB177_35:
	addi r19, r0, 24
	addi r20, r17, 159
	add r1, r0, r0
	add r3, r21, r0
.LBB177_36:
	addi r4, sp, 24
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r19, .LBB177_39
.LBB177_37:
	srl r6, r20, r5
	andi r6, r6, 1
	beq r6, r0, .LBB177_39
.LBB177_38:
	add r4, r5, r18
	ldbu r4, r4+0
.LBB177_39:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r19, .LBB177_42
.LBB177_40:
	srl r7, r20, r6
	andi r7, r7, 1
	beq r7, r0, .LBB177_42
.LBB177_41:
	add r5, r6, r18
	ldbu r5, r5+0
.LBB177_42:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB177_45
.LBB177_43:
	addi r1, r1, 1
	bne r13, r1, .LBB177_36
.LBB177_44:
	add r16, r12, r0
	jal r0, .LBB177_54
.LBB177_45:
	addi r16, r0, -1
	addi r17, sp, 24
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB177_46:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r19, .LBB177_49
.LBB177_47:
	srl r4, r20, r3
	andi r4, r4, 1
	beq r4, r0, .LBB177_49
.LBB177_48:
	add r1, r3, r18
	ldbu r1, r1+0
.LBB177_49:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r19, .LBB177_52
.LBB177_50:
	srl r5, r20, r4
	andi r5, r5, 1
	beq r5, r0, .LBB177_52
.LBB177_51:
	add r3, r4, r18
	ldbu r3, r3+0
.LBB177_52:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB177_57
.LBB177_53:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB177_46
.LBB177_54:
	stw r11+0, r16
.LBB177_55:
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
.LBB177_56:
	add r1, r15, r23
	stb r1+0, r0
.LBB177_57:
	add r12, r0, r0
	jal r0, .LBB177_55
.Lfunc_end177:
	.size	pic_valid, .Lfunc_end177-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI177_0,@object
.LJTI177_0:
	.word	.LBB177_12
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_12
	.word	.LBB177_33
	.word	.LBB177_15
	.word	.LBB177_12
	.word	.LBB177_33
	.word	.LBB177_12
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_15
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_15
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_16
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_16
	.word	.LBB177_12
	.word	.LBB177_16
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_33
	.word	.LBB177_15
	.word	.LBB177_15
	.size	.LJTI177_0, 220
	.type	.LJTI177_1,@object
.LJTI177_1:
	.word	.LBB177_23
	.word	.LBB177_29
	.word	.LBB177_27
	.word	.LBB177_24
	.word	.LBB177_26
	.word	.LBB177_25
	.word	.LBB177_30
	.word	.LBB177_28
	.word	.LBB177_31
	.word	.LBB177_23
	.word	.LBB177_29
	.word	.LBB177_27
	.word	.LBB177_24
	.word	.LBB177_26
	.word	.LBB177_25
	.word	.LBB177_30
	.word	.LBB177_28
	.word	.LBB177_31
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_56
	.word	.LBB177_32
	.word	.LBB177_56
	.word	.LBB177_32
	.size	.LJTI177_1, 244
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
	beq r7, r0, .LBB178_4
.LBB178_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB178_2:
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
	bgtu lr, r10, .LBB178_2
.LBB178_3:
	addi r5, r6, 1
	jal r0, .LBB178_5
.LBB178_4:
	addi r5, r0, 1
.LBB178_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB178_11
.LBB178_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB178_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB178_7
.LBB178_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB178_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB178_12
.LBB178_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB178_9
.LBB178_11:
	stw sp+276, r0
.LBB178_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB178_14
.LBB178_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB178_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end178:
	.size	pli_pic_store, .Lfunc_end178-pli_pic_store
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
	beq r1, r0, .LBB179_5
.LBB179_1:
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
	blt r3, r15, .LBB179_6
.LBB179_2:
	addi r4, r0, 1
.LBB179_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB179_9
.LBB179_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB179_3
	jal r0, .LBB179_8
.LBB179_5:
	add r1, r0, r0
	jal r0, .LBB179_32
.LBB179_6:
	bne r3, r0, .LBB179_10
.LBB179_7:
	add r3, r0, r0
.LBB179_8:
	stw r16+0, r0
	jal r0, .LBB179_10
.LBB179_9:
	add r3, r5, r0
.LBB179_10:
	addi r4, r18, 1028
	addi r5, sp, 64
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 32
	blt r4, r15, .LBB179_15
.LBB179_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB179_13
.LBB179_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB179_15
.LBB179_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB179_12
.LBB179_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB179_12
.LBB179_15:
	addi r1, sp, 32
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB179_20
.LBB179_16:
	ble r3, r4, .LBB179_20
.LBB179_17:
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
	ble r1, r17, .LBB179_20
.LBB179_18:
	lui r20, %hi(on_st)
	addi r21, r0, 52
.LBB179_19:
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
	bgt r1, r17, .LBB179_19
.LBB179_20:
	ldw r1, r16+0
	beq r1, r0, .LBB179_26
.LBB179_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB179_26
.LBB179_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB179_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB179_25
.LBB179_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB179_23
	jal r0, .LBB179_26
.LBB179_25:
	add r15, r3, r0
.LBB179_26:
	addi r3, sp, 64
	addi r4, sp, 32
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB179_31
.LBB179_27:
	bne r1, r0, .LBB179_31
.LBB179_28:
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
	ble r1, r12, .LBB179_31
.LBB179_29:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB179_30:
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
	bgt r1, r12, .LBB179_30
.LBB179_31:
	addi r1, r18, 1036
	addi r3, sp, 64
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB179_32:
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
.Lfunc_end179:
	.size	edit_pic, .Lfunc_end179-edit_pic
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
	blt r1, r5, .LBB180_11
.LBB180_1:
	addi r6, r0, 87
	addi r1, r0, 57
	addi r3, r0, 65
	addi r4, r0, 88
	addi r7, r0, 97
	addi r8, r0, 120
	add r9, r12, r0
	add r10, r13, r0
	add lr, r0, r0
	jal r0, .LBB180_3
.LBB180_2:
	addi r10, r10, -1
	addi r9, r9, 1
	beq r10, r0, .LBB180_9
.LBB180_3:
	ldbu r14, r9+0
	ble r14, r6, .LBB180_7
.LBB180_4:
	add lr, r5, r0
	beq r14, r4, .LBB180_2
.LBB180_5:
	add lr, r5, r0
	beq r14, r7, .LBB180_2
.LBB180_6:
	add lr, r5, r0
	beq r14, r8, .LBB180_2
	jal r0, .LBB180_11
.LBB180_7:
	beq r14, r1, .LBB180_2
.LBB180_8:
	add lr, r5, r0
	beq r14, r3, .LBB180_2
	jal r0, .LBB180_11
.LBB180_9:
	beq lr, r0, .LBB180_11
.LBB180_10:
	addi r5, r0, 32
	addi r6, r0, 230
	addi r7, r0, 56
	addi r8, r0, 48
	add r9, r12, r0
	add r10, r13, r0
	jal r0, .LBB180_18
.LBB180_11:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	blt r1, r0, .LBB180_25
.LBB180_12:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fparse
	beq r1, r0, .LBB180_27
.LBB180_13:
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
	bgeu r4, r5, .LBB180_28
.LBB180_14:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB180_28
.LBB180_15:
	lui r5, %hi(.Lswitch.table.pli_fpic_store)
	addi r5, r5, %lo(.Lswitch.table.pli_fpic_store)
	add r4, r4, r5
	ldbu r4, r4+0
	jal r0, .LBB180_29
.LBB180_16:
	addi lr, lr, -91
	andi lr, lr, 255
	bltu lr, r6, .LBB180_27
.LBB180_17:
	addi r10, r10, -1
	addi r11, r11, 1
	addi r9, r9, 1
	beq r10, r0, .LBB180_30
.LBB180_18:
	ldbu r14, r9+0
	beq r14, r0, .LBB180_27
.LBB180_19:
	andi r15, r14, 223
	beq r15, r4, .LBB180_17
.LBB180_20:
	ldbu lr, r11+0
	beq lr, r5, .LBB180_17
.LBB180_21:
	beq r15, r3, .LBB180_16
.LBB180_22:
	bne r14, r1, .LBB180_17
.LBB180_23:
	andi r14, lr, 254
	beq r14, r7, .LBB180_17
.LBB180_24:
	andi lr, lr, 248
	beq lr, r8, .LBB180_17
	jal r0, .LBB180_27
.LBB180_25:
	addi r3, sp, 56
	add r4, r12, r0
	add r5, r13, r0
	jal r31, pic_parse
	beq r1, r0, .LBB180_27
.LBB180_26:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 24
	addi r7, sp, 20
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB180_31
.LBB180_27:
	add r1, r0, r0
	jal r0, .LBB180_31
.LBB180_28:
	addi r4, r0, 69
	seq r4, r3, r4
.LBB180_29:
	add r1, r4, r1
	lui r4, %hi(fpe+17420)
	ldw r4, r4+%lo(fpe+17420)
	add r5, r1, r4
	addi r6, sp, 56
	add r4, r11, r0
	jal r31, pic_fvalid
	jal r0, .LBB180_31
.LBB180_30:
	add r1, r12, r13
	ldbu r1, r1+0
	addi r3, r0, 0
	seq r1, r1, r3
.LBB180_31:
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
.Lfunc_end180:
	.size	pli_pic_valid, .Lfunc_end180-pli_pic_valid
                                        # -- End function
	.p2align	2                               # -- Begin function pic_fdelim
	.type	pic_fdelim,@function
pic_fdelim:                             # @pic_fdelim
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	addi r1, r0, 1
	blt r4, r1, .LBB181_8
.LBB181_1:
	addi r5, r0, -1
	addi r6, r0, 47
	lui r7, %hi(.LJTI181_0)
	addi r7, r7, %lo(.LJTI181_0)
	add r9, r5, r0
	add r8, r0, r0
	jal r0, .LBB181_4
.LBB181_2:
	add r9, r10, r0
.LBB181_3:
	addi r8, r8, 1
	add r1, r9, r0
	beq r4, r8, .LBB181_9
.LBB181_4:
	add r10, r9, r0
	add r1, r3, r8
	ldbu r1, r1+0
	addi r1, r1, -60
	bgtu r1, r6, .LBB181_2
.LBB181_5:
	slli r1, r1, 2
	add r1, r7, r1
	ldw lr, r1+0
	add r9, r10, r0
	add r1, r5, r0
	jalr r0, lr, 0
.LBB181_6:
	add r9, r8, r0
	ble r10, r5, .LBB181_3
.LBB181_7:
	add r1, r5, r0
	jal r0, .LBB181_9
.LBB181_8:
	addi r1, r0, -1
.LBB181_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end181:
	.size	pic_fdelim, .Lfunc_end181-pic_fdelim
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI181_0,@object
.LJTI181_0:
	.word	.LBB181_9
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_6
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_6
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_6
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_3
	.word	.LBB181_6
	.size	.LJTI181_0, 192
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
	blt r14, r15, .LBB182_11
.LBB182_1:
	addi r3, r11, -1
	beq r14, r3, .LBB182_11
.LBB182_2:
	lui r12, %hi(fpm)
	addi r12, r12, %lo(fpm)
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	jal r31, pic_parse
	beq r1, r0, .LBB182_10
.LBB182_3:
	add r1, r13, r14
	addi r4, r1, 1
	addi r1, r0, -1
	xor r1, r14, r1
	add r5, r11, r1
	lui r11, %hi(fpe)
	addi r11, r11, %lo(fpe)
	add r3, r11, r0
	jal r31, pic_parse
	beq r1, r0, .LBB182_10
.LBB182_4:
	lui r1, %hi(fpm+17440)
	ldw r1, r1+%lo(fpm+17440)
	lui r3, %hi(fpe+17440)
	ldw r3, r3+%lo(fpe+17440)
	or  r1, r1, r3
	bne r1, r0, .LBB182_10
.LBB182_5:
	lui r1, %hi(fpm+17408)
	ldw r1, r1+%lo(fpm+17408)
	blt r1, r15, .LBB182_12
.LBB182_6:
	addi r3, r0, 29
	lui r4, 99328
	addi r4, r4, 3
	jal r0, .LBB182_8
.LBB182_7:
	addi r1, r1, -1
	addi r12, r12, 136
	beq r1, r0, .LBB182_12
.LBB182_8:
	ldbu r5, r12+0
	addi r5, r5, -40
	andi r5, r5, 255
	bgeu r5, r3, .LBB182_7
.LBB182_9:
	srl r5, r4, r5
	andi r5, r5, 1
	beq r5, r0, .LBB182_7
.LBB182_10:
	add r1, r0, r0
.LBB182_11:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB182_12:
	lui r1, %hi(fpe+17408)
	ldw r1, r1+%lo(fpe+17408)
	blt r1, r15, .LBB182_17
.LBB182_13:
	addi r3, r0, 47
	lui r4, %hi(.LJTI182_0)
	addi r4, r4, %lo(.LJTI182_0)
.LBB182_14:
	ldbu r5, r11+0
	addi r5, r5, -43
	bgtu r5, r3, .LBB182_10
.LBB182_15:
	slli r5, r5, 2
	add r5, r4, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB182_16:
	addi r1, r1, -1
	addi r11, r11, 136
	bne r1, r0, .LBB182_14
.LBB182_17:
	lui r1, %hi(fpe+17412)
	ldw r1, r1+%lo(fpe+17412)
	addi r3, r0, 4
	slt r1, r1, r3
	jal r0, .LBB182_11
.Lfunc_end182:
	.size	pic_fparse, .Lfunc_end182-pic_fparse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI182_0,@object
.LJTI182_0:
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_16
	.word	.LBB182_16
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_10
	.word	.LBB182_16
	.word	.LBB182_16
	.size	.LJTI182_0, 192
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
	bgeu r1, r3, .LBB183_3
.LBB183_1:
	lui r3, 6512
	addi r3, r3, 159
	srl r3, r3, r1
	andi r3, r3, 1
	beq r3, r0, .LBB183_3
.LBB183_2:
	lui r3, %hi(.Lswitch.table.pli_fpic_store)
	addi r3, r3, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r1, r3
	ldbu r1, r1+0
	jal r0, .LBB183_4
.LBB183_3:
	addi r1, r0, 69
	seq r1, r13, r1
.LBB183_4:
	add r1, r1, r12
	lui r3, %hi(fpe+17420)
	ldw r14, r3+%lo(fpe+17420)
	add r1, r1, r14
	bne r5, r1, .LBB183_13
.LBB183_5:
	add r15, r6, r0
	lui r3, %hi(fpm)
	addi r3, r3, %lo(fpm)
	addi r6, sp, 44
	addi r7, sp, 32
	add r4, r11, r0
	add r5, r12, r0
	jal r31, pic_valid
	beq r1, r0, .LBB183_13
.LBB183_6:
	ori  r3, r13, 32
	addi r1, r0, 101
	bne r3, r1, .LBB183_9
.LBB183_7:
	add r3, r11, r12
	ldbu r3, r3+0
	ori  r3, r3, 32
	bne r3, r1, .LBB183_13
.LBB183_8:
	addi r12, r12, 1
.LBB183_9:
	add r4, r11, r12
	lui r3, %hi(fpe)
	addi r3, r3, %lo(fpe)
	addi r6, sp, 36
	addi r7, sp, 28
	add r5, r14, r0
	jal r31, pic_valid
	beq r1, r0, .LBB183_13
.LBB183_10:
	lui r1, %hi(fpe+17412)
	ldw r4, r1+%lo(fpe+17412)
	addi r1, r0, 1
	blt r4, r1, .LBB183_15
.LBB183_11:
	addi r5, sp, 36
	addi r6, r0, 10
	add r7, r0, r0
	add r3, r15, r0
.LBB183_12:
	mul r7, r7, r6
	ldb r8, r5+0
	add r7, r7, r8
	addi r7, r7, -48
	addi r4, r4, -1
	addi r5, r5, 1
	bne r4, r0, .LBB183_12
	jal r0, .LBB183_16
.LBB183_13:
	add r1, r0, r0
.LBB183_14:
	ldw r15, sp+76
	ldw r14, sp+80
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.LBB183_15:
	add r7, r0, r0
	add r3, r15, r0
.LBB183_16:
	ldw r4, sp+28
	mul r5, r4, r7
	lui r4, %hi(fpm+17416)
	ldw r6, r4+%lo(fpm+17416)
	ldw r4, sp+32
	addi r7, r0, -1
	ble r4, r7, .LBB183_18
.LBB183_17:
	add r4, r0, r0
	jal r0, .LBB183_19
.LBB183_18:
	addi r4, r0, 45
	stb r3+0, r4
	addi r4, r0, 1
.LBB183_19:
	sub r5, r5, r6
	lui r6, %hi(fpm+17412)
	ldw r7, r6+%lo(fpm+17412)
	blt r7, r1, .LBB183_23
.LBB183_20:
	add r7, r3, r4
	add r8, r0, r0
.LBB183_21:
	addi r9, sp, 44
	add r9, r9, r8
	ldbu r9, r9+0
	add r10, r7, r8
	stb r10+0, r9
	addi r8, r8, 1
	ldw r9, r6+%lo(fpm+17412)
	blt r8, r9, .LBB183_21
.LBB183_22:
	add r11, r1, r0
	add r4, r4, r8
	jal r0, .LBB183_24
.LBB183_23:
	add r11, r1, r0
.LBB183_24:
	add r3, r3, r4
	lui r4, %hi(.L.str.176)
	addi r4, r4, %lo(.L.str.176)
	jal r31, sprintf
	add r1, r11, r0
	jal r0, .LBB183_14
.Lfunc_end183:
	.size	pic_fvalid, .Lfunc_end183-pic_fvalid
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
	beq r1, r0, .LBB184_10
.LBB184_1:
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
	bgeu r4, r5, .LBB184_4
.LBB184_2:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB184_4
.LBB184_3:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB184_5
.LBB184_4:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB184_5:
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
	bne r1, r0, .LBB184_9
.LBB184_6:
	addi r15, r0, 618
.LBB184_7:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r15, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB184_13
.LBB184_8:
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
	beq r1, r0, .LBB184_7
.LBB184_9:
	addi r3, sp, 24
	add r4, r0, r0
	jal r31, strtod
	stw r11+4, r2
	stw r11+0, r1
	jal r0, .LBB184_13
.LBB184_10:
	lui r7, %hi(.L.str.92)
	addi r7, r7, %lo(.L.str.92)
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
	ble r1, r11, .LBB184_13
.LBB184_11:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB184_12:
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
	bgt r1, r11, .LBB184_12
.LBB184_13:
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end184:
	.size	pli_fpic_value, .Lfunc_end184-pli_fpic_value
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
	beq r1, r0, .LBB185_12
.LBB185_1:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, pic_fdelim
	add r1, r12, r1
	ldb r3, r1+0
	ldw r6, r14+4
	ldw r5, r14+0
	addi r4, sp, 16
	jal r31, pic_fedit
	beq r16, r0, .LBB185_7
.LBB185_2:
	bne r1, r0, .LBB185_7
.LBB185_3:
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
	ble r1, r15, .LBB185_6
.LBB185_4:
	lui r17, %hi(on_st)
	addi r18, r0, 52
.LBB185_5:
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
	bgt r1, r15, .LBB185_5
.LBB185_6:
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
.LBB185_7:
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
	bgeu r4, r5, .LBB185_10
.LBB185_8:
	lui r5, 6512
	addi r5, r5, 159
	srl r5, r5, r4
	andi r5, r5, 1
	beq r5, r0, .LBB185_10
.LBB185_9:
	lui r1, %hi(.Lswitch.table.pli_fpic_store)
	addi r1, r1, %lo(.Lswitch.table.pli_fpic_store)
	add r1, r4, r1
	ldbu r1, r1+0
	jal r0, .LBB185_11
.LBB185_10:
	andi r1, r1, 255
	addi r4, r0, 69
	seq r1, r1, r4
.LBB185_11:
	add r1, r1, r3
	lui r3, %hi(fpe+17420)
	ldw r3, r3+%lo(fpe+17420)
	add r5, r1, r3
	addi r4, sp, 16
	add r3, r11, r0
	jal r31, memcpy
	jal r0, .LBB185_15
.LBB185_12:
	lui r7, %hi(.L.str.92)
	addi r7, r7, %lo(.L.str.92)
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
	ble r1, r11, .LBB185_15
.LBB185_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB185_14:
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
	bgt r1, r11, .LBB185_14
.LBB185_15:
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
.Lfunc_end185:
	.size	pli_fpic_store, .Lfunc_end185-pli_fpic_store
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pic_fedit
	.type	.LCPI186_0,@object
.LCPI186_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI186_0, 8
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
	lui r1, %hi(.LCPI186_0)
	addi r1, r1, %lo(.LCPI186_0)
	ldw r5, r1+4
	ldw r4, r1+0
	flt.d r1, r8, r4
	sub r1, r0, r1
	ori  r13, r1, 1
	feq.d r3, r8, r4
	xori r3, r3, 1
	bne r3, r0, .LBB186_5
.LBB186_1:
	lui r1, %hi(fpm+17412)
	ldw r1, r1+%lo(fpm+17412)
	addi r3, r0, 1
	blt r1, r3, .LBB186_4
.LBB186_2:
	addi r3, sp, 28
	addi r4, r0, 48
.LBB186_3:
	stb r3+0, r4
	addi r1, r1, -1
	addi r3, r3, 1
	bne r1, r0, .LBB186_3
.LBB186_4:
	add r14, r0, r0
	jal r0, .LBB186_22
.LBB186_5:
	fneg.d r4, r8
	xor r3, r5, r9
	and r3, r3, r1
	xor r6, r9, r3
	xor r3, r4, r8
	and r1, r3, r1
	xor r5, r8, r1
	lui r4, %hi(.L.str.180)
	addi r4, r4, %lo(.L.str.180)
	addi r14, sp, 60
	add r3, r14, r0
	jal r31, sprintf
	lui r15, %hi(fpm+17412)
	ldw r1, r15+%lo(fpm+17412)
	add r3, r0, r0
	jal r0, .LBB186_8
.LBB186_6:
	addi r5, r3, 1
	addi r6, sp, 28
	add r3, r6, r3
	stb r3+0, r4
	add r3, r5, r0
.LBB186_7:
	addi r14, r14, 1
.LBB186_8:
	ldbu r4, r14+0
	beq r4, r0, .LBB186_13
.LBB186_9:
	addi r5, r0, 101
	beq r4, r5, .LBB186_13
.LBB186_10:
	ble r1, r3, .LBB186_13
.LBB186_11:
	andi r5, r4, 254
	addi r6, r0, 56
	beq r5, r6, .LBB186_6
.LBB186_12:
	andi r5, r4, 248
	addi r6, r0, 48
	bne r5, r6, .LBB186_7
	jal r0, .LBB186_6
.LBB186_13:
	ble r1, r3, .LBB186_16
.LBB186_14:
	addi r4, sp, 28
	add r4, r4, r3
	sub r3, r1, r3
	addi r5, r0, 48
.LBB186_15:
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r0, .LBB186_15
.LBB186_16:
	addi r3, sp, 60
	addi r3, r3, 1
	addi r4, r0, 101
	ldbu r5, r3+-1
	beq r5, r0, .LBB186_19
.LBB186_17:
	beq r5, r4, .LBB186_20
.LBB186_18:
	addi r3, r3, 1
	ldbu r5, r3+-1
	bne r5, r0, .LBB186_17
.LBB186_19:
	addi r3, r0, 1
	jal r0, .LBB186_21
.LBB186_20:
	jal r31, atoi
	addi r3, r1, 1
	ldw r1, r15+%lo(fpm+17412)
.LBB186_21:
	lui r4, %hi(fpm+17416)
	ldw r4, r4+%lo(fpm+17416)
	sub r1, r3, r1
	add r14, r1, r4
.LBB186_22:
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
	bne r1, r4, .LBB186_24
.LBB186_23:
	addi r1, r3, 1
	add r3, r11, r3
	addi r4, r0, 69
	stb r3+0, r4
	jal r0, .LBB186_25
.LBB186_24:
	add r1, r3, r0
.LBB186_25:
	srai r3, r14, 31
	xor r4, r14, r3
	sub r4, r4, r3
	lui r5, %hi(fpe+17412)
	ldw r6, r5+%lo(fpe+17412)
	addi r5, r0, 1
	blt r6, r5, .LBB186_28
.LBB186_26:
	addi r7, sp, 60
	addi r7, r7, -1
	lui r8, 838861
	addi r8, r8, -819
	addi r9, r0, 10
.LBB186_27:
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
	bgtu r10, r5, .LBB186_27
.LBB186_28:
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
.Lfunc_end186:
	.size	pic_fedit, .Lfunc_end186-pic_fedit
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
	beq r1, r0, .LBB187_23
.LBB187_1:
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
	jal r0, .LBB187_4
.LBB187_2:
	ldbu r1, r17+0
	beq r1, r0, .LBB187_21
.LBB187_3:
	addi r3, sp, 32
	addi r4, sp, 28
	add r5, r16, r0
	add r6, r12, r0
	jal r31, conv_retry
	beq r1, r0, .LBB187_22
.LBB187_4:
	blt r11, r18, .LBB187_19
.LBB187_5:
	ldw r1, sp+28
	ldw r3, sp+32
	add r4, r0, r0
	jal r0, .LBB187_7
.LBB187_6:
	add r6, r15, r4
	stb r6+0, r5
	addi r4, r4, 1
	beq r11, r4, .LBB187_9
.LBB187_7:
	add r5, r19, r0
	bge r4, r1, .LBB187_6
.LBB187_8:
	add r5, r3, r4
	ldbu r5, r5+0
	jal r0, .LBB187_6
.LBB187_9:
	add r1, r0, r0
	jal r0, .LBB187_12
.LBB187_10:
	addi r3, r4, -91
	andi r3, r3, 255
	bltu r3, r22, .LBB187_3
.LBB187_11:
	addi r1, r1, 1
	beq r11, r1, .LBB187_2
.LBB187_12:
	add r3, r13, r1
	ldbu r3, r3+0
	beq r3, r0, .LBB187_20
.LBB187_13:
	andi r5, r3, 223
	beq r5, r20, .LBB187_11
.LBB187_14:
	add r4, r15, r1
	ldbu r4, r4+0
	beq r4, r19, .LBB187_11
.LBB187_15:
	beq r5, r21, .LBB187_10
.LBB187_16:
	bne r3, r23, .LBB187_11
.LBB187_17:
	andi r3, r4, 254
	beq r3, r24, .LBB187_11
.LBB187_18:
	andi r3, r4, 248
	beq r3, r25, .LBB187_11
	jal r0, .LBB187_3
.LBB187_19:
	add r1, r0, r0
.LBB187_20:
	beq r1, r11, .LBB187_2
	jal r0, .LBB187_3
.LBB187_21:
	add r3, r14, r0
	add r4, r15, r0
	add r5, r11, r0
	jal r31, memcpy
.LBB187_22:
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
.LBB187_23:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.87)
	addi r4, r4, %lo(.L.str.87)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end187:
	.size	pli_cpic_move, .Lfunc_end187-pli_cpic_move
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
	blt r1, r0, .LBB188_3
.LBB188_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 28
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB188_3
.LBB188_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 28
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB188_7
.LBB188_3:
	lui r7, %hi(.L.str.93)
	addi r7, r7, %lo(.L.str.93)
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
	ble r1, r11, .LBB188_6
.LBB188_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB188_5:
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
	bgt r1, r11, .LBB188_5
.LBB188_6:
	add r1, r0, r0
.LBB188_7:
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
.Lfunc_end188:
	.size	pli_pic_len, .Lfunc_end188-pli_pic_len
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
	blt r4, r7, .LBB189_61
.LBB189_1:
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
	jal r0, .LBB189_3
.LBB189_2:
	bge r19, r4, .LBB189_62
.LBB189_3:
	add r20, r3, r19
	ldbu r23, r20+0
	bne r23, r11, .LBB189_15
.LBB189_4:
	addi r21, r19, 1
	bge r21, r4, .LBB189_25
.LBB189_5:
	add r21, r3, r21
	ldbu r21, r21+0
	andi r22, r21, 254
	beq r22, r12, .LBB189_7
.LBB189_6:
	andi r21, r21, 248
	bne r21, r13, .LBB189_25
.LBB189_7:
	add r22, r19, r0
	add r21, r0, r0
	jal r0, .LBB189_9
.LBB189_8:
	slli r23, r24, 24
	srai r23, r23, 24
	mul r21, r21, r16
	add r21, r21, r23
	addi r21, r21, -48
	addi r22, r22, 1
	beq r8, r22, .LBB189_25
.LBB189_9:
	add r23, r3, r22
	ldbu r24, r23+1
	andi r25, r24, 254
	beq r25, r12, .LBB189_8
.LBB189_10:
	andi r25, r24, 248
	beq r25, r13, .LBB189_8
.LBB189_11:
	bne r24, r14, .LBB189_25
.LBB189_12:
	beq r21, r0, .LBB189_60
.LBB189_13:
	addi r19, r22, 2
	bge r19, r4, .LBB189_60
.LBB189_14:
	ldbu r23, r23+2
	bne r23, r15, .LBB189_16
	jal r0, .LBB189_60
.LBB189_15:
	add r21, r7, r0
.LBB189_16:
	add r20, r3, r19
	addi r22, r23, -60
	bgtu r22, r18, .LBB189_26
.LBB189_17:
	slli r22, r22, 2
	lui r24, %hi(.LJTI189_0)
	addi r24, r24, %lo(.LJTI189_0)
	add r22, r24, r22
	ldw r24, r22+0
	add r22, r17, r0
	jalr r0, r24, 0
.LBB189_18:
	addi r22, r19, 1
	bge r22, r4, .LBB189_37
.LBB189_19:
	add r22, r3, r22
	ldbu r22, r22+0
	bne r22, r11, .LBB189_37
.LBB189_20:
	addi r20, r0, 254
	bgt r1, r20, .LBB189_60
.LBB189_21:
	add r20, r1, r5
	addi r21, r0, 70
	stb r20+0, r21
	add r21, r9, r19
	add r22, r10, r19
	add r23, r0, r0
.LBB189_22:
	add r20, r1, r23
	add r24, r21, r23
	ldbu r24, r24+0
	beq r24, r14, .LBB189_57
.LBB189_23:
	addi r25, r0, 253
	bgt r20, r25, .LBB189_60
.LBB189_24:
	lui r25, %hi(eb+1)
	addi r25, r25, %lo(eb+1)
	add r20, r20, r25
	stb r20+0, r24
	addi r23, r23, 1
	add r20, r22, r23
	bne r20, r0, .LBB189_22
	jal r0, .LBB189_60
.LBB189_25:
	add r21, r7, r0
.LBB189_26:
	add r22, r7, r0
.LBB189_27:
	add r19, r22, r19
	bgt r19, r4, .LBB189_60
.LBB189_28:
	addi r23, r0, 1
	blt r21, r23, .LBB189_2
.LBB189_29:
	addi r23, r0, 256
	sub r23, r23, r22
	add r24, r0, r0
	jal r0, .LBB189_31
.LBB189_30:
	addi r24, r24, 1
	beq r24, r21, .LBB189_2
.LBB189_31:
	bge r1, r23, .LBB189_60
.LBB189_32:
	add r25, r20, r0
	add r26, r22, r0
	jal r0, .LBB189_34
.LBB189_33:
	addi r1, r27, 1
	add r27, r27, r5
	stb r27+0, r28
	addi r26, r26, -1
	addi r25, r25, 1
	beq r26, r0, .LBB189_30
.LBB189_34:
	add r27, r1, r0
	ldbu r28, r25+0
	addi r1, r28, -98
	andi r1, r1, 255
	addi fp, r0, 24
	bgtu r1, fp, .LBB189_33
.LBB189_35:
	lui fp, 6512
	addi fp, fp, 159
	srl fp, fp, r1
	andi fp, fp, 1
	beq fp, r0, .LBB189_33
.LBB189_36:
	lui r28, %hi(.Lswitch.table.pic_expand)
	addi r28, r28, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r28
	ldbu r28, r1+0
	jal r0, .LBB189_33
.LBB189_37:
	addi r22, r23, -99
	andi r23, r22, 255
	addi r22, r0, 2
	bgeu r23, r22, .LBB189_26
	jal r0, .LBB189_27
.LBB189_38:
	addi r21, r19, 1
	bge r21, r4, .LBB189_60
.LBB189_39:
	add r20, r3, r21
	ldbu r22, r20+0
	addi r20, r0, 62
	beq r22, r20, .LBB189_52
.LBB189_40:
	addi r21, r19, 2
	beq r21, r4, .LBB189_60
.LBB189_41:
	add r23, r3, r21
	ldbu r23, r23+0
	bne r23, r20, .LBB189_43
.LBB189_42:
	bne r22, r15, .LBB189_52
.LBB189_43:
	addi r21, r19, 3
	beq r21, r4, .LBB189_60
.LBB189_44:
	add r21, lr, r19
	add r22, r3, r19
	add r23, r0, r0
	jal r0, .LBB189_46
.LBB189_45:
	addi r23, r23, 1
	add r24, r21, r23
	beq r24, r0, .LBB189_60
.LBB189_46:
	add r24, r22, r23
	ldbu r25, r24+3
	bne r25, r20, .LBB189_45
.LBB189_47:
	add r25, r19, r23
	addi r26, r25, 2
	ble r26, r19, .LBB189_51
.LBB189_48:
	ldbu r26, r24+2
	andi r26, r26, 255
	bne r26, r15, .LBB189_51
.LBB189_49:
	addi r26, r0, -1
	beq r23, r26, .LBB189_45
.LBB189_50:
	ldbu r24, r24+1
	bne r24, r15, .LBB189_45
.LBB189_51:
	addi r21, r25, 3
.LBB189_52:
	sub r20, r1, r19
	add r20, r20, r21
	addi r20, r20, 1
	addi r22, r0, 255
	bgt r20, r22, .LBB189_60
.LBB189_53:
	bgt r19, r21, .LBB189_2
.LBB189_54:
	addi r20, r21, 1
	sub r21, r20, r19
	add r19, r3, r19
.LBB189_55:
	add r22, r1, r0
	ldbu r23, r19+0
	addi r1, r1, 1
	add r22, r22, r5
	stb r22+0, r23
	addi r21, r21, -1
	addi r19, r19, 1
	bne r21, r0, .LBB189_55
.LBB189_56:
	add r19, r20, r0
	jal r0, .LBB189_2
.LBB189_57:
	add r21, r19, r23
	addi r1, r21, 1
	bge r1, r4, .LBB189_60
.LBB189_58:
	addi r1, r0, 253
	bgt r20, r1, .LBB189_60
.LBB189_59:
	addi r1, r20, 2
	addi r19, r21, 2
	add r21, r21, r9
	ldbu r21, r21+0
	lui r22, %hi(eb+1)
	addi r22, r22, %lo(eb+1)
	add r20, r20, r22
	stb r20+0, r21
	jal r0, .LBB189_2
.LBB189_60:
	add r1, r6, r0
	jal r0, .LBB189_63
.LBB189_61:
	add r1, r0, r0
.LBB189_62:
	add r3, r1, r5
	stb r3+0, r0
.LBB189_63:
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
.Lfunc_end189:
	.size	pic_expand, .Lfunc_end189-pic_expand
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI189_0,@object
.LJTI189_0:
	.word	.LBB189_38
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_27
	.word	.LBB189_27
	.word	.LBB189_26
	.word	.LBB189_18
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_26
	.word	.LBB189_27
	.word	.LBB189_27
	.word	.LBB189_26
	.word	.LBB189_18
	.size	.LJTI189_0, 172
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
	beq r8, r0, .LBB190_4
.LBB190_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB190_2:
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
	bgtu r10, r9, .LBB190_2
.LBB190_3:
	addi r6, r7, 1
	jal r0, .LBB190_5
.LBB190_4:
	addi r6, r0, 1
.LBB190_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB190_11
.LBB190_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB190_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB190_7
.LBB190_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB190_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB190_12
.LBB190_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB190_9
.LBB190_11:
	stw sp+16, r0
.LBB190_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB190_15
.LBB190_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB190_15
.LBB190_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB190_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end190:
	.size	pli_edit_dec, .Lfunc_end190-pli_edit_dec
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
	blt r1, r0, .LBB191_3
.LBB191_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB191_3
.LBB191_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB191_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end191:
	.size	pli_edit_dbl, .Lfunc_end191-pli_edit_dbl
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
	beq r1, r0, .LBB192_2
.LBB192_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB192_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB192_5
.LBB192_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB192_5
.LBB192_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB192_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end192:
	.size	pli_edit_char, .Lfunc_end192-pli_edit_char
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
	beq r1, r0, .LBB193_221
.LBB193_1:
	add r11, r1, r0
	stw r1+0, r20
	addi r1, r0, -1
	stw r11+1048, r1
	stw r11+1104, r19
	addi r3, r11, 1060
	lui r4, %hi(.L.str.181)
	addi r4, r4, %lo(.L.str.181)
	jal r31, strcpy
	addi r19, r11, 1069
	lui r4, %hi(.L.str.182)
	addi r4, r4, %lo(.L.str.182)
	add r3, r19, r0
	jal r31, strcpy
	blt r18, r12, .LBB193_4
.LBB193_2:
	addi r1, r0, 4
	sltu r1, r18, r1
	sub r1, r0, r1
	xori r3, r18, 4
	and r1, r3, r1
	xori r1, r1, 4
.LBB193_3:
	ldbu r3, r15+0
	stb r19+-9, r3
	stb r19+0, r3
	addi r1, r1, -1
	addi r19, r19, 1
	addi r15, r15, 1
	bne r1, r0, .LBB193_3
.LBB193_4:
	addi r3, r16, 1
	jal r31, malloc
	beq r1, r0, .LBB193_221
.LBB193_5:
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
.LBB193_6:
	add r1, r16, r0
	addi r16, r16, 1
	ldbu r1, r1+1
	beq r1, r21, .LBB193_6
.LBB193_7:
	lui r18, %hi(.L.str.183)
	addi r18, r18, %lo(.L.str.183)
	add r3, r18, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r16, r0
	add r4, r18, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_12
.LBB193_8:
	ldw r1, r11+4
	bne r1, r0, .LBB193_20
.LBB193_9:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r16, %hi(stderr)
	blt r1, r12, .LBB193_11
.LBB193_10:
	ldw r4, r16+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_11:
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.184)
	addi r6, r6, %lo(.L.str.184)
	jal r0, .LBB193_19
.LBB193_12:
	add r20, r16, r17
.LBB193_13:
	ldbu r1, r20+0
	addi r20, r20, 1
	beq r1, r21, .LBB193_13
.LBB193_14:
	lui r17, %hi(.L.str.185)
	addi r17, r17, %lo(.L.str.185)
	add r3, r17, r0
	jal r31, strlen
	add r16, r1, r0
	addi r3, r20, -1
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_30
.LBB193_15:
	ldw r1, r11+4
	bne r1, r0, .LBB193_20
.LBB193_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB193_18
.LBB193_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_18:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.186)
	addi r6, r6, %lo(.L.str.186)
.LBB193_19:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB193_20:
	stw r11+4, r12
	stw r11+8, r12
.LBB193_21:
	add r3, r15, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB193_89
.LBB193_22:
	addi r3, r13, 1
	jal r31, malloc
	beq r1, r0, .LBB193_221
.LBB193_23:
	add r15, r1, r0
	add r3, r1, r0
	add r4, r14, r0
	add r5, r13, r0
	jal r31, memcpy
	add r1, r15, r13
	stb r1+0, r0
	add r16, r15, r0
.LBB193_24:
	ldbu r1, r16+0
	addi r16, r16, 1
	beq r1, r21, .LBB193_24
.LBB193_25:
	lui r14, %hi(.L.str.215)
	addi r14, r14, %lo(.L.str.215)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -1
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_83
.LBB193_26:
	ldw r1, r11+4
	bne r1, r0, .LBB193_87
.LBB193_27:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.216)
	addi r13, r13, %lo(.L.str.216)
	ble r1, r0, .LBB193_29
.LBB193_28:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_29:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	add r6, r13, r0
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
	jal r0, .LBB193_87
.LBB193_30:
	add r26, r20, r16
	addi r18, r26, -1
	lui r19, %hi(.L.str.187)
	addi r19, r19, %lo(.L.str.187)
	add r3, r19, r0
	jal r31, strlen
	add r17, r1, r0
	add r3, r18, r0
	add r4, r19, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_90
.LBB193_31:
	ldbu r1, r26+-1
	addi r3, r0, 40
	bne r1, r3, .LBB193_167
.LBB193_32:
	addi r16, r11, 16
	ldw r1, r11+12
	addi r17, r0, 64
	addi r18, r0, 56
	addi r19, r0, 48
	addi r20, r0, 46
	addi r23, r0, 10
	add r22, r12, r0
	jal r0, .LBB193_34
.LBB193_33:
	addi r1, r3, 1
	stw r11+12, r1
	ldbu r3, r27+1
	addi r26, r27, 2
	stw sp+36, r26
	bne r3, r25, .LBB193_183
.LBB193_34:
	beq r1, r17, .LBB193_194
.LBB193_35:
	ldbu r24, r26+0
	andi r3, r24, 254
	beq r3, r18, .LBB193_39
.LBB193_36:
	andi r3, r24, 248
	beq r3, r19, .LBB193_39
.LBB193_37:
	add r22, r0, r0
	add r3, r0, r0
	beq r24, r20, .LBB193_43
.LBB193_38:
	add r4, r26, r0
	jal r0, .LBB193_51
.LBB193_39:
	add r3, r0, r0
.LBB193_40:
	add r4, r26, r0
	mul r3, r3, r23
	slli r5, r24, 24
	srai r5, r5, 24
	add r3, r5, r3
	addi r3, r3, -48
	addi r26, r26, 1
	ldbu r24, r4+1
	andi r4, r24, 254
	beq r4, r18, .LBB193_40
.LBB193_41:
	andi r4, r24, 248
	beq r4, r19, .LBB193_40
.LBB193_42:
	slli r3, r3, 3
	bne r24, r20, .LBB193_38
.LBB193_43:
	addi r4, r26, 1
	stw sp+36, r4
	ldbu r6, r26+1
	andi r5, r6, 254
	beq r5, r18, .LBB193_46
.LBB193_44:
	andi r5, r6, 248
	beq r5, r19, .LBB193_46
.LBB193_45:
	add r22, r0, r0
	add r5, r0, r0
	jal r0, .LBB193_50
.LBB193_46:
	addi r4, r26, 2
	add r5, r0, r0
.LBB193_47:
	mul r5, r5, r23
	slli r6, r6, 24
	srai r6, r6, 24
	add r5, r6, r5
	addi r5, r5, -48
	stw sp+36, r4
	ldbu r6, r4+0
	andi r7, r6, 254
	addi r4, r4, 1
	beq r7, r18, .LBB193_47
.LBB193_48:
	andi r7, r6, 248
	beq r7, r19, .LBB193_47
.LBB193_49:
	addi r6, r0, 7
	sgt r6, r5, r6
	sub r6, r0, r6
	and r6, r22, r6
	xor r22, r22, r6
	addi r4, r4, -1
.LBB193_50:
	add r3, r5, r3
.LBB193_51:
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
	beq r4, r18, .LBB193_55
.LBB193_52:
	andi r4, r6, 248
	beq r4, r19, .LBB193_55
.LBB193_53:
	add r3, r0, r0
	add r4, r0, r0
	andi r26, r6, 255
	beq r26, r20, .LBB193_59
.LBB193_54:
	add r6, r5, r0
	jal r0, .LBB193_67
.LBB193_55:
	seq r3, r3, r25
	sub r3, r0, r3
	and r3, r22, r3
	add r4, r0, r0
.LBB193_56:
	add r7, r5, r0
	mul r4, r4, r23
	slli r5, r6, 24
	srai r5, r5, 24
	add r4, r5, r4
	addi r4, r4, -48
	addi r5, r7, 1
	ldbu r6, r7+1
	andi r7, r6, 254
	beq r7, r18, .LBB193_56
.LBB193_57:
	andi r7, r6, 248
	beq r7, r19, .LBB193_56
.LBB193_58:
	stw sp+36, r5
	slli r4, r4, 3
	ldbu r6, r5+0
	andi r26, r6, 255
	bne r26, r20, .LBB193_54
.LBB193_59:
	addi r6, r5, 1
	stw sp+36, r6
	ldbu r7, r5+1
	andi r8, r7, 254
	beq r8, r18, .LBB193_62
.LBB193_60:
	andi r8, r7, 248
	beq r8, r19, .LBB193_62
.LBB193_61:
	add r3, r0, r0
	add r5, r0, r0
	jal r0, .LBB193_66
.LBB193_62:
	addi r6, r5, 2
	add r5, r0, r0
.LBB193_63:
	mul r5, r5, r23
	slli r7, r7, 24
	srai r7, r7, 24
	add r5, r7, r5
	addi r5, r5, -48
	stw sp+36, r6
	ldbu r7, r6+0
	andi r8, r7, 254
	addi r6, r6, 1
	beq r8, r18, .LBB193_63
.LBB193_64:
	andi r8, r7, 248
	beq r8, r19, .LBB193_63
.LBB193_65:
	addi r7, r0, 7
	sgt r7, r5, r7
	sub r7, r0, r7
	and r7, r3, r7
	xor r3, r3, r7
	addi r6, r6, -1
.LBB193_66:
	add r4, r5, r4
.LBB193_67:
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
	beq r1, r0, .LBB193_69
.LBB193_68:
	addi r27, r3, 1
	ldbu r1, r3+0
	seq r1, r1, r25
	sub r1, r0, r1
	and r22, r22, r1
	jal r0, .LBB193_70
.LBB193_69:
	add r27, r3, r0
.LBB193_70:
	ldbu r1, r27+0
	addi r3, r0, 65
	beq r1, r3, .LBB193_72
.LBB193_71:
	addi r3, r0, 68
	bne r1, r3, .LBB193_198
.LBB193_72:
	addi r3, r0, 68
	seq r4, r1, r3
	ldw r3, r11+12
	slli r1, r3, 4
	add r1, r16, r1
	stw r1+12, r4
	beq r22, r0, .LBB193_201
.LBB193_73:
	ldw r4, r1+0
	blt r4, r0, .LBB193_201
.LBB193_74:
	ldw r4, r1+4
	ble r4, r0, .LBB193_201
.LBB193_75:
	beq r24, r20, .LBB193_77
.LBB193_76:
	bne r26, r20, .LBB193_33
.LBB193_77:
	addi r3, r1, 8
	lui r4, %hi(.L.str.192)
	addi r4, r4, %lo(.L.str.192)
	jal r31, strcmp
	ldw r3, r11+12
	beq r1, r0, .LBB193_33
.LBB193_78:
	slli r1, r3, 4
	add r1, r16, r1
	ldbu r1, r1+8
	beq r1, r0, .LBB193_33
.LBB193_79:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_80:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_82
.LBB193_81:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_82:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.193)
	addi r6, r6, %lo(.L.str.193)
	jal r0, .LBB193_209
.LBB193_83:
	add r16, r16, r13
.LBB193_84:
	ldbu r1, r16+-1
	addi r16, r16, 1
	beq r1, r21, .LBB193_84
.LBB193_85:
	lui r14, %hi(.L.str.217)
	addi r14, r14, %lo(.L.str.217)
	add r3, r14, r0
	jal r31, strlen
	add r13, r1, r0
	addi r3, r16, -2
	add r4, r14, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_148
.LBB193_86:
	ldw r1, r11+4
	beq r1, r0, .LBB193_171
.LBB193_87:
	stw r11+4, r12
	stw r11+8, r12
.LBB193_88:
	add r3, r15, r0
	jal r31, free
.LBB193_89:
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
.LBB193_90:
	add r1, r17, r16
	add r1, r20, r1
	addi r1, r1, -1
	stw sp+36, r1
	addi r22, r0, 1
	stw r11+1040, r22
.LBB193_91:
	addi r23, r0, 44
	lui r16, %hi(.L.str.195)
	addi r16, r16, %lo(.L.str.195)
	lui r17, %hi(.L.str.196)
	addi r17, r17, %lo(.L.str.196)
	addi r24, r0, 69
	addi r25, r0, 56
	addi r26, r0, 48
	addi r27, r0, 10
	jal r0, .LBB193_94
.LBB193_92:
	add r1, r18, r19
	stw sp+36, r1
	addi r3, sp, 36
	addi r4, sp, 32
	jal r31, sort_fmt
	beq r1, r0, .LBB193_205
.LBB193_93:
	beq r22, r0, .LBB193_172
.LBB193_94:
	ldw r28, sp+36
	ldbu r1, r28+0
	bne r1, r23, .LBB193_127
.LBB193_95:
	addi r18, r28, 1
	stw sp+36, r18
	add r3, r16, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r16, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_92
.LBB193_96:
	add r3, r17, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r17, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_103
.LBB193_97:
	lui r20, %hi(.L.str.197)
	addi r20, r20, %lo(.L.str.197)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_103
.LBB193_98:
	lui r20, %hi(.L.str.198)
	addi r20, r20, %lo(.L.str.198)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_118
.LBB193_99:
	lui r20, %hi(.L.str.199)
	addi r20, r20, %lo(.L.str.199)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_113
.LBB193_100:
	lui r20, %hi(.L.str.200)
	addi r20, r20, %lo(.L.str.200)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_113
.LBB193_101:
	lui r20, %hi(.L.str.201)
	addi r20, r20, %lo(.L.str.201)
	add r3, r20, r0
	jal r31, strlen
	add r19, r1, r0
	add r3, r18, r0
	add r4, r20, r0
	add r5, r1, r0
	jal r31, strncmp
	beq r1, r0, .LBB193_113
.LBB193_102:
	lui r4, %hi(.L.str.202)
	addi r4, r4, %lo(.L.str.202)
	addi r3, sp, 36
	jal r31, sort_kw
	bne r1, r0, .LBB193_93
	jal r0, .LBB193_218
.LBB193_103:
	add r3, r18, r19
	stw sp+36, r3
	ldbu r1, r3+0
	bne r1, r24, .LBB193_110
.LBB193_104:
	ldbu r1, r3+1
	andi r3, r1, 254
	beq r3, r25, .LBB193_106
.LBB193_105:
	andi r1, r1, 248
	bne r1, r26, .LBB193_172
.LBB193_106:
	add r1, r28, r19
	addi r1, r1, 3
.LBB193_107:
	ldbu r3, r1+0
	andi r4, r3, 254
	addi r1, r1, 1
	beq r4, r25, .LBB193_107
.LBB193_108:
	andi r3, r3, 248
	beq r3, r26, .LBB193_107
.LBB193_109:
	addi r1, r1, -1
	stw sp+36, r1
	jal r0, .LBB193_93
.LBB193_110:
	andi r3, r1, 254
	beq r3, r25, .LBB193_114
.LBB193_111:
	andi r3, r1, 248
	beq r3, r26, .LBB193_114
.LBB193_112:
	add r22, r0, r0
	stw r11+1048, r0
	jal r0, .LBB193_93
.LBB193_113:
	add r1, r18, r19
	stw sp+36, r1
	jal r0, .LBB193_93
.LBB193_114:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB193_115:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB193_115
.LBB193_116:
	andi r5, r1, 248
	beq r5, r26, .LBB193_115
.LBB193_117:
	addi r1, r4, -1
	stw sp+36, r1
	stw r11+1048, r3
	jal r0, .LBB193_93
.LBB193_118:
	add r1, r18, r19
	stw sp+36, r1
	ldbu r1, r1+0
	andi r3, r1, 254
	beq r3, r25, .LBB193_121
.LBB193_119:
	andi r3, r1, 248
	beq r3, r26, .LBB193_121
.LBB193_120:
	add r22, r0, r0
	add r3, r0, r0
	jal r0, .LBB193_125
.LBB193_121:
	add r3, r28, r19
	addi r4, r3, 2
	add r3, r0, r0
.LBB193_122:
	mul r3, r3, r27
	slli r1, r1, 24
	srai r1, r1, 24
	add r1, r1, r3
	addi r3, r1, -48
	ldbu r1, r4+0
	andi r5, r1, 254
	addi r4, r4, 1
	beq r5, r25, .LBB193_122
.LBB193_123:
	andi r5, r1, 248
	beq r5, r26, .LBB193_122
.LBB193_124:
	addi r1, r4, -1
	stw sp+36, r1
.LBB193_125:
	stw r11+1044, r3
	jal r0, .LBB193_93
.LBB193_126:
	addi r3, r28, 1
	ldbu r1, r28+1
	add r28, r3, r0
.LBB193_127:
	andi r1, r1, 255
	beq r1, r21, .LBB193_126
.LBB193_128:
	bne r1, r0, .LBB193_190
.LBB193_129:
	stw sp+36, r28
	ldw r1, r11+12
	addi r3, r0, 1
	stw sp+20, r3
	blt r1, r3, .LBB193_21
.LBB193_130:
	addi r19, r11, 20
	lui r16, %hi(.L.str.192)
	addi r16, r16, %lo(.L.str.192)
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
.LBB193_131:
	addi r17, r19, 4
	ldbu r3, r19+4
	ldbu r1, sp+32
	andi r1, r1, 255
	beq r3, r0, .LBB193_133
.LBB193_132:
	beq r1, r0, .LBB193_135
	jal r0, .LBB193_216
.LBB193_133:
	beq r1, r0, .LBB193_219
.LBB193_134:
	addi r4, sp, 32
	add r3, r17, r0
	jal r31, strcpy
.LBB193_135:
	ldw r18, r19+0
	add r3, r17, r0
	add r4, r16, r0
	jal r31, strcmp
	beq r1, r0, .LBB193_137
.LBB193_136:
	ldbu r1, r19+0
	andi r1, r1, 7
	bne r1, r0, .LBB193_217
.LBB193_137:
	ldbu r1, r17+0
	bne r1, r20, .LBB193_143
.LBB193_138:
	ldbu r3, r19+5
	bne r3, r22, .LBB193_140
.LBB193_139:
	ldw r4, sp+28
	bgt r18, r4, .LBB193_211
.LBB193_140:
	andi r3, r3, 255
	bne r3, r24, .LBB193_145
.LBB193_141:
	ldw r3, sp+24
	and r3, r18, r3
	beq r3, r21, .LBB193_145
.LBB193_142:
	ldw r4, sp+16
	beq r3, r4, .LBB193_145
	jal r0, .LBB193_211
.LBB193_143:
	bne r1, r26, .LBB193_145
.LBB193_144:
	bgt r18, r25, .LBB193_211
.LBB193_145:
	seq r1, r1, r27
	sgt r3, r18, r28
	and r1, r1, r3
	bne r1, r0, .LBB193_211
.LBB193_146:
	bge r18, fp, .LBB193_211
.LBB193_147:
	addi r23, r23, 1
	ldw r1, r11+12
	addi r19, r19, 16
	blt r23, r1, .LBB193_131
	jal r0, .LBB193_21
.LBB193_148:
	add r1, r16, r13
	ldbu r3, r1+-2
	ori  r5, r3, 16
	addi r4, r0, 86
	bne r5, r4, .LBB193_176
.LBB193_149:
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
	lui r13, %hi(.L.str.220)
	addi r13, r13, %lo(.L.str.220)
	addi r18, r0, 41
	addi r19, r0, 48
	addi r20, r0, 56
	jal r0, .LBB193_151
.LBB193_150:
	add r22, r3, r0
	bne r1, r0, .LBB193_165
.LBB193_151:
	ldbu r3, r22+0
	bne r3, r17, .LBB193_178
.LBB193_152:
	addi r16, r22, 1
	add r3, r13, r0
	jal r31, strlen
	add r14, r1, r0
	add r3, r16, r0
	add r4, r13, r0
	add r5, r1, r0
	jal r31, strncmp
	bne r1, r0, .LBB193_188
.LBB193_153:
	add r3, r16, r14
	ldbu r4, r3+0
	bne r4, r17, .LBB193_155
.LBB193_154:
	add r1, r0, r0
	jal r0, .LBB193_162
.LBB193_155:
	andi r1, r4, 248
	sne r1, r1, r19
	andi r5, r4, 254
	sne r5, r5, r20
	and r1, r5, r1
	add r5, r0, r0
	bne r1, r0, .LBB193_160
.LBB193_156:
	add r3, r22, r14
	addi r3, r3, 2
	add r5, r0, r0
.LBB193_157:
	addi r6, r0, 10
	mul r5, r5, r6
	slli r4, r4, 24
	srai r4, r4, 24
	add r4, r4, r5
	addi r5, r4, -48
	ldbu r4, r3+0
	andi r6, r4, 254
	addi r3, r3, 1
	beq r6, r20, .LBB193_157
.LBB193_158:
	andi r6, r4, 248
	beq r6, r19, .LBB193_157
.LBB193_159:
	addi r3, r3, -1
.LBB193_160:
	stw r11+1056, r5
	jal r0, .LBB193_162
.LBB193_161:
	addi r3, r3, 1
.LBB193_162:
	ldbu r4, r3+0
	beq r4, r0, .LBB193_150
.LBB193_163:
	bne r4, r18, .LBB193_161
.LBB193_164:
	addi r22, r3, 1
	beq r1, r0, .LBB193_151
.LBB193_165:
	ldw r1, r11+4
	bne r1, r0, .LBB193_87
.LBB193_166:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.222)
	addi r13, r13, %lo(.L.str.222)
	bgt r1, r0, .LBB193_28
	jal r0, .LBB193_29
.LBB193_167:
	ldw r1, r11+4
	bne r1, r0, .LBB193_20
.LBB193_168:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r12, .LBB193_170
.LBB193_169:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_170:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.188)
	addi r6, r6, %lo(.L.str.188)
	jal r0, .LBB193_19
.LBB193_171:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.218)
	addi r13, r13, %lo(.L.str.218)
	bgt r1, r0, .LBB193_28
	jal r0, .LBB193_29
.LBB193_172:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_173:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_175
.LBB193_174:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_175:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.204)
	addi r6, r6, %lo(.L.str.204)
	jal r0, .LBB193_209
.LBB193_176:
	ldw r1, r11+4
	bne r1, r0, .LBB193_87
.LBB193_177:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.219)
	addi r13, r13, %lo(.L.str.219)
	bgt r1, r0, .LBB193_28
	jal r0, .LBB193_29
.LBB193_178:
	addi r1, r22, 1
	andi r3, r3, 255
	bne r3, r21, .LBB193_180
.LBB193_179:
	ldbu r3, r1+0
	addi r1, r1, 1
	andi r3, r3, 255
	beq r3, r21, .LBB193_179
.LBB193_180:
	beq r3, r0, .LBB193_88
.LBB193_181:
	ldw r1, r11+4
	bne r1, r0, .LBB193_87
.LBB193_182:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.223)
	addi r13, r13, %lo(.L.str.223)
	bge r1, r12, .LBB193_28
	jal r0, .LBB193_29
.LBB193_183:
	addi r1, r0, 41
	beq r3, r1, .LBB193_91
.LBB193_184:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_185:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_187
.LBB193_186:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_187:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.194)
	addi r6, r6, %lo(.L.str.194)
	jal r0, .LBB193_209
.LBB193_188:
	ldw r1, r11+4
	bne r1, r0, .LBB193_87
.LBB193_189:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	lui r13, %hi(.L.str.221)
	addi r13, r13, %lo(.L.str.221)
	bgt r1, r0, .LBB193_28
	jal r0, .LBB193_29
.LBB193_190:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_191:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_193
.LBB193_192:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_193:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.205)
	addi r6, r6, %lo(.L.str.205)
	jal r0, .LBB193_209
.LBB193_194:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_195:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_197
.LBB193_196:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_197:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.189)
	addi r6, r6, %lo(.L.str.189)
	jal r0, .LBB193_209
.LBB193_198:
	beq r22, r0, .LBB193_201
.LBB193_199:
	addi r3, r0, 41
	beq r1, r3, .LBB193_201
.LBB193_200:
	bne r1, r25, .LBB193_205
.LBB193_201:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_202:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_204
.LBB193_203:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_204:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.191)
	addi r6, r6, %lo(.L.str.191)
	jal r0, .LBB193_209
.LBB193_205:
	ldw r1, r11+4
	bne r1, r0, .LBB193_210
.LBB193_206:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB193_208
.LBB193_207:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_208:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.190)
	addi r6, r6, %lo(.L.str.190)
.LBB193_209:
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB193_210:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB193_21
.LBB193_211:
	ldw r1, r11+4
	ldw r17, sp+20
	bne r1, r0, .LBB193_215
.LBB193_212:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r17, .LBB193_214
.LBB193_213:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB193_214:
	lui r16, %hi(stderr)
	ldw r3, r16+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.209)
	addi r6, r6, %lo(.L.str.209)
	jal r31, fprintf
	ldw r3, r16+%lo(stderr)
	jal r31, fflush
.LBB193_215:
	stw r11+4, r17
	stw r11+8, r17
	jal r0, .LBB193_21
.LBB193_216:
	lui r4, %hi(.L.str.207)
	addi r4, r4, %lo(.L.str.207)
	jal r0, .LBB193_220
.LBB193_217:
	lui r4, %hi(.L.str.208)
	addi r4, r4, %lo(.L.str.208)
	jal r0, .LBB193_220
.LBB193_218:
	lui r4, %hi(.L.str.203)
	addi r4, r4, %lo(.L.str.203)
	jal r0, .LBB193_220
.LBB193_219:
	lui r4, %hi(.L.str.206)
	addi r4, r4, %lo(.L.str.206)
.LBB193_220:
	add r3, r11, r0
	jal r31, sort_fail
	jal r0, .LBB193_21
.LBB193_221:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end193:
	.size	pli_sort_open, .Lfunc_end193-pli_sort_open
                                        # -- End function
	.globl	pli_sort_more                   # -- Begin function pli_sort_more
	.p2align	2
	.type	pli_sort_more,@function
pli_sort_more:                          # @pli_sort_more
# %bb.0:
	ldw r4, r3+8
	add r1, r0, r0
	bne r4, r0, .LBB194_2
.LBB194_1:
	lui r1, %hi(sort_e15)
	stw r1+%lo(sort_e15), r3
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
.LBB194_2:
	jalr r0, r31, 0
.Lfunc_end194:
	.size	pli_sort_more, .Lfunc_end194-pli_sort_more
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
	beq r1, r6, .LBB195_3
.LBB195_1:
	addi r6, r0, 12
	bne r1, r6, .LBB195_8
.LBB195_2:
	jal r0, sort_add
.LBB195_3:
	ldw r1, r3+4
	bne r1, r0, .LBB195_7
.LBB195_4:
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
	blt r1, r3, .LBB195_6
.LBB195_5:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB195_6:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.95)
	addi r6, r6, %lo(.L.str.95)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB195_7:
	addi r1, r0, 1
	stw r3+4, r1
	jal r0, .LBB195_9
.LBB195_8:
	addi r1, r0, 1
.LBB195_9:
	stw r3+8, r1
	jalr r0, r31, 0
.Lfunc_end195:
	.size	pli_sort_put, .Lfunc_end195-pli_sort_put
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
	bne r1, r0, .LBB196_14
.LBB196_1:
	ldw r1, r3+1044
	addi r6, r0, 1
	blt r1, r6, .LBB196_3
.LBB196_2:
	addi r1, r1, -1
	stw r3+1044, r1
	jal r0, .LBB196_14
.LBB196_3:
	ldw r6, r3+1052
	ldw r1, r3+1056
	beq r6, r0, .LBB196_6
.LBB196_4:
	addi r6, r0, 5
	add r14, r5, r0
	blt r1, r6, .LBB196_7
.LBB196_5:
	addi r1, r1, -4
	xor r6, r5, r1
	slt r7, r5, r1
	sub r7, r0, r7
	and r6, r6, r7
	xor r14, r1, r6
	jal r0, .LBB196_7
.LBB196_6:
	addi r6, r0, 0
	sgt r6, r1, r6
	xor r1, r1, r5
	sub r6, r0, r6
	and r1, r1, r6
	xor r14, r5, r1
.LBB196_7:
	add r11, r4, r0
	add r13, r5, r0
	ldw r1, r3+1088
	ldw r4, r3+1092
	bne r1, r4, .LBB196_10
.LBB196_8:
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
	beq r4, r0, .LBB196_15
.LBB196_9:
	add r3, r12, r0
	beq r1, r0, .LBB196_15
.LBB196_10:
	add r15, r3, r0
	addi r3, r14, 1
	jal r31, malloc
	beq r1, r0, .LBB196_15
.LBB196_11:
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
	bge r16, r14, .LBB196_13
.LBB196_12:
	add r3, r12, r13
	sub r5, r14, r13
	addi r4, r0, 32
	jal r31, memset
.LBB196_13:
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
.LBB196_14:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB196_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end196:
	.size	sort_add, .Lfunc_end196-sort_add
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
	bne r1, r0, .LBB197_4
.LBB197_1:
	add r12, r4, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r13, %hi(stderr)
	blt r1, r3, .LBB197_3
.LBB197_2:
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB197_3:
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	add r6, r12, r0
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
.LBB197_4:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end197:
	.size	sort_fail, .Lfunc_end197-sort_fail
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
	beq r1, r0, .LBB198_2
.LBB198_1:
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
.LBB198_2:
	add r11, r3, r0
	ldw r1, r3+0
	ori  r1, r1, 2
	addi r3, r0, 3
	bne r1, r3, .LBB198_10
.LBB198_3:
	addi r13, r11, 1060
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB198_6
.LBB198_4:
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r12, sp, 20
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB198_6
.LBB198_5:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB198_7
.LBB198_6:
	add r3, r13, r0
.LBB198_7:
	lui r4, %hi(.L.str.96)
	addi r4, r4, %lo(.L.str.96)
	jal r31, fopen
	beq r1, r0, .LBB198_15
.LBB198_8:
	add r12, r1, r0
	ldw r1, r11+4
	beq r1, r0, .LBB198_38
.LBB198_9:
	add r3, r12, r0
	jal r31, fclose
	ldw r1, r11+4
	bne r1, r0, .LBB198_1
.LBB198_10:
	ldw r1, r11+1048
	ldw r3, r11+1088
	blt r1, r0, .LBB198_20
.LBB198_11:
	beq r3, r1, .LBB198_21
.LBB198_12:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r12, r0, 1
	blt r1, r12, .LBB198_14
.LBB198_13:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB198_14:
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.99)
	addi r6, r6, %lo(.L.str.99)
	jal r31, fprintf
	ldw r3, r13+%lo(stderr)
	jal r31, fflush
	stw r11+4, r12
	stw r11+8, r12
	jal r0, .LBB198_1
.LBB198_15:
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	addi r3, sp, 20
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB198_19
.LBB198_16:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	blt r1, r3, .LBB198_18
.LBB198_17:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB198_18:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	addi r6, sp, 20
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB198_19:
	addi r1, r0, 1
	stw r11+4, r1
	stw r11+8, r1
	jal r0, .LBB198_1
.LBB198_20:
	add r1, r3, r0
.LBB198_21:
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	stw r11+1096, r1
	ldw r1, r11+1088
	slli r1, r1, 2
	addi r3, r1, 4
	jal r31, malloc
	ldw r4, r11+1096
	beq r4, r0, .LBB198_56
.LBB198_22:
	beq r1, r0, .LBB198_56
.LBB198_23:
	ldw r6, r11+1088
	addi r14, r0, 1
	blt r6, r14, .LBB198_26
.LBB198_24:
	add r3, r4, r0
	add r5, r0, r0
.LBB198_25:
	stw r3+0, r5
	addi r5, r5, 1
	ldw r6, r11+1088
	addi r3, r3, 4
	blt r5, r6, .LBB198_25
.LBB198_26:
	ldw r3, r11+1040
	bne r3, r0, .LBB198_28
.LBB198_27:
	add r3, r11, r0
	add r5, r1, r0
	add r12, r1, r0
	jal r31, sort_merge
	add r1, r12, r0
.LBB198_28:
	add r3, r1, r0
	jal r31, free
	stw r11+8, r0
	ldw r1, r11+0
	addi r1, r1, -1
	bgtu r1, r14, .LBB198_1
.LBB198_29:
	addi r13, r11, 1069
	add r3, r13, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB198_32
.LBB198_30:
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r12, sp, 20
	add r3, r12, r0
	jal r31, strcpy
	add r3, r12, r0
	add r4, r13, r0
	jal r31, strcat
	add r3, r12, r0
	jal r31, getenv
	beq r1, r0, .LBB198_32
.LBB198_31:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB198_33
.LBB198_32:
	add r3, r13, r0
.LBB198_33:
	lui r4, %hi(.L.str.100)
	addi r4, r4, %lo(.L.str.100)
	jal r31, fopen
	beq r1, r0, .LBB198_46
.LBB198_34:
	add r12, r1, r0
	ldw r1, r11+1088
	blt r1, r14, .LBB198_37
.LBB198_35:
	addi r13, r0, 1
	add r14, r0, r0
	add r15, r0, r0
.LBB198_36:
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
	blt r15, r1, .LBB198_36
.LBB198_37:
	add r3, r12, r0
	jal r31, fclose
	jal r0, .LBB198_1
.LBB198_38:
	addi r17, r0, -1
	addi r13, r0, 1
.LBB198_39:
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB198_9
.LBB198_40:
	add r14, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB198_9
.LBB198_41:
	add r15, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB198_9
.LBB198_42:
	add r16, r1, r0
	add r3, r12, r0
	jal r31, getc
	beq r1, r17, .LBB198_9
.LBB198_43:
	slli r3, r14, 16
	slli r4, r15, 8
	add r3, r3, r4
	add r3, r16, r3
	slli r3, r3, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	beq r1, r0, .LBB198_56
.LBB198_44:
	add r14, r1, r0
	add r3, r1, r0
	add r4, r13, r0
	add r5, r15, r0
	add r6, r12, r0
	jal r31, fread
	bne r1, r15, .LBB198_51
.LBB198_45:
	add r3, r11, r0
	add r4, r14, r0
	add r5, r15, r0
	jal r31, sort_add
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	beq r1, r0, .LBB198_39
	jal r0, .LBB198_9
.LBB198_46:
	lui r4, %hi(.L.str.97)
	addi r4, r4, %lo(.L.str.97)
	addi r3, sp, 20
	add r5, r13, r0
	jal r31, sprintf
	ldw r1, r11+4
	bne r1, r0, .LBB198_50
.LBB198_47:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r14, .LBB198_49
.LBB198_48:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB198_49:
	lui r12, %hi(stderr)
	ldw r3, r12+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	addi r6, sp, 20
	jal r31, fprintf
	ldw r3, r12+%lo(stderr)
	jal r31, fflush
.LBB198_50:
	stw r11+4, r14
	stw r11+8, r14
	jal r0, .LBB198_1
.LBB198_51:
	add r3, r14, r0
	jal r31, free
	ldw r1, r11+4
	bne r1, r0, .LBB198_55
.LBB198_52:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r13, .LBB198_54
.LBB198_53:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB198_54:
	lui r14, %hi(stderr)
	ldw r3, r14+%lo(stderr)
	ldw r5, r11+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.98)
	addi r6, r6, %lo(.L.str.98)
	jal r31, fprintf
	ldw r3, r14+%lo(stderr)
	jal r31, fflush
.LBB198_55:
	stw r11+4, r13
	stw r11+8, r13
	jal r0, .LBB198_9
.LBB198_56:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.94)
	addi r4, r4, %lo(.L.str.94)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end198:
	.size	pli_sort_run, .Lfunc_end198-pli_sort_run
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
	blt r6, r1, .LBB199_103
.LBB199_1:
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
.LBB199_2:
	stw sp+40, r4
	stw sp+48, r3
	stw sp+44, r1
	stw sp+52, r5
	slli r1, r5, 2
	add r22, r13, r1
	ldw r6, r15+12
	ldw r1, sp+24
	blt r6, r1, .LBB199_90
.LBB199_3:
	slli r1, r28, 2
	add r1, r13, r1
	stw sp+20, r1
	ldw r16, r1+0
	ldw r17, r22+0
	add r14, r0, r0
	stw sp+36, r22
	stw sp+32, r28
	jal r0, .LBB199_5
.LBB199_4:
	addi r14, r14, 1
	bge r14, r6, .LBB199_90
.LBB199_5:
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
	beq r5, fp, .LBB199_31
.LBB199_6:
	addi r7, r0, 67
	beq r5, r7, .LBB199_20
.LBB199_7:
	addi r7, r0, 66
	bne r5, r7, .LBB199_39
.LBB199_8:
	addi r5, r0, 1
	blt r1, r5, .LBB199_4
.LBB199_9:
	ldw r6, r15+1052
.LBB199_10:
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
	blt r8, r0, .LBB199_13
.LBB199_11:
	ldw r10, r15+1084
	add lr, r10, r3
	ldw lr, lr+0
	bge r8, lr, .LBB199_14
.LBB199_12:
	ldw lr, r15+1080
	add lr, lr, r3
	ldw lr, lr+0
	add lr, lr, r8
	ldbu lr, lr+0
	jal r0, .LBB199_15
.LBB199_13:
	addi r8, r0, -8
	and r8, r10, r8
	sub r7, r8, r7
	addi r7, r7, 7
	add r9, r0, r0
	jal r0, .LBB199_17
.LBB199_14:
	add lr, r0, r0
.LBB199_15:
	slli r9, r9, 3
	sub r7, r9, r7
	addi r7, r7, 7
	srl r9, lr, r7
	andi r9, r9, 1
	add r10, r10, r20
	ldw r10, r10+0
	bge r8, r10, .LBB199_17
.LBB199_16:
	ldw r10, r15+1080
	add r10, r10, r20
	ldw r10, r10+0
	add r8, r10, r8
	ldbu r8, r8+0
	jal r0, .LBB199_18
.LBB199_17:
	add r8, r0, r0
.LBB199_18:
	srl r7, r8, r7
	andi r7, r7, 1
	sub r7, r9, r7
	bge r5, r1, .LBB199_76
.LBB199_19:
	addi r5, r5, 1
	beq r7, r0, .LBB199_10
	jal r0, .LBB199_76
.LBB199_20:
	addi r4, r0, 8
	blt r1, r4, .LBB199_4
.LBB199_21:
	ldw r1, r15+1052
	addi r4, r0, 1
	jal r0, .LBB199_24
.LBB199_22:
	ldw r7, r15+1080
	add r7, r7, r20
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	sub r7, r5, r6
	bge r4, r18, .LBB199_76
.LBB199_23:
	addi r4, r4, 1
	bne r7, r0, .LBB199_76
.LBB199_24:
	addi r5, r0, 0
	seq r5, r1, r5
	add r6, r19, r4
	sub r5, r0, r5
	addi r7, r0, -5
	or  r5, r5, r7
	add r6, r6, r5
	blt r6, r0, .LBB199_27
.LBB199_25:
	ldw r7, r15+1084
	add r5, r7, r3
	ldw r5, r5+0
	bge r6, r5, .LBB199_28
.LBB199_26:
	ldw r5, r15+1080
	add r5, r5, r3
	ldw r5, r5+0
	add r5, r5, r6
	ldbu r5, r5+0
	jal r0, .LBB199_29
.LBB199_27:
	add r5, r0, r0
	jal r0, .LBB199_30
.LBB199_28:
	add r5, r0, r0
.LBB199_29:
	add r7, r7, r20
	ldw r7, r7+0
	blt r6, r7, .LBB199_22
.LBB199_30:
	add r6, r0, r0
	sub r7, r5, r6
	blt r4, r18, .LBB199_23
	jal r0, .LBB199_76
.LBB199_31:
	ldbu r4, r12+9
	addi r5, r0, 73
	bne r4, r5, .LBB199_44
.LBB199_32:
	addi r6, r0, 8
	slli r4, r18, 3
	blt r1, r6, .LBB199_52
.LBB199_33:
	ldw r5, r15+1052
	add r7, r0, r0
	jal r0, .LBB199_36
.LBB199_34:
	add r8, r0, r0
.LBB199_35:
	addi r9, sp, 88
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB199_53
.LBB199_36:
	addi r8, r0, 0
	seq r8, r5, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB199_34
.LBB199_37:
	ldw r9, r15+1084
	add r9, r9, r3
	ldw r9, r9+0
	bge r8, r9, .LBB199_34
.LBB199_38:
	ldw r9, r15+1080
	add r9, r9, r3
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB199_35
.LBB199_39:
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
	bne r20, r1, .LBB199_51
.LBB199_40:
	add r1, r0, r0
.LBB199_41:
	addi r3, sp, 88
	add r3, r3, r1
	ldb r3, r3+0
	addi r4, sp, 56
	add r4, r4, r1
	ldb r4, r4+0
	addi r5, r0, 30
	bgtu r1, r5, .LBB199_43
.LBB199_42:
	addi r1, r1, 1
	beq r3, r4, .LBB199_41
.LBB199_43:
	sub r1, r3, r4
	addi r3, r0, 0
	slt r3, r20, r3
	sub r4, r0, r1
	xor r4, r4, r1
	sub r3, r0, r3
	and r3, r4, r3
	xor r7, r1, r3
	beq r7, r0, .LBB199_77
	jal r0, .LBB199_93
.LBB199_44:
	addi r4, r0, 7
	ble r1, r4, .LBB199_65
.LBB199_45:
	ldw r4, r15+1052
	add r5, r0, r0
	jal r0, .LBB199_48
.LBB199_46:
	add r6, r0, r0
.LBB199_47:
	addi r7, sp, 88
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r18, r5, .LBB199_66
.LBB199_48:
	addi r21, r0, 0
	seq r6, r4, r21
	add r7, r19, r5
	addi r8, r7, -4
	xor r7, r7, r8
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r8, r6
	blt r6, r0, .LBB199_46
.LBB199_49:
	ldw r7, r15+1084
	add r7, r7, r3
	ldw r7, r7+0
	bge r6, r7, .LBB199_46
.LBB199_50:
	ldw r7, r15+1080
	add r7, r7, r3
	ldw r7, r7+0
	add r6, r7, r6
	ldbu r6, r6+0
	jal r0, .LBB199_47
.LBB199_51:
	slt r1, r20, r1
	sub r1, r0, r1
	ori  r7, r1, 1
	beq r7, r0, .LBB199_77
	jal r0, .LBB199_93
.LBB199_52:
	add r5, r0, r0
	add r3, r0, r0
	jal r0, .LBB199_56
.LBB199_53:
	add r7, r18, r0
	add r5, r0, r0
	add r3, r0, r0
.LBB199_54:
	srli r8, r5, 24
	slli r3, r3, 8
	or  r3, r3, r8
	slli r5, r5, 8
	add r8, r27, r7
	ldbu r8, r8+0
	or  r5, r5, r8
	addi r7, r7, -1
	bne r7, r0, .LBB199_54
.LBB199_55:
	addi r7, r0, 63
	bgtu r1, r7, .LBB199_58
.LBB199_56:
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
	beq r8, r0, .LBB199_58
.LBB199_57:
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
.LBB199_58:
	blt r1, r6, .LBB199_68
.LBB199_59:
	ldw r6, r15+1052
	add r7, r0, r0
	jal r0, .LBB199_62
.LBB199_60:
	add r8, r0, r0
.LBB199_61:
	addi r9, sp, 88
	add r9, r9, r7
	stb r9+0, r8
	addi r7, r7, 1
	beq r18, r7, .LBB199_69
.LBB199_62:
	addi r8, r0, 0
	seq r8, r6, r8
	add r9, r19, r7
	addi r10, r9, -4
	xor r9, r9, r10
	sub r8, r0, r8
	and r8, r9, r8
	xor r8, r10, r8
	blt r8, r0, .LBB199_60
.LBB199_63:
	ldw r9, r15+1084
	add r9, r9, r20
	ldw r9, r9+0
	bge r8, r9, .LBB199_60
.LBB199_64:
	ldw r9, r15+1080
	add r9, r9, r20
	ldw r9, r9+0
	add r8, r9, r8
	ldbu r8, r8+0
	jal r0, .LBB199_61
.LBB199_65:
	addi r3, sp, 56
	addi r4, sp, 88
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+60
	ldw r22, sp+56
	jal r0, .LBB199_88
.LBB199_66:
	add r28, r25, r0
	add r25, r13, r0
	add r13, r24, r0
	lui r3, 524288
	addi r3, r3, -8
	and r24, r1, r3
	addi r3, sp, 56
	addi r4, sp, 88
	addi r11, r0, 32
	bne r24, r11, .LBB199_78
.LBB199_67:
	addi r5, r0, 4
	jal r31, memcpy
	ldw r1, sp+56
	fcvt.d.s r22, r1
	jal r0, .LBB199_79
.LBB199_68:
	add r7, r0, r0
	add r6, r0, r0
	jal r0, .LBB199_72
.LBB199_69:
	add r7, r0, r0
	add r6, r0, r0
.LBB199_70:
	srli r8, r7, 24
	slli r6, r6, 8
	or  r6, r6, r8
	slli r7, r7, 8
	add r8, r27, r18
	ldbu r8, r8+0
	or  r7, r7, r8
	addi r18, r18, -1
	bne r18, r0, .LBB199_70
.LBB199_71:
	addi r8, r0, 63
	bgtu r1, r8, .LBB199_74
.LBB199_72:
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
	beq r8, r0, .LBB199_74
.LBB199_73:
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
.LBB199_74:
	sltu r1, r5, r7
	slt r4, r3, r6
	xor r8, r1, r4
	seq r1, r3, r6
	sub r1, r0, r1
	and r8, r8, r1
	xor r4, r4, r8
	bne r4, r0, .LBB199_92
.LBB199_75:
	sgtu r4, r5, r7
	sgt r3, r3, r6
	xor r4, r4, r3
	and r1, r4, r1
	xor r7, r3, r1
.LBB199_76:
	bne r7, r0, .LBB199_93
.LBB199_77:
	ldw r6, r15+12
	jal r0, .LBB199_4
.LBB199_78:
	addi r5, r0, 8
	jal r31, memcpy
	ldw r23, sp+60
	ldw r22, sp+56
.LBB199_79:
	ldw r1, r15+1052
	add r3, r0, r0
	jal r0, .LBB199_82
.LBB199_80:
	add r4, r0, r0
.LBB199_81:
	addi r5, sp, 88
	add r5, r5, r3
	stb r5+0, r4
	addi r3, r3, 1
	beq r18, r3, .LBB199_85
.LBB199_82:
	seq r4, r1, r21
	add r5, r19, r3
	addi r6, r5, -4
	xor r5, r5, r6
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r6, r4
	blt r4, r0, .LBB199_80
.LBB199_83:
	ldw r5, r15+1084
	add r5, r5, r20
	ldw r5, r5+0
	bge r4, r5, .LBB199_80
.LBB199_84:
	ldw r5, r15+1080
	add r5, r5, r20
	ldw r5, r5+0
	add r4, r5, r4
	ldbu r4, r4+0
	jal r0, .LBB199_81
.LBB199_85:
	bne r24, r11, .LBB199_87
.LBB199_86:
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
	beq r1, r0, .LBB199_89
	jal r0, .LBB199_91
.LBB199_87:
	add r24, r13, r0
	add r13, r25, r0
	add r25, r28, r0
	ldw r28, sp+32
.LBB199_88:
	addi r3, sp, 56
	addi r4, sp, 88
	addi r5, r0, 8
	jal r31, memcpy
	ldw r5, sp+60
	ldw r4, sp+56
	flt.d r1, r22, r4
	bne r1, r0, .LBB199_91
.LBB199_89:
	flt.d r7, r4, r22
	ldw r22, sp+36
	beq r7, r0, .LBB199_77
	jal r0, .LBB199_93
.LBB199_90:
	ldw r5, sp+52
	addi r5, r5, 1
	jal r0, .LBB199_94
.LBB199_91:
	addi r7, r0, -1
	ldw r22, sp+36
	jal r0, .LBB199_93
.LBB199_92:
	addi r7, r0, -1
.LBB199_93:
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
.LBB199_94:
	ldw r1, r22+0
	ldw r4, sp+40
	slli r3, r4, 2
	add r3, r24, r3
	stw r3+0, r1
	ldw r1, sp+28
	ldw r6, sp+44
	bleu r1, r5, .LBB199_96
.LBB199_95:
	addi r4, r4, 1
	ldw r1, sp+48
	addi r3, r1, 1
	addi r1, r6, 4
	bgt r25, r28, .LBB199_2
.LBB199_96:
	ldw r1, sp+28
	bleu r1, r5, .LBB199_99
.LBB199_97:
	ldw r1, sp+28
	sub r1, r1, r5
	slli r3, r5, 2
	add r3, r13, r3
.LBB199_98:
	ldw r4, r3+0
	stw r6+0, r4
	addi r6, r6, 4
	addi r1, r1, -1
	addi r3, r3, 4
	bne r1, r0, .LBB199_98
.LBB199_99:
	ble r25, r28, .LBB199_102
.LBB199_100:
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
.LBB199_101:
	ldw r5, r4+0
	stw r1+0, r5
	addi r1, r1, 4
	addi r3, r3, -1
	addi r4, r4, 4
	bne r3, r0, .LBB199_101
.LBB199_102:
	slli r5, r25, 2
	add r3, r13, r0
	add r4, r24, r0
	jal r31, memcpy
.LBB199_103:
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
.Lfunc_end199:
	.size	sort_merge, .Lfunc_end199-sort_merge
                                        # -- End function
	.globl	pli_sort_next                   # -- Begin function pli_sort_next
	.p2align	2
	.type	pli_sort_next,@function
pli_sort_next:                          # @pli_sort_next
# %bb.0:
	ldw r1, r3+4
	bne r1, r0, .LBB200_2
.LBB200_1:
	ldw r1, r3+8
	beq r1, r0, .LBB200_4
.LBB200_2:
	add r1, r0, r0
.LBB200_3:
	jalr r0, r31, 0
.LBB200_4:
	ldw r1, r3+1096
	beq r1, r0, .LBB200_2
.LBB200_5:
	ldw r1, r3+1100
	ldw r4, r3+1088
	bge r1, r4, .LBB200_2
.LBB200_6:
	addi r1, r1, 1
	stw r3+1100, r1
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r0
	addi r1, r0, 1
	jal r0, .LBB200_3
.Lfunc_end200:
	.size	pli_sort_next, .Lfunc_end200-pli_sort_next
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
.Lfunc_end201:
	.size	pli_sort_rec, .Lfunc_end201-pli_sort_rec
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
.Lfunc_end202:
	.size	pli_sort_len, .Lfunc_end202-pli_sort_len
                                        # -- End function
	.globl	pli_sort_got                    # -- Begin function pli_sort_got
	.p2align	2
	.type	pli_sort_got,@function
pli_sort_got:                           # @pli_sort_got
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	addi r4, r0, 8
	beq r1, r4, .LBB203_7
.LBB203_1:
	addi r4, r0, 16
	bne r1, r4, .LBB203_8
.LBB203_2:
	ldw r1, r3+4
	bne r1, r0, .LBB203_6
.LBB203_3:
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
	blt r1, r3, .LBB203_5
.LBB203_4:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB203_5:
	ldw r3, r11+%lo(stderr)
	ldw r5, r12+1104
	lui r4, %hi(.L.str.224)
	addi r4, r4, %lo(.L.str.224)
	lui r6, %hi(.L.str.101)
	addi r6, r6, %lo(.L.str.101)
	jal r31, fprintf
	ldw r3, r11+%lo(stderr)
	jal r31, fflush
	add r3, r12, r0
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB203_6:
	addi r1, r0, 1
	stw r3+4, r1
.LBB203_7:
	addi r1, r0, 1
	stw r3+8, r1
.LBB203_8:
	jalr r0, r31, 0
.Lfunc_end203:
	.size	pli_sort_got, .Lfunc_end203-pli_sort_got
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
	blt r1, r3, .LBB204_3
.LBB204_1:
	add r13, r0, r0
	add r14, r0, r0
.LBB204_2:
	ldw r1, r11+1080
	add r1, r1, r13
	ldw r3, r1+0
	jal r31, free
	addi r14, r14, 1
	ldw r1, r11+1088
	addi r13, r13, 4
	blt r14, r1, .LBB204_2
.LBB204_3:
	ldw r3, r11+1080
	jal r31, free
	ldw r3, r11+1084
	jal r31, free
	ldw r3, r11+1096
	jal r31, free
	lui r1, %hi(sort_e15)
	ldw r3, r1+%lo(sort_e15)
	bne r3, r11, .LBB204_5
.LBB204_4:
	stw r1+%lo(sort_e15), r0
.LBB204_5:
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
.Lfunc_end204:
	.size	pli_sort_close, .Lfunc_end204-pli_sort_close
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
	bne r1, r0, .LBB205_9
.LBB205_1:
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
	bne r1, r0, .LBB205_9
.LBB205_2:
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
	ble r1, r13, .LBB205_5
.LBB205_3:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB205_4:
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
	bgt r1, r13, .LBB205_4
.LBB205_5:
	ldw r1, r11+72
	bne r1, r0, .LBB205_9
.LBB205_6:
	lui r7, %hi(.L.str.102)
	addi r7, r7, %lo(.L.str.102)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB205_9
.LBB205_7:
	lui r15, %hi(on_st)
	addi r16, r0, 52
.LBB205_8:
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
	bgt r1, r13, .LBB205_8
.LBB205_9:
	ldbu r1, r11+80
	andi r1, r1, 2
	bne r1, r0, .LBB205_13
.LBB205_10:
	lui r7, %hi(.L.str.103)
	addi r7, r7, %lo(.L.str.103)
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
	ble r1, r12, .LBB205_13
.LBB205_11:
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB205_12:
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
	bgt r1, r12, .LBB205_12
.LBB205_13:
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
.Lfunc_end205:
	.size	pli_rec_begin, .Lfunc_end205-pli_rec_begin
                                        # -- End function
	.globl	pli_nolock                      # -- Begin function pli_nolock
	.p2align	2
	.type	pli_nolock,@function
pli_nolock:                             # @pli_nolock
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB206_6
.LBB206_1:
	ldbu r1, r3+81
	andi r1, r1, 16
	bne r1, r0, .LBB206_6
.LBB206_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.104)
	addi r7, r7, %lo(.L.str.104)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB206_5
.LBB206_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB206_4:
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
	bgt r1, r11, .LBB206_4
.LBB206_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB206_6:
	jalr r0, r31, 0
.Lfunc_end206:
	.size	pli_nolock, .Lfunc_end206-pli_nolock
                                        # -- End function
	.globl	pli_unlock                      # -- Begin function pli_unlock
	.p2align	2
	.type	pli_unlock,@function
pli_unlock:                             # @pli_unlock
# %bb.0:
	ldw r1, r3+72
	beq r1, r0, .LBB207_6
.LBB207_1:
	ldbu r1, r3+81
	andi r1, r1, 16
	bne r1, r0, .LBB207_6
.LBB207_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	add r5, r4, r0
	lui r7, %hi(.L.str.105)
	addi r7, r7, %lo(.L.str.105)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB207_5
.LBB207_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB207_4:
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
	bgt r1, r11, .LBB207_4
.LBB207_5:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB207_6:
	jalr r0, r31, 0
.Lfunc_end207:
	.size	pli_unlock, .Lfunc_end207-pli_unlock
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
	beq r1, r0, .LBB208_8
.LBB208_1:
	add r14, r6, r0
	add r12, r5, r0
	add r13, r4, r0
	ldw r15, r3+184
	ldw r1, r3+196
	beq r1, r0, .LBB208_3
.LBB208_2:
	add r16, r3, r0
	add r3, r1, r0
	jal r31, free
	add r3, r16, r0
	stw r16+196, r0
.LBB208_3:
	ldw r1, r3+80
	beq r14, r0, .LBB208_11
.LBB208_4:
	andi r1, r1, 256
	bne r1, r0, .LBB208_16
.LBB208_5:
	lui r7, %hi(.L.str.107)
	addi r7, r7, %lo(.L.str.107)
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
	ble r3, r11, .LBB208_34
.LBB208_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB208_7:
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
	bgt r3, r11, .LBB208_7
	jal r0, .LBB208_15
.LBB208_8:
	lui r7, %hi(.L.str.106)
	addi r7, r7, %lo(.L.str.106)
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
	ble r3, r11, .LBB208_34
.LBB208_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB208_10:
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
	bgt r3, r11, .LBB208_10
	jal r0, .LBB208_15
.LBB208_11:
	andi r1, r1, 64
	bne r1, r0, .LBB208_29
.LBB208_12:
	lui r7, %hi(.L.str.109)
	addi r7, r7, %lo(.L.str.109)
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
	ble r3, r11, .LBB208_34
.LBB208_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 52
.LBB208_14:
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
	bgt r3, r11, .LBB208_14
.LBB208_15:
	add r1, r13, r0
	jal r0, .LBB208_34
.LBB208_16:
	ldw r5, r15+4
	addi r4, r0, 1
	blt r5, r4, .LBB208_27
.LBB208_17:
	ldw r1, r15+0
	addi r7, r0, 32
	add r8, r0, r0
.LBB208_18:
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
	blt r10, r4, .LBB208_28
.LBB208_19:
	ldw lr, lr+0
	add r14, r0, r0
.LBB208_20:
	add r15, r7, r0
	bge r14, r9, .LBB208_23
.LBB208_21:
	add r15, lr, r14
	ldbu r15, r15+0
	add r16, r7, r0
	blt r14, r12, .LBB208_24
.LBB208_22:
	beq r15, r16, .LBB208_25
	jal r0, .LBB208_26
.LBB208_23:
	add r16, r7, r0
	bge r14, r12, .LBB208_22
.LBB208_24:
	add r16, r13, r14
	ldbu r16, r16+0
	bne r15, r16, .LBB208_26
.LBB208_25:
	addi r14, r14, 1
	bne r10, r14, .LBB208_20
	jal r0, .LBB208_28
.LBB208_26:
	sltu r9, r15, r16
	addi r10, r6, 1
	xor r10, r10, r8
	sub r9, r0, r9
	and r10, r10, r9
	xor r8, r8, r10
	xor r5, r5, r6
	and r5, r5, r9
	xor r5, r6, r5
	blt r8, r5, .LBB208_18
.LBB208_27:
	lui r14, %hi(onkey_s)
	stw r14+%lo(onkey_s), r13
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r12
	lui r7, %hi(.L.str.108)
	addi r7, r7, %lo(.L.str.108)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r11, r0
	jal r31, raise_io
	stw r14+%lo(onkey_s), r0
	jal r0, .LBB208_33
.LBB208_28:
	stw r3+188, r6
	jal r0, .LBB208_31
.LBB208_29:
	ldw r1, r3+188
	addi r6, r1, 1
	ldw r1, r15+4
	bge r6, r1, .LBB208_32
.LBB208_30:
	stw r3+188, r6
	ldw r1, r15+0
.LBB208_31:
	slli r3, r6, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB208_34
.LBB208_32:
	stw r3+188, r1
	addi r5, r0, 70
	add r4, r0, r0
	add r6, r11, r0
	add r7, r0, r0
	jal r31, raise_io
.LBB208_33:
	addi r1, r0, -1
.LBB208_34:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end208:
	.size	pli_read, .Lfunc_end208-pli_read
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
	bne r8, r5, .LBB209_2
.LBB209_1:
	ldw r1, r7+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB209_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	sgt r1, r8, r5
	sub r1, r0, r1
	andi r1, r1, 3
	xori r1, r1, 22
	ldw r4, r7+0
	ldw r9, r7+4
	slt r5, r8, r5
	lui r7, %hi(.L.str.111)
	addi r7, r7, %lo(.L.str.111)
	lui r8, %hi(.L.str.110)
	addi r8, r8, %lo(.L.str.110)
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
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end209:
	.size	pli_read_into, .Lfunc_end209-pli_read_into
                                        # -- End function
	.globl	pli_read_into_var               # -- Begin function pli_read_into_var
	.p2align	2
	.type	pli_read_into_var,@function
pli_read_into_var:                      # @pli_read_into_var
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	ldw r1, r3+184
	ldw r1, r1+0
	ldw r7, r3+188
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB210_2
.LBB210_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	lui r7, %hi(.L.str.112)
	addi r7, r7, %lo(.L.str.112)
	addi r4, r0, 5
	addi r5, r0, 21
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB210_3
.LBB210_2:
	sth sp+20, r1
	addi r1, sp, 20
	addi r5, r0, 2
	add r3, r4, r0
	add r12, r4, r0
	add r4, r1, r0
	jal r31, memcpy
	addi r3, r12, 2
	ldw r4, r11+8
	ldw r5, r11+12
	jal r31, memcpy
.LBB210_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end210:
	.size	pli_read_into_var, .Lfunc_end210-pli_read_into_var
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
	beq r1, r0, .LBB211_2
.LBB211_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+196
	jal r0, .LBB211_6
.LBB211_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.113)
	addi r7, r7, %lo(.L.str.113)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB211_5
.LBB211_3:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB211_4:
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
	bgt r1, r11, .LBB211_4
.LBB211_5:
	add r1, r0, r0
.LBB211_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end211:
	.size	pli_read_set, .Lfunc_end211-pli_read_set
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
.Lfunc_end212:
	.size	pli_read_keyto, .Lfunc_end212-pli_read_keyto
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
	beq r3, r0, .LBB213_2
.LBB213_1:
	jal r31, free
	stw r17+196, r0
.LBB213_2:
	lui r6, %hi(.L.str.114)
	addi r6, r6, %lo(.L.str.114)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB213_6
.LBB213_3:
	ldw r18, r17+200
	beq r18, r0, .LBB213_5
.LBB213_4:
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
.LBB213_5:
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
.LBB213_6:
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
.Lfunc_end213:
	.size	pli_write, .Lfunc_end213-pli_write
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
	beq r3, r0, .LBB214_3
.LBB214_1:
	addi r3, r0, 0
	sne r7, r4, r3
	andi r1, r1, 256
	seq r1, r1, r3
	xor r1, r7, r1
	beq r1, r0, .LBB214_6
.LBB214_2:
	addi r1, r0, 1
	jal r0, .LBB214_13
.LBB214_3:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.226)
	addi r3, r3, %lo(.L.str.226)
	lui r4, %hi(.L.str.225)
	addi r4, r4, %lo(.L.str.225)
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
	ble r1, r11, .LBB214_12
.LBB214_4:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB214_5:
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
	bgt r1, r11, .LBB214_5
	jal r0, .LBB214_12
.LBB214_6:
	beq r4, r0, .LBB214_8
.LBB214_7:
	lui r7, %hi(.L.str.227)
	addi r7, r7, %lo(.L.str.227)
	jal r0, .LBB214_9
.LBB214_8:
	ldbu r1, r6+0
	addi r3, r0, 87
	seq r1, r1, r3
	lui r3, %hi(.L.str.229)
	addi r3, r3, %lo(.L.str.229)
	lui r4, %hi(.L.str.228)
	addi r4, r4, %lo(.L.str.228)
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r7, r3, r1
.LBB214_9:
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB214_12
.LBB214_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB214_11:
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
	bgt r1, r11, .LBB214_11
.LBB214_12:
	add r1, r0, r0
.LBB214_13:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end214:
	.size	rec_out_check, .Lfunc_end214-rec_out_check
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
	beq r8, r0, .LBB215_13
.LBB215_1:
	addi r3, r0, 1
	blt r4, r3, .LBB215_14
.LBB215_2:
	ldw r5, r12+0
	addi r8, r0, 32
	add r13, r0, r0
.LBB215_3:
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
	blt r15, r3, .LBB215_12
.LBB215_4:
	ldw r16, r16+0
	add r17, r0, r0
.LBB215_5:
	add r18, r8, r0
	blt r17, r14, .LBB215_8
.LBB215_6:
	add r19, r8, r0
	blt r17, r7, .LBB215_9
.LBB215_7:
	beq r18, r19, .LBB215_10
	jal r0, .LBB215_11
.LBB215_8:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r8, r0
	bge r17, r7, .LBB215_7
.LBB215_9:
	add r19, r6, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB215_11
.LBB215_10:
	addi r17, r17, 1
	bne r15, r17, .LBB215_5
	jal r0, .LBB215_12
.LBB215_11:
	sltu r14, r18, r19
	addi r15, lr, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor r4, r4, lr
	and r4, r4, r14
	xor r4, lr, r4
	blt r13, r4, .LBB215_3
	jal r0, .LBB215_15
.LBB215_12:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r6
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r7
	lui r7, %hi(.L.str.230)
	addi r7, r7, %lo(.L.str.230)
	addi r4, r0, 4
	addi r5, r0, 52
	add r3, r11, r0
	add r6, r9, r0
	jal r31, raise_io
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB215_17
.LBB215_13:
	add r3, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
	ldw r1, r12+4
	addi r13, r1, -1
	jal r0, .LBB215_16
.LBB215_14:
	add r13, r0, r0
.LBB215_15:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r6, r0
	add r6, r7, r0
	add r7, r1, r0
	add r8, r10, r0
	jal r31, rec_add
.LBB215_16:
	stw r11+188, r13
	addi r1, r0, 1
	stw r11+192, r1
.LBB215_17:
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
.Lfunc_end215:
	.size	rec_put, .Lfunc_end215-rec_put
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
	lui r6, %hi(.L.str.115)
	addi r6, r6, %lo(.L.str.115)
	add r4, r8, r0
	add r5, r9, r0
	jal r31, rec_out_check
	beq r1, r0, .LBB216_18
.LBB216_1:
	ldw r1, r15+80
	andi r1, r1, 80
	addi r3, r0, 64
	bne r1, r3, .LBB216_9
.LBB216_2:
	ldw r18, r15+200
	beq r18, r0, .LBB216_4
.LBB216_3:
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
.LBB216_4:
	stw r20+%lo(io_line), r11
	addi r1, r0, 0
	sgt r1, r17, r1
	sub r1, r0, r1
	and r18, r17, r1
	add r1, r13, r18
	addi r3, r1, 1
	addi r4, r0, 1
	jal r31, calloc
	beq r1, r0, .LBB216_12
.LBB216_5:
	add r17, r1, r0
	stw r15+212, r0
	beq r12, r0, .LBB216_8
.LBB216_6:
	addi r3, r14, 1
	jal r31, malloc
	stw r15+212, r1
	beq r1, r0, .LBB216_15
.LBB216_7:
	add r3, r1, r0
	add r4, r16, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB216_8:
	stw r15+200, r17
	stw r15+204, r13
	stw r15+208, r18
	stw r15+216, r14
	stw r15+220, r12
	stw r15+224, r11
	add r1, r17, r13
	jal r0, .LBB216_19
.LBB216_9:
	lui r7, %hi(.L.str.116)
	addi r7, r7, %lo(.L.str.116)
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
	ble r1, r11, .LBB216_18
.LBB216_10:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB216_11:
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
	bgt r1, r11, .LBB216_11
	jal r0, .LBB216_18
.LBB216_12:
	lui r7, %hi(.L.str.117)
	addi r7, r7, %lo(.L.str.117)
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
	ble r1, r11, .LBB216_18
.LBB216_13:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB216_14:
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
	bgt r1, r11, .LBB216_14
	jal r0, .LBB216_18
.LBB216_15:
	add r3, r17, r0
	jal r31, free
	lui r7, %hi(.L.str.117)
	addi r7, r7, %lo(.L.str.117)
	addi r3, r0, 10
	addi r4, r0, 454
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	lui r12, %hi(on_n)
	ldw r3, r12+%lo(on_n)
	ble r3, r1, .LBB216_18
.LBB216_16:
	add r11, r1, r0
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB216_17:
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
	bgt r3, r11, .LBB216_17
	jal r0, .LBB216_19
.LBB216_18:
	add r1, r0, r0
.LBB216_19:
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
.Lfunc_end216:
	.size	pli_locate, .Lfunc_end216-pli_locate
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
	beq r6, r0, .LBB217_5
.LBB217_1:
	andi r1, r1, 64
	bne r1, r0, .LBB217_8
.LBB217_2:
	lui r7, %hi(.L.str.118)
	addi r7, r7, %lo(.L.str.118)
	addi r3, r0, 8
	addi r4, r0, 1009
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB217_14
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
	jal r0, .LBB217_14
.LBB217_5:
	lui r7, %hi(.L.str.106)
	addi r7, r7, %lo(.L.str.106)
	addi r3, r0, 8
	addi r4, r0, 1001
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB217_14
.LBB217_6:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB217_7:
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
	bgt r1, r11, .LBB217_7
	jal r0, .LBB217_14
.LBB217_8:
	ldw r1, r3+196
	beq r1, r0, .LBB217_10
.LBB217_9:
	add r11, r3, r0
	add r3, r1, r0
	add r12, r5, r0
	add r13, r4, r0
	jal r31, free
	add r4, r13, r0
	add r3, r11, r0
	add r5, r12, r0
	stw r11+196, r0
.LBB217_10:
	addi r1, r0, 1
	blt r4, r1, .LBB217_14
.LBB217_11:
	ldw r6, r3+184
	ldw r6, r6+4
	ldw r7, r3+188
	addi r7, r7, 1
	addi r4, r4, 1
.LBB217_12:
	bge r7, r6, .LBB217_15
.LBB217_13:
	stw r3+188, r7
	addi r7, r7, 1
	addi r4, r4, -1
	bgt r4, r1, .LBB217_12
.LBB217_14:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB217_15:
	stw r3+188, r6
	addi r1, r0, 70
	add r4, r0, r0
	add r6, r5, r0
	add r5, r1, r0
	add r7, r0, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, raise_io
.Lfunc_end217:
	.size	pli_read_ignore, .Lfunc_end217-pli_read_ignore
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
	bne r1, r0, .LBB218_4
.LBB218_1:
	lui r7, %hi(.L.str.119)
	addi r7, r7, %lo(.L.str.119)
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
	ble r1, r11, .LBB218_29
.LBB218_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB218_3:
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
	bgt r1, r11, .LBB218_3
	jal r0, .LBB218_29
.LBB218_4:
	add r11, r5, r0
	beq r9, r0, .LBB218_17
.LBB218_5:
	ldw r1, r3+184
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB218_16
.LBB218_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB218_7:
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
	blt r15, r9, .LBB218_20
.LBB218_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB218_9:
	add r18, r12, r0
	blt r17, r14, .LBB218_12
.LBB218_10:
	add r19, r12, r0
	blt r17, r8, .LBB218_13
.LBB218_11:
	beq r18, r19, .LBB218_14
	jal r0, .LBB218_15
.LBB218_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB218_11
.LBB218_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB218_15
.LBB218_14:
	addi r17, r17, 1
	bne r15, r17, .LBB218_9
	jal r0, .LBB218_20
.LBB218_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB218_7
.LBB218_16:
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	lui r7, %hi(.L.str.108)
	addi r7, r7, %lo(.L.str.108)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r10, r0
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB218_29
.LBB218_17:
	ldw r5, r3+188
	blt r5, r0, .LBB218_23
.LBB218_18:
	ldw r1, r3+184
	ldw r7, r1+4
	bge r5, r7, .LBB218_23
.LBB218_19:
	ldw r1, r1+0
.LBB218_20:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB218_26
.LBB218_21:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB218_30
.LBB218_22:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB218_28
.LBB218_23:
	lui r7, %hi(.L.str.120)
	addi r7, r7, %lo(.L.str.120)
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
	ble r1, r11, .LBB218_29
.LBB218_24:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB218_25:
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
	bgt r1, r11, .LBB218_25
	jal r0, .LBB218_29
.LBB218_26:
	ldw r4, r3+196
	beq r4, r0, .LBB218_28
.LBB218_27:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB218_28:
	addi r1, r0, 1
	stw r3+192, r1
.LBB218_29:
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
.LBB218_30:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.87)
	addi r4, r4, %lo(.L.str.87)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end218:
	.size	pli_rewrite, .Lfunc_end218-pli_rewrite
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
	bne r1, r0, .LBB219_4
.LBB219_1:
	lui r1, %hi(.L.str.121)
	addi r1, r1, %lo(.L.str.121)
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
	ble r1, r11, .LBB219_27
.LBB219_2:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB219_3:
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
	bgt r1, r11, .LBB219_3
	jal r0, .LBB219_27
.LBB219_4:
	ldw r11, r3+184
	beq r6, r0, .LBB219_18
.LBB219_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB219_16
.LBB219_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB219_7:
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
	blt r14, r6, .LBB219_17
.LBB219_8:
	add r15, r0, r0
.LBB219_9:
	add r16, r10, r0
	bge r15, r13, .LBB219_12
.LBB219_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB219_13
.LBB219_11:
	beq r16, r17, .LBB219_14
	jal r0, .LBB219_15
.LBB219_12:
	add r17, r10, r0
	bge r15, r5, .LBB219_11
.LBB219_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB219_15
.LBB219_14:
	addi r15, r15, 1
	bne r14, r15, .LBB219_9
	jal r0, .LBB219_17
.LBB219_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB219_7
.LBB219_16:
	lui r11, %hi(onkey_s)
	stw r11+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	lui r1, %hi(.L.str.108)
	addi r1, r1, %lo(.L.str.108)
	addi r4, r0, 4
	addi r5, r0, 51
	add r6, r7, r0
	add r7, r1, r0
	jal r31, raise_io
	stw r11+%lo(onkey_s), r0
	jal r0, .LBB219_27
.LBB219_17:
	add r13, r3, r0
	jal r0, .LBB219_21
.LBB219_18:
	ldw r12, r3+188
	blt r12, r0, .LBB219_24
.LBB219_19:
	ldw r1, r11+4
	bge r12, r1, .LBB219_24
.LBB219_20:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB219_21:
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
	blt r1, r12, .LBB219_23
.LBB219_22:
	addi r1, r1, -1
	stw r13+188, r1
.LBB219_23:
	addi r1, r0, 1
	stw r13+192, r1
	jal r0, .LBB219_27
.LBB219_24:
	lui r1, %hi(.L.str.122)
	addi r1, r1, %lo(.L.str.122)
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
	ble r1, r11, .LBB219_27
.LBB219_25:
	lui r13, %hi(on_st)
	addi r14, r0, 52
.LBB219_26:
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
	bgt r1, r11, .LBB219_26
.LBB219_27:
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
.Lfunc_end219:
	.size	pli_delete, .Lfunc_end219-pli_delete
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
	blt r5, r4, .LBB220_6
.LBB220_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 52
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB220_2:
	ldw r7, r4+-40
	beq r7, r6, .LBB220_4
.LBB220_3:
	addi r4, r4, -52
	addi r5, r5, -1
	bge r5, r6, .LBB220_2
	jal r0, .LBB220_6
.LBB220_4:
	ldw r5, r4+0
	beq r5, r0, .LBB220_6
.LBB220_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB220_7
.LBB220_6:
	add r4, r0, r0
.LBB220_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end220:
	.size	pli_onkey, .Lfunc_end220-pli_onkey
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
	bgtu r1, r3, .LBB221_3
.LBB221_1:
	lui r4, %hi(.L.str.149)
	addi r4, r4, %lo(.L.str.149)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB221_3
.LBB221_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB221_4
.LBB221_3:
	add r3, r12, r0
.LBB221_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB221_6
.LBB221_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.125)
	addi r4, r4, %lo(.L.str.125)
	lui r5, %hi(.L.str.51)
	addi r5, r5, %lo(.L.str.51)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB221_7
.LBB221_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.124)
	addi r5, r5, %lo(.L.str.124)
	lui r6, %hi(.L.str.100)
	addi r6, r6, %lo(.L.str.100)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.96)
	addi r5, r5, %lo(.L.str.96)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB221_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end221:
	.size	open_dataset, .Lfunc_end221-open_dataset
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
	beq r1, r0, .LBB222_18
.LBB222_1:
	add r15, r1, r0
	addi r11, r0, 1
	addi r18, r0, -1
	addi r19, r0, 32
	addi r20, r0, 80
	addi r21, r0, 13
	addi r22, r0, 79
	addi r23, r0, 10
.LBB222_2:
	add r3, r13, r0
	jal r31, getc
	beq r1, r18, .LBB222_17
.LBB222_3:
	add r16, r1, r0
	add r24, r0, r0
	jal r0, .LBB222_6
.LBB222_4:
	add r17, r15, r0
.LBB222_5:
	add r1, r17, r24
	stb r1+0, r16
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	add r15, r17, r0
	add r24, r25, r0
.LBB222_6:
	beq r16, r18, .LBB222_10
.LBB222_7:
	beq r16, r23, .LBB222_10
.LBB222_8:
	addi r25, r24, 1
	blt r25, r14, .LBB222_4
.LBB222_9:
	slli r14, r14, 1
	add r3, r15, r0
	add r4, r14, r0
	jal r31, realloc
	add r17, r1, r0
	bne r1, r0, .LBB222_5
	jal r0, .LBB222_16
.LBB222_10:
	beq r24, r0, .LBB222_12
.LBB222_11:
	addi r1, r24, -1
	add r3, r15, r24
	ldbu r3, r3+-1
	seq r3, r3, r21
	xor r1, r1, r24
	sub r3, r0, r3
	and r1, r1, r3
	xor r8, r24, r1
	ble r8, r22, .LBB222_13
	jal r0, .LBB222_15
.LBB222_12:
	add r8, r0, r0
.LBB222_13:
	addi r1, r8, 1
	add r3, r15, r8
	stb r3+0, r19
	add r8, r1, r0
	bne r1, r20, .LBB222_13
.LBB222_14:
	add r8, r20, r0
.LBB222_15:
	ldw r3, r12+184
	ldw r4, r3+4
	add r5, r0, r0
	add r6, r0, r0
	add r7, r15, r0
	jal r31, rec_add
	bne r16, r18, .LBB222_2
	jal r0, .LBB222_17
.LBB222_16:
	add r11, r0, r0
.LBB222_17:
	add r3, r15, r0
	jal r31, free
	jal r0, .LBB222_19
.LBB222_18:
	add r11, r0, r0
.LBB222_19:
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
.Lfunc_end222:
	.size	card_load, .Lfunc_end222-card_load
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
.LBB223_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB223_7
.LBB223_2:
	beq r16, r20, .LBB223_21
.LBB223_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_21
.LBB223_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_21
.LBB223_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_21
.LBB223_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB223_15
.LBB223_7:
	beq r16, r20, .LBB223_21
.LBB223_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_21
.LBB223_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB223_18
.LBB223_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB223_18
.LBB223_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_18
.LBB223_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_18
.LBB223_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_18
.LBB223_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB223_18
.LBB223_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB223_19
.LBB223_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB223_19
.LBB223_17:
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
	jal r0, .LBB223_1
.LBB223_18:
	add r16, r14, r0
	jal r0, .LBB223_20
.LBB223_19:
	add r3, r14, r0
	jal r31, free
.LBB223_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB223_21:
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
.Lfunc_end223:
	.size	rec_load, .Lfunc_end223-rec_load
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
	bne r5, r3, .LBB224_3
.LBB224_1:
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
	beq r1, r0, .LBB224_8
.LBB224_2:
	ldw r5, r11+4
.LBB224_3:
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
	beq r15, r0, .LBB224_6
.LBB224_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB224_8
.LBB224_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB224_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB224_8
.LBB224_7:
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
.LBB224_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.123)
	addi r4, r4, %lo(.L.str.123)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end224:
	.size	rec_add, .Lfunc_end224-rec_add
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
	blt r14, r15, .LBB225_38
.LBB225_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB225_3
.LBB225_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB225_34
.LBB225_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB225_6
.LBB225_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB225_4
.LBB225_5:
	ldw r1, sp+124
	jal r0, .LBB225_7
.LBB225_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB225_15
.LBB225_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB225_12
.LBB225_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB225_11
.LBB225_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB225_8
.LBB225_10:
	addi r1, r3, 1
	jal r0, .LBB225_14
.LBB225_11:
	addi r1, r1, 1
	jal r0, .LBB225_15
.LBB225_12:
	add r1, r3, r0
	bne r3, r0, .LBB225_15
.LBB225_13:
	add r1, r0, r0
.LBB225_14:
	stw sp+120, r0
.LBB225_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB225_18
.LBB225_16:
	stw sp+28, r0
.LBB225_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB225_18:
	bne r1, r23, .LBB225_22
.LBB225_19:
	add r3, r24, r0
	blt r23, r15, .LBB225_24
.LBB225_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB225_23
.LBB225_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB225_20
	jal r0, .LBB225_24
.LBB225_22:
	bge r1, r23, .LBB225_24
	jal r0, .LBB225_2
.LBB225_23:
	bltu r4, r5, .LBB225_2
.LBB225_24:
	blt r1, r15, .LBB225_33
.LBB225_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB225_28
.LBB225_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB225_27:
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
	beq r1, r3, .LBB225_30
.LBB225_28:
	blt r3, r23, .LBB225_26
.LBB225_29:
	add r5, r0, r0
	jal r0, .LBB225_27
.LBB225_30:
	stw sp+32, r1
.LBB225_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB225_17
.LBB225_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB225_31
	jal r0, .LBB225_16
.LBB225_33:
	stw sp+32, r1
	bne r1, r0, .LBB225_17
	jal r0, .LBB225_16
.LBB225_34:
	ldw r14, r12+4
	blt r14, r15, .LBB225_38
.LBB225_35:
	addi r1, r12, 11
.LBB225_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB225_40
.LBB225_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB225_36
	jal r0, .LBB225_39
.LBB225_38:
	bne r14, r0, .LBB225_40
.LBB225_39:
	stw r12+0, r0
.LBB225_40:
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
.Lfunc_end225:
	.size	mag_divmod, .Lfunc_end225-mag_divmod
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
	blt r1, r3, .LBB226_2
.LBB226_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB226_2:
	addi r1, r0, 15
	blt r16, r1, .LBB226_8
.LBB226_3:
	lui r3, %hi(pli_files)
	addi r3, r3, %lo(pli_files)
.LBB226_4:
	ldw r1, r3+0
	beq r1, r0, .LBB226_8
.LBB226_5:
	addi r4, r1, 236
	addi r3, r1, 244
	bgtu r4, r16, .LBB226_4
.LBB226_6:
	bleu r3, r16, .LBB226_4
.LBB226_7:
	sub r4, r16, r4
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 88
	lui r4, %hi(.L.str.141)
	addi r4, r4, %lo(.L.str.141)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB226_13
	jal r0, .LBB226_14
.LBB226_8:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 11
	beq r16, r1, .LBB226_11
.LBB226_9:
	addi r1, r16, -15
	addi r4, r0, -15
	bleu r1, r4, .LBB226_11
.LBB226_10:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.145)
	addi r4, r4, %lo(.L.str.145)
	jal r0, .LBB226_12
.LBB226_11:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.144)
	addi r4, r4, %lo(.L.str.144)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.143)
	addi r4, r4, %lo(.L.str.143)
.LBB226_12:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB226_14
.LBB226_13:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.142)
	addi r4, r4, %lo(.L.str.142)
	add r5, r11, r0
	jal r31, fprintf
.LBB226_14:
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
.Lfunc_end226:
	.size	comment, .Lfunc_end226-comment
                                        # -- End function
	.p2align	2                               # -- Begin function dec_to_dbl
	.type	dec_to_dbl,@function
dec_to_dbl:                             # @dec_to_dbl
# %bb.0:
	addi sp, sp, -128
	stw sp+0, lr
	stw sp+124, r11
	ldw r1, r3+0
	beq r1, r0, .LBB227_5
.LBB227_1:
	addi r1, r0, 45
	stb sp+28, r1
	addi r5, r0, 1
	ldw r4, r3+4
	beq r4, r0, .LBB227_6
.LBB227_2:
	addi r1, r0, 1
	blt r4, r1, .LBB227_7
.LBB227_3:
	add r1, r5, r4
	addi r6, sp, 28
	or  r5, r6, r5
	addi r6, r3, 11
.LBB227_4:
	addi r7, r4, -1
	add r4, r6, r4
	ldbu r4, r4+0
	addi r4, r4, 48
	stb r5+0, r4
	addi r5, r5, 1
	add r4, r7, r0
	bne r7, r0, .LBB227_4
	jal r0, .LBB227_8
.LBB227_5:
	add r5, r0, r0
	ldw r4, r3+4
	bne r4, r0, .LBB227_2
.LBB227_6:
	addi r1, r5, 1
	addi r4, sp, 28
	or  r4, r4, r5
	addi r5, r0, 48
	stb r4+0, r5
	jal r0, .LBB227_8
.LBB227_7:
	add r1, r5, r0
.LBB227_8:
	addi r11, sp, 28
	add r1, r11, r1
	ldw r3, r3+8
	sub r5, r0, r3
	lui r4, %hi(.L.str.176)
	addi r4, r4, %lo(.L.str.176)
	add r3, r1, r0
	jal r31, sprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end227:
	.size	dec_to_dbl, .Lfunc_end227-dec_to_dbl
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
	ble r5, r7, .LBB228_2
.LBB228_1:
	addi r1, r0, 1
	jal r0, .LBB228_3
.LBB228_2:
	addi r1, r8, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r9, r0, 0
	sne r1, r1, r9
.LBB228_3:
	stw sp+52, r1
	addi r9, r8, 1040
	add r9, r3, r9
	ldw r9, r9+0
	beq r9, r0, .LBB228_119
.LBB228_4:
	addi r8, r8, 1024
	add r8, r3, r8
	ldw r12, r8+0
	addi r14, r0, 1
	blt r12, r14, .LBB228_126
.LBB228_5:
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
	lui lr, %hi(.L.str.174)
	addi lr, lr, %lo(.L.str.174)
	lui r11, %hi(.L.str.175)
	addi r11, r11, %lo(.L.str.175)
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
	jal r0, .LBB228_9
.LBB228_6:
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
.LBB228_7:
	addi r23, r23, 1
.LBB228_8:
	ldw r12, r8+0
	addi r21, r21, -1
	addi r17, r17, 136
	addi r18, r18, 136
	bge r25, r12, .LBB228_126
.LBB228_9:
	add fp, r25, r0
	mul lr, r25, r19
	add r28, r3, lr
	ldbu r27, r28+0
	addi r11, r27, -36
	addi r25, r25, 1
	bgtu r11, r20, .LBB228_69
.LBB228_10:
	slli r13, r11, 2
	lui lr, %hi(.LJTI228_0)
	addi lr, lr, %lo(.LJTI228_0)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB228_11:
	add r26, r3, r0
	add r16, r12, r0
	add lr, r0, r0
.LBB228_12:
	ldbu r15, r26+0
	seq r15, r15, r27
	add lr, lr, r15
	addi r16, r16, -1
	addi r26, r26, 136
	bne r16, r0, .LBB228_12
.LBB228_13:
	addi r26, r0, 1
	bne lr, r26, .LBB228_22
.LBB228_14:
	addi r11, r0, 36
	addi lr, r0, 44
	bgt r27, lr, .LBB228_29
.LBB228_15:
	addi lr, r0, 40
	beq r27, lr, .LBB228_32
.LBB228_16:
	addi r12, r0, 43
	add lr, r11, r0
	bne r27, r12, .LBB228_33
.LBB228_17:
	ldw lr, sp+36
	jal r0, .LBB228_33
.LBB228_18:
	beq r9, r0, .LBB228_38
.LBB228_19:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB228_38
.LBB228_20:
	slli r9, r9, 2
	lui lr, %hi(.LJTI228_5)
	addi lr, lr, %lo(.LJTI228_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB228_21:
	ldw r9, sp+40
	jal r0, .LBB228_37
.LBB228_22:
	addi lr, r0, 47
	bgtu r11, lr, .LBB228_69
.LBB228_23:
	lui lr, %hi(.LJTI228_1)
	addi lr, lr, %lo(.LJTI228_1)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB228_24:
	add lr, fp, r0
	add r16, r3, r0
	beq fp, r0, .LBB228_27
.LBB228_25:
	ldbu r15, r16+0
	beq r15, r27, .LBB228_55
.LBB228_26:
	addi r16, r16, 136
	addi lr, lr, -1
	bne lr, r0, .LBB228_25
.LBB228_27:
	addi r9, r23, 1
	add lr, r6, r23
	addi r11, r0, 32
	stb lr+0, r11
	add r23, r9, r0
	add r9, r26, r0
	add r24, r27, r0
	jal r0, .LBB228_8
.LBB228_28:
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
	jal r0, .LBB228_111
.LBB228_29:
	addi r12, r0, 45
	ldw lr, sp+48
	beq r27, r12, .LBB228_33
.LBB228_30:
	addi r12, r0, 83
	add lr, r11, r0
	bne r27, r12, .LBB228_33
.LBB228_31:
	ldw lr, sp+32
	jal r0, .LBB228_33
.LBB228_32:
	ldw lr, sp+40
.LBB228_33:
	addi r11, r23, 1
	add r12, r6, r23
	stb r12+0, lr
	add r23, r11, r0
	jal r0, .LBB228_8
.LBB228_34:
	ldw r9, sp+36
	jal r0, .LBB228_37
.LBB228_35:
	ldw r9, sp+32
	jal r0, .LBB228_37
.LBB228_36:
	ldw r9, sp+48
.LBB228_37:
	add lr, r6, r23
	stb lr+-1, r9
.LBB228_38:
	add r9, r4, r22
	ldb r13, r9+0
	add r11, r6, r23
	stb r11+0, r13
	addi r23, r23, 1
	addi r22, r22, 1
	addi r9, r27, -73
	addi lr, r0, 16
	bgtu r9, lr, .LBB228_47
.LBB228_39:
	slli r9, r9, 2
	lui lr, %hi(.LJTI228_6)
	addi lr, lr, %lo(.LJTI228_6)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r0, r0
	jalr r0, lr, 0
.LBB228_40:
	addi r9, r0, 84
	bne r27, r9, .LBB228_42
.LBB228_41:
	add r9, r1, r13
	ldbu r13, r9+-48
	jal r0, .LBB228_44
.LBB228_42:
	addi r9, r0, -1
	sgt r9, r5, r9
	addi lr, r0, 73
	seq lr, r27, lr
	and r9, r9, lr
	bne r9, r0, .LBB228_41
.LBB228_43:
	addi r9, r0, 82
	seq r9, r27, r9
	ldw lr, sp+44
	and r9, lr, r9
	bne r9, r0, .LBB228_41
.LBB228_44:
	stb r11+0, r13
	add r9, r0, r0
	jal r0, .LBB228_8
.LBB228_45:
	addi r9, r0, 48
	bne r13, r9, .LBB228_47
.LBB228_46:
	addi r9, r0, 32
	stb r11+0, r9
.LBB228_47:
	add r9, r0, r0
	jal r0, .LBB228_8
.LBB228_48:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB228_38
.LBB228_49:
	add r9, r6, r23
	add lr, r0, r0
.LBB228_50:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB228_50
.LBB228_51:
	blt r12, r14, .LBB228_38
.LBB228_52:
	addi lr, r11, 1
	add r12, r0, r0
.LBB228_53:
	add r13, lr, r12
	ldbu r13, r13+0
	add r16, r9, r12
	stb r16+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB228_53
.LBB228_54:
	add r23, r23, r12
	jal r0, .LBB228_38
.LBB228_55:
	addi lr, r0, 50
	bgtu r11, lr, .LBB228_69
.LBB228_56:
	lui lr, %hi(.LJTI228_2)
	addi lr, lr, %lo(.LJTI228_2)
	add lr, lr, r13
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB228_57:
	add r16, r4, r22
	ldbu r11, r16+0
	beq r9, r0, .LBB228_109
.LBB228_58:
	andi r9, r11, 255
	addi lr, r0, 48
	bne r9, lr, .LBB228_85
.LBB228_59:
	addi r9, r0, 1
	addi r11, r0, 32
	jal r0, .LBB228_110
.LBB228_60:
	bge r25, r12, .LBB228_76
.LBB228_61:
	add r11, r12, r21
	add r16, r17, r0
	add r13, r0, r0
.LBB228_62:
	ldbu lr, r16+0
	addi r12, r0, 62
	seq lr, lr, r12
	sub lr, r0, lr
	xori r12, r13, 1
	and lr, r12, lr
	xor r13, r13, lr
	addi r11, r11, -1
	addi r16, r16, 136
	bne r11, r0, .LBB228_62
.LBB228_63:
	beq r13, r0, .LBB228_76
.LBB228_64:
	ldw r7, r28+132
	addi r24, r0, 60
	blt r7, r14, .LBB228_68
.LBB228_65:
	add r7, r6, r23
	add r9, r0, r0
.LBB228_66:
	add lr, r7, r9
	addi r11, r0, 32
	stb lr+0, r11
	addi r9, r9, 1
	ldw lr, r28+132
	blt r9, lr, .LBB228_66
.LBB228_67:
	add r23, r23, r9
.LBB228_68:
	add r9, r14, r0
	add r7, fp, r0
	jal r0, .LBB228_8
.LBB228_69:
	addi lr, r27, -67
	andi lr, lr, 255
	addi r11, r0, 1
	bgtu lr, r11, .LBB228_82
.LBB228_70:
	add lr, r6, r23
	blt r5, r11, .LBB228_88
.LBB228_71:
	addi r11, r0, 32
	stb lr+0, r11
	jal r0, .LBB228_91
.LBB228_72:
	beq r9, r0, .LBB228_96
.LBB228_73:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB228_96
.LBB228_74:
	slli r9, r9, 2
	lui lr, %hi(.LJTI228_3)
	addi lr, lr, %lo(.LJTI228_3)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB228_75:
	ldw r9, sp+40
	jal r0, .LBB228_95
.LBB228_76:
	ldw lr, r28+132
	blt lr, r14, .LBB228_8
.LBB228_77:
	add r11, r6, r23
	add r13, r0, r0
	jal r0, .LBB228_80
.LBB228_78:
	add lr, r18, r13
	ldbu lr, lr+0
.LBB228_79:
	add r12, r11, r13
	stb r12+0, lr
	addi r13, r13, 1
	ldw lr, r28+132
	bge r13, lr, .LBB228_84
.LBB228_80:
	beq r9, r0, .LBB228_78
.LBB228_81:
	addi lr, r0, 32
	jal r0, .LBB228_79
.LBB228_82:
	addi lr, r0, 41
	bne r27, lr, .LBB228_8
.LBB228_83:
	addi lr, r23, 1
	add r11, r6, r23
	ldw r12, sp+28
	stb r11+0, r12
	add r23, lr, r0
	jal r0, .LBB228_8
.LBB228_84:
	add r23, r23, r13
	jal r0, .LBB228_8
.LBB228_85:
	andi r9, r24, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB228_108
.LBB228_86:
	slli r9, r9, 2
	lui lr, %hi(.LJTI228_4)
	addi lr, lr, %lo(.LJTI228_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r24, r0
	jalr r0, lr, 0
.LBB228_87:
	ldw r9, sp+40
	jal r0, .LBB228_107
.LBB228_88:
	addi r11, r0, 67
	bne r27, r11, .LBB228_90
.LBB228_89:
	stb lr+0, r11
	addi r11, r0, 82
	jal r0, .LBB228_91
.LBB228_90:
	addi r11, r0, 68
	stb lr+0, r11
	addi r11, r0, 66
.LBB228_91:
	stb lr+1, r11
	addi r23, r23, 2
	jal r0, .LBB228_8
.LBB228_92:
	ldw r9, sp+36
	jal r0, .LBB228_95
.LBB228_93:
	ldw r9, sp+32
	jal r0, .LBB228_95
.LBB228_94:
	ldw r9, sp+48
.LBB228_95:
	add lr, r6, r23
	stb lr+-1, r9
.LBB228_96:
	andi r9, r24, 255
	sgtu lr, r9, r14
	sub lr, r0, lr
	xori r9, r9, 1
	and r9, r9, lr
	xori r24, r9, 1
	add r9, r0, r0
	jal r0, .LBB228_8
.LBB228_97:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	blt r9, r14, .LBB228_96
.LBB228_98:
	add r9, r6, r23
	add lr, r0, r0
.LBB228_99:
	add r12, r9, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB228_99
.LBB228_100:
	blt r12, r14, .LBB228_96
.LBB228_101:
	addi lr, r11, 1
	add r12, r0, r0
.LBB228_102:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB228_102
.LBB228_103:
	add r23, r23, r12
	jal r0, .LBB228_96
.LBB228_104:
	ldw r9, sp+36
	jal r0, .LBB228_107
.LBB228_105:
	ldw r9, sp+32
	jal r0, .LBB228_107
.LBB228_106:
	ldw r9, sp+48
.LBB228_107:
	add lr, r6, r23
	stb lr+-1, r9
.LBB228_108:
	ldbu r11, r16+0
.LBB228_109:
	add r9, r0, r0
.LBB228_110:
	add lr, r6, r23
	stb lr+0, r11
.LBB228_111:
	addi r22, r22, 1
	jal r0, .LBB228_7
.LBB228_112:
	mul r9, r7, r19
	add r11, r3, r9
	ldw r9, r11+132
	sub r23, r23, r9
	addi r13, r0, 1
	blt r9, r13, .LBB228_108
.LBB228_113:
	add r9, r6, r23
	add lr, r0, r0
.LBB228_114:
	add r12, r9, lr
	addi r15, r0, 32
	stb r12+0, r15
	addi lr, lr, 1
	ldw r12, r11+132
	blt lr, r12, .LBB228_114
.LBB228_115:
	blt r12, r13, .LBB228_108
.LBB228_116:
	addi lr, r11, 1
	add r12, r0, r0
.LBB228_117:
	add r13, lr, r12
	ldbu r13, r13+0
	add r15, r9, r12
	stb r15+0, r13
	addi r12, r12, 1
	ldw r13, r11+132
	blt r12, r13, .LBB228_117
.LBB228_118:
	add r23, r23, r12
	jal r0, .LBB228_108
.LBB228_119:
	addi r9, r8, 1028
	add r9, r3, r9
	ldw r10, r9+0
	addi r9, r0, 1
	blt r10, r9, .LBB228_123
.LBB228_120:
	addi lr, r0, 48
	add r12, r4, r0
	add r11, r9, r0
.LBB228_121:
	ldbu r13, r12+0
	seq r13, r13, lr
	sub r13, r0, r13
	and r11, r11, r13
	addi r10, r10, -1
	addi r12, r12, 1
	bne r10, r0, .LBB228_121
.LBB228_122:
	beq r11, r0, .LBB228_4
.LBB228_123:
	addi r4, r8, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r9, .LBB228_126
.LBB228_124:
	addi r5, r8, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB228_125:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB228_125
.LBB228_126:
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
.Lfunc_end228:
	.size	pic_edit, .Lfunc_end228-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI228_0,@object
.LJTI228_0:
	.word	.LBB228_11
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_11
	.word	.LBB228_69
	.word	.LBB228_28
	.word	.LBB228_11
	.word	.LBB228_6
	.word	.LBB228_11
	.word	.LBB228_6
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_18
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_60
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_18
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_18
	.word	.LBB228_11
	.word	.LBB228_18
	.word	.LBB228_69
	.word	.LBB228_72
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_18
	.word	.LBB228_28
	.size	.LJTI228_0, 220
	.type	.LJTI228_1,@object
.LJTI228_1:
	.word	.LBB228_24
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_24
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_24
	.word	.LBB228_6
	.word	.LBB228_24
	.word	.LBB228_6
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_60
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_24
	.size	.LJTI228_1, 192
	.type	.LJTI228_2,@object
.LJTI228_2:
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_6
	.word	.LBB228_57
	.word	.LBB228_6
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_60
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_6
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_57
	.word	.LBB228_69
	.word	.LBB228_69
	.word	.LBB228_72
	.size	.LJTI228_2, 204
	.type	.LJTI228_3,@object
.LJTI228_3:
	.word	.LBB228_95
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_75
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_92
	.word	.LBB228_96
	.word	.LBB228_94
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_97
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_96
	.word	.LBB228_93
	.size	.LJTI228_3, 192
	.type	.LJTI228_4,@object
.LJTI228_4:
	.word	.LBB228_107
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_87
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_104
	.word	.LBB228_108
	.word	.LBB228_106
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_112
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_108
	.word	.LBB228_105
	.size	.LJTI228_4, 192
	.type	.LJTI228_5,@object
.LJTI228_5:
	.word	.LBB228_37
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_21
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_34
	.word	.LBB228_38
	.word	.LBB228_36
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_48
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_38
	.word	.LBB228_35
	.size	.LJTI228_5, 192
	.type	.LJTI228_6,@object
.LJTI228_6:
	.word	.LBB228_40
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_40
	.word	.LBB228_8
	.word	.LBB228_40
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_8
	.word	.LBB228_45
	.size	.LJTI228_6, 68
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
	bne r3, r0, .LBB229_2
.LBB229_1:
	ldw r1, r11+0
	add r1, r1, r12
	stw r11+0, r1
	addi r1, r0, 1
.LBB229_2:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end229:
	.size	sort_kw, .Lfunc_end229-sort_kw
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
	lui r13, %hi(.L.str.210)
	addi r13, r13, %lo(.L.str.210)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB230_6
.LBB230_1:
	ldw r3, r11+0
	lui r13, %hi(.L.str.192)
	addi r13, r13, %lo(.L.str.192)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB230_6
.LBB230_2:
	ldw r3, r11+0
	lui r13, %hi(.L.str.211)
	addi r13, r13, %lo(.L.str.211)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB230_6
.LBB230_3:
	ldw r3, r11+0
	lui r13, %hi(.L.str.212)
	addi r13, r13, %lo(.L.str.212)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB230_6
.LBB230_4:
	ldw r3, r11+0
	lui r13, %hi(.L.str.213)
	addi r13, r13, %lo(.L.str.213)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	beq r1, r0, .LBB230_6
.LBB230_5:
	ldw r3, r11+0
	lui r13, %hi(.L.str.214)
	addi r13, r13, %lo(.L.str.214)
	addi r5, r0, 2
	add r4, r13, r0
	jal r31, strncmp
	add r3, r1, r0
	add r1, r0, r0
	bne r3, r0, .LBB230_7
.LBB230_6:
	ldbu r1, r13+0
	stb r12+0, r1
	ldbu r1, r13+1
	stb r12+1, r1
	stb r12+2, r0
	ldw r1, r11+0
	addi r1, r1, 2
	stw r11+0, r1
	addi r1, r0, 1
.LBB230_7:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end230:
	.size	sort_fmt, .Lfunc_end230-sort_fmt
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
	beq r7, r0, .LBB231_10
.LBB231_1:
	addi r1, r0, 1
	blt r6, r1, .LBB231_19
.LBB231_2:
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
	jal r0, .LBB231_4
.LBB231_3:
	seq r13, r12, r8
	seq r12, r12, r9
	or  r13, r13, r12
	add r14, lr, r0
	addi r10, r10, 1
	beq r6, r10, .LBB231_32
.LBB231_4:
	add lr, r5, r10
	addi r12, lr, -4
	xor lr, lr, r12
	and lr, lr, r7
	xor lr, r12, lr
	blt lr, r0, .LBB231_7
.LBB231_5:
	ldw r12, r3+1084
	add r12, r12, r4
	ldw r12, r12+0
	bge lr, r12, .LBB231_7
.LBB231_6:
	ldw r12, r3+1080
	add r12, r12, r4
	ldw r12, r12+0
	add lr, r12, lr
	ldbu r12, lr+0
	jal r0, .LBB231_8
.LBB231_7:
	add r12, r0, r0
.LBB231_8:
	srli r15, r12, 4
	addi lr, r14, 1
	addi r16, sp, 28
	add r16, r16, r14
	stb r16+0, r15
	andi r12, r12, 15
	bge r10, r1, .LBB231_3
.LBB231_9:
	addi r14, r14, 2
	addi r15, sp, 28
	add lr, r15, lr
	stb lr+0, r12
	addi r10, r10, 1
	bne r6, r10, .LBB231_4
	jal r0, .LBB231_32
.LBB231_10:
	addi r7, r0, 1
	blt r6, r7, .LBB231_19
.LBB231_11:
	ldw r9, r3+1052
	addi r6, r6, -1
	beq r6, r0, .LBB231_20
.LBB231_12:
	addi r1, r0, 0
	seq r1, r9, r1
	sub r10, r0, r1
	slli lr, r4, 2
	addi r12, r0, 9
	addi r14, r0, 45
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
	jal r0, .LBB231_15
.LBB231_13:
	andi r15, r16, 255
	seq r15, r15, r14
	sub r15, r0, r15
	xori r16, r13, 1
	and r15, r16, r15
	xor r13, r13, r15
.LBB231_14:
	addi r8, r8, 1
	beq r6, r8, .LBB231_21
.LBB231_15:
	add r15, r5, r8
	addi r16, r15, -4
	xor r15, r15, r16
	and r15, r15, r10
	xor r15, r16, r15
	blt r15, r0, .LBB231_14
.LBB231_16:
	ldw r16, r3+1084
	add r16, r16, lr
	ldw r16, r16+0
	bge r15, r16, .LBB231_14
.LBB231_17:
	ldw r16, r3+1080
	add r16, r16, lr
	ldw r16, r16+0
	add r15, r16, r15
	ldbu r16, r15+0
	addi r15, r16, -48
	andi r17, r15, 255
	bgtu r17, r12, .LBB231_13
.LBB231_18:
	addi r16, r1, 1
	addi r17, sp, 28
	add r1, r17, r1
	stb r1+0, r15
	add r1, r16, r0
	jal r0, .LBB231_14
.LBB231_19:
	add r14, r0, r0
	add r13, r0, r0
	jal r0, .LBB231_32
.LBB231_20:
	add r13, r0, r0
	add r1, r0, r0
	add r8, r0, r0
.LBB231_21:
	addi r10, r0, 0
	seq r9, r9, r10
	add r5, r8, r5
	addi r10, r5, -4
	xor r5, r5, r10
	sub r9, r0, r9
	and r5, r5, r9
	xor r5, r10, r5
	blt r5, r0, .LBB231_31
.LBB231_22:
	ldw r9, r3+1084
	slli r4, r4, 2
	add r9, r9, r4
	ldw r9, r9+0
	bge r5, r9, .LBB231_31
.LBB231_23:
	ldw r3, r3+1080
	add r3, r3, r4
	ldw r3, r3+0
	add r3, r3, r5
	ldbu r4, r3+0
	addi r3, r4, -48
	andi r5, r3, 255
	addi r9, r0, 10
	bgeu r5, r9, .LBB231_25
.LBB231_24:
	addi r14, r1, 1
	addi r4, sp, 28
	add r1, r4, r1
	stb r1+0, r3
	jal r0, .LBB231_32
.LBB231_25:
	addi r3, r0, 45
	bne r4, r3, .LBB231_27
.LBB231_26:
	add r14, r1, r0
	add r13, r7, r0
	jal r0, .LBB231_32
.LBB231_27:
	bne r8, r6, .LBB231_31
.LBB231_28:
	andi r3, r4, 240
	addi r5, r0, 208
	bne r3, r5, .LBB231_31
.LBB231_29:
	andi r3, r4, 15
	addi r4, r0, 9
	bgtu r3, r4, .LBB231_31
.LBB231_30:
	addi r13, r0, 1
	jal r0, .LBB231_24
.LBB231_31:
	add r14, r1, r0
.LBB231_32:
	addi r12, r0, 32
	add r3, r11, r0
	add r4, r0, r0
	add r5, r12, r0
	jal r31, memset
	addi r1, r0, 1
	blt r14, r1, .LBB231_35
.LBB231_33:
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
.LBB231_34:
	ldb r6, r4+0
	sgt r7, r6, r5
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r3+0, r6
	addi r1, r1, -1
	addi r3, r3, -1
	addi r4, r4, -1
	bne r1, r0, .LBB231_34
.LBB231_35:
	add r1, r0, r0
.LBB231_36:
	add r3, r11, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB231_39
.LBB231_37:
	addi r1, r1, 1
	bne r1, r12, .LBB231_36
.LBB231_38:
	add r1, r0, r0
	jal r0, .LBB231_40
.LBB231_39:
	addi r1, r0, 0
	seq r1, r13, r1
	addi r1, r1, -1
	ori  r1, r1, 1
.LBB231_40:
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
.Lfunc_end231:
	.size	sort_dec, .Lfunc_end231-sort_dec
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
	.asciz	"pli: CHECK SNAP at line %d (ONCODE %d)\n"
	.size	.L.str.28, 40

	.type	chkq_n,@object                  # @chkq_n
	.local	chkq_n
	.comm	chkq_n,4,4
	.type	chkq_cap,@object                # @chkq_cap
	.local	chkq_cap
	.comm	chkq_cap,4,4
	.type	chkq,@object                    # @chkq
	.local	chkq
	.comm	chkq,4,4
	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"pli: no storage for CHECK\n"
	.size	.L.str.29, 27

	.type	evio_cur,@object                # @evio_cur
	.local	evio_cur
	.comm	evio_cur,4,4
	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"EVENT on a file neither UNBUFFERED nor DIRECT"
	.size	.L.str.30, 46

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"the EVENT variable is already in use"
	.size	.L.str.31, 37

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"pli: no storage for an EVENT\n"
	.size	.L.str.32, 30

	.type	evio_all,@object                # @evio_all
	.local	evio_all
	.comm	evio_all,4,4
	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"WAIT on an inactive and incomplete event: nothing will complete it"
	.size	.L.str.33, 67

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"COMPLETION of an active EVENT"
	.size	.L.str.34, 30

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"assignment to an active EVENT"
	.size	.L.str.35, 30

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"DISPLAY's message is empty"
	.size	.L.str.36, 27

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

	.type	.L.str.37,@object               # @.str.37
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.37:
	.asciz	"SUBSTR outside its string"
	.size	.L.str.37, 26

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	" "
	.size	.L.str.38, 2

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"ONCHAR assigned outside an ON-unit for CONVERSION"
	.size	.L.str.39, 50

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.40, 52

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"SYSPRINT"
	.size	.L.str.41, 9

	.type	pli_sysin,@object               # @pli_sysin
	.bss
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	248
	.size	pli_sysin, 248

	.type	.L.str.42,@object               # @.str.42
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.42:
	.asciz	"SYSIN"
	.size	.L.str.42, 6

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
	.word	.L.str.43
	.word	.L.str.44
	.word	.L.str.45
	.word	.L.str.46
	.word	.L.str.47
	.size	pli_dump.names, 24

	.type	.L.str.43,@object               # @.str.43
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.43:
	.asciz	"IHEDUMC"
	.size	.L.str.43, 8

	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"IHEDUMJ"
	.size	.L.str.44, 8

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"IHEDUMP"
	.size	.L.str.45, 8

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"IHEDUMT"
	.size	.L.str.46, 8

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"PLIDUMP"
	.size	.L.str.47, 8

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"PL1DUMP"
	.size	.L.str.49, 8

	.type	dump_used,@object               # @dump_used
	.local	dump_used
	.comm	dump_used,8,4
	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"a"
	.size	.L.str.50, 2

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"w"
	.size	.L.str.51, 2

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"%s: no %s data set; the program ends"
	.size	.L.str.52, 37

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"PL/I DUMP, %s at line %d\n"
	.size	.L.str.53, 26

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"PL/I DUMP %d, %s at line %d\n"
	.size	.L.str.54, 29

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"  calling trace: none kept\n"
	.size	.L.str.55, 28

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"  ON-units established, the latest first:\n"
	.size	.L.str.56, 43

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"    %s(%s)"
	.size	.L.str.57, 11

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.151
	.word	.L.str.152
	.word	.L.str.153
	.word	.L.str.154
	.word	.L.str.155
	.word	.L.str.65
	.word	.L.str.156
	.word	.L.str.157
	.size	io_names, 32

	.type	.L.str.58,@object               # @.str.58
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.58:
	.asciz	"    CONDITION"
	.size	.L.str.58, 14

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"    %s"
	.size	.L.str.59, 7

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.144
	.word	.L.str.158
	.word	.L.str.159
	.word	.L.str.160
	.word	.L.str.161
	.word	.L.str.162
	.word	.L.str.163
	.word	.L.str.164
	.word	.L.str.165
	.word	.L.str.166
	.word	.L.str.167
	.word	.L.str.144
	.word	.L.str.168
	.word	.L.str.169
	.word	.L.str.170
	.size	cond_names, 60

	.type	.L.str.60,@object               # @.str.60
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.60:
	.asciz	"%s%s\n"
	.size	.L.str.60, 6

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	" SYSTEM"
	.size	.L.str.61, 8

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	" SNAP"
	.size	.L.str.62, 6

	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"  files open:\n"
	.size	.L.str.63, 15

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"    %s %s %s"
	.size	.L.str.64, 13

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"RECORD"
	.size	.L.str.65, 7

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"STREAM"
	.size	.L.str.66, 7

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"UPDATE"
	.size	.L.str.67, 7

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"OUTPUT"
	.size	.L.str.68, 7

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"INPUT"
	.size	.L.str.69, 6

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	" PRINT, line %d of page %d"
	.size	.L.str.70, 27

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	" %s%s, record %d"
	.size	.L.str.71, 17

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"DIRECT"
	.size	.L.str.72, 7

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"SEQUENTIAL"
	.size	.L.str.73, 11

	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	" KEYED"
	.size	.L.str.74, 7

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	", TITLE('%s')"
	.size	.L.str.75, 14

	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"%s ends the program"
	.size	.L.str.76, 20

	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"IHEREST: no restart can be made; the program ends"
	.size	.L.str.77, 50

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.78, 24

	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"FREE of the null pointer"
	.size	.L.str.79, 25

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"ALLOCATE: more storage than there can be"
	.size	.L.str.80, 41

	.type	.L.str.81,@object               # @.str.81
.L.str.81:
	.asciz	"ALLOCATE: an asterisk takes the current generation's extent, and there is none"
	.size	.L.str.81, 79

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"the area is full"
	.size	.L.str.82, 17

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.83, 41

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"the target area is too small"
	.size	.L.str.84, 29

	.type	.L.str.85,@object               # @.str.85
.L.str.85:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.85, 54

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.86, 44

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"pli: no storage\n"
	.size	.L.str.87, 17

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.88, 31

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.89, 66

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.90, 37

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.91, 45

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.92, 35

	.type	fpm,@object                     # @fpm
	.local	fpm
	.comm	fpm,17444,4
	.type	fpe,@object                     # @fpe
	.local	fpe
	.comm	fpe,17444,4
	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.93, 50

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"pli: no storage for the sort\n"
	.size	.L.str.94, 30

	.type	sort_e15,@object                # @sort_e15
	.local	sort_e15
	.comm	sort_e15,4,4
	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"the E15 exit's return code is 16"
	.size	.L.str.95, 33

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"rb"
	.size	.L.str.96, 3

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"%s cannot be opened"
	.size	.L.str.97, 20

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"a record of SORTIN is cut short"
	.size	.L.str.98, 32

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"not the number of records SIZE or FILSZ gives"
	.size	.L.str.99, 46

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"wb"
	.size	.L.str.100, 3

	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"the E35 exit's return code is 16"
	.size	.L.str.101, 33

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.102, 41

	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.103, 49

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"READ NOLOCK on a file not EXCLUSIVE"
	.size	.L.str.104, 36

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"UNLOCK on a file not EXCLUSIVE"
	.size	.L.str.105, 31

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.106, 46

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.107, 29

	.type	.L.str.108,@object              # @.str.108
.L.str.108:
	.asciz	"no record has the key"
	.size	.L.str.108, 22

	.type	.L.str.109,@object              # @.str.109
.L.str.109:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.109, 34

	.type	.L.str.110,@object              # @.str.110
.L.str.110:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.110, 40

	.type	.L.str.111,@object              # @.str.111
.L.str.111:
	.asciz	"the record is larger than the variable"
	.size	.L.str.111, 39

	.type	.L.str.112,@object              # @.str.112
.L.str.112:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.112, 55

	.type	.L.str.113,@object              # @.str.113
.L.str.113:
	.asciz	"no storage for READ SET"
	.size	.L.str.113, 24

	.type	.L.str.114,@object              # @.str.114
.L.str.114:
	.asciz	"WRITE"
	.size	.L.str.114, 6

	.type	.L.str.115,@object              # @.str.115
.L.str.115:
	.asciz	"LOCATE"
	.size	.L.str.115, 7

	.type	.L.str.116,@object              # @.str.116
.L.str.116:
	.asciz	"LOCATE is for a SEQUENTIAL OUTPUT file"
	.size	.L.str.116, 39

	.type	.L.str.117,@object              # @.str.117
.L.str.117:
	.asciz	"no storage for LOCATE"
	.size	.L.str.117, 22

	.type	.L.str.118,@object              # @.str.118
.L.str.118:
	.asciz	"READ IGNORE on a DIRECT file"
	.size	.L.str.118, 29

	.type	.L.str.119,@object              # @.str.119
.L.str.119:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.119, 38

	.type	.L.str.120,@object              # @.str.120
.L.str.120:
	.asciz	"REWRITE without a record read"
	.size	.L.str.120, 30

	.type	.L.str.121,@object              # @.str.121
.L.str.121:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.121, 37

	.type	.L.str.122,@object              # @.str.122
.L.str.122:
	.asciz	"DELETE without a record read"
	.size	.L.str.122, 29

	.type	.L.str.123,@object              # @.str.123
.L.str.123:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.123, 31

	.type	.L.str.124,@object              # @.str.124
.L.str.124:
	.asciz	"r+b"
	.size	.L.str.124, 4

	.type	.L.str.125,@object              # @.str.125
.L.str.125:
	.asciz	"r"
	.size	.L.str.125, 2

	.type	.L.str.126,@object              # @.str.126
.L.str.126:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.126, 35

	.type	.L.str.127,@object              # @.str.127
.L.str.127:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.127, 42

	.type	.L.str.128,@object              # @.str.128
.L.str.128:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.128, 41

	.type	.L.str.129,@object              # @.str.129
.L.str.129:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.129, 33

	.type	tokb,@object                    # @tokb
	.local	tokb
	.comm	tokb,4,4
	.type	.L.str.130,@object              # @.str.130
.L.str.130:
	.asciz	"the end of the data inside a quoted string"
	.size	.L.str.130, 43

	.type	.L.str.131,@object              # @.str.131
.L.str.131:
	.asciz	"pli: no storage for input\n"
	.size	.L.str.131, 27

	.type	.L.str.132,@object              # @.str.132
.L.str.132:
	.asciz	"a bit string with a digit its radix lacks"
	.size	.L.str.132, 42

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.133,@object              # @.str.133
.L.str.133:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.133, 17

	.type	gd_rcap,@object                 # @gd_rcap
	.local	gd_rcap
	.comm	gd_rcap,4,4
	.type	.L.str.134,@object              # @.str.134
.L.str.134:
	.asciz	"pli: no storage for GET DATA\n"
	.size	.L.str.134, 30

	.type	gd_flen,@object                 # @gd_flen
	.local	gd_flen
	.comm	gd_flen,4,4
	.type	gd_fcap,@object                 # @gd_fcap
	.local	gd_fcap
	.comm	gd_fcap,4,4
	.type	gd_field,@object                # @gd_field
	.local	gd_field
	.comm	gd_field,4,4
	.type	.L.str.135,@object              # @.str.135
.L.str.135:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.135, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.136,@object              # @.str.136
.L.str.136:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.136, 30

	.type	.L.str.137,@object              # @.str.137
.L.str.137:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.137, 30

	.type	.L.str.138,@object              # @.str.138
.L.str.138:
	.asciz	"SNAP"
	.size	.L.str.138, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.139,@object              # @.str.139
.L.str.139:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.139, 43

	.type	.L.str.140,@object              # @.str.140
.L.str.140:
	.asciz	"ON-unit returned normally"
	.size	.L.str.140, 26

	.type	.L.str.141,@object              # @.str.141
.L.str.141:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.141, 38

	.type	.L.str.142,@object              # @.str.142
.L.str.142:
	.asciz	": %s"
	.size	.L.str.142, 5

	.type	.L.str.143,@object              # @.str.143
.L.str.143:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.143, 45

	.type	.L.str.144,@object              # @.str.144
.L.str.144:
	.asciz	"?"
	.size	.L.str.144, 2

	.type	.L.str.145,@object              # @.str.145
.L.str.145:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.145, 34

	.type	.L.str.146,@object              # @.str.146
.L.str.146:
	.asciz	"condition raised"
	.size	.L.str.146, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.147,@object              # @.str.147
.L.str.147:
	.asciz	"a character string that is not a number"
	.size	.L.str.147, 40

	.type	.L.str.148,@object              # @.str.148
.L.str.148:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.148, 60

	.type	.L.str.149,@object              # @.str.149
.L.str.149:
	.asciz	"DD_"
	.size	.L.str.149, 4

	.type	.L.str.150,@object              # @.str.150
.L.str.150:
	.asciz	"pli: %s at line %d\n"
	.size	.L.str.150, 20

	.type	.L.str.151,@object              # @.str.151
.L.str.151:
	.asciz	"ENDFILE"
	.size	.L.str.151, 8

	.type	.L.str.152,@object              # @.str.152
.L.str.152:
	.asciz	"ENDPAGE"
	.size	.L.str.152, 8

	.type	.L.str.153,@object              # @.str.153
.L.str.153:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.153, 14

	.type	.L.str.154,@object              # @.str.154
.L.str.154:
	.asciz	"TRANSMIT"
	.size	.L.str.154, 9

	.type	.L.str.155,@object              # @.str.155
.L.str.155:
	.asciz	"KEY"
	.size	.L.str.155, 4

	.type	.L.str.156,@object              # @.str.156
.L.str.156:
	.asciz	"BEGINPAGE"
	.size	.L.str.156, 10

	.type	.L.str.157,@object              # @.str.157
.L.str.157:
	.asciz	"NAME"
	.size	.L.str.157, 5

	.type	.L.str.158,@object              # @.str.158
.L.str.158:
	.asciz	"CONVERSION"
	.size	.L.str.158, 11

	.type	.L.str.159,@object              # @.str.159
.L.str.159:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.159, 14

	.type	.L.str.160,@object              # @.str.160
.L.str.160:
	.asciz	"OVERFLOW"
	.size	.L.str.160, 9

	.type	.L.str.161,@object              # @.str.161
.L.str.161:
	.asciz	"SIZE"
	.size	.L.str.161, 5

	.type	.L.str.162,@object              # @.str.162
.L.str.162:
	.asciz	"UNDERFLOW"
	.size	.L.str.162, 10

	.type	.L.str.163,@object              # @.str.163
.L.str.163:
	.asciz	"ZERODIVIDE"
	.size	.L.str.163, 11

	.type	.L.str.164,@object              # @.str.164
.L.str.164:
	.asciz	"AREA"
	.size	.L.str.164, 5

	.type	.L.str.165,@object              # @.str.165
.L.str.165:
	.asciz	"ERROR"
	.size	.L.str.165, 6

	.type	.L.str.166,@object              # @.str.166
.L.str.166:
	.asciz	"FINISH"
	.size	.L.str.166, 7

	.type	.L.str.167,@object              # @.str.167
.L.str.167:
	.asciz	"STORAGE"
	.size	.L.str.167, 8

	.type	.L.str.168,@object              # @.str.168
.L.str.168:
	.asciz	"SUBSCRIPTRANGE"
	.size	.L.str.168, 15

	.type	.L.str.169,@object              # @.str.169
.L.str.169:
	.asciz	"STRINGRANGE"
	.size	.L.str.169, 12

	.type	.L.str.170,@object              # @.str.170
.L.str.170:
	.asciz	"STRINGSIZE"
	.size	.L.str.170, 11

	.type	.L.str.171,@object              # @.str.171
.L.str.171:
	.asciz	"the L format is for a file"
	.size	.L.str.171, 27

	.type	.L.str.172,@object              # @.str.172
.L.str.172:
	.asciz	"%.17e"
	.size	.L.str.172, 6

	.type	.L.str.173,@object              # @.str.173
.L.str.173:
	.asciz	"0"
	.size	.L.str.173, 2

	.type	.L.str.174,@object              # @.str.174
.L.str.174:
	.asciz	"{ABCDEFGHI"
	.size	.L.str.174, 11

	.type	.L.str.175,@object              # @.str.175
.L.str.175:
	.asciz	"}JKLMNOPQR"
	.size	.L.str.175, 11

	.type	.L.str.176,@object              # @.str.176
.L.str.176:
	.asciz	"E%d"
	.size	.L.str.176, 4

	.type	ein.vb,@object                  # @ein.vb
	.local	ein.vb
	.comm	ein.vb,4,4
	.type	ein.vcap,@object                # @ein.vcap
	.local	ein.vcap
	.comm	ein.vcap,4,4
	.type	.L.str.177,@object              # @.str.177
.L.str.177:
	.asciz	"an input format item needs its width"
	.size	.L.str.177, 37

	.type	.L.str.178,@object              # @.str.178
.L.str.178:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.178, 39

	.type	.L.str.180,@object              # @.str.180
.L.str.180:
	.asciz	"%.14e"
	.size	.L.str.180, 6

	.type	.L.str.181,@object              # @.str.181
.L.str.181:
	.asciz	"SORTIN"
	.size	.L.str.181, 7

	.type	.L.str.182,@object              # @.str.182
.L.str.182:
	.asciz	"SORTOUT"
	.size	.L.str.182, 8

	.type	.L.str.183,@object              # @.str.183
.L.str.183:
	.asciz	"SORT "
	.size	.L.str.183, 6

	.type	.L.str.184,@object              # @.str.184
.L.str.184:
	.asciz	"the SORT statement does not begin with SORT"
	.size	.L.str.184, 44

	.type	.L.str.185,@object              # @.str.185
.L.str.185:
	.asciz	"FIELDS="
	.size	.L.str.185, 8

	.type	.L.str.186,@object              # @.str.186
.L.str.186:
	.asciz	"the SORT statement has no FIELDS"
	.size	.L.str.186, 33

	.type	.L.str.187,@object              # @.str.187
.L.str.187:
	.asciz	"COPY"
	.size	.L.str.187, 5

	.type	.L.str.188,@object              # @.str.188
.L.str.188:
	.asciz	"FIELDS is not a list in parentheses"
	.size	.L.str.188, 36

	.type	.L.str.189,@object              # @.str.189
.L.str.189:
	.asciz	"more than 64 control fields"
	.size	.L.str.189, 28

	.type	.L.str.190,@object              # @.str.190
.L.str.190:
	.asciz	"a control field type that is not CH, BI, FI, PD, ZD or FL"
	.size	.L.str.190, 58

	.type	.L.str.191,@object              # @.str.191
.L.str.191:
	.asciz	"a control field is not b,l,f,s"
	.size	.L.str.191, 31

	.type	.L.str.192,@object              # @.str.192
.L.str.192:
	.asciz	"BI"
	.size	.L.str.192, 3

	.type	.L.str.193,@object              # @.str.193
.L.str.193:
	.asciz	"a control field starts or ends within a byte, and is not BI"
	.size	.L.str.193, 60

	.type	.L.str.194,@object              # @.str.194
.L.str.194:
	.asciz	"FIELDS is not b,l,f,s, ..."
	.size	.L.str.194, 27

	.type	.L.str.195,@object              # @.str.195
.L.str.195:
	.asciz	"FORMAT="
	.size	.L.str.195, 8

	.type	.L.str.196,@object              # @.str.196
.L.str.196:
	.asciz	"SIZE="
	.size	.L.str.196, 6

	.type	.L.str.197,@object              # @.str.197
.L.str.197:
	.asciz	"FILSZ="
	.size	.L.str.197, 7

	.type	.L.str.198,@object              # @.str.198
.L.str.198:
	.asciz	"SKIPREC="
	.size	.L.str.198, 9

	.type	.L.str.199,@object              # @.str.199
.L.str.199:
	.asciz	"CKPT"
	.size	.L.str.199, 5

	.type	.L.str.200,@object              # @.str.200
.L.str.200:
	.asciz	"CHKPT"
	.size	.L.str.200, 6

	.type	.L.str.201,@object              # @.str.201
.L.str.201:
	.asciz	"NOEQUALS"
	.size	.L.str.201, 9

	.type	.L.str.202,@object              # @.str.202
.L.str.202:
	.asciz	"EQUALS"
	.size	.L.str.202, 7

	.type	.L.str.203,@object              # @.str.203
.L.str.203:
	.asciz	"an option of the SORT statement this sort does not know"
	.size	.L.str.203, 56

	.type	.L.str.204,@object              # @.str.204
.L.str.204:
	.asciz	"an option of the SORT statement without its number"
	.size	.L.str.204, 51

	.type	.L.str.205,@object              # @.str.205
.L.str.205:
	.asciz	"the SORT statement goes on past its options"
	.size	.L.str.205, 44

	.type	.L.str.206,@object              # @.str.206
.L.str.206:
	.asciz	"a control field without a type, and no FORMAT"
	.size	.L.str.206, 46

	.type	.L.str.207,@object              # @.str.207
.L.str.207:
	.asciz	"control field types and FORMAT both"
	.size	.L.str.207, 36

	.type	.L.str.208,@object              # @.str.208
.L.str.208:
	.asciz	"a control field's length is in bytes"
	.size	.L.str.208, 37

	.type	.L.str.209,@object              # @.str.209
.L.str.209:
	.asciz	"a control field too long for its type"
	.size	.L.str.209, 38

	.type	.L.str.210,@object              # @.str.210
.L.str.210:
	.asciz	"CH"
	.size	.L.str.210, 3

	.type	.L.str.211,@object              # @.str.211
.L.str.211:
	.asciz	"FI"
	.size	.L.str.211, 3

	.type	.L.str.212,@object              # @.str.212
.L.str.212:
	.asciz	"PD"
	.size	.L.str.212, 3

	.type	.L.str.213,@object              # @.str.213
.L.str.213:
	.asciz	"ZD"
	.size	.L.str.213, 3

	.type	.L.str.214,@object              # @.str.214
.L.str.214:
	.asciz	"FL"
	.size	.L.str.214, 3

	.type	.L.str.215,@object              # @.str.215
.L.str.215:
	.asciz	"RECORD "
	.size	.L.str.215, 8

	.type	.L.str.216,@object              # @.str.216
.L.str.216:
	.asciz	"the RECORD statement does not begin with RECORD"
	.size	.L.str.216, 48

	.type	.L.str.217,@object              # @.str.217
.L.str.217:
	.asciz	"TYPE="
	.size	.L.str.217, 6

	.type	.L.str.218,@object              # @.str.218
.L.str.218:
	.asciz	"the RECORD statement has no TYPE"
	.size	.L.str.218, 33

	.type	.L.str.219,@object              # @.str.219
.L.str.219:
	.asciz	"a record TYPE that is not F or V"
	.size	.L.str.219, 33

	.type	.L.str.220,@object              # @.str.220
.L.str.220:
	.asciz	"LENGTH=("
	.size	.L.str.220, 9

	.type	.L.str.221,@object              # @.str.221
.L.str.221:
	.asciz	"an option of the RECORD statement this sort does not know"
	.size	.L.str.221, 58

	.type	.L.str.222,@object              # @.str.222
.L.str.222:
	.asciz	"the RECORD statement's LENGTH is not a number"
	.size	.L.str.222, 46

	.type	.L.str.223,@object              # @.str.223
.L.str.223:
	.asciz	"the RECORD statement goes on past its options"
	.size	.L.str.223, 46

	.type	.L.str.224,@object              # @.str.224
.L.str.224:
	.asciz	"pli: sort at line %d: %s\n"
	.size	.L.str.224, 26

	.type	.L.str.225,@object              # @.str.225
.L.str.225:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.225, 46

	.type	.L.str.226,@object              # @.str.226
.L.str.226:
	.asciz	"LOCATE on a file not open for OUTPUT"
	.size	.L.str.226, 37

	.type	.L.str.227,@object              # @.str.227
.L.str.227:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.227, 28

	.type	.L.str.228,@object              # @.str.228
.L.str.228:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.228, 36

	.type	.L.str.229,@object              # @.str.229
.L.str.229:
	.asciz	"LOCATE on a KEYED file needs KEYFROM"
	.size	.L.str.229, 37

	.type	.L.str.230,@object              # @.str.230
.L.str.230:
	.asciz	"a record has the key already"
	.size	.L.str.230, 29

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
