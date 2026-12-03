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
	addi r4, r0, 200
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
	ldw r5, r5+196
	beq r5, r0, .LBB0_6
.LBB0_5:
	bne r5, r1, .LBB0_4
	jal r0, .LBB0_7
.LBB0_6:
	stw r1+196, r4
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
	addi r3, r11, 190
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
	addi r14, r0, 48
.LBB1_4:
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
	ldw r1, r3+64
	beq r1, r0, .LBB2_2
.LBB2_1:
	addi r1, r0, 1
	jal r0, .LBB2_5
.LBB2_2:
	ldw r1, r3+68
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
	beq r1, r9, .LBB2_4
.LBB2_3:
	andi r1, r11, 3
	addi r9, r0, 3
	bne r1, r9, .LBB2_6
.LBB2_4:
	add r1, r0, r0
.LBB2_5:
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
.LBB2_6:
	andi r1, r11, 192
	addi r9, r0, 192
	beq r1, r9, .LBB2_4
.LBB2_7:
	srli r1, r11, 2
	andi r1, r1, 1
	andi r17, r11, 8
	srli r18, r17, 3
	add r1, r1, r18
	srli r9, r11, 4
	andi r9, r9, 1
	add r9, r1, r9
	addi r16, r0, 1
	add r1, r0, r0
	bgtu r9, r16, .LBB2_5
.LBB2_8:
	andi r1, r11, 464
	beq r1, r0, .LBB2_10
.LBB2_9:
	andi r1, r11, 1
	bne r1, r0, .LBB2_4
.LBB2_10:
	blt r7, r16, .LBB2_12
.LBB2_11:
	andi r1, r11, 9
	bne r1, r4, .LBB2_4
.LBB2_12:
	andi r19, r11, 32
	blt r8, r16, .LBB2_14
.LBB2_13:
	beq r19, r0, .LBB2_4
.LBB2_14:
	add r20, r7, r0
	add r21, r8, r0
	add r12, r3, r0
	beq r5, r0, .LBB2_16
.LBB2_15:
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
	jal r0, .LBB2_17
.LBB2_16:
	add r23, r5, r0
	addi r4, r3, 80
	addi r3, sp, 28
	jal r31, strcpy
.LBB2_17:
	addi r3, sp, 28
	jal r31, strlen
	blt r1, r16, .LBB2_22
.LBB2_18:
	addi r3, sp, 28
	addi r5, r3, -1
	addi r6, r0, 32
	addi r7, r0, 1
	add r3, r12, r0
	add r4, r23, r0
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
	add r3, r12, r0
	add r4, r23, r0
	jal r0, .LBB2_24
.LBB2_23:
	add r1, r8, r0
.LBB2_24:
	bne r3, r22, .LBB2_27
.LBB2_25:
	bne r4, r0, .LBB2_27
.LBB2_26:
	lui r1, %hi(stdout)
	addi r1, r1, %lo(stdout)
	jal r0, .LBB2_30
.LBB2_27:
	lui r5, %hi(pli_sysin)
	addi r5, r5, %lo(pli_sysin)
	bne r3, r5, .LBB2_38
.LBB2_28:
	bne r4, r0, .LBB2_38
.LBB2_29:
	lui r1, %hi(stdin)
	addi r1, r1, %lo(stdin)
.LBB2_30:
	ldw r1, r1+0
	stw r3+76, r1
.LBB2_31:
	andi r13, r11, 2
	ldw r3, r3+112
	jal r31, free
	addi r3, sp, 28
	jal r31, strlen
	addi r3, r1, 1
	jal r31, malloc
	add r4, r12, r0
	stw r12+112, r1
	beq r1, r0, .LBB2_33
.LBB2_32:
	addi r4, sp, 28
	add r3, r1, r0
	jal r31, strcpy
	add r4, r12, r0
.LBB2_33:
	stw r4+72, r11
	beq r13, r0, .LBB2_37
.LBB2_34:
	addi r3, r0, 1
	addi r4, r0, 12
	jal r31, calloc
	stw r12+164, r1
	beq r1, r0, .LBB2_41
.LBB2_35:
	add r4, r12, r0
	addi r1, r0, -1
	stw r12+168, r1
	stw r12+172, r18
	bne r17, r0, .LBB2_37
.LBB2_36:
	add r3, r12, r0
	jal r31, rec_load
	add r4, r12, r0
	beq r1, r0, .LBB2_40
.LBB2_37:
	slt r1, r21, r16
	sgt r3, r20, r15
	stw r4+64, r16
	srli r5, r19, 5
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
	stw r4+116, r0
	stw r4+136, r0
	stw r4+140, r0
	stw r4+132, r0
	andi r1, r11, 5
	addi r3, r0, 5
	seq r1, r1, r3
	stw r4+144, r1
	add r1, r16, r0
	jal r0, .LBB2_5
.LBB2_38:
	beq r1, r0, .LBB2_4
.LBB2_39:
	addi r3, sp, 28
	add r4, r11, r0
	jal r31, open_dataset
	add r3, r12, r0
	stw r12+76, r1
	bne r1, r0, .LBB2_31
	jal r0, .LBB2_4
.LBB2_40:
	ldw r3, r4+76
	add r11, r4, r0
	jal r31, fclose
	stw r11+76, r0
	jal r0, .LBB2_4
.LBB2_41:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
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
	jal r0, file_close
.Lfunc_end3:
	.size	pli_close, .Lfunc_end3-pli_close
                                        # -- End function
	.p2align	2                               # -- Begin function file_close
	.type	file_close,@function
file_close:                             # @file_close
# %bb.0:
	ldw r1, r3+64
	beq r1, r0, .LBB4_32
.LBB4_1:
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
	ldw r1, r3+72
	andi r3, r1, 2
	beq r3, r0, .LBB4_22
.LBB4_2:
	ldw r3, r11+172
	beq r3, r0, .LBB4_17
.LBB4_3:
	ldw r12, r11+76
	beq r12, r0, .LBB4_17
.LBB4_4:
	ldw r14, r11+164
	beq r14, r0, .LBB4_17
.LBB4_5:
	andi r1, r1, 16
	beq r1, r0, .LBB4_11
.LBB4_6:
	add r3, r12, r0
	jal r31, fclose
	ldw r12, r11+112
	add r3, r12, r0
	jal r31, strlen
	addi r1, r1, 4
	addi r3, r0, 63
	bgtu r1, r3, .LBB4_9
.LBB4_7:
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB4_9
.LBB4_8:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB4_10
.LBB4_9:
	add r3, r12, r0
.LBB4_10:
	lui r4, %hi(.L.str.66)
	addi r4, r4, %lo(.L.str.66)
	jal r31, fopen
	add r12, r1, r0
	stw r11+76, r1
	beq r1, r0, .LBB4_16
.LBB4_11:
	ldw r1, r14+4
	addi r3, r0, 1
	blt r1, r3, .LBB4_17
.LBB4_12:
	addi r13, r0, 1
	add r15, r0, r0
	add r16, r0, r0
	jal r0, .LBB4_14
.LBB4_13:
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
	bge r16, r1, .LBB4_17
.LBB4_14:
	ldbu r1, r11+73
	andi r1, r1, 1
	beq r1, r0, .LBB4_13
.LBB4_15:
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
	jal r0, .LBB4_13
.LBB4_16:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.70)
	addi r7, r7, %lo(.L.str.70)
	addi r3, r0, 8
	addi r4, r0, 1011
	add r6, r0, r0
	jal r31, pli_raise
.LBB4_17:
	ldw r1, r11+164
	beq r1, r0, .LBB4_22
.LBB4_18:
	ldw r3, r1+4
	addi r4, r0, 1
	blt r3, r4, .LBB4_21
.LBB4_19:
	add r12, r0, r0
	add r13, r0, r0
.LBB4_20:
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+0
	jal r31, free
	ldw r1, r11+164
	ldw r1, r1+0
	add r1, r1, r12
	ldw r3, r1+8
	jal r31, free
	addi r13, r13, 1
	ldw r1, r11+164
	ldw r3, r1+4
	addi r12, r12, 16
	blt r13, r3, .LBB4_20
.LBB4_21:
	ldw r3, r1+0
	jal r31, free
	ldw r3, r11+164
	jal r31, free
	stw r11+164, r0
.LBB4_22:
	ldw r1, r11+72
	andi r1, r1, 9
	addi r3, r0, 9
	bne r1, r3, .LBB4_25
.LBB4_23:
	ldw r1, r11+0
	addi r3, r0, 1
	blt r1, r3, .LBB4_25
.LBB4_24:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB4_25:
	ldw r3, r11+76
	lui r1, %hi(stdout)
	ldw r1, r1+%lo(stdout)
	beq r3, r0, .LBB4_29
.LBB4_26:
	beq r3, r1, .LBB4_29
.LBB4_27:
	lui r4, %hi(stdin)
	ldw r4, r4+%lo(stdin)
	beq r3, r4, .LBB4_29
.LBB4_28:
	jal r31, fclose
	jal r0, .LBB4_31
.LBB4_29:
	bne r3, r1, .LBB4_31
.LBB4_30:
	add r3, r1, r0
	jal r31, fflush
.LBB4_31:
	stw r11+76, r0
	stw r11+64, r0
	ldw r17, sp+84
	ldw r16, sp+88
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
.LBB4_32:
	jalr r0, r31, 0
.Lfunc_end4:
	.size	file_close, .Lfunc_end4-file_close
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
.Lfunc_end5:
	.size	pli_put_begin, .Lfunc_end5-pli_put_begin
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
	bne r1, r0, .LBB6_9
.LBB6_1:
	addi r7, r0, -1
	add r3, r13, r0
	add r4, r12, r0
	add r5, r0, r0
	add r6, r0, r0
	add r8, r7, r0
	jal r31, file_open
	bne r1, r0, .LBB6_9
.LBB6_2:
	addi r3, r13, 190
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
	ble r1, r14, .LBB6_5
.LBB6_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB6_4:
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
	bgt r1, r14, .LBB6_4
.LBB6_5:
	ldw r1, r13+64
	bne r1, r0, .LBB6_9
.LBB6_6:
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r11, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r14, r1, r0
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB6_9
.LBB6_7:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB6_8:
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
	bgt r1, r14, .LBB6_8
.LBB6_9:
	ldw r1, r13+72
	and r1, r1, r12
	beq r1, r12, .LBB6_13
.LBB6_10:
	andi r1, r12, 4
	addi r3, r0, 0
	seq r1, r1, r3
	sub r1, r0, r1
	andi r3, r1, 1
	xori r4, r3, 1001
	lui r3, %hi(.L.str.71)
	addi r3, r3, %lo(.L.str.71)
	lui r5, %hi(.L.str.72)
	addi r5, r5, %lo(.L.str.72)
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
	ble r1, r11, .LBB6_13
.LBB6_11:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB6_12:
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
	bgt r1, r11, .LBB6_12
.LBB6_13:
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
.Lfunc_end6:
	.size	io_begin, .Lfunc_end6-io_begin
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
.Lfunc_end7:
	.size	pli_get_begin, .Lfunc_end7-pli_get_begin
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
	beq r1, r0, .LBB8_2
.LBB8_1:
	ldw r1, r11+20
	bne r1, r0, .LBB8_5
.LBB8_2:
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
	ble r1, r12, .LBB8_5
.LBB8_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB8_4:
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
	bgt r1, r12, .LBB8_4
.LBB8_5:
	ldw r1, r11+8
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end8:
	.size	pli_pageno, .Lfunc_end8-pli_pageno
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
	beq r1, r0, .LBB9_2
.LBB9_1:
	ldw r1, r11+20
	bne r1, r0, .LBB9_5
.LBB9_2:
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
	ldw r1, r11+4
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end9:
	.size	pli_lineno, .Lfunc_end9-pli_lineno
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
.Lfunc_end10:
	.size	pli_fileopen, .Lfunc_end10-pli_fileopen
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
	beq r1, r0, .LBB11_2
.LBB11_1:
	ldw r1, r12+20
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
	add r13, r1, r0
	lui r14, %hi(on_n)
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB11_5
.LBB11_3:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB11_4:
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
	bgt r1, r13, .LBB11_4
.LBB11_5:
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
.Lfunc_end11:
	.size	pli_set_pageno, .Lfunc_end11-pli_set_pageno
                                        # -- End function
	.globl	pli_io_end                      # -- Begin function pli_io_end
	.p2align	2
	.type	pli_io_end,@function
pli_io_end:                             # @pli_io_end
# %bb.0:
	lui r1, %hi(io_cur)
	stw r1+%lo(io_cur), r0
	jalr r0, r31, 0
.Lfunc_end12:
	.size	pli_io_end, .Lfunc_end12-pli_io_end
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
	jal r0, .LBB13_2
.LBB13_1:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	ble r13, r0, .LBB13_5
.LBB13_2:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB13_6
.LBB13_3:
	stw r11+140, r12
	bne r1, r15, .LBB13_1
.LBB13_4:
	stw r11+136, r0
	addi r13, r13, -1
	bgt r13, r0, .LBB13_2
.LBB13_5:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB13_6:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, end_of_data
.Lfunc_end13:
	.size	pli_get_skip, .Lfunc_end13-pli_get_skip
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
	beq r1, r3, .LBB14_4
.LBB14_1:
	addi r3, r0, 1
	stw r11+140, r3
	addi r3, r0, -2
	bne r1, r3, .LBB14_3
.LBB14_2:
	stw r11+136, r0
	jal r0, .LBB14_4
.LBB14_3:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
.LBB14_4:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end14:
	.size	in_next, .Lfunc_end14-in_next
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
	bne r1, r4, .LBB15_4
.LBB15_1:
	lui r7, %hi(.L.str.73)
	addi r7, r7, %lo(.L.str.73)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB15_7
.LBB15_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB15_3:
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
	bgt r1, r11, .LBB15_3
	jal r0, .LBB15_7
.LBB15_4:
	addi r1, r3, 188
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
	ble r1, r11, .LBB15_7
.LBB15_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB15_6:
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
	bgt r1, r11, .LBB15_6
.LBB15_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end15:
	.size	end_of_data, .Lfunc_end15-end_of_data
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
	lui r16, %hi(.LJTI16_0)
	addi r16, r16, %lo(.LJTI16_0)
	addi r17, r0, -1
	addi r14, r0, 1
	addi r18, r0, -2
	jal r0, .LBB16_2
.LBB16_1:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_2:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, 2
	bgtu r3, r15, .LBB16_13
.LBB16_3:
	slli r3, r3, 2
	add r3, r16, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB16_4:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_2
.LBB16_5:
	stw r13+140, r14
	bne r1, r18, .LBB16_1
.LBB16_6:
	stw r13+136, r0
	jal r0, .LBB16_2
.LBB16_7:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_10
.LBB16_8:
	stw r13+140, r14
	bne r1, r18, .LBB16_11
.LBB16_9:
	stw r13+136, r0
.LBB16_10:
	ldw r1, r13+144
	beq r1, r0, .LBB16_12
	jal r0, .LBB16_29
.LBB16_11:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
	ldw r1, r13+144
	bne r1, r0, .LBB16_29
.LBB16_12:
	stw r13+144, r14
	jal r0, .LBB16_2
.LBB16_13:
	addi r20, r0, 31
	addi r17, r0, -1
	lui r21, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r16, r0, 1
	addi r22, r0, 0
	addi r23, r0, 32
	addi r19, r0, 44
	add r14, r0, r0
	jal r0, .LBB16_16
.LBB16_14:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_15:
	add r3, r13, r0
	jal r31, in_peek
	addi r14, r14, 1
.LBB16_16:
	bgt r1, r20, .LBB16_19
.LBB16_17:
	beq r1, r18, .LBB16_33
.LBB16_18:
	bne r1, r17, .LBB16_21
	jal r0, .LBB16_64
.LBB16_19:
	beq r1, r23, .LBB16_33
.LBB16_20:
	beq r1, r19, .LBB16_33
.LBB16_21:
	addi r5, r14, 2
	ldw r4, r21+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB16_23
.LBB16_22:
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
	beq r3, r0, .LBB16_128
.LBB16_23:
	add r3, r3, r14
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_15
.LBB16_24:
	stw r13+140, r16
	bne r1, r18, .LBB16_14
.LBB16_25:
	stw r13+136, r0
	jal r0, .LBB16_15
.LBB16_26:
	ldw r1, r13+144
	beq r1, r0, .LBB16_37
.LBB16_27:
	ldw r1, r13+140
	beq r1, r0, .LBB16_37
.LBB16_28:
	stw r13+144, r0
.LBB16_29:
	stw r12+0, r0
	lui r1, %hi(.L.str.4)
	addi r1, r1, %lo(.L.str.4)
	stw r11+0, r1
	add r14, r0, r0
	jal r0, .LBB16_69
.LBB16_30:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_42
.LBB16_31:
	stw r13+140, r14
	bne r1, r18, .LBB16_41
.LBB16_32:
	stw r13+136, r0
	jal r0, .LBB16_42
.LBB16_33:
	stw r13+144, r0
	add r3, r13, r0
	add r20, r1, r0
	jal r31, in_peek
	bne r20, r19, .LBB16_38
.LBB16_34:
	beq r1, r17, .LBB16_66
.LBB16_35:
	stw r13+140, r16
	bne r1, r18, .LBB16_65
.LBB16_36:
	stw r13+136, r0
	stw r13+144, r16
	jal r0, .LBB16_68
.LBB16_37:
	add r3, r13, r0
	jal r31, end_of_data
	add r14, r17, r0
	jal r0, .LBB16_69
.LBB16_38:
	beq r1, r17, .LBB16_68
.LBB16_39:
	stw r13+140, r16
	bne r1, r18, .LBB16_67
.LBB16_40:
	stw r13+136, r0
	jal r0, .LBB16_68
.LBB16_41:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_42:
	addi r16, r0, 39
	lui r20, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r21, r0, 0
	add r22, r0, r0
	jal r0, .LBB16_44
.LBB16_43:
	ldw r3, r13+132
	addi r3, r3, 1
	stw r13+132, r3
	bne r1, r18, .LBB16_47
.LBB16_44:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_60
.LBB16_45:
	stw r13+140, r14
	bne r1, r18, .LBB16_43
.LBB16_46:
	stw r13+136, r0
	beq r1, r18, .LBB16_44
.LBB16_47:
	beq r1, r16, .LBB16_51
.LBB16_48:
	beq r1, r17, .LBB16_60
.LBB16_49:
	addi r5, r22, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB16_59
.LBB16_50:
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
	bne r3, r0, .LBB16_59
	jal r0, .LBB16_128
.LBB16_51:
	add r3, r13, r0
	jal r31, in_peek
	add r15, r1, r0
	add r3, r13, r0
	jal r31, in_peek
	bne r15, r16, .LBB16_70
.LBB16_52:
	beq r1, r17, .LBB16_56
.LBB16_53:
	stw r13+140, r14
	bne r1, r18, .LBB16_55
.LBB16_54:
	stw r13+136, r0
	jal r0, .LBB16_56
.LBB16_55:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_56:
	addi r4, r22, 2
	ldw r1, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	bge r4, r1, .LBB16_58
.LBB16_57:
	add r1, r16, r0
	jal r0, .LBB16_59
.LBB16_58:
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
	beq r3, r0, .LBB16_128
.LBB16_59:
	add r3, r3, r22
	stb r3+0, r1
	addi r22, r22, 1
	jal r0, .LBB16_44
.LBB16_60:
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
	ble r1, r11, .LBB16_63
.LBB16_61:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB16_62:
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
	bgt r1, r11, .LBB16_62
.LBB16_63:
	add r14, r17, r0
	jal r0, .LBB16_69
.LBB16_64:
	stw r13+144, r0
	jal r0, .LBB16_68
.LBB16_65:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_66:
	stw r13+144, r16
	jal r0, .LBB16_68
.LBB16_67:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_68:
	ldw r1, r15+%lo(tokb)
	add r3, r1, r14
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r14
	addi r14, r0, 3
.LBB16_69:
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
.LBB16_70:
	addi r3, r0, -33
	and r1, r1, r3
	addi r3, r0, 66
	bne r1, r3, .LBB16_74
.LBB16_71:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_76
.LBB16_72:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r18, .LBB16_75
.LBB16_73:
	stw r13+136, r0
	jal r0, .LBB16_76
.LBB16_74:
	add r16, r22, r0
	jal r0, .LBB16_103
.LBB16_75:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_76:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r1, -49
	addi r4, r0, 3
	bgtu r3, r4, .LBB16_80
.LBB16_77:
	addi r3, r0, 49
	beq r1, r3, .LBB16_81
.LBB16_78:
	addi r3, r0, 50
	bne r1, r3, .LBB16_82
.LBB16_79:
	addi r23, r0, 2
	jal r0, .LBB16_83
.LBB16_80:
	addi r23, r0, 1
	jal r0, .LBB16_87
.LBB16_81:
	addi r23, r0, 1
	jal r0, .LBB16_83
.LBB16_82:
	addi r3, r0, 51
	seq r1, r1, r3
	sub r1, r0, r1
	andi r1, r1, 7
	xori r23, r1, 4
.LBB16_83:
	add r3, r13, r0
	jal r31, in_peek
	addi r3, r0, -1
	beq r1, r3, .LBB16_87
.LBB16_84:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r18, .LBB16_86
.LBB16_85:
	stw r13+136, r0
	jal r0, .LBB16_87
.LBB16_86:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_87:
	slli r1, r22, 2
	addi r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB16_128
.LBB16_88:
	add r14, r1, r0
	beq r22, r0, .LBB16_101
.LBB16_89:
	addi r24, r0, 1
	sll r25, r24, r23
	addi r26, r23, -1
	lui r15, %hi(.L.str.74)
	addi r15, r15, %lo(.L.str.74)
	add r27, r14, r0
	add r16, r0, r0
	add r28, r0, r0
.LBB16_90:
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
	xor r1, r1, r17
	sub r3, r0, r3
	and r1, r1, r3
	sub r3, r0, r4
	and r1, r1, r3
	xor r1, r1, r17
	blt r1, r0, .LBB16_123
.LBB16_91:
	bge r1, r25, .LBB16_123
.LBB16_92:
	add r16, fp, r23
	add r3, r26, r0
	add r4, r27, r0
.LBB16_93:
	srl r5, r1, r3
	andi r5, r5, 1
	seq r5, r5, r21
	xori r5, r5, 49
	stb r4+0, r5
	addi r4, r4, 1
	addi r3, r3, -1
	bne r3, r17, .LBB16_93
.LBB16_94:
	addi r28, r28, 1
	add r27, r27, r23
	bne r28, r22, .LBB16_90
.LBB16_95:
	blt r16, r24, .LBB16_101
.LBB16_96:
	ldw r3, r20+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	add r15, r23, fp
	add r22, r0, r0
	jal r0, .LBB16_98
.LBB16_97:
	addi r4, r22, 1
	add r5, r1, r22
	stb r5+0, r23
	add r22, r4, r0
	beq r15, r4, .LBB16_102
.LBB16_98:
	add r4, r14, r22
	ldbu r23, r4+0
	addi r4, r22, 2
	blt r4, r3, .LBB16_97
.LBB16_99:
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
	beq r1, r0, .LBB16_128
.LBB16_100:
	ldw r3, r20+%lo(tokcap)
	jal r0, .LBB16_97
.LBB16_101:
	add r16, r0, r0
.LBB16_102:
	add r3, r14, r0
	jal r31, free
	addi r14, r0, 2
.LBB16_103:
	add r3, r13, r0
	jal r31, in_peek
	stw r13+144, r0
	addi r3, r0, 31
	bgt r1, r3, .LBB16_106
.LBB16_104:
	beq r1, r18, .LBB16_119
.LBB16_105:
	beq r1, r17, .LBB16_127
	jal r0, .LBB16_111
.LBB16_106:
	addi r3, r0, 32
	beq r1, r3, .LBB16_119
.LBB16_107:
	addi r3, r0, 44
	bne r1, r3, .LBB16_111
.LBB16_108:
	add r3, r13, r0
	jal r31, in_next
	addi r1, r0, 1
	stw r13+144, r1
	jal r0, .LBB16_127
.LBB16_109:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_110:
	add r3, r13, r0
	jal r31, in_peek
	addi r16, r16, 1
.LBB16_111:
	addi r3, r1, 2
	addi r4, r0, 2
	bltu r3, r4, .LBB16_122
.LBB16_112:
	addi r3, r0, 32
	beq r1, r3, .LBB16_122
.LBB16_113:
	addi r3, r0, 44
	beq r1, r3, .LBB16_122
.LBB16_114:
	addi r5, r16, 2
	ldw r4, r20+%lo(tokcap)
	ldw r3, r19+%lo(tokb)
	blt r5, r4, .LBB16_116
.LBB16_115:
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
	beq r3, r0, .LBB16_128
.LBB16_116:
	add r3, r3, r16
	stb r3+0, r1
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_110
.LBB16_117:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r18, .LBB16_109
.LBB16_118:
	stw r13+136, r0
	jal r0, .LBB16_110
.LBB16_119:
	add r3, r13, r0
	jal r31, in_peek
	beq r1, r17, .LBB16_127
.LBB16_120:
	addi r3, r0, 1
	stw r13+140, r3
	bne r1, r18, .LBB16_126
.LBB16_121:
	stw r13+136, r0
	jal r0, .LBB16_127
.LBB16_122:
	addi r14, r0, 3
	jal r0, .LBB16_127
.LBB16_123:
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
	ble r1, r11, .LBB16_63
.LBB16_124:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB16_125:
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
	bgt r1, r11, .LBB16_125
	jal r0, .LBB16_63
.LBB16_126:
	ldw r1, r13+132
	addi r1, r1, 1
	stw r13+132, r1
.LBB16_127:
	ldw r1, r19+%lo(tokb)
	add r3, r1, r16
	stb r3+0, r0
	stw r11+0, r1
	stw r12+0, r16
	jal r0, .LBB16_69
.LBB16_128:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end16:
	.size	pli_get_item, .Lfunc_end16-pli_get_item
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI16_0,@object
.LJTI16_0:
	.word	.LBB16_4
	.word	.LBB16_26
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_4
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_30
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_13
	.word	.LBB16_7
	.size	.LJTI16_0, 188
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
	beq r1, r0, .LBB17_3
.LBB17_1:
	ldw r1, r11+132
	ldw r3, r11+124
	bge r1, r3, .LBB17_15
.LBB17_2:
	ldw r3, r11+120
	add r1, r3, r1
	ldbu r1, r1+0
	jal r0, .LBB17_16
.LBB17_3:
	ldw r1, r11+148
	addi r13, r0, 1
	bne r1, r13, .LBB17_5
.LBB17_4:
	addi r1, r0, -1
	jal r0, .LBB17_16
.LBB17_5:
	stw r11+124, r0
	ldw r3, r11+76
	jal r31, getc
	add r12, r1, r0
	addi r1, r0, -1
	beq r12, r1, .LBB17_16
.LBB17_6:
	addi r14, r0, -1
	addi r15, r0, 10
	addi r16, r0, 13
	addi r17, r0, 0
	jal r0, .LBB17_8
.LBB17_7:
	ldw r3, r11+76
	jal r31, getc
	add r12, r1, r0
.LBB17_8:
	beq r12, r14, .LBB17_14
.LBB17_9:
	beq r12, r15, .LBB17_14
.LBB17_10:
	ldw r1, r11+124
	addi r3, r1, 1
	ldw r1, r11+128
	blt r3, r1, .LBB17_12
.LBB17_11:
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
	beq r1, r0, .LBB17_17
.LBB17_12:
	beq r12, r16, .LBB17_7
.LBB17_13:
	ldw r1, r11+120
	ldw r3, r11+124
	addi r4, r3, 1
	stw r11+124, r4
	add r1, r1, r3
	stb r1+0, r12
	jal r0, .LBB17_7
.LBB17_14:
	stw r11+136, r13
	stw r11+132, r0
	add r1, r0, r0
	ldw r3, r11+124
	blt r1, r3, .LBB17_2
.LBB17_15:
	ldw r1, r11+148
	addi r3, r0, 1
	seq r1, r1, r3
	addi r3, r0, -2
	or  r1, r1, r3
.LBB17_16:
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
.LBB17_17:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end17:
	.size	in_peek, .Lfunc_end17-in_peek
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
	ble r1, r11, .LBB18_3
.LBB18_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB18_2:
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
	bgt r1, r11, .LBB18_2
.LBB18_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end18:
	.size	pli_raise, .Lfunc_end18-pli_raise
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
	addi r5, r0, 200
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
	beq r1, r0, .LBB19_2
.LBB19_1:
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
.LBB19_2:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.8)
	addi r4, r4, %lo(.L.str.8)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end19:
	.size	pli_sfile_in, .Lfunc_end19-pli_sfile_in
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
	addi r5, r0, 200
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
.Lfunc_end20:
	.size	pli_sfile_out, .Lfunc_end20-pli_sfile_out
                                        # -- End function
	.globl	pli_sfile_len                   # -- Begin function pli_sfile_len
	.p2align	2
	.type	pli_sfile_len,@function
pli_sfile_len:                          # @pli_sfile_len
# %bb.0:
	ldw r1, r3+156
	jalr r0, r31, 0
.Lfunc_end21:
	.size	pli_sfile_len, .Lfunc_end21-pli_sfile_len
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
	beq r4, r0, .LBB22_9
.LBB22_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB22_10
.LBB22_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB22_12
.LBB22_3:
	add r4, r1, r13
	bge r3, r4, .LBB22_12
.LBB22_4:
	addi r13, r1, -1
	addi r12, r0, 10
.LBB22_5:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB22_5
.LBB22_6:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 189
	addi r6, r11, 80
	addi r4, r0, 90
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB22_14
.LBB22_7:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB22_8:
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
	bgt r1, r11, .LBB22_8
	jal r0, .LBB22_14
.LBB22_9:
	addi r4, r0, 13
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	jal r0, .LBB22_14
.LBB22_10:
	addi r12, r0, 10
.LBB22_11:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB22_11
	jal r0, .LBB22_14
.LBB22_12:
	addi r12, r0, 10
.LBB22_13:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB22_13
.LBB22_14:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end22:
	.size	pli_put_skip, .Lfunc_end22-pli_put_skip
                                        # -- End function
	.p2align	2                               # -- Begin function put_char
	.type	put_char,@function
put_char:                               # @put_char
# %bb.0:
	ldw r1, r3+148
	addi r5, r0, 2
	bne r1, r5, .LBB23_3
.LBB23_1:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	ldw r1, r3+156
	ldw r5, r3+160
	bge r1, r5, .LBB23_4
.LBB23_2:
	ldw r5, r3+152
	addi r6, r1, 1
	stw r3+156, r6
	add r1, r5, r1
	stb r1+0, r4
	jal r0, .LBB23_7
.LBB23_3:
	ldw r1, r3+76
	add r3, r4, r0
	add r4, r1, r0
	jal r0, putc
.LBB23_4:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB23_7
.LBB23_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB23_6:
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
	bgt r1, r11, .LBB23_6
.LBB23_7:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end23:
	.size	put_char, .Lfunc_end23-put_char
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
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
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
	addi r15, r0, 48
.LBB24_7:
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
	addi r13, r1, -1
	addi r12, r0, 10
.LBB25_10:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r13, r13, 1
	blt r13, r1, .LBB25_10
.LBB25_11:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	addi r3, r11, 189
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
	addi r14, r0, 48
.LBB25_13:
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
	stw sp+24, r24
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+148
	addi r3, r0, 2
	beq r1, r3, .LBB27_16
.LBB27_1:
	ldw r1, r11+20
	beq r1, r0, .LBB27_14
.LBB27_2:
	addi r13, r11, 189
	addi r14, r11, 80
	addi r15, r11, 194
	addi r20, r0, 1
	lui r21, %hi(io_line)
	addi r16, r0, 91
	lui r22, %hi(on_n)
	lui r23, %hi(on_st)
	addi r24, r0, 48
	addi r17, r0, 10
	addi r18, r0, 90
	jal r0, .LBB27_4
.LBB27_3:
	ldw r1, r11+20
	beq r1, r0, .LBB27_14
.LBB27_4:
	ldw r1, r11+0
	bne r1, r0, .LBB27_7
.LBB27_5:
	ldw r3, r11+4
	bne r3, r20, .LBB27_7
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
.LBB27_10:
	ldw r1, r22+%lo(on_n)
	ble r1, r19, .LBB27_3
.LBB27_11:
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
	jal r0, .LBB27_10
.LBB27_12:
	stw r11+116, r20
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
	ble r1, r19, .LBB27_3
.LBB27_13:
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
	bgt r1, r19, .LBB27_13
	jal r0, .LBB27_3
.LBB27_14:
	ldw r1, r11+0
	ldw r3, r11+12
	blt r1, r3, .LBB27_16
.LBB27_15:
	addi r4, r0, 10
	add r3, r11, r0
	jal r31, put_char
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
.LBB27_16:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, put_char
	ldw r1, r11+0
	addi r1, r1, 1
	stw r11+0, r1
	stw r11+116, r0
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
	beq r5, r0, .LBB34_4
.LBB34_1:
	addi r6, r6, -1
	addi r10, r0, 1
	add r7, r0, r0
.LBB34_2:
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
	bgtu lr, r10, .LBB34_2
.LBB34_3:
	addi r5, r7, 1
	jal r0, .LBB34_5
.LBB34_4:
	addi r5, r0, 1
.LBB34_5:
	addi r1, r1, 12
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r16, r3, r5
	stw sp+1040, r16
	beq r3, r0, .LBB34_11
.LBB34_6:
	addi r3, r0, 9
	add r5, r1, r0
	add r6, r16, r0
.LBB34_7:
	ldbu r7, r5+0
	sgtu r10, r7, r3
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r5+0, r7
	addi r6, r6, -1
	addi r5, r5, 1
	bne r6, r0, .LBB34_7
.LBB34_8:
	addi r3, sp, 1036
	addi r3, r3, 11
	addi r5, r0, 1
.LBB34_9:
	add r6, r16, r0
	add r7, r3, r16
	ldbu r7, r7+0
	bne r7, r0, .LBB34_12
.LBB34_10:
	addi r16, r6, -1
	stw sp+1040, r16
	bgtu r6, r5, .LBB34_9
.LBB34_11:
	stw sp+1036, r0
	add r20, r0, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB34_25
	jal r0, .LBB34_13
.LBB34_12:
	add r16, r6, r0
	addi r5, r0, 6
                                        # implicit-def: $r3
	bgt r14, r5, .LBB34_25
.LBB34_13:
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
	beq r6, r0, .LBB34_17
.LBB34_14:
	addi r7, r8, -1
	addi r10, r0, 1
	add r8, r0, r0
.LBB34_15:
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
	bgtu lr, r10, .LBB34_15
.LBB34_16:
	addi r6, r8, 1
	jal r0, .LBB34_18
.LBB34_17:
	addi r6, r0, 1
.LBB34_18:
	xor r7, r6, r5
	slt r6, r6, r5
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r5, r6
	stw sp+948, r6
	beq r5, r0, .LBB34_24
.LBB34_19:
	addi r4, r4, 12
	addi r5, r0, 9
	add r7, r6, r0
.LBB34_20:
	ldbu r8, r4+0
	sgtu r10, r8, r5
	sub r10, r0, r10
	and r10, r8, r10
	xor r8, r8, r10
	stb r4+0, r8
	addi r7, r7, -1
	addi r4, r4, 1
	bne r7, r0, .LBB34_20
.LBB34_21:
	addi r4, sp, 944
	addi r4, r4, 11
	addi r5, r0, 1
.LBB34_22:
	add r7, r6, r0
	add r6, r4, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB34_25
.LBB34_23:
	addi r6, r7, -1
	stw sp+948, r6
	bgtu r7, r5, .LBB34_22
.LBB34_24:
	stw sp+944, r0
	add r3, r0, r0
.LBB34_25:
	addi r4, r0, 12
	bgtu r14, r4, .LBB34_107
.LBB34_26:
	slli r4, r14, 2
	lui r5, %hi(.LJTI34_0)
	addi r5, r5, %lo(.LJTI34_0)
	add r4, r5, r4
	ldw r4, r4+0
	jalr r0, r4, 0
.LBB34_27:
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
	bne r1, r3, .LBB34_100
.LBB34_28:
	addi r4, sp, 2047
	addi r3, r4, 289
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_84
.LBB34_29:
	addi r4, r0, 1
	blt r3, r4, .LBB34_33
.LBB34_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_31:
	addi r6, sp, 2047
	addi r5, r6, 289
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_97
.LBB34_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_31
.LBB34_33:
	add r3, r0, r0
	jal r0, .LBB34_99
.LBB34_34:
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
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB34_38
.LBB34_36:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB34_37:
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
	bgt r1, r14, .LBB34_37
.LBB34_38:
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
	blt r4, r3, .LBB34_41
.LBB34_39:
	ldw r3, sp+1864
	beq r3, r1, .LBB34_41
.LBB34_40:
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
.LBB34_41:
	addi r3, sp, 1960
	addi r1, sp, 2047
	addi r4, r1, 193
	addi r5, r0, 92
	jal r31, memcpy
	jal r0, .LBB34_109
.LBB34_42:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	add r16, r9, r0
	jal r31, memcpy
	ldw r1, sp+1968
	ble r1, r16, .LBB34_109
.LBB34_43:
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
	jal r0, .LBB34_109
.LBB34_44:
	ldw r7, sp+948
	add r6, r7, r16
	xori r4, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r4, r4, r5
	xori r5, r4, 80
	addi r4, r0, 1
	blt r6, r4, .LBB34_47
.LBB34_45:
	addi r8, sp, 1128
	add r9, r5, r0
.LBB34_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB34_46
.LBB34_47:
	blt r16, r4, .LBB34_54
.LBB34_48:
	addi r8, sp, 944
	blt r7, r4, .LBB34_54
.LBB34_49:
	addi r8, r8, 12
	addi r9, sp, 1128
	add r10, r0, r0
	jal r0, .LBB34_51
.LBB34_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r16, .LBB34_54
.LBB34_51:
	add lr, r1, r10
	add r17, r9, r0
	add r18, r0, r0
.LBB34_52:
	add r21, r10, r18
	bge r21, r5, .LBB34_50
.LBB34_53:
	ldbu r21, lr+0
	add r22, r8, r18
	ldbu r22, r22+0
	mul r21, r22, r21
	ldw r22, r17+0
	add r21, r21, r22
	stw r17+0, r21
	addi r18, r18, 1
	addi r17, r17, 4
	bne r7, r18, .LBB34_52
	jal r0, .LBB34_50
.LBB34_54:
	blt r6, r4, .LBB34_91
.LBB34_55:
	addi r1, sp, 1128
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB34_57
.LBB34_56:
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
	beq r5, r9, .LBB34_85
.LBB34_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB34_56
.LBB34_58:
	srli r16, lr, 31
	srai r17, lr, 2
	add r16, r17, r16
	ldw r17, r1+0
	add r16, r17, r16
	stw r1+0, r16
	jal r0, .LBB34_56
.LBB34_59:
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
	add r14, r1, r0
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r14, .LBB34_63
.LBB34_61:
	lui r17, %hi(on_st)
	addi r18, r0, 48
.LBB34_62:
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
	bgt r1, r14, .LBB34_62
.LBB34_63:
	addi r3, sp, 2047
	ldw r1, r3+201
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+105
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+105, r0
	stw r1+201, r0
	blt r4, r0, .LBB34_93
.LBB34_64:
	addi r3, r1, 97
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+105, r0
	jal r0, .LBB34_94
.LBB34_65:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r20, r1
	sgt r1, r16, r1
	and r1, r3, r1
	stw sp+1960, r1
	jal r0, .LBB34_109
.LBB34_66:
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
	jal r0, .LBB34_68
.LBB34_67:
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
.LBB34_68:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB34_109
.LBB34_69:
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
	bne r1, r3, .LBB34_88
.LBB34_70:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_95
.LBB34_71:
	addi r4, r0, 1
	blt r3, r4, .LBB34_75
.LBB34_72:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_73:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_104
.LBB34_74:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_73
.LBB34_75:
	add r3, r0, r0
	jal r0, .LBB34_106
.LBB34_76:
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
	bne r1, r3, .LBB34_90
.LBB34_77:
	addi r4, sp, 2047
	addi r3, r4, 193
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1128
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB34_96
.LBB34_78:
	addi r4, r0, 1
	blt r3, r4, .LBB34_82
.LBB34_79:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB34_80:
	addi r6, sp, 2047
	addi r5, r6, 193
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1128
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB34_119
.LBB34_81:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB34_80
.LBB34_82:
	add r3, r0, r0
	jal r0, .LBB34_121
.LBB34_83:
	addi r3, sp, 1960
	addi r4, sp, 1036
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1960, r0
	jal r0, .LBB34_109
.LBB34_84:
	slt r3, r3, r4
	jal r0, .LBB34_98
.LBB34_85:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	addi r1, sp, 1960
	addi r1, r1, 11
.LBB34_86:
	add r3, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB34_103
.LBB34_87:
	addi r5, r3, -1
	stw sp+1964, r5
	bgtu r3, r4, .LBB34_86
	jal r0, .LBB34_92
.LBB34_88:
	beq r1, r0, .LBB34_107
.LBB34_89:
	addi r3, sp, 1960
	addi r4, sp, 944
	jal r0, .LBB34_108
.LBB34_90:
	bne r1, r0, .LBB34_107
	jal r0, .LBB34_89
.LBB34_91:
	stw sp+1964, r5
	ldw r1, sp+952
	add r1, r1, r15
	stw sp+1968, r1
	sne r1, r20, r3
	stw sp+1960, r1
	bne r6, r0, .LBB34_103
.LBB34_92:
	stw sp+1960, r0
	bne r14, r19, .LBB34_109
	jal r0, .LBB34_118
.LBB34_93:
	sub r4, r0, r4
	addi r3, r1, 193
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+201, r0
.LBB34_94:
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
	jal r0, .LBB34_109
.LBB34_95:
	slt r3, r3, r4
	jal r0, .LBB34_105
.LBB34_96:
	slt r3, r3, r4
	jal r0, .LBB34_120
.LBB34_97:
	sltu r3, r5, r6
.LBB34_98:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB34_99:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB34_103
.LBB34_100:
	addi r1, r0, 9
	sne r1, r14, r1
	addi r3, r0, 0
	sne r3, r20, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB34_102
.LBB34_101:
	addi r4, r0, 10
	seq r4, r14, r4
	and r3, r4, r3
	beq r3, r0, .LBB34_103
.LBB34_102:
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
.LBB34_103:
	bne r14, r19, .LBB34_109
	jal r0, .LBB34_118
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
	blt r1, r0, .LBB34_89
.LBB34_107:
	addi r3, sp, 1960
	addi r4, sp, 1036
.LBB34_108:
	addi r5, r0, 92
	jal r31, memcpy
	beq r14, r19, .LBB34_118
.LBB34_109:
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
	blt r1, r3, .LBB34_113
.LBB34_110:
	addi r4, sp, 1128
	addi r4, r4, 11
.LBB34_111:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB34_114
.LBB34_112:
	addi r1, r5, -1
	stw sp+1132, r1
	bgtu r5, r3, .LBB34_111
.LBB34_113:
	andi r3, r11, 255
	bgt r1, r3, .LBB34_115
	jal r0, .LBB34_118
.LBB34_114:
	add r1, r5, r0
	andi r3, r11, 255
	ble r1, r3, .LBB34_118
.LBB34_115:
	lui r7, %hi(.L.str.9)
	addi r7, r7, %lo(.L.str.9)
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
	ble r1, r13, .LBB34_118
.LBB34_116:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB34_117:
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
	bgt r1, r13, .LBB34_117
.LBB34_118:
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
.LBB34_119:
	sltu r3, r5, r6
.LBB34_120:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB34_121:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB34_89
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
	.word	.LBB34_69
	.word	.LBB34_76
	.word	.LBB34_65
	.word	.LBB34_83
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
	lui r5, %hi(.L.str.10)
	addi r5, r5, %lo(.L.str.10)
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
	lui r5, %hi(.L.str.11)
	addi r5, r5, %lo(.L.str.11)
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
	addi r1, r0, 33
	bgtu r3, r1, .LBB47_74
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
	lui r7, %hi(.L.str.12)
	addi r7, r7, %lo(.L.str.12)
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
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
	jal r0, .LBB47_66
.LBB47_6:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_8
.LBB47_7:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_8:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_11
.LBB47_9:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_11
.LBB47_10:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_11:
	feq.d r1, r12, r16
	bne r1, r0, .LBB47_74
	jal r0, .LBB47_22
.LBB47_12:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB47_74
.LBB47_13:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_15
.LBB47_14:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB47_15:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB47_74
.LBB47_16:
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
	jal r0, sinh
.LBB47_18:
	feq.d r11, r12, r16
	xori r1, r11, 1
	bne r1, r0, .LBB47_21
.LBB47_19:
	flt.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_21
.LBB47_20:
	lui r7, %hi(.L.str.22)
	addi r7, r7, %lo(.L.str.22)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_21:
	bne r11, r0, .LBB47_74
.LBB47_22:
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
.LBB47_23:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_26
.LBB47_24:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_26
.LBB47_25:
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_26:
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
.LBB47_27:
	flt.d r1, r14, r12
	jal r0, .LBB47_53
.LBB47_28:
	feq.d r1, r12, r16
	bne r1, r0, .LBB47_74
.LBB47_29:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	ldw r1, sp+20
	fcvt.d.w r16, r1
	jal r0, .LBB47_74
.LBB47_30:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB47_60
.LBB47_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB47_57
.LBB47_32:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_34
.LBB47_33:
	lui r7, %hi(.L.str.14)
	addi r7, r7, %lo(.L.str.14)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_34:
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
	jal r0, .LBB47_74
.LBB47_35:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_37
.LBB47_36:
	lui r7, %hi(.L.str.15)
	addi r7, r7, %lo(.L.str.15)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_37:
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
.LBB47_38:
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
.LBB47_39:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_41
.LBB47_40:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_41:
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
.LBB47_42:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_44
.LBB47_43:
	lui r7, %hi(.L.str.16)
	addi r7, r7, %lo(.L.str.16)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_44:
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
.LBB47_45:
	fabs.d r6, r12
	lui r1, %hi(.LCPI47_3)
	addi r1, r1, %lo(.LCPI47_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB47_47
.LBB47_46:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_47:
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
	jal r0, .LBB47_74
.LBB47_48:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_50
.LBB47_49:
	lui r7, %hi(.L.str.13)
	addi r7, r7, %lo(.L.str.13)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_50:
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
.LBB47_51:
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
	jal r0, .LBB47_55
.LBB47_52:
	flt.d r1, r12, r14
.LBB47_53:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
	jal r0, .LBB47_74
.LBB47_54:
	add r3, r12, r0
	add r4, r13, r0
.LBB47_55:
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
.LBB47_56:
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
.LBB47_57:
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
.LBB47_58:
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
.LBB47_59:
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
.LBB47_60:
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
.LBB47_61:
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
.LBB47_62:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_65
.LBB47_63:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_65
.LBB47_64:
	lui r7, %hi(.L.str.20)
	addi r7, r7, %lo(.L.str.20)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB47_65:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
.LBB47_66:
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
	jal r0, .LBB47_74
.LBB47_67:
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
	lui r5, %hi(.L.str.23)
	addi r5, r5, %lo(.L.str.23)
	addi r11, sp, 20
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	jal r0, .LBB47_73
.LBB47_68:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB47_70
.LBB47_69:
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
.LBB47_70:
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
.LBB47_71:
	feq.d r1, r12, r16
	bne r1, r0, .LBB47_74
.LBB47_72:
	addi r5, sp, 20
	add r3, r12, r0
	add r4, r13, r0
	jal r31, frexp
	fcvt.w.d r5, r14
	add r3, r1, r0
	add r4, r2, r0
	jal r31, ldexp
.LBB47_73:
	add r16, r1, r0
	add r17, r2, r0
.LBB47_74:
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
.Lfunc_end47:
	.size	pli_math, .Lfunc_end47-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI47_0,@object
.LJTI47_0:
	.word	.LBB47_2
	.word	.LBB47_38
	.word	.LBB47_48
	.word	.LBB47_32
	.word	.LBB47_35
	.word	.LBB47_54
	.word	.LBB47_30
	.word	.LBB47_31
	.word	.LBB47_42
	.word	.LBB47_39
	.word	.LBB47_58
	.word	.LBB47_17
	.word	.LBB47_16
	.word	.LBB47_61
	.word	.LBB47_45
	.word	.LBB47_51
	.word	.LBB47_59
	.word	.LBB47_56
	.word	.LBB47_5
	.word	.LBB47_23
	.word	.LBB47_62
	.word	.LBB47_6
	.word	.LBB47_18
	.word	.LBB47_12
	.word	.LBB47_69
	.word	.LBB47_70
	.word	.LBB47_68
	.word	.LBB47_67
	.word	.LBB47_13
	.word	.LBB47_27
	.word	.LBB47_52
	.word	.LBB47_74
	.word	.LBB47_28
	.word	.LBB47_71
	.size	.LJTI47_0, 136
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
	bge r7, r1, .LBB58_2
.LBB58_1:
	addi r1, r0, 1
	bge r11, r1, .LBB58_3
	jal r0, .LBB58_5
.LBB58_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB58_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB58_4:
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
	bne r11, r6, .LBB58_4
.LBB58_5:
	blt r12, r16, .LBB58_10
.LBB58_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB58_8
.LBB58_7:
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
	beq r12, r6, .LBB58_10
.LBB58_8:
	add r7, r16, r0
	bge r6, r11, .LBB58_7
.LBB58_9:
	srli r7, r6, 3
	add r7, r3, r7
	ldbu r7, r7+0
	andi r8, r6, 7
	srl r8, r1, r8
	and r7, r8, r7
	seq r7, r7, r4
	jal r0, .LBB58_7
.LBB58_10:
	addi r1, sp, 24
	beq r3, r1, .LBB58_12
.LBB58_11:
	jal r31, free
.LBB58_12:
	ldw r16, sp+536
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end58:
	.size	pli_bitput, .Lfunc_end58-pli_bitput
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
	lui r7, %hi(.L.str.103)
	addi r7, r7, %lo(.L.str.103)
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
	beq r1, r0, .LBB63_13
.LBB63_1:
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
	bne r5, r1, .LBB63_4
.LBB63_2:
	ldw r4, r13+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB63_8
.LBB63_3:
	ldw r1, r17+%lo(on_st)
	add r1, r1, r19
	ldw r5, r1+32
.LBB63_4:
	stw r16+0, r5
	lui r15, %hi(on_n)
	ldw r1, r15+%lo(on_n)
	ble r1, r11, .LBB63_6
.LBB63_5:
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
	bgt r1, r11, .LBB63_5
.LBB63_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r13+0, r14
.LBB63_7:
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
.LBB63_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.104)
	addi r7, r7, %lo(.L.str.104)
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
	ble r1, r12, .LBB63_10
.LBB63_9:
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
	bgt r1, r12, .LBB63_9
.LBB63_10:
	ble r1, r11, .LBB63_12
.LBB63_11:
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
	bgt r1, r11, .LBB63_11
.LBB63_12:
	add r12, r0, r0
	jal r0, .LBB63_7
.LBB63_13:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.77)
	addi r4, r4, %lo(.L.str.77)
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
	blt r13, r15, .LBB64_3
.LBB64_1:
	addi r3, r12, 1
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
	bne r13, r7, .LBB64_2
.LBB64_3:
	add r3, r12, r13
	stb r3+1, r1
	addi r1, r0, 66
	stb r3+2, r1
	ldw r1, r11+20
	ldw r4, r11+60
	beq r1, r0, .LBB64_5
.LBB64_4:
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB64_7
.LBB64_5:
	beq r4, r0, .LBB64_7
.LBB64_6:
	addi r4, r0, 32
	add r3, r11, r0
	jal r31, out_symbol
.LBB64_7:
	addi r14, r13, 3
	stw r11+60, r15
	ldw r1, r11+0
	beq r1, r0, .LBB64_10
.LBB64_8:
	ldw r3, r11+12
	sub r1, r3, r1
	ble r14, r1, .LBB64_10
.LBB64_9:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
.LBB64_10:
	addi r1, r0, -2
	blt r13, r1, .LBB64_13
.LBB64_11:
	add r13, r12, r0
.LBB64_12:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, -1
	addi r13, r13, 1
	bne r14, r0, .LBB64_12
.LBB64_13:
	add r3, r12, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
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
	lui r1, %hi(.L.str.24)
	addi r1, r1, %lo(.L.str.24)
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
	addi r16, r0, 48
.LBB77_6:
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
	lui r5, %hi(.L.str.25)
	addi r5, r5, %lo(.L.str.25)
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
	addi r14, r0, 48
.LBB84_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	blt r5, r11, .LBB84_4
.LBB84_3:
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
	addi r14, r0, 48
.LBB85_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-48
	ble r5, r11, .LBB85_4
.LBB85_3:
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
	blt r1, r19, .LBB86_7
.LBB86_1:
	addi r4, r0, 48
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -24
	jal r0, .LBB86_3
.LBB86_2:
	addi r3, r3, -1
	addi r1, r1, -48
	bleu r3, r19, .LBB86_7
.LBB86_3:
	ldw r4, r1+-24
	bne r4, r15, .LBB86_7
.LBB86_4:
	ldw r4, r1+-20
	bne r4, r19, .LBB86_2
.LBB86_5:
	ldw r4, r1+-16
	bne r4, r16, .LBB86_2
.LBB86_6:
	stw r1+-4, r14
	stw r1+0, r13
	stw r1+-12, r11
	jal r0, .LBB86_11
.LBB86_7:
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
	addi r4, sp, 28
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB86_11:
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
.LBB86_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.76)
	addi r4, r4, %lo(.L.str.76)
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
	addi r8, r0, 48
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB87_3
.LBB87_2:
	addi r6, r6, -1
	addi r8, r8, -48
	bleu r6, r5, .LBB87_7
.LBB87_3:
	add r1, r7, r8
	ldw r9, r1+-48
	bne r9, r4, .LBB87_7
.LBB87_4:
	ldw r9, r1+-44
	bne r9, r5, .LBB87_2
.LBB87_5:
	ldw r9, r1+-40
	bne r9, r3, .LBB87_2
.LBB87_6:
	sub r5, r0, r8
	addi r3, r1, -48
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
	addi r23, r0, 11
	blt r17, r23, .LBB88_8
.LBB88_1:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB88_3
	jal r0, .LBB88_11
.LBB88_2:
	ldw r1, r1+196
	beq r1, r0, .LBB88_8
.LBB88_3:
	addi r3, r1, 188
	bgtu r3, r17, .LBB88_2
.LBB88_4:
	addi r3, r1, 195
	bleu r3, r17, .LBB88_2
.LBB88_5:
	addi r1, r1, 80
	stw sp+60, r1
	lui r20, %hi(onkey_s)
	ldw r1, r20+%lo(onkey_s)
	beq r1, r0, .LBB88_11
.LBB88_6:
	lui r19, %hi(onkey_n)
	ldw r1, r19+%lo(onkey_n)
	addi r3, r1, 1
	jal r31, malloc
	stw sp+64, r1
	beq r1, r0, .LBB88_11
.LBB88_7:
	ldw r4, r20+%lo(onkey_s)
	ldw r5, r19+%lo(onkey_n)
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r19+%lo(onkey_n)
	stw sp+68, r1
	jal r0, .LBB88_11
.LBB88_8:
	addi r1, r0, 1
	bne r17, r1, .LBB88_11
.LBB88_9:
	lui r1, %hi(io_cur)
	ldw r1, r1+%lo(io_cur)
	beq r1, r0, .LBB88_11
.LBB88_10:
	addi r1, r1, 80
	stw sp+60, r1
.LBB88_11:
	beq r18, r0, .LBB88_14
.LBB88_12:
	addi r1, r0, 1
	sgt r1, r14, r1
	sub r1, r0, r1
	xori r3, r14, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+52, r1
	beq r1, r0, .LBB88_57
.LBB88_13:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r14, r0
	jal r31, memcpy
	stw sp+56, r14
.LBB88_14:
	lui r19, %hi(on_n)
	ldw r14, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r14, r3, .LBB88_17
.LBB88_15:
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
.LBB88_16:
	add r18, r1, r0
	ldw r14, r19+%lo(on_n)
.LBB88_17:
	mul r24, r14, r11
	add r3, r18, r24
	addi r4, sp, 24
	add r5, r11, r0
	jal r31, memcpy
	addi r1, r14, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	bge r14, r21, .LBB88_19
	jal r0, .LBB88_30
.LBB88_18:
	addi r1, r1, -1
	addi r24, r24, -48
	bleu r1, r21, .LBB88_30
.LBB88_19:
	add r3, r18, r24
	ldw r4, r3+-44
	bne r4, r21, .LBB88_18
.LBB88_20:
	ldw r4, r3+-40
	bne r4, r17, .LBB88_18
.LBB88_21:
	ldw r1, r3+-36
	andi r3, r1, 1
	beq r3, r0, .LBB88_23
.LBB88_22:
	lui r8, %hi(.L.str.78)
	addi r8, r8, %lo(.L.str.78)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r24
	ldw r1, r1+-36
.LBB88_23:
	andi r1, r1, 2
	bne r1, r0, .LBB88_30
.LBB88_24:
	addi r1, r0, 8
	beq r17, r1, .LBB88_64
.LBB88_25:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r0
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
	addi r1, r0, 6
	bgtu r17, r1, .LBB88_54
.LBB88_26:
	sll r1, r21, r17
	andi r1, r1, 92
	beq r1, r0, .LBB88_54
.LBB88_27:
	lui r8, %hi(.L.str.79)
	addi r8, r8, %lo(.L.str.79)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB88_29
.LBB88_28:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r13, r0
	add r5, r12, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB88_29:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.LBB88_30:
	blt r17, r23, .LBB88_32
.LBB88_31:
	lui r1, %hi(pli_files)
	ldw r18, r1+%lo(pli_files)
	bne r18, r0, .LBB88_40
.LBB88_32:
	addi r1, r17, -5
	addi r3, r0, 5
	bgtu r1, r3, .LBB88_47
.LBB88_33:
	slli r1, r1, 2
	lui r3, %hi(.LJTI88_0)
	addi r3, r3, %lo(.LJTI88_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB88_34:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB88_36
.LBB88_35:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB88_36:
	lui r11, %hi(stderr)
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.84)
	addi r4, r4, %lo(.L.str.84)
	lui r5, %hi(.L.str.96)
	addi r5, r5, %lo(.L.str.96)
	lui r6, %hi(.L.str.102)
	addi r6, r6, %lo(.L.str.102)
	add r7, r12, r0
	add r8, r13, r0
	jal r31, fprintf
	beq r15, r0, .LBB88_38
.LBB88_37:
	ldw r3, r11+%lo(stderr)
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
	add r5, r15, r0
	jal r31, fprintf
.LBB88_38:
	ldw r4, r11+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	jal r0, .LBB88_54
.LBB88_39:
	ldw r18, r18+196
	beq r18, r0, .LBB88_32
.LBB88_40:
	addi r1, r18, 188
	bgtu r1, r17, .LBB88_39
.LBB88_41:
	addi r3, r18, 195
	bleu r3, r17, .LBB88_39
.LBB88_42:
	sub r1, r17, r1
	addi r3, r0, 6
	beq r1, r3, .LBB88_54
.LBB88_43:
	bne r1, r21, .LBB88_50
.LBB88_44:
	ldw r1, r18+148
	bne r1, r22, .LBB88_52
.LBB88_45:
	ldw r1, r18+156
	ldw r3, r18+160
	bge r1, r3, .LBB88_55
.LBB88_46:
	ldw r3, r18+152
	addi r4, r1, 1
	stw r18+156, r4
	add r1, r3, r1
	addi r3, r0, 12
	stb r1+0, r3
	jal r0, .LBB88_53
.LBB88_47:
	addi r18, r17, -11
	lui r8, %hi(.L.str.102)
	addi r8, r8, %lo(.L.str.102)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
	addi r1, r0, -10
	bltu r18, r1, .LBB88_54
.LBB88_48:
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
	ble r1, r12, .LBB88_54
.LBB88_49:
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
	bgt r1, r12, .LBB88_49
	jal r0, .LBB88_54
.LBB88_50:
	lui r8, %hi(.L.str.102)
	addi r8, r8, %lo(.L.str.102)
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
	ble r1, r12, .LBB88_54
.LBB88_51:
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
	bgt r1, r12, .LBB88_51
	jal r0, .LBB88_54
.LBB88_52:
	ldw r4, r18+76
	addi r3, r0, 12
	jal r31, putc
.LBB88_53:
	stw r18+0, r0
	stw r18+4, r21
	ldw r1, r18+8
	addi r1, r1, 1
	stw r18+8, r1
	stw r18+116, r0
.LBB88_54:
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
.LBB88_55:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.75)
	addi r7, r7, %lo(.L.str.75)
	addi r3, r0, 8
	addi r4, r0, 1002
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	ldw r1, r19+%lo(on_n)
	ble r1, r12, .LBB88_53
.LBB88_56:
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
	bgt r1, r12, .LBB88_56
	jal r0, .LBB88_53
.LBB88_57:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.77)
	addi r4, r4, %lo(.L.str.77)
	jal r0, .LBB88_63
.LBB88_58:
	lui r11, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB88_60
.LBB88_59:
	ldbu r1, r11+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB88_61
.LBB88_60:
	lui r8, %hi(.L.str.102)
	addi r8, r8, %lo(.L.str.102)
	add r3, r17, r0
	add r4, r13, r0
	add r5, r12, r0
	add r6, r16, r0
	add r7, r15, r0
	jal r31, comment
.LBB88_61:
	stb r11+%lo(err_quiet), r0
	addi r3, r0, 1
	add r4, r12, r0
	add r5, r13, r0
	jal r31, terminate
.LBB88_62:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.76)
	addi r4, r4, %lo(.L.str.76)
.LBB88_63:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB88_64:
	add r1, r18, r24
	ldw r4, r1+-28
	ldw r3, r1+-24
	jalr lr, r4, 0
	jal r0, .LBB88_27
.Lfunc_end88:
	.size	interrupt, .Lfunc_end88-interrupt
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI88_0,@object
.LJTI88_0:
	.word	.LBB88_34
	.word	.LBB88_47
	.word	.LBB88_47
	.word	.LBB88_58
	.word	.LBB88_54
	.word	.LBB88_58
	.size	.LJTI88_0, 24
                                        # -- End function
	.text
	.globl	pli_iocond                      # -- Begin function pli_iocond
	.p2align	2
	.type	pli_iocond,@function
pli_iocond:                             # @pli_iocond
# %bb.0:
	add r1, r3, r4
	addi r1, r1, 188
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
	addi r5, r0, 48
	mul r5, r4, r5
	addi r12, r5, -12
	addi r4, r4, 1
	addi r5, r0, 2
.LBB90_2:
	add r6, r1, r12
	ldw r7, r6+-32
	beq r7, r5, .LBB90_4
.LBB90_3:
	addi r12, r12, -48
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
	ldw r1, r1+196
	beq r1, r0, .LBB91_8
.LBB91_3:
	addi r4, r1, 188
	bgtu r4, r3, .LBB91_2
.LBB91_4:
	addi r7, r1, 195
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
	addi r14, r0, 48
.LBB91_7:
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
	addi r14, r0, 48
.LBB91_11:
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
	addi r14, r0, 48
.LBB91_17:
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
	addi r16, r0, 48
.LBB92_8:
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
	addi r14, r0, 48
.LBB92_13:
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
	addi r14, r0, 48
.LBB93_15:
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
	addi r14, r0, 48
.LBB94_6:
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
	addi r4, r0, 48
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -44
	addi r3, r3, 1
	addi r4, r0, 2
.LBB95_2:
	ldw r5, r1+0
	beq r5, r4, .LBB95_5
.LBB95_3:
	addi r1, r1, -48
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
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -20
	addi r5, r5, 1
	addi r6, r0, 2
.LBB96_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB96_4
.LBB96_3:
	addi r4, r4, -48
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
	addi r14, r0, 48
	blt r7, r6, .LBB97_10
.LBB97_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -20
	addi r7, r7, 1
	addi r8, r0, 2
.LBB97_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB97_4
.LBB97_3:
	addi r1, r1, -48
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
	lui r7, %hi(.L.str.26)
	addi r7, r7, %lo(.L.str.26)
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
	ldw r3, r1+-20
	jal r31, free
	ldw r1, r13+%lo(on_st)
	ldw r3, r12+%lo(on_n)
	mul r3, r3, r14
	add r1, r1, r3
	ldw r3, r1+40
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
	lui r4, %hi(.L.str.27)
	addi r4, r4, %lo(.L.str.27)
	lui r3, %hi(pli_sysprint+80)
	addi r3, r3, %lo(pli_sysprint+80)
	jal r31, strcpy
	lui r4, %hi(.L.str.28)
	addi r4, r4, %lo(.L.str.28)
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
	ldw r5, r5+196
	beq r5, r0, .LBB98_4
.LBB98_3:
	bne r5, r4, .LBB98_2
	jal r0, .LBB98_5
.LBB98_4:
	lui r4, %hi(pli_sysin+196)
	stw r4+%lo(pli_sysin+196), r3
	lui r3, %hi(pli_sysin)
	addi r3, r3, %lo(pli_sysin)
	stw r1+%lo(pli_files), r3
.LBB98_5:
	lui r4, %hi(pli_sysprint)
	addi r4, r4, %lo(pli_sysprint)
	add r5, r3, r0
	beq r3, r4, .LBB98_9
.LBB98_6:
	ldw r5, r5+196
	beq r5, r0, .LBB98_8
.LBB98_7:
	bne r5, r4, .LBB98_6
	jal r0, .LBB98_9
.LBB98_8:
	lui r5, %hi(pli_sysprint+196)
	stw r5+%lo(pli_sysprint+196), r3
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
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	lui r1, %hi(pli_files)
	ldw r11, r1+%lo(pli_files)
	beq r11, r0, .LBB99_2
.LBB99_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+196
	bne r11, r0, .LBB99_1
.LBB99_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end99:
	.size	pli_finish, .Lfunc_end99-pli_finish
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
	beq r11, r0, .LBB100_2
.LBB100_1:
	add r3, r11, r0
	jal r31, file_close
	ldw r11, r11+196
	bne r11, r0, .LBB100_1
.LBB100_2:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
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
	addi r14, r0, 48
.LBB101_3:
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
	.globl	pli_retc                        # -- Begin function pli_retc
	.p2align	2
	.type	pli_retc,@function
pli_retc:                               # @pli_retc
# %bb.0:
	lui r1, %hi(pli_rc)
	stw r1+%lo(pli_rc), r3
	jalr r0, r31, 0
.Lfunc_end102:
	.size	pli_retc, .Lfunc_end102-pli_retc
                                        # -- End function
	.globl	pli_retv                        # -- Begin function pli_retv
	.p2align	2
	.type	pli_retv,@function
pli_retv:                               # @pli_retv
# %bb.0:
	lui r1, %hi(pli_rc)
	ldw r1, r1+%lo(pli_rc)
	jalr r0, r31, 0
.Lfunc_end103:
	.size	pli_retv, .Lfunc_end103-pli_retv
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
.Lfunc_end104:
	.size	pli_stop, .Lfunc_end104-pli_stop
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
	bne r4, r0, .LBB105_4
.LBB105_1:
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
	ble r1, r12, .LBB105_4
.LBB105_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB105_3:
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
	bgt r1, r12, .LBB105_3
.LBB105_4:
	jal r31, end_line
	add r3, r11, r0
	jal r31, exit
.Lfunc_end105:
	.size	terminate, .Lfunc_end105-terminate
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
	bne r1, r0, .LBB106_4
.LBB106_1:
	lui r7, %hi(.L.str.29)
	addi r7, r7, %lo(.L.str.29)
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
	ble r1, r12, .LBB106_4
.LBB106_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB106_3:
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
	bgt r1, r12, .LBB106_3
.LBB106_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end106:
	.size	pli_alloc, .Lfunc_end106-pli_alloc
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
	bne r3, r0, .LBB107_4
.LBB107_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.30)
	addi r7, r7, %lo(.L.str.30)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB107_4
.LBB107_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB107_3:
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
	bgt r1, r12, .LBB107_3
.LBB107_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end107:
	.size	pli_free, .Lfunc_end107-pli_free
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
	ble r3, r4, .LBB108_5
.LBB108_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.31)
	addi r13, r13, %lo(.L.str.31)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 48
	jal r0, .LBB108_3
.LBB108_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB108_5
.LBB108_3:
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
	ble r1, r16, .LBB108_2
.LBB108_4:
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
	bgt r1, r16, .LBB108_4
	jal r0, .LBB108_2
.LBB108_5:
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
.Lfunc_end108:
	.size	pli_area_alloc, .Lfunc_end108-pli_area_alloc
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
	blt r14, r0, .LBB109_2
.LBB109_1:
	ldw r1, r11+0
	blt r14, r1, .LBB109_5
.LBB109_2:
	lui r7, %hi(.L.str.32)
	addi r7, r7, %lo(.L.str.32)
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
	ble r1, r13, .LBB109_5
.LBB109_3:
	lui r16, %hi(on_st)
	addi r17, r0, 48
.LBB109_4:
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
	bgt r1, r13, .LBB109_4
.LBB109_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB109_7
.LBB109_6:
	stw r11+4, r14
.LBB109_7:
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
.Lfunc_end109:
	.size	pli_area_free, .Lfunc_end109-pli_area_free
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
	bge r4, r14, .LBB110_3
.LBB110_1:
	add r11, r4, r0
	add r12, r3, r0
.LBB110_2:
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
	blt r11, r14, .LBB110_2
.LBB110_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end110:
	.size	pli_replicate, .Lfunc_end110-pli_replicate
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end111:
	.size	pli_area_init, .Lfunc_end111-pli_area_init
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
	ble r5, r1, .LBB112_5
.LBB112_1:
	lui r14, %hi(.L.str.33)
	addi r14, r14, %lo(.L.str.33)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 48
	jal r0, .LBB112_3
.LBB112_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB112_5
.LBB112_3:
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
	ble r1, r17, .LBB112_2
.LBB112_4:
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
	bgt r1, r17, .LBB112_4
	jal r0, .LBB112_2
.LBB112_5:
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
.Lfunc_end112:
	.size	pli_area_copy, .Lfunc_end112-pli_area_copy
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
	ble r1, r11, .LBB113_3
.LBB113_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB113_2:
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
	bgt r1, r11, .LBB113_2
.LBB113_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end113:
	.size	pli_select_error, .Lfunc_end113-pli_select_error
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
	lui r7, %hi(.L.str.35)
	addi r7, r7, %lo(.L.str.35)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB114_3
.LBB114_1:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB114_2:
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
	bgt r1, r11, .LBB114_2
.LBB114_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end114:
	.size	pli_no_return, .Lfunc_end114-pli_no_return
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
	beq r5, r0, .LBB115_3
.LBB115_1:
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
.LBB115_2:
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
	bne r18, r0, .LBB115_2
	jal r0, .LBB115_4
.LBB115_3:
	add r1, r0, r0
.LBB115_4:
	add r4, r0, r0
	stw sp+148, r0
	addi r6, r3, -819
	addi r7, r0, -4
	addi r8, r3, -820
	addi r9, r0, 9
	addi r17, r0, 0
	add r10, r0, r0
.LBB115_5:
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
	bne r16, r0, .LBB115_5
.LBB115_6:
	addi r15, r13, 3
	addi r18, r0, 1
	addi r1, sp, 92
	blt r15, r18, .LBB115_9
.LBB115_7:
	addi r4, r0, 32
	add r6, r15, r0
.LBB115_8:
	stb r1+0, r4
	addi r6, r6, -1
	addi r1, r1, 1
	bne r6, r0, .LBB115_8
.LBB115_9:
	addi r1, sp, 92
	add r1, r1, r13
	addi r6, sp, 232
	add r7, r0, r0
.LBB115_10:
	ldbu r4, r6+0
	add r8, r1, r7
	stb r8+2, r4
	addi r4, r7, -1
	add r8, r3, r7
	addi r6, r6, 1
	add r7, r4, r0
	bne r8, r18, .LBB115_10
.LBB115_11:
	addi r19, r0, -1
	bgt r5, r19, .LBB115_14
.LBB115_12:
	add r1, r13, r4
	addi r1, r1, 3
	blt r1, r18, .LBB115_14
.LBB115_13:
	addi r1, sp, 92
	add r1, r1, r13
	add r1, r1, r4
	addi r3, r0, 45
	stb r1+2, r3
.LBB115_14:
	addi r16, sp, 232
	addi r4, sp, 140
	addi r5, r0, 92
	add r3, r16, r0
	jal r31, memcpy
	add r3, r16, r0
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r4, sp+236
	blt r4, r18, .LBB115_17
.LBB115_15:
	addi r1, sp, 232
	addi r5, r1, 11
	addi r6, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB115_16:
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
	bgtu r7, r18, .LBB115_16
	jal r0, .LBB115_18
.LBB115_17:
	add r1, r0, r0
	add r3, r0, r0
.LBB115_18:
	addi r4, r0, 64
	slt r4, r14, r4
	sub r4, r0, r4
	xori r5, r14, 64
	and r4, r5, r4
	xori r9, r4, 64
	addi r4, sp, 28
	blt r14, r18, .LBB115_21
.LBB115_19:
	addi r5, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
.LBB115_20:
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
	bne r5, r19, .LBB115_20
.LBB115_21:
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
.Lfunc_end115:
	.size	pli_eout_int, .Lfunc_end115-pli_eout_int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function eout
	.type	.LCPI116_0,@object
.LCPI116_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI116_0, 8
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
	bleu r3, r19, .LBB116_1
	jal r0, .LBB116_188
.LBB116_1:
	add r15, r7, r0
	add r16, r6, r0
	ldw r17, r4+4
	ldw r18, r4+8
	ldw r12, r4+20
	slli r3, r3, 2
	lui r6, %hi(.LJTI116_0)
	addi r6, r6, %lo(.LJTI116_0)
	add r3, r6, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB116_2:
	addi r14, r0, 0
	sgt r15, r18, r14
	sub r1, r0, r15
	and r13, r18, r1
	ldw r1, r5+0
	beq r1, r0, .LBB116_43
.LBB116_3:
	ldw r3, r5+4
	addi r1, r0, 1
	blt r3, r1, .LBB116_51
.LBB116_4:
	addi r1, r5, 12
	addi r4, r3, -1
.LBB116_5:
	add r3, r4, r0
	ldbu r4, r1+0
	sne r16, r4, r14
	bne r4, r0, .LBB116_7
.LBB116_6:
	addi r4, r3, -1
	addi r1, r1, 1
	bne r3, r0, .LBB116_5
.LBB116_7:
	ldw r1, r5+8
	ble r1, r13, .LBB116_58
	jal r0, .LBB116_52
.LBB116_8:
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
	blt r16, r3, .LBB116_37
.LBB116_9:
	add r14, r8, r0
	addi r17, r0, 49
	lui r18, %hi(.L.str.74)
	addi r18, r18, %lo(.L.str.74)
	add r19, r0, r0
	add r20, r0, r0
	jal r0, .LBB116_11
.LBB116_10:
	add r1, r3, r18
	ldb r4, r1+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r20, r20, 1
	add r19, r19, r12
	beq r20, r16, .LBB116_38
.LBB116_11:
	add r1, r19, r0
	add r4, r12, r0
	add r3, r0, r0
	jal r0, .LBB116_13
.LBB116_12:
	addi r4, r4, -1
	addi r1, r1, 1
	beq r4, r0, .LBB116_10
.LBB116_13:
	slli r3, r3, 1
	bge r1, r13, .LBB116_12
.LBB116_14:
	add r5, r14, r1
	ldbu r5, r5+0
	seq r5, r5, r17
	or  r3, r3, r5
	jal r0, .LBB116_12
.LBB116_15:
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
	beq r1, r0, .LBB116_41
.LBB116_16:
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
	bge r12, r1, .LBB116_17
	jal r0, .LBB116_188
.LBB116_17:
	addi r13, sp, 64
.LBB116_18:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB116_18
	jal r0, .LBB116_188
.LBB116_19:
	addi r1, r0, 0
	slt r1, r17, r1
	xor r3, r15, r17
	sub r1, r0, r1
	and r1, r3, r1
	xor r12, r17, r1
	addi r1, r0, 1
	bge r12, r1, .LBB116_20
	jal r0, .LBB116_188
.LBB116_20:
	addi r13, r0, 32
	add r14, r0, r0
	jal r0, .LBB116_22
.LBB116_21:
	add r3, r11, r0
	jal r31, out_symbol
	addi r14, r14, 1
	bne r12, r14, .LBB116_22
	jal r0, .LBB116_188
.LBB116_22:
	add r4, r13, r0
	bge r14, r15, .LBB116_21
.LBB116_23:
	add r1, r16, r14
	ldbu r4, r1+0
	jal r0, .LBB116_21
.LBB116_24:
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
	lui r14, %hi(.LCPI116_0)
	addi r14, r14, %lo(.LCPI116_0)
	add r16, r10, r0
	beq r10, r0, .LBB116_44
.LBB116_25:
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
	lui r5, %hi(.L.str.105)
	addi r5, r5, %lo(.L.str.105)
	addi r13, sp, 64
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r3, r13, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB116_27
.LBB116_26:
	addi r3, r3, 1
.LBB116_27:
	ldbu r6, r3+-1
	beq r6, r1, .LBB116_26
.LBB116_28:
	beq r6, r0, .LBB116_35
.LBB116_29:
	beq r6, r4, .LBB116_35
.LBB116_30:
	addi r7, r5, 1
	addi r8, sp, 24
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB116_26
.LBB116_31:
	ldw r1, r11+148
	beq r1, r0, .LBB116_48
.LBB116_32:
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
	ble r1, r11, .LBB116_188
.LBB116_33:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB116_34:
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
	bgt r1, r11, .LBB116_34
	jal r0, .LBB116_188
.LBB116_35:
	addi r1, sp, 24
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB116_83
.LBB116_36:
	jal r31, atoi
	add r13, r1, r0
	jal r0, .LBB116_84
.LBB116_37:
	add r16, r0, r0
.LBB116_38:
	ble r15, r16, .LBB116_188
.LBB116_39:
	sub r13, r15, r16
	addi r12, r0, 32
.LBB116_40:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r13, r13, -1
	bne r13, r0, .LBB116_40
	jal r0, .LBB116_188
.LBB116_41:
	addi r4, r0, 63
.LBB116_42:
	add r3, r11, r0
	jal r31, out_symbol
	jal r0, .LBB116_188
.LBB116_43:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB116_58
	jal r0, .LBB116_52
.LBB116_44:
	addi r3, sp, 64
	addi r1, r0, 92
	add r13, r5, r0
	add r4, r5, r0
	add r5, r1, r0
	jal r31, memcpy
	ldw r5, sp+68
	addi r6, r0, 1
	blt r5, r6, .LBB116_85
.LBB116_45:
	addi r1, sp, 64
	addi r7, r1, 11
	add r1, r13, r0
	add r3, r16, r0
.LBB116_46:
	add r4, r5, r0
	addi r5, r5, -1
	add r8, r7, r4
	ldbu r8, r8+0
	bne r8, r0, .LBB116_87
.LBB116_47:
	stw sp+68, r5
	bgtu r4, r6, .LBB116_46
	jal r0, .LBB116_86
.LBB116_48:
	addi r1, r0, 1
	blt r15, r1, .LBB116_50
.LBB116_49:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r15, r15, -1
	addi r16, r16, 1
	bne r15, r0, .LBB116_49
.LBB116_50:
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
.LBB116_51:
	add r16, r0, r0
	ldw r1, r5+8
	ble r1, r13, .LBB116_58
.LBB116_52:
	addi r3, r0, -1
	xor r3, r13, r3
	add r1, r1, r3
	ldw r3, r5+4
	bge r1, r3, .LBB116_58
.LBB116_53:
	addi r20, r5, 12
	add r1, r20, r1
	ldbu r22, r1+0
	add r3, r5, r0
	add r4, r13, r0
	add r21, r5, r0
	jal r31, dec_rescale
	add r4, r21, r0
	bltu r22, r19, .LBB116_59
.LBB116_54:
	ldw r1, r4+4
	sgt r3, r1, r14
	sub r3, r0, r3
	and r1, r1, r3
	addi r3, r0, 8
	addi r5, r0, 80
	add r6, r0, r0
.LBB116_55:
	beq r1, r6, .LBB116_140
.LBB116_56:
	add r7, r20, r6
	ldbu r8, r7+0
	bleu r8, r3, .LBB116_141
.LBB116_57:
	stb r7+0, r0
	addi r6, r6, 1
	bne r6, r5, .LBB116_55
	jal r0, .LBB116_59
.LBB116_58:
	add r3, r5, r0
	add r4, r13, r0
	add r14, r5, r0
	jal r31, dec_rescale
	add r4, r14, r0
.LBB116_59:
	ldw r1, r4+4
	addi r14, r0, 1
	blt r1, r14, .LBB116_63
.LBB116_60:
	addi r3, r4, 11
.LBB116_61:
	add r5, r1, r0
	add r1, r3, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB116_65
.LBB116_62:
	addi r1, r5, -1
	stw r4+4, r1
	bgtu r5, r14, .LBB116_61
	jal r0, .LBB116_64
.LBB116_63:
	bne r1, r0, .LBB116_65
.LBB116_64:
	stw r4+0, r0
.LBB116_65:
	addi r1, r17, -126
	addi r3, r0, -126
	bgtu r1, r3, .LBB116_69
.LBB116_66:
	blt r17, r14, .LBB116_188
.LBB116_67:
	addi r12, r0, 42
.LBB116_68:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_68
	jal r0, .LBB116_188
.LBB116_69:
	or  r1, r15, r16
	beq r1, r0, .LBB116_77
.LBB116_70:
	ble r18, r0, .LBB116_120
.LBB116_71:
	beq r16, r0, .LBB116_122
.LBB116_72:
	addi r1, r13, 2
	ble r17, r1, .LBB116_142
.LBB116_73:
	addi r1, r0, 17
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 17
	and r1, r3, r1
	xori r3, r1, 17
	addi r5, r3, -2
	sub r1, r5, r13
	ble r1, r0, .LBB116_142
.LBB116_74:
	sub r5, r17, r5
	addi r6, r0, 3
	blt r5, r6, .LBB116_189
.LBB116_75:
	sub r3, r17, r3
	addi r6, r0, 66
	add r5, r0, r0
.LBB116_76:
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
	bne r3, r5, .LBB116_76
	jal r0, .LBB116_190
.LBB116_77:
	addi r1, r0, 15
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 15
	and r1, r3, r1
	xori r3, r1, 15
	sub r1, r17, r3
	addi r5, r3, -1
	beq r1, r0, .LBB116_80
.LBB116_78:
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
.LBB116_79:
	stb r6+0, r7
	addi r6, r6, 1
	addi r8, r8, -1
	bne r8, r0, .LBB116_79
.LBB116_80:
	beq r5, r0, .LBB116_133
.LBB116_81:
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
.LBB116_82:
	add r7, r5, r1
	stb r7+0, r3
	addi r1, r1, 1
	bne r1, r6, .LBB116_82
	jal r0, .LBB116_132
.LBB116_83:
	add r13, r0, r0
.LBB116_84:
	add r1, r19, r0
	add r3, r16, r0
	jal r0, .LBB116_91
.LBB116_85:
	add r6, r0, r0
	add r1, r13, r0
	add r3, r16, r0
	bne r5, r0, .LBB116_90
.LBB116_86:
	lui r4, %hi(.L.str.106)
	addi r4, r4, %lo(.L.str.106)
	addi r3, sp, 24
	jal r31, strcpy
	add r3, r16, r0
	add r1, r13, r0
	add r13, r0, r0
	jal r0, .LBB116_91
.LBB116_87:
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
.LBB116_88:
	ldbu r9, r7+0
	addi r9, r9, 48
	stb r8+0, r9
	addi r6, r6, -1
	addi r8, r8, 1
	addi r7, r7, -1
	bne r6, r0, .LBB116_88
.LBB116_89:
	addi r6, r5, 1
	add r5, r4, r0
.LBB116_90:
	addi r4, sp, 24
	add r4, r4, r6
	stb r4+0, r0
	ldw r4, sp+72
	addi r6, r0, -1
	xor r4, r4, r6
	add r13, r5, r4
.LBB116_91:
	beq r3, r0, .LBB116_93
.LBB116_92:
	ldw r5, r14+4
	ldw r4, r14+0
	flt.d r19, r20, r4
	jal r0, .LBB116_99
.LBB116_93:
	ldw r3, r1+0
	beq r3, r0, .LBB116_98
.LBB116_94:
	ldw r3, r1+4
	addi r19, r0, 1
	blt r3, r19, .LBB116_98
.LBB116_95:
	addi r1, r1, 12
.LBB116_96:
	ldbu r4, r1+0
	bne r4, r0, .LBB116_99
.LBB116_97:
	addi r1, r1, 1
	addi r3, r3, -1
	bne r3, r0, .LBB116_96
.LBB116_98:
	add r19, r0, r0
.LBB116_99:
	addi r23, r0, 1
	addi r1, sp, 24
	addi r16, r0, 48
	jal r0, .LBB116_101
.LBB116_100:
	addi r1, r1, 1
.LBB116_101:
	ldbu r3, r1+0
	beq r3, r16, .LBB116_100
.LBB116_102:
	beq r3, r0, .LBB116_104
.LBB116_103:
	add r23, r0, r0
	jal r0, .LBB116_100
.LBB116_104:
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
	blt r22, r14, .LBB116_109
.LBB116_105:
	add r3, r0, r0
	jal r0, .LBB116_107
.LBB116_106:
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
	beq r21, r3, .LBB116_109
.LBB116_107:
	add r4, r16, r0
	bge r3, r1, .LBB116_106
.LBB116_108:
	addi r4, sp, 24
	add r4, r4, r3
	ldbu r4, r4+0
	jal r0, .LBB116_106
.LBB116_109:
	xor r18, r15, r18
	add r15, r0, r0
	add r20, r0, r0
	bne r23, r0, .LBB116_149
.LBB116_110:
	addi r3, sp, 24
	jal r31, strlen
	ble r1, r21, .LBB116_147
.LBB116_111:
	addi r1, sp, 24
	add r1, r1, r21
	ldb r1, r1+0
	addi r3, r0, 53
	blt r1, r3, .LBB116_147
.LBB116_112:
	blt r22, r14, .LBB116_119
.LBB116_113:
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
.LBB116_114:
	add r5, r3, r1
	ldb r6, r5+0
	ble r6, r4, .LBB116_146
.LBB116_115:
	stb r5+0, r16
	addi r1, r1, -1
	bgt r1, r0, .LBB116_114
.LBB116_116:
	beq r22, r14, .LBB116_119
.LBB116_117:
	add r1, r21, r0
.LBB116_118:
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
	bgt r1, r14, .LBB116_118
.LBB116_119:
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
	jal r0, .LBB116_148
.LBB116_120:
	bne r17, r14, .LBB116_127
.LBB116_121:
	addi r4, r0, 42
	jal r0, .LBB116_42
.LBB116_122:
	addi r1, r13, 1
	ble r17, r1, .LBB116_144
.LBB116_123:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r1, r13
	ble r3, r14, .LBB116_144
.LBB116_124:
	addi r3, r3, -2
	sub r1, r17, r1
	blt r1, r14, .LBB116_195
.LBB116_125:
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
.LBB116_126:
	stb r5+0, r6
	addi r5, r5, 1
	addi r7, r7, -1
	bne r7, r0, .LBB116_126
	jal r0, .LBB116_196
.LBB116_127:
	addi r1, r0, 16
	sltu r1, r17, r1
	sub r1, r0, r1
	xori r3, r17, 16
	and r1, r3, r1
	xori r1, r1, 16
	sub r3, r17, r1
	beq r3, r0, .LBB116_130
.LBB116_128:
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
.LBB116_129:
	stb r5+0, r6
	addi r5, r5, 1
	addi r3, r3, -1
	bne r3, r0, .LBB116_129
.LBB116_130:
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
.LBB116_131:
	add r7, r3, r1
	stb r7+0, r5
	addi r1, r1, 1
	bne r1, r6, .LBB116_131
.LBB116_132:
	add r1, r17, r1
.LBB116_133:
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
.LBB116_134:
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
	beq r1, r0, .LBB116_138
.LBB116_135:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	ldw r12, r1+1388
	blt r12, r14, .LBB116_188
.LBB116_136:
	addi r13, sp, 64
.LBB116_137:
	ldbu r4, r13+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r13, r13, 1
	bne r12, r0, .LBB116_137
	jal r0, .LBB116_188
.LBB116_138:
	addi r12, r0, 42
.LBB116_139:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_139
	jal r0, .LBB116_188
.LBB116_140:
	add r3, r20, r1
	addi r5, r0, 1
	stb r3+0, r5
	addi r1, r1, 1
	stw r4+4, r1
	jal r0, .LBB116_59
.LBB116_141:
	addi r1, r8, 1
	stb r7+0, r1
	jal r0, .LBB116_59
.LBB116_142:
	addi r12, r0, 42
.LBB116_143:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_143
	jal r0, .LBB116_188
.LBB116_144:
	addi r12, r0, 42
.LBB116_145:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_145
	jal r0, .LBB116_188
.LBB116_146:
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
.LBB116_147:
	add r15, r13, r0
.LBB116_148:
	add r20, r19, r0
.LBB116_149:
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
	bgtu r4, r5, .LBB116_153
.LBB116_150:
	addi r4, r15, 999
	addi r5, r0, 1998
	bgtu r4, r5, .LBB116_154
.LBB116_151:
	addi r4, r0, 4
	ble r3, r4, .LBB116_154
.LBB116_152:
	addi r3, r3, -5
	addi r13, r0, 3
	jal r0, .LBB116_162
.LBB116_153:
	addi r4, r0, 3
	bgt r3, r4, .LBB116_161
.LBB116_154:
	beq r12, r0, .LBB116_158
.LBB116_155:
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
	ble r1, r12, .LBB116_158
.LBB116_156:
	lui r15, %hi(on_st)
.LBB116_157:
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
	bgt r1, r12, .LBB116_157
.LBB116_158:
	blt r17, r14, .LBB116_188
.LBB116_159:
	addi r12, r0, 42
.LBB116_160:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_160
	jal r0, .LBB116_188
.LBB116_161:
	addi r3, r3, -4
	addi r13, r0, 2
.LBB116_162:
	beq r3, r0, .LBB116_165
.LBB116_163:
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
.LBB116_164:
	stb r4+0, r5
	addi r4, r4, 1
	addi r6, r6, -1
	bne r6, r0, .LBB116_164
.LBB116_165:
	beq r20, r0, .LBB116_167
.LBB116_166:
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
	jal r0, .LBB116_168
.LBB116_167:
	add r4, r3, r0
.LBB116_168:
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
.LBB116_169:
	add r7, r6, r5
	stb r7+0, r3
	addi r5, r5, 1
	bne r1, r5, .LBB116_169
.LBB116_170:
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
	beq r18, r0, .LBB116_176
.LBB116_171:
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
	blt r18, r14, .LBB116_175
.LBB116_172:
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
.LBB116_173:
	add r6, r4, r5
	stb r6+2, r3
	addi r5, r5, 1
	bne r18, r5, .LBB116_173
.LBB116_174:
	add r1, r1, r5
.LBB116_175:
	addi r1, r1, 2
	jal r0, .LBB116_177
.LBB116_176:
	addi r1, r1, 1
.LBB116_177:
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
	beq r1, r0, .LBB116_185
.LBB116_178:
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
	blt r12, r14, .LBB116_181
.LBB116_179:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r16, r1, 1132
.LBB116_180:
	ldbu r4, r16+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r12, r12, -1
	addi r16, r16, 1
	bne r12, r0, .LBB116_180
.LBB116_181:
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
.LBB116_182:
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
	bgtu r7, r14, .LBB116_182
.LBB116_183:
	addi r1, sp, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r1, r1, 2047
	addi r12, r1, 1124
.LBB116_184:
	ldbu r4, r12+0
	add r3, r11, r0
	jal r31, out_symbol
	addi r13, r13, -1
	addi r12, r12, 1
	bne r13, r0, .LBB116_184
	jal r0, .LBB116_188
.LBB116_185:
	blt r17, r14, .LBB116_188
.LBB116_186:
	addi r12, r0, 42
.LBB116_187:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	addi r17, r17, -1
	bne r17, r0, .LBB116_187
.LBB116_188:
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
.LBB116_189:
	add r5, r0, r0
.LBB116_190:
	addi r6, r0, 45
.LBB116_191:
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
	bne r1, r0, .LBB116_191
.LBB116_192:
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
.LBB116_193:
	add r7, r1, r6
	stb r7+3, r5
	addi r6, r6, 1
	bne r18, r6, .LBB116_193
.LBB116_194:
	add r1, r3, r6
	addi r5, r1, 3
	jal r0, .LBB116_134
.LBB116_195:
	add r1, r0, r0
.LBB116_196:
	beq r3, r0, .LBB116_199
.LBB116_197:
	addi r5, r0, 90
.LBB116_198:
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
	bne r3, r0, .LBB116_198
.LBB116_199:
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
.LBB116_200:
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
	bne r18, r0, .LBB116_200
	jal r0, .LBB116_134
.Lfunc_end116:
	.size	eout, .Lfunc_end116-eout
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI116_0,@object
.LJTI116_0:
	.word	.LBB116_2
	.word	.LBB116_24
	.word	.LBB116_15
	.word	.LBB116_19
	.word	.LBB116_8
	.word	.LBB116_31
	.size	.LJTI116_0, 24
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
	beq r3, r0, .LBB117_4
.LBB117_1:
	addi r4, r5, -1
	addi r8, r0, 1
	add r7, r0, r0
.LBB117_2:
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
	bgtu r9, r8, .LBB117_2
.LBB117_3:
	addi r3, r7, 1
	jal r0, .LBB117_5
.LBB117_4:
	addi r3, r0, 1
.LBB117_5:
	xor r4, r3, r15
	slt r3, r3, r15
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r15, r3
	stw sp+132, r3
	beq r15, r0, .LBB117_11
.LBB117_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r7, r3, r0
.LBB117_7:
	ldbu r8, r1+0
	sgtu r9, r8, r4
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB117_7
.LBB117_8:
	addi r1, sp, 128
	addi r1, r1, 11
	addi r4, r0, 1
.LBB117_9:
	add r7, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB117_12
.LBB117_10:
	addi r3, r7, -1
	stw sp+132, r3
	bgtu r7, r4, .LBB117_9
.LBB117_11:
	stw sp+128, r0
.LBB117_12:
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
	blt r5, r4, .LBB117_15
.LBB117_13:
	addi r1, sp, 220
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB117_14:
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
	bgtu r8, r4, .LBB117_14
	jal r0, .LBB117_16
.LBB117_15:
	add r1, r0, r0
	add r3, r0, r0
.LBB117_16:
	addi r4, r0, 64
	sltu r4, r16, r4
	sub r4, r0, r4
	xori r5, r16, 64
	and r4, r5, r4
	xori r9, r4, 64
	beq r15, r0, .LBB117_19
.LBB117_17:
	addi r4, r9, -1
	addi r5, sp, 16
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB117_18:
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
	bne r4, r10, .LBB117_18
.LBB117_19:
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
.Lfunc_end117:
	.size	pli_eout_dec, .Lfunc_end117-pli_eout_dec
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
	blt r5, r4, .LBB118_3
.LBB118_1:
	addi r1, sp, 240
	addi r6, r1, 11
	addi r7, r0, 10
	add r1, r0, r0
	add r3, r0, r0
.LBB118_2:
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
	bgtu r8, r4, .LBB118_2
	jal r0, .LBB118_4
.LBB118_3:
	add r1, r0, r0
	add r3, r0, r0
.LBB118_4:
	addi r5, r0, 64
	slt r5, r19, r5
	sub r5, r0, r5
	xori r6, r19, 64
	and r5, r6, r5
	xori r9, r5, 64
	addi r5, sp, 20
	blt r13, r4, .LBB118_7
.LBB118_5:
	addi r4, r9, -1
	slli r6, r3, 1
	addi r7, r0, 31
	addi r8, r0, 0
	addi r10, r0, -1
.LBB118_6:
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
	bne r4, r10, .LBB118_6
.LBB118_7:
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
.Lfunc_end118:
	.size	pli_eout_flt, .Lfunc_end118-pli_eout_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function dec_from_dbl
	.type	.LCPI119_0,@object
.LCPI119_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI119_0, 8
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
	lui r1, %hi(.LCPI119_0)
	addi r1, r1, %lo(.LCPI119_0)
	ldw r17, r1+4
	ldw r16, r1+0
	feq.d r1, r14, r16
	beq r1, r0, .LBB119_2
.LBB119_1:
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
.LBB119_2:
	flt.d r1, r14, r16
	fneg.d r4, r14
	xor r3, r5, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r4, r14
	and r1, r3, r1
	xor r6, r14, r1
	lui r5, %hi(.L.str.105)
	addi r5, r5, %lo(.L.str.105)
	addi r12, sp, 52
	addi r4, r0, 64
	add r3, r12, r0
	jal r31, snprintf
	addi r3, r12, 1
	addi r1, r0, 46
	addi r4, r0, 101
	add r5, r0, r0
	jal r0, .LBB119_4
.LBB119_3:
	addi r3, r3, 1
.LBB119_4:
	ldbu r6, r3+-1
	beq r6, r1, .LBB119_3
.LBB119_5:
	beq r6, r0, .LBB119_8
.LBB119_6:
	beq r6, r4, .LBB119_8
.LBB119_7:
	addi r7, r5, 1
	addi r8, sp, 20
	add r5, r8, r5
	stb r5+0, r6
	add r5, r7, r0
	jal r0, .LBB119_3
.LBB119_8:
	addi r1, sp, 20
	add r1, r1, r5
	stb r1+0, r0
	beq r6, r0, .LBB119_10
.LBB119_9:
	jal r31, atoi
	add r12, r1, r0
	jal r0, .LBB119_11
.LBB119_10:
	add r12, r0, r0
.LBB119_11:
	flt.d r13, r14, r16
	addi r3, sp, 20
	jal r31, strlen
	stw r11+0, r13
	addi r5, r0, -1
	xor r3, r12, r5
	add r4, r3, r1
	stw r11+8, r4
	addi r3, r0, 1
	ble r4, r5, .LBB119_14
.LBB119_12:
	addi r5, r0, 60
	bleu r4, r5, .LBB119_18
.LBB119_13:
	addi r5, r0, 92
	add r3, r11, r0
	add r4, r0, r0
	jal r31, memset
	jal r0, .LBB119_1
.LBB119_14:
	sub r5, r0, r4
	addi r4, r11, 12
	sgt r6, r5, r3
	sub r6, r0, r6
	xori r5, r5, 1
	and r5, r5, r6
	xori r5, r5, 1
	addi r6, r0, 79
.LBB119_15:
	ldw r7, r11+4
	bgt r7, r6, .LBB119_17
.LBB119_16:
	addi r8, r7, 1
	stw r11+4, r8
	add r7, r4, r7
	stb r7+0, r0
	addi r5, r5, -1
	bne r5, r0, .LBB119_15
.LBB119_17:
	stw r11+8, r0
.LBB119_18:
	blt r1, r3, .LBB119_22
.LBB119_19:
	addi r5, r11, 12
	addi r4, sp, 20
	addi r6, r4, -1
	addi r7, r0, 79
.LBB119_20:
	ldw r4, r11+4
	bgt r4, r7, .LBB119_23
.LBB119_21:
	add r8, r6, r1
	ldbu r8, r8+0
	addi r8, r8, -48
	addi r9, r4, 1
	stw r11+4, r9
	add r4, r5, r4
	stb r4+0, r8
	addi r1, r1, -1
	bgt r1, r0, .LBB119_20
.LBB119_22:
	ldw r4, r11+4
	blt r4, r3, .LBB119_26
.LBB119_23:
	addi r1, r11, 11
.LBB119_24:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB119_1
.LBB119_25:
	addi r4, r5, -1
	stw r11+4, r4
	bgtu r5, r3, .LBB119_24
	jal r0, .LBB119_27
.LBB119_26:
	bne r4, r0, .LBB119_1
.LBB119_27:
	stw r11+0, r0
	jal r0, .LBB119_1
.Lfunc_end119:
	.size	dec_from_dbl, .Lfunc_end119-dec_from_dbl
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
	bgtu r1, r3, .LBB120_3
.LBB120_1:
	addi r5, sp, 28
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r12, r0
	add r4, r11, r0
	add r8, r15, r0
	jal r31, char_num
	ldw r1, sp+16
	beq r1, r0, .LBB120_3
.LBB120_2:
	ldw r6, sp+24
	ldw r5, sp+20
	addi r3, sp, 28
	jal r31, dec_from_dbl
.LBB120_3:
	addi r16, r0, 1
	sgt r1, r11, r16
	sub r1, r0, r1
	xori r3, r11, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB120_15
.LBB120_4:
	ldw r3, r13+0
	add r9, r0, r0
	addi r4, r0, 5
	bne r3, r4, .LBB120_10
.LBB120_5:
	blt r11, r16, .LBB120_10
.LBB120_6:
	addi r16, r0, 48
	add r3, r0, r0
.LBB120_7:
	add r4, r12, r3
	ldbu r4, r4+0
	andi r5, r4, 254
	bne r5, r16, .LBB120_12
.LBB120_8:
	addi r5, r3, 1
	add r3, r1, r3
	stb r3+0, r4
	add r3, r5, r0
	bne r11, r5, .LBB120_7
.LBB120_9:
	add r9, r11, r0
.LBB120_10:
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
.LBB120_11:
	ldw r16, sp+120
	ldw r15, sp+124
	ldw r14, sp+128
	ldw r13, sp+132
	ldw r12, sp+136
	ldw r11, sp+140
	ldw lr, sp+0
	addi sp, sp, 144
	jalr r0, r31, 0
.LBB120_12:
	add r3, r1, r0
	jal r31, free
	lui r7, %hi(.L.str.37)
	addi r7, r7, %lo(.L.str.37)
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
	ble r1, r11, .LBB120_11
.LBB120_13:
	lui r13, %hi(on_st)
.LBB120_14:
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
	bgt r1, r11, .LBB120_14
	jal r0, .LBB120_11
.LBB120_15:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end120:
	.size	pli_eout_char, .Lfunc_end120-pli_eout_char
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
	beq r1, r0, .LBB121_9
.LBB121_1:
	add r14, r1, r0
	blt r11, r16, .LBB121_7
.LBB121_2:
	addi r1, r0, 0
	add r5, r0, r0
	add r4, r0, r0
	add r3, r0, r0
.LBB121_3:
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
	bne r11, r5, .LBB121_3
.LBB121_4:
	srli r5, r3, 31
	stw sp+20, r5
	stw sp+24, r0
	or  r5, r4, r3
	beq r5, r0, .LBB121_8
.LBB121_5:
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
.LBB121_6:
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
	bne r15, r0, .LBB121_6
	jal r0, .LBB121_8
.LBB121_7:
	stw sp+20, r0
	stw sp+24, r0
.LBB121_8:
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
.LBB121_9:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end121:
	.size	pli_eout_bits, .Lfunc_end121-pli_eout_bits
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
	beq r4, r3, .LBB122_7
.LBB122_1:
	beq r5, r0, .LBB122_7
.LBB122_2:
	lui r7, %hi(.L.str.38)
	addi r7, r7, %lo(.L.str.38)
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
	ble r1, r11, .LBB122_5
.LBB122_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB122_4:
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
	bgt r1, r11, .LBB122_4
.LBB122_5:
	add r1, r0, r0
.LBB122_6:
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
.LBB122_7:
	addi r1, r0, 1
	beq r5, r1, .LBB122_14
.LBB122_8:
	ldbu r5, r11+72
	andi r5, r5, 4
	bne r5, r0, .LBB122_14
.LBB122_9:
	addi r3, r4, -11
	addi r4, r0, 5
	bgtu r3, r4, .LBB122_5
.LBB122_10:
	slli r3, r3, 2
	lui r4, %hi(.LJTI122_0)
	addi r4, r4, %lo(.LJTI122_0)
	add r3, r4, r3
	ldw r3, r3+0
	jalr r0, r3, 0
.LBB122_11:
	addi r1, r0, 1
	blt r12, r1, .LBB122_5
.LBB122_12:
	addi r13, r0, 32
.LBB122_13:
	add r3, r11, r0
	add r4, r13, r0
	jal r31, out_symbol
	addi r12, r12, -1
	add r1, r0, r0
	bne r12, r0, .LBB122_13
	jal r0, .LBB122_6
.LBB122_14:
	addi r1, r0, 16
	beq r4, r1, .LBB122_28
.LBB122_15:
	addi r1, r0, 12
	beq r4, r1, .LBB122_23
.LBB122_16:
	bne r4, r3, .LBB122_36
.LBB122_17:
	addi r14, r0, 1
	blt r12, r14, .LBB122_5
.LBB122_18:
	add r15, r6, r0
	addi r13, r0, -1
	addi r17, r0, -2
	add r16, r0, r0
	jal r0, .LBB122_20
.LBB122_19:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	addi r16, r16, 1
	add r1, r0, r0
	bge r16, r12, .LBB122_6
.LBB122_20:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB122_40
.LBB122_21:
	stw r11+140, r14
	bne r1, r17, .LBB122_19
.LBB122_22:
	stw r11+136, r0
	add r1, r0, r0
	blt r16, r12, .LBB122_20
	jal r0, .LBB122_6
.LBB122_23:
	addi r13, r0, 1
	sgt r1, r12, r13
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	addi r14, r0, -1
	addi r15, r0, -2
	jal r0, .LBB122_25
.LBB122_24:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	ble r12, r0, .LBB122_5
.LBB122_25:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r14, .LBB122_39
.LBB122_26:
	stw r11+140, r13
	bne r1, r15, .LBB122_24
.LBB122_27:
	stw r11+136, r0
	addi r12, r12, -1
	bgt r12, r0, .LBB122_25
	jal r0, .LBB122_5
.LBB122_28:
	add r3, r11, r0
	jal r31, in_peek
	addi r13, r0, -1
	beq r1, r13, .LBB122_42
.LBB122_29:
	addi r14, r0, 1
	sgt r1, r12, r14
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xori r12, r1, 1
	ldw r1, r11+136
	beq r1, r0, .LBB122_58
.LBB122_30:
	ldw r1, r11+132
	blt r1, r12, .LBB122_59
.LBB122_31:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB122_35
.LBB122_32:
	addi r15, r0, -2
.LBB122_33:
	stw r11+140, r14
	beq r1, r15, .LBB122_57
.LBB122_34:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
	add r3, r11, r0
	jal r31, in_peek
	bne r1, r13, .LBB122_33
.LBB122_35:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB122_58
.LBB122_36:
	lui r7, %hi(.L.str.40)
	addi r7, r7, %lo(.L.str.40)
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
	ble r1, r11, .LBB122_5
.LBB122_37:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB122_38:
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
	bgt r1, r11, .LBB122_38
	jal r0, .LBB122_5
.LBB122_39:
	add r3, r11, r0
	jal r31, end_of_data
	jal r0, .LBB122_5
.LBB122_40:
	beq r16, r0, .LBB122_42
.LBB122_41:
	add r5, r15, r0
	lui r7, %hi(.L.str.39)
	addi r7, r7, %lo(.L.str.39)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	jal r31, pli_raise
	add r1, r13, r0
	jal r0, .LBB122_6
.LBB122_42:
	add r3, r11, r0
	jal r31, end_of_data
	add r1, r13, r0
	jal r0, .LBB122_6
.LBB122_43:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, tab
	jal r0, .LBB122_5
.LBB122_44:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_line
	jal r0, .LBB122_5
.LBB122_45:
	add r3, r11, r0
	jal r31, pli_put_page
	jal r0, .LBB122_5
.LBB122_46:
	addi r1, r0, 0
	slt r1, r12, r1
	sub r1, r0, r1
	xori r3, r12, 1
	and r1, r3, r1
	xor r4, r12, r1
	add r3, r11, r0
	jal r31, pli_put_skip
	jal r0, .LBB122_5
.LBB122_47:
	blt r12, r1, .LBB122_49
.LBB122_48:
	ldw r3, r11+12
	ble r12, r3, .LBB122_50
.LBB122_49:
	add r12, r1, r0
.LBB122_50:
	ldw r1, r11+0
	addi r13, r12, -1
	bge r1, r13, .LBB122_53
.LBB122_51:
	addi r12, r0, 32
.LBB122_52:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB122_52
	jal r0, .LBB122_6
.LBB122_53:
	bltu r1, r12, .LBB122_5
.LBB122_54:
	addi r4, r0, 1
	add r3, r11, r0
	jal r31, pli_put_skip
	ldw r1, r11+0
	bge r1, r13, .LBB122_5
.LBB122_55:
	addi r12, r0, 32
.LBB122_56:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r3, r11+0
	add r1, r0, r0
	blt r3, r13, .LBB122_56
	jal r0, .LBB122_6
.LBB122_57:
	stw r11+136, r0
.LBB122_58:
	add r1, r0, r0
.LBB122_59:
	addi r3, r12, -1
	bge r1, r3, .LBB122_5
.LBB122_60:
	xor r1, r1, r13
	add r12, r1, r12
	addi r15, r0, -3
	addi r16, r0, -2
	jal r0, .LBB122_63
.LBB122_61:
	ldw r1, r11+132
	addi r1, r1, 1
	stw r11+132, r1
.LBB122_62:
	addi r12, r12, -1
	add r1, r0, r0
	beq r12, r0, .LBB122_6
.LBB122_63:
	add r3, r11, r0
	jal r31, in_peek
	bgtu r1, r15, .LBB122_5
.LBB122_64:
	add r3, r11, r0
	jal r31, in_peek
	beq r1, r13, .LBB122_62
.LBB122_65:
	stw r11+140, r14
	bne r1, r16, .LBB122_61
.LBB122_66:
	stw r11+136, r0
	jal r0, .LBB122_62
.Lfunc_end122:
	.size	pli_fmt_ctl, .Lfunc_end122-pli_fmt_ctl
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI122_0,@object
.LJTI122_0:
	.word	.LBB122_11
	.word	.LBB122_46
	.word	.LBB122_44
	.word	.LBB122_45
	.word	.LBB122_43
	.word	.LBB122_47
	.size	.LJTI122_0, 24
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function tab
	.type	tab,@function
tab:                                    # @tab
# %bb.0:
	beq r4, r0, .LBB123_27
.LBB123_1:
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
	blt r1, r12, .LBB123_6
.LBB123_2:
	ldw r3, r11+0
	addi r4, r11, 28
	add r5, r0, r0
	jal r0, .LBB123_4
.LBB123_3:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB123_7
.LBB123_4:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB123_3
.LBB123_5:
	ldw r7, r11+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB123_3
.LBB123_6:
	add r5, r0, r0
.LBB123_7:
	bge r5, r13, .LBB123_13
.LBB123_8:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, pli_put_skip
	ldw r1, r11+24
	blt r1, r12, .LBB123_26
.LBB123_9:
	ldw r3, r11+28
	beq r3, r12, .LBB123_26
.LBB123_10:
	addi r3, r11, 28
	ldw r4, r11+0
	addi r4, r4, 1
.LBB123_11:
	ldw r5, r3+0
	bgt r5, r4, .LBB123_23
.LBB123_12:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB123_11
	jal r0, .LBB123_26
.LBB123_13:
	blt r13, r12, .LBB123_26
.LBB123_14:
	addi r15, r11, 28
	addi r14, r0, 32
	add r16, r0, r0
	jal r0, .LBB123_16
.LBB123_15:
	addi r16, r16, 1
	beq r16, r13, .LBB123_26
.LBB123_16:
	ldw r1, r11+24
	blt r1, r12, .LBB123_15
.LBB123_17:
	ldw r3, r11+0
	addi r3, r3, 1
	add r4, r15, r0
.LBB123_18:
	ldw r5, r4+0
	bgt r5, r3, .LBB123_20
.LBB123_19:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB123_18
	jal r0, .LBB123_15
.LBB123_20:
	blt r5, r0, .LBB123_15
.LBB123_21:
	addi r17, r5, -1
.LBB123_22:
	add r3, r11, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r17, .LBB123_22
	jal r0, .LBB123_15
.LBB123_23:
	blt r5, r0, .LBB123_26
.LBB123_24:
	addi r13, r5, -1
	addi r12, r0, 32
.LBB123_25:
	add r3, r11, r0
	add r4, r12, r0
	jal r31, out_symbol
	ldw r1, r11+0
	blt r1, r13, .LBB123_25
.LBB123_26:
	ldw r17, sp+20
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB123_27:
	jalr r0, r31, 0
.Lfunc_end123:
	.size	tab, .Lfunc_end123-tab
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
	bne r23, r1, .LBB124_5
.LBB124_1:
	ldw r1, r14+148
	beq r1, r0, .LBB124_97
.LBB124_2:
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
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	addi r11, r0, -1
	ble r1, r12, .LBB124_122
.LBB124_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB124_4:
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
	bgt r1, r12, .LBB124_4
	jal r0, .LBB124_122
.LBB124_5:
	ldw r26, r4+8
	ldw r17, r4+16
	addi r11, r0, 3
	bne r23, r11, .LBB124_11
.LBB124_6:
	ldw r15, r4+12
	add r3, r15, r0
	jal r31, strlen
	addi r3, sp, 76
	add r4, r15, r0
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB124_106
.LBB124_7:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 76
	add r1, r3, r1
	ldw r16, r1+0
	addi r20, r0, -1
	bgt r16, r20, .LBB124_12
.LBB124_8:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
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
	ble r1, r11, .LBB124_121
.LBB124_9:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB124_10:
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
	bgt r1, r11, .LBB124_10
	jal r0, .LBB124_121
.LBB124_11:
	ldw r16, r4+4
	addi r20, r0, -1
	ble r16, r20, .LBB124_8
.LBB124_12:
	beq r16, r0, .LBB124_105
.LBB124_13:
	addi r25, r0, 1
	addi r18, r0, -2
	lui r19, %hi(tokcap)
	lui r15, %hi(tokb)
	addi r24, r0, 0
	add r27, r0, r0
	add r21, r0, r0
	jal r0, .LBB124_15
.LBB124_14:
	stw r14+136, r0
	bge r21, r16, .LBB124_20
.LBB124_15:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r20, .LBB124_107
.LBB124_16:
	stw r14+140, r25
	beq r1, r18, .LBB124_14
.LBB124_17:
	ldw r3, r14+132
	addi r3, r3, 1
	stw r14+132, r3
	addi r5, r27, 2
	ldw r4, r19+%lo(tokcap)
	ldw r3, r15+%lo(tokb)
	blt r5, r4, .LBB124_19
.LBB124_18:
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
	beq r3, r0, .LBB124_104
.LBB124_19:
	addi r4, r27, 1
	add r3, r3, r27
	stb r3+0, r1
	addi r21, r21, 1
	add r27, r4, r0
	blt r21, r16, .LBB124_15
.LBB124_20:
	ldw r1, r15+%lo(tokb)
	add r1, r1, r27
	stb r1+0, r0
	lui r14, %hi(pli_ein.vcap)
	ldw r1, r14+%lo(pli_ein.vcap)
	slli r3, r27, 2
	addi r4, r3, 80
	lui r21, %hi(pli_ein.vb)
	bge r1, r4, .LBB124_22
.LBB124_21:
	stw r14+%lo(pli_ein.vcap), r4
	ldw r3, r21+%lo(pli_ein.vb)
	jal r31, realloc
	stw r21+%lo(pli_ein.vb), r1
	beq r1, r0, .LBB124_104
.LBB124_22:
	stw sp+24, r26
	addi r16, r27, 1
	add r3, r16, r0
	jal r31, malloc
	beq r1, r0, .LBB124_104
.LBB124_23:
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
	lui r3, %hi(.LJTI124_0)
	addi r3, r3, %lo(.LJTI124_0)
	add r1, r3, r1
	stw sp+68, r1
	addi r14, r0, 32
	stw sp+28, r18
	add r17, r18, r0
	add r26, r27, r0
	bgtu r16, fp, .LBB124_92
.LBB124_24:
	ldw r1, sp+68
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB124_25:
	ldw r5, sp+40
	ldw r1, r5+%lo(pli_ein.vcap)
	slli r3, r26, 1
	addi r4, r3, 80
	ldw r3, r21+%lo(pli_ein.vb)
	bge r1, r4, .LBB124_27
.LBB124_26:
	stw r5+%lo(pli_ein.vcap), r4
	jal r31, realloc
	add r3, r1, r0
	stw r21+%lo(pli_ein.vb), r1
.LBB124_27:
	add r5, r0, r0
	blt r26, r25, .LBB124_30
.LBB124_28:
	add r1, r17, r5
	ldbu r1, r1+0
	bne r1, r14, .LBB124_30
.LBB124_29:
	addi r5, r5, 1
	bne r26, r5, .LBB124_28
	jal r0, .LBB124_112
.LBB124_30:
	beq r5, r26, .LBB124_112
.LBB124_31:
	add r1, r17, r5
	ldbu r1, r1+0
	addi r4, r0, 45
	beq r1, r4, .LBB124_33
.LBB124_32:
	addi r6, r0, 43
	bne r1, r6, .LBB124_54
.LBB124_33:
	sne r6, r1, r4
	addi r5, r5, 1
	blt r5, r26, .LBB124_55
	jal r0, .LBB124_92
.LBB124_34:
	ldw r5, sp+32
	bne r26, r5, .LBB124_36
.LBB124_35:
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
	bne r1, r0, .LBB124_125
.LBB124_36:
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
	jal r0, .LBB124_95
.LBB124_37:
	add r15, r0, r0
	blt r26, r25, .LBB124_41
.LBB124_38:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB124_41
.LBB124_39:
	addi r15, r15, 1
	bne r26, r15, .LBB124_38
.LBB124_40:
	add r22, r0, r0
	jal r0, .LBB124_49
.LBB124_41:
	add r22, r0, r0
	bge r15, r26, .LBB124_50
.LBB124_42:
	add r1, r17, r15
	ldbu r3, r1+0
	beq r3, r14, .LBB124_50
.LBB124_43:
	jal r31, toupper
	add r18, r1, r0
	lui r19, %hi(.L.str.74)
	addi r19, r19, %lo(.L.str.74)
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
	blt r1, r0, .LBB124_92
.LBB124_44:
	ldw r3, sp+64
	bge r1, r3, .LBB124_92
.LBB124_45:
	ldw r4, r21+%lo(pli_ein.vb)
	add r3, r22, r28
	add r4, r4, r22
	ldw r5, sp+60
.LBB124_46:
	srl r6, r1, r5
	andi r6, r6, 1
	seq r6, r6, r24
	xori r6, r6, 49
	stb r4+0, r6
	addi r4, r4, 1
	addi r5, r5, -1
	bne r5, r20, .LBB124_46
.LBB124_47:
	addi r15, r15, 1
	add r22, r3, r0
	bne r15, r26, .LBB124_42
.LBB124_48:
	add r22, r3, r0
.LBB124_49:
	add r15, r26, r0
	jal r0, .LBB124_53
.LBB124_50:
	bge r15, r26, .LBB124_53
.LBB124_51:
	add r1, r17, r15
	ldbu r1, r1+0
	bne r1, r14, .LBB124_53
.LBB124_52:
	addi r15, r15, 1
	blt r15, r26, .LBB124_51
.LBB124_53:
	bne r15, r26, .LBB124_92
	jal r0, .LBB124_124
.LBB124_54:
	addi r6, r0, 1
	bge r5, r26, .LBB124_92
.LBB124_55:
	add r1, r0, r0
	add r7, r0, r0
	add r10, r0, r0
	jal r0, .LBB124_58
.LBB124_56:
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
.LBB124_57:
	addi r5, r5, 1
	beq r26, r5, .LBB124_65
.LBB124_58:
	add r15, r17, r5
	ldbu lr, r15+0
	andi r8, lr, 254
	addi r9, r0, 56
	beq r8, r9, .LBB124_62
.LBB124_59:
	andi r18, lr, 248
	addi r8, r0, 48
	beq r18, r8, .LBB124_62
.LBB124_60:
	bne r7, r0, .LBB124_66
.LBB124_61:
	addi r18, r0, 46
	beq lr, r18, .LBB124_63
	jal r0, .LBB124_66
.LBB124_62:
	addi r8, r0, 46
	bne lr, r8, .LBB124_64
.LBB124_63:
	addi r7, r0, 1
	addi r8, r0, 59
	bgt r1, r8, .LBB124_57
	jal r0, .LBB124_56
.LBB124_64:
	addi r10, r10, 1
	sne r7, r7, r24
	addi r8, r0, 59
	bgt r1, r8, .LBB124_57
	jal r0, .LBB124_56
.LBB124_65:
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
	beq r10, r0, .LBB124_92
	jal r0, .LBB124_127
.LBB124_66:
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
	beq r10, r0, .LBB124_92
.LBB124_67:
	addi r10, r0, 2
	bne r23, r10, .LBB124_72
.LBB124_68:
	ldbu r10, r15+0
	beq r10, r14, .LBB124_72
.LBB124_69:
	addi lr, r0, 69
	beq r10, lr, .LBB124_71
.LBB124_70:
	addi lr, r0, 101
	bne r10, lr, .LBB124_77
.LBB124_71:
	addi r5, r5, 1
	add r10, r0, r0
	jal r0, .LBB124_78
.LBB124_72:
	add r18, r0, r0
.LBB124_73:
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
	bge r5, r26, .LBB124_76
.LBB124_74:
	add r8, r17, r5
	ldbu r8, r8+0
	bne r8, r14, .LBB124_76
.LBB124_75:
	addi r5, r5, 1
	bne r26, r5, .LBB124_74
	jal r0, .LBB124_128
.LBB124_76:
	bne r5, r26, .LBB124_92
	jal r0, .LBB124_128
.LBB124_77:
	addi r10, r0, 1
.LBB124_78:
	bge r5, r26, .LBB124_82
.LBB124_79:
	add lr, r17, r5
	ldbu lr, lr+0
	beq lr, r4, .LBB124_81
.LBB124_80:
	addi r15, r0, 43
	bne lr, r15, .LBB124_82
.LBB124_81:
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
	jal r0, .LBB124_83
.LBB124_82:
	add r18, r0, r0
	bne r10, r0, .LBB124_92
.LBB124_83:
	bge r5, r26, .LBB124_89
.LBB124_84:
	add r10, r18, r26
	sub r10, r10, r5
.LBB124_85:
	add lr, r17, r5
	ldbu lr, lr+0
	andi r15, lr, 248
	sne r15, r15, r8
	andi r19, lr, 254
	sne r19, r19, r9
	and r15, r19, r15
	bne r15, r0, .LBB124_89
.LBB124_86:
	addi r15, r0, 11
	bgtu r18, r15, .LBB124_89
.LBB124_87:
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
	bne r26, r5, .LBB124_85
.LBB124_88:
	add r18, r10, r0
	add r5, r26, r0
	jal r0, .LBB124_90
.LBB124_89:
	beq r18, r0, .LBB124_92
.LBB124_90:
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
	beq lr, r9, .LBB124_73
.LBB124_91:
	andi r9, r10, 248
	beq r9, r8, .LBB124_73
.LBB124_92:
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
	beq r23, r1, .LBB124_95
.LBB124_93:
	ldw r5, sp+48
	ldw r1, sp+44
	bne r23, r1, .LBB124_95
.LBB124_94:
	ldw r5, sp+36
.LBB124_95:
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
	beq r1, r0, .LBB124_120
.LBB124_96:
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
	bleu r16, fp, .LBB124_24
	jal r0, .LBB124_92
.LBB124_97:
	add r3, r14, r0
	jal r31, in_peek
	addi r11, r0, -1
	beq r1, r11, .LBB124_111
.LBB124_98:
	add r3, r14, r0
	jal r31, in_peek
	beq r1, r11, .LBB124_114
.LBB124_99:
	add r15, r1, r0
	addi r16, r0, 1
	addi r17, r0, -2
	lui r18, %hi(tokcap)
	lui r19, %hi(tokb)
	addi r20, r0, 0
	add r22, r0, r0
	jal r0, .LBB124_101
.LBB124_100:
	addi r21, r22, 1
	add r1, r1, r22
	stb r1+0, r15
	add r3, r14, r0
	jal r31, in_peek
	add r15, r1, r0
	add r22, r21, r0
	beq r1, r11, .LBB124_116
.LBB124_101:
	stw r14+140, r16
	beq r15, r17, .LBB124_115
.LBB124_102:
	ldw r1, r14+132
	addi r1, r1, 1
	stw r14+132, r1
	addi r4, r22, 2
	ldw r3, r18+%lo(tokcap)
	ldw r1, r19+%lo(tokb)
	blt r4, r3, .LBB124_100
.LBB124_103:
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
	bne r1, r0, .LBB124_100
.LBB124_104:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.6)
	addi r4, r4, %lo(.L.str.6)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB124_105:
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
	jal r0, .LBB124_122
.LBB124_106:
	addi r11, r0, -1
	jal r0, .LBB124_122
.LBB124_107:
	beq r21, r0, .LBB124_119
.LBB124_108:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.107)
	addi r7, r7, %lo(.L.str.107)
	addi r3, r0, 8
	addi r4, r0, 1018
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB124_121
.LBB124_109:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB124_110:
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
	bgt r1, r11, .LBB124_110
	jal r0, .LBB124_121
.LBB124_111:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB124_122
.LBB124_112:
	lui r4, %hi(.L.str.106)
	addi r4, r4, %lo(.L.str.106)
	jal r31, strcpy
	ldw r16, sp+28
.LBB124_113:
	ldw r3, r21+%lo(pli_ein.vb)
	stw r13+0, r3
	jal r31, strlen
	stw r12+0, r1
	add r3, r16, r0
	jal r31, free
	jal r0, .LBB124_122
.LBB124_114:
	add r21, r0, r0
	jal r0, .LBB124_116
.LBB124_115:
	stw r14+136, r0
	add r21, r22, r0
.LBB124_116:
	addi r5, r21, 2
	lui r3, %hi(tokcap)
	ldw r4, r3+%lo(tokcap)
	lui r11, %hi(tokb)
	ldw r1, r11+%lo(tokb)
	blt r5, r4, .LBB124_118
.LBB124_117:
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
	beq r1, r0, .LBB124_104
.LBB124_118:
	add r3, r1, r21
	stb r3+0, r0
	stw r13+0, r1
	stw r12+0, r21
	addi r11, r0, 1
	jal r0, .LBB124_122
.LBB124_119:
	add r3, r14, r0
	jal r31, end_of_data
	jal r0, .LBB124_121
.LBB124_120:
	ldw r3, sp+28
	jal r31, free
.LBB124_121:
	add r11, r20, r0
.LBB124_122:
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
.LBB124_123:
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
	jal r0, .LBB124_122
.LBB124_124:
	ldw r1, r21+%lo(pli_ein.vb)
	stw r13+0, r1
	stw r12+0, r22
	ldw r3, sp+28
	jal r31, free
	ldw r11, sp+56
	jal r0, .LBB124_122
.LBB124_125:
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
	ble r3, r20, .LBB124_144
.LBB124_126:
	add r10, r0, r0
	jal r0, .LBB124_145
.LBB124_127:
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
.LBB124_128:
	add r5, r0, r0
	bne r6, r0, .LBB124_130
.LBB124_129:
	stb r3+0, r4
	addi r5, r0, 1
.LBB124_130:
	addi r4, r0, 1
	ldw r16, sp+28
	ldw r8, sp+24
	blt r8, r4, .LBB124_139
.LBB124_131:
	bne r7, r0, .LBB124_139
.LBB124_132:
	sgt r6, r8, r24
	sub r6, r0, r6
	and r6, r8, r6
	sub r8, r1, r6
	blt r8, r4, .LBB124_142
.LBB124_133:
	blt r1, r4, .LBB124_158
.LBB124_134:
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
	jal r0, .LBB124_137
.LBB124_135:
	addi r8, r5, 1
	add r5, r3, r5
	stb r5+0, r7
.LBB124_136:
	ldbu r9, r4+0
	addi r5, r8, 1
	add r8, r3, r8
	stb r8+0, r9
	addi r1, r1, -1
	addi r4, r4, 1
	beq r1, r0, .LBB124_158
.LBB124_137:
	beq r6, r1, .LBB124_135
.LBB124_138:
	add r8, r5, r0
	jal r0, .LBB124_136
.LBB124_139:
	blt r1, r4, .LBB124_158
.LBB124_140:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB124_141:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB124_141
	jal r0, .LBB124_158
.LBB124_142:
	add r6, r3, r5
	addi r7, r0, 46
	stb r6+0, r7
	addi r7, r5, 1
	ble r8, r20, .LBB124_152
.LBB124_143:
	add r5, r7, r0
	jal r0, .LBB124_155
.LBB124_144:
	addi r3, r0, 45
	stb r1+0, r3
	addi r10, r0, 1
.LBB124_145:
	ldw r3, sp+28
	ldw r6, sp+20
	addi r4, r6, 1028
	addi r5, sp, 76
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, r0, 1
	blt r4, r5, .LBB124_151
.LBB124_146:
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
	jal r0, .LBB124_149
.LBB124_147:
	addi r8, r10, 1
	add r9, r1, r10
	stb r9+0, r7
.LBB124_148:
	ldbu r9, r6+0
	addi r10, r8, 1
	add r8, r1, r8
	stb r8+0, r9
	addi r4, r4, -1
	addi r6, r6, 1
	beq r4, r0, .LBB124_151
.LBB124_149:
	beq r5, r4, .LBB124_147
.LBB124_150:
	add r8, r10, r0
	jal r0, .LBB124_148
.LBB124_151:
	add r4, r1, r10
	stb r4+0, r0
	stw r13+0, r1
	stw r12+0, r10
	jal r31, free
	jal r0, .LBB124_122
.LBB124_152:
	sub r6, r0, r8
	sgt r8, r6, r4
	sub r8, r0, r8
	xori r6, r6, 1
	and r6, r6, r8
	xori r6, r6, 1
	add r5, r5, r6
	add r7, r3, r7
	addi r8, r0, 48
.LBB124_153:
	stb r7+0, r8
	addi r6, r6, -1
	addi r7, r7, 1
	bne r6, r0, .LBB124_153
.LBB124_154:
	addi r5, r5, 1
.LBB124_155:
	blt r1, r4, .LBB124_158
.LBB124_156:
	addi r6, sp, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r6, r6, 2047
	addi r4, r6, 1152
.LBB124_157:
	add r6, r5, r0
	ldbu r7, r4+0
	addi r5, r5, 1
	add r6, r3, r6
	stb r6+0, r7
	addi r1, r1, -1
	addi r4, r4, 1
	bne r1, r0, .LBB124_157
.LBB124_158:
	beq r18, r0, .LBB124_160
.LBB124_159:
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
.LBB124_160:
	add r1, r3, r5
	stb r1+0, r0
	jal r0, .LBB124_113
.Lfunc_end124:
	.size	pli_ein, .Lfunc_end124-pli_ein
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI124_0,@object
.LJTI124_0:
	.word	.LBB124_25
	.word	.LBB124_25
	.word	.LBB124_34
	.word	.LBB124_123
	.word	.LBB124_37
	.size	.LJTI124_0, 20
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
.LBB125_1:
	add r14, r12, r13
	stw r14+0, r0
	addi r13, r13, 4
	bne r13, r1, .LBB125_1
.LBB125_2:
	addi r13, r0, 1
	blt r5, r13, .LBB125_54
.LBB125_3:
	stw sp+32, r10
	addi r14, r0, 127
	addi r15, r0, 136
	addi r16, r0, 67
	addi r17, r0, 90
	addi r18, r0, 62
	addi r19, r0, 54
	lui r1, %hi(.LJTI125_1)
	addi r1, r1, %lo(.LJTI125_1)
	stw sp+36, r1
	addi r21, r0, 66
	addi r22, r0, 24
	add r25, r0, r0
	add r24, r0, r0
	add r23, r0, r0
	jal r0, .LBB125_7
.LBB125_4:
	addi r23, r23, 1
.LBB125_5:
	ldw r1, r26+132
	ldw r10, r9+0
	add r25, r10, r1
	stw r9+0, r25
.LBB125_6:
	bge r23, r5, .LBB125_56
.LBB125_7:
	ldw r1, r6+0
	bgt r1, r14, .LBB125_54
.LBB125_8:
	addi r20, r1, 1
	stw r6+0, r20
	mul r1, r1, r15
	add r26, r3, r1
	stw r26+132, r0
	add r20, r4, r23
	ldbu r20, r20+0
	addi r27, r20, -60
	bgtu r27, r18, .LBB125_30
.LBB125_9:
	add r1, r0, r0
	slli r27, r27, 2
	lui r28, %hi(.LJTI125_0)
	addi r28, r28, %lo(.LJTI125_0)
	add r27, r28, r27
	ldw r10, r27+0
	add fp, r13, r0
	add r27, r16, r0
	add r28, r17, r0
	jalr r0, r10, 0
.LBB125_10:
	addi r23, r23, 1
	addi r1, r0, 60
	stb r26+0, r1
	bge r23, r5, .LBB125_5
.LBB125_11:
	addi r25, r26, 1
.LBB125_12:
	add r10, r4, r23
	ldbu r20, r10+0
	beq r20, r1, .LBB125_14
.LBB125_13:
	bne r20, r18, .LBB125_20
	jal r0, .LBB125_4
.LBB125_14:
	addi r27, r23, 1
	bge r27, r5, .LBB125_20
.LBB125_15:
	add r27, r4, r27
	ldbu r10, r27+0
	bne r10, r1, .LBB125_17
.LBB125_16:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r1
	jal r0, .LBB125_19
.LBB125_17:
	ldbu r10, r27+0
	bne r10, r18, .LBB125_20
.LBB125_18:
	ldw r10, r26+132
	addi r20, r10, 1
	stw r26+132, r20
	add r10, r25, r10
	stb r10+0, r18
.LBB125_19:
	addi r23, r23, 2
	blt r23, r5, .LBB125_12
	jal r0, .LBB125_5
.LBB125_20:
	ldw r27, r26+132
	addi r10, r0, 126
	bgt r27, r10, .LBB125_54
.LBB125_21:
	addi r23, r23, 1
	addi r10, r27, 1
	stw r26+132, r10
	add r10, r25, r27
	stb r10+0, r20
	blt r23, r5, .LBB125_12
	jal r0, .LBB125_5
.LBB125_22:
	addi r27, r0, 68
	add fp, r0, r0
.LBB125_23:
	addi r1, r23, 1
	bge r1, r5, .LBB125_54
.LBB125_24:
	add r1, r4, r1
	ldbu r1, r1+0
	addi r28, r1, -98
	bgtu r28, r22, .LBB125_34
.LBB125_25:
	add r20, r21, r0
	beq r28, r0, .LBB125_35
.LBB125_26:
	addi r10, r0, 16
	bne r28, r10, .LBB125_33
.LBB125_27:
	addi r20, r0, 82
	jal r0, .LBB125_35
.LBB125_28:
	addi r28, r0, 83
	jal r0, .LBB125_39
.LBB125_29:
	addi r28, r0, 66
	jal r0, .LBB125_39
.LBB125_30:
	addi r1, r20, -67
	andi r1, r1, 255
	bgtu r1, r13, .LBB125_37
.LBB125_31:
	seq fp, r20, r16
	add r27, r20, r0
	addi r1, r23, 1
	blt r1, r5, .LBB125_24
	jal r0, .LBB125_54
.LBB125_32:
	addi r28, r0, 86
	jal r0, .LBB125_39
.LBB125_33:
	addi r10, r0, 1
	sll r10, r10, r28
	lui r20, 4384
	addi r20, r20, 14
	and r10, r10, r20
	bne r10, r0, .LBB125_54
.LBB125_34:
	add r20, r1, r0
.LBB125_35:
	sub r1, r0, fp
	andi r1, r1, 16
	addi r1, r1, 66
	bne r20, r1, .LBB125_54
.LBB125_36:
	stb r26+0, r27
	addi r25, r25, 2
	stw r9+0, r25
	addi r1, r0, 1
	stw r11+0, r1
	addi r23, r23, 2
	jal r0, .LBB125_6
.LBB125_37:
	addi r1, r20, -36
	bgtu r1, r19, .LBB125_54
.LBB125_38:
	slli r1, r1, 2
	ldw r10, sp+36
	add r1, r10, r1
	ldw r10, r1+0
	add r28, r20, r0
	add r1, r0, r0
	jalr r0, r10, 0
.LBB125_39:
	stb r26+0, r28
	addi r23, r23, 1
	addi r1, r0, 86
	bne r28, r1, .LBB125_42
.LBB125_40:
	bne r24, r0, .LBB125_54
.LBB125_41:
	addi r24, r0, 1
	jal r0, .LBB125_6
.LBB125_42:
	addi r25, r25, 1
	stw r9+0, r25
	addi r26, r28, -36
	bgtu r26, r19, .LBB125_6
.LBB125_43:
	slli r27, r26, 2
	lui r1, %hi(.LJTI125_2)
	addi r1, r1, %lo(.LJTI125_2)
	add r1, r1, r27
	ldw r10, r1+0
	slli r1, r28, 2
	jalr r0, r10, 0
.LBB125_44:
	addi r10, r0, 1
	stw r11+0, r10
	addi r20, r28, -40
	addi r10, r0, 43
	bgtu r20, r10, .LBB125_6
.LBB125_45:
	slli r10, r20, 2
	lui r20, %hi(.LJTI125_3)
	addi r20, r20, %lo(.LJTI125_3)
	add r10, r20, r10
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB125_46:
	add r10, r12, r1
	ldw r10, r10+0
	bne r10, r0, .LBB125_49
	jal r0, .LBB125_51
.LBB125_47:
	addi r10, r0, 1
	stw lr+0, r10
	jal r0, .LBB125_49
.LBB125_48:
	addi r10, r0, 1
	ldw r20, sp+32
	stw r20+0, r10
.LBB125_49:
	ldw r10, r7+0
	addi r10, r10, 1
	stw r7+0, r10
	beq r24, r0, .LBB125_51
.LBB125_50:
	ldw r10, r8+0
	addi r10, r10, 1
	stw r8+0, r10
.LBB125_51:
	addi r10, r0, 47
	bgtu r26, r10, .LBB125_6
.LBB125_52:
	lui r10, %hi(.LJTI125_4)
	addi r10, r10, %lo(.LJTI125_4)
	add r10, r10, r27
	ldw r10, r10+0
	jalr r0, r10, 0
.LBB125_53:
	add r1, r12, r1
	addi r10, r0, 1
	stw r1+0, r10
	jal r0, .LBB125_6
.LBB125_54:
	add r1, r0, r0
.LBB125_55:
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
.LBB125_56:
	ldw r1, r7+0
	addi r1, r1, -1
	addi r3, r0, 15
	sltu r1, r1, r3
	jal r0, .LBB125_55
.Lfunc_end125:
	.size	pic_parse, .Lfunc_end125-pic_parse
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI125_0,@object
.LJTI125_0:
	.word	.LBB125_10
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_29
	.word	.LBB125_23
	.word	.LBB125_22
	.word	.LBB125_55
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_55
	.word	.LBB125_28
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_32
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_30
	.word	.LBB125_39
	.size	.LJTI125_0, 252
	.type	.LJTI125_1,@object
.LJTI125_1:
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_55
	.word	.LBB125_39
	.size	.LJTI125_1, 220
	.type	.LJTI125_2,@object
.LJTI125_2:
	.word	.LBB125_46
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_44
	.word	.LBB125_6
	.word	.LBB125_47
	.word	.LBB125_44
	.word	.LBB125_6
	.word	.LBB125_44
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_48
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_49
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_44
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_49
	.size	.LJTI125_2, 220
	.type	.LJTI125_3,@object
.LJTI125_3:
	.word	.LBB125_46
	.word	.LBB125_6
	.word	.LBB125_49
	.word	.LBB125_46
	.word	.LBB125_6
	.word	.LBB125_46
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_49
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_49
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_46
	.size	.LJTI125_3, 176
	.type	.LJTI125_4,@object
.LJTI125_4:
	.word	.LBB125_53
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_53
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_53
	.word	.LBB125_6
	.word	.LBB125_53
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_6
	.word	.LBB125_53
	.size	.LJTI125_4, 192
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
	bne r5, r4, .LBB126_38
.LBB126_1:
	add r13, r5, r0
	addi r5, r0, 255
	bgt r4, r5, .LBB126_38
.LBB126_2:
	add r11, r7, r0
	add r15, r6, r0
	addi r1, r1, 1024
	add r1, r3, r1
	ldw r16, r1+0
	addi r12, r0, 1
	blt r16, r12, .LBB126_17
.LBB126_3:
	addi r4, r0, 136
	addi r5, r0, 86
	addi r6, r0, 60
	addi r7, r0, 1
	addi r8, r0, 54
	lui r9, %hi(.LJTI126_0)
	addi r9, r9, %lo(.LJTI126_0)
	addi r10, r0, 48
	addi lr, r0, 56
	add r17, r0, r0
	add r19, r0, r0
	add r18, r0, r0
	jal r0, .LBB126_6
.LBB126_4:
	ldw r20, r21+132
	add r17, r20, r17
.LBB126_5:
	addi r18, r18, 1
	bge r18, r16, .LBB126_17
.LBB126_6:
	mul r20, r18, r4
	add r21, r3, r20
	ldbu r20, r21+0
	beq r20, r5, .LBB126_5
.LBB126_7:
	beq r20, r6, .LBB126_4
.LBB126_8:
	addi r21, r20, -67
	andi r21, r21, 255
	bgtu r21, r7, .LBB126_10
.LBB126_9:
	addi r17, r17, 2
	jal r0, .LBB126_5
.LBB126_10:
	addi r21, r20, -36
	bgtu r21, r8, .LBB126_16
.LBB126_11:
	slli r21, r21, 2
	add r21, r9, r21
	ldw r21, r21+0
	jalr r0, r21, 0
.LBB126_12:
	add r21, r18, r0
	add r22, r3, r0
	beq r18, r0, .LBB126_16
.LBB126_13:
	ldbu r23, r22+0
	beq r23, r20, .LBB126_15
.LBB126_14:
	addi r22, r22, 136
	addi r21, r21, -1
	bne r21, r0, .LBB126_13
	jal r0, .LBB126_16
.LBB126_15:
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
.LBB126_16:
	addi r17, r17, 1
	jal r0, .LBB126_5
.LBB126_17:
	addi r6, sp, 28
	add r17, r3, r0
	add r4, r15, r0
	add r5, r12, r0
	jal r31, pic_edit
	add r16, r12, r0
	blt r13, r12, .LBB126_37
.LBB126_18:
	addi r18, r0, 24
	lui r1, 4400
	addi r19, r1, 15
	lui r20, %hi(.Lswitch.table.pic_expand)
	addi r20, r20, %lo(.Lswitch.table.pic_expand)
	add r1, r0, r0
	add r3, r17, r0
.LBB126_19:
	addi r4, sp, 28
	add r4, r4, r1
	ldbu r4, r4+0
	addi r5, r4, -98
	andi r5, r5, 255
	bgtu r5, r18, .LBB126_22
.LBB126_20:
	srl r6, r19, r5
	andi r6, r6, 1
	beq r6, r0, .LBB126_22
.LBB126_21:
	add r4, r5, r20
	ldbu r4, r4+0
.LBB126_22:
	add r5, r14, r1
	ldbu r5, r5+0
	addi r6, r5, -98
	andi r6, r6, 255
	bgtu r6, r18, .LBB126_25
.LBB126_23:
	srl r7, r19, r6
	andi r7, r7, 1
	beq r7, r0, .LBB126_25
.LBB126_24:
	add r5, r6, r20
	ldbu r5, r5+0
.LBB126_25:
	andi r5, r5, 255
	andi r4, r4, 255
	bne r4, r5, .LBB126_28
.LBB126_26:
	addi r1, r1, 1
	bne r13, r1, .LBB126_19
.LBB126_27:
	add r16, r12, r0
	jal r0, .LBB126_37
.LBB126_28:
	addi r16, r0, -1
	addi r17, sp, 28
	add r4, r15, r0
	add r5, r16, r0
	add r6, r17, r0
	jal r31, pic_edit
.LBB126_29:
	ldbu r1, r17+0
	addi r3, r1, -98
	andi r3, r3, 255
	bgtu r3, r18, .LBB126_32
.LBB126_30:
	srl r4, r19, r3
	andi r4, r4, 1
	beq r4, r0, .LBB126_32
.LBB126_31:
	add r1, r3, r20
	ldbu r1, r1+0
.LBB126_32:
	ldbu r3, r14+0
	addi r4, r3, -98
	andi r4, r4, 255
	bgtu r4, r18, .LBB126_35
.LBB126_33:
	srl r5, r19, r4
	andi r5, r5, 1
	beq r5, r0, .LBB126_35
.LBB126_34:
	add r3, r4, r20
	ldbu r3, r3+0
.LBB126_35:
	andi r3, r3, 255
	andi r1, r1, 255
	bne r1, r3, .LBB126_39
.LBB126_36:
	addi r13, r13, -1
	addi r14, r14, 1
	addi r17, r17, 1
	bne r13, r0, .LBB126_29
.LBB126_37:
	stw r11+0, r16
.LBB126_38:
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
.LBB126_39:
	add r12, r0, r0
	jal r0, .LBB126_38
.Lfunc_end126:
	.size	pic_valid, .Lfunc_end126-pic_valid
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI126_0,@object
.LJTI126_0:
	.word	.LBB126_12
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_12
	.word	.LBB126_16
	.word	.LBB126_15
	.word	.LBB126_12
	.word	.LBB126_16
	.word	.LBB126_12
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_15
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_15
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_12
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_16
	.word	.LBB126_15
	.size	.LJTI126_0, 220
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
	beq r1, r0, .LBB127_4
.LBB127_1:
	stw sp+28, r14
	lui r15, 4
	addi r1, r15, 1036
	addi r3, sp, 160
	add r1, r3, r1
	ldw r1, r1+0
	stw sp+24, r1
	addi r14, r0, 618
.LBB127_2:
	ldw r4, sp+28
	ldw r5, sp+24
	addi r3, sp, 160
	addi r6, sp, 128
	addi r7, sp, 124
	jal r31, pic_valid
	bne r1, r0, .LBB127_7
.LBB127_3:
	addi r3, sp, 28
	addi r4, sp, 24
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	bne r1, r0, .LBB127_2
	jal r0, .LBB127_17
.LBB127_4:
	lui r7, %hi(.L.str.43)
	addi r7, r7, %lo(.L.str.43)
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
	ble r1, r11, .LBB127_17
.LBB127_5:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB127_6:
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
	bgt r1, r11, .LBB127_6
	jal r0, .LBB127_17
.LBB127_7:
	addi r3, sp, 32
	addi r5, r0, 92
	add r4, r0, r0
	jal r31, memset
	addi r1, r15, 1028
	addi r3, sp, 160
	add r1, r3, r1
	ldw r3, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB127_10
.LBB127_8:
	addi r4, sp, 32
	addi r4, r4, 12
	addi r5, sp, 128
	addi r5, r5, -1
.LBB127_9:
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
	bgtu r6, r1, .LBB127_9
.LBB127_10:
	addi r3, r15, 1032
	addi r4, sp, 160
	add r3, r4, r3
	ldw r3, r3+0
	stw sp+40, r3
	ldw r3, sp+124
	srli r3, r3, 31
	stw sp+32, r3
	ldw r3, sp+36
	blt r3, r1, .LBB127_14
.LBB127_11:
	addi r4, sp, 32
	addi r4, r4, 11
.LBB127_12:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB127_16
.LBB127_13:
	addi r3, r5, -1
	stw sp+36, r3
	bgtu r5, r1, .LBB127_12
	jal r0, .LBB127_15
.LBB127_14:
	bne r3, r0, .LBB127_16
.LBB127_15:
	stw sp+32, r0
.LBB127_16:
	addi r5, sp, 32
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
.LBB127_17:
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
.Lfunc_end127:
	.size	pli_pic_value, .Lfunc_end127-pli_pic_value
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
	beq r7, r0, .LBB128_4
.LBB128_1:
	addi r5, r5, -1
	addi r10, r0, 1
	add r6, r0, r0
.LBB128_2:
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
	bgtu lr, r10, .LBB128_2
.LBB128_3:
	addi r5, r6, 1
	jal r0, .LBB128_5
.LBB128_4:
	addi r5, r0, 1
.LBB128_5:
	xor r6, r5, r3
	slt r5, r5, r3
	sub r5, r0, r5
	and r5, r6, r5
	xor r5, r3, r5
	stw sp+280, r5
	beq r3, r0, .LBB128_11
.LBB128_6:
	addi r3, r4, 12
	addi r4, r0, 9
	add r6, r5, r0
.LBB128_7:
	ldbu r7, r3+0
	sgtu r10, r7, r4
	sub r10, r0, r10
	and r10, r7, r10
	xor r7, r7, r10
	stb r3+0, r7
	addi r6, r6, -1
	addi r3, r3, 1
	bne r6, r0, .LBB128_7
.LBB128_8:
	addi r3, sp, 276
	addi r3, r3, 11
	addi r4, r0, 1
.LBB128_9:
	add r6, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB128_12
.LBB128_10:
	addi r5, r6, -1
	stw sp+280, r5
	bgtu r6, r4, .LBB128_9
.LBB128_11:
	stw sp+276, r0
.LBB128_12:
	addi r4, sp, 276
	addi r6, sp, 20
	addi r7, sp, 16
	add r3, r1, r0
	add r5, r9, r0
	jal r31, edit_pic
	beq r1, r0, .LBB128_14
.LBB128_13:
	ldw r5, sp+16
	addi r4, sp, 20
	add r3, r11, r0
	jal r31, memcpy
.LBB128_14:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end128:
	.size	pli_pic_store, .Lfunc_end128-pli_pic_store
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
	beq r1, r0, .LBB129_5
.LBB129_1:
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
	blt r3, r15, .LBB129_6
.LBB129_2:
	addi r4, r0, 1
.LBB129_3:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB129_9
.LBB129_4:
	addi r3, r5, -1
	stw r16+4, r3
	bgtu r5, r4, .LBB129_3
	jal r0, .LBB129_8
.LBB129_5:
	add r1, r0, r0
	jal r0, .LBB129_32
.LBB129_6:
	bne r3, r0, .LBB129_10
.LBB129_7:
	add r3, r0, r0
.LBB129_8:
	stw r16+0, r0
	jal r0, .LBB129_10
.LBB129_9:
	add r3, r5, r0
.LBB129_10:
	addi r4, r18, 1028
	addi r5, sp, 56
	add r4, r5, r4
	ldw r4, r4+0
	addi r5, sp, 24
	blt r4, r15, .LBB129_15
.LBB129_11:
	addi r6, r0, 48
	add r8, r4, r0
	jal r0, .LBB129_13
.LBB129_12:
	stb r5+0, r9
	addi r5, r5, 1
	add r8, r7, r0
	beq r7, r0, .LBB129_15
.LBB129_13:
	addi r7, r8, -1
	add r9, r6, r0
	bge r7, r3, .LBB129_12
.LBB129_14:
	add r8, r1, r8
	ldbu r8, r8+0
	addi r9, r8, 48
	jal r0, .LBB129_12
.LBB129_15:
	addi r1, sp, 24
	add r1, r1, r4
	stb r1+0, r0
	beq r13, r0, .LBB129_20
.LBB129_16:
	ble r3, r4, .LBB129_20
.LBB129_17:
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
	ble r1, r17, .LBB129_20
.LBB129_18:
	lui r20, %hi(on_st)
	addi r21, r0, 48
.LBB129_19:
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
	bgt r1, r17, .LBB129_19
.LBB129_20:
	ldw r1, r16+0
	beq r1, r0, .LBB129_26
.LBB129_21:
	ldw r1, r16+4
	addi r15, r0, 1
	blt r1, r15, .LBB129_26
.LBB129_22:
	addi r4, r16, 12
	addi r3, r0, -1
.LBB129_23:
	ldbu r5, r4+0
	bne r5, r0, .LBB129_25
.LBB129_24:
	addi r4, r4, 1
	addi r1, r1, -1
	bne r1, r0, .LBB129_23
	jal r0, .LBB129_26
.LBB129_25:
	add r15, r3, r0
.LBB129_26:
	addi r3, sp, 56
	addi r4, sp, 24
	add r5, r15, r0
	add r6, r14, r0
	jal r31, pic_edit
	beq r13, r0, .LBB129_31
.LBB129_27:
	bne r1, r0, .LBB129_31
.LBB129_28:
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
	ble r1, r12, .LBB129_31
.LBB129_29:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB129_30:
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
	bgt r1, r12, .LBB129_30
.LBB129_31:
	addi r1, r18, 1036
	addi r3, sp, 56
	add r1, r3, r1
	ldw r1, r1+0
	stw r11+0, r1
	addi r1, r0, 1
.LBB129_32:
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
.Lfunc_end129:
	.size	edit_pic, .Lfunc_end129-edit_pic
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
	beq r1, r0, .LBB130_2
.LBB130_1:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 60
	add r1, r3, r1
	ldw r5, r1+0
	addi r6, sp, 28
	addi r7, sp, 24
	add r4, r11, r0
	jal r31, pic_valid
	jal r0, .LBB130_3
.LBB130_2:
	add r1, r0, r0
.LBB130_3:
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
.Lfunc_end130:
	.size	pli_pic_valid, .Lfunc_end130-pli_pic_valid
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
	blt r1, r0, .LBB131_3
.LBB131_1:
	lui r4, %hi(eb)
	addi r4, r4, %lo(eb)
	addi r3, sp, 20
	add r5, r1, r0
	jal r31, pic_parse
	beq r1, r0, .LBB131_3
.LBB131_2:
	lui r1, 4
	addi r1, r1, 1036
	addi r3, sp, 20
	add r1, r3, r1
	ldw r1, r1+0
	jal r0, .LBB131_7
.LBB131_3:
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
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
	ble r1, r11, .LBB131_6
.LBB131_4:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB131_5:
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
	bgt r1, r11, .LBB131_5
.LBB131_6:
	add r1, r0, r0
.LBB131_7:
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
.Lfunc_end131:
	.size	pli_pic_len, .Lfunc_end131-pli_pic_len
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
	blt r4, r6, .LBB132_51
.LBB132_1:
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
	jal r0, .LBB132_3
.LBB132_2:
	bge r16, r4, .LBB132_52
.LBB132_3:
	add r17, r3, r16
	ldbu r19, r17+0
	bne r19, r10, .LBB132_15
.LBB132_4:
	addi r18, r16, 1
	bge r18, r4, .LBB132_19
.LBB132_5:
	add r18, r3, r18
	ldbu r18, r18+0
	andi r19, r18, 254
	beq r19, lr, .LBB132_7
.LBB132_6:
	andi r18, r18, 248
	bne r18, r11, .LBB132_19
.LBB132_7:
	add r19, r16, r0
	add r18, r0, r0
	jal r0, .LBB132_9
.LBB132_8:
	slli r20, r21, 24
	srai r20, r20, 24
	mul r18, r18, r14
	add r18, r18, r20
	addi r18, r18, -48
	addi r19, r19, 1
	beq r8, r19, .LBB132_19
.LBB132_9:
	add r20, r3, r19
	ldbu r21, r20+1
	andi r22, r21, 254
	beq r22, lr, .LBB132_8
.LBB132_10:
	andi r22, r21, 248
	beq r22, r11, .LBB132_8
.LBB132_11:
	bne r21, r12, .LBB132_19
.LBB132_12:
	beq r18, r0, .LBB132_50
.LBB132_13:
	addi r16, r19, 2
	bge r16, r4, .LBB132_50
.LBB132_14:
	ldbu r19, r20+2
	bne r19, r13, .LBB132_16
	jal r0, .LBB132_50
.LBB132_15:
	add r18, r6, r0
.LBB132_16:
	add r17, r3, r16
	addi r20, r19, -67
	bltu r20, r15, .LBB132_18
.LBB132_17:
	addi r20, r19, -99
	bgeu r20, r15, .LBB132_30
.LBB132_18:
	add r19, r15, r0
	add r16, r19, r16
	ble r16, r4, .LBB132_21
	jal r0, .LBB132_50
.LBB132_19:
	add r18, r6, r0
.LBB132_20:
	add r19, r6, r0
	add r16, r19, r16
	bgt r16, r4, .LBB132_50
.LBB132_21:
	addi r20, r0, 1
	blt r18, r20, .LBB132_2
.LBB132_22:
	addi r20, r0, 256
	sub r20, r20, r19
	add r21, r0, r0
	jal r0, .LBB132_24
.LBB132_23:
	addi r21, r21, 1
	beq r21, r18, .LBB132_2
.LBB132_24:
	bge r1, r20, .LBB132_50
.LBB132_25:
	add r22, r17, r0
	add r23, r19, r0
	jal r0, .LBB132_27
.LBB132_26:
	addi r1, r24, 1
	add r24, r24, r5
	stb r24+0, r25
	addi r23, r23, -1
	addi r22, r22, 1
	beq r23, r0, .LBB132_23
.LBB132_27:
	add r24, r1, r0
	ldbu r25, r22+0
	addi r1, r25, -98
	andi r1, r1, 255
	addi r26, r0, 24
	bgtu r1, r26, .LBB132_26
.LBB132_28:
	lui r26, 4400
	addi r26, r26, 15
	srl r26, r26, r1
	andi r26, r26, 1
	beq r26, r0, .LBB132_26
.LBB132_29:
	lui r25, %hi(.Lswitch.table.pic_expand)
	addi r25, r25, %lo(.Lswitch.table.pic_expand)
	add r1, r1, r25
	ldbu r25, r1+0
	jal r0, .LBB132_26
.LBB132_30:
	bne r19, r13, .LBB132_20
.LBB132_31:
	addi r18, r16, 1
	bge r18, r4, .LBB132_50
.LBB132_32:
	add r17, r3, r18
	ldbu r19, r17+0
	addi r17, r0, 62
	beq r19, r17, .LBB132_45
.LBB132_33:
	addi r18, r16, 2
	beq r18, r4, .LBB132_50
.LBB132_34:
	add r20, r3, r18
	ldbu r20, r20+0
	bne r20, r17, .LBB132_36
.LBB132_35:
	bne r19, r13, .LBB132_45
.LBB132_36:
	addi r18, r16, 3
	beq r18, r4, .LBB132_50
.LBB132_37:
	add r18, r9, r16
	add r19, r3, r16
	add r20, r0, r0
	jal r0, .LBB132_39
.LBB132_38:
	addi r20, r20, 1
	add r21, r18, r20
	beq r21, r0, .LBB132_50
.LBB132_39:
	add r21, r19, r20
	ldbu r22, r21+3
	bne r22, r17, .LBB132_38
.LBB132_40:
	add r22, r16, r20
	addi r23, r22, 2
	ble r23, r16, .LBB132_44
.LBB132_41:
	ldbu r23, r21+2
	andi r23, r23, 255
	bne r23, r13, .LBB132_44
.LBB132_42:
	addi r23, r0, -1
	beq r20, r23, .LBB132_38
.LBB132_43:
	ldbu r21, r21+1
	bne r21, r13, .LBB132_38
.LBB132_44:
	addi r18, r22, 3
.LBB132_45:
	sub r17, r1, r16
	add r17, r17, r18
	addi r17, r17, 1
	addi r19, r0, 255
	bgt r17, r19, .LBB132_50
.LBB132_46:
	bgt r16, r18, .LBB132_2
.LBB132_47:
	addi r17, r18, 1
	sub r18, r17, r16
	add r16, r3, r16
.LBB132_48:
	add r19, r1, r0
	ldbu r20, r16+0
	addi r1, r1, 1
	add r19, r19, r5
	stb r19+0, r20
	addi r18, r18, -1
	addi r16, r16, 1
	bne r18, r0, .LBB132_48
.LBB132_49:
	add r16, r17, r0
	jal r0, .LBB132_2
.LBB132_50:
	add r1, r7, r0
	jal r0, .LBB132_53
.LBB132_51:
	add r1, r0, r0
.LBB132_52:
	add r3, r1, r5
	stb r3+0, r0
.LBB132_53:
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
.Lfunc_end132:
	.size	pic_expand, .Lfunc_end132-pic_expand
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
	beq r8, r0, .LBB133_4
.LBB133_1:
	addi r6, r6, -1
	addi r9, r0, 1
	add r7, r0, r0
.LBB133_2:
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
	bgtu r10, r9, .LBB133_2
.LBB133_3:
	addi r6, r7, 1
	jal r0, .LBB133_5
.LBB133_4:
	addi r6, r0, 1
.LBB133_5:
	xor r7, r6, r1
	slt r6, r6, r1
	sub r6, r0, r6
	and r6, r7, r6
	xor r6, r1, r6
	stw sp+20, r6
	beq r1, r0, .LBB133_11
.LBB133_6:
	addi r1, r3, 12
	addi r3, r0, 9
	add r7, r6, r0
.LBB133_7:
	ldbu r8, r1+0
	sgtu r9, r8, r3
	sub r9, r0, r9
	and r9, r8, r9
	xor r8, r8, r9
	stb r1+0, r8
	addi r7, r7, -1
	addi r1, r1, 1
	bne r7, r0, .LBB133_7
.LBB133_8:
	addi r1, sp, 16
	addi r1, r1, 11
	addi r3, r0, 1
.LBB133_9:
	add r7, r6, r0
	add r6, r1, r6
	ldbu r6, r6+0
	bne r6, r0, .LBB133_12
.LBB133_10:
	addi r6, r7, -1
	stw sp+20, r6
	bgtu r7, r3, .LBB133_9
.LBB133_11:
	stw sp+16, r0
.LBB133_12:
	add r3, r4, r0
	add r4, r5, r0
	jal r31, pic_expand
	blt r1, r0, .LBB133_15
.LBB133_13:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB133_15
.LBB133_14:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB133_15:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end133:
	.size	pli_edit_dec, .Lfunc_end133-pli_edit_dec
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
	blt r1, r0, .LBB134_3
.LBB134_1:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 16
	addi r6, sp, 112
	addi r7, sp, 108
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB134_3
.LBB134_2:
	ldw r5, sp+108
	addi r4, sp, 112
	add r3, r11, r0
	jal r31, memcpy
.LBB134_3:
	ldw r14, sp+368
	ldw r13, sp+372
	ldw r12, sp+376
	ldw r11, sp+380
	ldw lr, sp+0
	addi sp, sp, 384
	jalr r0, r31, 0
.Lfunc_end134:
	.size	pli_edit_dbl, .Lfunc_end134-pli_edit_dbl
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
	beq r1, r0, .LBB135_2
.LBB135_1:
	ldw r6, sp+28
	ldw r5, sp+24
	addi r3, sp, 32
	jal r31, dec_from_dbl
.LBB135_2:
	add r3, r14, r0
	add r4, r13, r0
	jal r31, pic_expand
	blt r1, r0, .LBB135_5
.LBB135_3:
	lui r3, %hi(eb)
	addi r3, r3, %lo(eb)
	addi r4, sp, 32
	addi r6, sp, 128
	addi r7, sp, 124
	add r5, r0, r0
	add r8, r12, r0
	jal r31, edit_pic
	beq r1, r0, .LBB135_5
.LBB135_4:
	ldw r5, sp+124
	addi r4, sp, 128
	add r3, r11, r0
	jal r31, memcpy
.LBB135_5:
	ldw r14, sp+384
	ldw r13, sp+388
	ldw r12, sp+392
	ldw r11, sp+396
	ldw lr, sp+0
	addi sp, sp, 400
	jalr r0, r31, 0
.Lfunc_end135:
	.size	pli_edit_char, .Lfunc_end135-pli_edit_char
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
	ldw r1, r3+64
	bne r1, r0, .LBB136_9
.LBB136_1:
	addi r1, r0, 1
	sgt r3, r4, r1
	ldw r5, r11+68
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
	bne r1, r0, .LBB136_9
.LBB136_2:
	addi r3, r11, 190
	addi r6, r11, 80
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
	ble r1, r13, .LBB136_5
.LBB136_3:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB136_4:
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
	bgt r1, r13, .LBB136_4
.LBB136_5:
	ldw r1, r11+64
	bne r1, r0, .LBB136_9
.LBB136_6:
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
	addi r3, r0, 8
	addi r4, r0, 84
	add r5, r12, r0
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r13, r1, r0
	ldw r1, r14+%lo(on_n)
	ble r1, r13, .LBB136_9
.LBB136_7:
	lui r15, %hi(on_st)
	addi r16, r0, 48
.LBB136_8:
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
	bgt r1, r13, .LBB136_8
.LBB136_9:
	ldbu r1, r11+72
	andi r1, r1, 2
	bne r1, r0, .LBB136_13
.LBB136_10:
	lui r7, %hi(.L.str.46)
	addi r7, r7, %lo(.L.str.46)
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
	ble r1, r12, .LBB136_13
.LBB136_11:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB136_12:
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
	bgt r1, r12, .LBB136_12
.LBB136_13:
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
.Lfunc_end136:
	.size	pli_rec_begin, .Lfunc_end136-pli_rec_begin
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
	ldbu r1, r3+72
	andi r1, r1, 20
	beq r1, r0, .LBB137_8
.LBB137_1:
	add r15, r6, r0
	add r13, r5, r0
	add r14, r4, r0
	add r12, r3, r0
	ldw r16, r3+164
	ldw r3, r3+176
	beq r3, r0, .LBB137_3
.LBB137_2:
	jal r31, free
	stw r12+176, r0
.LBB137_3:
	ldw r1, r12+72
	beq r15, r0, .LBB137_11
.LBB137_4:
	andi r1, r1, 256
	bne r1, r0, .LBB137_15
.LBB137_5:
	lui r7, %hi(.L.str.48)
	addi r7, r7, %lo(.L.str.48)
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
	ble r3, r11, .LBB137_38
.LBB137_6:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB137_7:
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
	bgt r3, r11, .LBB137_7
	jal r0, .LBB137_37
.LBB137_8:
	lui r7, %hi(.L.str.47)
	addi r7, r7, %lo(.L.str.47)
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
	ble r3, r11, .LBB137_38
.LBB137_9:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB137_10:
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
	bgt r3, r11, .LBB137_10
	jal r0, .LBB137_37
.LBB137_11:
	andi r1, r1, 64
	bne r1, r0, .LBB137_31
.LBB137_12:
	lui r7, %hi(.L.str.50)
	addi r7, r7, %lo(.L.str.50)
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
	ble r3, r11, .LBB137_38
.LBB137_13:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB137_14:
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
	bgt r3, r11, .LBB137_14
	jal r0, .LBB137_37
.LBB137_15:
	ldw r4, r16+4
	addi r3, r0, 1
	blt r4, r3, .LBB137_26
.LBB137_16:
	ldw r1, r16+0
	addi r6, r0, 32
	add r7, r0, r0
.LBB137_17:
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
	blt r9, r3, .LBB137_30
.LBB137_18:
	ldw r10, r10+0
	add lr, r0, r0
.LBB137_19:
	add r15, r6, r0
	bge lr, r8, .LBB137_22
.LBB137_20:
	add r15, r10, lr
	ldbu r15, r15+0
	add r16, r6, r0
	blt lr, r13, .LBB137_23
.LBB137_21:
	beq r15, r16, .LBB137_24
	jal r0, .LBB137_25
.LBB137_22:
	add r16, r6, r0
	bge lr, r13, .LBB137_21
.LBB137_23:
	add r16, r14, lr
	ldbu r16, r16+0
	bne r15, r16, .LBB137_25
.LBB137_24:
	addi lr, lr, 1
	bne r9, lr, .LBB137_19
	jal r0, .LBB137_30
.LBB137_25:
	sltu r8, r15, r16
	addi r9, r5, 1
	xor r9, r9, r7
	sub r8, r0, r8
	and r9, r9, r8
	xor r7, r7, r9
	xor r4, r4, r5
	and r4, r4, r8
	xor r4, r5, r4
	blt r7, r4, .LBB137_17
.LBB137_26:
	lui r15, %hi(onkey_s)
	stw r15+%lo(onkey_s), r14
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r13
	addi r3, r12, 192
	addi r6, r12, 80
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
	addi r4, r0, 51
	add r5, r11, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB137_29
.LBB137_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB137_28:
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
	bgt r1, r11, .LBB137_28
.LBB137_29:
	stw r15+%lo(onkey_s), r0
	addi r1, r0, -1
	jal r0, .LBB137_38
.LBB137_30:
	stw r12+168, r5
	jal r0, .LBB137_33
.LBB137_31:
	ldw r1, r12+168
	addi r5, r1, 1
	ldw r1, r16+4
	bge r5, r1, .LBB137_34
.LBB137_32:
	stw r12+168, r5
	ldw r1, r16+0
.LBB137_33:
	slli r3, r5, 4
	add r1, r1, r3
	ldw r1, r1+12
	jal r0, .LBB137_38
.LBB137_34:
	stw r12+168, r1
	addi r3, r12, 188
	addi r6, r12, 80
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
	ble r3, r11, .LBB137_38
.LBB137_35:
	add r13, r1, r0
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB137_36:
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
	bgt r3, r11, .LBB137_36
.LBB137_37:
	add r1, r13, r0
.LBB137_38:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end137:
	.size	pli_read, .Lfunc_end137-pli_read
                                        # -- End function
	.globl	pli_read_into                   # -- Begin function pli_read_into
	.p2align	2
	.type	pli_read_into,@function
pli_read_into:                          # @pli_read_into
# %bb.0:
	ldw r1, r3+164
	ldw r1, r1+0
	ldw r7, r3+168
	slli r7, r7, 4
	add r1, r1, r7
	ldw r7, r1+12
	bne r7, r5, .LBB138_2
.LBB138_1:
	ldw r1, r1+8
	add r3, r4, r0
	add r4, r1, r0
	jal r0, memcpy
.LBB138_2:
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
	lui r7, %hi(.L.str.52)
	addi r7, r7, %lo(.L.str.52)
	lui r9, %hi(.L.str.51)
	addi r9, r9, %lo(.L.str.51)
	xor r9, r9, r7
	sub r5, r0, r5
	and r5, r9, r5
	xor r7, r7, r5
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r8
	lui r5, %hi(onkey_n)
	stw r5+%lo(onkey_n), r1
	addi r1, r3, 193
	addi r8, r3, 80
	add r3, r1, r0
	add r5, r6, r0
	add r6, r8, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB138_5
.LBB138_3:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB138_4:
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
	bgt r1, r11, .LBB138_4
.LBB138_5:
	stw r12+%lo(onkey_s), r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end138:
	.size	pli_read_into, .Lfunc_end138-pli_read_into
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
	ldw r1, r3+164
	ldw r1, r1+0
	ldw r7, r3+168
	slli r7, r7, 4
	add r11, r1, r7
	ldw r1, r11+12
	ble r1, r5, .LBB139_5
.LBB139_1:
	ldw r1, r11+0
	ldw r4, r11+4
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r1
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r4
	addi r1, r3, 193
	addi r8, r3, 80
	lui r7, %hi(.L.str.53)
	addi r7, r7, %lo(.L.str.53)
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
	ble r1, r11, .LBB139_4
.LBB139_2:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB139_3:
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
	bgt r1, r11, .LBB139_3
.LBB139_4:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB139_6
.LBB139_5:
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
.LBB139_6:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end139:
	.size	pli_read_into_var, .Lfunc_end139-pli_read_into_var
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
	ldw r1, r3+164
	ldw r1, r1+0
	ldw r3, r3+168
	slli r3, r3, 4
	add r12, r1, r3
	ldw r1, r12+12
	addi r3, r1, 1
	jal r31, malloc
	stw r11+176, r1
	beq r1, r0, .LBB140_2
.LBB140_1:
	ldw r4, r12+8
	ldw r5, r12+12
	add r3, r1, r0
	jal r31, memcpy
	ldw r1, r11+176
	jal r0, .LBB140_6
.LBB140_2:
	lui r1, %hi(io_line)
	ldw r5, r1+%lo(io_line)
	lui r7, %hi(.L.str.54)
	addi r7, r7, %lo(.L.str.54)
	addi r3, r0, 10
	addi r4, r0, 454
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB140_5
.LBB140_3:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB140_4:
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
	bgt r1, r11, .LBB140_4
.LBB140_5:
	add r1, r0, r0
.LBB140_6:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end140:
	.size	pli_read_set, .Lfunc_end140-pli_read_set
                                        # -- End function
	.globl	pli_read_keyto                  # -- Begin function pli_read_keyto
	.p2align	2
	.type	pli_read_keyto,@function
pli_read_keyto:                         # @pli_read_keyto
# %bb.0:
	ldw r1, r3+164
	ldw r1, r1+0
	ldw r3, r3+168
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
.Lfunc_end141:
	.size	pli_read_keyto, .Lfunc_end141-pli_read_keyto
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
	ldw r16, r3+164
	ldw r3, r3+176
	beq r3, r0, .LBB142_2
.LBB142_1:
	jal r31, free
	stw r11+176, r0
.LBB142_2:
	ldw r3, r11+72
	andi r1, r3, 24
	beq r1, r0, .LBB142_16
.LBB142_3:
	addi r4, r0, 0
	sne r1, r18, r4
	andi r3, r3, 256
	seq r3, r3, r4
	xor r3, r1, r3
	beq r3, r0, .LBB142_19
.LBB142_4:
	ldw r4, r16+4
	addi r19, r0, 1
	beq r18, r0, .LBB142_26
.LBB142_5:
	blt r4, r19, .LBB142_27
.LBB142_6:
	ldw r1, r16+0
	addi r3, r0, 32
	add r18, r0, r0
.LBB142_7:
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
	blt r7, r19, .LBB142_22
.LBB142_8:
	ldw r8, r8+0
	add r9, r0, r0
.LBB142_9:
	add r10, r3, r0
	blt r9, r6, .LBB142_12
.LBB142_10:
	add lr, r3, r0
	blt r9, r15, .LBB142_13
.LBB142_11:
	beq r10, lr, .LBB142_14
	jal r0, .LBB142_15
.LBB142_12:
	add r10, r8, r9
	ldbu r10, r10+0
	add lr, r3, r0
	bge r9, r15, .LBB142_11
.LBB142_13:
	add lr, r17, r9
	ldbu lr, lr+0
	bne r10, lr, .LBB142_15
.LBB142_14:
	addi r9, r9, 1
	bne r7, r9, .LBB142_9
	jal r0, .LBB142_22
.LBB142_15:
	sltu r6, r10, lr
	addi r7, r5, 1
	xor r7, r7, r18
	sub r6, r0, r6
	and r7, r7, r6
	xor r18, r18, r7
	xor r4, r4, r5
	and r4, r4, r6
	xor r4, r5, r4
	blt r18, r4, .LBB142_7
	jal r0, .LBB142_28
.LBB142_16:
	lui r7, %hi(.L.str.55)
	addi r7, r7, %lo(.L.str.55)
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
	ble r1, r11, .LBB142_30
.LBB142_17:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB142_18:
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
	bgt r1, r11, .LBB142_18
	jal r0, .LBB142_30
.LBB142_19:
	lui r3, %hi(.L.str.57)
	addi r3, r3, %lo(.L.str.57)
	lui r4, %hi(.L.str.56)
	addi r4, r4, %lo(.L.str.56)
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
	ble r1, r11, .LBB142_30
.LBB142_20:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB142_21:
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
	bgt r1, r11, .LBB142_21
	jal r0, .LBB142_30
.LBB142_22:
	lui r13, %hi(onkey_s)
	stw r13+%lo(onkey_s), r17
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r15
	addi r3, r11, 192
	addi r6, r11, 80
	lui r7, %hi(.L.str.58)
	addi r7, r7, %lo(.L.str.58)
	addi r4, r0, 52
	add r5, r12, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB142_25
.LBB142_23:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB142_24:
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
	bgt r1, r11, .LBB142_24
.LBB142_25:
	stw r13+%lo(onkey_s), r0
	jal r0, .LBB142_30
.LBB142_26:
	add r3, r16, r0
	add r5, r0, r0
	add r6, r0, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
	ldw r1, r16+4
	addi r18, r1, -1
	jal r0, .LBB142_29
.LBB142_27:
	add r18, r0, r0
.LBB142_28:
	add r3, r16, r0
	add r4, r18, r0
	add r5, r17, r0
	add r6, r15, r0
	add r7, r14, r0
	add r8, r13, r0
	jal r31, rec_add
.LBB142_29:
	stw r11+168, r18
	stw r11+172, r19
.LBB142_30:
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
.Lfunc_end142:
	.size	pli_write, .Lfunc_end142-pli_write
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
	bne r5, r3, .LBB143_3
.LBB143_1:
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
	beq r1, r0, .LBB143_8
.LBB143_2:
	ldw r5, r11+4
.LBB143_3:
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
	beq r15, r0, .LBB143_6
.LBB143_4:
	addi r3, r14, 1
	jal r31, malloc
	stw r16+0, r1
	beq r1, r0, .LBB143_8
.LBB143_5:
	add r3, r1, r0
	add r4, r15, r0
	add r5, r14, r0
	jal r31, memcpy
.LBB143_6:
	stw r16+12, r12
	addi r3, r12, 1
	jal r31, malloc
	stw r16+8, r1
	beq r1, r0, .LBB143_8
.LBB143_7:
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
.LBB143_8:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.63)
	addi r4, r4, %lo(.L.str.63)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end143:
	.size	rec_add, .Lfunc_end143-rec_add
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
	ldbu r1, r3+72
	andi r1, r1, 16
	bne r1, r0, .LBB144_4
.LBB144_1:
	lui r7, %hi(.L.str.59)
	addi r7, r7, %lo(.L.str.59)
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
	ble r1, r11, .LBB144_32
.LBB144_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB144_3:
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
	bgt r1, r11, .LBB144_3
	jal r0, .LBB144_32
.LBB144_4:
	add r11, r5, r0
	beq r9, r0, .LBB144_20
.LBB144_5:
	ldw r1, r3+164
	ldw lr, r1+4
	addi r9, r0, 1
	blt lr, r9, .LBB144_16
.LBB144_6:
	ldw r1, r1+0
	addi r12, r0, 32
	add r13, r0, r0
.LBB144_7:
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
	blt r15, r9, .LBB144_23
.LBB144_8:
	ldw r16, r16+0
	add r17, r0, r0
.LBB144_9:
	add r18, r12, r0
	blt r17, r14, .LBB144_12
.LBB144_10:
	add r19, r12, r0
	blt r17, r8, .LBB144_13
.LBB144_11:
	beq r18, r19, .LBB144_14
	jal r0, .LBB144_15
.LBB144_12:
	add r18, r16, r17
	ldbu r18, r18+0
	add r19, r12, r0
	bge r17, r8, .LBB144_11
.LBB144_13:
	add r19, r7, r17
	ldbu r19, r19+0
	bne r18, r19, .LBB144_15
.LBB144_14:
	addi r17, r17, 1
	bne r15, r17, .LBB144_9
	jal r0, .LBB144_23
.LBB144_15:
	sltu r14, r18, r19
	addi r15, r5, 1
	xor r15, r15, r13
	sub r14, r0, r14
	and r15, r15, r14
	xor r13, r13, r15
	xor lr, lr, r5
	and lr, lr, r14
	xor lr, r5, lr
	blt r13, lr, .LBB144_7
.LBB144_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r7
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r8
	addi r1, r3, 192
	addi r6, r3, 80
	lui r7, %hi(.L.str.49)
	addi r7, r7, %lo(.L.str.49)
	addi r4, r0, 51
	add r3, r1, r0
	add r5, r10, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB144_19
.LBB144_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB144_18:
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
	bgt r1, r11, .LBB144_18
.LBB144_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB144_32
.LBB144_20:
	ldw r5, r3+168
	blt r5, r0, .LBB144_26
.LBB144_21:
	ldw r1, r3+164
	ldw r7, r1+4
	bge r5, r7, .LBB144_26
.LBB144_22:
	ldw r1, r1+0
.LBB144_23:
	slli r5, r5, 4
	add r13, r1, r5
	beq r6, r0, .LBB144_29
.LBB144_24:
	add r12, r4, r0
	add r14, r3, r0
	ldw r3, r13+8
	jal r31, free
	addi r3, r11, 1
	jal r31, malloc
	stw r13+8, r1
	beq r1, r0, .LBB144_33
.LBB144_25:
	add r3, r1, r0
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcpy
	stw r13+12, r11
	add r3, r14, r0
	jal r0, .LBB144_31
.LBB144_26:
	lui r7, %hi(.L.str.60)
	addi r7, r7, %lo(.L.str.60)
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
	ble r1, r11, .LBB144_32
.LBB144_27:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB144_28:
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
	bgt r1, r11, .LBB144_28
	jal r0, .LBB144_32
.LBB144_29:
	ldw r4, r3+176
	beq r4, r0, .LBB144_31
.LBB144_30:
	ldw r1, r13+8
	ldw r5, r13+12
	add r11, r3, r0
	add r3, r1, r0
	jal r31, memcpy
	add r3, r11, r0
.LBB144_31:
	addi r1, r0, 1
	stw r3+172, r1
.LBB144_32:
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
.LBB144_33:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.36)
	addi r4, r4, %lo(.L.str.36)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end144:
	.size	pli_rewrite, .Lfunc_end144-pli_rewrite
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
	ldbu r1, r3+72
	andi r1, r1, 16
	bne r1, r0, .LBB145_4
.LBB145_1:
	lui r1, %hi(.L.str.61)
	addi r1, r1, %lo(.L.str.61)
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
	ble r1, r11, .LBB145_30
.LBB145_2:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB145_3:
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
	bgt r1, r11, .LBB145_3
	jal r0, .LBB145_30
.LBB145_4:
	ldw r11, r3+164
	beq r6, r0, .LBB145_21
.LBB145_5:
	ldw r8, r11+4
	addi r6, r0, 1
	blt r8, r6, .LBB145_16
.LBB145_6:
	ldw r9, r11+0
	addi r10, r0, 32
	add lr, r0, r0
.LBB145_7:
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
	blt r14, r6, .LBB145_20
.LBB145_8:
	add r15, r0, r0
.LBB145_9:
	add r16, r10, r0
	bge r15, r13, .LBB145_12
.LBB145_10:
	add r16, r1, r15
	ldbu r16, r16+0
	add r17, r10, r0
	blt r15, r5, .LBB145_13
.LBB145_11:
	beq r16, r17, .LBB145_14
	jal r0, .LBB145_15
.LBB145_12:
	add r17, r10, r0
	bge r15, r5, .LBB145_11
.LBB145_13:
	add r17, r4, r15
	ldbu r17, r17+0
	bne r16, r17, .LBB145_15
.LBB145_14:
	addi r15, r15, 1
	bne r14, r15, .LBB145_9
	jal r0, .LBB145_20
.LBB145_15:
	sltu r1, r16, r17
	addi r13, r12, 1
	xor r13, r13, lr
	sub r1, r0, r1
	and r13, r13, r1
	xor lr, lr, r13
	xor r8, r8, r12
	and r1, r8, r1
	xor r8, r12, r1
	blt lr, r8, .LBB145_7
.LBB145_16:
	lui r12, %hi(onkey_s)
	stw r12+%lo(onkey_s), r4
	lui r1, %hi(onkey_n)
	stw r1+%lo(onkey_n), r5
	addi r1, r3, 192
	addi r6, r3, 80
	lui r8, %hi(.L.str.49)
	addi r8, r8, %lo(.L.str.49)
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
	ble r1, r11, .LBB145_19
.LBB145_17:
	lui r14, %hi(on_st)
	addi r15, r0, 48
.LBB145_18:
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
	bgt r1, r11, .LBB145_18
.LBB145_19:
	stw r12+%lo(onkey_s), r0
	jal r0, .LBB145_30
.LBB145_20:
	add r13, r3, r0
	jal r0, .LBB145_24
.LBB145_21:
	ldw r12, r3+168
	blt r12, r0, .LBB145_27
.LBB145_22:
	ldw r1, r11+4
	bge r12, r1, .LBB145_27
.LBB145_23:
	add r13, r3, r0
	ldw r1, r11+0
	slli r3, r12, 4
	add r1, r1, r3
	ldw r1, r1+0
.LBB145_24:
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
	ldw r1, r13+168
	blt r1, r12, .LBB145_26
.LBB145_25:
	addi r1, r1, -1
	stw r13+168, r1
.LBB145_26:
	addi r1, r0, 1
	stw r13+172, r1
	jal r0, .LBB145_30
.LBB145_27:
	lui r1, %hi(.L.str.62)
	addi r1, r1, %lo(.L.str.62)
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
	ble r1, r11, .LBB145_30
.LBB145_28:
	lui r13, %hi(on_st)
	addi r14, r0, 48
.LBB145_29:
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
	bgt r1, r11, .LBB145_29
.LBB145_30:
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
.Lfunc_end145:
	.size	pli_delete, .Lfunc_end145-pli_delete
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
	blt r5, r4, .LBB146_6
.LBB146_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 48
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB146_2:
	ldw r7, r4+-36
	beq r7, r6, .LBB146_4
.LBB146_3:
	addi r4, r4, -48
	addi r5, r5, -1
	bge r5, r6, .LBB146_2
	jal r0, .LBB146_6
.LBB146_4:
	ldw r5, r4+0
	beq r5, r0, .LBB146_6
.LBB146_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB146_7
.LBB146_6:
	add r4, r0, r0
.LBB146_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end146:
	.size	pli_onkey, .Lfunc_end146-pli_onkey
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
	bgtu r1, r3, .LBB147_3
.LBB147_1:
	lui r4, %hi(.L.str.69)
	addi r4, r4, %lo(.L.str.69)
	addi r13, sp, 20
	add r3, r13, r0
	jal r31, strcpy
	add r3, r13, r0
	add r4, r12, r0
	jal r31, strcat
	add r3, r13, r0
	jal r31, getenv
	beq r1, r0, .LBB147_3
.LBB147_2:
	add r3, r1, r0
	ldbu r1, r1+0
	bne r1, r0, .LBB147_4
.LBB147_3:
	add r3, r12, r0
.LBB147_4:
	andi r4, r11, 2
	andi r1, r11, 4
	bne r4, r0, .LBB147_6
.LBB147_5:
	addi r4, r0, 0
	seq r1, r1, r4
	lui r4, %hi(.L.str.67)
	addi r4, r4, %lo(.L.str.67)
	lui r5, %hi(.L.str.68)
	addi r5, r5, %lo(.L.str.68)
	xor r5, r5, r4
	sub r1, r0, r1
	and r1, r5, r1
	xor r4, r4, r1
	jal r0, .LBB147_7
.LBB147_6:
	addi r4, r0, 0
	seq r1, r1, r4
	andi r5, r11, 16
	seq r4, r5, r4
	lui r5, %hi(.L.str.65)
	addi r5, r5, %lo(.L.str.65)
	lui r6, %hi(.L.str.66)
	addi r6, r6, %lo(.L.str.66)
	xor r6, r6, r5
	sub r4, r0, r4
	and r4, r6, r4
	xor r4, r5, r4
	lui r5, %hi(.L.str.64)
	addi r5, r5, %lo(.L.str.64)
	xor r4, r4, r5
	sub r1, r0, r1
	and r1, r4, r1
	xor r4, r5, r1
.LBB147_7:
	jal r31, fopen
	ldw r13, sp+84
	ldw r12, sp+88
	ldw r11, sp+92
	ldw lr, sp+0
	addi sp, sp, 96
	jalr r0, r31, 0
.Lfunc_end147:
	.size	open_dataset, .Lfunc_end147-open_dataset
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
	ldw r13, r3+76
	ldw r1, r3+72
	andi r19, r1, 256
	addi r11, r0, 1
	addi r20, r0, -1
.LBB148_1:
	add r3, r13, r0
	jal r31, getc
	add r16, r1, r0
	bne r19, r0, .LBB148_7
.LBB148_2:
	beq r16, r20, .LBB148_21
.LBB148_3:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_21
.LBB148_4:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_21
.LBB148_5:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_21
.LBB148_6:
	add r15, r0, r0
	add r14, r0, r0
	jal r0, .LBB148_15
.LBB148_7:
	beq r16, r20, .LBB148_21
.LBB148_8:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_21
.LBB148_9:
	slli r3, r16, 8
	add r15, r1, r3
	addi r3, r15, 1
	jal r31, malloc
	add r14, r1, r0
	beq r1, r0, .LBB148_18
.LBB148_10:
	add r3, r14, r0
	add r4, r11, r0
	add r5, r15, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r15, .LBB148_18
.LBB148_11:
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_18
.LBB148_12:
	add r16, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_18
.LBB148_13:
	add r17, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_18
.LBB148_14:
	add r18, r1, r0
	add r3, r13, r0
	jal r31, getc
	beq r1, r20, .LBB148_18
.LBB148_15:
	slli r3, r16, 16
	slli r4, r17, 8
	add r3, r3, r4
	add r3, r18, r3
	slli r3, r3, 8
	add r17, r1, r3
	addi r3, r17, 1
	jal r31, malloc
	add r16, r1, r0
	beq r1, r0, .LBB148_19
.LBB148_16:
	add r3, r16, r0
	add r4, r11, r0
	add r5, r17, r0
	add r6, r13, r0
	jal r31, fread
	bne r1, r17, .LBB148_19
.LBB148_17:
	ldw r3, r12+164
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
	jal r0, .LBB148_1
.LBB148_18:
	add r16, r14, r0
	jal r0, .LBB148_20
.LBB148_19:
	add r3, r14, r0
	jal r31, free
.LBB148_20:
	add r3, r16, r0
	jal r31, free
	add r11, r0, r0
.LBB148_21:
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
.Lfunc_end148:
	.size	rec_load, .Lfunc_end148-rec_load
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
	blt r14, r15, .LBB149_38
.LBB149_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB149_3
.LBB149_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB149_34
.LBB149_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB149_6
.LBB149_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB149_4
.LBB149_5:
	ldw r1, sp+124
	jal r0, .LBB149_7
.LBB149_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB149_15
.LBB149_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB149_12
.LBB149_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB149_11
.LBB149_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB149_8
.LBB149_10:
	addi r1, r3, 1
	jal r0, .LBB149_14
.LBB149_11:
	addi r1, r1, 1
	jal r0, .LBB149_15
.LBB149_12:
	add r1, r3, r0
	bne r3, r0, .LBB149_15
.LBB149_13:
	add r1, r0, r0
.LBB149_14:
	stw sp+120, r0
.LBB149_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB149_18
.LBB149_16:
	stw sp+28, r0
.LBB149_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB149_18:
	bne r1, r23, .LBB149_22
.LBB149_19:
	add r3, r24, r0
	blt r23, r15, .LBB149_24
.LBB149_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB149_23
.LBB149_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB149_20
	jal r0, .LBB149_24
.LBB149_22:
	bge r1, r23, .LBB149_24
	jal r0, .LBB149_2
.LBB149_23:
	bltu r4, r5, .LBB149_2
.LBB149_24:
	blt r1, r15, .LBB149_33
.LBB149_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB149_28
.LBB149_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB149_27:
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
	beq r1, r3, .LBB149_30
.LBB149_28:
	blt r3, r23, .LBB149_26
.LBB149_29:
	add r5, r0, r0
	jal r0, .LBB149_27
.LBB149_30:
	stw sp+32, r1
.LBB149_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB149_17
.LBB149_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB149_31
	jal r0, .LBB149_16
.LBB149_33:
	stw sp+32, r1
	bne r1, r0, .LBB149_17
	jal r0, .LBB149_16
.LBB149_34:
	ldw r14, r12+4
	blt r14, r15, .LBB149_38
.LBB149_35:
	addi r1, r12, 11
.LBB149_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB149_40
.LBB149_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB149_36
	jal r0, .LBB149_39
.LBB149_38:
	bne r14, r0, .LBB149_40
.LBB149_39:
	stw r12+0, r0
.LBB149_40:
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
.Lfunc_end149:
	.size	mag_divmod, .Lfunc_end149-mag_divmod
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
	blt r1, r3, .LBB150_2
.LBB150_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB150_2:
	addi r1, r0, 11
	blt r16, r1, .LBB150_8
.LBB150_3:
	lui r1, %hi(pli_files)
	ldw r1, r1+%lo(pli_files)
	bne r1, r0, .LBB150_5
	jal r0, .LBB150_9
.LBB150_4:
	ldw r1, r1+196
	beq r1, r0, .LBB150_8
.LBB150_5:
	addi r3, r1, 188
	bgtu r3, r16, .LBB150_4
.LBB150_6:
	addi r4, r1, 195
	bleu r4, r16, .LBB150_4
.LBB150_7:
	sub r4, r16, r3
	ldw r3, r17+%lo(stderr)
	slli r4, r4, 2
	lui r5, %hi(io_names)
	addi r5, r5, %lo(io_names)
	add r4, r4, r5
	ldw r5, r4+0
	addi r6, r1, 80
	lui r4, %hi(.L.str.80)
	addi r4, r4, %lo(.L.str.80)
	add r7, r14, r0
	add r8, r13, r0
	add r9, r12, r0
	jal r31, fprintf
	bne r11, r0, .LBB150_12
	jal r0, .LBB150_13
.LBB150_8:
	addi r1, r16, -11
	addi r3, r0, -11
	bgtu r1, r3, .LBB150_10
.LBB150_9:
	ldw r3, r17+%lo(stderr)
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.83)
	addi r4, r4, %lo(.L.str.83)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.82)
	addi r4, r4, %lo(.L.str.82)
	jal r0, .LBB150_11
.LBB150_10:
	ldw r3, r17+%lo(stderr)
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.84)
	addi r4, r4, %lo(.L.str.84)
.LBB150_11:
	add r6, r14, r0
	add r7, r13, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB150_13
.LBB150_12:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.81)
	addi r4, r4, %lo(.L.str.81)
	add r5, r11, r0
	jal r31, fprintf
.LBB150_13:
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
.Lfunc_end150:
	.size	comment, .Lfunc_end150-comment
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
	ble r5, r7, .LBB151_2
.LBB151_1:
	addi r1, r0, 1
	jal r0, .LBB151_3
.LBB151_2:
	addi r1, lr, 1048
	add r1, r3, r1
	ldw r1, r1+0
	addi r8, r0, 0
	sne r1, r1, r8
.LBB151_3:
	addi r8, lr, 1040
	add r8, r3, r8
	ldw r8, r8+0
	beq r8, r0, .LBB151_113
.LBB151_4:
	addi r8, lr, 1024
	add r8, r3, r8
	ldw r14, r8+0
	addi r11, r0, 1
	blt r14, r11, .LBB151_120
.LBB151_5:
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
	jal r0, .LBB151_9
.LBB151_6:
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
.LBB151_7:
	addi r22, r22, 1
.LBB151_8:
	ldw r14, r8+0
	addi r20, r20, -1
	addi r16, r16, 136
	addi r17, r17, 136
	bge r23, r14, .LBB151_120
.LBB151_9:
	add r27, r23, r0
	mul lr, r23, r18
	add r26, r3, lr
	ldbu fp, r26+0
	addi r15, fp, -36
	addi r23, r23, 1
	bgtu r15, r19, .LBB151_48
.LBB151_10:
	slli lr, r15, 2
	lui r13, %hi(.LJTI151_0)
	addi r13, r13, %lo(.LJTI151_0)
	add r13, r13, lr
	ldw r13, r13+0
	jalr r0, r13, 0
.LBB151_11:
	add r25, r3, r0
	add r28, r14, r0
	add r13, r0, r0
.LBB151_12:
	ldbu r12, r25+0
	seq r12, r12, fp
	add r13, r13, r12
	addi r28, r28, -1
	addi r25, r25, 136
	bne r28, r0, .LBB151_12
.LBB151_13:
	addi r25, r0, 1
	bne r13, r25, .LBB151_18
.LBB151_14:
	addi r13, r0, 36
	addi lr, r0, 44
	bgt fp, lr, .LBB151_25
.LBB151_15:
	addi lr, r0, 40
	beq fp, lr, .LBB151_32
.LBB151_16:
	addi r12, r0, 43
	add lr, r13, r0
	bne fp, r12, .LBB151_33
.LBB151_17:
	ldw lr, sp+28
	jal r0, .LBB151_33
.LBB151_18:
	addi r12, r0, 47
	bgtu r15, r12, .LBB151_48
.LBB151_19:
	lui r12, %hi(.LJTI151_1)
	addi r12, r12, %lo(.LJTI151_1)
	add r12, r12, lr
	ldw r12, r12+0
	jalr r0, r12, 0
.LBB151_20:
	add r13, r27, r0
	add r28, r3, r0
	beq r27, r0, .LBB151_23
.LBB151_21:
	ldbu r12, r28+0
	beq r12, fp, .LBB151_34
.LBB151_22:
	addi r28, r28, 136
	addi r13, r13, -1
	bne r13, r0, .LBB151_21
.LBB151_23:
	addi r9, r22, 1
	add lr, r6, r22
	addi r12, r0, 32
	stb lr+0, r12
	add r22, r9, r0
	add r9, r25, r0
	add r21, fp, r0
	jal r0, .LBB151_8
.LBB151_24:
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
	jal r0, .LBB151_95
.LBB151_25:
	addi r12, r0, 45
	ldw lr, sp+36
	beq fp, r12, .LBB151_33
.LBB151_26:
	addi r12, r0, 83
	add lr, r13, r0
	bne fp, r12, .LBB151_33
.LBB151_27:
	ldw lr, sp+24
	jal r0, .LBB151_33
.LBB151_28:
	addi r26, r24, 1
	add r24, r4, r24
	beq r9, r0, .LBB151_80
.LBB151_29:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB151_80
.LBB151_30:
	slli r9, r9, 2
	lui lr, %hi(.LJTI151_5)
	addi lr, lr, %lo(.LJTI151_5)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB151_31:
	ldw r9, sp+32
	jal r0, .LBB151_79
.LBB151_32:
	ldw lr, sp+32
.LBB151_33:
	addi r12, r22, 1
	add r13, r6, r22
	stb r13+0, lr
	add r22, r12, r0
	jal r0, .LBB151_8
.LBB151_34:
	addi r12, r0, 50
	bgtu r15, r12, .LBB151_48
.LBB151_35:
	lui r12, %hi(.LJTI151_2)
	addi r12, r12, %lo(.LJTI151_2)
	add lr, r12, lr
	ldw lr, lr+0
	jalr r0, lr, 0
.LBB151_36:
	add r26, r4, r24
	ldbu lr, r26+0
	beq r9, r0, .LBB151_93
.LBB151_37:
	andi r9, lr, 255
	addi lr, r0, 48
	bne r9, lr, .LBB151_69
.LBB151_38:
	addi r9, r0, 1
	addi lr, r0, 32
	jal r0, .LBB151_94
.LBB151_39:
	bge r23, r14, .LBB151_59
.LBB151_40:
	add lr, r14, r20
	add r25, r16, r0
	add r15, r0, r0
.LBB151_41:
	ldbu r12, r25+0
	addi r13, r0, 62
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xor r15, r15, r12
	addi lr, lr, -1
	addi r25, r25, 136
	bne lr, r0, .LBB151_41
.LBB151_42:
	beq r15, r0, .LBB151_59
.LBB151_43:
	ldw r7, r26+132
	addi r21, r0, 60
	addi r9, r0, 1
	blt r7, r9, .LBB151_47
.LBB151_44:
	add r7, r6, r22
	add lr, r0, r0
.LBB151_45:
	add r12, r7, lr
	addi r13, r0, 32
	stb r12+0, r13
	addi lr, lr, 1
	ldw r12, r26+132
	blt lr, r12, .LBB151_45
.LBB151_46:
	add r22, r22, lr
.LBB151_47:
	add r7, r27, r0
	jal r0, .LBB151_8
.LBB151_48:
	addi lr, fp, -67
	andi lr, lr, 255
	addi r13, r0, 1
	bgtu lr, r13, .LBB151_65
.LBB151_49:
	add lr, r6, r22
	blt r5, r13, .LBB151_72
.LBB151_50:
	addi r12, r0, 32
	stb lr+0, r12
	jal r0, .LBB151_75
.LBB151_51:
	beq r9, r0, .LBB151_107
.LBB151_52:
	ldw r9, sp+20
	ldw r9, r9+0
	ble r9, r24, .LBB151_68
.LBB151_53:
	sub r9, r9, r24
	add lr, r4, r24
	add r15, r0, r0
.LBB151_54:
	ldbu r12, lr+0
	addi r13, r0, 48
	seq r12, r12, r13
	sub r12, r0, r12
	xori r13, r15, 1
	and r12, r13, r12
	xori r15, r12, 1
	addi r9, r9, -1
	addi lr, lr, 1
	bne r9, r0, .LBB151_54
.LBB151_55:
	beq r15, r0, .LBB151_68
.LBB151_56:
	andi lr, r21, 255
	add r9, r0, r0
	addi lr, lr, -36
	addi r12, r0, 47
	bgtu lr, r12, .LBB151_108
.LBB151_57:
	slli lr, lr, 2
	lui r12, %hi(.LJTI151_3)
	addi r12, r12, %lo(.LJTI151_3)
	add lr, r12, lr
	ldw r12, lr+0
	add lr, r21, r0
	jalr r0, r12, 0
.LBB151_58:
	ldw lr, sp+32
	jal r0, .LBB151_106
.LBB151_59:
	ldw lr, r26+132
	addi r12, r0, 1
	blt lr, r12, .LBB151_8
.LBB151_60:
	add lr, r6, r22
	add r15, r0, r0
	jal r0, .LBB151_63
.LBB151_61:
	addi r13, r0, 32
.LBB151_62:
	add r12, lr, r15
	stb r12+0, r13
	addi r15, r15, 1
	ldw r12, r26+132
	bge r15, r12, .LBB151_67
.LBB151_63:
	bne r9, r0, .LBB151_61
.LBB151_64:
	add r12, r17, r15
	ldbu r13, r12+0
	jal r0, .LBB151_62
.LBB151_65:
	addi lr, r0, 41
	bne fp, lr, .LBB151_8
.LBB151_66:
	addi lr, r22, 1
	add r12, r6, r22
	ldw r13, sp+16
	stb r12+0, r13
	add r22, lr, r0
	jal r0, .LBB151_8
.LBB151_67:
	add r22, r22, r15
	jal r0, .LBB151_8
.LBB151_68:
	add r9, r11, r0
	jal r0, .LBB151_108
.LBB151_69:
	andi r9, r21, 255
	addi r9, r9, -36
	addi lr, r0, 47
	bgtu r9, lr, .LBB151_92
.LBB151_70:
	slli r9, r9, 2
	lui lr, %hi(.LJTI151_4)
	addi lr, lr, %lo(.LJTI151_4)
	add r9, lr, r9
	ldw lr, r9+0
	add r9, r21, r0
	jalr r0, lr, 0
.LBB151_71:
	ldw r9, sp+32
	jal r0, .LBB151_91
.LBB151_72:
	addi r13, r0, 67
	bne fp, r13, .LBB151_74
.LBB151_73:
	stb lr+0, r13
	addi r12, r0, 82
	jal r0, .LBB151_75
.LBB151_74:
	addi r12, r0, 68
	stb lr+0, r12
	addi r12, r0, 66
.LBB151_75:
	stb lr+1, r12
	addi r22, r22, 2
	jal r0, .LBB151_8
.LBB151_76:
	ldw r9, sp+28
	jal r0, .LBB151_79
.LBB151_77:
	ldw r9, sp+24
	jal r0, .LBB151_79
.LBB151_78:
	ldw r9, sp+36
.LBB151_79:
	add lr, r6, r22
	stb lr+-1, r9
.LBB151_80:
	ldbu r9, r24+0
	addi lr, r22, 1
	add r13, r6, r22
	stb r13+0, r9
	add r24, r26, r0
	add r22, lr, r0
	add r9, r0, r0
	jal r0, .LBB151_8
.LBB151_81:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	blt r9, r11, .LBB151_80
.LBB151_82:
	add r9, r6, r22
	add r13, r0, r0
.LBB151_83:
	add r14, r9, r13
	addi r15, r0, 32
	stb r14+0, r15
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB151_83
.LBB151_84:
	blt r14, r11, .LBB151_80
.LBB151_85:
	addi r13, lr, 1
	add r14, r0, r0
.LBB151_86:
	add r15, r13, r14
	ldbu r15, r15+0
	add r25, r9, r14
	stb r25+0, r15
	addi r14, r14, 1
	ldw r15, lr+132
	blt r14, r15, .LBB151_86
.LBB151_87:
	add r22, r22, r14
	jal r0, .LBB151_80
.LBB151_88:
	ldw r9, sp+28
	jal r0, .LBB151_91
.LBB151_89:
	ldw r9, sp+24
	jal r0, .LBB151_91
.LBB151_90:
	ldw r9, sp+36
.LBB151_91:
	add lr, r6, r22
	stb lr+-1, r9
.LBB151_92:
	ldbu lr, r26+0
.LBB151_93:
	add r9, r0, r0
.LBB151_94:
	add r12, r6, r22
	stb r12+0, lr
.LBB151_95:
	addi r24, r24, 1
	jal r0, .LBB151_7
.LBB151_96:
	mul r9, r7, r18
	add lr, r3, r9
	ldw r9, lr+132
	sub r22, r22, r9
	addi r15, r0, 1
	blt r9, r15, .LBB151_92
.LBB151_97:
	add r9, r6, r22
	add r13, r0, r0
.LBB151_98:
	add r12, r9, r13
	addi r14, r0, 32
	stb r12+0, r14
	addi r13, r13, 1
	ldw r14, lr+132
	blt r13, r14, .LBB151_98
.LBB151_99:
	blt r14, r15, .LBB151_92
.LBB151_100:
	addi r13, lr, 1
	add r14, r0, r0
.LBB151_101:
	add r12, r13, r14
	ldbu r12, r12+0
	add r15, r9, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, lr+132
	blt r14, r12, .LBB151_101
.LBB151_102:
	add r22, r22, r14
	jal r0, .LBB151_92
.LBB151_103:
	ldw lr, sp+28
	jal r0, .LBB151_106
.LBB151_104:
	ldw lr, sp+24
	jal r0, .LBB151_106
.LBB151_105:
	ldw lr, sp+36
.LBB151_106:
	add r9, r6, r22
	stb r9+-1, lr
.LBB151_107:
	add r9, r0, r0
.LBB151_108:
	andi lr, r21, 255
	sgtu r12, lr, r11
	sub r12, r0, r12
	xori lr, lr, 1
	and lr, lr, r12
	xori r21, lr, 1
	jal r0, .LBB151_8
.LBB151_109:
	mul r9, r7, r18
	add r9, r3, r9
	ldw lr, r9+132
	sub r22, r22, lr
	addi r12, r0, 1
	blt lr, r12, .LBB151_107
.LBB151_110:
	addi lr, r9, 1
	add r13, r6, r22
	add r14, r0, r0
.LBB151_111:
	add r12, lr, r14
	ldbu r12, r12+0
	add r15, r13, r14
	stb r15+0, r12
	addi r14, r14, 1
	ldw r12, r9+132
	blt r14, r12, .LBB151_111
.LBB151_112:
	add r22, r22, r14
	jal r0, .LBB151_107
.LBB151_113:
	addi r8, lr, 1028
	add r8, r3, r8
	ldw r9, r8+0
	addi r8, r0, 1
	blt r9, r8, .LBB151_117
.LBB151_114:
	addi r10, r0, 48
	add r12, r4, r0
	add r11, r8, r0
.LBB151_115:
	ldbu r13, r12+0
	seq r13, r13, r10
	sub r13, r0, r13
	and r11, r11, r13
	addi r9, r9, -1
	addi r12, r12, 1
	bne r9, r0, .LBB151_115
.LBB151_116:
	beq r11, r0, .LBB151_4
.LBB151_117:
	addi r4, lr, 1036
	add r4, r3, r4
	ldw r5, r4+0
	blt r5, r8, .LBB151_120
.LBB151_118:
	addi r5, lr, 1044
	add r3, r3, r5
	addi r5, r0, 0
	add r7, r0, r0
.LBB151_119:
	ldw r8, r3+0
	seq r8, r8, r5
	sub r8, r0, r8
	andi r8, r8, 10
	xori r8, r8, 42
	add r9, r6, r7
	stb r9+0, r8
	addi r7, r7, 1
	ldw r8, r4+0
	blt r7, r8, .LBB151_119
.LBB151_120:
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
.Lfunc_end151:
	.size	pic_edit, .Lfunc_end151-pic_edit
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI151_0,@object
.LJTI151_0:
	.word	.LBB151_11
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_11
	.word	.LBB151_48
	.word	.LBB151_24
	.word	.LBB151_11
	.word	.LBB151_6
	.word	.LBB151_11
	.word	.LBB151_6
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_28
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_39
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_11
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_51
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_24
	.size	.LJTI151_0, 220
	.type	.LJTI151_1,@object
.LJTI151_1:
	.word	.LBB151_20
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_20
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_20
	.word	.LBB151_6
	.word	.LBB151_20
	.word	.LBB151_6
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_39
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_20
	.size	.LJTI151_1, 192
	.type	.LJTI151_2,@object
.LJTI151_2:
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_6
	.word	.LBB151_36
	.word	.LBB151_6
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_39
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_6
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_36
	.word	.LBB151_48
	.word	.LBB151_48
	.word	.LBB151_51
	.size	.LJTI151_2, 204
	.type	.LJTI151_3,@object
.LJTI151_3:
	.word	.LBB151_106
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_58
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_103
	.word	.LBB151_108
	.word	.LBB151_105
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_109
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_108
	.word	.LBB151_104
	.size	.LJTI151_3, 192
	.type	.LJTI151_4,@object
.LJTI151_4:
	.word	.LBB151_91
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_71
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_88
	.word	.LBB151_92
	.word	.LBB151_90
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_96
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_92
	.word	.LBB151_89
	.size	.LJTI151_4, 192
	.type	.LJTI151_5,@object
.LJTI151_5:
	.word	.LBB151_79
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_31
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_76
	.word	.LBB151_80
	.word	.LBB151_78
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_81
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_80
	.word	.LBB151_77
	.size	.LJTI151_5, 192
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
	.word	0
	.word	0                               # 0x0
	.word	0                               # 0x0
	.word	0
	.zero	8
	.zero	8
	.word	0
	.size	pli_sysprint, 200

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
	.comm	sfile_in,200,4
	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"pli: no storage for GET STRING\n"
	.size	.L.str.8, 32

	.type	sfile_out,@object               # @sfile_out
	.local	sfile_out
	.comm	sfile_out,200,4
	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"a decimal result past its precision"
	.size	.L.str.9, 36

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"%.*f"
	.size	.L.str.10, 5

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"%.20e"
	.size	.L.str.11, 6

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	"SQRT of a negative value"
	.size	.L.str.12, 25

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"LOG of a value not positive"
	.size	.L.str.13, 28

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.14, 29

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.15, 30

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.16, 21

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.17, 21

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.18, 22

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"ATAN(0,0)"
	.size	.L.str.19, 10

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"ATAND(0,0)"
	.size	.L.str.20, 11

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.21, 56

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"zero to a negative power (G 9.4.2.15)"
	.size	.L.str.22, 38

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"%.*e"
	.size	.L.str.23, 5

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"COPY with a negative count"
	.size	.L.str.24, 27

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.25, 29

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

	.type	.L.str.26,@object               # @.str.26
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.26:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.26, 52

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"SYSPRINT"
	.size	.L.str.27, 9

	.type	pli_sysin,@object               # @pli_sysin
	.bss
	.globl	pli_sysin
	.p2align	2, 0x0
pli_sysin:
	.zero	200
	.size	pli_sysin, 200

	.type	.L.str.28,@object               # @.str.28
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.28:
	.asciz	"SYSIN"
	.size	.L.str.28, 6

	.type	finishing,@object               # @finishing
	.local	finishing
	.comm	finishing,1,4
	.type	pli_rc,@object                  # @pli_rc
	.local	pli_rc
	.comm	pli_rc,4,4
	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.29, 24

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"FREE of the null pointer"
	.size	.L.str.30, 25

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"the area is full"
	.size	.L.str.31, 17

	.type	.L.str.32,@object               # @.str.32
.L.str.32:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.32, 41

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"the target area is too small"
	.size	.L.str.33, 29

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.34, 54

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.35, 44

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"pli: no storage\n"
	.size	.L.str.36, 17

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"a character not 0 or 1, to BIT"
	.size	.L.str.37, 31

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"a STRING's format has no control items but X (G 8.8.1.5.1 Case 2)"
	.size	.L.str.38, 66

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"the end of the data inside an X item"
	.size	.L.str.39, 37

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"PAGE, LINE and TAB are output's format items"
	.size	.L.str.40, 45

	.type	pli_ein.vb,@object              # @pli_ein.vb
	.local	pli_ein.vb
	.comm	pli_ein.vb,4,4
	.type	pli_ein.vcap,@object            # @pli_ein.vcap
	.local	pli_ein.vcap
	.comm	pli_ein.vcap,4,4
	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"the L format is for a file"
	.size	.L.str.41, 27

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"an input format item needs its width"
	.size	.L.str.42, 37

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"a picture the run time cannot take"
	.size	.L.str.43, 35

	.type	eb,@object                      # @eb
	.local	eb
	.comm	eb,256,1
	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"EDIT's picture is not a numeric picture (G 4.6.6)"
	.size	.L.str.44, 50

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"the file is not open after UNDEFINEDFILE"
	.size	.L.str.45, 41

	.type	.L.str.46,@object               # @.str.46
.L.str.46:
	.asciz	"a record statement on a file not open for RECORD"
	.size	.L.str.46, 49

	.type	.L.str.47,@object               # @.str.47
.L.str.47:
	.asciz	"READ from a file not open for INPUT or UPDATE"
	.size	.L.str.47, 46

	.type	.L.str.48,@object               # @.str.48
.L.str.48:
	.asciz	"READ KEY on a file not KEYED"
	.size	.L.str.48, 29

	.type	.L.str.49,@object               # @.str.49
.L.str.49:
	.asciz	"no record has the key"
	.size	.L.str.49, 22

	.type	.L.str.50,@object               # @.str.50
.L.str.50:
	.asciz	"READ without KEY on a DIRECT file"
	.size	.L.str.50, 34

	.type	.L.str.51,@object               # @.str.51
.L.str.51:
	.asciz	"the record is smaller than the variable"
	.size	.L.str.51, 40

	.type	.L.str.52,@object               # @.str.52
.L.str.52:
	.asciz	"the record is larger than the variable"
	.size	.L.str.52, 39

	.type	.L.str.53,@object               # @.str.53
.L.str.53:
	.asciz	"the record is longer than the VARYING string's maximum"
	.size	.L.str.53, 55

	.type	.L.str.54,@object               # @.str.54
.L.str.54:
	.asciz	"no storage for READ SET"
	.size	.L.str.54, 24

	.type	.L.str.55,@object               # @.str.55
.L.str.55:
	.asciz	"WRITE to a file not open for OUTPUT or UPDATE"
	.size	.L.str.55, 46

	.type	.L.str.56,@object               # @.str.56
.L.str.56:
	.asciz	"KEYFROM on a file not KEYED"
	.size	.L.str.56, 28

	.type	.L.str.57,@object               # @.str.57
.L.str.57:
	.asciz	"WRITE to a KEYED file needs KEYFROM"
	.size	.L.str.57, 36

	.type	.L.str.58,@object               # @.str.58
.L.str.58:
	.asciz	"a record has the key already"
	.size	.L.str.58, 29

	.type	.L.str.59,@object               # @.str.59
.L.str.59:
	.asciz	"REWRITE to a file not open for UPDATE"
	.size	.L.str.59, 38

	.type	.L.str.60,@object               # @.str.60
.L.str.60:
	.asciz	"REWRITE without a record read"
	.size	.L.str.60, 30

	.type	.L.str.61,@object               # @.str.61
.L.str.61:
	.asciz	"DELETE on a file not open for UPDATE"
	.size	.L.str.61, 37

	.type	.L.str.62,@object               # @.str.62
.L.str.62:
	.asciz	"DELETE without a record read"
	.size	.L.str.62, 29

	.type	pli_files,@object               # @pli_files
	.local	pli_files
	.comm	pli_files,4,4
	.type	.L.str.63,@object               # @.str.63
.L.str.63:
	.asciz	"pli: no storage for a dataset\n"
	.size	.L.str.63, 31

	.type	.L.str.64,@object               # @.str.64
.L.str.64:
	.asciz	"rb"
	.size	.L.str.64, 3

	.type	.L.str.65,@object               # @.str.65
.L.str.65:
	.asciz	"r+b"
	.size	.L.str.65, 4

	.type	.L.str.66,@object               # @.str.66
.L.str.66:
	.asciz	"wb"
	.size	.L.str.66, 3

	.type	.L.str.67,@object               # @.str.67
.L.str.67:
	.asciz	"r"
	.size	.L.str.67, 2

	.type	.L.str.68,@object               # @.str.68
.L.str.68:
	.asciz	"w"
	.size	.L.str.68, 2

	.type	.L.str.69,@object               # @.str.69
.L.str.69:
	.asciz	"DD_"
	.size	.L.str.69, 4

	.type	.L.str.70,@object               # @.str.70
.L.str.70:
	.asciz	"the dataset cannot be written back"
	.size	.L.str.70, 35

	.type	.L.str.71,@object               # @.str.71
.L.str.71:
	.asciz	"GET from a file not open for STREAM INPUT"
	.size	.L.str.71, 42

	.type	.L.str.72,@object               # @.str.72
.L.str.72:
	.asciz	"PUT to a file not open for STREAM OUTPUT"
	.size	.L.str.72, 41

	.type	.L.str.73,@object               # @.str.73
.L.str.73:
	.asciz	"GET STRING past the string's end"
	.size	.L.str.73, 33

	.type	tokcap,@object                  # @tokcap
	.local	tokcap
	.comm	tokcap,4,4
	.type	.L.str.74,@object               # @.str.74
.L.str.74:
	.asciz	"0123456789ABCDEF"
	.size	.L.str.74, 17

	.type	.L.str.75,@object               # @.str.75
.L.str.75:
	.asciz	"PUT STRING past the string's length"
	.size	.L.str.75, 36

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.76,@object               # @.str.76
.L.str.76:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.76, 30

	.type	onkey_s,@object                 # @onkey_s
	.local	onkey_s
	.comm	onkey_s,4,4
	.type	onkey_n,@object                 # @onkey_n
	.local	onkey_n
	.comm	onkey_n,4,4
	.type	.L.str.77,@object               # @.str.77
.L.str.77:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.77, 30

	.type	.L.str.78,@object               # @.str.78
.L.str.78:
	.asciz	"SNAP"
	.size	.L.str.78, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.79,@object               # @.str.79
.L.str.79:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.79, 43

	.type	.L.str.80,@object               # @.str.80
.L.str.80:
	.asciz	"pli: %s(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.80, 38

	.type	io_names,@object                # @io_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
io_names:
	.word	.L.str.85
	.word	.L.str.86
	.word	.L.str.87
	.word	.L.str.88
	.word	.L.str.89
	.word	.L.str.90
	.word	.L.str.91
	.size	io_names, 28

	.type	.L.str.81,@object               # @.str.81
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.81:
	.asciz	": %s"
	.size	.L.str.81, 5

	.type	.L.str.82,@object               # @.str.82
.L.str.82:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.82, 45

	.type	.L.str.83,@object               # @.str.83
.L.str.83:
	.asciz	"?"
	.size	.L.str.83, 2

	.type	.L.str.84,@object               # @.str.84
.L.str.84:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.84, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.83
	.word	.L.str.92
	.word	.L.str.93
	.word	.L.str.94
	.word	.L.str.95
	.word	.L.str.96
	.word	.L.str.97
	.word	.L.str.98
	.word	.L.str.99
	.word	.L.str.100
	.word	.L.str.101
	.size	cond_names, 44

	.type	.L.str.85,@object               # @.str.85
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.85:
	.asciz	"ENDFILE"
	.size	.L.str.85, 8

	.type	.L.str.86,@object               # @.str.86
.L.str.86:
	.asciz	"ENDPAGE"
	.size	.L.str.86, 8

	.type	.L.str.87,@object               # @.str.87
.L.str.87:
	.asciz	"UNDEFINEDFILE"
	.size	.L.str.87, 14

	.type	.L.str.88,@object               # @.str.88
.L.str.88:
	.asciz	"TRANSMIT"
	.size	.L.str.88, 9

	.type	.L.str.89,@object               # @.str.89
.L.str.89:
	.asciz	"KEY"
	.size	.L.str.89, 4

	.type	.L.str.90,@object               # @.str.90
.L.str.90:
	.asciz	"RECORD"
	.size	.L.str.90, 7

	.type	.L.str.91,@object               # @.str.91
.L.str.91:
	.asciz	"BEGINPAGE"
	.size	.L.str.91, 10

	.type	.L.str.92,@object               # @.str.92
.L.str.92:
	.asciz	"CONVERSION"
	.size	.L.str.92, 11

	.type	.L.str.93,@object               # @.str.93
.L.str.93:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.93, 14

	.type	.L.str.94,@object               # @.str.94
.L.str.94:
	.asciz	"OVERFLOW"
	.size	.L.str.94, 9

	.type	.L.str.95,@object               # @.str.95
.L.str.95:
	.asciz	"SIZE"
	.size	.L.str.95, 5

	.type	.L.str.96,@object               # @.str.96
.L.str.96:
	.asciz	"UNDERFLOW"
	.size	.L.str.96, 10

	.type	.L.str.97,@object               # @.str.97
.L.str.97:
	.asciz	"ZERODIVIDE"
	.size	.L.str.97, 11

	.type	.L.str.98,@object               # @.str.98
.L.str.98:
	.asciz	"AREA"
	.size	.L.str.98, 5

	.type	.L.str.99,@object               # @.str.99
.L.str.99:
	.asciz	"ERROR"
	.size	.L.str.99, 6

	.type	.L.str.100,@object              # @.str.100
.L.str.100:
	.asciz	"FINISH"
	.size	.L.str.100, 7

	.type	.L.str.101,@object              # @.str.101
.L.str.101:
	.asciz	"STORAGE"
	.size	.L.str.101, 8

	.type	.L.str.102,@object              # @.str.102
.L.str.102:
	.asciz	"condition raised"
	.size	.L.str.102, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.103,@object              # @.str.103
.L.str.103:
	.asciz	"a character string that is not a number"
	.size	.L.str.103, 40

	.type	.L.str.104,@object              # @.str.104
.L.str.104:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.104, 60

	.type	.L.str.105,@object              # @.str.105
.L.str.105:
	.asciz	"%.17e"
	.size	.L.str.105, 6

	.type	.L.str.106,@object              # @.str.106
.L.str.106:
	.asciz	"0"
	.size	.L.str.106, 2

	.type	.L.str.107,@object              # @.str.107
.L.str.107:
	.asciz	"the end of the data inside a data item"
	.size	.L.str.107, 39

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
