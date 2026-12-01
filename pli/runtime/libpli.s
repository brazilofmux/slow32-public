	.file	"libpli.c"
	.text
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
	beq r4, r0, .LBB0_7
.LBB0_1:
	addi r1, r0, 0
	slt r1, r4, r1
	sub r1, r0, r1
	xori r3, r4, 1
	and r1, r3, r1
	xor r13, r4, r1
	ldw r1, r11+20
	beq r1, r0, .LBB0_8
.LBB0_2:
	ldw r3, r11+16
	ldw r1, r11+4
	bgt r1, r3, .LBB0_10
.LBB0_3:
	add r4, r1, r13
	bge r3, r4, .LBB0_10
.LBB0_4:
	addi r14, r1, -1
	lui r13, %hi(stdout)
	addi r12, r0, 10
.LBB0_5:
	ldw r4, r13+%lo(stdout)
	add r3, r12, r0
	jal r31, putc
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r14, r14, 1
	blt r14, r1, .LBB0_5
.LBB0_6:
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 12
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
	jal r0, .LBB0_12
.LBB0_7:
	lui r1, %hi(stdout)
	ldw r4, r1+%lo(stdout)
	addi r3, r0, 13
	jal r31, putc
	stw r11+0, r0
	jal r0, .LBB0_12
.LBB0_8:
	lui r14, %hi(stdout)
	addi r12, r0, 10
.LBB0_9:
	ldw r4, r14+%lo(stdout)
	add r3, r12, r0
	jal r31, putc
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB0_9
	jal r0, .LBB0_12
.LBB0_10:
	lui r14, %hi(stdout)
	addi r12, r0, 10
.LBB0_11:
	ldw r4, r14+%lo(stdout)
	add r3, r12, r0
	jal r31, putc
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	addi r13, r13, -1
	bne r13, r0, .LBB0_11
.LBB0_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end0:
	.size	pli_put_skip, .Lfunc_end0-pli_put_skip
                                        # -- End function
	.globl	pli_put_page                    # -- Begin function pli_put_page
	.p2align	2
	.type	pli_put_page,@function
pli_put_page:                           # @pli_put_page
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	lui r1, %hi(stdout)
	ldw r4, r1+%lo(stdout)
	addi r3, r0, 12
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end1:
	.size	pli_put_page, .Lfunc_end1-pli_put_page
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
	bne r3, r0, .LBB2_2
.LBB2_1:
	beq r4, r1, .LBB2_13
.LBB2_2:
	ldw r3, r11+16
	ble r4, r1, .LBB2_5
.LBB2_3:
	bgt r4, r3, .LBB2_6
.LBB2_4:
	sub r4, r4, r1
	add r3, r11, r0
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, pli_put_skip
.LBB2_5:
	bgt r3, r1, .LBB2_8
.LBB2_6:
	ble r4, r3, .LBB2_11
.LBB2_7:
	blt r3, r1, .LBB2_11
.LBB2_8:
	addi r14, r1, -1
	lui r13, %hi(stdout)
	addi r12, r0, 10
.LBB2_9:
	ldw r4, r13+%lo(stdout)
	add r3, r12, r0
	jal r31, putc
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r1, r11+16
	addi r14, r14, 1
	blt r14, r1, .LBB2_9
.LBB2_10:
	ldw r4, r13+%lo(stdout)
	jal r0, .LBB2_12
.LBB2_11:
	lui r1, %hi(stdout)
	ldw r4, r1+%lo(stdout)
.LBB2_12:
	addi r3, r0, 12
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	ldw r1, r11+8
	addi r1, r1, 1
	stw r11+8, r1
.LBB2_13:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end2:
	.size	pli_put_line, .Lfunc_end2-pli_put_line
                                        # -- End function
	.globl	pli_put_list                    # -- Begin function pli_put_list
	.p2align	2
	.type	pli_put_list,@function
pli_put_list:                           # @pli_put_list
# %bb.0:
	addi r4, r0, 1
	stw r3+60, r4
	ldw r1, r3+20
	beq r1, r0, .LBB3_5
.LBB3_1:
	ldw r1, r3+24
	blt r1, r4, .LBB3_8
.LBB3_2:
	ldw r4, r3+0
	addi r5, r3, 28
.LBB3_3:
	ldw r6, r5+0
	addi r6, r6, -1
	beq r4, r6, .LBB3_6
.LBB3_4:
	addi r5, r5, 4
	addi r1, r1, -1
	bne r1, r0, .LBB3_3
	jal r0, .LBB3_8
.LBB3_5:
	ldw r1, r3+0
	addi r4, r0, 0
	sgt r1, r1, r4
	jal r0, .LBB3_7
.LBB3_6:
	add r1, r0, r0
.LBB3_7:
	stw r3+60, r1
.LBB3_8:
	jalr r0, r31, 0
.Lfunc_end3:
	.size	pli_put_list, .Lfunc_end3-pli_put_list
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
	beq r1, r0, .LBB4_2
.LBB4_1:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, put_item
.LBB4_2:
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
	blt r11, r6, .LBB4_8
.LBB4_3:
	add r4, r13, r0
	addi r6, r0, 1
	jal r0, .LBB4_6
.LBB4_4:
	addi r6, r6, 2
	add r5, r12, r5
	stb r5+0, r1
.LBB4_5:
	addi r11, r11, -1
	addi r4, r4, 1
	beq r11, r0, .LBB4_8
.LBB4_6:
	ldbu r7, r4+0
	addi r5, r6, 1
	add r8, r12, r6
	stb r8+0, r7
	beq r7, r1, .LBB4_4
.LBB4_7:
	add r6, r5, r0
	jal r0, .LBB4_5
.LBB4_8:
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
.Lfunc_end4:
	.size	pli_put_char, .Lfunc_end4-pli_put_char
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
	beq r1, r0, .LBB5_7
.LBB5_1:
	beq r16, r0, .LBB5_29
.LBB5_2:
	ldw r1, r13+24
	addi r14, r0, 1
	blt r1, r14, .LBB5_9
.LBB5_3:
	ldw r3, r13+0
	addi r4, r13, 28
	add r5, r0, r0
	jal r0, .LBB5_5
.LBB5_4:
	addi r1, r1, -1
	addi r4, r4, 4
	beq r1, r0, .LBB5_10
.LBB5_5:
	ldw r6, r4+0
	addi r7, r6, -1
	bge r3, r7, .LBB5_4
.LBB5_6:
	ldw r7, r13+12
	sle r6, r6, r7
	add r5, r5, r6
	jal r0, .LBB5_4
.LBB5_7:
	beq r16, r0, .LBB5_29
.LBB5_8:
	addi r4, r0, 32
	add r3, r13, r0
	jal r31, out_symbol
	jal r0, .LBB5_29
.LBB5_9:
	add r5, r0, r0
.LBB5_10:
	bge r5, r16, .LBB5_16
.LBB5_11:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, pli_put_skip
	ldw r1, r13+24
	blt r1, r14, .LBB5_29
.LBB5_12:
	ldw r3, r13+28
	beq r3, r14, .LBB5_29
.LBB5_13:
	addi r3, r13, 28
	ldw r4, r13+0
	addi r4, r4, 1
.LBB5_14:
	ldw r5, r3+0
	bgt r5, r4, .LBB5_26
.LBB5_15:
	addi r3, r3, 4
	addi r1, r1, -1
	bne r1, r0, .LBB5_14
	jal r0, .LBB5_29
.LBB5_16:
	blt r16, r14, .LBB5_29
.LBB5_17:
	addi r17, r13, 28
	addi r15, r0, 32
	add r18, r0, r0
	jal r0, .LBB5_19
.LBB5_18:
	addi r18, r18, 1
	beq r18, r16, .LBB5_29
.LBB5_19:
	ldw r1, r13+24
	blt r1, r14, .LBB5_18
.LBB5_20:
	ldw r3, r13+0
	addi r3, r3, 1
	add r4, r17, r0
.LBB5_21:
	ldw r5, r4+0
	bgt r5, r3, .LBB5_23
.LBB5_22:
	addi r4, r4, 4
	addi r1, r1, -1
	bne r1, r0, .LBB5_21
	jal r0, .LBB5_18
.LBB5_23:
	blt r5, r0, .LBB5_18
.LBB5_24:
	addi r19, r5, -1
.LBB5_25:
	add r3, r13, r0
	add r4, r15, r0
	jal r31, out_symbol
	ldw r1, r13+0
	blt r1, r19, .LBB5_25
	jal r0, .LBB5_18
.LBB5_26:
	blt r5, r0, .LBB5_29
.LBB5_27:
	addi r15, r5, -1
	addi r14, r0, 32
.LBB5_28:
	add r3, r13, r0
	add r4, r14, r0
	jal r31, out_symbol
	ldw r1, r13+0
	blt r1, r15, .LBB5_28
.LBB5_29:
	addi r14, r0, 1
	stw r13+60, r14
	ldw r1, r13+0
	beq r1, r0, .LBB5_32
.LBB5_30:
	ldw r3, r13+12
	sub r1, r3, r1
	ble r11, r1, .LBB5_32
.LBB5_31:
	addi r4, r0, 1
	add r3, r13, r0
	jal r31, pli_put_skip
.LBB5_32:
	blt r11, r14, .LBB5_34
.LBB5_33:
	ldbu r4, r12+0
	add r3, r13, r0
	jal r31, out_symbol
	addi r11, r11, -1
	addi r12, r12, 1
	bne r11, r0, .LBB5_33
.LBB5_34:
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
.Lfunc_end5:
	.size	put_item, .Lfunc_end5-put_item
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
.Lfunc_end6:
	.size	pli_put_bit1, .Lfunc_end6-pli_put_bit1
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
.Lfunc_end7:
	.size	pli_fix2char, .Lfunc_end7-pli_fix2char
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
.LBB8_1:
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
	bne r14, r0, .LBB8_1
.LBB8_2:
	addi r8, r9, -1
	bge r8, r7, .LBB8_6
.LBB8_3:
	add r10, r4, r9
	addi r1, r7, 1
	sub r9, r7, r9
	addi r9, r9, 1
	addi lr, r0, 48
.LBB8_4:
	stb r10+0, lr
	addi r9, r9, -1
	addi r10, r10, 1
	bne r9, r0, .LBB8_4
.LBB8_5:
	add r9, r1, r0
.LBB8_6:
	addi r1, r6, 3
	addi r10, r0, 1
	blt r1, r10, .LBB8_9
.LBB8_7:
	addi lr, r0, 32
	add r11, r3, r0
	add r12, r1, r0
.LBB8_8:
	stb r11+0, lr
	addi r12, r12, -1
	addi r11, r11, 1
	bne r12, r0, .LBB8_8
.LBB8_9:
	blt r7, r10, .LBB8_13
.LBB8_10:
	addi r10, r3, 2
	add lr, r4, r0
	add r11, r7, r0
.LBB8_11:
	ldbu r12, lr+0
	add r13, r10, r6
	stb r13+0, r12
	addi r6, r6, -1
	addi r11, r11, -1
	addi lr, lr, 1
	bne r11, r0, .LBB8_11
.LBB8_12:
	addi r10, r6, 1
	add r6, r3, r6
	addi lr, r0, 46
	stb r6+2, lr
	blt r7, r9, .LBB8_14
	jal r0, .LBB8_16
.LBB8_13:
	addi r10, r6, 2
	bge r7, r9, .LBB8_16
.LBB8_14:
	xor r6, r7, r8
	sgt r9, r7, r8
	sub r9, r0, r9
	and r6, r6, r9
	xor r6, r8, r6
	sub r6, r6, r7
	addi r6, r6, 1
	add r4, r4, r7
.LBB8_15:
	add r7, r10, r0
	ldbu r8, r4+0
	addi r10, r10, -1
	add r7, r3, r7
	stb r7+0, r8
	addi r6, r6, -1
	addi r4, r4, 1
	bne r6, r0, .LBB8_15
.LBB8_16:
	addi r4, r0, -1
	bgt r5, r4, .LBB8_19
.LBB8_17:
	blt r10, r0, .LBB8_19
.LBB8_18:
	add r3, r3, r10
	addi r4, r0, 45
	stb r3+0, r4
.LBB8_19:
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
.Lfunc_end8:
	.size	fix_chars, .Lfunc_end8-fix_chars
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
.Lfunc_end9:
	.size	pli_put_fixed, .Lfunc_end9-pli_put_fixed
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
	beq lr, r0, .LBB10_4
.LBB10_1:
	addi r6, r6, -1
	addi r15, r0, 1
	add r14, r0, r0
.LBB10_2:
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
	bgtu r16, r15, .LBB10_2
.LBB10_3:
	addi r6, r14, 1
	jal r0, .LBB10_5
.LBB10_4:
	addi r6, r0, 1
.LBB10_5:
	addi r1, r1, 12
	xor lr, r6, r4
	slt r6, r6, r4
	sub r6, r0, r6
	and r6, lr, r6
	xor r14, r4, r6
	stw sp+1048, r14
	beq r4, r0, .LBB10_11
.LBB10_6:
	addi r4, r0, 9
	add r6, r1, r0
	add lr, r14, r0
.LBB10_7:
	ldbu r15, r6+0
	sgtu r16, r15, r4
	sub r16, r0, r16
	and r16, r15, r16
	xor r15, r15, r16
	stb r6+0, r15
	addi lr, lr, -1
	addi r6, r6, 1
	bne lr, r0, .LBB10_7
.LBB10_8:
	addi r4, sp, 1044
	addi r4, r4, 11
	addi r6, r0, 1
.LBB10_9:
	add lr, r14, r0
	add r14, r4, r14
	ldbu r14, r14+0
	bne r14, r0, .LBB10_12
.LBB10_10:
	addi r14, lr, -1
	stw sp+1048, r14
	bgtu lr, r6, .LBB10_9
.LBB10_11:
	stw sp+1044, r0
	add r17, r0, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB10_25
	jal r0, .LBB10_13
.LBB10_12:
	add r14, lr, r0
	addi r6, r0, 6
                                        # implicit-def: $r4
	bgt r3, r6, .LBB10_25
.LBB10_13:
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
	beq lr, r0, .LBB10_17
.LBB10_14:
	addi r7, r8, -1
	addi r15, r0, 1
	add r8, r0, r0
.LBB10_15:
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
	bgtu r16, r15, .LBB10_15
.LBB10_16:
	addi r7, r8, 1
	jal r0, .LBB10_18
.LBB10_17:
	addi r7, r0, 1
.LBB10_18:
	xor r8, r7, r6
	slt r7, r7, r6
	sub r7, r0, r7
	and r7, r8, r7
	xor r7, r6, r7
	stw sp+956, r7
	beq r6, r0, .LBB10_24
.LBB10_19:
	addi r5, r5, 12
	addi r6, r0, 9
	add r8, r7, r0
.LBB10_20:
	ldbu lr, r5+0
	sgtu r15, lr, r6
	sub r15, r0, r15
	and r15, lr, r15
	xor lr, lr, r15
	stb r5+0, lr
	addi r8, r8, -1
	addi r5, r5, 1
	bne r8, r0, .LBB10_20
.LBB10_21:
	addi r5, sp, 952
	addi r5, r5, 11
	addi r6, r0, 1
.LBB10_22:
	add r8, r7, r0
	add r7, r5, r7
	ldbu r7, r7+0
	bne r7, r0, .LBB10_25
.LBB10_23:
	addi r7, r8, -1
	stw sp+956, r7
	bgtu r8, r6, .LBB10_22
.LBB10_24:
	stw sp+952, r0
	add r4, r0, r0
.LBB10_25:
	addi r5, r0, 12
	bgtu r3, r5, .LBB10_101
.LBB10_26:
	slli r5, r3, 2
	lui r6, %hi(.LJTI10_0)
	addi r6, r6, %lo(.LJTI10_0)
	add r5, r6, r5
	ldw r5, r5+0
	jalr r0, r5, 0
.LBB10_27:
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
	bne r1, r3, .LBB10_93
.LBB10_28:
	addi r4, sp, 2047
	addi r3, r4, 297
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_77
.LBB10_29:
	addi r4, r0, 1
	blt r3, r4, .LBB10_33
.LBB10_30:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB10_31:
	addi r6, sp, 2047
	addi r5, r6, 297
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB10_90
.LBB10_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_31
.LBB10_33:
	add r3, r0, r0
	jal r0, .LBB10_92
.LBB10_34:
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
	beq r1, r0, .LBB10_107
.LBB10_35:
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
	blt r4, r3, .LBB10_38
.LBB10_36:
	ldw r3, sp+1872
	beq r3, r1, .LBB10_38
.LBB10_37:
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
.LBB10_38:
	addi r3, sp, 1968
	addi r1, sp, 2047
	addi r4, r1, 201
	jal r0, .LBB10_102
.LBB10_39:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	add r15, r9, r0
	jal r31, memcpy
	ldw r1, sp+1976
	ble r1, r15, .LBB10_103
.LBB10_40:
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
	jal r0, .LBB10_103
.LBB10_41:
	ldw r7, sp+956
	add r6, r7, r14
	xori r3, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r3, r3, r5
	xori r5, r3, 80
	addi r3, r0, 1
	blt r6, r3, .LBB10_44
.LBB10_42:
	addi r8, sp, 1136
	add r9, r5, r0
.LBB10_43:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB10_43
.LBB10_44:
	blt r14, r3, .LBB10_51
.LBB10_45:
	addi r8, sp, 952
	blt r7, r3, .LBB10_51
.LBB10_46:
	addi r8, r8, 12
	addi r9, sp, 1136
	add r10, r0, r0
	jal r0, .LBB10_48
.LBB10_47:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r14, .LBB10_51
.LBB10_48:
	add lr, r1, r10
	add r15, r9, r0
	add r16, r0, r0
.LBB10_49:
	add r18, r10, r16
	bge r18, r5, .LBB10_47
.LBB10_50:
	ldbu r18, lr+0
	add r19, r8, r16
	ldbu r19, r19+0
	mul r18, r19, r18
	ldw r19, r15+0
	add r18, r18, r19
	stw r15+0, r18
	addi r16, r16, 1
	addi r15, r15, 4
	bne r7, r16, .LBB10_49
	jal r0, .LBB10_47
.LBB10_51:
	blt r6, r3, .LBB10_84
.LBB10_52:
	addi r1, sp, 1136
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB10_54
.LBB10_53:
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
	beq r5, r9, .LBB10_78
.LBB10_54:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB10_53
.LBB10_55:
	srli r14, lr, 31
	srai r15, lr, 2
	add r14, r15, r14
	ldw r15, r1+0
	add r14, r15, r14
	stw r1+0, r14
	jal r0, .LBB10_53
.LBB10_56:
	add r13, r10, r0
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
	beq r1, r0, .LBB10_107
.LBB10_57:
	srli r1, r11, 8
	andi r13, r1, 255
	addi r3, sp, 2047
	ldw r1, r3+209
	add r1, r1, r13
	addi r4, sp, 2047
	ldw r3, r4+113
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+113, r0
	stw r1+209, r0
	blt r4, r0, .LBB10_86
.LBB10_58:
	addi r3, r1, 105
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+113, r0
	jal r0, .LBB10_87
.LBB10_59:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r17, r1
	sgt r1, r14, r1
	and r1, r3, r1
	stw sp+1968, r1
	jal r0, .LBB10_103
.LBB10_60:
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
	jal r0, .LBB10_96
.LBB10_61:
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
	jal r0, .LBB10_97
.LBB10_62:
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
	bne r1, r3, .LBB10_81
.LBB10_63:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_88
.LBB10_64:
	addi r4, r0, 1
	blt r3, r4, .LBB10_68
.LBB10_65:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB10_66:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB10_98
.LBB10_67:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_66
.LBB10_68:
	add r3, r0, r0
	jal r0, .LBB10_100
.LBB10_69:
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
	bne r1, r3, .LBB10_83
.LBB10_70:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_89
.LBB10_71:
	addi r4, r0, 1
	blt r3, r4, .LBB10_75
.LBB10_72:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB10_73:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB10_104
.LBB10_74:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_73
.LBB10_75:
	add r3, r0, r0
	jal r0, .LBB10_106
.LBB10_76:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1968, r0
	jal r0, .LBB10_103
.LBB10_77:
	slt r3, r3, r4
	jal r0, .LBB10_91
.LBB10_78:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	addi r1, sp, 1968
	addi r1, r1, 11
.LBB10_79:
	add r4, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB10_103
.LBB10_80:
	addi r5, r4, -1
	stw sp+1972, r5
	bgtu r4, r3, .LBB10_79
	jal r0, .LBB10_85
.LBB10_81:
	beq r1, r0, .LBB10_101
.LBB10_82:
	addi r3, sp, 1968
	addi r4, sp, 952
	jal r0, .LBB10_102
.LBB10_83:
	bne r1, r0, .LBB10_101
	jal r0, .LBB10_82
.LBB10_84:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	bne r6, r0, .LBB10_103
.LBB10_85:
	stw sp+1968, r0
	jal r0, .LBB10_103
.LBB10_86:
	sub r4, r0, r4
	addi r3, r1, 201
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+209, r0
.LBB10_87:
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
	stw sp+1976, r13
	jal r0, .LBB10_103
.LBB10_88:
	slt r3, r3, r4
	jal r0, .LBB10_99
.LBB10_89:
	slt r3, r3, r4
	jal r0, .LBB10_105
.LBB10_90:
	sltu r3, r5, r6
.LBB10_91:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB10_92:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB10_103
.LBB10_93:
	addi r1, r0, 9
	sne r1, r18, r1
	addi r3, r0, 0
	sne r3, r17, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB10_95
.LBB10_94:
	addi r4, r0, 10
	seq r4, r18, r4
	and r3, r4, r3
	beq r3, r0, .LBB10_103
.LBB10_95:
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
.LBB10_96:
	add r4, r0, r0
.LBB10_97:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB10_103
.LBB10_98:
	sltu r3, r5, r6
.LBB10_99:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB10_100:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	blt r1, r0, .LBB10_82
.LBB10_101:
	addi r3, sp, 1968
	addi r4, sp, 1044
.LBB10_102:
	addi r5, r0, 92
	jal r31, memcpy
.LBB10_103:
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
.LBB10_104:
	sltu r3, r5, r6
.LBB10_105:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB10_106:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB10_82
	jal r0, .LBB10_101
.LBB10_107:
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.14)
	addi r5, r5, %lo(.L.str.14)
	add r6, r13, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end10:
	.size	pli_dec, .Lfunc_end10-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI10_0,@object
.LJTI10_0:
	.word	.LBB10_60
	.word	.LBB10_61
	.word	.LBB10_41
	.word	.LBB10_56
	.word	.LBB10_34
	.word	.LBB10_62
	.word	.LBB10_69
	.word	.LBB10_59
	.word	.LBB10_76
	.word	.LBB10_27
	.word	.LBB10_27
	.word	.LBB10_27
	.word	.LBB10_39
	.size	.LJTI10_0, 52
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
	beq r4, r0, .LBB11_2
.LBB11_1:
	ldw r1, r12+0
	addi r3, r0, 0
	seq r1, r1, r3
	ldw r4, r12+4
	sgt r3, r4, r3
	and r1, r1, r3
	stw r12+0, r1
.LBB11_2:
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
	bne r3, r5, .LBB11_13
.LBB11_3:
	xor r5, r4, r1
	sgt r6, r4, r1
	sub r6, r0, r6
	and r5, r5, r6
	xor r5, r1, r5
	addi r6, r0, 1
	blt r5, r6, .LBB11_25
.LBB11_4:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	lui r9, 838861
	addi r9, r9, -819
	addi r10, r0, 10
	addi lr, r0, 78
	add r12, r0, r0
	add r14, r0, r0
.LBB11_5:
	add r13, r14, r0
	bge r14, r4, .LBB11_8
.LBB11_6:
	add r14, r6, r13
	ldbu r14, r14+0
	blt r13, r1, .LBB11_9
.LBB11_7:
	add r15, r0, r0
	jal r0, .LBB11_10
.LBB11_8:
	add r14, r0, r0
	bge r13, r1, .LBB11_7
.LBB11_9:
	add r15, r7, r13
	ldbu r15, r15+0
.LBB11_10:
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
	bne r15, r0, .LBB11_12
.LBB11_11:
	bleu r13, lr, .LBB11_5
.LBB11_12:
	add r1, r14, r0
	stw r11+4, r14
	jal r0, .LBB11_44
.LBB11_13:
	bne r4, r1, .LBB11_18
.LBB11_14:
	addi r6, r0, 1
	blt r4, r6, .LBB11_31
.LBB11_15:
	addi r7, r4, 11
	addi r6, r0, 2
.LBB11_16:
	add r8, r13, r7
	ldbu r8, r8+0
	add r9, r12, r7
	ldbu r9, r9+0
	bne r8, r9, .LBB11_30
.LBB11_17:
	addi r8, r7, -1
	addi r9, r7, -11
	add r7, r8, r0
	bge r9, r6, .LBB11_16
	jal r0, .LBB11_31
.LBB11_18:
	bge r4, r1, .LBB11_31
.LBB11_19:
	addi r3, r0, 1
	blt r1, r3, .LBB11_42
.LBB11_20:
	addi r6, r12, 12
	addi r7, r13, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB11_23
.LBB11_21:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB11_22:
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
	beq r1, r10, .LBB11_26
.LBB11_23:
	blt r10, r4, .LBB11_21
.LBB11_24:
	add r12, r0, r0
	jal r0, .LBB11_22
.LBB11_25:
	add r1, r0, r0
	stw r11+4, r0
	jal r0, .LBB11_44
.LBB11_26:
	stw r11+4, r1
	addi r4, r11, 11
.LBB11_27:
	add r6, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB11_43
.LBB11_28:
	addi r1, r6, -1
	stw r11+4, r1
	bgtu r6, r3, .LBB11_27
.LBB11_29:
	add r3, r5, r0
	jal r0, .LBB11_44
.LBB11_30:
	bltu r8, r9, .LBB11_19
.LBB11_31:
	addi r5, r0, 1
	blt r4, r5, .LBB11_41
.LBB11_32:
	addi r6, r13, 12
	addi r7, r12, 12
	addi r8, r11, 12
	addi r9, r0, 0
	add lr, r0, r0
	add r10, r0, r0
	jal r0, .LBB11_35
.LBB11_33:
	add r12, r7, r10
	ldbu r12, r12+0
.LBB11_34:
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
	beq r4, r10, .LBB11_37
.LBB11_35:
	blt r10, r1, .LBB11_33
.LBB11_36:
	add r12, r0, r0
	jal r0, .LBB11_34
.LBB11_37:
	stw r11+4, r4
	addi r6, r11, 11
.LBB11_38:
	add r1, r4, r0
	add r4, r6, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB11_44
.LBB11_39:
	addi r4, r1, -1
	stw r11+4, r4
	bgtu r1, r5, .LBB11_38
.LBB11_40:
	add r1, r4, r0
	jal r0, .LBB11_44
.LBB11_41:
	add r1, r4, r0
	stw r11+4, r4
	jal r0, .LBB11_44
.LBB11_42:
	add r3, r5, r0
	stw r11+4, r1
	jal r0, .LBB11_44
.LBB11_43:
	add r3, r5, r0
	add r1, r6, r0
.LBB11_44:
	stw r11+0, r3
	addi r3, r0, 1
	blt r1, r3, .LBB11_48
.LBB11_45:
	addi r4, r11, 11
.LBB11_46:
	add r5, r1, r0
	add r1, r4, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB11_50
.LBB11_47:
	addi r1, r5, -1
	stw r11+4, r1
	bgtu r5, r3, .LBB11_46
	jal r0, .LBB11_49
.LBB11_48:
	bne r1, r0, .LBB11_50
.LBB11_49:
	stw r11+0, r0
.LBB11_50:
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
	.size	dec_addsub, .Lfunc_end11-dec_addsub
                                        # -- End function
	.p2align	2                               # -- Begin function dec_rescale
	.type	dec_rescale,@function
dec_rescale:                            # @dec_rescale
# %bb.0:
	ldw r1, r3+8
	ble r1, r4, .LBB12_5
.LBB12_1:
	sub r1, r1, r4
	ldw r5, r3+4
	ble r5, r1, .LBB12_4
.LBB12_2:
	addi r6, r3, 12
	add r7, r5, r0
.LBB12_3:
	add r8, r6, r1
	ldbu r8, r8+0
	stb r6+0, r8
	addi r7, r7, -1
	addi r6, r6, 1
	bne r1, r7, .LBB12_3
.LBB12_4:
	sgt r6, r5, r1
	sub r1, r5, r1
	sub r5, r0, r6
	and r5, r1, r5
	jal r0, .LBB12_14
.LBB12_5:
	bge r1, r4, .LBB12_15
.LBB12_6:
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
	blt r5, r6, .LBB12_9
.LBB12_7:
	slt r8, r7, r8
	sub r8, r0, r8
	xori r7, r7, 80
	and r7, r7, r8
	xori r8, r7, 80
	addi r7, r3, 11
	add r8, r7, r8
.LBB12_8:
	add r9, r5, r0
	addi r5, r5, -1
	add r10, r7, r9
	ldbu r10, r10+0
	stb r8+0, r10
	addi r8, r8, -1
	bgtu r9, r6, .LBB12_8
.LBB12_9:
	blt r1, r6, .LBB12_12
.LBB12_10:
	addi r5, r3, 12
	add r6, r0, r0
.LBB12_11:
	add r7, r5, r6
	stb r7+0, r0
	addi r6, r6, 1
	blt r6, r1, .LBB12_11
.LBB12_12:
	ldw r5, r3+4
	ble r5, r0, .LBB12_20
.LBB12_13:
	add r5, r5, r1
.LBB12_14:
	stw r3+4, r5
	jal r0, .LBB12_16
.LBB12_15:
	ldw r5, r3+4
.LBB12_16:
	stw r3+8, r4
	addi r1, r0, 1
	blt r5, r1, .LBB12_21
.LBB12_17:
	addi r4, r3, 11
.LBB12_18:
	add r6, r5, r0
	add r5, r4, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB12_23
.LBB12_19:
	addi r5, r6, -1
	stw r3+4, r5
	bgtu r6, r1, .LBB12_18
	jal r0, .LBB12_22
.LBB12_20:
	stw r3+8, r4
.LBB12_21:
	bne r5, r0, .LBB12_23
.LBB12_22:
	stw r3+0, r0
.LBB12_23:
	jalr r0, r31, 0
.Lfunc_end12:
	.size	dec_rescale, .Lfunc_end12-dec_rescale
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
	jal r0, .LBB13_3
.LBB13_1:
	add r6, r11, r5
	ldbu r6, r6+12
.LBB13_2:
	addi r7, sp, 16
	add r7, r7, r5
	stb r7+0, r6
	addi r5, r5, 1
	beq r4, r5, .LBB13_5
.LBB13_3:
	blt r5, r3, .LBB13_1
.LBB13_4:
	add r6, r0, r0
	jal r0, .LBB13_2
.LBB13_5:
	srli r3, r14, 1
	add r4, r12, r3
	addi r5, r0, 0
	add r7, r0, r0
	add r8, r3, r0
	jal r0, .LBB13_7
.LBB13_6:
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
	ble r6, r0, .LBB13_15
.LBB13_7:
	add r6, r8, r0
	bne r8, r3, .LBB13_6
.LBB13_8:
	beq r14, r0, .LBB13_13
.LBB13_9:
	ldw r8, r11+4
	sgt r9, r8, r5
	sub r9, r0, r9
	and r8, r8, r9
	add r10, r1, r0
	add lr, r14, r0
	add r9, r0, r0
.LBB13_10:
	beq r8, r0, .LBB13_12
.LBB13_11:
	ldbu r13, r10+0
	seq r13, r13, r5
	sub r13, r0, r13
	xori r9, r9, 1
	and r9, r9, r13
	xori r9, r9, 1
	addi lr, lr, -1
	addi r10, r10, 1
	addi r8, r8, -1
	bne lr, r0, .LBB13_10
.LBB13_12:
	sne r8, r9, r5
	jal r0, .LBB13_14
.LBB13_13:
	add r8, r0, r0
.LBB13_14:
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
	bgt r6, r0, .LBB13_7
.LBB13_15:
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.Lfunc_end13:
	.size	dec_pack, .Lfunc_end13-dec_pack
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
	beq r9, r0, .LBB14_4
.LBB14_1:
	addi r3, r3, -1
	addi lr, r0, 1
	add r10, r0, r0
.LBB14_2:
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
	bgtu r11, lr, .LBB14_2
.LBB14_3:
	addi r3, r10, 1
	jal r0, .LBB14_5
.LBB14_4:
	addi r3, r0, 1
.LBB14_5:
	xor r9, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r9, r3
	xor r3, r7, r3
	addi r9, sp, 16
	addi r9, r9, 4
	stw r9+0, r3
	beq r7, r0, .LBB14_11
.LBB14_6:
	addi r7, r8, 12
	addi r8, r0, 9
	add r9, r3, r0
.LBB14_7:
	ldbu r10, r7+0
	sgtu lr, r10, r8
	sub lr, r0, lr
	and lr, r10, lr
	xor r10, r10, lr
	stb r7+0, r10
	addi r9, r9, -1
	addi r7, r7, 1
	bne r9, r0, .LBB14_7
.LBB14_8:
	addi r7, sp, 16
	addi r7, r7, 11
	addi r8, r0, 1
.LBB14_9:
	add r9, r3, r0
	add r3, r7, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB14_12
.LBB14_10:
	addi r3, r9, -1
	addi r10, sp, 16
	addi r10, r10, 4
	stw r10+0, r3
	bgtu r9, r8, .LBB14_9
.LBB14_11:
	stw sp+16, r0
.LBB14_12:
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
	beq r7, r0, .LBB14_16
.LBB14_13:
	addi r4, r5, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB14_14:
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
	bgtu r8, r6, .LBB14_14
.LBB14_15:
	addi r4, r5, 1
	jal r0, .LBB14_17
.LBB14_16:
	addi r4, r0, 1
.LBB14_17:
	xor r5, r4, r3
	slt r4, r4, r3
	sub r4, r0, r4
	and r4, r5, r4
	xor r4, r3, r4
	addi r5, sp, 112
	addi r5, r5, 4
	stw r5+0, r4
	beq r3, r0, .LBB14_23
.LBB14_18:
	addi r1, r1, 12
	addi r3, r0, 9
	add r5, r4, r0
.LBB14_19:
	ldbu r6, r1+0
	sgtu r7, r6, r3
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB14_19
.LBB14_20:
	addi r1, sp, 112
	addi r1, r1, 11
	addi r3, r0, 1
.LBB14_21:
	add r5, r4, r0
	add r4, r1, r4
	ldbu r4, r4+0
	bne r4, r0, .LBB14_24
.LBB14_22:
	addi r4, r5, -1
	addi r6, sp, 112
	addi r6, r6, 4
	stw r6+0, r4
	bgtu r5, r3, .LBB14_21
.LBB14_23:
	stw sp+112, r0
.LBB14_24:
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
	bne r1, r3, .LBB14_31
.LBB14_25:
	addi r3, sp, 16
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 112
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB14_32
.LBB14_26:
	addi r4, r0, 1
	blt r3, r4, .LBB14_30
.LBB14_27:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB14_28:
	addi r5, sp, 16
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 112
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB14_33
.LBB14_29:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB14_28
.LBB14_30:
	add r3, r0, r0
	jal r0, .LBB14_35
.LBB14_31:
	addi r3, r0, 0
	seq r1, r1, r3
	addi r1, r1, -1
	ori  r1, r1, 1
	jal r0, .LBB14_36
.LBB14_32:
	slt r3, r3, r4
	jal r0, .LBB14_34
.LBB14_33:
	sltu r3, r5, r6
.LBB14_34:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB14_35:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
.LBB14_36:
	ldw r14, sp+208
	ldw r13, sp+212
	ldw r12, sp+216
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end14:
	.size	pli_dec_cmp, .Lfunc_end14-pli_dec_cmp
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
	beq r5, r0, .LBB15_4
.LBB15_1:
	addi r3, r3, -1
	addi r7, r0, 1
	add r6, r0, r0
.LBB15_2:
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
	bgtu r8, r7, .LBB15_2
.LBB15_3:
	addi r3, r6, 1
	jal r0, .LBB15_5
.LBB15_4:
	addi r3, r0, 1
.LBB15_5:
	xor r5, r3, r1
	slt r3, r3, r1
	sub r3, r0, r3
	and r3, r5, r3
	xor r3, r1, r3
	stw sp+24, r3
	beq r1, r0, .LBB15_11
.LBB15_6:
	addi r1, r4, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB15_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB15_7
.LBB15_8:
	addi r1, sp, 20
	addi r1, r1, 11
	addi r4, r0, 1
.LBB15_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB15_12
.LBB15_10:
	addi r3, r5, -1
	stw sp+24, r3
	bgtu r5, r4, .LBB15_9
.LBB15_11:
	stw sp+20, r0
.LBB15_12:
	addi r3, sp, 20
	add r4, r0, r0
	jal r31, dec_rescale
	ldw r3, sp+24
	addi r1, r0, 1
	blt r3, r1, .LBB15_15
.LBB15_13:
	addi r4, sp, 20
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB15_14:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB15_14
	jal r0, .LBB15_16
.LBB15_15:
	add r4, r0, r0
.LBB15_16:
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
.Lfunc_end15:
	.size	pli_dec2int, .Lfunc_end15-pli_dec2int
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
	beq r5, r0, .LBB16_3
.LBB16_1:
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
.LBB16_2:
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
	bne r13, r0, .LBB16_2
.LBB16_3:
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
.Lfunc_end16:
	.size	pli_int2dec, .Lfunc_end16-pli_int2dec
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
	beq r3, r0, .LBB17_4
.LBB17_1:
	addi r4, r4, -1
	addi r6, r0, 1
	add r5, r0, r0
.LBB17_2:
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
	bgtu r7, r6, .LBB17_2
.LBB17_3:
	addi r3, r5, 1
	jal r0, .LBB17_5
.LBB17_4:
	addi r3, r0, 1
.LBB17_5:
	xor r4, r3, r13
	slt r3, r3, r13
	sub r3, r0, r3
	and r3, r4, r3
	xor r3, r13, r3
	stw sp+28, r3
	beq r13, r0, .LBB17_11
.LBB17_6:
	addi r1, r1, 12
	addi r4, r0, 9
	add r5, r3, r0
.LBB17_7:
	ldbu r6, r1+0
	sgtu r7, r6, r4
	sub r7, r0, r7
	and r7, r6, r7
	xor r6, r6, r7
	stb r1+0, r6
	addi r5, r5, -1
	addi r1, r1, 1
	bne r5, r0, .LBB17_7
.LBB17_8:
	addi r1, sp, 24
	addi r1, r1, 11
	addi r4, r0, 1
.LBB17_9:
	add r5, r3, r0
	add r3, r1, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB17_12
.LBB17_10:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r4, .LBB17_9
.LBB17_11:
	stw sp+24, r0
.LBB17_12:
	addi r3, sp, 24
	add r4, r11, r0
	jal r31, dec_rescale
	ldw r5, sp+28
	addi r4, r0, 1
	blt r5, r4, .LBB17_15
.LBB17_13:
	addi r1, sp, 24
	addi r6, r1, 11
	addi r7, r0, 10
	add r3, r0, r0
	add r1, r0, r0
.LBB17_14:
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
	bgtu r8, r4, .LBB17_14
	jal r0, .LBB17_16
.LBB17_15:
	add r3, r0, r0
	add r1, r0, r0
.LBB17_16:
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
.Lfunc_end17:
	.size	pli_dec2char, .Lfunc_end17-pli_dec2char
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
.Lfunc_end18:
	.size	pli_put_dec, .Lfunc_end18-pli_put_dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dec2dbl
	.type	.LCPI19_0,@object
.LCPI19_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI19_0, 8
	.type	.LCPI19_1,@object
.LCPI19_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI19_1, 8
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
	beq r5, r0, .LBB19_4
.LBB19_1:
	addi r3, r3, -1
	addi r9, r0, 1
	add r8, r0, r0
.LBB19_2:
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
	bgtu r10, r9, .LBB19_2
.LBB19_3:
	addi r3, r8, 1
	jal r0, .LBB19_5
.LBB19_4:
	addi r3, r0, 1
.LBB19_5:
	xor r5, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r5, r3
	xor r5, r7, r3
	stw sp+28, r5
	beq r7, r0, .LBB19_11
.LBB19_6:
	addi r3, r4, 12
	addi r7, r0, 9
	add r8, r5, r0
.LBB19_7:
	ldbu r9, r3+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r3+0, r9
	addi r8, r8, -1
	addi r3, r3, 1
	bne r8, r0, .LBB19_7
.LBB19_8:
	addi r3, r4, 11
	addi r7, r0, 1
.LBB19_9:
	add r8, r5, r0
	add r5, r3, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB19_12
.LBB19_10:
	addi r5, r8, -1
	stw sp+28, r5
	bgtu r8, r7, .LBB19_9
.LBB19_11:
	stw sp+24, r0
	addi r3, r0, 1
	jal r0, .LBB19_13
.LBB19_12:
	xori r3, r6, 1
	add r5, r8, r0
.LBB19_13:
	lui r8, %hi(.LCPI19_0)
	addi r8, r8, %lo(.LCPI19_0)
	ldw r7, r8+4
	ldw r6, r8+0
	addi r8, r0, 1
	blt r5, r8, .LBB19_16
.LBB19_14:
	addi r4, r4, 11
	lui r9, %hi(.LCPI19_1)
	addi r9, r9, %lo(.LCPI19_1)
	ldw r11, r9+4
	ldw r10, r9+0
.LBB19_15:
	add r9, r5, r0
	addi r5, r5, -1
	fmul.d r6, r6, r10
	add lr, r4, r9
	ldbu lr, lr+0
	fcvt.d.wu r12, lr
	fadd.d r6, r6, r12
	bgtu r9, r8, .LBB19_15
.LBB19_16:
	beq r1, r0, .LBB19_19
.LBB19_17:
	lui r8, %hi(.LCPI19_1)
	addi r8, r8, %lo(.LCPI19_1)
	ldw r5, r8+4
	ldw r4, r8+0
.LBB19_18:
	fdiv.d r6, r6, r4
	addi r1, r1, -1
	bne r1, r0, .LBB19_18
.LBB19_19:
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
.Lfunc_end19:
	.size	pli_dec2dbl, .Lfunc_end19-pli_dec2dbl
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_dbl2dec
	.type	.LCPI20_0,@object
.LCPI20_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI20_0, 8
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
	lui r1, %hi(.LCPI20_0)
	addi r1, r1, %lo(.LCPI20_0)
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
	lui r5, %hi(.L.str)
	addi r5, r5, %lo(.L.str)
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
	blt r1, r4, .LBB20_11
.LBB20_1:
	addi r4, r1, -2
	addi r5, r3, 12
	addi r6, r0, 9
	addi r1, r0, 1
	addi r7, r0, 80
	add r3, r0, r0
.LBB20_2:
	addi r8, sp, 116
	add r8, r8, r4
	ldbu r8, r8+0
	addi r8, r8, -48
	andi r9, r8, 255
	bgtu r9, r6, .LBB20_4
.LBB20_3:
	addi r9, r3, 1
	stw sp+28, r9
	add r3, r5, r3
	stb r3+0, r8
	ldw r3, sp+28
.LBB20_4:
	blt r4, r1, .LBB20_6
.LBB20_5:
	addi r4, r4, -1
	blt r3, r7, .LBB20_2
.LBB20_6:
	blt r3, r1, .LBB20_10
.LBB20_7:
	addi r4, sp, 24
	addi r4, r4, 11
.LBB20_8:
	add r5, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB20_12
.LBB20_9:
	addi r3, r5, -1
	stw sp+28, r3
	bgtu r5, r1, .LBB20_8
	jal r0, .LBB20_11
.LBB20_10:
	bne r3, r0, .LBB20_12
.LBB20_11:
	stw sp+24, r0
.LBB20_12:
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
.Lfunc_end20:
	.size	pli_dbl2dec, .Lfunc_end20-pli_dbl2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_flt2char
	.type	.LCPI21_0,@object
.LCPI21_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI21_0, 8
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
	lui r1, %hi(.LCPI21_0)
	addi r1, r1, %lo(.LCPI21_0)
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
	lui r5, %hi(.L.str.1)
	addi r5, r5, %lo(.L.str.1)
	addi r13, sp, 60
	addi r4, r0, 64
	add r3, r13, r0
	jal r31, snprintf
	addi r4, r0, 101
	add r3, r13, r0
	jal r31, strchr
	add r13, r1, r0
	beq r1, r0, .LBB21_2
.LBB21_1:
	addi r3, r13, 1
	jal r31, atoi
	jal r0, .LBB21_3
.LBB21_2:
	add r1, r0, r0
.LBB21_3:
	xori r3, r19, 17
	addi r4, sp, 60
	bgeu r4, r13, .LBB21_9
.LBB21_4:
	addi r4, r4, 1
	addi r5, r0, 9
	addi r6, r0, 21
	add r7, r0, r0
.LBB21_5:
	ldbu r8, r4+-1
	addi r9, r8, -48
	andi r9, r9, 255
	bgtu r9, r5, .LBB21_7
.LBB21_6:
	addi r9, r7, 1
	addi r10, sp, 28
	add r7, r10, r7
	stb r7+0, r8
	add r7, r9, r0
.LBB21_7:
	bgeu r4, r13, .LBB21_9
.LBB21_8:
	addi r4, r4, 1
	blt r7, r6, .LBB21_5
.LBB21_9:
	addi r4, sp, 28
	add r4, r4, r3
	ldb r4, r4+0
	addi r5, r0, 53
	blt r4, r5, .LBB21_18
.LBB21_10:
	addi r5, r0, 57
	addi r6, r0, 48
	add r4, r3, r0
.LBB21_11:
	addi r7, sp, 28
	add r7, r7, r4
	ldbu r8, r7+-1
	bne r8, r5, .LBB21_17
.LBB21_12:
	stb r7+-1, r6
	addi r4, r4, -1
	bgt r4, r0, .LBB21_11
.LBB21_13:
	addi r4, r0, 2
	blt r12, r4, .LBB21_16
.LBB21_14:
	add r4, r3, r0
.LBB21_15:
	addi r5, sp, 28
	add r5, r5, r4
	ldbu r6, r5+-2
	stb r5+-1, r6
	addi r4, r4, -1
	bgt r4, r18, .LBB21_15
.LBB21_16:
	addi r4, r0, 49
	stb sp+28, r4
	addi r1, r1, 1
	jal r0, .LBB21_18
.LBB21_17:
	addi r5, r8, 1
	addi r6, sp, 28
	add r4, r6, r4
	stb r4+-1, r5
.LBB21_18:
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
	blt r12, r1, .LBB21_21
.LBB21_19:
	addi r1, r0, 46
	stb r11+2, r1
	addi r1, r3, 2
	addi r5, r11, 3
	addi r3, r3, -1
	addi r6, sp, 28
	addi r6, r6, 1
.LBB21_20:
	ldbu r7, r6+0
	stb r5+0, r7
	addi r5, r5, 1
	addi r3, r3, -1
	addi r6, r6, 1
	bne r3, r0, .LBB21_20
.LBB21_21:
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
	bltu r3, r4, .LBB21_23
.LBB21_22:
	lui r4, 335544
	addi r4, r4, 1311
	mulhu r4, r3, r4
	srli r4, r4, 5
	addi r4, r4, 48
	addi r1, r1, 3
	add r5, r11, r5
	stb r5+0, r4
	jal r0, .LBB21_24
.LBB21_23:
	add r1, r5, r0
.LBB21_24:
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
.Lfunc_end21:
	.size	pli_flt2char, .Lfunc_end21-pli_flt2char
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
.Lfunc_end22:
	.size	pli_put_flt, .Lfunc_end22-pli_put_flt
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_math
	.type	.LCPI23_0,@object
.LCPI23_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI23_0, 8
	.type	.LCPI23_1,@object
.LCPI23_1:
	.quad	0x4066800000000000              # double 180
	.size	.LCPI23_1, 8
	.type	.LCPI23_2,@object
.LCPI23_2:
	.quad	0x400921fb54442d18              # double 3.1415926535897931
	.size	.LCPI23_2, 8
	.type	.LCPI23_3,@object
.LCPI23_3:
	.quad	0x3ff0000000000000              # double 1
	.size	.LCPI23_3, 8
	.type	.LCPI23_4,@object
.LCPI23_4:
	.quad	0x3fe0000000000000              # double 0.5
	.size	.LCPI23_4, 8
	.type	.LCPI23_5,@object
.LCPI23_5:
	.quad	0x4000000000000000              # double 2
	.size	.LCPI23_5, 8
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
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	lui r1, %hi(.LCPI23_0)
	addi r1, r1, %lo(.LCPI23_0)
	ldw r7, r1+4
	ldw r6, r1+0
	addi r1, r0, 30
	bgtu r3, r1, .LBB23_49
.LBB23_1:
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI23_0)
	addi r3, r3, %lo(.LJTI23_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB23_2:
	flt.d r1, r12, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_57
.LBB23_3:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sqrt
.LBB23_4:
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
	lui r5, %hi(.L.str.13)
	addi r5, r5, %lo(.L.str.13)
	addi r11, sp, 28
	addi r4, r0, 64
	add r3, r11, r0
	add r7, r12, r0
	add r8, r13, r0
	jal r31, snprintf
	add r3, r11, r0
	add r4, r0, r0
	jal r31, strtod
	add r6, r1, r0
	add r7, r2, r0
	jal r0, .LBB23_49
.LBB23_5:
	lui r1, %hi(.LCPI23_2)
	addi r1, r1, %lo(.LCPI23_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI23_1)
	addi r1, r1, %lo(.LCPI23_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB23_30
.LBB23_6:
	fabs.d r8, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r7, r1+4
	ldw r6, r1+0
	fle.d r1, r6, r8
	xori r1, r1, 1
	beq r1, r0, .LBB23_56
.LBB23_7:
	fadd.d r4, r12, r6
	fsub.d r6, r6, r12
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI23_4)
	addi r1, r1, %lo(.LCPI23_4)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r6, r4, r6
	jal r0, .LBB23_49
.LBB23_8:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sinh
.LBB23_9:
	fle.d r1, r12, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_58
.LBB23_10:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, log10
.LBB23_11:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, cosh
.LBB23_12:
	fabs.d r6, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_59
.LBB23_13:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, acos
.LBB23_14:
	fle.d r1, r12, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_60
.LBB23_15:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, log
.LBB23_16:
	lui r1, %hi(.LCPI23_2)
	addi r1, r1, %lo(.LCPI23_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI23_1)
	addi r1, r1, %lo(.LCPI23_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
	jal r0, .LBB23_27
.LBB23_17:
	fle.d r1, r12, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_61
.LBB23_18:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, log
	add r12, r1, r0
	add r13, r2, r0
	lui r1, %hi(.LCPI23_5)
	addi r1, r1, %lo(.LCPI23_5)
	ldw r4, r1+4
	ldw r3, r1+0
	jal r31, log
	add r4, r1, r0
	add r5, r2, r0
	fdiv.d r6, r12, r4
	jal r0, .LBB23_49
.LBB23_19:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB23_22
.LBB23_20:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, exp
.LBB23_21:
	lui r1, %hi(.LCPI23_2)
	addi r1, r1, %lo(.LCPI23_2)
	ldw r5, r1+4
	ldw r4, r1+0
	fmul.d r4, r12, r4
	lui r1, %hi(.LCPI23_1)
	addi r1, r1, %lo(.LCPI23_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r4, r4, r6
	add r3, r4, r0
	add r4, r5, r0
.LBB23_22:
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, tan
.LBB23_23:
	feq.d r1, r12, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_25
.LBB23_24:
	feq.d r1, r14, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_54
.LBB23_25:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
	jal r0, .LBB23_32
.LBB23_26:
	add r3, r12, r0
	add r4, r13, r0
.LBB23_27:
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, sin
.LBB23_28:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, tanh
.LBB23_29:
	add r3, r12, r0
	add r4, r13, r0
.LBB23_30:
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, cos
.LBB23_31:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
.LBB23_32:
	add r4, r1, r0
	add r5, r2, r0
	lui r1, %hi(.LCPI23_1)
	addi r1, r1, %lo(.LCPI23_1)
	ldw r7, r1+4
	ldw r6, r1+0
	fmul.d r4, r4, r6
	lui r1, %hi(.LCPI23_2)
	addi r1, r1, %lo(.LCPI23_2)
	ldw r7, r1+4
	ldw r6, r1+0
	fdiv.d r6, r4, r6
	jal r0, .LBB23_49
.LBB23_33:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, atan
.LBB23_34:
	fabs.d r6, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_62
.LBB23_35:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, asin
.LBB23_36:
	flt.d r1, r12, r14
	jal r0, .LBB23_48
.LBB23_37:
	flt.d r1, r12, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_63
.LBB23_38:
	feq.d r1, r12, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_40
.LBB23_39:
	fle.d r1, r14, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_53
.LBB23_40:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, pow
.LBB23_41:
	feq.d r1, r12, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_43
.LBB23_42:
	feq.d r1, r14, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_55
.LBB23_43:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, atan2
.LBB23_44:
	flt.d r1, r12, r6
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r6, r12, r1
	jal r0, .LBB23_49
.LBB23_45:
	feq.d r1, r14, r6
	xori r1, r1, 1
	beq r1, r0, .LBB23_64
.LBB23_46:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r6, r12, r4
	jal r0, .LBB23_49
.LBB23_47:
	flt.d r1, r14, r12
.LBB23_48:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r7, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r6, r14, r1
.LBB23_49:
	add r1, r6, r0
	add r2, r7, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jalr r0, r31, 0
.LBB23_50:
	flt.d r1, r12, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_52
.LBB23_51:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, ceil
.LBB23_52:
	add r3, r12, r0
	add r4, r13, r0
	ldw r15, sp+92
	ldw r14, sp+96
	ldw r13, sp+100
	ldw r12, sp+104
	ldw r11, sp+108
	ldw lr, sp+0
	addi sp, sp, 112
	jal r0, floor
.LBB23_53:
	lui r3, %hi(.L.str.12)
	addi r3, r3, %lo(.L.str.12)
	jal r31, raise_error
.LBB23_54:
	lui r3, %hi(.L.str.10)
	addi r3, r3, %lo(.L.str.10)
	jal r31, raise_error
.LBB23_55:
	lui r3, %hi(.L.str.9)
	addi r3, r3, %lo(.L.str.9)
	jal r31, raise_error
.LBB23_56:
	lui r3, %hi(.L.str.8)
	addi r3, r3, %lo(.L.str.8)
	jal r31, raise_error
.LBB23_57:
	lui r3, %hi(.L.str.2)
	addi r3, r3, %lo(.L.str.2)
	jal r31, raise_error
.LBB23_58:
	lui r3, %hi(.L.str.5)
	addi r3, r3, %lo(.L.str.5)
	jal r31, raise_error
.LBB23_59:
	lui r3, %hi(.L.str.7)
	addi r3, r3, %lo(.L.str.7)
	jal r31, raise_error
.LBB23_60:
	lui r3, %hi(.L.str.3)
	addi r3, r3, %lo(.L.str.3)
	jal r31, raise_error
.LBB23_61:
	lui r3, %hi(.L.str.4)
	addi r3, r3, %lo(.L.str.4)
	jal r31, raise_error
.LBB23_62:
	lui r3, %hi(.L.str.6)
	addi r3, r3, %lo(.L.str.6)
	jal r31, raise_error
.LBB23_63:
	lui r3, %hi(.L.str.11)
	addi r3, r3, %lo(.L.str.11)
	jal r31, raise_error
.LBB23_64:
	lui r3, %hi(.L.str.14)
	addi r3, r3, %lo(.L.str.14)
	jal r31, raise_error
.Lfunc_end23:
	.size	pli_math, .Lfunc_end23-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI23_0,@object
.LJTI23_0:
	.word	.LBB23_2
	.word	.LBB23_20
	.word	.LBB23_14
	.word	.LBB23_17
	.word	.LBB23_9
	.word	.LBB23_26
	.word	.LBB23_29
	.word	.LBB23_19
	.word	.LBB23_34
	.word	.LBB23_12
	.word	.LBB23_33
	.word	.LBB23_8
	.word	.LBB23_11
	.word	.LBB23_28
	.word	.LBB23_6
	.word	.LBB23_16
	.word	.LBB23_5
	.word	.LBB23_21
	.word	.LBB23_31
	.word	.LBB23_41
	.word	.LBB23_23
	.word	.LBB23_37
	.word	.LBB23_38
	.word	.LBB23_44
	.word	.LBB23_51
	.word	.LBB23_52
	.word	.LBB23_50
	.word	.LBB23_4
	.word	.LBB23_45
	.word	.LBB23_47
	.word	.LBB23_36
	.size	.LJTI23_0, 124
                                        # -- End function
	.text
	.p2align	2                               # -- Begin function raise_error
	.type	raise_error,@function
raise_error:                            # @raise_error
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r11, r4, r0
	add r12, r3, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	add r5, r12, r0
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end24:
	.size	raise_error, .Lfunc_end24-raise_error
                                        # -- End function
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
	beq r1, r0, .LBB25_2
.LBB25_1:
	ldw r6, sp+24
	ldw r5, sp+20
	add r3, r12, r0
	add r4, r11, r0
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jal r0, pli_dbl2dec
.LBB25_2:
	addi r5, sp, 28
	add r3, r12, r0
	add r4, r11, r0
	jal r31, dec_pack
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end25:
	.size	pli_char2dec, .Lfunc_end25-pli_char2dec
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function char_num
	.type	.LCPI26_0,@object
.LCPI26_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI26_0, 8
	.type	.LCPI26_1,@object
.LCPI26_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI26_1, 8
	.text
	.p2align	2
	.type	char_num,@function
char_num:                               # @char_num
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
	stw sp+108, r19
	stw sp+104, r20
	stw sp+100, r21
	stw r7+0, r0
	stw r5+4, r0
	stw r5+8, r0
	stw r5+0, r0
	addi lr, r0, 1
	blt r4, lr, .LBB26_4
.LBB26_1:
	addi r1, r0, 32
	add r11, r0, r0
.LBB26_2:
	add r9, r3, r11
	ldbu r9, r9+0
	bne r9, r1, .LBB26_5
.LBB26_3:
	addi r11, r11, 1
	bne r4, r11, .LBB26_2
	jal r0, .LBB26_6
.LBB26_4:
	add r11, r0, r0
.LBB26_5:
	bne r11, r4, .LBB26_7
.LBB26_6:
	stw r6+4, r0
	stw r6+0, r0
	jal r0, .LBB26_60
.LBB26_7:
	add r1, r3, r11
	ldbu r1, r1+0
	addi r10, r0, 45
	beq r1, r10, .LBB26_9
.LBB26_8:
	addi r9, r0, 43
	bne r1, r9, .LBB26_10
.LBB26_9:
	seq r1, r1, r10
	addi r11, r11, 1
	blt r11, r4, .LBB26_11
	jal r0, .LBB26_61
.LBB26_10:
	add r1, r0, r0
	bge r11, r4, .LBB26_61
.LBB26_11:
	addi r9, r0, 9
	addi r13, r0, 48
	addi r14, r0, 79
	addi r15, r0, 46
	add r16, r0, r0
	add r12, r0, r0
	add r18, r0, r0
	add r17, r0, r0
	jal r0, .LBB26_15
.LBB26_12:
	addi r16, r16, 1
	stw r5+8, r16
	add r17, lr, r0
	add r18, lr, r0
.LBB26_13:
	add r12, r19, r0
.LBB26_14:
	addi r11, r11, 1
	beq r4, r11, .LBB26_26
.LBB26_15:
	add r19, r3, r11
	ldbu r19, r19+0
	addi r20, r19, -48
	andi r21, r20, 255
	bgtu r21, r9, .LBB26_19
.LBB26_16:
	beq r12, r0, .LBB26_21
.LBB26_17:
	ble r12, r14, .LBB26_24
.LBB26_18:
	add r19, r12, r0
	bne r18, r0, .LBB26_12
	jal r0, .LBB26_25
.LBB26_19:
	bne r18, r0, .LBB26_27
.LBB26_20:
	andi r19, r19, 255
	add r18, lr, r0
	beq r19, r15, .LBB26_14
	jal r0, .LBB26_27
.LBB26_21:
	bne r18, r0, .LBB26_24
.LBB26_22:
	andi r17, r19, 255
	bne r17, r13, .LBB26_24
.LBB26_23:
	add r17, lr, r0
	add r18, r0, r0
	add r12, r0, r0
	jal r0, .LBB26_14
.LBB26_24:
	addi r19, r12, 1
	addi r17, sp, 20
	add r12, r17, r12
	stb r12+0, r20
	bne r18, r0, .LBB26_12
.LBB26_25:
	add r17, lr, r0
	add r18, r0, r0
	jal r0, .LBB26_13
.LBB26_26:
	add r11, r4, r0
	add lr, r0, r0
.LBB26_27:
	beq r17, r0, .LBB26_61
.LBB26_28:
	addi r13, r0, 1
	blt r12, r13, .LBB26_34
.LBB26_29:
	addi r14, sp, 20
	addi r14, r14, -1
	add r15, r0, r0
.LBB26_30:
	add r16, r14, r12
	ldbu r16, r16+0
	add r17, r5, r15
	stb r17+12, r16
	addi r15, r15, 1
	addi r14, r14, -1
	bne r12, r15, .LBB26_30
.LBB26_31:
	stw r5+4, r12
	stw r5+0, r1
	addi r14, r5, 11
	addi r15, r0, 1
.LBB26_32:
	add r16, r12, r0
	add r12, r14, r12
	ldbu r12, r12+0
	bne r12, r0, .LBB26_35
.LBB26_33:
	addi r12, r16, -1
	stw r5+4, r12
	bgtu r16, r15, .LBB26_32
	jal r0, .LBB26_36
.LBB26_34:
	stw r5+4, r12
	stw r5+0, r1
	beq r12, r0, .LBB26_36
.LBB26_35:
	bne lr, r0, .LBB26_37
	jal r0, .LBB26_55
.LBB26_36:
	stw r5+0, r0
	beq lr, r0, .LBB26_55
.LBB26_37:
	add lr, r3, r11
	ldbu lr, lr+0
	ori  lr, lr, 32
	addi r12, r0, 101
	bne lr, r12, .LBB26_55
.LBB26_38:
	addi lr, r11, 1
	bge lr, r4, .LBB26_42
.LBB26_39:
	add r12, r3, lr
	ldbu r12, r12+0
	beq r12, r10, .LBB26_41
.LBB26_40:
	addi r14, r0, 43
	bne r12, r14, .LBB26_42
.LBB26_41:
	seq r10, r12, r10
	sub r10, r0, r10
	ori  r13, r10, 1
	addi lr, r11, 2
.LBB26_42:
	bge lr, r4, .LBB26_61
.LBB26_43:
	add r10, r3, lr
	ldbu r10, r10+0
	addi r10, r10, -48
	andi r10, r10, 255
	bgtu r10, r9, .LBB26_61
.LBB26_44:
	addi r11, lr, 1
	bne r11, r4, .LBB26_46
.LBB26_45:
	mul r9, r13, r10
	add r11, r4, r0
	jal r0, .LBB26_51
.LBB26_46:
	addi lr, r0, 10
.LBB26_47:
	add r12, r3, r11
	ldbu r12, r12+0
	addi r12, r12, -48
	andi r12, r12, 255
	bgtu r12, r9, .LBB26_50
.LBB26_48:
	mul r10, r10, lr
	add r10, r10, r12
	addi r11, r11, 1
	bne r4, r11, .LBB26_47
.LBB26_49:
	add r11, r4, r0
.LBB26_50:
	mul r9, r10, r13
.LBB26_51:
	addi r10, r0, 1
	stw r7+0, r10
	ldw lr, r5+4
	lui r7, %hi(.LCPI26_0)
	addi r7, r7, %lo(.LCPI26_0)
	ldw r17, r7+4
	ldw r16, r7+0
	lui r7, %hi(.LCPI26_1)
	addi r7, r7, %lo(.LCPI26_1)
	add r15, r6, r0
	add r13, r3, r0
	add r12, r4, r0
	add r14, r8, r0
	blt lr, r10, .LBB26_54
.LBB26_52:
	addi r3, r5, 11
	ldw r19, r7+4
	ldw r18, r7+0
.LBB26_53:
	add r4, lr, r0
	addi lr, lr, -1
	fmul.d r16, r16, r18
	add r6, r3, r4
	ldbu r6, r6+0
	fcvt.d.wu r20, r6
	fadd.d r16, r16, r20
	bgtu r4, r10, .LBB26_53
.LBB26_54:
	addi r3, r0, 0
	seq r1, r1, r3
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
	add r8, r14, r0
	add r4, r12, r0
	add r3, r13, r0
.LBB26_55:
	bge r11, r4, .LBB26_59
.LBB26_56:
	addi r1, r0, 32
.LBB26_57:
	add r5, r3, r11
	ldbu r5, r5+0
	bne r5, r1, .LBB26_59
.LBB26_58:
	addi r11, r11, 1
	bne r4, r11, .LBB26_57
	jal r0, .LBB26_60
.LBB26_59:
	bne r11, r4, .LBB26_61
.LBB26_60:
	ldw r21, sp+100
	ldw r20, sp+104
	ldw r19, sp+108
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
	jalr r0, r31, 0
.LBB26_61:
	add r11, r8, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.25)
	addi r5, r5, %lo(.L.str.25)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end26:
	.size	char_num, .Lfunc_end26-char_num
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
	beq r1, r0, .LBB27_2
.LBB27_1:
	ldw r5, sp+32
	ldw r4, sp+28
	fcvt.w.d r1, r4
	jal r0, .LBB27_7
.LBB27_2:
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
	blt r3, r1, .LBB27_5
.LBB27_3:
	addi r4, sp, 128
	addi r5, r4, 11
	addi r6, r0, 10
	add r4, r0, r0
.LBB27_4:
	add r7, r3, r0
	addi r3, r3, -1
	mul r4, r4, r6
	add r8, r5, r7
	ldbu r8, r8+0
	add r4, r4, r8
	bgtu r7, r1, .LBB27_4
	jal r0, .LBB27_6
.LBB27_5:
	add r4, r0, r0
.LBB27_6:
	ldw r1, sp+128
	addi r3, r0, 0
	seq r1, r1, r3
	sub r3, r0, r4
	xor r4, r4, r3
	sub r1, r0, r1
	and r1, r4, r1
	xor r1, r3, r1
.LBB27_7:
	ldw r11, sp+220
	ldw lr, sp+0
	addi sp, sp, 224
	jalr r0, r31, 0
.Lfunc_end27:
	.size	pli_char2int, .Lfunc_end27-pli_char2int
                                        # -- End function
	.section	.rodata.cst8,"aM",@progbits,8
	.p2align	2, 0x0                          # -- Begin function pli_char2dbl
	.type	.LCPI28_0,@object
.LCPI28_0:
	.quad	0x0000000000000000              # double 0
	.size	.LCPI28_0, 8
	.type	.LCPI28_1,@object
.LCPI28_1:
	.quad	0x4024000000000000              # double 10
	.size	.LCPI28_1, 8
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
	beq r1, r0, .LBB28_2
.LBB28_1:
	ldw r7, sp+28
	ldw r6, sp+24
	jal r0, .LBB28_9
.LBB28_2:
	ldw r3, sp+36
	lui r1, %hi(.LCPI28_0)
	addi r1, r1, %lo(.LCPI28_0)
	ldw r5, r1+4
	ldw r4, r1+0
	addi r1, r0, 1
	blt r3, r1, .LBB28_5
.LBB28_3:
	addi r6, sp, 32
	addi r6, r6, 11
	lui r7, %hi(.LCPI28_1)
	addi r7, r7, %lo(.LCPI28_1)
	ldw r9, r7+4
	ldw r8, r7+0
.LBB28_4:
	add r7, r3, r0
	addi r3, r3, -1
	fmul.d r4, r4, r8
	add r10, r6, r7
	ldbu r10, r10+0
	fcvt.d.wu r10, r10
	fadd.d r4, r4, r10
	bgtu r7, r1, .LBB28_4
.LBB28_5:
	ldw r3, sp+40
	blt r3, r1, .LBB28_8
.LBB28_6:
	lui r1, %hi(.LCPI28_1)
	addi r1, r1, %lo(.LCPI28_1)
	ldw r7, r1+4
	ldw r6, r1+0
.LBB28_7:
	fdiv.d r4, r4, r6
	addi r3, r3, -1
	bne r3, r0, .LBB28_7
.LBB28_8:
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
.LBB28_9:
	add r1, r6, r0
	add r2, r7, r0
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end28:
	.size	pli_char2dbl, .Lfunc_end28-pli_char2dbl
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
	blt r1, r9, .LBB29_12
.LBB29_1:
	addi r10, r0, -1
	addi lr, r0, 0
	addi r11, r0, -129
	addi r12, r0, 128
	add r13, r0, r0
	jal r0, .LBB29_4
.LBB29_2:
	or  r15, r16, r15
.LBB29_3:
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
	beq r1, r13, .LBB29_12
.LBB29_4:
	srli r14, r13, 3
	bge r13, r6, .LBB29_7
.LBB29_5:
	xor r15, r13, r10
	add r16, r5, r14
	ldbu r16, r16+0
	andi r15, r15, 7
	srl r15, r16, r15
	andi r15, r15, 1
	bge r13, r8, .LBB29_8
.LBB29_6:
	xor r16, r13, r10
	add r17, r7, r14
	ldbu r17, r17+0
	andi r16, r16, 7
	srl r16, r17, r16
	andi r16, r16, 1
	bne r3, r9, .LBB29_9
	jal r0, .LBB29_2
.LBB29_7:
	add r15, r0, r0
	blt r13, r8, .LBB29_6
.LBB29_8:
	add r16, r0, r0
	beq r3, r9, .LBB29_2
.LBB29_9:
	bne r3, r0, .LBB29_11
.LBB29_10:
	and r15, r16, r15
	jal r0, .LBB29_3
.LBB29_11:
	xor r15, r16, r15
	jal r0, .LBB29_3
.LBB29_12:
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
.Lfunc_end29:
	.size	pli_bitop, .Lfunc_end29-pli_bitop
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
	blt r5, r1, .LBB30_3
.LBB30_1:
	addi r1, r0, 128
	addi r6, r0, 0
	addi r7, r0, -129
	add r8, r0, r0
.LBB30_2:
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
	bne r5, r8, .LBB30_2
.LBB30_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end30:
	.size	pli_bitnot, .Lfunc_end30-pli_bitnot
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
	blt r16, r4, .LBB31_3
.LBB31_1:
	addi r5, r0, -129
	add r6, r0, r0
.LBB31_2:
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
	bne r16, r6, .LBB31_2
.LBB31_3:
	blt r13, r4, .LBB31_6
.LBB31_4:
	addi r4, r0, -129
	add r5, r0, r0
.LBB31_5:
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
	bne r13, r5, .LBB31_5
.LBB31_6:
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
.Lfunc_end31:
	.size	pli_bitcat, .Lfunc_end31-pli_bitcat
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
	blt r1, r7, .LBB32_9
.LBB32_1:
	addi r7, r0, -1
	add r8, r0, r0
	jal r0, .LBB32_4
.LBB32_2:
	add lr, r5, lr
	ldbu lr, lr+0
	andi r10, r10, 7
	srl r10, lr, r10
	andi r10, r10, 1
	bne r9, r10, .LBB32_8
.LBB32_3:
	addi r8, r8, 1
	beq r1, r8, .LBB32_9
.LBB32_4:
	xor r10, r8, r7
	srli lr, r8, 3
	bge r8, r4, .LBB32_6
.LBB32_5:
	add r9, r3, lr
	ldbu r9, r9+0
	andi r11, r10, 7
	srl r9, r9, r11
	andi r9, r9, 1
	blt r8, r6, .LBB32_2
	jal r0, .LBB32_7
.LBB32_6:
	add r9, r0, r0
	blt r8, r6, .LBB32_2
.LBB32_7:
	add r10, r0, r0
	beq r9, r10, .LBB32_3
.LBB32_8:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
	jal r0, .LBB32_10
.LBB32_9:
	add r1, r0, r0
.LBB32_10:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end32:
	.size	pli_bitcmp, .Lfunc_end32-pli_bitcmp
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
	bge r6, r1, .LBB33_2
.LBB33_1:
	bge r11, r15, .LBB33_3
	jal r0, .LBB33_5
.LBB33_2:
	srli r1, r11, 3
	addi r3, r1, 1
	jal r31, malloc
	add r3, r1, r0
.LBB33_3:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
.LBB33_4:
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
	bne r11, r6, .LBB33_4
.LBB33_5:
	blt r12, r15, .LBB33_11
.LBB33_6:
	addi r1, r0, 128
	addi r4, r0, 0
	addi r5, r0, -129
	add r6, r0, r0
	jal r0, .LBB33_9
.LBB33_7:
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
.LBB33_8:
	stb r7+0, r8
	addi r6, r6, 1
	beq r12, r6, .LBB33_11
.LBB33_9:
	srli r7, r6, 3
	blt r6, r11, .LBB33_7
.LBB33_10:
	andi r8, r6, 7
	add r7, r13, r7
	ldbu r9, r7+0
	sra r8, r5, r8
	and r8, r9, r8
	jal r0, .LBB33_8
.LBB33_11:
	addi r1, sp, 28
	beq r3, r1, .LBB33_13
.LBB33_12:
	jal r31, free
.LBB33_13:
	ldw r15, sp+540
	ldw r14, sp+544
	ldw r13, sp+548
	ldw r12, sp+552
	ldw r11, sp+556
	ldw lr, sp+0
	addi sp, sp, 560
	jalr r0, r31, 0
.Lfunc_end33:
	.size	pli_bitmove, .Lfunc_end33-pli_bitmove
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
	blt r6, r1, .LBB34_3
.LBB34_1:
	addi r1, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
	add r9, r0, r0
.LBB34_2:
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
	bne r6, r9, .LBB34_2
.LBB34_3:
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end34:
	.size	pli_bitsub, .Lfunc_end34-pli_bitsub
                                        # -- End function
	.globl	pli_bit2int                     # -- Begin function pli_bit2int
	.p2align	2
	.type	pli_bit2int,@function
pli_bit2int:                            # @pli_bit2int
# %bb.0:
	addi r1, r0, 1
	blt r4, r1, .LBB35_3
.LBB35_1:
	addi r5, r0, -1
	add r6, r0, r0
	add r1, r0, r0
.LBB35_2:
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
	bne r4, r6, .LBB35_2
	jal r0, .LBB35_4
.LBB35_3:
	add r1, r0, r0
.LBB35_4:
	jalr r0, r31, 0
.Lfunc_end35:
	.size	pli_bit2int, .Lfunc_end35-pli_bit2int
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
	blt r5, r1, .LBB36_3
.LBB36_1:
	srai r6, r4, 31
	xor r4, r4, r6
	sub r4, r4, r6
	addi r5, r5, 1
	addi r6, r0, 0
	addi r7, r0, -129
	addi r8, r0, 128
.LBB36_2:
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
	bgtu r5, r1, .LBB36_2
.LBB36_3:
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end36:
	.size	pli_int2bit, .Lfunc_end36-pli_int2bit
                                        # -- End function
	.globl	pli_bit2char                    # -- Begin function pli_bit2char
	.p2align	2
	.type	pli_bit2char,@function
pli_bit2char:                           # @pli_bit2char
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB37_3
.LBB37_1:
	addi r1, r0, 0
	add r6, r0, r0
.LBB37_2:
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
	bne r5, r6, .LBB37_2
.LBB37_3:
	jalr r0, r31, 0
.Lfunc_end37:
	.size	pli_bit2char, .Lfunc_end37-pli_bit2char
                                        # -- End function
	.globl	pli_char2bit                    # -- Begin function pli_char2bit
	.p2align	2
	.type	pli_char2bit,@function
pli_char2bit:                           # @pli_char2bit
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	stw sp+16, r14
	addi r1, r0, 1
	blt r5, r1, .LBB38_4
.LBB38_1:
	addi r1, r0, 48
	addi r7, r0, 49
	addi r8, r0, -129
	addi r9, r0, 128
	add r10, r0, r0
.LBB38_2:
	add lr, r4, r10
	ldbu lr, lr+0
	andi r11, lr, 254
	bne r11, r1, .LBB38_5
.LBB38_3:
	seq lr, lr, r7
	srli r11, r10, 3
	add r11, r3, r11
	ldbu r12, r11+0
	andi r13, r10, 7
	sra r14, r8, r13
	and r14, r12, r14
	srl r13, r9, r13
	or  r12, r12, r13
	xor r12, r12, r14
	sub lr, r0, lr
	and lr, r12, lr
	xor lr, r14, lr
	stb r11+0, lr
	addi r10, r10, 1
	bne r5, r10, .LBB38_2
.LBB38_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB38_5:
	add r11, r6, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.15)
	addi r5, r5, %lo(.L.str.15)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end38:
	.size	pli_char2bit, .Lfunc_end38-pli_char2bit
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
	blt r12, r3, .LBB39_3
.LBB39_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB39_2:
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
	bne r12, r7, .LBB39_2
.LBB39_3:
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
.Lfunc_end39:
	.size	pli_put_bits, .Lfunc_end39-pli_put_bits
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
	blt r6, r7, .LBB40_9
.LBB40_1:
	bgt r6, r4, .LBB40_9
.LBB40_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB40_3:
	add r1, r0, r0
.LBB40_4:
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
	bne r9, r0, .LBB40_6
.LBB40_5:
	addi r1, r1, 1
	bne r6, r1, .LBB40_4
	jal r0, .LBB40_8
.LBB40_6:
	beq r6, r1, .LBB40_8
.LBB40_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB40_3
	jal r0, .LBB40_9
.LBB40_8:
	addi r1, r7, 1
.LBB40_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end40:
	.size	pli_bitindex, .Lfunc_end40-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB41_4
.LBB41_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB41_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB41_5
.LBB41_3:
	addi r6, r6, 1
	bne r4, r6, .LBB41_2
.LBB41_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB41_5:
	jalr r0, r31, 0
.Lfunc_end41:
	.size	pli_every, .Lfunc_end41-pli_every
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
	blt r1, r9, .LBB42_8
.LBB42_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB42_4
.LBB42_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB42_3:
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
	beq r1, r12, .LBB42_8
.LBB42_4:
	srli r13, r12, 3
	bge r12, r5, .LBB42_6
.LBB42_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB42_2
	jal r0, .LBB42_7
.LBB42_6:
	add r14, r0, r0
	blt r12, r7, .LBB42_2
.LBB42_7:
	andi r15, r12, 7
	jal r0, .LBB42_3
.LBB42_8:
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
.Lfunc_end42:
	.size	pli_bool, .Lfunc_end42-pli_bool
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
	blt r14, r1, .LBB43_2
.LBB43_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB43_2:
	bge r13, r11, .LBB43_4
.LBB43_3:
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
.LBB43_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end43:
	.size	pli_cmove, .Lfunc_end43-pli_cmove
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
	blt r1, r4, .LBB44_2
.LBB44_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB44_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end44:
	.size	pli_vmove, .Lfunc_end44-pli_vmove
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
	blt r5, r15, .LBB45_2
.LBB45_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB45_2:
	blt r11, r15, .LBB45_4
.LBB45_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB45_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end45:
	.size	pli_cat, .Lfunc_end45-pli_cat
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
	blt r1, r7, .LBB46_8
.LBB46_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB46_2:
	add r9, r7, r0
	bge r8, r4, .LBB46_5
.LBB46_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB46_6
.LBB46_4:
	beq r9, r10, .LBB46_7
	jal r0, .LBB46_9
.LBB46_5:
	add r10, r7, r0
	bge r8, r6, .LBB46_4
.LBB46_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB46_9
.LBB46_7:
	addi r8, r8, 1
	bne r1, r8, .LBB46_2
.LBB46_8:
	add r1, r0, r0
	jal r0, .LBB46_10
.LBB46_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB46_10:
	jalr r0, r31, 0
.Lfunc_end46:
	.size	pli_ccmp, .Lfunc_end46-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB47_9
.LBB47_1:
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
	blt r4, r3, .LBB47_8
.LBB47_2:
	add r11, r6, r0
	blt r6, r3, .LBB47_8
.LBB47_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB47_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB47_7
.LBB47_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB47_4
.LBB47_6:
	add r1, r0, r0
	jal r0, .LBB47_8
.LBB47_7:
	addi r1, r15, 1
.LBB47_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB47_9:
	jalr r0, r31, 0
.Lfunc_end47:
	.size	pli_index, .Lfunc_end47-pli_index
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
	bge r4, r13, .LBB48_3
.LBB48_1:
	add r1, r0, r0
.LBB48_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB48_3:
	blt r11, r1, .LBB48_1
.LBB48_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB48_2
.LBB48_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB48_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB48_8
.LBB48_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB48_6
	jal r0, .LBB48_1
.LBB48_8:
	add r1, r13, r16
	jal r0, .LBB48_2
.Lfunc_end48:
	.size	pli_index_from, .Lfunc_end48-pli_index_from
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
	bgt r12, r4, .LBB49_4
.LBB49_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB49_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB49_5
.LBB49_3:
	addi r12, r12, 1
	bne r16, r12, .LBB49_2
.LBB49_4:
	add r12, r0, r0
.LBB49_5:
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
.Lfunc_end49:
	.size	pli_verify, .Lfunc_end49-pli_verify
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
	blt r4, r1, .LBB50_5
.LBB50_1:
	add r11, r6, r0
	blt r6, r1, .LBB50_5
.LBB50_2:
	add r14, r4, r0
	bgt r11, r4, .LBB50_5
.LBB50_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB50_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB50_4
.LBB50_5:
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
.Lfunc_end50:
	.size	pli_tally, .Lfunc_end50-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB51_10
.LBB51_1:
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
	jal r0, .LBB51_3
.LBB51_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB51_9
.LBB51_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB51_7
.LBB51_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB51_2
.LBB51_5:
	sub r1, r1, r12
	blt r1, r0, .LBB51_2
.LBB51_6:
	add r18, r19, r0
	bge r1, r13, .LBB51_2
	jal r0, .LBB51_8
.LBB51_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB51_2
.LBB51_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB51_2
.LBB51_9:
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
.LBB51_10:
	jalr r0, r31, 0
.Lfunc_end51:
	.size	pli_translate, .Lfunc_end51-pli_translate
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
	blt r6, r0, .LBB52_5
.LBB52_1:
	add r11, r6, r0
	add r12, r5, r0
	beq r6, r0, .LBB52_4
.LBB52_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB52_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB52_3
.LBB52_4:
	mul r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB52_5:
	add r11, r7, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.16)
	addi r5, r5, %lo(.L.str.16)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end52:
	.size	pli_copy, .Lfunc_end52-pli_copy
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
	blt r5, r1, .LBB53_3
.LBB53_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB53_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB53_2
.LBB53_3:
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
.Lfunc_end53:
	.size	pli_reverse, .Lfunc_end53-pli_reverse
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
	blt r5, r1, .LBB54_6
.LBB54_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB54_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB54_5
.LBB54_3:
	addi r18, r18, 1
	bne r12, r18, .LBB54_2
.LBB54_4:
	add r18, r12, r0
.LBB54_5:
	bgt r12, r18, .LBB54_7
	jal r0, .LBB54_10
.LBB54_6:
	add r18, r0, r0
	ble r12, r18, .LBB54_10
.LBB54_7:
	addi r16, r13, -1
.LBB54_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB54_10
.LBB54_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB54_8
.LBB54_10:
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
.Lfunc_end54:
	.size	pli_trim, .Lfunc_end54-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB55_2
.LBB55_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB55_2:
	jalr r0, r31, 0
.Lfunc_end55:
	.size	pli_fill, .Lfunc_end55-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB56_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB56_1
.LBB56_2:
	jalr r0, r31, 0
.Lfunc_end56:
	.size	pli_collate, .Lfunc_end56-pli_collate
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
	lui r5, %hi(.L.str.17)
	addi r5, r5, %lo(.L.str.17)
	addi r3, sp, 36
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 16
	addi r1, r0, 1
	beq r12, r1, .LBB57_3
.LBB57_1:
	bne r12, r0, .LBB57_4
.LBB57_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB57_5
.LBB57_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB57_5
.LBB57_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB57_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end57:
	.size	pli_datetime, .Lfunc_end57-pli_datetime
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	jalr r0, r31, 0
.Lfunc_end58:
	.size	pli_start, .Lfunc_end58-pli_start
                                        # -- End function
	.globl	pli_finish                      # -- Begin function pli_finish
	.p2align	2
	.type	pli_finish,@function
pli_finish:                             # @pli_finish
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	lui r12, %hi(pli_sysprint)
	ldw r1, r12+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stdout)
	blt r1, r3, .LBB59_2
.LBB59_1:
	ldw r4, r11+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r12+%lo(pli_sysprint), r0
	lui r1, %hi(pli_sysprint+4)
	ldw r3, r1+%lo(pli_sysprint+4)
	addi r3, r3, 1
	stw r1+%lo(pli_sysprint+4), r3
.LBB59_2:
	ldw r3, r11+%lo(stdout)
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end59:
	.size	pli_finish, .Lfunc_end59-pli_finish
                                        # -- End function
	.globl	pli_stop                        # -- Begin function pli_stop
	.p2align	2
	.type	pli_stop,@function
pli_stop:                               # @pli_stop
# %bb.0:
	addi sp, sp, -16
	stw sp+0, lr
	jal r31, pli_finish
	add r3, r0, r0
	jal r31, exit
.Lfunc_end60:
	.size	pli_stop, .Lfunc_end60-pli_stop
                                        # -- End function
	.globl	pli_alloc                       # -- Begin function pli_alloc
	.p2align	2
	.type	pli_alloc,@function
pli_alloc:                              # @pli_alloc
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r4, r0
	addi r1, r0, 1
	sgt r1, r3, r1
	sub r1, r0, r1
	xori r3, r3, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB61_2
.LBB61_1:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB61_2:
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.18)
	addi r5, r5, %lo(.L.str.18)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end61:
	.size	pli_alloc, .Lfunc_end61-pli_alloc
                                        # -- End function
	.globl	pli_free                        # -- Begin function pli_free
	.p2align	2
	.type	pli_free,@function
pli_free:                               # @pli_free
# %bb.0:
	beq r3, r0, .LBB62_2
.LBB62_1:
	jal r0, free
.LBB62_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r4, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.19)
	addi r5, r5, %lo(.L.str.19)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end62:
	.size	pli_free, .Lfunc_end62-pli_free
                                        # -- End function
	.globl	pli_area_alloc                  # -- Begin function pli_area_alloc
	.p2align	2
	.type	pli_area_alloc,@function
pli_area_alloc:                         # @pli_area_alloc
# %bb.0:
	ldw r1, r3+4
	addi r1, r1, 3
	addi r6, r0, -4
	and r1, r1, r6
	addi r6, r0, 1
	sgt r6, r4, r6
	sub r6, r0, r6
	xori r4, r4, 1
	and r4, r4, r6
	xori r4, r4, 1
	add r4, r1, r4
	ldw r6, r3+0
	bgt r4, r6, .LBB63_2
.LBB63_1:
	stw r3+4, r4
	add r1, r3, r1
	addi r1, r1, 8
	jalr r0, r31, 0
.LBB63_2:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r5, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.20)
	addi r5, r5, %lo(.L.str.20)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end63:
	.size	pli_area_alloc, .Lfunc_end63-pli_area_alloc
                                        # -- End function
	.globl	pli_area_free                   # -- Begin function pli_area_free
	.p2align	2
	.type	pli_area_free,@function
pli_area_free:                          # @pli_area_free
# %bb.0:
	sub r1, r4, r3
	addi r1, r1, -8
	blt r1, r0, .LBB64_5
.LBB64_1:
	ldw r4, r3+0
	bge r1, r4, .LBB64_5
.LBB64_2:
	add r4, r1, r5
	ldw r5, r3+4
	blt r4, r5, .LBB64_4
.LBB64_3:
	stw r3+4, r1
.LBB64_4:
	jalr r0, r31, 0
.LBB64_5:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r6, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.21)
	addi r5, r5, %lo(.L.str.21)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end64:
	.size	pli_area_free, .Lfunc_end64-pli_area_free
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_area_init, .Lfunc_end65-pli_area_init
                                        # -- End function
	.globl	pli_area_copy                   # -- Begin function pli_area_copy
	.p2align	2
	.type	pli_area_copy,@function
pli_area_copy:                          # @pli_area_copy
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	add r1, r5, r0
	add r11, r3, r0
	ldw r5, r4+4
	ldw r3, r3+0
	bgt r5, r3, .LBB66_2
.LBB66_1:
	add r12, r4, r0
	addi r3, r11, 8
	addi r4, r4, 8
	jal r31, memmove
	ldw r1, r12+4
	stw r11+4, r1
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.LBB66_2:
	add r11, r1, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.22)
	addi r5, r5, %lo(.L.str.22)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end66:
	.size	pli_area_copy, .Lfunc_end66-pli_area_copy
                                        # -- End function
	.globl	pli_select_error                # -- Begin function pli_select_error
	.p2align	2
	.type	pli_select_error,@function
pli_select_error:                       # @pli_select_error
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.23)
	addi r5, r5, %lo(.L.str.23)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end67:
	.size	pli_select_error, .Lfunc_end67-pli_select_error
                                        # -- End function
	.globl	pli_no_return                   # -- Begin function pli_no_return
	.p2align	2
	.type	pli_no_return,@function
pli_no_return:                          # @pli_no_return
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	add r11, r3, r0
	jal r31, pli_finish
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	lui r5, %hi(.L.str.24)
	addi r5, r5, %lo(.L.str.24)
	add r6, r11, r0
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end68:
	.size	pli_no_return, .Lfunc_end68-pli_no_return
                                        # -- End function
	.p2align	2                               # -- Begin function out_symbol
	.type	out_symbol,@function
out_symbol:                             # @out_symbol
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	stw sp+20, r13
	add r12, r4, r0
	add r11, r3, r0
	ldw r1, r3+0
	ldw r3, r3+12
	lui r13, %hi(stdout)
	blt r1, r3, .LBB69_6
.LBB69_1:
	ldw r1, r11+20
	beq r1, r0, .LBB69_4
.LBB69_2:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB69_4
.LBB69_3:
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r11+0, r0
	ldw r1, r11+4
	addi r1, r1, 1
	stw r11+4, r1
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 12
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 1
	stw r11+4, r1
	addi r1, r0, 8
	jal r0, .LBB69_5
.LBB69_4:
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 4
.LBB69_5:
	add r1, r11, r1
	ldw r3, r1+0
	addi r3, r3, 1
	stw r1+0, r3
.LBB69_6:
	ldw r4, r13+%lo(stdout)
	add r3, r12, r0
	jal r31, putc
	ldw r1, r11+0
	addi r1, r1, 1
	stw r11+0, r1
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end69:
	.size	out_symbol, .Lfunc_end69-out_symbol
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
	blt r14, r15, .LBB70_38
.LBB70_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB70_3
.LBB70_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB70_34
.LBB70_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB70_6
.LBB70_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB70_4
.LBB70_5:
	ldw r1, sp+124
	jal r0, .LBB70_7
.LBB70_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB70_15
.LBB70_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB70_12
.LBB70_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB70_11
.LBB70_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB70_8
.LBB70_10:
	addi r1, r3, 1
	jal r0, .LBB70_14
.LBB70_11:
	addi r1, r1, 1
	jal r0, .LBB70_15
.LBB70_12:
	add r1, r3, r0
	bne r3, r0, .LBB70_15
.LBB70_13:
	add r1, r0, r0
.LBB70_14:
	stw sp+120, r0
.LBB70_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB70_18
.LBB70_16:
	stw sp+28, r0
.LBB70_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB70_18:
	bne r1, r23, .LBB70_22
.LBB70_19:
	add r3, r24, r0
	blt r23, r15, .LBB70_24
.LBB70_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB70_23
.LBB70_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB70_20
	jal r0, .LBB70_24
.LBB70_22:
	bge r1, r23, .LBB70_24
	jal r0, .LBB70_2
.LBB70_23:
	bltu r4, r5, .LBB70_2
.LBB70_24:
	blt r1, r15, .LBB70_33
.LBB70_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB70_28
.LBB70_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB70_27:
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
	beq r1, r3, .LBB70_30
.LBB70_28:
	blt r3, r23, .LBB70_26
.LBB70_29:
	add r5, r0, r0
	jal r0, .LBB70_27
.LBB70_30:
	stw sp+32, r1
.LBB70_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB70_17
.LBB70_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB70_31
	jal r0, .LBB70_16
.LBB70_33:
	stw sp+32, r1
	bne r1, r0, .LBB70_17
	jal r0, .LBB70_16
.LBB70_34:
	ldw r14, r12+4
	blt r14, r15, .LBB70_38
.LBB70_35:
	addi r1, r12, 11
.LBB70_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB70_40
.LBB70_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB70_36
	jal r0, .LBB70_39
.LBB70_38:
	bne r14, r0, .LBB70_40
.LBB70_39:
	stw r12+0, r0
.LBB70_40:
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
.Lfunc_end70:
	.size	mag_divmod, .Lfunc_end70-mag_divmod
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
	.size	pli_sysprint, 64

	.type	.L.str,@object                  # @.str
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str:
	.asciz	"%.*f"
	.size	.L.str, 5

	.type	.L.str.1,@object                # @.str.1
.L.str.1:
	.asciz	"%.20e"
	.size	.L.str.1, 6

	.type	.L.str.2,@object                # @.str.2
.L.str.2:
	.asciz	"SQRT of a negative value"
	.size	.L.str.2, 25

	.type	.L.str.3,@object                # @.str.3
.L.str.3:
	.asciz	"LOG of a value not positive"
	.size	.L.str.3, 28

	.type	.L.str.4,@object                # @.str.4
.L.str.4:
	.asciz	"LOG2 of a value not positive"
	.size	.L.str.4, 29

	.type	.L.str.5,@object                # @.str.5
.L.str.5:
	.asciz	"LOG10 of a value not positive"
	.size	.L.str.5, 30

	.type	.L.str.6,@object                # @.str.6
.L.str.6:
	.asciz	"ASIN outside -1 to 1"
	.size	.L.str.6, 21

	.type	.L.str.7,@object                # @.str.7
.L.str.7:
	.asciz	"ACOS outside -1 to 1"
	.size	.L.str.7, 21

	.type	.L.str.8,@object                # @.str.8
.L.str.8:
	.asciz	"ATANH outside -1 to 1"
	.size	.L.str.8, 22

	.type	.L.str.9,@object                # @.str.9
.L.str.9:
	.asciz	"ATAN(0,0)"
	.size	.L.str.9, 10

	.type	.L.str.10,@object               # @.str.10
.L.str.10:
	.asciz	"ATAND(0,0)"
	.size	.L.str.10, 11

	.type	.L.str.11,@object               # @.str.11
.L.str.11:
	.asciz	"a negative value to a power not an integer (G 9.4.2.15)"
	.size	.L.str.11, 56

	.type	.L.str.12,@object               # @.str.12
.L.str.12:
	.asciz	"zero to a power not positive (G 9.4.2.15)"
	.size	.L.str.12, 42

	.type	.L.str.13,@object               # @.str.13
.L.str.13:
	.asciz	"%.*e"
	.size	.L.str.13, 5

	.type	.L.str.14,@object               # @.str.14
.L.str.14:
	.asciz	"ZERODIVIDE"
	.size	.L.str.14, 11

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"CONVERSION: a character not 0 or 1, to BIT"
	.size	.L.str.15, 43

	.type	.L.str.16,@object               # @.str.16
.L.str.16:
	.asciz	"COPY with a negative count"
	.size	.L.str.16, 27

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.17, 29

	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"STORAGE: no storage for ALLOCATE"
	.size	.L.str.18, 33

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"FREE of the null pointer"
	.size	.L.str.19, 25

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"AREA: the area is full"
	.size	.L.str.20, 23

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.21, 41

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"AREA: the target area is too small"
	.size	.L.str.22, 35

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.23, 54

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.24, 44

	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"CONVERSION: a character string that is not a number"
	.size	.L.str.25, 52

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"pli: ERROR condition raised: %s (line %d)\n"
	.size	.L.str.26, 43

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
