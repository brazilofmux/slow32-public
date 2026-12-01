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
	bgtu r3, r5, .LBB10_107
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
	bne r1, r3, .LBB10_99
.LBB10_28:
	addi r4, sp, 2047
	addi r3, r4, 297
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_83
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
	bne r5, r6, .LBB10_96
.LBB10_32:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_31
.LBB10_33:
	add r3, r0, r0
	jal r0, .LBB10_98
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
	bne r1, r0, .LBB10_38
.LBB10_35:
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
	ble r1, r13, .LBB10_38
.LBB10_36:
	lui r15, %hi(on_st)
	addi r16, r0, 36
.LBB10_37:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB10_37
.LBB10_38:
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
	blt r4, r3, .LBB10_41
.LBB10_39:
	ldw r3, sp+1872
	beq r3, r1, .LBB10_41
.LBB10_40:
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
.LBB10_41:
	addi r3, sp, 1968
	addi r1, sp, 2047
	addi r4, r1, 201
	jal r0, .LBB10_108
.LBB10_42:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	add r15, r9, r0
	jal r31, memcpy
	ldw r1, sp+1976
	ble r1, r15, .LBB10_109
.LBB10_43:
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
	jal r0, .LBB10_109
.LBB10_44:
	ldw r7, sp+956
	add r6, r7, r14
	xori r3, r6, 80
	addi r5, r0, 80
	slt r5, r6, r5
	sub r5, r0, r5
	and r3, r3, r5
	xori r5, r3, 80
	addi r3, r0, 1
	blt r6, r3, .LBB10_47
.LBB10_45:
	addi r8, sp, 1136
	add r9, r5, r0
.LBB10_46:
	stw r8+0, r0
	addi r9, r9, -1
	addi r8, r8, 4
	bne r9, r0, .LBB10_46
.LBB10_47:
	blt r14, r3, .LBB10_54
.LBB10_48:
	addi r8, sp, 952
	blt r7, r3, .LBB10_54
.LBB10_49:
	addi r8, r8, 12
	addi r9, sp, 1136
	add r10, r0, r0
	jal r0, .LBB10_51
.LBB10_50:
	addi r10, r10, 1
	addi r9, r9, 4
	beq r10, r14, .LBB10_54
.LBB10_51:
	add lr, r1, r10
	add r15, r9, r0
	add r16, r0, r0
.LBB10_52:
	add r18, r10, r16
	bge r18, r5, .LBB10_50
.LBB10_53:
	ldbu r18, lr+0
	add r19, r8, r16
	ldbu r19, r19+0
	mul r18, r19, r18
	ldw r19, r15+0
	add r18, r18, r19
	stw r15+0, r18
	addi r16, r16, 1
	addi r15, r15, 4
	bne r7, r16, .LBB10_52
	jal r0, .LBB10_50
.LBB10_54:
	blt r6, r3, .LBB10_90
.LBB10_55:
	addi r1, sp, 1136
	addi r1, r1, 4
	lui r6, 419430
	addi r6, r6, 1639
	addi r7, r0, 10
	add r8, r0, r0
	jal r0, .LBB10_57
.LBB10_56:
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
	beq r5, r9, .LBB10_84
.LBB10_57:
	addi r9, r8, 1
	ldw r10, r1+-4
	mulh lr, r10, r6
	bge r9, r5, .LBB10_56
.LBB10_58:
	srli r14, lr, 31
	srai r15, lr, 2
	add r14, r15, r14
	ldw r15, r1+0
	add r14, r15, r14
	stw r1+0, r14
	jal r0, .LBB10_56
.LBB10_59:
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
	bne r1, r0, .LBB10_63
.LBB10_60:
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
	ble r1, r13, .LBB10_63
.LBB10_61:
	lui r15, %hi(on_st)
	addi r17, r0, 36
.LBB10_62:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB10_62
.LBB10_63:
	addi r3, sp, 2047
	ldw r1, r3+209
	add r1, r1, r16
	addi r4, sp, 2047
	ldw r3, r4+113
	sub r4, r1, r3
	addi r1, sp, 2047
	stw r1+113, r0
	stw r1+209, r0
	blt r4, r0, .LBB10_92
.LBB10_64:
	addi r3, r1, 105
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+113, r0
	jal r0, .LBB10_93
.LBB10_65:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	addi r1, r0, 0
	seq r3, r17, r1
	sgt r1, r14, r1
	and r1, r3, r1
	stw sp+1968, r1
	jal r0, .LBB10_109
.LBB10_66:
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
	jal r0, .LBB10_102
.LBB10_67:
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
	jal r0, .LBB10_103
.LBB10_68:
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
	bne r1, r3, .LBB10_87
.LBB10_69:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_94
.LBB10_70:
	addi r4, r0, 1
	blt r3, r4, .LBB10_74
.LBB10_71:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB10_72:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB10_104
.LBB10_73:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_72
.LBB10_74:
	add r3, r0, r0
	jal r0, .LBB10_106
.LBB10_75:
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
	bne r1, r3, .LBB10_89
.LBB10_76:
	addi r4, sp, 2047
	addi r3, r4, 201
	addi r3, r3, 4
	ldw r3, r3+0
	addi r4, sp, 1136
	addi r4, r4, 4
	ldw r4, r4+0
	bne r3, r4, .LBB10_95
.LBB10_77:
	addi r4, r0, 1
	blt r3, r4, .LBB10_81
.LBB10_78:
	addi r4, r3, 11
	addi r3, r0, 2
.LBB10_79:
	addi r6, sp, 2047
	addi r5, r6, 201
	add r5, r5, r4
	ldbu r5, r5+0
	addi r6, sp, 1136
	add r6, r6, r4
	ldbu r6, r6+0
	bne r5, r6, .LBB10_110
.LBB10_80:
	addi r5, r4, -1
	addi r6, r4, -11
	add r4, r5, r0
	bge r6, r3, .LBB10_79
.LBB10_81:
	add r3, r0, r0
	jal r0, .LBB10_112
.LBB10_82:
	addi r3, sp, 1968
	addi r4, sp, 1044
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+1968, r0
	jal r0, .LBB10_109
.LBB10_83:
	slt r3, r3, r4
	jal r0, .LBB10_97
.LBB10_84:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	addi r1, sp, 1968
	addi r1, r1, 11
.LBB10_85:
	add r4, r5, r0
	add r5, r1, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB10_109
.LBB10_86:
	addi r5, r4, -1
	stw sp+1972, r5
	bgtu r4, r3, .LBB10_85
	jal r0, .LBB10_91
.LBB10_87:
	beq r1, r0, .LBB10_107
.LBB10_88:
	addi r3, sp, 1968
	addi r4, sp, 952
	jal r0, .LBB10_108
.LBB10_89:
	bne r1, r0, .LBB10_107
	jal r0, .LBB10_88
.LBB10_90:
	stw sp+1972, r5
	ldw r1, sp+960
	add r1, r1, r13
	stw sp+1976, r1
	sne r1, r17, r4
	stw sp+1968, r1
	bne r6, r0, .LBB10_109
.LBB10_91:
	stw sp+1968, r0
	jal r0, .LBB10_109
.LBB10_92:
	sub r4, r0, r4
	addi r3, r1, 201
	jal r31, dec_rescale
	addi r1, sp, 2047
	stw r1+209, r0
.LBB10_93:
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
	jal r0, .LBB10_109
.LBB10_94:
	slt r3, r3, r4
	jal r0, .LBB10_105
.LBB10_95:
	slt r3, r3, r4
	jal r0, .LBB10_111
.LBB10_96:
	sltu r3, r5, r6
.LBB10_97:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB10_98:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	beq r1, r0, .LBB10_109
.LBB10_99:
	addi r1, r0, 9
	sne r1, r18, r1
	addi r3, r0, 0
	sne r3, r17, r3
	or  r4, r1, r3
	addi r1, r0, 1
	bne r4, r1, .LBB10_101
.LBB10_100:
	addi r4, r0, 10
	seq r4, r18, r4
	and r3, r4, r3
	beq r3, r0, .LBB10_109
.LBB10_101:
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
.LBB10_102:
	add r4, r0, r0
.LBB10_103:
	jal r31, dec_addsub
	addi sp, sp, 192
	jal r0, .LBB10_109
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
	blt r1, r0, .LBB10_88
.LBB10_107:
	addi r3, sp, 1968
	addi r4, sp, 1044
.LBB10_108:
	addi r5, r0, 92
	jal r31, memcpy
.LBB10_109:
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
.LBB10_110:
	sltu r3, r5, r6
.LBB10_111:
	sub r3, r0, r3
	ori  r3, r3, 1
.LBB10_112:
	addi r4, r0, 0
	seq r1, r1, r4
	sub r4, r0, r3
	xor r3, r3, r4
	sub r1, r0, r1
	and r1, r3, r1
	xor r1, r4, r1
	bgt r1, r0, .LBB10_88
	jal r0, .LBB10_107
.Lfunc_end10:
	.size	pli_dec, .Lfunc_end10-pli_dec
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI10_0,@object
.LJTI10_0:
	.word	.LBB10_66
	.word	.LBB10_67
	.word	.LBB10_44
	.word	.LBB10_59
	.word	.LBB10_34
	.word	.LBB10_68
	.word	.LBB10_75
	.word	.LBB10_65
	.word	.LBB10_82
	.word	.LBB10_27
	.word	.LBB10_27
	.word	.LBB10_27
	.word	.LBB10_42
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
	stw sp+88, r16
	stw sp+84, r17
	lui r1, %hi(.LCPI23_0)
	addi r1, r1, %lo(.LCPI23_0)
	ldw r17, r1+4
	ldw r16, r1+0
	addi r1, r0, 30
	bgtu r3, r1, .LBB23_65
.LBB23_1:
	add r15, r8, r0
	add r14, r7, r0
	add r13, r6, r0
	add r12, r5, r0
	slli r1, r3, 2
	lui r3, %hi(.LJTI23_0)
	addi r3, r3, %lo(.LJTI23_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB23_2:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_4
.LBB23_3:
	lui r7, %hi(.L.str.2)
	addi r7, r7, %lo(.L.str.2)
	addi r3, r0, 8
	addi r1, r0, 1501
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_4:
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
.LBB23_5:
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
	jal r0, .LBB23_65
.LBB23_6:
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
	jal r0, .LBB23_42
.LBB23_7:
	fabs.d r6, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r15, r1+4
	ldw r14, r1+0
	fle.d r1, r14, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_9
.LBB23_8:
	lui r7, %hi(.L.str.8)
	addi r7, r7, %lo(.L.str.8)
	addi r3, r0, 8
	addi r1, r0, 1515
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_9:
	fadd.d r4, r12, r14
	fsub.d r6, r14, r12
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
	fmul.d r16, r4, r6
	jal r0, .LBB23_65
.LBB23_10:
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
.LBB23_11:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_13
.LBB23_12:
	lui r7, %hi(.L.str.5)
	addi r7, r7, %lo(.L.str.5)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_13:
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
.LBB23_14:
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
.LBB23_15:
	fabs.d r6, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_17
.LBB23_16:
	lui r7, %hi(.L.str.7)
	addi r7, r7, %lo(.L.str.7)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_17:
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
.LBB23_18:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_20
.LBB23_19:
	lui r7, %hi(.L.str.3)
	addi r7, r7, %lo(.L.str.3)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_20:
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
	jal r0, .LBB23_34
.LBB23_22:
	fle.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_24
.LBB23_23:
	lui r7, %hi(.L.str.4)
	addi r7, r7, %lo(.L.str.4)
	addi r3, r0, 8
	addi r1, r0, 1505
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_24:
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
	fdiv.d r16, r12, r4
	jal r0, .LBB23_65
.LBB23_25:
	add r3, r12, r0
	add r4, r13, r0
	jal r0, .LBB23_28
.LBB23_26:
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
.LBB23_27:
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
.LBB23_28:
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
.LBB23_29:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_32
.LBB23_30:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_32
.LBB23_31:
	lui r7, %hi(.L.str.10)
	addi r7, r7, %lo(.L.str.10)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_32:
	add r3, r12, r0
	add r4, r13, r0
	add r5, r14, r0
	add r6, r15, r0
	jal r31, atan2
	jal r0, .LBB23_44
.LBB23_33:
	add r3, r12, r0
	add r4, r13, r0
.LBB23_34:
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
.LBB23_35:
	add r11, r4, r0
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_37
.LBB23_36:
	lui r7, %hi(.L.str.11)
	addi r7, r7, %lo(.L.str.11)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_37:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_54
.LBB23_38:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_54
.LBB23_39:
	lui r7, %hi(.L.str.12)
	addi r7, r7, %lo(.L.str.12)
	addi r3, r0, 8
	addi r4, r0, 1553
	add r5, r11, r0
	jal r0, .LBB23_53
.LBB23_40:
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
.LBB23_41:
	add r3, r12, r0
	add r4, r13, r0
.LBB23_42:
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
.LBB23_43:
	add r3, r12, r0
	add r4, r13, r0
	jal r31, atan
.LBB23_44:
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
	fdiv.d r16, r4, r6
	jal r0, .LBB23_65
.LBB23_45:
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
.LBB23_46:
	fabs.d r6, r12
	lui r1, %hi(.LCPI23_3)
	addi r1, r1, %lo(.LCPI23_3)
	ldw r9, r1+4
	ldw r8, r1+0
	flt.d r1, r8, r6
	xori r1, r1, 1
	bne r1, r0, .LBB23_48
.LBB23_47:
	lui r7, %hi(.L.str.6)
	addi r7, r7, %lo(.L.str.6)
	addi r3, r0, 8
	addi r1, r0, 1517
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_48:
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
.LBB23_49:
	flt.d r1, r12, r14
	jal r0, .LBB23_64
.LBB23_50:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_54
.LBB23_51:
	fle.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_54
.LBB23_52:
	lui r7, %hi(.L.str.12)
	addi r7, r7, %lo(.L.str.12)
	addi r3, r0, 8
	addi r1, r0, 1553
	add r5, r4, r0
	add r4, r1, r0
.LBB23_53:
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_54:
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
.LBB23_55:
	feq.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_58
.LBB23_56:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_58
.LBB23_57:
	lui r7, %hi(.L.str.9)
	addi r7, r7, %lo(.L.str.9)
	addi r3, r0, 8
	addi r1, r0, 1511
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	jal r31, pli_raise
.LBB23_58:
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
.LBB23_59:
	flt.d r1, r12, r16
	fneg.d r4, r12
	xor r3, r5, r13
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r13, r3
	xor r3, r4, r12
	and r1, r3, r1
	xor r16, r12, r1
	jal r0, .LBB23_65
.LBB23_60:
	feq.d r1, r14, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_62
.LBB23_61:
	addi r3, r0, 6
	addi r1, r0, 320
	add r5, r4, r0
	add r4, r1, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
.LBB23_62:
	fdiv.d r4, r12, r14
	add r3, r4, r0
	add r4, r5, r0
	jal r31, floor
	add r4, r1, r0
	add r5, r2, r0
	fmul.d r4, r14, r4
	fsub.d r16, r12, r4
	jal r0, .LBB23_65
.LBB23_63:
	flt.d r1, r14, r12
.LBB23_64:
	xor r3, r13, r15
	sub r1, r0, r1
	and r3, r3, r1
	xor r17, r15, r3
	xor r3, r12, r14
	and r1, r3, r1
	xor r16, r14, r1
.LBB23_65:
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
.LBB23_66:
	flt.d r1, r12, r16
	xori r1, r1, 1
	bne r1, r0, .LBB23_68
.LBB23_67:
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
.LBB23_68:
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
.Lfunc_end23:
	.size	pli_math, .Lfunc_end23-pli_math
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI23_0,@object
.LJTI23_0:
	.word	.LBB23_2
	.word	.LBB23_26
	.word	.LBB23_18
	.word	.LBB23_22
	.word	.LBB23_11
	.word	.LBB23_33
	.word	.LBB23_41
	.word	.LBB23_25
	.word	.LBB23_46
	.word	.LBB23_15
	.word	.LBB23_45
	.word	.LBB23_10
	.word	.LBB23_14
	.word	.LBB23_40
	.word	.LBB23_7
	.word	.LBB23_21
	.word	.LBB23_6
	.word	.LBB23_27
	.word	.LBB23_43
	.word	.LBB23_55
	.word	.LBB23_29
	.word	.LBB23_35
	.word	.LBB23_50
	.word	.LBB23_59
	.word	.LBB23_67
	.word	.LBB23_68
	.word	.LBB23_66
	.word	.LBB23_5
	.word	.LBB23_60
	.word	.LBB23_63
	.word	.LBB23_49
	.size	.LJTI23_0, 124
                                        # -- End function
	.text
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
	ble r1, r11, .LBB24_3
.LBB24_1:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB24_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB24_2
.LBB24_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end24:
	.size	pli_raise, .Lfunc_end24-pli_raise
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
	jal r0, .LBB26_3
.LBB26_1:
	beq r21, r4, .LBB26_57
.LBB26_2:
	addi r3, sp, 24
	addi r4, sp, 20
	addi r5, r0, 612
	add r6, r12, r0
	jal r31, conv_retry
	ldw r4, sp+20
	ldw r3, sp+24
.LBB26_3:
	stw r13+0, r0
	stw r14+4, r0
	stw r14+8, r0
	stw r14+0, r0
	add r21, r0, r0
	blt r4, r17, .LBB26_6
.LBB26_4:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB26_6
.LBB26_5:
	addi r21, r21, 1
	bne r4, r21, .LBB26_4
	jal r0, .LBB26_56
.LBB26_6:
	beq r21, r4, .LBB26_56
.LBB26_7:
	add r1, r3, r21
	ldbu r1, r1+0
	beq r1, r19, .LBB26_9
.LBB26_8:
	addi r5, r0, 43
	bne r1, r5, .LBB26_10
.LBB26_9:
	seq r1, r1, r19
	addi r21, r21, 1
	bge r21, r4, .LBB26_2
	jal r0, .LBB26_11
.LBB26_10:
	add r1, r0, r0
	bge r21, r4, .LBB26_2
.LBB26_11:
	add r6, r0, r0
	add r5, r0, r0
	add r8, r0, r0
	add r7, r0, r0
	jal r0, .LBB26_16
.LBB26_12:
	addi r10, r5, 1
	addi r7, sp, 28
	add r5, r7, r5
	stb r5+0, r9
	beq r8, r0, .LBB26_20
.LBB26_13:
	addi r6, r6, 1
	stw r14+8, r6
	addi r7, r0, 1
	add r8, r7, r0
.LBB26_14:
	add r5, r10, r0
.LBB26_15:
	addi r21, r21, 1
	beq r4, r21, .LBB26_26
.LBB26_16:
	add r9, r3, r21
	ldbu r10, r9+0
	addi r9, r10, -48
	andi lr, r9, 255
	bgtu lr, r20, .LBB26_21
.LBB26_17:
	beq r5, r0, .LBB26_23
.LBB26_18:
	addi r7, r0, 79
	ble r5, r7, .LBB26_12
.LBB26_19:
	add r10, r5, r0
	bne r8, r0, .LBB26_13
.LBB26_20:
	addi r7, r0, 1
	add r8, r0, r0
	jal r0, .LBB26_14
.LBB26_21:
	bne r8, r0, .LBB26_27
.LBB26_22:
	andi r9, r10, 255
	addi r10, r0, 46
	add r8, r17, r0
	beq r9, r10, .LBB26_15
	jal r0, .LBB26_27
.LBB26_23:
	bne r8, r0, .LBB26_12
.LBB26_24:
	andi r7, r10, 255
	addi r10, r0, 48
	bne r7, r10, .LBB26_12
.LBB26_25:
	addi r7, r0, 1
	add r8, r0, r0
	add r5, r0, r0
	jal r0, .LBB26_15
.LBB26_26:
	add r21, r4, r0
	add r8, r0, r0
	bne r7, r0, .LBB26_28
	jal r0, .LBB26_2
.LBB26_27:
	add r8, r17, r0
	beq r7, r0, .LBB26_2
.LBB26_28:
	addi r6, r0, 1
	blt r5, r6, .LBB26_34
.LBB26_29:
	add r7, r15, r0
	add r9, r0, r0
.LBB26_30:
	add r10, r7, r5
	ldbu r10, r10+0
	add lr, r14, r9
	stb lr+12, r10
	addi r9, r9, 1
	addi r7, r7, -1
	bne r5, r9, .LBB26_30
.LBB26_31:
	stw r14+4, r5
	stw r14+0, r1
.LBB26_32:
	add r7, r5, r0
	add r5, r16, r5
	ldbu r5, r5+0
	bne r5, r0, .LBB26_35
.LBB26_33:
	addi r5, r7, -1
	stw r14+4, r5
	addi r9, r0, 1
	bgtu r7, r9, .LBB26_32
	jal r0, .LBB26_36
.LBB26_34:
	stw r14+4, r5
	stw r14+0, r1
	beq r5, r0, .LBB26_36
.LBB26_35:
	beq r8, r0, .LBB26_53
	jal r0, .LBB26_37
.LBB26_36:
	stw r14+0, r0
	beq r8, r0, .LBB26_53
.LBB26_37:
	add r5, r3, r21
	ldbu r5, r5+0
	ori  r5, r5, 32
	addi r7, r0, 101
	bne r5, r7, .LBB26_53
.LBB26_38:
	addi r7, r21, 1
	bge r7, r4, .LBB26_42
.LBB26_39:
	add r5, r3, r7
	ldbu r5, r5+0
	beq r5, r19, .LBB26_41
.LBB26_40:
	addi r8, r0, 43
	bne r5, r8, .LBB26_42
.LBB26_41:
	seq r5, r5, r19
	sub r5, r0, r5
	ori  r6, r5, 1
	addi r7, r21, 2
.LBB26_42:
	bge r7, r4, .LBB26_2
.LBB26_43:
	add r5, r3, r7
	ldbu r5, r5+0
	addi r5, r5, -48
	andi r5, r5, 255
	bgtu r5, r20, .LBB26_2
.LBB26_44:
	addi r21, r7, 1
	bne r21, r4, .LBB26_46
.LBB26_45:
	mul r5, r6, r5
	add r21, r4, r0
	jal r0, .LBB26_50
.LBB26_46:
	add r7, r3, r21
	ldbu r7, r7+0
	addi r7, r7, -48
	andi r7, r7, 255
	bgtu r7, r20, .LBB26_49
.LBB26_47:
	addi r8, r0, 10
	mul r5, r5, r8
	add r5, r5, r7
	addi r21, r21, 1
	bne r4, r21, .LBB26_46
.LBB26_48:
	add r21, r4, r0
.LBB26_49:
	mul r5, r5, r6
.LBB26_50:
	addi r7, r0, 1
	stw r13+0, r7
	ldw r10, r14+4
	lui r6, %hi(.LCPI26_0)
	addi r6, r6, %lo(.LCPI26_0)
	ldw r9, r6+4
	ldw r8, r6+0
	lui r6, %hi(.LCPI26_1)
	addi r6, r6, %lo(.LCPI26_1)
	add r22, r3, r0
	add r23, r4, r0
	blt r10, r7, .LBB26_52
.LBB26_51:
	add r3, r10, r0
	addi r10, r10, -1
	ldw r25, r6+4
	ldw r24, r6+0
	fmul.d r8, r8, r24
	add r4, r16, r3
	ldbu r4, r4+0
	fcvt.d.wu r24, r4
	fadd.d r8, r8, r24
	bgtu r3, r7, .LBB26_51
.LBB26_52:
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
.LBB26_53:
	bge r21, r4, .LBB26_1
.LBB26_54:
	add r1, r3, r21
	ldbu r1, r1+0
	bne r1, r18, .LBB26_1
.LBB26_55:
	addi r21, r21, 1
	bne r4, r21, .LBB26_54
	jal r0, .LBB26_57
.LBB26_56:
	stw r11+4, r0
	stw r11+0, r0
.LBB26_57:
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
	blt r1, r15, .LBB38_4
.LBB38_1:
	ldw r4, sp+20
	add r3, r0, r0
.LBB38_2:
	add r5, r4, r3
	ldbu r5, r5+0
	andi r5, r5, 254
	bne r5, r16, .LBB38_5
.LBB38_3:
	addi r3, r3, 1
	bne r1, r3, .LBB38_2
	jal r0, .LBB38_7
.LBB38_4:
	add r3, r0, r0
.LBB38_5:
	beq r3, r1, .LBB38_7
.LBB38_6:
	addi r3, sp, 20
	addi r4, sp, 16
	add r5, r14, r0
	add r6, r13, r0
	jal r31, conv_retry
	ldw r1, sp+16
	bge r1, r15, .LBB38_1
	jal r0, .LBB38_4
.LBB38_7:
	blt r11, r15, .LBB38_12
.LBB38_8:
	ldw r3, sp+20
	addi r4, r0, 49
	addi r5, r0, -129
	addi r6, r0, 128
	add r7, r0, r0
	jal r0, .LBB38_10
.LBB38_9:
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
	beq r11, r7, .LBB38_12
.LBB38_10:
	add r8, r15, r0
	bge r7, r1, .LBB38_9
.LBB38_11:
	add r8, r3, r7
	ldbu r8, r8+0
	sne r8, r8, r4
	jal r0, .LBB38_9
.LBB38_12:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end38:
	.size	pli_char2bit, .Lfunc_end38-pli_char2bit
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
	lui r7, %hi(.L.str.44)
	addi r7, r7, %lo(.L.str.44)
	addi r14, r0, 1
	add r3, r14, r0
	add r4, r5, r0
	add r5, r6, r0
	add r6, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r16, %hi(on_st)
	ldw r1, r16+%lo(on_st)
	addi r17, r0, 36
	mul r18, r11, r17
	add r1, r1, r18
	ldw r1, r1+32
	xori r3, r1, 1
	sgt r1, r1, r14
	sub r1, r0, r1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	beq r1, r0, .LBB39_12
.LBB39_1:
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
	bne r5, r1, .LBB39_4
.LBB39_2:
	ldw r4, r12+0
	add r3, r14, r0
	jal r31, memcmp
	beq r1, r0, .LBB39_8
.LBB39_3:
	ldw r1, r16+%lo(on_st)
	add r1, r1, r18
	ldw r5, r1+32
.LBB39_4:
	stw r15+0, r5
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r11, .LBB39_6
.LBB39_5:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB39_5
.LBB39_6:
	lui r11, %hi(conv_retry.buf)
	ldw r3, r11+%lo(conv_retry.buf)
	jal r31, free
	stw r11+%lo(conv_retry.buf), r14
	stw r12+0, r14
.LBB39_7:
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
.LBB39_8:
	add r3, r14, r0
	jal r31, free
	lui r7, %hi(.L.str.45)
	addi r7, r7, %lo(.L.str.45)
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
	ble r1, r12, .LBB39_10
.LBB39_9:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB39_9
.LBB39_10:
	ble r1, r11, .LBB39_7
.LBB39_11:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r11, .LBB39_11
	jal r0, .LBB39_7
.LBB39_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end39:
	.size	conv_retry, .Lfunc_end39-conv_retry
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
	blt r12, r3, .LBB40_3
.LBB40_1:
	addi r3, r13, 1
	addi r4, r0, 0
	add r5, r0, r0
.LBB40_2:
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
	bne r12, r7, .LBB40_2
.LBB40_3:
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
.Lfunc_end40:
	.size	pli_put_bits, .Lfunc_end40-pli_put_bits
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
	blt r6, r7, .LBB41_9
.LBB41_1:
	bgt r6, r4, .LBB41_9
.LBB41_2:
	addi r8, r0, -1
	add r7, r0, r0
.LBB41_3:
	add r1, r0, r0
.LBB41_4:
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
	bne r9, r0, .LBB41_6
.LBB41_5:
	addi r1, r1, 1
	bne r6, r1, .LBB41_4
	jal r0, .LBB41_8
.LBB41_6:
	beq r6, r1, .LBB41_8
.LBB41_7:
	addi r7, r7, 1
	add r9, r7, r6
	add r1, r0, r0
	ble r9, r4, .LBB41_3
	jal r0, .LBB41_9
.LBB41_8:
	addi r1, r7, 1
.LBB41_9:
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lfunc_end41:
	.size	pli_bitindex, .Lfunc_end41-pli_bitindex
                                        # -- End function
	.globl	pli_every                       # -- Begin function pli_every
	.p2align	2
	.type	pli_every,@function
pli_every:                              # @pli_every
# %bb.0:
	add r1, r5, r0
	addi r5, r0, 1
	blt r4, r5, .LBB42_4
.LBB42_1:
	addi r5, r0, -1
	add r6, r0, r0
.LBB42_2:
	xor r7, r6, r5
	srli r8, r6, 3
	add r8, r3, r8
	ldbu r8, r8+0
	andi r7, r7, 7
	srl r7, r8, r7
	andi r7, r7, 1
	beq r7, r1, .LBB42_5
.LBB42_3:
	addi r6, r6, 1
	bne r4, r6, .LBB42_2
.LBB42_4:
	addi r3, r0, 0
	seq r1, r1, r3
.LBB42_5:
	jalr r0, r31, 0
.Lfunc_end42:
	.size	pli_every, .Lfunc_end42-pli_every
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
	blt r1, r9, .LBB43_8
.LBB43_1:
	addi r9, r0, -1
	addi r10, r0, 0
	addi lr, r0, -129
	addi r11, r0, 128
	add r12, r0, r0
	jal r0, .LBB43_4
.LBB43_2:
	add r15, r6, r13
	ldbu r16, r15+0
	andi r15, r12, 7
	xori r17, r15, 7
	srl r16, r16, r17
	andi r16, r16, 1
	or  r14, r16, r14
.LBB43_3:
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
	beq r1, r12, .LBB43_8
.LBB43_4:
	srli r13, r12, 3
	bge r12, r5, .LBB43_6
.LBB43_5:
	xor r14, r12, r9
	add r15, r4, r13
	ldbu r15, r15+0
	andi r14, r14, 7
	srl r14, r15, r14
	slli r14, r14, 1
	andi r14, r14, 2
	blt r12, r7, .LBB43_2
	jal r0, .LBB43_7
.LBB43_6:
	add r14, r0, r0
	blt r12, r7, .LBB43_2
.LBB43_7:
	andi r15, r12, 7
	jal r0, .LBB43_3
.LBB43_8:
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
.Lfunc_end43:
	.size	pli_bool, .Lfunc_end43-pli_bool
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
	blt r14, r1, .LBB44_2
.LBB44_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB44_2:
	bge r13, r11, .LBB44_4
.LBB44_3:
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
.LBB44_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end44:
	.size	pli_cmove, .Lfunc_end44-pli_cmove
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
	blt r1, r4, .LBB45_2
.LBB45_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB45_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end45:
	.size	pli_vmove, .Lfunc_end45-pli_vmove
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
	blt r5, r15, .LBB46_2
.LBB46_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB46_2:
	blt r11, r15, .LBB46_4
.LBB46_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB46_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end46:
	.size	pli_cat, .Lfunc_end46-pli_cat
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
	blt r1, r7, .LBB47_8
.LBB47_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB47_2:
	add r9, r7, r0
	bge r8, r4, .LBB47_5
.LBB47_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB47_6
.LBB47_4:
	beq r9, r10, .LBB47_7
	jal r0, .LBB47_9
.LBB47_5:
	add r10, r7, r0
	bge r8, r6, .LBB47_4
.LBB47_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB47_9
.LBB47_7:
	addi r8, r8, 1
	bne r1, r8, .LBB47_2
.LBB47_8:
	add r1, r0, r0
	jal r0, .LBB47_10
.LBB47_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB47_10:
	jalr r0, r31, 0
.Lfunc_end47:
	.size	pli_ccmp, .Lfunc_end47-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB48_9
.LBB48_1:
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
	blt r4, r3, .LBB48_8
.LBB48_2:
	add r11, r6, r0
	blt r6, r3, .LBB48_8
.LBB48_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB48_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB48_7
.LBB48_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB48_4
.LBB48_6:
	add r1, r0, r0
	jal r0, .LBB48_8
.LBB48_7:
	addi r1, r15, 1
.LBB48_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB48_9:
	jalr r0, r31, 0
.Lfunc_end48:
	.size	pli_index, .Lfunc_end48-pli_index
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
	bge r4, r13, .LBB49_3
.LBB49_1:
	add r1, r0, r0
.LBB49_2:
	ldw r16, sp+24
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.LBB49_3:
	blt r11, r1, .LBB49_1
.LBB49_4:
	sub r1, r4, r13
	addi r14, r1, 1
	add r1, r0, r0
	bgt r11, r14, .LBB49_2
.LBB49_5:
	add r1, r3, r13
	addi r15, r1, -1
	add r16, r0, r0
.LBB49_6:
	add r3, r15, r16
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB49_8
.LBB49_7:
	addi r16, r16, 1
	add r1, r11, r16
	ble r1, r14, .LBB49_6
	jal r0, .LBB49_1
.LBB49_8:
	add r1, r13, r16
	jal r0, .LBB49_2
.Lfunc_end49:
	.size	pli_index_from, .Lfunc_end49-pli_index_from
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
	bgt r12, r4, .LBB50_4
.LBB50_1:
	add r11, r8, r0
	addi r15, r0, 0
	sgt r1, r6, r15
	sub r1, r0, r1
	and r14, r6, r1
	addi r16, r4, 1
	addi r17, r3, -1
.LBB50_2:
	add r1, r17, r12
	ldb r4, r1+0
	add r3, r13, r0
	add r5, r14, r0
	jal r31, memchr
	sne r1, r1, r15
	beq r11, r1, .LBB50_5
.LBB50_3:
	addi r12, r12, 1
	bne r16, r12, .LBB50_2
.LBB50_4:
	add r12, r0, r0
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
	.size	pli_verify, .Lfunc_end50-pli_verify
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
	blt r4, r1, .LBB51_5
.LBB51_1:
	add r11, r6, r0
	blt r6, r1, .LBB51_5
.LBB51_2:
	add r14, r4, r0
	bgt r11, r4, .LBB51_5
.LBB51_3:
	add r13, r5, r0
	add r15, r3, r0
	addi r16, r0, 0
	add r12, r0, r0
	add r17, r0, r0
.LBB51_4:
	add r3, r15, r17
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memcmp
	seq r1, r1, r16
	add r12, r12, r1
	addi r17, r17, 1
	add r1, r11, r17
	ble r1, r14, .LBB51_4
.LBB51_5:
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
.Lfunc_end51:
	.size	pli_tally, .Lfunc_end51-pli_tally
                                        # -- End function
	.globl	pli_translate                   # -- Begin function pli_translate
	.p2align	2
	.type	pli_translate,@function
pli_translate:                          # @pli_translate
# %bb.0:
	addi r1, r0, 1
	blt r5, r1, .LBB52_10
.LBB52_1:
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
	jal r0, .LBB52_3
.LBB52_2:
	stb r17+0, r18
	addi r15, r15, -1
	addi r17, r17, 1
	addi r16, r16, 1
	beq r15, r0, .LBB52_9
.LBB52_3:
	ldbu r18, r16+0
	blt r11, r0, .LBB52_7
.LBB52_4:
	add r3, r12, r0
	add r4, r18, r0
	add r5, r11, r0
	jal r31, memchr
	beq r1, r0, .LBB52_2
.LBB52_5:
	sub r1, r1, r12
	blt r1, r0, .LBB52_2
.LBB52_6:
	add r18, r19, r0
	bge r1, r13, .LBB52_2
	jal r0, .LBB52_8
.LBB52_7:
	add r1, r18, r0
	add r18, r19, r0
	bge r1, r13, .LBB52_2
.LBB52_8:
	add r1, r14, r1
	ldbu r18, r1+0
	jal r0, .LBB52_2
.LBB52_9:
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
.LBB52_10:
	jalr r0, r31, 0
.Lfunc_end52:
	.size	pli_translate, .Lfunc_end52-pli_translate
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
	ble r6, r1, .LBB53_4
.LBB53_1:
	beq r11, r0, .LBB53_7
.LBB53_2:
	add r13, r4, r0
	add r14, r3, r0
	add r15, r11, r0
.LBB53_3:
	add r3, r14, r0
	add r4, r13, r0
	add r5, r12, r0
	jal r31, memmove
	addi r15, r15, -1
	add r14, r14, r12
	bne r15, r0, .LBB53_3
	jal r0, .LBB53_7
.LBB53_4:
	lui r1, %hi(.L.str.14)
	addi r1, r1, %lo(.L.str.14)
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
	ble r1, r13, .LBB53_7
.LBB53_5:
	lui r15, %hi(on_st)
	addi r16, r0, 36
.LBB53_6:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB53_6
.LBB53_7:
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
.Lfunc_end53:
	.size	pli_copy, .Lfunc_end53-pli_copy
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
	blt r5, r1, .LBB54_3
.LBB54_1:
	addi r1, r13, -1
	add r3, r12, r0
	add r4, r5, r0
.LBB54_2:
	add r6, r1, r4
	ldbu r6, r6+0
	stb r3+0, r6
	addi r4, r4, -1
	addi r3, r3, 1
	bne r4, r0, .LBB54_2
.LBB54_3:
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
.Lfunc_end54:
	.size	pli_reverse, .Lfunc_end54-pli_reverse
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
	blt r5, r1, .LBB55_6
.LBB55_1:
	add r16, r7, r0
	add r17, r6, r0
	add r18, r0, r0
.LBB55_2:
	add r1, r13, r18
	ldb r4, r1+0
	add r3, r17, r0
	add r5, r16, r0
	jal r31, memchr
	beq r1, r0, .LBB55_5
.LBB55_3:
	addi r18, r18, 1
	bne r12, r18, .LBB55_2
.LBB55_4:
	add r18, r12, r0
.LBB55_5:
	bgt r12, r18, .LBB55_7
	jal r0, .LBB55_10
.LBB55_6:
	add r18, r0, r0
	ble r12, r18, .LBB55_10
.LBB55_7:
	addi r16, r13, -1
.LBB55_8:
	add r1, r16, r12
	ldb r4, r1+0
	add r3, r15, r0
	add r5, r14, r0
	jal r31, memchr
	beq r1, r0, .LBB55_10
.LBB55_9:
	addi r12, r12, -1
	bgt r12, r18, .LBB55_8
.LBB55_10:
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
.Lfunc_end55:
	.size	pli_trim, .Lfunc_end55-pli_trim
                                        # -- End function
	.globl	pli_fill                        # -- Begin function pli_fill
	.p2align	2
	.type	pli_fill,@function
pli_fill:                               # @pli_fill
# %bb.0:
	add r1, r4, r0
	addi r4, r0, 1
	blt r1, r4, .LBB56_2
.LBB56_1:
	add r4, r5, r0
	add r5, r1, r0
	jal r0, memset
.LBB56_2:
	jalr r0, r31, 0
.Lfunc_end56:
	.size	pli_fill, .Lfunc_end56-pli_fill
                                        # -- End function
	.globl	pli_collate                     # -- Begin function pli_collate
	.p2align	2
	.type	pli_collate,@function
pli_collate:                            # @pli_collate
# %bb.0:
	addi r1, r0, 256
	add r4, r0, r0
	add r5, r0, r0
.LBB57_1:
	add r6, r3, r5
	stb r6+0, r4
	addi r5, r5, 1
	addi r4, r4, 1
	bne r5, r1, .LBB57_1
.LBB57_2:
	jalr r0, r31, 0
.Lfunc_end57:
	.size	pli_collate, .Lfunc_end57-pli_collate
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
	lui r5, %hi(.L.str.15)
	addi r5, r5, %lo(.L.str.15)
	addi r3, sp, 36
	addi r4, r0, 32
	jal r31, snprintf
	addi sp, sp, 16
	addi r1, r0, 1
	beq r12, r1, .LBB58_3
.LBB58_1:
	bne r12, r0, .LBB58_4
.LBB58_2:
	addi r1, sp, 20
	addi r4, r1, 2
	addi r5, r0, 6
	jal r0, .LBB58_5
.LBB58_3:
	addi r1, sp, 20
	addi r4, r1, 8
	addi r5, r0, 9
	jal r0, .LBB58_5
.LBB58_4:
	addi r4, sp, 20
	addi r5, r0, 17
.LBB58_5:
	add r3, r11, r0
	jal r31, memcpy
	ldw r12, sp+72
	ldw r11, sp+76
	ldw lr, sp+0
	addi sp, sp, 80
	jalr r0, r31, 0
.Lfunc_end58:
	.size	pli_datetime, .Lfunc_end58-pli_datetime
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
.Lfunc_end59:
	.size	pli_blk_enter, .Lfunc_end59-pli_blk_enter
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
	blt r1, r3, .LBB60_4
.LBB60_1:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB60_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-36
	blt r5, r11, .LBB60_4
.LBB60_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB60_2
.LBB60_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end60:
	.size	pli_blk_exit, .Lfunc_end60-pli_blk_exit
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
	blt r1, r3, .LBB61_4
.LBB61_1:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB61_2:
	ldw r3, r13+%lo(on_st)
	mul r4, r1, r14
	add r5, r3, r4
	ldw r5, r5+-36
	ble r5, r11, .LBB61_4
.LBB61_3:
	addi r1, r1, -1
	stw r12+%lo(on_n), r1
	add r1, r4, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r0, .LBB61_2
.LBB61_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end61:
	.size	pli_blk_resume, .Lfunc_end61-pli_blk_resume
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
	blt r1, r19, .LBB62_7
.LBB62_1:
	addi r4, r0, 36
	ldw r5, r18+%lo(on_st)
	addi r3, r1, 1
	mul r1, r1, r4
	add r1, r1, r5
	addi r1, r1, -16
	jal r0, .LBB62_3
.LBB62_2:
	addi r3, r3, -1
	addi r1, r1, -36
	bleu r3, r19, .LBB62_7
.LBB62_3:
	ldw r4, r1+-20
	bne r4, r15, .LBB62_7
.LBB62_4:
	ldw r4, r1+-16
	bne r4, r19, .LBB62_2
.LBB62_5:
	ldw r4, r1+-12
	bne r4, r16, .LBB62_2
.LBB62_6:
	stw r1+0, r14
	stw r1+4, r13
	stw r1+-8, r11
	jal r0, .LBB62_11
.LBB62_7:
	addi r3, sp, 24
	addi r12, r0, 36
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
	bne r11, r4, .LBB62_10
.LBB62_8:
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
	beq r1, r0, .LBB62_12
.LBB62_9:
	ldw r11, r17+%lo(on_n)
.LBB62_10:
	mul r3, r11, r12
	add r3, r1, r3
	addi r4, sp, 24
	add r5, r12, r0
	jal r31, memcpy
	addi r1, r11, 1
	stw r17+%lo(on_n), r1
.LBB62_11:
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
.LBB62_12:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.25)
	addi r4, r4, %lo(.L.str.25)
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end62:
	.size	pli_on, .Lfunc_end62-pli_on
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
	blt r1, r5, .LBB63_7
.LBB63_1:
	lui r6, %hi(on_st)
	ldw r7, r6+%lo(on_st)
	addi r6, r1, 1
	addi r8, r0, 36
	mul r1, r1, r8
	add r7, r7, r1
	add r8, r0, r0
	jal r0, .LBB63_3
.LBB63_2:
	addi r6, r6, -1
	addi r8, r8, -36
	bleu r6, r5, .LBB63_7
.LBB63_3:
	add r1, r7, r8
	ldw r9, r1+-36
	bne r9, r4, .LBB63_7
.LBB63_4:
	ldw r9, r1+-32
	bne r9, r5, .LBB63_2
.LBB63_5:
	ldw r9, r1+-28
	bne r9, r3, .LBB63_2
.LBB63_6:
	sub r5, r0, r8
	addi r3, r1, -36
	add r4, r1, r0
	jal r31, memmove
	ldw r1, r11+%lo(on_n)
	addi r1, r1, -1
	stw r11+%lo(on_n), r1
.LBB63_7:
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end63:
	.size	pli_revert, .Lfunc_end63-pli_revert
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
	add r15, r9, r0
	add r18, r8, r0
	add r14, r7, r0
	add r16, r6, r0
	add r11, r5, r0
	add r12, r4, r0
	add r17, r3, r0
	addi r3, sp, 28
	addi r13, r0, 36
	add r4, r0, r0
	add r5, r13, r0
	jal r31, memset
	lui r1, %hi(on_serial)
	ldw r3, r1+%lo(on_serial)
	addi r3, r3, 1
	stw r1+%lo(on_serial), r3
	stw sp+28, r3
	addi r1, r0, 2
	stw sp+32, r1
	stw sp+36, r17
	stw sp+44, r12
	beq r18, r0, .LBB64_3
.LBB64_1:
	addi r1, r0, 1
	sgt r1, r15, r1
	sub r1, r0, r1
	xori r3, r15, 1
	and r1, r3, r1
	xori r3, r1, 1
	jal r31, malloc
	stw sp+56, r1
	beq r1, r0, .LBB64_30
.LBB64_2:
	add r3, r1, r0
	add r4, r18, r0
	add r5, r15, r0
	jal r31, memcpy
	stw sp+60, r15
.LBB64_3:
	lui r19, %hi(on_n)
	ldw r15, r19+%lo(on_n)
	lui r1, %hi(on_cap)
	ldw r3, r1+%lo(on_cap)
	lui r20, %hi(on_st)
	ldw r18, r20+%lo(on_st)
	bne r15, r3, .LBB64_6
.LBB64_4:
	addi r3, r0, 0
	seq r3, r15, r3
	slli r4, r15, 1
	sub r3, r0, r3
	xori r5, r4, 32
	and r3, r5, r3
	xor r3, r4, r3
	stw r1+%lo(on_cap), r3
	mul r4, r3, r13
	add r3, r18, r0
	jal r31, realloc
	stw r20+%lo(on_st), r1
	beq r1, r0, .LBB64_36
.LBB64_5:
	add r18, r1, r0
	ldw r15, r19+%lo(on_n)
.LBB64_6:
	mul r22, r15, r13
	add r3, r18, r22
	addi r4, sp, 28
	add r5, r13, r0
	jal r31, memcpy
	addi r1, r15, 1
	stw r19+%lo(on_n), r1
	addi r21, r0, 1
	blt r15, r21, .LBB64_19
.LBB64_7:
	addi r22, r22, -16
	jal r0, .LBB64_9
.LBB64_8:
	addi r1, r1, -1
	addi r22, r22, -36
	bleu r1, r21, .LBB64_19
.LBB64_9:
	add r3, r18, r22
	ldw r4, r3+-16
	bne r4, r21, .LBB64_8
.LBB64_10:
	ldw r4, r3+-12
	bne r4, r17, .LBB64_8
.LBB64_11:
	ldw r1, r3+-8
	andi r3, r1, 1
	beq r3, r0, .LBB64_13
.LBB64_12:
	lui r8, %hi(.L.str.27)
	addi r8, r8, %lo(.L.str.27)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	add r6, r16, r0
	add r7, r14, r0
	jal r31, comment
	ldw r18, r20+%lo(on_st)
	add r1, r18, r22
	ldw r1, r1+-8
.LBB64_13:
	andi r1, r1, 2
	bne r1, r0, .LBB64_19
.LBB64_14:
	addi r1, r0, 8
	beq r17, r1, .LBB64_41
.LBB64_15:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r0
	add r1, r18, r22
	ldw r4, r1+0
	ldw r3, r1+4
	jalr lr, r4, 0
	addi r1, r0, 6
	bgtu r17, r1, .LBB64_27
.LBB64_16:
	sll r1, r21, r17
	andi r1, r1, 92
	beq r1, r0, .LBB64_27
.LBB64_17:
	lui r8, %hi(.L.str.28)
	addi r8, r8, %lo(.L.str.28)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	add r6, r16, r0
	add r7, r14, r0
	jal r31, comment
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB64_35
.LBB64_18:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r12, r0
	add r5, r11, r0
	add r6, r0, r0
	add r7, r0, r0
	jal r31, pli_raise
	jal r0, .LBB64_35
.LBB64_19:
	addi r1, r17, -5
	addi r3, r0, 5
	bgtu r1, r3, .LBB64_26
.LBB64_20:
	slli r1, r1, 2
	lui r3, %hi(.LJTI64_0)
	addi r3, r3, %lo(.LJTI64_0)
	add r1, r3, r1
	ldw r1, r1+0
	jalr r0, r1, 0
.LBB64_21:
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	blt r1, r21, .LBB64_23
.LBB64_22:
	lui r1, %hi(stderr)
	ldw r4, r1+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB64_23:
	lui r13, %hi(stderr)
	ldw r3, r13+%lo(stderr)
	lui r4, %hi(.L.str.31)
	addi r4, r4, %lo(.L.str.31)
	lui r5, %hi(.L.str.37)
	addi r5, r5, %lo(.L.str.37)
	lui r6, %hi(.L.str.43)
	addi r6, r6, %lo(.L.str.43)
	add r7, r11, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r14, r0, .LBB64_25
.LBB64_24:
	ldw r3, r13+%lo(stderr)
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	add r5, r14, r0
	jal r31, fprintf
.LBB64_25:
	ldw r4, r13+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
	jal r0, .LBB64_27
.LBB64_26:
	addi r18, r17, -11
	lui r8, %hi(.L.str.43)
	addi r8, r8, %lo(.L.str.43)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	add r6, r16, r0
	add r7, r14, r0
	jal r31, comment
	addi r1, r0, -10
	bgeu r18, r1, .LBB64_28
.LBB64_27:
	add r1, r15, r0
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
.LBB64_28:
	lui r1, %hi(err_quiet)
	stb r1+%lo(err_quiet), r21
	addi r3, r0, 8
	add r4, r12, r0
	add r5, r11, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r19+%lo(on_n)
	ble r1, r11, .LBB64_27
.LBB64_29:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r13
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r11, .LBB64_29
	jal r0, .LBB64_27
.LBB64_30:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.26)
	addi r4, r4, %lo(.L.str.26)
	jal r0, .LBB64_37
.LBB64_31:
	lui r15, %hi(err_quiet)
	addi r1, r0, 8
	bne r17, r1, .LBB64_33
.LBB64_32:
	ldbu r1, r15+%lo(err_quiet)
	andi r1, r1, 1
	bne r1, r0, .LBB64_34
.LBB64_33:
	lui r8, %hi(.L.str.43)
	addi r8, r8, %lo(.L.str.43)
	add r3, r17, r0
	add r4, r12, r0
	add r5, r11, r0
	add r6, r16, r0
	add r7, r14, r0
	jal r31, comment
.LBB64_34:
	stb r15+%lo(err_quiet), r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	beq r3, r0, .LBB64_38
.LBB64_35:
	jal r31, end_line
	addi r3, r0, 1
	jal r31, exit
.LBB64_36:
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.25)
	addi r4, r4, %lo(.L.str.25)
.LBB64_37:
	jal r31, fprintf
	addi r3, r0, 1
	jal r31, exit
.LBB64_38:
	stb r1+%lo(finishing), r21
	addi r3, r0, 9
	add r4, r12, r0
	add r5, r11, r0
	add r6, r0, r0
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
.LBB64_39:
	ldw r1, r19+%lo(on_n)
	ble r1, r11, .LBB64_35
.LBB64_40:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r13
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	jal r0, .LBB64_39
.LBB64_41:
	add r1, r18, r22
	ldw r4, r1+0
	ldw r3, r1+4
	jalr lr, r4, 0
	jal r0, .LBB64_17
.Lfunc_end64:
	.size	interrupt, .Lfunc_end64-interrupt
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI64_0,@object
.LJTI64_0:
	.word	.LBB64_21
	.word	.LBB64_26
	.word	.LBB64_26
	.word	.LBB64_31
	.word	.LBB64_27
	.word	.LBB64_31
	.size	.LJTI64_0, 24
                                        # -- End function
	.text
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
	addi r1, r0, 1
	bne r3, r1, .LBB65_4
.LBB65_1:
	lui r8, %hi(.L.str.16)
	addi r8, r8, %lo(.L.str.16)
	addi r3, r0, 1
	addi r4, r0, 600
	add r7, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB65_10
.LBB65_2:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB65_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB65_3
	jal r0, .LBB65_10
.LBB65_4:
	addi r1, r3, -1
	addi r4, r0, 9
	bgtu r1, r4, .LBB65_6
.LBB65_5:
	slli r1, r3, 2
	lui r4, %hi(pli_signal.codes)
	addi r4, r4, %lo(pli_signal.codes)
	add r1, r1, r4
	ldw r4, r1+0
	jal r0, .LBB65_7
.LBB65_6:
	addi r4, r0, 500
.LBB65_7:
	add r7, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB65_10
.LBB65_8:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB65_9:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB65_9
.LBB65_10:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end65:
	.size	pli_signal, .Lfunc_end65-pli_signal
                                        # -- End function
	.section	.rodata.cst16,"aM",@progbits,16
	.p2align	2, 0x0                          # -- Begin function pli_fltchk
	.type	.LCPI66_0,@object
.LCPI66_0:
	.quad	0x7fefffffffffffff              # double 1.7976931348623157E+308
	.quad	0x47efffffe0000000              # double 3.4028234663852886E+38
	.size	.LCPI66_0, 16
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
	beq r4, r0, .LBB66_2
.LBB66_1:
	addi r3, sp, 32
	addi r5, r0, 8
	add r4, r11, r0
	jal r31, memcpy
	ldw r5, sp+36
	ldw r4, sp+32
	jal r0, .LBB66_3
.LBB66_2:
	addi r3, sp, 28
	addi r5, r0, 4
	add r4, r11, r0
	jal r31, memcpy
	ldw r1, sp+28
	fcvt.d.s r4, r1
	stw sp+36, r5
	stw sp+32, r4
.LBB66_3:
	feq.d r1, r4, r4
	and r1, r1, r1
	xori r1, r1, 1
	bne r1, r0, .LBB66_11
.LBB66_4:
	addi r1, r0, 0
	seq r1, r12, r1
	sub r1, r0, r1
	andi r1, r1, 8
	lui r3, %hi(.LCPI66_0)
	addi r3, r3, %lo(.LCPI66_0)
	add r1, r3, r1
	ldw r7, r1+4
	ldw r6, r1+0
	flt.d r1, r6, r4
	bne r1, r0, .LBB66_11
.LBB66_5:
	fneg.d r6, r6
	flt.d r1, r4, r6
	xori r1, r1, 1
	beq r1, r0, .LBB66_11
.LBB66_6:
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
	ble r1, r13, .LBB66_9
.LBB66_7:
	lui r15, %hi(on_st)
	addi r16, r0, 36
.LBB66_8:
	addi r3, r1, -1
	stw r14+%lo(on_n), r3
	ldw r3, r15+%lo(on_st)
	mul r1, r1, r16
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r14+%lo(on_n)
	bgt r1, r13, .LBB66_8
.LBB66_9:
	beq r12, r0, .LBB66_14
.LBB66_10:
	stw sp+36, r0
	stw sp+32, r0
	addi r4, sp, 32
	addi r5, r0, 8
	jal r0, .LBB66_15
.LBB66_11:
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
	ble r1, r11, .LBB66_16
.LBB66_12:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB66_13:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB66_13
	jal r0, .LBB66_16
.LBB66_14:
	stw sp+28, r0
	addi r4, sp, 28
	addi r5, r0, 4
.LBB66_15:
	add r3, r11, r0
	jal r31, memcpy
.LBB66_16:
	ldw r16, sp+40
	ldw r15, sp+44
	ldw r14, sp+48
	ldw r13, sp+52
	ldw r12, sp+56
	ldw r11, sp+60
	ldw lr, sp+0
	addi sp, sp, 64
	jalr r0, r31, 0
.Lfunc_end66:
	.size	pli_fltchk, .Lfunc_end66-pli_fltchk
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
	beq r8, r0, .LBB67_4
.LBB67_1:
	addi r3, r3, -1
	addi r10, r0, 1
	add r9, r0, r0
.LBB67_2:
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
	bgtu lr, r10, .LBB67_2
.LBB67_3:
	addi r3, r9, 1
	jal r0, .LBB67_5
.LBB67_4:
	addi r3, r0, 1
.LBB67_5:
	xor r8, r3, r7
	slt r3, r3, r7
	sub r3, r0, r3
	and r3, r8, r3
	xor r3, r7, r3
	stw sp+24, r3
	beq r7, r0, .LBB67_12
.LBB67_6:
	addi r4, r4, 12
	addi r7, r0, 9
	add r8, r3, r0
.LBB67_7:
	ldbu r9, r4+0
	sgtu r10, r9, r7
	sub r10, r0, r10
	and r10, r9, r10
	xor r9, r9, r10
	stb r4+0, r9
	addi r8, r8, -1
	addi r4, r4, 1
	bne r8, r0, .LBB67_7
.LBB67_8:
	addi r4, sp, 20
	addi r4, r4, 11
	addi r7, r0, 1
.LBB67_9:
	add r8, r3, r0
	add r3, r4, r3
	ldbu r3, r3+0
	bne r3, r0, .LBB67_11
.LBB67_10:
	addi r3, r8, -1
	stw sp+24, r3
	bgtu r8, r7, .LBB67_9
	jal r0, .LBB67_12
.LBB67_11:
	add r3, r8, r0
.LBB67_12:
	andi r4, r5, 255
	srli r5, r5, 8
	andi r5, r5, 255
	sub r1, r3, r1
	sub r3, r4, r5
	ble r1, r3, .LBB67_16
.LBB67_13:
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
	ble r1, r11, .LBB67_16
.LBB67_14:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB67_15:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB67_15
.LBB67_16:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end67:
	.size	pli_size_dec, .Lfunc_end67-pli_size_dec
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
	beq r13, r0, .LBB68_3
.LBB68_1:
	srai r1, r13, 31
	xor r3, r13, r1
	sub r3, r3, r1
	addi r1, sp, 20
	addi r1, r1, 12
	lui r4, 838861
	addi r4, r4, -819
	addi r5, r0, 10
	addi r6, r0, 9
.LBB68_2:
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
	bgtu r7, r6, .LBB68_2
.LBB68_3:
	andi r1, r12, 255
	srli r3, r12, 8
	andi r3, r3, 255
	ldw r4, sp+24
	ldw r5, sp+28
	sub r4, r4, r5
	sub r1, r1, r3
	ble r4, r1, .LBB68_7
.LBB68_4:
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
	ble r1, r11, .LBB68_7
.LBB68_5:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB68_6:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB68_6
.LBB68_7:
	ldw r14, sp+112
	ldw r13, sp+116
	ldw r12, sp+120
	ldw r11, sp+124
	ldw lr, sp+0
	addi sp, sp, 128
	jalr r0, r31, 0
.Lfunc_end68:
	.size	pli_size_int, .Lfunc_end68-pli_size_int
                                        # -- End function
	.globl	pli_oncode                      # -- Begin function pli_oncode
	.p2align	2
	.type	pli_oncode,@function
pli_oncode:                             # @pli_oncode
# %bb.0:
	lui r1, %hi(on_n)
	ldw r3, r1+%lo(on_n)
	addi r1, r0, 1
	blt r3, r1, .LBB69_4
.LBB69_1:
	lui r1, %hi(on_st)
	ldw r1, r1+%lo(on_st)
	addi r4, r0, 36
	mul r4, r3, r4
	add r1, r4, r1
	addi r1, r1, -32
	addi r3, r3, 1
	addi r4, r0, 2
.LBB69_2:
	ldw r5, r1+0
	beq r5, r4, .LBB69_5
.LBB69_3:
	addi r1, r1, -36
	addi r3, r3, -1
	bge r3, r4, .LBB69_2
.LBB69_4:
	add r1, r0, r0
	jal r0, .LBB69_6
.LBB69_5:
	ldw r1, r1+12
.LBB69_6:
	jalr r0, r31, 0
.Lfunc_end69:
	.size	pli_oncode, .Lfunc_end69-pli_oncode
                                        # -- End function
	.globl	pli_onsource                    # -- Begin function pli_onsource
	.p2align	2
	.type	pli_onsource,@function
pli_onsource:                           # @pli_onsource
# %bb.0:
	lui r1, %hi(on_n)
	ldw r5, r1+%lo(on_n)
	lui r1, %hi(.L.str.16)
	addi r1, r1, %lo(.L.str.16)
	addi r4, r0, 1
	blt r5, r4, .LBB70_6
.LBB70_1:
	lui r4, %hi(on_st)
	ldw r4, r4+%lo(on_st)
	addi r6, r0, 36
	mul r6, r5, r6
	add r4, r6, r4
	addi r4, r4, -8
	addi r5, r5, 1
	addi r6, r0, 2
.LBB70_2:
	ldw r7, r4+-24
	beq r7, r6, .LBB70_4
.LBB70_3:
	addi r4, r4, -36
	addi r5, r5, -1
	bge r5, r6, .LBB70_2
	jal r0, .LBB70_6
.LBB70_4:
	ldw r5, r4+0
	beq r5, r0, .LBB70_6
.LBB70_5:
	ldw r4, r4+4
	add r1, r5, r0
	jal r0, .LBB70_7
.LBB70_6:
	add r4, r0, r0
.LBB70_7:
	stw r3+0, r4
	jalr r0, r31, 0
.Lfunc_end70:
	.size	pli_onsource, .Lfunc_end70-pli_onsource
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
	addi r14, r0, 36
	blt r7, r6, .LBB71_10
.LBB71_1:
	ldw r1, r13+%lo(on_st)
	mul r8, r7, r14
	add r1, r8, r1
	addi r1, r1, -8
	addi r7, r7, 1
	addi r8, r0, 2
.LBB71_2:
	ldw r9, r1+-24
	beq r9, r8, .LBB71_4
.LBB71_3:
	addi r1, r1, -36
	addi r7, r7, -1
	bge r7, r8, .LBB71_2
	jal r0, .LBB71_10
.LBB71_4:
	ldw r7, r1+0
	beq r7, r0, .LBB71_10
.LBB71_5:
	ldw r5, r1+4
	blt r5, r6, .LBB71_12
.LBB71_6:
	addi r5, r0, 32
	add r6, r0, r0
	jal r0, .LBB71_8
.LBB71_7:
	ldw r8, r1+0
	add r8, r8, r6
	stb r8+0, r7
	addi r6, r6, 1
	ldw r7, r1+4
	bge r6, r7, .LBB71_12
.LBB71_8:
	add r7, r5, r0
	bge r6, r4, .LBB71_7
.LBB71_9:
	add r7, r3, r6
	ldbu r7, r7+0
	jal r0, .LBB71_7
.LBB71_10:
	lui r7, %hi(.L.str.17)
	addi r7, r7, %lo(.L.str.17)
	lui r1, 1
	addi r4, r1, -298
	addi r3, r0, 8
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB71_12
.LBB71_11:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB71_11
.LBB71_12:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end71:
	.size	pli_onsource_set, .Lfunc_end71-pli_onsource_set
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	jalr r0, r31, 0
.Lfunc_end72:
	.size	pli_start, .Lfunc_end72-pli_start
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
	blt r1, r3, .LBB73_2
.LBB73_1:
	ldw r4, r11+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r12+%lo(pli_sysprint), r0
	lui r1, %hi(pli_sysprint+4)
	ldw r3, r1+%lo(pli_sysprint+4)
	addi r3, r3, 1
	stw r1+%lo(pli_sysprint+4), r3
.LBB73_2:
	ldw r3, r11+%lo(stdout)
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end73:
	.size	pli_finish, .Lfunc_end73-pli_finish
                                        # -- End function
	.p2align	2                               # -- Begin function end_line
	.type	end_line,@function
end_line:                               # @end_line
# %bb.0:
	addi sp, sp, -32
	stw sp+0, lr
	stw sp+28, r11
	stw sp+24, r12
	lui r12, %hi(pli_sysprint)
	ldw r1, r12+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r11, %hi(stdout)
	blt r1, r3, .LBB74_2
.LBB74_1:
	ldw r4, r11+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r12+%lo(pli_sysprint), r0
	lui r1, %hi(pli_sysprint+4)
	ldw r3, r1+%lo(pli_sysprint+4)
	addi r3, r3, 1
	stw r1+%lo(pli_sysprint+4), r3
.LBB74_2:
	ldw r3, r11+%lo(stdout)
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end74:
	.size	end_line, .Lfunc_end74-end_line
                                        # -- End function
	.globl	pli_end_main                    # -- Begin function pli_end_main
	.p2align	2
	.type	pli_end_main,@function
pli_end_main:                           # @pli_end_main
# %bb.0:
	add r5, r3, r0
	lui r1, %hi(finishing)
	ldbu r3, r1+%lo(finishing)
	bne r3, r0, .LBB75_5
.LBB75_1:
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
	ble r1, r11, .LBB75_4
.LBB75_2:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB75_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB75_3
.LBB75_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
.LBB75_5:
	jalr r0, r31, 0
.Lfunc_end75:
	.size	pli_end_main, .Lfunc_end75-pli_end_main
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
	bne r3, r0, .LBB76_4
.LBB76_1:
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
	ble r1, r11, .LBB76_4
.LBB76_2:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB76_3:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB76_3
.LBB76_4:
	jal r31, end_line
	add r3, r0, r0
	jal r31, exit
.Lfunc_end76:
	.size	pli_stop, .Lfunc_end76-pli_stop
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
	bne r1, r0, .LBB77_4
.LBB77_1:
	lui r7, %hi(.L.str.18)
	addi r7, r7, %lo(.L.str.18)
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
	ble r1, r12, .LBB77_4
.LBB77_2:
	lui r14, %hi(on_st)
	addi r15, r0, 36
.LBB77_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB77_3
.LBB77_4:
	add r1, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end77:
	.size	pli_alloc, .Lfunc_end77-pli_alloc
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
	bne r3, r0, .LBB78_4
.LBB78_1:
	add r5, r4, r0
	lui r7, %hi(.L.str.19)
	addi r7, r7, %lo(.L.str.19)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r12, r1, r0
	lui r13, %hi(on_n)
	ldw r1, r13+%lo(on_n)
	ble r1, r12, .LBB78_4
.LBB78_2:
	lui r14, %hi(on_st)
	addi r15, r0, 36
.LBB78_3:
	addi r3, r1, -1
	stw r13+%lo(on_n), r3
	ldw r3, r14+%lo(on_st)
	mul r1, r1, r15
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r13+%lo(on_n)
	bgt r1, r12, .LBB78_3
.LBB78_4:
	add r3, r11, r0
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jal r0, free
.Lfunc_end78:
	.size	pli_free, .Lfunc_end78-pli_free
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
	ble r3, r4, .LBB79_5
.LBB79_1:
	add r12, r5, r0
	lui r13, %hi(.L.str.20)
	addi r13, r13, %lo(.L.str.20)
	addi r14, r0, 7
	addi r15, r0, 360
	lui r19, %hi(on_n)
	lui r20, %hi(on_st)
	addi r21, r0, 36
	jal r0, .LBB79_3
.LBB79_2:
	ldw r1, r11+4
	addi r1, r1, 3
	and r1, r1, r18
	add r3, r1, r17
	ldw r4, r11+0
	ble r3, r4, .LBB79_5
.LBB79_3:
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
	ble r1, r16, .LBB79_2
.LBB79_4:
	addi r3, r1, -1
	stw r19+%lo(on_n), r3
	ldw r3, r20+%lo(on_st)
	mul r1, r1, r21
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r19+%lo(on_n)
	bgt r1, r16, .LBB79_4
	jal r0, .LBB79_2
.LBB79_5:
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
.Lfunc_end79:
	.size	pli_area_alloc, .Lfunc_end79-pli_area_alloc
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
	blt r14, r0, .LBB80_2
.LBB80_1:
	ldw r1, r11+0
	blt r14, r1, .LBB80_5
.LBB80_2:
	lui r7, %hi(.L.str.21)
	addi r7, r7, %lo(.L.str.21)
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
	ble r1, r13, .LBB80_5
.LBB80_3:
	lui r16, %hi(on_st)
	addi r17, r0, 36
.LBB80_4:
	addi r3, r1, -1
	stw r15+%lo(on_n), r3
	ldw r3, r16+%lo(on_st)
	mul r1, r1, r17
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r15+%lo(on_n)
	bgt r1, r13, .LBB80_4
.LBB80_5:
	add r1, r14, r12
	ldw r3, r11+4
	blt r1, r3, .LBB80_7
.LBB80_6:
	stw r11+4, r14
.LBB80_7:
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
	.size	pli_area_free, .Lfunc_end80-pli_area_free
                                        # -- End function
	.globl	pli_area_init                   # -- Begin function pli_area_init
	.p2align	2
	.type	pli_area_init,@function
pli_area_init:                          # @pli_area_init
# %bb.0:
	stw r3+0, r4
	stw r3+4, r0
	jalr r0, r31, 0
.Lfunc_end81:
	.size	pli_area_init, .Lfunc_end81-pli_area_init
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
	ble r5, r1, .LBB82_5
.LBB82_1:
	lui r14, %hi(.L.str.22)
	addi r14, r14, %lo(.L.str.22)
	addi r15, r0, 7
	addi r16, r0, 361
	lui r18, %hi(on_n)
	lui r19, %hi(on_st)
	addi r20, r0, 36
	jal r0, .LBB82_3
.LBB82_2:
	ldw r5, r12+4
	ldw r1, r11+0
	ble r5, r1, .LBB82_5
.LBB82_3:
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
	ble r1, r17, .LBB82_2
.LBB82_4:
	addi r3, r1, -1
	stw r18+%lo(on_n), r3
	ldw r3, r19+%lo(on_st)
	mul r1, r1, r20
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r18+%lo(on_n)
	bgt r1, r17, .LBB82_4
	jal r0, .LBB82_2
.LBB82_5:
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
.Lfunc_end82:
	.size	pli_area_copy, .Lfunc_end82-pli_area_copy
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
	lui r7, %hi(.L.str.23)
	addi r7, r7, %lo(.L.str.23)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB83_3
.LBB83_1:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB83_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB83_2
.LBB83_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end83:
	.size	pli_select_error, .Lfunc_end83-pli_select_error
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
	lui r7, %hi(.L.str.24)
	addi r7, r7, %lo(.L.str.24)
	addi r3, r0, 8
	addi r4, r0, 3
	add r6, r0, r0
	add r8, r0, r0
	add r9, r0, r0
	jal r31, interrupt
	add r11, r1, r0
	lui r12, %hi(on_n)
	ldw r1, r12+%lo(on_n)
	ble r1, r11, .LBB84_3
.LBB84_1:
	lui r13, %hi(on_st)
	addi r14, r0, 36
.LBB84_2:
	addi r3, r1, -1
	stw r12+%lo(on_n), r3
	ldw r3, r13+%lo(on_st)
	mul r1, r1, r14
	add r1, r1, r3
	ldw r3, r1+-8
	jal r31, free
	ldw r1, r12+%lo(on_n)
	bgt r1, r11, .LBB84_2
.LBB84_3:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end84:
	.size	pli_no_return, .Lfunc_end84-pli_no_return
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
	blt r1, r3, .LBB85_6
.LBB85_1:
	ldw r1, r11+20
	beq r1, r0, .LBB85_4
.LBB85_2:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB85_4
.LBB85_3:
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
	jal r0, .LBB85_5
.LBB85_4:
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 4
.LBB85_5:
	add r1, r11, r1
	ldw r3, r1+0
	addi r3, r3, 1
	stw r1+0, r3
.LBB85_6:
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
.Lfunc_end85:
	.size	out_symbol, .Lfunc_end85-out_symbol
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
	blt r14, r15, .LBB86_38
.LBB86_1:
	add r13, r6, r0
	addi r16, r5, 12
	addi r17, r1, 12
	addi r18, r6, 12
	addi r1, sp, 28
	addi r19, r1, 12
	addi r20, r12, 12
	addi r21, r1, 11
	add r1, r0, r0
	jal r0, .LBB86_3
.LBB86_2:
	add r3, r20, r14
	stb r3+0, r25
	ble r22, r15, .LBB86_34
.LBB86_3:
	add r22, r14, r0
	addi r14, r14, -1
	add r3, r16, r14
	blt r1, r15, .LBB86_6
.LBB86_4:
	add r4, r1, r0
	addi r1, sp, 120
	add r1, r1, r4
	ldbu r5, r1+11
	stb r1+12, r5
	addi r1, r4, -1
	bgtu r4, r15, .LBB86_4
.LBB86_5:
	ldw r1, sp+124
	jal r0, .LBB86_7
.LBB86_6:
	ldbu r4, r3+0
	beq r4, r0, .LBB86_15
.LBB86_7:
	ldbu r3, r3+0
	stb sp+132, r3
	addi r3, r1, 1
	stw sp+124, r3
	blt r1, r0, .LBB86_12
.LBB86_8:
	add r3, r17, r1
	ldbu r3, r3+0
	bne r3, r0, .LBB86_11
.LBB86_9:
	stw sp+124, r1
	addi r3, r1, -1
	addi r4, r1, 1
	add r1, r3, r0
	bgtu r4, r15, .LBB86_8
.LBB86_10:
	addi r1, r3, 1
	jal r0, .LBB86_14
.LBB86_11:
	addi r1, r1, 1
	jal r0, .LBB86_15
.LBB86_12:
	add r1, r3, r0
	bne r3, r0, .LBB86_15
.LBB86_13:
	add r1, r0, r0
.LBB86_14:
	stw sp+120, r0
.LBB86_15:
	ldw r23, r13+4
	addi r24, r23, 11
	add r25, r0, r0
	jal r0, .LBB86_18
.LBB86_16:
	stw sp+28, r0
.LBB86_17:
	addi r3, sp, 120
	addi r4, sp, 28
	addi r5, r0, 92
	jal r31, memcpy
	stw sp+128, r0
	addi r25, r25, 1
	ldw r1, sp+124
.LBB86_18:
	bne r1, r23, .LBB86_22
.LBB86_19:
	add r3, r24, r0
	blt r23, r15, .LBB86_24
.LBB86_20:
	addi r4, sp, 120
	add r4, r4, r3
	ldbu r4, r4+0
	add r5, r13, r3
	ldbu r5, r5+0
	bne r4, r5, .LBB86_23
.LBB86_21:
	addi r4, r3, -1
	addi r5, r3, -11
	addi r6, r0, 2
	add r3, r4, r0
	bge r5, r6, .LBB86_20
	jal r0, .LBB86_24
.LBB86_22:
	bge r1, r23, .LBB86_24
	jal r0, .LBB86_2
.LBB86_23:
	bltu r4, r5, .LBB86_2
.LBB86_24:
	blt r1, r15, .LBB86_33
.LBB86_25:
	add r4, r0, r0
	add r3, r0, r0
	jal r0, .LBB86_28
.LBB86_26:
	add r5, r18, r3
	ldbu r5, r5+0
.LBB86_27:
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
	beq r1, r3, .LBB86_30
.LBB86_28:
	blt r3, r23, .LBB86_26
.LBB86_29:
	add r5, r0, r0
	jal r0, .LBB86_27
.LBB86_30:
	stw sp+32, r1
.LBB86_31:
	add r3, r1, r0
	add r1, r21, r1
	ldbu r1, r1+0
	bne r1, r0, .LBB86_17
.LBB86_32:
	addi r1, r3, -1
	stw sp+32, r1
	bgtu r3, r15, .LBB86_31
	jal r0, .LBB86_16
.LBB86_33:
	stw sp+32, r1
	bne r1, r0, .LBB86_17
	jal r0, .LBB86_16
.LBB86_34:
	ldw r14, r12+4
	blt r14, r15, .LBB86_38
.LBB86_35:
	addi r1, r12, 11
.LBB86_36:
	add r4, r1, r14
	ldbu r4, r4+0
	bne r4, r0, .LBB86_40
.LBB86_37:
	add r3, r14, r0
	addi r14, r14, -1
	stw r12+4, r14
	bgtu r3, r15, .LBB86_36
	jal r0, .LBB86_39
.LBB86_38:
	bne r14, r0, .LBB86_40
.LBB86_39:
	stw r12+0, r0
.LBB86_40:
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
.Lfunc_end86:
	.size	mag_divmod, .Lfunc_end86-mag_divmod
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
	add r13, r8, r0
	add r11, r7, r0
	add r15, r6, r0
	add r14, r5, r0
	add r12, r4, r0
	add r16, r3, r0
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(pli_sysprint)
	ldw r1, r1+%lo(pli_sysprint)
	addi r3, r0, 1
	lui r17, %hi(stderr)
	blt r1, r3, .LBB87_2
.LBB87_1:
	ldw r4, r17+%lo(stderr)
	addi r3, r0, 10
	jal r31, fputc
.LBB87_2:
	addi r1, r16, -11
	ldw r3, r17+%lo(stderr)
	addi r4, r0, -11
	bgtu r1, r4, .LBB87_4
.LBB87_3:
	addi r1, r0, 0
	seq r1, r15, r1
	lui r4, %hi(.L.str.30)
	addi r4, r4, %lo(.L.str.30)
	xor r4, r4, r15
	sub r1, r0, r1
	and r1, r4, r1
	xor r5, r15, r1
	lui r4, %hi(.L.str.29)
	addi r4, r4, %lo(.L.str.29)
	jal r0, .LBB87_5
.LBB87_4:
	slli r1, r16, 2
	lui r4, %hi(cond_names)
	addi r4, r4, %lo(cond_names)
	add r1, r1, r4
	ldw r5, r1+0
	lui r4, %hi(.L.str.31)
	addi r4, r4, %lo(.L.str.31)
.LBB87_5:
	add r6, r13, r0
	add r7, r14, r0
	add r8, r12, r0
	jal r31, fprintf
	beq r11, r0, .LBB87_7
.LBB87_6:
	ldw r3, r17+%lo(stderr)
	lui r4, %hi(.L.str.32)
	addi r4, r4, %lo(.L.str.32)
	add r5, r11, r0
	jal r31, fprintf
.LBB87_7:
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
.Lfunc_end87:
	.size	comment, .Lfunc_end87-comment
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
	.asciz	"COPY with a negative count"
	.size	.L.str.14, 27

	.type	.L.str.15,@object               # @.str.15
.L.str.15:
	.asciz	"%04d%02d%02d%02d%02d%02d%03d"
	.size	.L.str.15, 29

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

	.type	.L.str.16,@object               # @.str.16
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.16:
	.zero	1
	.size	.L.str.16, 1

	.type	.L.str.17,@object               # @.str.17
.L.str.17:
	.asciz	"ONSOURCE assigned outside an ON-unit for CONVERSION"
	.size	.L.str.17, 52

	.type	finishing,@object               # @finishing
	.local	finishing
	.comm	finishing,1,4
	.type	.L.str.18,@object               # @.str.18
.L.str.18:
	.asciz	"no storage for ALLOCATE"
	.size	.L.str.18, 24

	.type	.L.str.19,@object               # @.str.19
.L.str.19:
	.asciz	"FREE of the null pointer"
	.size	.L.str.19, 25

	.type	.L.str.20,@object               # @.str.20
.L.str.20:
	.asciz	"the area is full"
	.size	.L.str.20, 17

	.type	.L.str.21,@object               # @.str.21
.L.str.21:
	.asciz	"FREE IN an area the generation is not in"
	.size	.L.str.21, 41

	.type	.L.str.22,@object               # @.str.22
.L.str.22:
	.asciz	"the target area is too small"
	.size	.L.str.22, 29

	.type	.L.str.23,@object               # @.str.23
.L.str.23:
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str.23, 54

	.type	.L.str.24,@object               # @.str.24
.L.str.24:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.24, 44

	.type	on_cap,@object                  # @on_cap
	.local	on_cap
	.comm	on_cap,4,4
	.type	.L.str.25,@object               # @.str.25
.L.str.25:
	.asciz	"pli: no storage for ON-units\n"
	.size	.L.str.25, 30

	.type	.L.str.26,@object               # @.str.26
.L.str.26:
	.asciz	"pli: no storage for ONSOURCE\n"
	.size	.L.str.26, 30

	.type	.L.str.27,@object               # @.str.27
.L.str.27:
	.asciz	"SNAP"
	.size	.L.str.27, 5

	.type	err_quiet,@object               # @err_quiet
	.local	err_quiet
	.comm	err_quiet,1,4
	.type	.L.str.28,@object               # @.str.28
.L.str.28:
	.asciz	"ON-unit returned normally (G 6.5.3 Step 4)"
	.size	.L.str.28, 43

	.type	.L.str.29,@object               # @.str.29
.L.str.29:
	.asciz	"pli: CONDITION(%s) %s at line %d (ONCODE %d)"
	.size	.L.str.29, 45

	.type	.L.str.30,@object               # @.str.30
.L.str.30:
	.asciz	"?"
	.size	.L.str.30, 2

	.type	.L.str.31,@object               # @.str.31
.L.str.31:
	.asciz	"pli: %s %s at line %d (ONCODE %d)"
	.size	.L.str.31, 34

	.type	cond_names,@object              # @cond_names
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
cond_names:
	.word	.L.str.30
	.word	.L.str.33
	.word	.L.str.34
	.word	.L.str.35
	.word	.L.str.36
	.word	.L.str.37
	.word	.L.str.38
	.word	.L.str.39
	.word	.L.str.40
	.word	.L.str.41
	.word	.L.str.42
	.size	cond_names, 44

	.type	.L.str.32,@object               # @.str.32
	.section	.rodata.str1.1,"aMS",@progbits,1
.L.str.32:
	.asciz	": %s"
	.size	.L.str.32, 5

	.type	.L.str.33,@object               # @.str.33
.L.str.33:
	.asciz	"CONVERSION"
	.size	.L.str.33, 11

	.type	.L.str.34,@object               # @.str.34
.L.str.34:
	.asciz	"FIXEDOVERFLOW"
	.size	.L.str.34, 14

	.type	.L.str.35,@object               # @.str.35
.L.str.35:
	.asciz	"OVERFLOW"
	.size	.L.str.35, 9

	.type	.L.str.36,@object               # @.str.36
.L.str.36:
	.asciz	"SIZE"
	.size	.L.str.36, 5

	.type	.L.str.37,@object               # @.str.37
.L.str.37:
	.asciz	"UNDERFLOW"
	.size	.L.str.37, 10

	.type	.L.str.38,@object               # @.str.38
.L.str.38:
	.asciz	"ZERODIVIDE"
	.size	.L.str.38, 11

	.type	.L.str.39,@object               # @.str.39
.L.str.39:
	.asciz	"AREA"
	.size	.L.str.39, 5

	.type	.L.str.40,@object               # @.str.40
.L.str.40:
	.asciz	"ERROR"
	.size	.L.str.40, 6

	.type	.L.str.41,@object               # @.str.41
.L.str.41:
	.asciz	"FINISH"
	.size	.L.str.41, 7

	.type	.L.str.42,@object               # @.str.42
.L.str.42:
	.asciz	"STORAGE"
	.size	.L.str.42, 8

	.type	.L.str.43,@object               # @.str.43
.L.str.43:
	.asciz	"condition raised"
	.size	.L.str.43, 17

	.type	conv_retry.buf,@object          # @conv_retry.buf
	.local	conv_retry.buf
	.comm	conv_retry.buf,4,4
	.type	.L.str.44,@object               # @.str.44
.L.str.44:
	.asciz	"a character string that is not a number"
	.size	.L.str.44, 40

	.type	.L.str.45,@object               # @.str.45
.L.str.45:
	.asciz	"the ON-unit for CONVERSION returned with ONSOURCE as it was"
	.size	.L.str.45, 60

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
