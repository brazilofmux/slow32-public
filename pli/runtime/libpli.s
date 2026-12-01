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
	blt r14, r1, .LBB10_2
.LBB10_1:
	add r3, r12, r0
	add r4, r5, r0
	add r5, r14, r0
	jal r31, memmove
.LBB10_2:
	bge r13, r11, .LBB10_4
.LBB10_3:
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
.LBB10_4:
	ldw r14, sp+16
	ldw r13, sp+20
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end10:
	.size	pli_cmove, .Lfunc_end10-pli_cmove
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
	blt r1, r4, .LBB11_2
.LBB11_1:
	addi r1, r3, 2
	add r12, r3, r0
	add r3, r1, r0
	add r4, r5, r0
	add r5, r11, r0
	jal r31, memmove
	add r3, r12, r0
.LBB11_2:
	sth sp+20, r11
	addi r4, sp, 20
	addi r5, r0, 2
	jal r31, memcpy
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jalr r0, r31, 0
.Lfunc_end11:
	.size	pli_vmove, .Lfunc_end11-pli_vmove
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
	blt r5, r15, .LBB12_2
.LBB12_1:
	add r3, r14, r0
	add r5, r12, r0
	jal r31, memmove
.LBB12_2:
	blt r11, r15, .LBB12_4
.LBB12_3:
	add r3, r14, r12
	add r4, r13, r0
	add r5, r11, r0
	jal r31, memmove
.LBB12_4:
	add r1, r11, r12
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
	jalr r0, r31, 0
.Lfunc_end12:
	.size	pli_cat, .Lfunc_end12-pli_cat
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
	blt r1, r7, .LBB13_8
.LBB13_1:
	addi r7, r0, 32
	add r8, r0, r0
.LBB13_2:
	add r9, r7, r0
	bge r8, r4, .LBB13_5
.LBB13_3:
	add r9, r3, r8
	ldbu r9, r9+0
	add r10, r7, r0
	blt r8, r6, .LBB13_6
.LBB13_4:
	beq r9, r10, .LBB13_7
	jal r0, .LBB13_9
.LBB13_5:
	add r10, r7, r0
	bge r8, r6, .LBB13_4
.LBB13_6:
	add r10, r5, r8
	ldbu r10, r10+0
	bne r9, r10, .LBB13_9
.LBB13_7:
	addi r8, r8, 1
	bne r1, r8, .LBB13_2
.LBB13_8:
	add r1, r0, r0
	jal r0, .LBB13_10
.LBB13_9:
	sltu r1, r9, r10
	sub r1, r0, r1
	ori  r1, r1, 1
.LBB13_10:
	jalr r0, r31, 0
.Lfunc_end13:
	.size	pli_ccmp, .Lfunc_end13-pli_ccmp
                                        # -- End function
	.globl	pli_index                       # -- Begin function pli_index
	.p2align	2
	.type	pli_index,@function
pli_index:                              # @pli_index
# %bb.0:
	add r1, r0, r0
	bgt r6, r4, .LBB14_9
.LBB14_1:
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
	blt r4, r3, .LBB14_8
.LBB14_2:
	add r11, r6, r0
	blt r6, r3, .LBB14_8
.LBB14_3:
	add r12, r5, r0
	add r15, r0, r0
.LBB14_4:
	add r3, r14, r15
	add r4, r12, r0
	add r5, r11, r0
	jal r31, memcmp
	beq r1, r0, .LBB14_7
.LBB14_5:
	addi r15, r15, 1
	add r1, r11, r15
	ble r1, r13, .LBB14_4
.LBB14_6:
	add r1, r0, r0
	jal r0, .LBB14_8
.LBB14_7:
	addi r1, r15, 1
.LBB14_8:
	ldw r15, sp+28
	ldw r14, sp+32
	ldw r13, sp+36
	ldw r12, sp+40
	ldw r11, sp+44
	ldw lr, sp+0
	addi sp, sp, 48
.LBB14_9:
	jalr r0, r31, 0
.Lfunc_end14:
	.size	pli_index, .Lfunc_end14-pli_index
                                        # -- End function
	.globl	pli_start                       # -- Begin function pli_start
	.p2align	2
	.type	pli_start,@function
pli_start:                              # @pli_start
# %bb.0:
	jalr r0, r31, 0
.Lfunc_end15:
	.size	pli_start, .Lfunc_end15-pli_start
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
	blt r1, r3, .LBB16_2
.LBB16_1:
	ldw r4, r11+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r12+%lo(pli_sysprint), r0
	lui r1, %hi(pli_sysprint+4)
	ldw r3, r1+%lo(pli_sysprint+4)
	addi r3, r3, 1
	stw r1+%lo(pli_sysprint+4), r3
.LBB16_2:
	ldw r3, r11+%lo(stdout)
	ldw r12, sp+24
	ldw r11, sp+28
	ldw lr, sp+0
	addi sp, sp, 32
	jal r0, fflush
.Lfunc_end16:
	.size	pli_finish, .Lfunc_end16-pli_finish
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
.Lfunc_end17:
	.size	pli_stop, .Lfunc_end17-pli_stop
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
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.2)
	addi r4, r4, %lo(.L.str.2)
	lui r5, %hi(.L.str)
	addi r5, r5, %lo(.L.str)
	add r6, r11, r0
	jal r31, fprintf
	jal r31, pli_finish
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end18:
	.size	pli_select_error, .Lfunc_end18-pli_select_error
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
	lui r1, %hi(stdout)
	ldw r3, r1+%lo(stdout)
	jal r31, fflush
	lui r1, %hi(stderr)
	ldw r3, r1+%lo(stderr)
	lui r4, %hi(.L.str.2)
	addi r4, r4, %lo(.L.str.2)
	lui r5, %hi(.L.str.1)
	addi r5, r5, %lo(.L.str.1)
	add r6, r11, r0
	jal r31, fprintf
	jal r31, pli_finish
	addi r3, r0, 1
	jal r31, exit
.Lfunc_end19:
	.size	pli_no_return, .Lfunc_end19-pli_no_return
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
	blt r1, r3, .LBB20_6
.LBB20_1:
	ldw r1, r11+20
	beq r1, r0, .LBB20_4
.LBB20_2:
	ldw r1, r11+4
	ldw r3, r11+16
	bne r1, r3, .LBB20_4
.LBB20_3:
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
	jal r0, .LBB20_5
.LBB20_4:
	ldw r4, r13+%lo(stdout)
	addi r3, r0, 10
	jal r31, putc
	stw r11+0, r0
	addi r1, r0, 4
.LBB20_5:
	add r1, r11, r1
	ldw r3, r1+0
	addi r3, r3, 1
	stw r1+0, r3
.LBB20_6:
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
.Lfunc_end20:
	.size	out_symbol, .Lfunc_end20-out_symbol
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
	.asciz	"no WHEN of the SELECT applies and it has no OTHERWISE"
	.size	.L.str, 54

	.type	.L.str.1,@object                # @.str.1
.L.str.1:
	.asciz	"the END of a function procedure was reached"
	.size	.L.str.1, 44

	.type	.L.str.2,@object                # @.str.2
.L.str.2:
	.asciz	"pli: ERROR condition raised: %s (line %d)\n"
	.size	.L.str.2, 43

	.ident	"clang version 24.0.0git (https://github.com/llvm/llvm-project.git 77f07727152e39f179dfe39786aa3bcae0860790)"
	.section	".note.GNU-stack","",@progbits
