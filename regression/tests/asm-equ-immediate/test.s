# An .equ constant as an instruction's immediate (2026-12-13).
# slow32asm gave every bare symbol in an instruction a REL_32, and the
# linker wrote the constant over the whole instruction: `addi r5, r0, N`
# became the word 5, `sll r0, r0, r0`, and the program went on without a
# word.  The constant is folded in now, bare or under %hi and %lo.
# Prints the five values as digits: 5 7 3 9 1, then a newline.
	.text
	.globl main
	.equ N, 5
	.equ BIG, 0x12345FFF
	.p2align 2
main:
	addi r5, r0, N          # 5
	addi r6, r0, 48
	add r6, r6, r5
	debug r6
	addi r5, r0, N+2        # 7
	addi r6, r0, 48
	add r6, r6, r5
	debug r6
	lui r7, %hi(BIG)        # 0x12346
	addi r7, r7, %lo(BIG)   # -1: 0x12345FFF
	lui r8, 0x12346
	addi r8, r8, -1
	sub r5, r7, r8          # 0 if right
	addi r5, r5, 3          # 3
	addi r6, r0, 48
	add r6, r6, r5
	debug r6
	addi sp, sp, -16
	addi r5, r0, 9
	stw sp+N, r5            # an .equ as a store's offset
	ldw r5, sp+5            # 9
	addi sp, sp, 16
	addi r6, r0, 48
	add r6, r6, r5
	debug r6
	lui r5, N               # 0x5000
	srli r5, r5, 12
	addi r5, r5, -4         # 1
	addi r6, r0, 48
	add r6, r6, r5
	debug r6
	addi r6, r0, 10
	debug r6
	addi r1, r0, 0
	jalr r0, r31, 0
