# The runtime's llvm.smax.i32, llvm.smin.i32, llvm.umax.i32 and
# llvm.umin.i32 (runtime/intrinsics.s) compared into r11, which the
# calling convention makes callee-saved, and never restored it.  clang
# expands those intrinsics inline (an asm label of that name included),
# so only assembly reaches the routines.  Each call here must give its
# answer in r1 and leave r11 as it was; a letter names the first failure.
	.text
	.globl main
	.p2align 2
main:
	lui r11, 0x12345
	addi r11, r11, 0x678       # r11 = 0x12345678, must survive
	add r20, r11, r0

	addi r3, r0, 5
	addi r4, r0, -3
	jal lr, llvm.smax.i32
	addi r5, r0, 5
	addi r6, r0, 0x41          # 'A': smax wrong
	bne r1, r5, fail
	addi r6, r0, 0x42          # 'B': smax lost r11
	bne r11, r20, fail

	addi r3, r0, 5
	addi r4, r0, -3
	jal lr, llvm.smin.i32
	addi r5, r0, -3
	addi r6, r0, 0x43          # 'C'
	bne r1, r5, fail
	addi r6, r0, 0x44          # 'D'
	bne r11, r20, fail

	addi r3, r0, 1
	addi r4, r0, -1            # 0xffffffff unsigned
	jal lr, llvm.umax.i32
	addi r5, r0, -1
	addi r6, r0, 0x45          # 'E'
	bne r1, r5, fail
	addi r6, r0, 0x46          # 'F'
	bne r11, r20, fail

	addi r3, r0, 1
	addi r4, r0, -1
	jal lr, llvm.umin.i32
	addi r5, r0, 1
	addi r6, r0, 0x47          # 'G'
	bne r1, r5, fail
	addi r6, r0, 0x48          # 'H'
	bne r11, r20, fail

	addi r6, r0, 0x4F          # 'O'
	debug r6
	addi r6, r0, 0x4B          # 'K'
	debug r6
	addi r6, r0, 10
	debug r6
	halt

fail:
	debug r6
	addi r6, r0, 10
	debug r6
	halt
