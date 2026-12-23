# DBT-47: a select (setcc, 0 - c, and, xor) in a loop, its compare's operand
# r1 defined before the loop and written again in it.  The x86-64 translator
# made the operand again from the def before the loop, on every turn.
    .text
    .globl main
    .p2align 2
main:
    addi r5, r0, 5
    addi r7, r0, 3
    addi r4, r0, 64
    addi r12, r0, 0
    addi r1, r5, -4
    addi r11, r0, 4
loop:
    sle r10, r7, r1         # 3 <= r1: 1 the first turn, then what xor left
    xor r1, r10, r4
    sub r9, r0, r10
    and r1, r9, r1
    xor r6, r1, r4          # r10 ? r10 : 64
    slli r12, r12, 1
    slti r8, r6, 64
    or r12, r12, r8
    addi r1, r6, 0
    addi r11, r11, -1
    bne r11, r0, loop
    # r6: 64, 1, 64, 1; r12 = 0101b
    addi r3, r12, 48
    debug r3
    addi r3, r0, 10
    debug r3
    addi r1, r0, 0
    halt
