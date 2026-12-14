# Symbol directives that name a list: every name is exported, not only
# the first.  Before 2026-12-14 both assemblers took the first and left
# the rest local, and this test's link failed with "seven" and "eight"
# undefined.  main is in caller.c.
        .text
        .globl  six, seven, eight
        .weak   nine, ten
six:    addi    r1, r0, 6
        jalr    r0, lr, 0
seven:  addi    r1, r0, 7
        jalr    r0, lr, 0
eight:  addi    r1, r0, 8
        jalr    r0, lr, 0
nine:   addi    r1, r0, 9
        jalr    r0, lr, 0
ten:    addi    r1, r0, 10
        jalr    r0, lr, 0
