# Functions that do not keep C's calling convention, or whose shape a C
# compiler does not write (tests/ftier-conv.c calls them,
# tools/dbt/ftier-test.sh runs it): the function tier takes them, and their
# callers must not count on what they do not keep.
	.text

# priv(a, b): r1 = the sum of a..a+7 with b, and two more answers in r11 and
# r12, as the kit's 64-bit division helper has them
	.globl priv
priv:
	addi r1, r4, 0
	addi r5, r0, 8
.Lpl:
	add r1, r1, r3
	addi r3, r3, 1
	addi r5, r5, -1
	bne r5, r0, .Lpl
	slli r11, r1, 3
	xori r12, r1, 85
	jalr r0, r31, 0

# ends in priv by a jump: does not keep the convention either
	.globl tailpriv
tailpriv:
	addi r3, r3, 5
	jal r0, priv
# and through one more
	.globl tail2
tail2:
	addi r4, r4, 9
	jal r0, tailpriv

# usepriv, usetail, usetail2: C's convention outside, those inside
	.globl usepriv
usepriv:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r11
	stw sp+8, r12
	jal r31, priv
	add r1, r1, r11
	xor r1, r1, r12
	ldw r11, sp+4
	ldw r12, sp+8
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
	.globl usetail
usetail:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r11
	stw sp+8, r12
	jal r31, tailpriv
	add r1, r1, r11
	xor r1, r1, r12
	ldw r11, sp+4
	ldw r12, sp+8
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
	.globl usetail2
usetail2:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r11
	stw sp+8, r12
	jal r31, tail2
	add r1, r1, r11
	xor r1, r1, r12
	ldw r11, sp+4
	ldw r12, sp+8
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0

# leaves(a, b): jumps with its frame up into the middle of lands, which ends
# it, r13 changed on the way (as s32-cobc's PERFORM of another part's range).
# The loop there runs with either frame up, and they do not save r13 alike.
	.globl leaves
leaves:
	addi sp, sp, -24
	stw sp+20, lr
	stw sp+12, r13
	stw sp+16, r4
	addi r13, r3, 7
	add r1, r13, r4
	beq r4, r0, .Lstay
	jal r0, .Lmid
.Lstay:
	ldw r13, sp+12
	ldw lr, sp+20
	addi sp, sp, 24
	jalr r0, r31, 0
	.globl lands
lands:
	addi sp, sp, -24
	stw sp+20, lr
	stw sp+16, r13
	addi r13, r3, 1
	addi r1, r3, 2
.Lmid:
	addi r6, r0, 12
.Llm:
	slli r2, r1, 3
	xor r1, r1, r2
	add r1, r1, r13
	stw sp+8, r1
	addi r6, r6, -1
	bne r6, r0, .Llm
	slli r2, r13, 2
	add r1, r1, r2
	addi r13, r1, 0
	ldw lr, sp+20
	addi sp, sp, 24
	jalr r0, r31, 0
	.globl useleaves
useleaves:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r13
	stw sp+8, r14
	addi r14, r4, 0
	jal r31, leaves
	bne r14, r0, .Lch
	addi r13, r0, 3
.Lch:
	add r1, r1, r13
	ldw r13, sp+4
	ldw r14, sp+8
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0

# paras(a, b): two parts called by jal that have no symbol, the second with a
# frame and a jump back through an address made with lui and addi
	.globl paras
paras:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r15
	stw sp+8, r16
	addi r15, r3, 0
	addi r16, r4, 0
	jal r31, .Lpart1
	jal r31, .Lpart2
	add r1, r15, r16
	ldw r15, sp+4
	ldw r16, sp+8
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
.Lpart1:
	slli r5, r15, 1
	xor r16, r16, r5
	addi r15, r15, 11
	jalr r0, r31, 0
.Lpart2:
	addi sp, sp, -16
	stw sp+0, lr
	addi r6, r0, 3
.Lagain:
	lui r5, %hi(.Lback)
	addi r5, r5, %lo(.Lback)
	stw sp+4, r5
	andi r7, r6, 1
	beq r7, r0, .Lbody
	lui r5, %hi(.Lback2)
	addi r5, r5, %lo(.Lback2)
	stw sp+4, r5
.Lbody:
	add r16, r16, r15
	ldw r1, sp+4
	jalr r0, r1, 0
.Lback2:
	xori r16, r16, 1023
.Lback:
	addi r6, r6, -1
	bne r6, r0, .Lagain
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0

# ends in a routine the DBT does itself, or has a hook for
	.globl tailcpy
tailcpy:
	addi r5, r5, 4
	jal r0, memcpy
	.globl taildiv
taildiv:
	addi r3, r3, 1
	jal r0, __udivdi3
	.globl tailmod
tailmod:
	addi r3, r3, 1
	jal r0, __moddi3

# Registers used around a call as C does not: an answer in an argument
# register, one the caller knows is left alone, an argument in r2, and a
# callee that reads its caller's r15.  a9, k7, i2 and rr15 call them.
	.globl ans9
ans9:                       # answers in r9
	xori r9, r3, 21
	jalr r0, r31, 0
	.globl keep7
keep7:                      # leaves r7 alone, and its caller knows it
	addi r1, r3, 3
	jalr r0, r31, 0
	.globl in2
in2:                        # takes an argument in r2
	add r1, r3, r2
	jalr r0, r31, 0
	.globl read15
read15:                     # reads its caller's r15
	add r1, r3, r15
	jalr r0, r31, 0
	.globl a9
a9:
	addi sp, sp, -8
	stw sp+0, lr
	jal r31, ans9
	add r1, r9, r9
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
	.globl k7
k7:
	addi sp, sp, -8
	stw sp+0, lr
	slli r7, r4, 3
	jal r31, keep7
	add r1, r1, r7
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
	.globl i2
i2:
	addi sp, sp, -8
	stw sp+0, lr
	slli r2, r4, 3
	jal r31, in2
	addi r1, r1, 1
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0
	.globl rr15
rr15:
	addi sp, sp, -8
	stw sp+0, lr
	stw sp+4, r15
	slli r15, r4, 3
	jal r31, read15
	addi r1, r1, 1
	ldw r15, sp+4
	ldw lr, sp+0
	addi sp, sp, 8
	jalr r0, r31, 0

# Labels that are symbols, as every one of the Forth kernel's is: the parts
# of a routine look like functions.  finds(a, b) answers in r5.  It ends in
# find_zero by a branch and in find_on by running on into it, or by a jump
# back into find_on's middle; each of them gives the answer.
	.globl usefind
usefind:
	addi sp, sp, -16
	stw sp+0, lr
	stw sp+4, r11
	addi r11, r3, 11
	addi r5, r0, 1
	jal r31, finds
	mul r1, r5, r11
	ldw r11, sp+4
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
finds:
	andi r7, r4, 3
	addi r6, r3, 3
	beq r7, r0, find_zero
	addi r8, r0, 1
	beq r7, r8, find_mid
	add r6, r6, r4
find_on:
	slli r6, r6, 2
.Lfon:
	addi r5, r6, 1
	jalr r0, r31, 0
find_zero:
	xori r5, r6, 99
	jalr r0, r31, 0
find_mid:
	addi r6, r6, 17
	jal r0, .Lfon

# answers in r5 as well as r1; usepast reads r5 past a jump to a symbol
	.globl usepast
usepast:
	addi sp, sp, -16
	stw sp+0, lr
	addi r5, r0, 2
	jal r31, twoans
	jal r0, past_on
twoans:
	xori r5, r3, 7
	addi r1, r4, 1
	jalr r0, r31, 0
past_on:
	add r1, r1, r5
	ldw lr, sp+0
	addi sp, sp, 16
	jalr r0, r31, 0
