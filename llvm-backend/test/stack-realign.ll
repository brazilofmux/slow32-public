; RUN: llc -mtriple=slow32-unknown-none -O2 < %s | FileCheck %s

; A local aligned past the stack's own 4 bytes: the frame is realigned.
; The prologue saves LR and FP at the top, sets FP to the incoming SP,
; rounds SP down by shifts and takes the locals below it; the locals are
; SP-relative, the callee-saved slots and incoming arguments FP-relative.
; The prologue used to do none of that, and a 64-byte-aligned buffer was
; wherever the frame happened to put it (32 mod 64 in one program).

declare void @use(ptr)
declare i32 @get()

define i32 @realign(i32 %a, i32 %b, i32 %c, i32 %d, i32 %e, i32 %f,
                    i32 %g, i32 %h, i32 %ninth) {
; CHECK-LABEL: realign:
; CHECK: addi sp, sp, -8
; CHECK: stw sp+0, lr
; CHECK: stw sp+4, fp
; CHECK: addi fp, sp, 8
; CHECK: srli sp, sp, 6
; CHECK: slli sp, sp, 6
; CHECK: addi sp, sp, -{{[0-9]+}}
; The callee-saved spill is FP-relative, 8 bytes below PEI's slot.
; CHECK: stw fp+-12, r11
; The incoming ninth argument is at FP+0.
; CHECK: ldw r11, fp+0
; The buffer is SP-relative.
; CHECK: addi r3, sp, {{[0-9]+}}
; CHECK: jal r31, use
; Epilogue: SP from FP, then the saves.
; CHECK: addi sp, fp, -8
; CHECK: ldw lr, sp+0
; CHECK: ldw fp, sp+4
; CHECK: addi sp, sp, 8
; CHECK: jalr r0, r31, 0
entry:
  %buf = alloca [64 x i8], align 64
  call void @use(ptr %buf)
  %v = call i32 @get()
  %s = add i32 %v, %ninth
  ret i32 %s
}

; The stack keeps 4 bytes: a local aligned to 4 needs no realignment,
; and one aligned to 16 does.
define void @noalign() {
; CHECK-LABEL: noalign:
; CHECK-NOT: srli sp
; CHECK: jalr r0, r31, 0
entry:
  %buf = alloca [16 x i8], align 4
  call void @use(ptr %buf)
  ret void
}

define void @align16() {
; CHECK-LABEL: align16:
; CHECK: srli sp, sp, 4
; CHECK-NEXT: slli sp, sp, 4
; CHECK: jalr r0, r31, 0
entry:
  %buf = alloca [16 x i8], align 16
  call void @use(ptr %buf)
  ret void
}

; A local's address taken inside a call sequence of a realigned frame
; counts the outgoing-argument adjustment: SP has moved, and the locals
; are SP-relative.  The call pseudos used to go before the SPAdj walk
; (canSimplifyCallFramePseudos, true for any FP function), and libc++'s
; map insertion in a realigned main got the wrong slot's address.
declare void @g10(i32, i32, i32, i32, i32, i32, i32, i32, ptr, ptr)

define void @inside_call() {
; CHECK-LABEL: inside_call:
; CHECK: srli sp, sp, 4
; CHECK: addi sp, sp, -32
; CHECK: addi sp, sp, -8
; CHECK: addi [[A:r[0-9]+]], sp, 24
; CHECK-NEXT: stw sp+0, [[A]]
; CHECK: addi [[B:r[0-9]+]], sp, 20
; CHECK-NEXT: stw sp+4, [[B]]
; CHECK: jal r31, g10
entry:
  %a = alloca [16 x i8], align 16
  %b = alloca i32, align 4
  call void @g10(i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8,
                 ptr %a, ptr %b)
  ret void
}
