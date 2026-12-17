; RUN: llc -mtriple=slow32-unknown-none -O2 < %s | FileCheck %s
; REQUIRES: slow32-registered-target

; A copy into a local, or a local cleared, is done by words when it is
; small: SelectionDAG may align the local as it likes, so only the source's
; alignment matters.  It used to be counted in bytes, and to be a call from
; 12 bytes up.

declare void @use(ptr)
declare void @llvm.memcpy.p0.p0.i32(ptr, ptr, i32, i1)
declare void @llvm.memset.p0.i32(ptr, i8, i32, i1)

; CHECK-LABEL: copy:
; CHECK-NOT: memcpy
; CHECK-COUNT-3: stw sp+{{4|8|12}}, r
; CHECK: jal r31, use
define void @copy(ptr %p) {
  %x = alloca [12 x i8], align 1
  call void @llvm.memcpy.p0.p0.i32(ptr align 1 %x, ptr align 4 %p, i32 12, i1 false)
  call void @use(ptr %x)
  ret void
}

; CHECK-LABEL: clear:
; CHECK-NOT: {{stb|memset}}
; CHECK-COUNT-3: stw sp+{{4|8|12}}, r0
; CHECK: jal r31, use
define void @clear() {
  %x = alloca [12 x i8], align 1
  call void @llvm.memset.p0.i32(ptr align 1 %x, i8 0, i32 12, i1 false)
  call void @use(ptr %x)
  ret void
}

; A source of unknown alignment is not read by words.
; CHECK-LABEL: unaligned:
; CHECK-NOT: ldw r{{[0-9]+}}, r3
; CHECK: jal r31, memcpy
define void @unaligned(ptr %p) {
  %x = alloca [12 x i8], align 4
  call void @llvm.memcpy.p0.p0.i32(ptr align 4 %x, ptr align 1 %p, i32 12, i1 false)
  call void @use(ptr %x)
  ret void
}
