; RUN: opt -mtriple=slow32-unknown-none -passes=instcombine -S < %s | FileCheck %s
; The SLOW-32 C library is ISO C with some of POSIX: the simplifier
; must not make calls to the POSIX and BSD extras it lacks (stpcpy for
; sprintf "%s", bcmp for memcmp == 0), which only fail at link time.

@fmt = private constant [3 x i8] c"%s\00"
declare i32 @sprintf(ptr, ptr, ...)
declare i32 @memcmp(ptr, ptr, i32)

; CHECK-LABEL: @sprintf_s(
; CHECK-NOT: stpcpy
; CHECK: call i32 @strlen
; CHECK: call void @llvm.memcpy
define i32 @sprintf_s(ptr %d, ptr %s) {
  %r = call i32 (ptr, ptr, ...) @sprintf(ptr %d, ptr @fmt, ptr %s)
  ret i32 %r
}

; CHECK-LABEL: @memcmp_eq(
; CHECK-NOT: bcmp
; CHECK: call i32 @memcmp
define i1 @memcmp_eq(ptr %a, ptr %b, i32 %n) {
  %c = call i32 @memcmp(ptr %a, ptr %b, i32 %n)
  %z = icmp eq i32 %c, 0
  ret i1 %z
}
