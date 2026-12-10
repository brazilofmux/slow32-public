; A call with stack arguments lowers SP; when it throws, the landing pad of a
; function with a frame pointer sets SP from FP.  Without one the unwinder
; corrects SP from the CFI and the pad has nothing to do.
; RUN: llc -mtriple=slow32-unknown-none -frame-pointer=all < %s | FileCheck %s --check-prefix=FP
; RUN: llc -mtriple=slow32-unknown-none < %s | FileCheck %s --check-prefix=NOFP

declare void @nine(i32, i32, i32, i32, i32, i32, i32, i32, i32)
declare i32 @__gxx_personality_v0(...)
declare ptr @__cxa_begin_catch(ptr)
declare void @__cxa_end_catch()

; FP-LABEL: f:
; FP:       addi sp, sp, -[[SIZE:[0-9]+]]
; FP:       jal r31, nine
; FP:       .Ltmp
; FP:       addi sp, fp, -[[SIZE]]
; FP:       jal r31, __cxa_begin_catch
; NOFP-LABEL: f:
; NOFP-NOT:   addi sp, fp
; NOFP:       jal r31, __cxa_begin_catch
define i32 @f(i32 %n) personality ptr @__gxx_personality_v0 {
  invoke void @nine(i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 %n)
      to label %ok unwind label %pad
ok:
  ret i32 0
pad:
  %lp = landingpad { ptr, i32 } catch ptr null
  %e = extractvalue { ptr, i32 } %lp, 0
  %x = call ptr @__cxa_begin_catch(ptr %e)
  call void @__cxa_end_catch()
  ret i32 1
}
