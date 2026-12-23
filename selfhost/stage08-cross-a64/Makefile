# stage08-cross-a64 Makefile — Cross-compiler: C → AArch64 ELF
#
# This is the AArch64 sibling of stage08-cross-x64. The frontend (lex/parse/
# sema/HIR/optimize) is shared via symlinks into ../src (the canonical live
# sources); only the backend (encoder, codegen, BURG, regalloc, writers) and
# the libc/crt0 differ from the x86-64 cross-compiler.

CC = gcc
# libc prototypes (char *calloc/malloc/strdup, ...); assigning those to typed
# pointers is an -Wincompatible-pointer-types warning that GCC 14 promotes to a
CFLAGS = -O2 -fno-builtin -fno-stack-protector -w
LDFLAGS = -nostdlib -static
OUT = out

.PHONY: all test test-encode test-elf test-obj test-crt0 test-cc test-toolchain test-archive libc s32fast dbt bench clean diff-test check-frontend

# GitHub issue 71: same shared frontend as cc-x64; host CC is the gate.
# check-frontend sits above `all` so it reads first, which made it make's
# default goal: bare `make` ran the syntax gate, exited green, and never
# rebuilt the compiler -- so the suite silently tested a stale binary after
# every frontend change.  Pin the goal explicitly; then rule order is free.
.DEFAULT_GOAL := all

check-frontend:
	$(CC) -std=c11 -O0 -fno-builtin -fsyntax-only \
	    -Werror=implicit-function-declaration -Werror=implicit-int \
	    -Wno-comment cc-a64.c

all: $(OUT)/cc-a64 $(OUT)/ld-a64 $(OUT)/ar-a64 \
     test-encode test-elf test-obj test-crt0 test-cc test-toolchain test-archive \
     $(OUT)/dbt-a64

# --- The cross-compiler itself ---
# Built by host gcc against the shared frontend (symlinked from ../src).

CC_DEPS = cc-a64.c codegen_a64.h crt0_emit.h elf_writer.h obj_writer.h \
          ../stage08-cross-x64/cg_limits.h a64_encode.h a64_reloc_kinds.h \
          hir_codegen_a64.h hir_burg_a64.h hir_regalloc_a64.h \
          ../src/parser.h ../src/ast.h ../src/ctype.h ../src/sema.h \
          ../src/optimize.h ../src/pp.h ../src/c_lexer_gen.c \
          ../src/hir.h ../src/hir_lower.h ../src/hir_alias.h ../src/hir_ssa.h \
          ../src/hir_opt.h ../src/hir_licm.h ../src/c_lexer.rl

$(OUT)/cc-a64: $(CC_DEPS)
	$(CC) $(CFLAGS) -o $@ cc-a64.c

# --- Linker (ld-a64) and archiver (ar-a64) ---
# Both built with host gcc against host stdio/string. Self-contained.

$(OUT)/ld-a64: ld-a64.c
	gcc -O2 -Wall -o $@ ld-a64.c

$(OUT)/ar-a64: ar-a64.c
	gcc -O2 -Wall -o $@ ar-a64.c

# --- Encoder verification (byte-diff against gas) ---

$(OUT)/test_encode: tests/test_encode.c a64_encode.h tests/ref.bin
	gcc -O2 -Wall -Wno-unused-function -o $@ tests/test_encode.c

tests/ref.bin: tests/ref.s
	tests/gen_ref.sh

test-encode: $(OUT)/test_encode
	@$(OUT)/test_encode

# --- ELF executable writer smoke test (3-inst exit(42) program) ---

$(OUT)/test_elf: tests/test_elf.c a64_encode.h elf_writer.h
	gcc -O2 -Wall -Wno-unused-function -Wno-pointer-sign -o $@ tests/test_elf.c

test-elf: $(OUT)/test_elf
	@$(OUT)/test_elf >/dev/null
	@$(OUT)/test_exit42; rc=$$?; \
		if [ $$rc -eq 42 ]; then echo "test-elf: ok (exit=42)"; \
		else echo "test-elf: FAIL (exit=$$rc, expected 42)"; exit 1; fi

# --- Relocatable .o writer smoke tests (linked with system ld) ---

$(OUT)/test_obj: tests/test_obj.c a64_encode.h obj_writer.h
	gcc -O2 -Wall -Wno-unused-function -Wno-pointer-sign -o $@ tests/test_obj.c

$(OUT)/test_obj_global: tests/test_obj_global.c a64_encode.h obj_writer.h
	gcc -O2 -Wall -Wno-unused-function -Wno-pointer-sign -o $@ tests/test_obj_global.c

test-obj: $(OUT)/test_obj $(OUT)/test_obj_global
	@$(OUT)/test_obj >/dev/null
	@ld -o $(OUT)/test_obj_exe $(OUT)/test_obj.o
	@$(OUT)/test_obj_exe; rc=$$?; \
		if [ $$rc -eq 42 ]; then echo "test-obj: ok (exit=42)"; \
		else echo "test-obj: FAIL (exit=$$rc, expected 42)"; exit 1; fi
	@$(OUT)/test_obj_global >/dev/null
	@ld -o $(OUT)/test_obj_global_exe $(OUT)/test_obj_global.o
	@$(OUT)/test_obj_global_exe; rc=$$?; \
		if [ $$rc -eq 42 ]; then echo "test-obj-global: ok (exit=42)"; \
		else echo "test-obj-global: FAIL (exit=$$rc, expected 42)"; exit 1; fi

# --- crt0 emitter smoke test ---
# Builds out/crt0.o via emit_crt0_object, links it with a host-gcc-compiled
# main (returns argc) and a stub __save_envp, then runs with various arg
# counts and verifies each exit code matches argc.

$(OUT)/test_crt0: tests/test_crt0.c a64_encode.h obj_writer.h crt0_emit.h tests/cg_stubs.h
	gcc -O2 -Wall -Wno-unused-function -Wno-pointer-sign -o $@ tests/test_crt0.c

$(OUT)/crt0_main.o: tests/crt0_main.c
	gcc -O2 -nostdlib -fno-stack-protector -ffreestanding -c $< -o $@

$(OUT)/crt0_stubs.o: tests/crt0_stubs.c
	gcc -O2 -nostdlib -fno-stack-protector -ffreestanding -c $< -o $@

test-crt0: $(OUT)/test_crt0 $(OUT)/crt0_main.o $(OUT)/crt0_stubs.o
	@$(OUT)/test_crt0 >/dev/null
	@ld -o $(OUT)/test_crt0_prog $(OUT)/crt0.o $(OUT)/crt0_main.o $(OUT)/crt0_stubs.o
	@$(OUT)/test_crt0_prog; rc=$$?; \
		if [ $$rc -eq 1 ]; then echo "test-crt0 (no args):   ok (exit=1)"; \
		else echo "test-crt0 (no args):   FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/test_crt0_prog one two; rc=$$?; \
		if [ $$rc -eq 3 ]; then echo "test-crt0 (3 args):    ok (exit=3)"; \
		else echo "test-crt0 (3 args):    FAIL (exit=$$rc, expected 3)"; exit 1; fi
	@$(OUT)/test_crt0_prog a b c d e f g; rc=$$?; \
		if [ $$rc -eq 8 ]; then echo "test-crt0 (8 args):    ok (exit=8)"; \
		else echo "test-crt0 (8 args):    FAIL (exit=$$rc, expected 8)"; exit 1; fi

# --- End-to-end cc-a64 smoke tests ---
# Each entry: compile via cc-a64, link with crt0.o + crt0_stubs.o, run,
# verify exit code.

# Compile a single .c under tests/ via cc-a64.
$(OUT)/cc_%.o: tests/cc_%.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

# --hir variant: same source, compiled through the HIR pipeline so we can
# assert codegen-quality features (TCE, regalloc, BURG) on the same test.
$(OUT)/cc_%_hir.o: tests/cc_%.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -c $< -o $@ >/dev/null

$(OUT)/cc_%_hir_exe: $(OUT)/cc_%_hir.o $(OUT)/crt0.o $(OUT)/crt0_stubs.o
	@ld -o $@ $(OUT)/crt0.o $< $(OUT)/crt0_stubs.o

# Float test: cc_fp_arith.c is compiled by cc-a64 --hir (exercising HIR
# FP codegen); the runner is host-gcc-built (it materialises float
# literals which cc-a64 --hir doesn't support yet — Session 3 of the
# float plan).  Linked together via system ld with crt0.o + crt0_stubs.o.
$(OUT)/cc_fp_arith.o: tests/cc_fp_arith.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -c $< -o $@ >/dev/null

$(OUT)/cc_fp_arith_runner.o: tests/cc_fp_arith_runner.c
	gcc -O2 -nostdlib -fno-stack-protector -ffreestanding -c $< -o $@

$(OUT)/cc_fp_arith_exe: $(OUT)/cc_fp_arith.o $(OUT)/cc_fp_arith_runner.o \
                       $(OUT)/crt0.o $(OUT)/crt0_stubs.o
	@ld -o $@ $(OUT)/crt0.o $(OUT)/cc_fp_arith.o $(OUT)/cc_fp_arith_runner.o \
		$(OUT)/crt0_stubs.o

# FP varargs: needs --hir (control-block va_list + V0..V7 save area).
# Self-contained (no libc); exit 0 on success.  Link with ld-a64 so the
# rule works on non-Linux hosts where system ld rejects aarch64 ELF.
$(OUT)/cc_fp_varargs.o: tests/cc_fp_varargs.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -c $< -o $@ >/dev/null

$(OUT)/cc_fp_varargs_exe: $(OUT)/cc_fp_varargs.o $(OUT)/crt0.o $(OUT)/crt0_stubs.o \
                          $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(OUT)/cc_fp_varargs.o \
		$(OUT)/crt0_stubs.o >/dev/null

$(OUT)/cc_multi_include.o: tests/cc_multi_include.c $(OUT)/cc-a64 \
                           tests/inc_one/one.h tests/inc_two/two.h
	@$(OUT)/cc-a64 --tree -Itests/inc_one -Itests/inc_two -c $< -o $@ >/dev/null

$(OUT)/cc_incdir_sibling.o: tests/cc_incdir_sibling.c $(OUT)/cc-a64 \
                            tests/inc_sib/sub/outer.h tests/inc_sib/sub/inner.h
	@$(OUT)/cc-a64 --tree -Itests/inc_sib -c $< -o $@ >/dev/null

$(OUT)/cc_%_exe: $(OUT)/cc_%.o $(OUT)/crt0.o $(OUT)/crt0_stubs.o
	@ld -o $@ $(OUT)/crt0.o $< $(OUT)/crt0_stubs.o

# cc_libc_extra needs libc_a64.a (snprintf, qsort, strtoul, etc.).
$(OUT)/cc_libc_extra_exe: $(OUT)/cc_libc_extra.o $(OUT)/crt0.o $(OUT)/libc_a64.a $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(OUT)/cc_libc_extra.o $(OUT)/libc_a64.a >/dev/null

test-cc: $(OUT)/cc_hello_exe $(OUT)/cc_locals_exe \
         $(OUT)/cc_loop_exe  $(OUT)/cc_recursion_exe \
         $(OUT)/cc_phi_swap_exe $(OUT)/cc_fwd_struct_exe \
         $(OUT)/cc_typedef_enum_exe $(OUT)/cc_enum_type_exe \
         $(OUT)/cc_proto_unnamed_exe \
         $(OUT)/cc_bool_exe $(OUT)/cc_ifdef_aarch64_exe \
         $(OUT)/cc_size_t_exe $(OUT)/cc_adj_string_exe \
         $(OUT)/cc_llong_ginit_exe \
         $(OUT)/cc_struct_multi_decl_exe $(OUT)/cc_global_struct_table_exe \
         $(OUT)/cc_local_static_assert_exe $(OUT)/cc_fwd_struct_offsetof_exe \
         $(OUT)/cc_macro_paren_obj_exe $(OUT)/cc_macro_line_cont_exe \
         $(OUT)/cc_anon_nested_struct_exe \
         $(OUT)/cc_flex_array_exe \
         $(OUT)/cc_decl_dialect_exe \
         $(OUT)/cc_multi_include_exe $(OUT)/cc_incdir_sibling_exe $(OUT)/cc_libutf_bugs_exe $(OUT)/cc_decl_list_exe \
         $(OUT)/cc_inline_asm_a64_exe \
         $(OUT)/cc_dbt_c_forms_exe \
         $(OUT)/cc_tail_call_exe \
         $(OUT)/cc_tail_call_hir_exe \
         $(OUT)/cc_alu_imm_exe \
         $(OUT)/cc_alu_imm_hir_exe $(OUT)/cc_phi_postinc_hir_exe \
         $(OUT)/cc_ucontext_layout_hir_exe \
         $(OUT)/cc_fp_arith_exe \
         $(OUT)/cc_fp_varargs_exe \
         $(OUT)/cc_string_exe \
         $(OUT)/cc_libc_extra_exe
	@$(OUT)/cc_hello_exe;     rc=$$?; if [ $$rc -eq 42 ];  then echo "cc_hello:     ok (exit=42)";     else echo "cc_hello:     FAIL (exit=$$rc, expected 42)";     exit 1; fi
	@$(OUT)/cc_locals_exe;    rc=$$?; if [ $$rc -eq 42 ];  then echo "cc_locals:    ok (exit=42)";     else echo "cc_locals:    FAIL (exit=$$rc, expected 42)";     exit 1; fi
	@$(OUT)/cc_loop_exe;      rc=$$?; if [ $$rc -eq 47 ];  then echo "cc_loop:      ok (exit=47)";     else echo "cc_loop:      FAIL (exit=$$rc, expected 47)";     exit 1; fi
	@$(OUT)/cc_recursion_exe; rc=$$?; if [ $$rc -eq 120 ]; then echo "cc_recursion: ok (exit=120)";    else echo "cc_recursion: FAIL (exit=$$rc, expected 120)"; exit 1; fi
	@$(OUT)/cc_phi_swap_exe;  rc=$$?; if [ $$rc -eq 21 ];  then echo "cc_phi_swap:  ok (exit=21)";     else echo "cc_phi_swap:  FAIL (exit=$$rc, expected 21)";  exit 1; fi
	@$(OUT)/cc_fwd_struct_exe; rc=$$?; if [ $$rc -eq 42 ]; then echo "cc_fwd_struct: ok (exit=42)";    else echo "cc_fwd_struct: FAIL (exit=$$rc, expected 42)"; exit 1; fi
	@$(OUT)/cc_typedef_enum_exe; rc=$$?; if [ $$rc -eq 2 ]; then echo "cc_typedef_enum: ok (exit=2)";  else echo "cc_typedef_enum: FAIL (exit=$$rc, expected 2)"; exit 1; fi
	@$(OUT)/cc_enum_type_exe; rc=$$?; if [ $$rc -eq 36 ]; then echo "cc_enum_type: ok (exit=36)";  else echo "cc_enum_type: FAIL (exit=$$rc, expected 36)"; exit 1; fi
	@$(OUT)/cc_proto_unnamed_exe; rc=$$?; if [ $$rc -eq 2 ]; then echo "cc_proto_unnamed: ok (exit=2)"; else echo "cc_proto_unnamed: FAIL (exit=$$rc, expected 2)"; exit 1; fi
	@$(OUT)/cc_bool_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_bool:      ok (exit=1)";            else echo "cc_bool:      FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_ifdef_aarch64_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_ifdef_aarch64: ok (exit=1)"; else echo "cc_ifdef_aarch64: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_size_t_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_size_t:   ok (exit=1)";          else echo "cc_size_t:   FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_adj_string_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_adj_string: ok (exit=1)";      else echo "cc_adj_string: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_llong_ginit_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_llong_ginit: ok (exit=1)";    else echo "cc_llong_ginit: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_struct_multi_decl_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_struct_multi_decl: ok (exit=1)"; else echo "cc_struct_multi_decl: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_global_struct_table_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_global_struct_table: ok (exit=1)"; else echo "cc_global_struct_table: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_local_static_assert_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_local_static_assert: ok (exit=1)"; else echo "cc_local_static_assert: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_fwd_struct_offsetof_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_fwd_struct_offsetof: ok (exit=1)"; else echo "cc_fwd_struct_offsetof: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_macro_paren_obj_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_macro_paren_obj: ok (exit=1)"; else echo "cc_macro_paren_obj: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_macro_line_cont_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_macro_line_cont: ok (exit=1)"; else echo "cc_macro_line_cont: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_anon_nested_struct_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_anon_nested_struct: ok (exit=1)"; else echo "cc_anon_nested_struct: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_flex_array_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_flex_array: ok (exit=1)"; else echo "cc_flex_array: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_decl_dialect_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_decl_dialect: ok (exit=1)"; else echo "cc_decl_dialect: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_multi_include_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_multi_include: ok (exit=1)"; else echo "cc_multi_include: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_incdir_sibling_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_incdir_sibling: ok (exit=1)"; else echo "cc_incdir_sibling: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_libutf_bugs_exe; rc=$$?; if [ $$rc -eq 0 ]; then echo "cc_libutf_bugs: ok (exit=0)"; else echo "cc_libutf_bugs: FAIL (exit=$$rc, bits name the defect)"; exit 1; fi
	@$(OUT)/cc_decl_list_exe; rc=$$?; if [ $$rc -eq 0 ]; then echo "cc_decl_list: ok (exit=0)"; else echo "cc_decl_list: FAIL (exit=$$rc, bits name the shape)"; exit 1; fi
	@$(OUT)/cc_inline_asm_a64_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_inline_asm_a64: ok (exit=1)"; else echo "cc_inline_asm_a64: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_dbt_c_forms_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_dbt_c_forms: ok (exit=1)"; else echo "cc_dbt_c_forms: FAIL (exit=$$rc, expected 1)"; exit 1; fi
	@$(OUT)/cc_tail_call_exe; rc=$$?; if [ $$rc -eq 7 ]; then echo "cc_tail_call: ok (exit=7)"; else echo "cc_tail_call: FAIL (exit=$$rc, expected 7)"; exit 1; fi
	@$(OUT)/cc_tail_call_hir_exe; rc=$$?; if [ $$rc -eq 7 ]; then echo "cc_tail_call (--hir): ok (exit=7)"; else echo "cc_tail_call (--hir): FAIL (exit=$$rc, expected 7)"; exit 1; fi
	@$(OUT)/cc_alu_imm_exe; rc=$$?; if [ $$rc -eq 8 ]; then echo "cc_alu_imm: ok (exit=8)"; else echo "cc_alu_imm: FAIL (exit=$$rc, expected 8)"; exit 1; fi
	@$(OUT)/cc_alu_imm_hir_exe; rc=$$?; if [ $$rc -eq 8 ]; then echo "cc_alu_imm (--hir): ok (exit=8)"; else echo "cc_alu_imm (--hir): FAIL (exit=$$rc, expected 8)"; exit 1; fi
	@$(OUT)/cc_phi_postinc_hir_exe; rc=$$?; if [ $$rc -eq 54 ]; then echo "cc_phi_postinc (--hir): ok (exit=54)"; else echo "cc_phi_postinc (--hir): FAIL (exit=$$rc, expected 54)"; exit 1; fi
	@$(OUT)/cc_ucontext_layout_hir_exe; rc=$$?; if [ $$rc -eq 0 ]; then echo "cc_ucontext_layout (--hir): ok"; else echo "cc_ucontext_layout (--hir): FAIL (bits=$$rc: 1=sizeof 2=sigmask 4=mcontext 8=sizeof mc 16=sp 32=pc 64=reserved)"; exit 1; fi
	@$(OUT)/cc_fp_arith_exe; rc=$$?; if [ $$rc -eq 0 ]; then echo "cc_fp_arith (--hir): ok"; else echo "cc_fp_arith (--hir): FAIL (exit=$$rc; bitfield: 1=fadd 2=fsub 4=fmul 8=fdiv 16=fneg 32=fcalc 64=fadd-neg 128=six 256=add_one 512=halfneg 1024=unenc 2048=pi 4096=combo)"; exit 1; fi
	@$(OUT)/cc_fp_varargs_exe; rc=$$?; if [ $$rc -eq 0 ]; then echo "cc_fp_varargs (--hir): ok"; else echo "cc_fp_varargs (--hir): FAIL (exit=$$rc, expected 0; 1=one_double 2=sum_mix)"; exit 1; fi
	@out=$$($(OUT)/cc_string_exe 2>&1); rc=$$?; \
		if [ "$$out" = "hi a64" ] && [ $$rc -eq 0 ]; then \
			echo "cc_string:    ok (stdout=\"hi a64\", exit=0)"; \
		else \
			echo "cc_string:    FAIL (stdout=\"$$out\", exit=$$rc)"; exit 1; fi
	@$(OUT)/cc_libc_extra_exe; rc=$$?; if [ $$rc -eq 1 ]; then echo "cc_libc_extra: ok (exit=1)"; else echo "cc_libc_extra: FAIL (exit=$$rc, expected 1)"; exit 1; fi

# crt0 emitted by cc-a64 itself.
$(OUT)/crt0.o: $(OUT)/cc-a64
	@$(OUT)/cc-a64 --crt0 -o $@ >/dev/null

# --- Self-hosted toolchain end-to-end test ---
# Build a 2-object archive with ar-a64, link it with the main object via
# ld-a64, run the result. quadruple(10) = double_it(double_it(10)) = 40.

$(OUT)/cc_lib_a.o: tests/cc_lib_a.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/cc_lib_b.o: tests/cc_lib_b.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/cc_uses_lib.o: tests/cc_uses_lib.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/lib_helper.a: $(OUT)/cc_lib_a.o $(OUT)/cc_lib_b.o $(OUT)/ar-a64
	@$(OUT)/ar-a64 rcs $@ $(OUT)/cc_lib_a.o $(OUT)/cc_lib_b.o >/dev/null 2>&1

$(OUT)/cc_uses_lib_exe: $(OUT)/cc_uses_lib.o $(OUT)/lib_helper.a \
                       $(OUT)/crt0.o $(OUT)/crt0_stubs.o $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(OUT)/cc_uses_lib.o \
		$(OUT)/lib_helper.a $(OUT)/crt0_stubs.o >/dev/null

test-toolchain: $(OUT)/cc_uses_lib_exe
	@$(OUT)/cc_uses_lib_exe; rc=$$?; \
		if [ $$rc -eq 40 ]; then echo "test-toolchain: ok (exit=40)"; \
		else echo "test-toolchain: FAIL (exit=$$rc, expected 40)"; exit 1; fi

$(OUT)/cc_dup_foo_a.o: tests/cc_dup_foo_a.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/cc_dup_foo_b.o: tests/cc_dup_foo_b.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/cc_dup_foo_main.o: tests/cc_dup_foo_main.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --tree -c $< -o $@ >/dev/null

$(OUT)/libdup.a: $(OUT)/cc_dup_foo_a.o $(OUT)/cc_dup_foo_b.o $(OUT)/ar-a64
	@$(OUT)/ar-a64 rcs $@ $(OUT)/cc_dup_foo_a.o $(OUT)/cc_dup_foo_b.o >/dev/null 2>&1

$(OUT)/cc_dup_foo_exe: $(OUT)/cc_dup_foo_main.o $(OUT)/libdup.a \
                      $(OUT)/crt0.o $(OUT)/crt0_stubs.o $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(OUT)/cc_dup_foo_main.o \
		$(OUT)/libdup.a $(OUT)/crt0_stubs.o >/dev/null

test-archive: $(OUT)/cc_dup_foo_exe
	@$(OUT)/cc_dup_foo_exe; rc=$$?; \
		if [ $$rc -eq 1 ]; then echo "test-archive: ok (exit=1)"; \
		else echo "test-archive: FAIL (exit=$$rc, expected 1)"; exit 1; fi

test: test-encode test-elf test-obj test-crt0 test-cc test-toolchain test-archive diff-test

# --- Differential testing vs host gcc ---
#
# Compiles each .c in diff-test/corpus/ with both cc-a64 --hir and host
# gcc -O2 -static, runs both natively, and compares exit code + stdout.
# The corpus is symlinked from ../stage08-cross-x64/diff-test/corpus — it's
# portable C designed for differential comparison and identical between
# targets.
#
# Skipped (not failed) when host arch isn't aarch64 (the script gates on
# `uname -m`) — running cc-a64's aarch64 ELF outputs requires either a
# native aarch64 host or qemu-aarch64, and even then the gcc-side
# comparison binary wouldn't be aarch64.  On x86_64 hosts use the cc-x64
# sibling target instead.

diff-test: $(OUT)/cc-a64 $(OUT)/crt0.o $(OUT)/libc_a64.a $(OUT)/ld-a64
	@echo ""
	@echo "--- diff-test (cc-a64 vs gcc) ---"
	@diff-test/run.sh; rc=$$?; \
	 if [ $$rc = 2 ]; then exit 0; else exit $$rc; fi

# --- libc_a64.a — runtime library for cc-a64 outputs ---
# Most files are symlinks into ../stage08-cross-x64/libc_x64/ since they're
# host-independent C.  syscalls.c is a64-specific.  Both fpu_ops_a64.c
# (f32) and fpu_ops_d_a64.c (f64) are cc-a64 --hir-built thanks
# to S12CC_NATIVE_F64 in cc-a64.c.  math_stubs.c (sqrt/sqrtf) is also
# cc-a64 --hir-built: the HIR lowerer recognises __builtin_sqrt[f] and
# emits HI_FSQRT, which the a64 backend lowers to a hardware FSQRT
# (a64_fsqrt_d/s) — no libm, no host gcc.  So every object in libc_a64.a
# is produced by cc-a64; the only host-gcc steps left in this Makefile
# are the bootstrap tools (cc/ld/ar-a64) and the host-side test harnesses,
# not the target runtime.

LIBC_A64_HIR_SRCS = libc_a64/syscalls.c libc_a64/string.c libc_a64/malloc.c \
                   libc_a64/misc.c libc_a64/stdio.c \
                   libc_a64/fpu_ops_a64.c libc_a64/fpu_ops_d_a64.c \
                   libc_a64/math_stubs.c libc_a64/signal_stubs.c \
                   libc_a64/libc_extra.c
LIBC_A64_HIR_OBJS = $(patsubst libc_a64/%.c,$(OUT)/libc_a64_%.o,$(LIBC_A64_HIR_SRCS))

$(OUT)/libc_a64_%.o: libc_a64/%.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -c $< -o $@ >/dev/null

# The POSIX calls over Linux syscalls, shared with libc_x64, against the
# Linux host headers in ../cross-include (README there).
CROSS_HDRS = $(wildcard ../cross-include/*.h ../cross-include/*/*.h)
LIBC_A64_HIR_OBJS += $(OUT)/libc_a64_linux.o
$(OUT)/libc_a64_linux.o: ../cross-include/libc_linux.c $(CROSS_HDRS) $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -I ../cross-include -c $< -o $@ >/dev/null

$(OUT)/libc_a64.a: $(LIBC_A64_HIR_OBJS) $(OUT)/ar-a64
	@rm -f $@
	@$(OUT)/ar-a64 rcs $@ $(LIBC_A64_HIR_OBJS) >/dev/null 2>&1

libc: $(OUT)/libc_a64.a

# --- s32fast-hir — the SLOW-32 emulator, compiled by cc-a64 --hir ---
# Source is shared with stage08-cross-x64 (s32-fast-x64.c — the name is
# historical; the C is portable).

$(OUT)/s32fast.o: ../stage08-cross-x64/s32-fast-x64.c $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -c $< -o $@ >/dev/null

$(OUT)/s32fast-hir: $(OUT)/s32fast.o $(OUT)/crt0.o $(OUT)/libc_a64.a $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(OUT)/s32fast.o $(OUT)/libc_a64.a >/dev/null

s32fast: $(OUT)/s32fast-hir

# --- dbt-a64 — the SLOW-32 dynamic binary translator, compiled by cc-a64 --hir ---
# Sources are the AArch64-relevant subset of tools/dbt/ (x86_64-specific
# files emit_x64.c, translate.c, stage5_codegen.c are excluded).
# Linked against libc_a64.a.  The MMIO services are tools/emulator/mmio_ring.c
# itself, against ../cross-include; until 2026-10-14 a stub stood in for it
# and answered everything past file I/O with an error (DBT-27).
DBT_DIR = ../../tools/dbt
DBT_SRCS = $(DBT_DIR)/dbt.c $(DBT_DIR)/emit_a64.c $(DBT_DIR)/translate_a64.c \
           $(DBT_DIR)/block_cache.c $(DBT_DIR)/shadow_interp.c \
           $(DBT_DIR)/stage5_lift.c $(DBT_DIR)/stage5_burg.c \
           $(DBT_DIR)/stage5_ssa.c $(DBT_DIR)/stage5_ra.c \
           $(DBT_DIR)/stage5_mir.c $(DBT_DIR)/stage5_lir_opt.c
DBT_OBJS = $(patsubst $(DBT_DIR)/%.c,$(OUT)/dbt_%.o,$(DBT_SRCS))
DBT_OBJS += $(OUT)/dbt_mmio_ring.o

$(OUT)/dbt_mmio_ring.o: ../../tools/emulator/mmio_ring.c ../../tools/emulator/mmio_ring.h $(CROSS_HDRS) $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -I ../cross-include -c $< -o $@ >/dev/null

# hooks.c (docs/dbt-hooks.md), with the hook tags tools/dbt/Makefile passes
# as -D: cc-a64 has no -D, so a wrapper defines them and includes the source.
# Without it the link fails (dbt_hook_at and the rest are undefined); with
# empty tags the hooks would all decline, correct but slower.
HK_SRC_BUILTINS = $(wildcard ../../runtime/builtins.c)
HK_TAG_BUILTINS := $(if $(HK_SRC_BUILTINS),$(shell cksum < $(HK_SRC_BUILTINS) | awk '{printf "%08x", $$1}'))
HK_SRC_COBKERN = $(wildcard ../../cobol/libcob/kern.h)
HK_TAG_COBKERN := $(if $(HK_SRC_COBKERN),$(shell cksum < $(HK_SRC_COBKERN) | awk '{printf "%08x", $$1}'))
DBT_OBJS += $(OUT)/dbt_hooks.o

$(OUT)/dbt_hooks.o: $(DBT_DIR)/hooks.c $(DBT_DIR)/hooks.h $(HK_SRC_BUILTINS) $(HK_SRC_COBKERN) $(OUT)/cc-a64
	@printf '#define HK_TAG_BUILTINS "%s"\n#define HK_TAG_COBKERN "%s"\n#include "%s"\n' \
	    '$(HK_TAG_BUILTINS)' '$(HK_TAG_COBKERN)' '../$(DBT_DIR)/hooks.c' > $(OUT)/dbt_hooks_tagged.c
	@$(OUT)/cc-a64 --hir -I ../cross-include -c $(OUT)/dbt_hooks_tagged.c -o $@ >/dev/null

# The headers too: the DBT's own, and the emulator's that dbt.c reads
# (s32x_loader.h -- its mem_size ceiling once went unbuilt here).
DBT_HDRS = $(wildcard $(DBT_DIR)/*.h) ../../tools/emulator/s32x_loader.h \
           ../../tools/emulator/mmio_ring.h $(wildcard ../cross-include/*.h ../cross-include/*/*.h)

$(OUT)/dbt_%.o: $(DBT_DIR)/%.c $(DBT_HDRS) $(OUT)/cc-a64
	@$(OUT)/cc-a64 --hir -I ../cross-include -c $< -o $@ >/dev/null

$(OUT)/dbt-a64: $(DBT_OBJS) $(OUT)/crt0.o $(OUT)/libc_a64.a $(OUT)/ld-a64
	@$(OUT)/ld-a64 -o $@ $(OUT)/crt0.o $(DBT_OBJS) $(OUT)/libc_a64.a >/dev/null

dbt: $(OUT)/dbt-a64

BENCH_S32X ?= $(HOME)/slow-32/benchmark_core.s32x

bench: $(OUT)/s32fast-hir
	@if [ ! -f "$(BENCH_S32X)" ]; then \
		echo "Benchmark not found: $(BENCH_S32X)"; \
		echo "Set BENCH_S32X=path/to/benchmark_core.s32x"; \
		exit 1; \
	fi
	time $(OUT)/s32fast-hir $(BENCH_S32X)

clean:
	rm -f $(OUT)/test_encode $(OUT)/test_elf $(OUT)/test_obj $(OUT)/test_obj_global \
	      $(OUT)/test_crt0 $(OUT)/test_exit42 \
	      $(OUT)/test_obj.o $(OUT)/test_obj_exe \
	      $(OUT)/test_obj_global.o $(OUT)/test_obj_global_exe \
	      $(OUT)/crt0.o $(OUT)/crt0_main.o $(OUT)/crt0_stubs.o $(OUT)/test_crt0_prog \
	      $(OUT)/cc-a64 \
	      $(OUT)/cc_hello.o $(OUT)/cc_hello_exe \
	      $(OUT)/cc_locals.o $(OUT)/cc_locals_exe \
	      $(OUT)/cc_loop.o $(OUT)/cc_loop_exe \
	      $(OUT)/cc_recursion.o $(OUT)/cc_recursion_exe \
	      $(OUT)/cc_phi_swap.o $(OUT)/cc_phi_swap_exe \
	      $(OUT)/cc_fwd_struct.o $(OUT)/cc_fwd_struct_exe \
	      $(OUT)/cc_typedef_enum.o $(OUT)/cc_typedef_enum_exe \
	      $(OUT)/cc_enum_type.o $(OUT)/cc_enum_type_exe \
	      $(OUT)/cc_phi_postinc.o $(OUT)/cc_ucontext_layout_hir.o $(OUT)/cc_ucontext_layout_hir_exe \
	      $(OUT)/cc_proto_unnamed.o $(OUT)/cc_proto_unnamed_exe \
	      $(OUT)/cc_bool.o $(OUT)/cc_bool_exe \
	      $(OUT)/cc_ifdef_aarch64.o $(OUT)/cc_ifdef_aarch64_exe \
	      $(OUT)/cc_size_t.o $(OUT)/cc_size_t_exe \
	      $(OUT)/cc_adj_string.o $(OUT)/cc_adj_string_exe \
	      $(OUT)/cc_llong_ginit.o $(OUT)/cc_llong_ginit_exe \
	      $(OUT)/cc_struct_multi_decl.o $(OUT)/cc_struct_multi_decl_exe \
	      $(OUT)/cc_global_struct_table.o $(OUT)/cc_global_struct_table_exe \
	      $(OUT)/cc_local_static_assert.o $(OUT)/cc_local_static_assert_exe \
	      $(OUT)/cc_fwd_struct_offsetof.o $(OUT)/cc_fwd_struct_offsetof_exe \
	      $(OUT)/cc_macro_paren_obj.o $(OUT)/cc_macro_paren_obj_exe \
	      $(OUT)/cc_macro_line_cont.o $(OUT)/cc_macro_line_cont_exe \
	      $(OUT)/cc_anon_nested_struct.o $(OUT)/cc_anon_nested_struct_exe \
	      $(OUT)/cc_multi_include.o $(OUT)/cc_multi_include_exe \
	      $(OUT)/cc_incdir_sibling.o $(OUT)/cc_incdir_sibling_exe $(OUT)/cc_libutf_bugs.o $(OUT)/cc_libutf_bugs_exe $(OUT)/cc_decl_list.o $(OUT)/cc_decl_list_exe \
	      $(OUT)/cc_string.o $(OUT)/cc_string_exe \
	      $(OUT)/cc_fp_varargs.o $(OUT)/cc_fp_varargs_exe \
	      $(OUT)/cc_libc_extra.o $(OUT)/cc_libc_extra_exe \
	      $(OUT)/ld-a64 $(OUT)/ar-a64 \
	      $(OUT)/cc_lib_a.o $(OUT)/cc_lib_b.o $(OUT)/cc_uses_lib.o \
	      $(OUT)/lib_helper.a $(OUT)/cc_uses_lib_exe \
	      $(OUT)/cc_dup_foo_a.o $(OUT)/cc_dup_foo_b.o \
	      $(OUT)/cc_dup_foo_main.o $(OUT)/libdup.a $(OUT)/cc_dup_foo_exe \
	      tests/ref.o tests/ref.bin
	rm -f $(OUT)/libc_a64.a $(OUT)/libc_a64_*.o
	rm -f $(OUT)/s32fast.o $(OUT)/s32fast-hir
	rm -f $(OUT)/dbt-a64 $(OUT)/dbt_*.o
