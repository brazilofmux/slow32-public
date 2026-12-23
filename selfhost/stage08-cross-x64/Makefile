# stage08-cross-x64 Makefile — Cross-compiler: C → x86-64 ELF (frontend from src/)
#
# The shared compiler frontend and common HIR live in ../src/ (symlinked).
# This avoids duplicating the large common sources across stage08/ and the
# cross trees during development. Historical stageNN/ dirs retain full source
# copies for bootstrap reproducibility.
#
# Bootstrap: cc-x64 is compiled directly by host GCC against host libc
# (mirrors the cc-a64 build). cc-x64 then emits crt0.o and compiles
# libc_x64/*.c into libc_x64.a, which are used to link self-hosted
# outputs (s32fast-hir, dbt-x64, tests).
#
# Usage:
#   make              — build cc-x64 and s32fast-hir
#   make test         — compile and run all tests
#   make bench        — run benchmark_core through s32fast-hir
#   make clean        — remove generated .o files and binaries

CC = gcc
# libc prototypes (char *calloc/malloc/strdup, ...); assigning those to typed
# pointers is an -Wincompatible-pointer-types warning that GCC 14 promotes to a
CFLAGS = -O2 -fno-builtin -fno-stack-protector -w
LDFLAGS = -nostdlib -static
OUT = out

# Source headers that trigger cc-x64 recompilation
CC_DEPS = cc-x64.c hir_regalloc_x64.h hir_codegen_x64.h hir_burg_x64.h \
          cg_limits.h x64_encode.h elf_writer.h obj_writer.h codegen_x64.h libc_x64.h \
          ../src/hir.h ../src/hir_lower.h ../src/hir_alias.h ../src/hir_ssa.h \
          ../src/hir_opt.h ../src/hir_licm.h ../src/hir_burg.h \
          ../src/parser.h ../src/ast.h ../src/ctype.h ../src/sema.h \
          ../src/optimize.h ../src/pp.h c_lexer_gen.c ../src/c_lexer_gen.c ../src/c_lexer.rl

.PHONY: all test bench clean libc diff-test check-frontend

# GitHub issue 71: the shared frontend is compiled here by host CC,
# which rejects a static used before its definition.  stage08's own
# compiler accepts that, so this is the gate the other suites miss.
# check-frontend sits above `all` so it reads first, which made it make's
# default goal: bare `make` ran the syntax gate, exited green, and never
# rebuilt the compiler -- so the suite silently tested a stale binary after
# every frontend change.  Pin the goal explicitly; then rule order is free.
.DEFAULT_GOAL := all

check-frontend:
	$(CC) -std=c11 -O0 -fno-builtin -fsyntax-only \
	    -Werror=implicit-function-declaration -Werror=implicit-int \
	    -Wno-comment cc-x64.c

all: $(OUT)/cc-x64 $(OUT)/s32fast-hir $(OUT)/dbt-x64

$(OUT):
	mkdir -p $(OUT)

# --- Compiler / linker / archiver: host-GCC-built, self-contained ---
# Built directly against host libc (no chicken-and-egg with crt0/libc_x64.a).

$(OUT)/cc-x64: $(CC_DEPS) | $(OUT)
	$(CC) $(CFLAGS) -o $@ cc-x64.c

$(OUT)/ld-x64: ld-x64.c x64_encode.h elf_writer.h | $(OUT)
	gcc -O2 -Wall -o $@ ld-x64.c

$(OUT)/ar-x64: ar-x64.c | $(OUT)
	gcc -O2 -Wall -o $@ ar-x64.c

# --- crt0 (emitted by cc-x64) ---

$(OUT)/crt0.o: $(OUT)/cc-x64
	$(OUT)/cc-x64 --crt0 -o $@

# --- libc_x64.a ---
# All libc objects compile through cc-x64 --hir, including fpu_ops.c
# (which uses cc-x64's SSE2 codegen) and math_stubs.c (whose
# __builtin_sqrt[f] is intercepted by cc-x64 as HI_FSQRT).

LIBC_X64_HIR_SRCS = libc_x64/syscalls.c libc_x64/string.c libc_x64/stdio.c \
                    libc_x64/malloc.c libc_x64/misc.c \
                    libc_x64/extras.c libc_x64/fpu_ops.c libc_x64/math_stubs.c
LIBC_X64_HIR_OBJS = $(patsubst libc_x64/%.c,$(OUT)/libc_x64_%.o,$(LIBC_X64_HIR_SRCS))

$(OUT)/libc_x64_%.o: libc_x64/%.c $(OUT)/cc-x64
	$(OUT)/cc-x64 --hir -c $< -o $@

# The POSIX calls over Linux syscalls, shared with libc_a64, against the
# Linux host headers in ../cross-include (README there).
LIBC_X64_HIR_OBJS += $(OUT)/libc_x64_linux.o
$(OUT)/libc_x64_linux.o: ../cross-include/libc_linux.c $(wildcard ../cross-include/*.h ../cross-include/*/*.h) $(OUT)/cc-x64
	$(OUT)/cc-x64 --hir -I ../cross-include -c $< -o $@

$(OUT)/libc_x64.a: $(LIBC_X64_HIR_OBJS) $(OUT)/ar-x64
	rm -f $@
	$(OUT)/ar-x64 rcs $@ $(LIBC_X64_HIR_OBJS)

libc: $(OUT)/libc_x64.a $(OUT)/crt0.o

# --- Emulator (s32fast-hir) ---

$(OUT)/s32fast-hir.o: s32-fast-x64.c $(OUT)/cc-x64
	$(OUT)/cc-x64 --hir -c $< -o $@

$(OUT)/s32fast-hir: $(OUT)/s32fast-hir.o $(OUT)/crt0.o $(OUT)/libc_x64.a $(OUT)/ld-x64
	$(OUT)/ld-x64 -o $@ $(OUT)/crt0.o $< $(OUT)/libc_x64.a

# --- dbt-x64 — SLOW-32 dynamic binary translator, compiled by cc-x64 --hir ---
# x86-64-relevant subset of tools/dbt/.  emit_a64.c and translate_a64.c are
# excluded (those are the AArch64 backend); stage5_codegen.c went with the
# dead Stage 5 in ba2b9125.  The MMIO services are tools/emulator/mmio_ring.c
# itself, against ../cross-include; until 2026-10-14 a stub stood in for
# it and answered everything past file I/O with an error (DBT-27).

DBT_DIR = ../../tools/dbt
DBT_SRCS = $(DBT_DIR)/dbt.c $(DBT_DIR)/emit_x64.c $(DBT_DIR)/translate.c \
           $(DBT_DIR)/block_cache.c $(DBT_DIR)/shadow_interp.c \
           $(DBT_DIR)/stage5_lift.c $(DBT_DIR)/stage5_burg.c \
           $(DBT_DIR)/stage5_ssa.c $(DBT_DIR)/stage5_ra.c \
           $(DBT_DIR)/stage5_mir.c $(DBT_DIR)/stage5_lir_opt.c
DBT_OBJS = $(patsubst $(DBT_DIR)/%.c,$(OUT)/dbt_%.o,$(DBT_SRCS))
DBT_OBJS += $(OUT)/dbt_mmio_ring.o
CROSS_HDRS = $(wildcard ../cross-include/*.h ../cross-include/*/*.h)

$(OUT)/dbt_mmio_ring.o: ../../tools/emulator/mmio_ring.c ../../tools/emulator/mmio_ring.h $(CROSS_HDRS) $(OUT)/cc-x64
	$(OUT)/cc-x64 --hir -I ../cross-include -c $< -o $@

# hooks.c (docs/dbt-hooks.md), with the hook tags tools/dbt/Makefile passes
# as -D: cc-x64 has no -D, so a wrapper defines them and includes the source.
# Without it the link fails (dbt_hook_at and the rest are undefined); with
# empty tags the hooks would all decline, correct but slower.
HK_SRC_BUILTINS = $(wildcard ../../runtime/builtins.c)
HK_TAG_BUILTINS := $(if $(HK_SRC_BUILTINS),$(shell cksum < $(HK_SRC_BUILTINS) | awk '{printf "%08x", $$1}'))
HK_SRC_COBKERN = $(wildcard ../../cobol/libcob/kern.h)
HK_TAG_COBKERN := $(if $(HK_SRC_COBKERN),$(shell cksum < $(HK_SRC_COBKERN) | awk '{printf "%08x", $$1}'))
DBT_OBJS += $(OUT)/dbt_hooks.o

$(OUT)/dbt_hooks.o: $(DBT_DIR)/hooks.c $(DBT_DIR)/hooks.h $(HK_SRC_BUILTINS) $(HK_SRC_COBKERN) $(OUT)/cc-x64
	printf '#define HK_TAG_BUILTINS "%s"\n#define HK_TAG_COBKERN "%s"\n#include "%s"\n' \
	    '$(HK_TAG_BUILTINS)' '$(HK_TAG_COBKERN)' '../$(DBT_DIR)/hooks.c' > $(OUT)/dbt_hooks_tagged.c
	$(OUT)/cc-x64 --hir -I ../cross-include -c $(OUT)/dbt_hooks_tagged.c -o $@

# The headers too: the DBT's own, and the emulator's that dbt.c reads
# (s32x_loader.h -- its mem_size ceiling once went unbuilt here).
DBT_HDRS = $(wildcard $(DBT_DIR)/*.h) ../../tools/emulator/s32x_loader.h \
           ../../tools/emulator/mmio_ring.h $(wildcard ../cross-include/*.h ../cross-include/*/*.h)

$(OUT)/dbt_%.o: $(DBT_DIR)/%.c $(DBT_HDRS) $(OUT)/cc-x64
	$(OUT)/cc-x64 --hir -I ../cross-include -c $< -o $@

$(OUT)/dbt-x64: $(DBT_OBJS) $(OUT)/crt0.o $(OUT)/libc_x64.a $(OUT)/ld-x64
	$(OUT)/ld-x64 -o $@ $(OUT)/crt0.o $(DBT_OBJS) $(OUT)/libc_x64.a

dbt: $(OUT)/dbt-x64

.PHONY: dbt

# --- Tests ---

# Skip tests that don't compile with the self-hosted compiler
TEST_SKIP = tests/test_libc.c tests/test_x0_x1.c
TEST_SRCS = $(filter-out $(TEST_SKIP),$(wildcard tests/test_*.c))
TEST_BINS = $(patsubst tests/%.c,$(OUT)/%,$(TEST_SRCS))

$(OUT)/test_%: tests/test_%.c $(OUT)/cc-x64 $(OUT)/crt0.o $(OUT)/libc_x64.a $(OUT)/ld-x64
	$(OUT)/cc-x64 --hir -I . -c $< -o $(OUT)/$*.o
	$(OUT)/ld-x64 -o $@ $(OUT)/crt0.o $(OUT)/$*.o $(OUT)/libc_x64.a

test: $(TEST_BINS)
	@echo "--- Running tests ---"
	@for t in $(TEST_BINS); do \
		name=$$(basename $$t); \
		$$t >/dev/null 2>&1; rc=$$?; \
		echo "  $$name: exit=$$rc"; \
	done
	@$(MAKE) --no-print-directory diff-test

# --- Differential testing vs x86_64-linux-gnu-gcc ---
#
# Compiles each .c in diff-test/corpus/ with both cc-x64 --hir and
# x86_64-linux-gnu-gcc, runs both under qemu-x86_64-static, and compares
# exit code + stdout.  Skipped (not failed) when the host lacks the
# cross gcc or qemu — so this stays out of the way for developers
# without those installed, while still running for anyone who has them.

DIFF_GCC  := $(shell command -v x86_64-linux-gnu-gcc 2>/dev/null)
# qemu is only needed off-x86-64; a native x86-64 Linux host runs the
# binaries directly (run.sh falls back to a ulimit-honoring direct exec).
DIFF_QEMU := $(shell command -v qemu-x86_64-static 2>/dev/null)
DIFF_NATIVE := $(shell [ "$$(uname -sm)" = "Linux x86_64" ] && echo yes)
# A native x86-64 Linux host's own gcc is the reference when the
# cross-named one is absent (Alpine's toolchain image, the AWS builder).
ifeq ($(DIFF_GCC),)
ifeq ($(DIFF_NATIVE),yes)
DIFF_GCC := $(shell command -v gcc 2>/dev/null)
endif
endif

diff-test: $(OUT)/cc-x64 $(OUT)/crt0.o $(OUT)/libc_x64.a $(OUT)/ld-x64
	@echo ""
	@echo "--- diff-test (cc-x64 vs gcc) ---"
	@if [ -z "$(DIFF_GCC)" ] || { [ -z "$(DIFF_QEMU)" ] && [ "$(DIFF_NATIVE)" != "yes" ]; }; then \
		echo "  [skip] need x86_64-linux-gnu-gcc, plus qemu-x86_64-static on"; \
		echo "         non-x86-64 hosts (install binutils-x86-64-linux-gnu +"; \
		echo "         gcc-x86-64-linux-gnu + qemu-user-static)"; \
	else \
		GCC="$(DIFF_GCC)" diff-test/run.sh; \
	fi

# --- Benchmark ---

BENCH_S32X ?= $(HOME)/slow-32/benchmark_core.s32x

bench: $(OUT)/s32fast-hir
	@if [ ! -f "$(BENCH_S32X)" ]; then \
		echo "Benchmark not found: $(BENCH_S32X)"; \
		echo "Set BENCH_S32X=path/to/benchmark_core.s32x"; \
		exit 1; \
	fi
	time $(OUT)/s32fast-hir $(BENCH_S32X)

# --- Clean ---

clean:
	rm -f $(OUT)/cc-x64 $(OUT)/ld-x64 $(OUT)/ar-x64
	rm -f $(OUT)/crt0.o $(OUT)/libc_x64.a $(LIBC_X64_HIR_OBJS)
	rm -f $(OUT)/s32fast-hir.o $(OUT)/s32fast-hir
	rm -f $(OUT)/dbt-x64 $(OUT)/dbt_*.o
	rm -f $(patsubst tests/%.c,$(OUT)/%.o,$(TEST_SRCS)) $(TEST_BINS)
