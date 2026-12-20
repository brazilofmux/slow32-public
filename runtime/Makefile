# SLOW-32 Runtime Library Makefile

# Paths
# Allow LLVM_BIN to be overridden by environment variable (for Docker builds)
LLVM_BIN ?= ~/llvm-project/build/bin
ASSEMBLER = ../tools/assembler/slow32asm
ARCHIVER = ../tools/utilities/s32-ar

# Compiler flags
CLANG = $(LLVM_BIN)/clang
CLANGXX = $(LLVM_BIN)/clang++
LLC = $(LLVM_BIN)/llc
TARGET = slow32-unknown-none
# Default optimization level (can be overridden per-file)
OPT_LEVEL = -O2
CFLAGS_BASE = -target $(TARGET) -S -emit-llvm -Iinclude -funwind-tables
CFLAGS = $(CFLAGS_BASE) $(OPT_LEVEL)
# The one C++ unit (cxa_std.cpp): freestanding, against include/'s headers
CXXFLAGS = -target $(TARGET) -S -emit-llvm -Iinclude -funwind-tables \
           -nostdinc++ -fexceptions -fcxx-exceptions -frtti $(OPT_LEVEL)

# Compiler runtime objects (always needed, linked last)
# These provide compiler support functions like division, intrinsics
COMPILER_RT_OBJS = intrinsics.s32o intrinsics_extra.s32o \
                   builtins.s32o builtins_hk.s32o divsi3.s32o powi.s32o \
                   debug_char.s32o

# The math library (C11 7.12): musl's libm, verbatim in libm/musl (MIT;
# libm/README.md), each file compiled through a two-line stub that puts
# libm/compat.h ahead of it; libm/errno.c is the public face (errno per
# math_errhandling == MATH_ERRNO).  The hardware's square root and
# absolute value (math_hw.c) stand in for musl's.  libm/gen.py makes the
# glue (sources.txt, rename.h, errno.c).  An archive of its own, libm.s32a,
# one for both C libraries, linked ahead of libc (errno.c sets errno, which
# libc defines; nothing in libc calls into it).  Until 2026-12-14 it was
# inside both libc archives, as musl has it, where -lm asked for nothing
# and nothing could take its place; the drivers link it unasked, so -lm
# still need not be said.  The floating-point environment (fenv.c), the
# square roots and absolute values, the CORDIC routines and the complex
# multiply and divide the compilers call (complex_rt.c, which needs fmax,
# logb and scalbn) are with it.
LIBM_SRCS := $(filter-out fabs.c fabsf.c,$(shell cat libm/sources.txt))
LIBM_OBJS := $(patsubst %.c,libm/obj/m_%.s32o,$(LIBM_SRCS)) libm/obj/m_errno.s32o libm/obj/m_legacy.s32o libm/obj/m_nan.s32o
# <complex.h>: musl's too (libm/musl/src/complex), objects mc_<name>
LIBMC_SRCS := $(shell cat libm/complex_sources.txt)
LIBM_OBJS += $(patsubst %.c,libm/obj/mc_%.s32o,$(LIBMC_SRCS))
LIBM_OBJS += fenv.s32o math_hw.s32o math_cordic.s32o complex_rt.s32o
LIBM_CFLAGS = -fno-builtin -Ilibm/musl/src/math -Ilibm/musl/src/internal \
              -Ilibm/musl/arch/generic -Ilibm/include

# Core C library objects (common to all libc versions)
LIBC_CORE_OBJS = string.s32o string_extra.s32o \
                 malloc.s32o stdlib.s32o stdlib_extra.s32o qsort.s32o stdlib_utils.s32o \
                 convert.s32o convert_extra.s32o ctype.s32o \
                 printf_enhanced.s32o start.s32o yield.s32o \
                 cxxabi.s32o time_extra.s32o time_stubs.s32o time_std.s32o math_int.s32o dtoa.s32o errno.s32o \
                 strerror.s32o getopt.s32o signal.s32o system.s32o \
                 setjmp.s32o emutls.s32o atomic.s32o \
                 unwind.s32o unwind_asm.s32o posix_extra.s32o locale.s32o locale_state.s32o \
                 netdb.s32o process.s32o getpid.s32o mman.s32o environ.s32o posix_env.s32o \
                 strtof.s32o assert.s32o inttypes.s32o quick_exit.s32o timespec_get.s32o \
                 wchar.s32o wctype.s32o wcs.s32o

# The C++ run time for freestanding C++ (libs32cxx.s32a): guards, new/delete,
# exceptions, RTTI and the std:: exception classes.  Not in libc: a program
# on libc++ links libc++abi in its place, and the two define the same
# symbols.  The unwinder (unwind*.s32o) and exit-time destruction
# (cxxabi.s32o: atexit, __cxa_atexit) stay in libc for everyone.
CXXRT_OBJS = cxa_support.s32o cxa_exception.s32o cxa_personality.s32o \
             cxa_typeinfo.s32o cxa_std.s32o

# I/O objects for DEBUG version (simple, unbuffered)
STDIO_DEBUG_OBJS = putchar.s32o stdio_minimal.s32o

# I/O objects for MMIO version (buffered, ring buffer)
STDIO_MMIO_OBJS = stdio.s32o stdio_buffered.s32o flush_mmio.s32o memstream.s32o sscanf.s32o wstdio.s32o

# MMIO-only helpers
LIBC_MMIO_EXTRA_OBJS = mmio_request.s32o time_mmio.s32o \
                       stat_mmio.s32o args_mmio.s32o exit_mmio.s32o \
                       envp_mmio.s32o fs_mmio.s32o dirent_mmio.s32o \
                       term_mmio.s32o net_mmio.s32o exec_mmio.s32o \
                       tube_mmio.s32o dpc_mmio.s32o sched_mmio.s32o poll.s32o crypto_mmio.s32o

# Debug-only extras (fallback stubs)
LIBC_DEBUG_EXTRA_OBJS = stat_stub.s32o args_stub.s32o exit_debug.s32o \
                        envp_stub.s32o fs_stub.s32o dirent_stub.s32o \
                        term_stub.s32o time_tz_stub.s32o net_stub.s32o \
                        exec_stub.s32o tube_stub.s32o


# Startup code (linked first, not in any archive)
STARTUP_OBJ = crt0.s32o

# The named locales (locales.c), with libutf's collation: an object, not an
# archive member, linked ahead of libc by a program that wants them; libc
# reaches it only through weak references.
LOCALES_OBJ = locales.s32o

# All object files
ALL_OBJS = $(STARTUP_OBJ) $(LOCALES_OBJ) $(COMPILER_RT_OBJS) $(LIBC_CORE_OBJS) $(LIBM_OBJS) \
           $(STDIO_DEBUG_OBJS) $(STDIO_MMIO_OBJS) $(LIBC_MMIO_EXTRA_OBJS) \
           $(LIBC_DEBUG_EXTRA_OBJS) $(CXXRT_OBJS)

# C source files that need compilation
C_SOURCES = printf_enhanced.c convert.c builtins.c powi.c string.c malloc.c stdlib_utils.c \
            stdio.c memstream.c stdlib_extra.c qsort.c string_extra.c ctype.c \
            stdio_minimal.c convert_extra.c \
            stdio_buffered.c flush_mmio.c flush_debug.c \
            debug_char.c yield.c putchar.c mmio_request.c time_mmio.c \
            stat_mmio.c stat_stub.c start.c args_mmio.c args_stub.c \
            exit_mmio.c exit_debug.c envp_mmio.c envp_stub.c \
            cxxabi.c time_extra.c time_stubs.c time_std.c time_tz_stub.c math_int.c dtoa.c errno.c \
            strerror.c getopt.c signal.c system.c \
            emutls.c atomic.c \
            fs_mmio.c fs_stub.c dirent_mmio.c dirent_stub.c \
            term_mmio.c term_stub.c net_mmio.c net_stub.c \
            exec_mmio.c exec_stub.c tube_mmio.c tube_stub.c dpc_mmio.c \
            sched_mmio.c poll.c crypto_mmio.c \
            math_hw.c math_cordic.c fenv.c strtof.c assert.c inttypes.c quick_exit.c timespec_get.c \
            wchar.c wctype.c wcs.c wstdio.c complex_rt.c \
            unwind.c posix_extra.c locale.c locale_state.c locales.c netdb.c process.c posix_env.c getpid.c mman.c environ.c \
            cxa_support.c cxa_exception.c cxa_personality.c cxa_typeinfo.c

# Default target builds everything
all: tools $(ALL_OBJS) libs32.s32a libm.s32a libc_debug.s32a libc_mmio.s32a libs32cxx.s32a

# Ensure tools are built first
tools:
	@if [ ! -f $(ASSEMBLER) ]; then \
		echo "Building assembler..."; \
		$(MAKE) -C ../tools/assembler; \
	fi
	@if [ ! -f $(ARCHIVER) ]; then \
		echo "Building archiver..."; \
		$(MAKE) -C ../tools/utilities s32-ar; \
	fi

# Pattern rule for .s -> .s32o
# The hook thunks for builtins.c's 64-bit division (docs/dbt-hooks.md):
# each routine's entry jumps to its _impl and carries the symbol
# __s32hk_<name>_<tag>, the tag the cksum of builtins.c, computed the same
# way tools/dbt/Makefile computes it.
HK_TAG_BUILTINS = $(shell printf '%08x' $$(cksum < builtins.c | cut -d' ' -f1))   # the shell's printf: BusyBox awk saturates past 2^31 (2f45d6d9)
builtins_hk.s: builtins.c
	@{ echo "# generated by runtime/Makefile from builtins.c -- the hook thunks"; \
	   printf '\t.text\n'; \
	   for f in __udivdi3 __umoddi3 __divdi3 __moddi3; do \
	     printf '\t.globl %s\n\t.globl __s32hk_%s_%s\n%s:\n__s32hk_%s_%s:\n\tjal r0, %s_impl\n' \
	       $$f $$f $(HK_TAG_BUILTINS) $$f $$f $(HK_TAG_BUILTINS) $$f; \
	   done; } > $@

%.s32o: %.s
	$(ASSEMBLER) $< $@

# Generic pattern rule for C -> LLVM IR -> ASM -> OBJ
%.ll: %.c
	$(CLANG) $(CFLAGS) $< -o $@

%.ll: %.cpp
	$(CLANGXX) $(CXXFLAGS) $< -o $@

%.s: %.ll
	$(LLC) -mtriple=$(TARGET) $< -o $@

# Per-file optimization overrides
# (default is -O2; some files need explicit rules for LLC flags)
stdio.ll: OPT_LEVEL = -O2
stdio.ll: stdio.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

# Enhanced printf with long branch/jump support
printf_enhanced.ll: OPT_LEVEL = -O2
printf_enhanced.ll: printf_enhanced.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) -DS32_PRINTF_LOCALE $< -o $@

math_hw.ll: OPT_LEVEL = -O2
math_hw.ll: math_hw.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) -fno-builtin -fno-math-errno $< -o $@

# musl's libm (see LIBM_OBJS): a stub per file, then the usual chain.
# Every object is m_<name>: an archive member is known by its base name,
# and libm's errno.c beside the runtime's errno.c replaced the definition
# of errno.
libm/obj:
	mkdir -p libm/obj
libm/obj/m_%.c: libm/musl/src/math/%.c libm/compat.h libm/rename.h | libm/obj
	printf '#include "../compat.h"\n#include "../musl/src/math/%s"\n' $*.c > $@
# a static pattern rule: GNU make 3.81 (macOS's) would otherwise take the
# generic %.ll: %.c above, without LIBM_CFLAGS
$(patsubst %.c,libm/obj/m_%.ll,$(LIBM_SRCS)): libm/obj/m_%.ll: libm/obj/m_%.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $(LIBM_CFLAGS) $< -o $@
libm/obj/mc_%.c: libm/musl/src/complex/%.c libm/compat.h libm/rename.h | libm/obj
	printf '#include "../compat.h"\n#include "../musl/src/complex/%s"\n' $*.c > $@
$(patsubst %.c,libm/obj/mc_%.ll,$(LIBMC_SRCS)): libm/obj/mc_%.ll: libm/obj/mc_%.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $(LIBM_CFLAGS) $< -o $@
libm/obj/m_errno.ll: libm/errno.c | libm/obj
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@
libm/obj/m_legacy.ll: libm/legacy.c | libm/obj
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@
libm/obj/m_nan.ll: libm/nan.c | libm/obj
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

math_cordic.ll: OPT_LEVEL = -O2
math_cordic.ll: math_cordic.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) -fno-builtin $< -o $@

dtoa.ll: OPT_LEVEL = -O2
dtoa.ll: dtoa.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) -DIEEE_8087 -DUSE_LOCALE -DNO_LOCALE_CACHE $< -o $@

# Shared with the self-hosted libc, which has no locales: the locale
# hooks are the runtime's alone (locale.c says what each does)
time_std.ll: time_std.c
	$(CLANG) $(CFLAGS) -DS32_LOCALE_STRFTIME $< -o $@

wctype.ll: wctype.c utf/wctype_tables.h
	$(CLANG) $(CFLAGS) $< -o $@

locale.ll: locale.c locale_impl.h
	$(CLANG) $(CFLAGS) $< -o $@

locale_state.ll: locale_state.c locale_impl.h
	$(CLANG) $(CFLAGS) $< -o $@

locales.ll: locales.c locale_impl.h locales_data.h $(wildcard utf/src/*.c utf/tables/*.c utf/include/utf/*.h)
	$(CLANG) $(CFLAGS) -Iutf/include $< -o $@

flush_mmio.ll: OPT_LEVEL = -O2
flush_mmio.ll: flush_mmio.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

stdio_buffered.ll: OPT_LEVEL = -O2
stdio_buffered.ll: stdio_buffered.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

string_extra.ll: OPT_LEVEL = -O2
string_extra.ll: string_extra.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

string.ll: OPT_LEVEL = -O2
string.ll: string.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

builtins.ll: OPT_LEVEL = -O2
builtins.ll: builtins.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

malloc.ll: OPT_LEVEL = -O2
malloc.ll: malloc.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

ctype.ll: OPT_LEVEL = -O2
ctype.ll: ctype.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

convert_extra.ll: OPT_LEVEL = -O2
convert_extra.ll: convert_extra.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

convert.ll: OPT_LEVEL = -O2
convert.ll: convert.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

stdlib_extra.ll: OPT_LEVEL = -O2
stdlib_extra.ll: stdlib_extra.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

time_extra.ll: OPT_LEVEL = -O2
time_extra.ll: time_extra.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

# Environment variable support
envp_mmio.ll: OPT_LEVEL = -O2
envp_mmio.ll: envp_mmio.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

envp_stub.ll: OPT_LEVEL = -O2
envp_stub.ll: envp_stub.c
	$(CLANG) $(CFLAGS_BASE) $(OPT_LEVEL) $< -o $@

# Special LLC rules to avoid double optimization
stdio.s: stdio.ll
	$(LLC) -mtriple=$(TARGET) -O2 $< -o $@

string_extra.s: string_extra.ll
	$(LLC) -mtriple=$(TARGET) -O2 $< -o $@

# Archive targets
# Compiler runtime library (always linked last)
libs32.s32a: $(COMPILER_RT_OBJS)
	@echo "Creating libs32.s32a (compiler runtime)..."
	rm -f $@
	$(ARCHIVER) c $@ $^
	@echo "Archive size: $$(ls -lh $@ | awk '{print $$5}')"

# The math library, ahead of libc
libm.s32a: $(LIBM_OBJS)
	@echo "Creating libm.s32a (math library)..."
	rm -f $@
	$(ARCHIVER) c $@ $^
	@echo "Archive size: $$(ls -lh $@ | awk '{print $$5}')"

# Debug version of libc (uses DEBUG instruction for I/O)
libc_debug.s32a: $(LIBC_CORE_OBJS) $(STDIO_DEBUG_OBJS) $(LIBC_DEBUG_EXTRA_OBJS)
	@echo "Creating libc_debug.s32a (DEBUG I/O)..."
	rm -f $@
	$(ARCHIVER) c $@ $^
	@echo "Archive size: $$(ls -lh $@ | awk '{print $$5}')"

# MMIO version of libc (uses ring buffer for I/O)
libc_mmio.s32a: $(LIBC_CORE_OBJS) $(STDIO_MMIO_OBJS) $(LIBC_MMIO_EXTRA_OBJS)
	@echo "Creating libc_mmio.s32a (MMIO I/O)..."
	rm -f $@
	$(ARCHIVER) c $@ $^
	@echo "Archive size: $$(ls -lh $@ | awk '{print $$5}')"

# The runtime's C++ ABI, for freestanding C++ (linked before libc)
libs32cxx.s32a: $(CXXRT_OBJS)
	@echo "Creating libs32cxx.s32a (C++ run time)..."
	rm -f $@
	$(ARCHIVER) c $@ $^
	@echo "Archive size: $$(ls -lh $@ | awk '{print $$5}')"

# Note: The pattern rule %.s32o: %.s handles all assembly files
# including both hand-written ones and those generated from C sources

# Clean targets
# clean-build: remove intermediate build artifacts but preserve checked-in archives
clean-build:
	rm -f *.s32o *.ll
	rm -rf libm/obj
	# Clean generated .s files (but keep hand-written assembly sources)
	@for src in $(C_SOURCES); do \
		base=$$(basename $$src .c); \
		rm -f $$base.s; \
	done
	@echo "Cleaned runtime build artifacts (archives preserved)"

# clean: remove everything including archives (use for full rebuild)
clean: clean-build
	rm -f *.s32a
	@echo "Cleaned runtime directory"

clean-intermediate:
	rm -f *.ll
	# Clean generated .s files from C sources
	@for src in $(C_SOURCES); do \
		base=$$(basename $$src .c); \
		rm -f $$base.s; \
	done
	@echo "Cleaned intermediate files"

# Remove old/obsolete archive versions
clean-old:
	@echo "Removing obsolete archive versions..."
	-rm -f libc.s32a libc_fixed.s32a libc_simple.s32a libc_stabilized.s32a
	-rm -f libs32_test.s32a libc_debug_old.s32a libc_mmio_old.s32a
	-rm -f libc_original.s32a libc_debug_broken.s32a libc_mmio_broken.s32a
	@echo "Old archives removed."

# Rebuild from C sources
rebuild: clean all

# Show sizes of archives
size:
	@echo "Archive sizes:"
	@ls -lh *.s32a 2>/dev/null || echo "No archives built yet"
	@echo ""
	@echo "Object file sizes:"
	@ls -lh *.s32o 2>/dev/null | head -20 || echo "No object files built yet"

# Check critical symbols are present
check: libs32.s32a libm.s32a libc_debug.s32a libc_mmio.s32a
	@echo "Checking critical symbols..."
	@echo -n "  __udivsi3 in libs32.s32a: "
	@$(ARCHIVER) -t libs32.s32a | grep -q "divsi3.s32o" && echo "✓" || (echo "✗ MISSING!"; exit 1)
	@echo -n "  __divsi3 in libs32.s32a: "
	@$(ARCHIVER) -t libs32.s32a | grep -q "divsi3.s32o" && echo "✓" || (echo "✗ MISSING!"; exit 1)
	@echo -n "  printf in libc_debug.s32a: "
	@$(ARCHIVER) -t libc_debug.s32a | grep -q "printf_enhanced.s32o" && echo "✓" || (echo "✗ MISSING!"; exit 1)
	@echo -n "  malloc in libc_debug.s32a: "
	@$(ARCHIVER) -t libc_debug.s32a | grep -q "malloc.s32o" && echo "✓" || (echo "✗ MISSING!"; exit 1)
	@echo "All critical symbols present."

# Help target
help:
	@echo "SLOW-32 Runtime Library Build System"
	@echo "====================================="
	@echo ""
	@echo "Libraries produced:"
	@echo "  libs32.s32a      - Compiler runtime (intrinsics, division, builtins)"
	@echo "  libm.s32a        - The math library (musl's), <fenv.h>, complex arithmetic"
	@echo "  libc_debug.s32a  - C library using DEBUG instruction for I/O"
	@echo "  libc_mmio.s32a   - C library using MMIO ring buffer for I/O"
	@echo "  crt0.s32o        - Startup code (not in any archive)"
	@echo ""
	@echo "Targets:"
	@echo "  all              - Build all libraries (default)"
	@echo "  check            - Verify critical symbols are present"
	@echo "  clean            - Remove all built files"
	@echo "  clean-old        - Remove obsolete archive versions"
	@echo "  clean-intermediate - Remove intermediate .ll files only"
	@echo "  rebuild          - Clean and rebuild everything"
	@echo "  size             - Show sizes of built archives and objects"
	@echo "  help             - Show this help message"
	@echo ""
	@echo "Link order: crt0.s32o user.s32o libm.s32a libc_*.s32a libs32.s32a"
	@echo "Example: s32-ld -o prog.s32x crt0.s32o prog.s32o libm.s32a libc_debug.s32a libs32.s32a"

.PHONY: all clean clean-build clean-intermediate clean-old rebuild size help tools check
# Archive size comparison:
# Original (with optimizations): 22.8KB
# New (optimizations disabled): 31KB
# Increase: ~36% due to disabled BranchFolder and MachineBlockPlacement passes
