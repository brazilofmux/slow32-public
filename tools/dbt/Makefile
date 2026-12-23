# SLOW-32 DBT Makefile
# Multi-architecture: detects x86-64 or AArch64 at build time

CC = gcc
CFLAGS = -Wall -Wextra -O2 -g -std=c11
CFLAGS += -D_GNU_SOURCE -D_POSIX_C_SOURCE=200809L
CFLAGS += -I../emulator  # For s32x_loader.h

# macOS: _XOPEN_SOURCE unlocks <ucontext.h>; _DARWIN_C_SOURCE re-exposes BSD
# extensions (MAP_ANON/MAP_ANONYMOUS) that strict POSIX hides.
ifeq ($(shell uname -s),Darwin)
    CFLAGS += -D_XOPEN_SOURCE=700 -D_DARWIN_C_SOURCE
endif

# The tree builds warning-free with -Wall -Wextra on both back ends at every
# -O level; keep it that way rather than muting whole warning classes. Note
# that only ONE translator compiles per host (translate_a64.c on aarch64,
# translate.c + emit_x64.c on x86-64), so warnings in the other back end are
# invisible here — cross-check with:
#   make clean && make UNAME_M=x86_64 CC=x86_64-linux-gnu-gcc

LDFLAGS = -lm
# dlopen and a second thread, for the function tier (tier.h); in libc itself from glibc 2.34 and on macOS
ifneq ($(shell uname -s),Darwin)
LDFLAGS += -ldl -pthread
endif

include ../../common/s32_crypto.mk
CFLAGS += $(S32_CRYPTO_CFLAGS)
LDFLAGS += $(S32_CRYPTO_LIBS)

# Architecture detection: select emitter and translator.
# macOS reports `arm64`, Linux reports `aarch64` — normalize.
UNAME_M := $(shell uname -m)
ifeq ($(UNAME_M),arm64)
    UNAME_M := aarch64
endif
ifeq ($(UNAME_M),aarch64)
    ARCH_SRCS = emit_a64.c translate_a64.c ftier_a64.c
    ARCH_HDRS = emit_a64.h
else
    ARCH_SRCS = emit_x64.c translate.c ftier_x64.c
    ARCH_HDRS = emit_x64.h
endif

# Source files
STAGE5_COMMON_SRCS = stage5_lift.c stage5_burg.c stage5_ssa.c stage5_ra.c stage5_mir.c stage5_lir_opt.c
SRCS = dbt.c $(ARCH_SRCS) block_cache.c shadow_interp.c hooks.c tier.c ftier.c $(STAGE5_COMMON_SRCS)
EMULATOR_SRCS = ../emulator/mmio_ring.c
OBJS = $(SRCS:.c=.o)
EMULATOR_OBJS = mmio_ring.o

# Headers
HDRS = cpu_state.h $(ARCH_HDRS) translate.h block_cache.h dbt_limits.h shadow_interp.h hooks.h tier.h ftier.h \
	stage5_lift.h stage5_burg.h stage5_ssa.h stage5_ra.h stage5_mir.h stage5_lir.h divrem.h \
	../emulator/mmio_ring.h ../emulator/s32x_loader.h

.DEFAULT_GOAL := all

# Hook tags (docs/dbt-hooks.md): the cksum of each source that defines a
# hooked routine's contract, computed the same way where the guest side
# is built (runtime/Makefile).  A source that is not here leaves its tag
# empty and its routines unhooked.
HK_SRC_BUILTINS = $(wildcard ../../runtime/builtins.c)
HK_TAG_BUILTINS := $(if $(HK_SRC_BUILTINS),$(shell printf '%08x' $$(cksum < $(HK_SRC_BUILTINS) | cut -d' ' -f1)))

HK_SRC_COBKERN = $(wildcard ../../cobol/libcob/kern.h)
HK_TAG_COBKERN := $(if $(HK_SRC_COBKERN),$(shell printf '%08x' $$(cksum < $(HK_SRC_COBKERN) | cut -d' ' -f1)))

hooks.o: hooks.c $(HDRS) $(HK_SRC_BUILTINS) $(HK_SRC_COBKERN)
	$(CC) $(CFLAGS) -DHK_TAG_BUILTINS='"$(HK_TAG_BUILTINS)"' -DHK_TAG_COBKERN='"$(HK_TAG_COBKERN)"' -c -o $@ $<

# Main target
TARGET = slow32-dbt

.PHONY: all clean test test-diff debug disasm

all: $(TARGET)
	@echo "Built for $(UNAME_M)"

$(TARGET): $(OBJS) $(EMULATOR_OBJS)
	$(CC) $(CFLAGS) -o $@ $^ $(LDFLAGS)

# Build mmio_ring.o from emulator directory
mmio_ring.o: ../emulator/mmio_ring.c ../emulator/mmio_ring.h
	$(CC) $(CFLAGS) -c -o $@ $<

# Object files depend on headers
%.o: %.c $(HDRS)
	$(CC) $(CFLAGS) -c -o $@ $<

# Test targets
test: $(TARGET)
	@echo "Running basic smoke test..."
	@if [ -f ../../regression/feature-arithmetic.s32x ]; then \
		./$(TARGET) -s ../../regression/feature-arithmetic.s32x && echo "PASS: arithmetic"; \
	else \
		echo "SKIP: regression tests not found"; \
	fi

# Run regression suite comparison
test-diff: $(TARGET)
	@echo "Running differential tests against interpreter..."
	@./scripts/diff-test.sh

clean:
	rm -f *.o $(TARGET)

# Debug build with more checks
debug: CFLAGS += -fsanitize=address,undefined -O0
debug: LDFLAGS += -fsanitize=address,undefined
debug: $(TARGET)

# Disassemble generated code for debugging
disasm: $(TARGET)
	objdump -d $(TARGET) | less
