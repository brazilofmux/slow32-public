CC ?= gcc
CFLAGS = -O2 -Wall -Wextra -Wno-unused-parameter
INCLUDES = -I../../common -I../emulator
include ../../common/s32_crypto.mk

# LLVM tools - system llc/opt with x86-64 backend
OPT ?= opt-19
LLC ?= llc-19

.PHONY: all clean print-libs

all: s32-lift

s32-lift: s32_lift.c ../../common/s32_formats.h
	$(CC) $(CFLAGS) -o $@ $< -I../../common

runtime.o: runtime.c ../emulator/mmio_ring.h
	$(CC) $(CFLAGS) $(INCLUDES) -c -o $@ $<

mmio_ring.o: ../emulator/mmio_ring.c ../emulator/mmio_ring.h
	$(CC) $(CFLAGS) $(INCLUDES) $(S32_CRYPTO_CFLAGS) -c -o $@ $<

# what a lifted program links beside runtime.o and mmio_ring.o (test-all.sh)
print-libs:
	@echo $(S32_CRYPTO_LIBS) -lm

clean:
	rm -f s32-lift runtime.o mmio_ring.o *.ll *.bc *.o lifted_*

# ---- Convenience targets for lifting and running ----
# Usage: make lift PROG=../../regression/results/feature-loops/test.s32x
# Usage: make run  PROG=../../regression/results/feature-loops/test.s32x

lift: s32-lift
	./s32-lift $(PROG) -o lifted.ll

compile: lift runtime.o mmio_ring.o
	$(LLC) -O2 lifted.ll -filetype=obj -o lifted.o
	$(CC) -no-pie lifted.o runtime.o mmio_ring.o -o lifted_native $(S32_CRYPTO_LIBS) -lm

run: compile
	./lifted_native
