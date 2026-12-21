# SLOW-32 Intrinsics Library
# Implementations of LLVM intrinsics that the compiler might emit

.global llvm.lifetime.start.p0
.global llvm.lifetime.end.p0
.global llvm.memcpy.p0.p0.i32
.global llvm.memcpy.p0.p0.i64
.global llvm.memset.p0.i32
.global llvm.memset.p0.i64
.global memswap
.global llvm.smax.i32
.global llvm.smin.i32
.global llvm.umax.i32
.global llvm.umax.i64
.global llvm.umin.i32
.global llvm.va_start.p0
.global llvm.va_end.p0

# Varargs support - implemented as no-ops since our ABI passes varargs on stack
llvm.va_start.p0:
    jalr r0, lr, 0  # va_start is a no-op - args already on stack

llvm.va_end.p0:
    jalr r0, lr, 0  # va_end is a no-op

# Lifetime intrinsics - just return immediately (nops)
# Args: r3 = size, r4 = ptr
llvm.lifetime.start.p0:
    jalr r0, lr, 0

llvm.lifetime.end.p0:
    jalr r0, lr, 0

# Memory copy (both i32 and i64 versions point here)
# Args: r3 = dest, r4 = src, r5 = size (bytes)
# Word-optimized: aligns then copies 4 bytes per iteration when possible
llvm.memcpy.p0.p0.i64:
llvm.memcpy.p0.p0.i32:
    addi sp, sp, -32
    stw sp+0, lr
    stw sp+4, fp
    add fp, sp, r0

    # Save registers we'll use
    stw sp+8, r11
    stw sp+12, r12
    stw sp+16, r13
    stw sp+20, r14
    stw sp+24, r15

    add r11, r3, r0   # dest
    add r12, r4, r0   # src
    add r13, r5, r0   # count

    # Check if count == 0
    beq r13, r0, .memcpy_done

    # Check alignment compatibility: (src ^ dest) & 3
    # If different alignment classes, we can never align both simultaneously
    xor r14, r12, r11
    andi r14, r14, 3
    bne r14, r0, .memcpy_byte_loop  # different alignment -> byte-only

    # Phase 1: Align dest (and src) to 4-byte boundary (0-3 bytes)
.memcpy_align_loop:
    # Check if count > 0
    sgt r14, r13, r0
    beq r14, r0, .memcpy_done      # count <= 0, done
    # Check if dest is 4-byte aligned
    andi r14, r11, 3
    beq r14, r0, .memcpy_word_loop  # aligned, go to word loop
    # Copy one byte to align
    ldbu r15, r12+0
    stb r11+0, r15
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memcpy_align_loop

    # Phase 2: Word-wise loop (both src and dest now aligned)
.memcpy_word_loop:
    slti r14, r13, 4               # r14 = (count < 4)
    beq r14, r0, .memcpy_word_body # if count >= 4, do body
    beq r0, r0, .memcpy_tail_loop  # else go to tail

.memcpy_word_body:
    ldw r15, r12+0
    stw r11+0, r15
    addi r11, r11, 4
    addi r12, r12, 4
    addi r13, r13, -4
    beq r0, r0, .memcpy_word_loop

    # Phase 3: Tail bytes (0-3 remaining)
.memcpy_tail_loop:
    sgt r14, r13, r0
    beq r14, r0, .memcpy_done
    ldbu r15, r12+0
    stb r11+0, r15
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memcpy_tail_loop

    # Byte-only fallback (misaligned src/dest)
.memcpy_byte_loop:
    sgt r14, r13, r0
    beq r14, r0, .memcpy_done
    ldbu r15, r12+0
    stb r11+0, r15
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memcpy_byte_loop

.memcpy_done:
    # Restore registers
    ldw r11, sp+8
    ldw r12, sp+12
    ldw r13, sp+16
    ldw r14, sp+20
    ldw r15, sp+24

    # Return dest in r1
    add r1, r3, r0

    add sp, fp, r0
    ldw lr, sp+0
    ldw fp, sp+4
    addi sp, sp, 32
    jalr r0, lr, 0

# Memory set (both i32 and i64 versions point here)
# Args: r3 = dest, r4 = value (byte), r5 = size
# Alignment-safe: aligns dest before word stores
llvm.memset.p0.i64:
llvm.memset.p0.i32:
    addi sp, sp, -32
    stw sp+0, lr
    stw sp+4, fp
    add fp, sp, r0

    # Save registers
    stw sp+8, r11
    stw sp+12, r12
    stw sp+16, r13
    stw sp+20, r14
    stw sp+24, r15

    add r11, r3, r0   # dest
    add r12, r4, r0   # value (byte)
    add r13, r5, r0   # count

    # Keep single byte value in r15 for byte stores
    andi r15, r12, 0xFF

    # Replicate byte to full word: 0x01 -> 0x01010101
    andi r12, r12, 0xFF
    slli r14, r12, 8
    or r12, r12, r14     # 0x0101
    slli r14, r12, 16
    or r12, r12, r14     # 0x01010101

    # Phase 1: Align dest to 4-byte boundary (store 0-3 bytes)
.memset_align_loop:
    # Check if count <= 0
    sgt r14, r13, r0           # r14 = (count > 0)
    beq r14, r0, .memset_done  # if !(count > 0) i.e. count <= 0, done
    # Check if dest is 4-byte aligned: (dest & 3) == 0
    andi r14, r11, 3
    beq r14, r0, .memset_word_loop  # if aligned, go to word loop
    # Store one byte to align
    stb r11+0, r15
    addi r11, r11, 1
    addi r13, r13, -1
    beq r0, r0, .memset_align_loop

    # Phase 2: Word-wise loop (dest is now aligned): while (count >= 4)
.memset_word_loop:
    slti r14, r13, 4         # r14 = (count < 4)
    beq r14, r0, .memset_word_body # if !(count < 4), i.e. count >= 4, do body
    beq r0, r0, .memset_tail_loop  # else go to tail

.memset_word_body:
    stw r11+0, r12
    addi r11, r11, 4
    addi r13, r13, -4
    beq r0, r0, .memset_word_loop

    # Phase 3: Byte-wise loop for remaining bytes (0-3 bytes)
.memset_tail_loop:
    sgt r14, r13, r0           # r14 = (count > 0)
    beq r14, r0, .memset_done  # if !(count > 0), done
    stb r11+0, r15             # store one byte (use r15, not r12)
    addi r11, r11, 1
    addi r13, r13, -1
    beq r0, r0, .memset_tail_loop

.memset_done:
    # Restore registers
    ldw r11, sp+8
    ldw r12, sp+12
    ldw r13, sp+16
    ldw r14, sp+20
    ldw r15, sp+24

    # Return dest in r1
    add r1, r3, r0

    add sp, fp, r0
    ldw lr, sp+0
    ldw fp, sp+4
    addi sp, sp, 32
    jalr r0, lr, 0

# Memory swap - swap contents of two memory regions in place (no temp buffer)
# Args: r3 = a, r4 = b, r5 = size (bytes)
# Word-optimized: swaps 4 bytes per iteration when both pointers are aligned
memswap:
    addi sp, sp, -32
    stw sp+0, lr
    stw sp+4, fp
    add fp, sp, r0

    stw sp+8, r11
    stw sp+12, r12
    stw sp+16, r13
    stw sp+20, r14
    stw sp+24, r15

    add r11, r3, r0   # a
    add r12, r4, r0   # b
    add r13, r5, r0   # count

    # Check if count == 0
    beq r13, r0, .memswap_done

    # Check alignment compatibility: (a ^ b) & 3
    xor r14, r11, r12
    andi r14, r14, 3
    bne r14, r0, .memswap_byte_loop

    # Phase 1: Align to 4-byte boundary
.memswap_align_loop:
    sgt r14, r13, r0
    beq r14, r0, .memswap_done
    andi r14, r11, 3
    beq r14, r0, .memswap_word_loop
    ldbu r14, r11+0
    ldbu r15, r12+0
    stb r11+0, r15
    stb r12+0, r14
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memswap_align_loop

    # Phase 2: Word-wise swap
.memswap_word_loop:
    slti r14, r13, 4
    beq r14, r0, .memswap_word_body
    beq r0, r0, .memswap_tail_loop

.memswap_word_body:
    ldw r14, r11+0
    ldw r15, r12+0
    stw r11+0, r15
    stw r12+0, r14
    addi r11, r11, 4
    addi r12, r12, 4
    addi r13, r13, -4
    beq r0, r0, .memswap_word_loop

    # Phase 3: Tail bytes
.memswap_tail_loop:
    sgt r14, r13, r0
    beq r14, r0, .memswap_done
    ldbu r14, r11+0
    ldbu r15, r12+0
    stb r11+0, r15
    stb r12+0, r14
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memswap_tail_loop

    # Byte-only fallback (misaligned)
.memswap_byte_loop:
    sgt r14, r13, r0
    beq r14, r0, .memswap_done
    ldbu r14, r11+0
    ldbu r15, r12+0
    stb r11+0, r15
    stb r12+0, r14
    addi r11, r11, 1
    addi r12, r12, 1
    addi r13, r13, -1
    beq r0, r0, .memswap_byte_loop

.memswap_done:
    ldw r11, sp+8
    ldw r12, sp+12
    ldw r13, sp+16
    ldw r14, sp+20
    ldw r15, sp+24

    add sp, fp, r0
    ldw lr, sp+0
    ldw fp, sp+4
    addi sp, sp, 32
    jalr r0, lr, 0

# Signed maximum
# Args: r3 = a, r4 = b
# Returns: r1 = max(a, b)
llvm.smax.i32:
    sgt r2, r3, r4      # r2 = (a > b) (r11 is callee-saved)
    beq r2, r0, .smax_b
    add r1, r3, r0       # return a
    jalr r0, lr, 0
.smax_b:
    add r1, r4, r0       # return b
    jalr r0, lr, 0

# Signed minimum
# Args: r3 = a, r4 = b
# Returns: r1 = min(a, b)
llvm.smin.i32:
    slt r2, r3, r4      # r2 = (a < b) (r11 is callee-saved)
    beq r2, r0, .smin_b
    add r1, r3, r0       # return a
    jalr r0, lr, 0
.smin_b:
    add r1, r4, r0       # return b
    jalr r0, lr, 0

# Unsigned maximum (both i32 and i64 versions - we only support 32-bit)
# Args: r3 = a, r4 = b
# Returns: r1 = max(a, b)
llvm.umax.i64:
llvm.umax.i32:
    sgtu r2, r3, r4     # r2 = (a > b) unsigned (r11 is callee-saved)
    beq r2, r0, .umax_b
    add r1, r3, r0       # return a
    jalr r0, lr, 0
.umax_b:
    add r1, r4, r0       # return b
    jalr r0, lr, 0

# Unsigned minimum
# Args: r3 = a, r4 = b
# Returns: r1 = min(a, b)
llvm.umin.i32:
    sltu r2, r3, r4     # r2 = (a < b) unsigned (r11 is callee-saved)
    beq r2, r0, .umin_b
    add r1, r3, r0       # return a
    jalr r0, lr, 0
.umin_b:
    add r1, r4, r0       # return b
    jalr r0, lr, 0
